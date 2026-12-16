module Unison.Test.Typechecker.GivenElaboration (test) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import EasyTest
import Unison.ABT qualified as ABT
import Unison.Parser.Ann (Ann (..), SourceRole (..), withSourceRole)
import Unison.Prelude
import Unison.PrettyPrintEnv qualified as PPE
import Unison.Reference qualified as Reference
import Unison.Referent qualified as Referent
import Unison.Symbol (Symbol)
import Unison.Syntax.Name qualified as Name
import Unison.Term qualified as Term
import Unison.Type qualified as Type
import Unison.Typechecker qualified as TC
import Unison.Typechecker.Context qualified as Context
import Unison.Typechecker.GivenElaboration
import Unison.Typechecker.GivenFinish qualified as Finish
import Unison.Typechecker.GivenGoal qualified as Goal
import Unison.Typechecker.GivenPlan qualified as Plan
import Unison.Typechecker.GivenResolver qualified as Given
import Unison.Typechecker.TypeLookup qualified as TL
import Unison.Var qualified as Var

test :: Test ()
test =
  let a = External
      f = Var.named "f" :: Symbol
      d = Var.named "dictionary"
      b = Var.named "b"
      n = Type.nat a
      summon = Reference.Builtin "summon"
      number = Reference.Builtin "number"
      text = Reference.Builtin "text"
      lookup = TL.TypeLookup (Map.fromList [(summon, Type.forAll a b (Type.implicitArrow a (Type.var a b) (Type.var a b))), (number, n), (text, Type.text a)]) Map.empty Map.empty mempty
      named name ref typ = Right (TC.NamedReference (Name.unsafeParseText name) typ (Context.ReplacementRef (Referent.Ref ref)))
      env = TC.Env [] lookup (Map.singleton (Name.unsafeParseText "chosen") [named "Nat.chosen" number n, named "Text.chosen" text (Type.text a)]) Map.empty Map.empty Map.empty
      request = Term.ref a summon
      given = (d, withSourceRole GivenBinder a, Term.nat a 42)
      file bindings = Term.letRec' True bindings (Term.nat a 0)
      run ambient bindings = synthesize PPE.empty env ambient (file bindings)
      inspect bindings action = either (crash . show) (uncurry action) (run [] bindings)
      flat = concat . Finish.components
   in scope "given-elaboration" $
        tests
          [ scope "successful-exit-contains-only-verified-components" $
              inspect [(f, a, Term.ann a request n), given] \verified notes -> do
                expectEqual (Set.fromList [v | (v, _, _) <- flat verified]) (Set.fromList [f, d])
                expectEqual (length [() | Context.TopLevelComponent {} <- toList (TC.infos notes)]) (length (Finish.components verified))
                expect (null [() | note <- toList (TC.infos notes), case note of Context.ConstraintGoal {} -> True; Context.DictionaryParameter {} -> True; Context.GivenBinding {} -> True; _ -> False]),
            scope "tdnr-substitution-and-dictionary-insertion-compose" $
              inspect [(f, a, Term.ann a request n), given, (Var.named "resolved", a, Term.ann a (Term.var a (Var.named "chosen")) n)] \verified notes -> do
                expectEqual (length (flat verified)) 3
                expectEqual (length [() | Context.Decision {} <- toList (TC.infos notes)]) 1,
            scope "unresolved-goal-never-escapes" $
              case run [] [(f, a, request), given] of
                Left (VerificationFailed (Finish.PlanFailure (Plan.GoalFailure _ Goal.AnnotationRequired {}))) -> ok
                Left err -> crash (show err)
                Right _ -> crash "undetermined goal accepted",
            scope "equal-ranges-can-resolve-the-same-name-differently" $
              inspect [(f, a, Term.ann a (Term.var a (Var.named "chosen")) n), (d, a, Term.ann a (Term.var a (Var.named "chosen")) (Type.text a))] \verified notes -> do
                expectEqual (length [() | Context.Decision {} <- toList (TC.infos notes)]) 2
                let refs = [(v, ref) | (v, Term.Ann' (Term.Ref' ref) _, _) <- flat verified]
                expectEqual (Map.fromList refs) (Map.fromList [(f, number), (d, text)]),
            scope "name-resolution-sees-implicit-results" $ do
              let qualifiedEnv = env {TC.termsByShortname = Map.singleton (Name.unsafeParseText "chosen") [named "implicit.chosen" summon (Type.implicitArrow a n n), named "Text.chosen" text (Type.text a)]}
              case synthesize PPE.empty qualifiedEnv [] (file [(f, a, Term.ann a (Term.var a (Var.named "chosen")) n), given]) of
                Right (verified, _) -> expectEqual (length (flat verified)) 2
                Left err -> crash (show err),
            scope "explicit-name-resolution-sees-core-arrows" $ do
              let qualifiedEnv = env {TC.termsByShortname = Map.singleton (Name.unsafeParseText "chosen") [named "implicit.chosen" summon (Type.implicitArrow a n n), named "Text.chosen" text (Type.text a)]}
                  head = Term.var (withSourceRole ExplicitDictionaries a) (Var.named "chosen")
              case synthesize PPE.empty qualifiedEnv [] (file [(f, a, Term.app a head (Term.nat a 13))]) of
                Right (verified, _) -> expectEqual (length (flat verified)) 1
                Left err -> crash (show err),
            scope "ordinary-shadow-cannot-capture-inserted-dictionary" $
              inspect [(f, a, Term.letRec' False [(d, a, Term.nat a 13)] (Term.ann a request n)), given] \verified _ ->
                case [body | (v, body, _) <- flat verified, v == f] of
                  [body] -> expect (Set.member d (ABT.freeVars body))
                  _ -> crash "missing checked binding",
            scope "ambient-dictionary-is-verified-with-its-lookup-type" $
              case run [Given.givenFromType (Given.Global number) Given.Ambient n] [(f, a, Term.ann a request n)] of
                Right (verified, _) -> expectEqual (length (flat verified)) 1
                Left err -> crash (show err),
            scope "qualified-signature-survives-the-full-pipeline" $
              inspect [(f, a, Term.ann a request (Type.implicitArrow a n n))] \verified _ ->
                case flat verified of
                  [(_, _, Type.ImplicitArrow' _ _)] -> ok
                  _ -> crash "qualified type was lost"
          ]
