module Unison.Test.Typechecker.GivenPrinting (test) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import EasyTest
import Unison.ABT qualified as ABT
import Unison.Builtin qualified as Builtin
import Unison.Builtin.Decls qualified as DD
import Unison.HashQualified qualified as HQ
import Unison.Hashing.V2.Convert qualified as Hashing
import Unison.Names qualified as Names
import Unison.Parser.Ann (Ann (..))
import Unison.Prelude
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.Reference qualified as Reference
import Unison.Referent qualified as Referent
import Unison.Symbol (Symbol)
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser
import Unison.Syntax.TermParser qualified as Parser
import Unison.Syntax.TermPrinter qualified as Printer
import Unison.Term qualified as Term
import Unison.Type qualified as Type
import Unison.Typechecker qualified as TC
import Unison.Typechecker.GivenCore qualified as Core
import Unison.Typechecker.GivenElaboration qualified as Elaboration
import Unison.Typechecker.GivenFinish qualified as Finish
import Unison.Typechecker.GivenResolver qualified as Given
import Unison.Typechecker.TypeLookup qualified as TL
import Unison.Util.Pretty qualified as PP
import Unison.Util.Relation qualified as Relation
import Unison.Var qualified as Var

test :: Test ()
test =
  let a = External
      f = Var.named "f" :: Symbol
      x = Var.named "x"
      d = Var.named "dictionary"
      n = Type.nat a
      arrow i o = Type.arrow a i (Type.effect a [] o)
      implicit i o = Type.implicitArrow a i (Type.effect a [] o)
      t = Type.text a
      summon = Reference.Builtin "test.summon"
      chosen = Reference.Builtin "test.chosen"
      alternative = Reference.Builtin "test.alternative"
      delayTarget = Reference.Builtin "test.delayTarget"
      freshenedTarget = Reference.Builtin "test.freshenedTarget"
      namespace = Builtin.names <> Names.Names (Relation.fromList [(Name.unsafeParseText name, Referent.Ref ref) | (name, ref) <- [("test.summon", summon), ("test.chosen", chosen), ("test.alternative", alternative), ("_delay", delayTarget), ("x11", freshenedTarget)]]) mempty
      ppe = PPE.makePPE (PPE.hqNamer 10 namespace) PPE.dontSuffixify
      parserEnv = Parser.ParsingEnv mempty (const (pure Nothing)) namespace Nothing mempty True
      lookup = Builtin.typeLookup <> TL.TypeLookup (Map.fromList [(summon, implicit n n), (chosen, n), (alternative, n), (delayTarget, n), (freshenedTarget, n)]) Map.empty Map.empty mempty
      env = TC.Env [] lookup Map.empty Map.empty Map.empty Map.empty
      file name location body = Term.letRec' True [(name, location, body)] (Term.nat a 0)
      normalize = void . ABT.rebuildUp' (\case Term.Ann' body _ -> body; term -> term)
      roundtrip = roundtripAs f
      roundtripAs bindingName ambient body typ = do
        let source = Text.unpack (PP.toPlain 80 (PP.syntaxToColor (Printer.prettyBindingExplicit ppe (HQ.NameOnly (Name.unsafeParseVar bindingName)) body typ)))
        parsed <- either (crash . ((source <> "\n") <>) . show) pure (runIdentity (Parser.run (Parser.root Parser.binding) source parserEnv))
        let ((location, name), parsedBody) = parsed
        bound <- either (crash . show) pure (Term.bindNames Name.unsafeParseVar Name.toVar mempty namespace (file name location (Term.generalizeTypeSignatures parsedBody)))
        case Elaboration.synthesize ppe env ambient bound of
          Left err -> crash (source <> "\n" <> show err)
          Right (verified, _) -> case concat (Finish.components verified) of
            [(name', actual, actualType)] -> do
              expectEqual (Name.unsafeParseVar name') (Name.unsafeParseVar bindingName)
              expectEqual (void actualType) (void typ)
              expectEqual (normalize actual) (normalize body)
              let hashes term = [ref | (ref, _, _, _) <- Map.elems (Hashing.crashOnHashingWarning (Hashing.hashTermComponents (Map.singleton bindingName (term, typ, ()))))]
              expectEqual (hashes actual) (hashes (Term.typeMap Core.lowerType body))
            _ -> crash "wrong checked components"
   in scope "given-printing" $
        tests
          [ scope "ordinary-unit-type-display-is-not-an-import-name" do
              let body = Term.ann a (DD.unitTerm a) (Type.var a (Var.named "()")) :: Term.Term Symbol Ann
                  printed = PP.toPlain 80 (PP.syntaxToColor (Printer.prettyBinding ppe (HQ.NameOnly (Name.unsafeParseVar f)) body))
              expectEqual "f : ()\nf = ()" printed,
            scope "qualified-signature-keeps-explicit-lambda" $
              roundtrip [] (Term.lam a (a, d) (Term.var a d)) (implicit n n),
            scope "mixed-arrow-boundary" $
              roundtrip [] (Term.lam a (a, x) (Term.lam a (a, d) (Term.var a d))) (arrow n (implicit t t)),
            scope "higher-order-dictionary-function" $
              roundtrip [] (Term.lam a (a, x) (Term.app a (Term.var a x) (Term.nat a 42))) (arrow (implicit n n) n),
            scope "freshened-binder-uses-the-same-name" $
              let fresh = Var.freshenId 7 x
               in roundtrip [] (Term.lam a (a, fresh) (Term.var a fresh)) (arrow n n),
            scope "freshened-and-literal-suffixes-do-not-collide" $
              let fresh = Var.freshenId 1 x
                  literal = Var.named "x1"
               in roundtrip [] (Term.lam a (a, fresh) (Term.lam a (a, literal) (Term.var a fresh))) (arrow n (arrow n n)),
            scope "nested-qualified-ascription-keeps-its-core-hash" $
              roundtrip [] (Term.app a (Term.ann a (Term.lam a (a, d) (Term.lam a (a, x) (Term.var a x))) (implicit n (arrow n n))) (Term.nat a 42)) (arrow n n),
            scope "qualified-internal-ascription-is-lowered" $
              roundtrip [] (Term.ann a (Term.lam a (a, d) (Term.var a d)) (implicit n n)) (implicit n n),
            scope "pinned-reference-survives-new-competing-given" $ do
              let original = [Given.givenFromType (Given.Global chosen) Given.Ambient n]
                  changed = Given.givenFromType (Given.Global alternative) Given.Ambient n : original
              case Elaboration.synthesize ppe env original (file f a (Term.ann a (Term.ref a summon) n)) of
                Left err -> crash (show err)
                Right (verified, _) -> case concat (Finish.components verified) of
                  [(_, body, typ)] -> roundtrip changed body typ
                  _ -> crash "missing original binding",
            scope "qualified-effect-annotation" $
              roundtrip [] (Term.lam a (a, d) (Term.var a d)) (Type.implicitArrow a n (Type.effect a [Type.builtinIO a] n)),
            scope "polymorphic-qualified-signature" $
              let b = Var.named "a"
                  v = Type.var a b
               in roundtrip [] (Term.lam a (a, d) (Term.var a d)) (Type.forAll a b (implicit v v)),
            scope "constructor-applications-remain-explicit" $
              let pair i o = Type.apps' (DD.pairType a) [i, o]
               in roundtrip [] (DD.tupleTerm [Term.nat a 42, Term.text a "hello"]) (pair n (pair t (DD.unitType a))),
            scope "contextual-keyword-lambda-name" $
              roundtrip [] (Term.lam a (a, Var.named "give") (Term.var a (Var.named "give"))) (arrow n n),
            scope "contextual-keyword-local-binding-name" $
              roundtrip [] (Term.let1' False [(Var.named "given", Term.nat a 42)] (Term.var a (Var.named "given"))) n,
            scope "contextual-keyword-definition-name" $
              roundtripAs (Var.named "given") [] (Term.nat a 42) n,
            scope "renamed-delay-binder-cannot-capture-global" $
              roundtrip [] (Term.lam a (a, Var.typed Var.Delay) (Term.ref a delayTarget)) (arrow (DD.unitType a) n),
            scope "freshened-collision-cannot-capture-global" $
              let fresh = Var.freshenId 1 x
                  literal = Var.named "x1"
               in roundtrip [] (Term.lam a (a, fresh) (Term.lam a (a, literal) (Term.ref a freshenedTarget))) (arrow n (arrow n n)),
            scope "ordinary-shadow-does-not-capture-pinned-reference" $
              roundtrip [] (Term.lam a (a, Var.named "test.chosen") (Term.ref a chosen)) (arrow n n)
          ]
