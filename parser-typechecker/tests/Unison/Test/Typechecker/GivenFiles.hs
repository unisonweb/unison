module Unison.Test.Typechecker.GivenFiles (test) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import EasyTest
import Unison.ABT qualified as ABT
import Unison.Builtin qualified as Builtin
import Unison.Builtin.Implicits qualified as Implicits
import Unison.DataDeclaration qualified as DD
import Unison.FileParsers qualified as Files
import Unison.HashQualified qualified as HQ
import Unison.Hashing.V2.Convert qualified as Hashing
import Unison.Names qualified as Names
import Unison.Parser.Ann (Ann (..), SourceRole (..), sourceRole)
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.Reference qualified as Reference
import Unison.Referent qualified as Referent
import Unison.Result qualified as Result
import Unison.Symbol (Symbol)
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser
import Unison.Syntax.TermPrinter qualified as Printer
import Unison.Term qualified as Term
import Unison.Type qualified as Type
import Unison.Typechecker.Context qualified as Context
import Unison.Typechecker.GivenCore qualified as Core
import Unison.Typechecker.GivenGoal qualified as Goal
import Unison.Typechecker.GivenResolver qualified as Given
import Unison.Typechecker.TypeLookup qualified as TL
import Unison.UnisonFile qualified as UF
import Unison.Util.Defns (Defns (..))
import Unison.Util.Pretty qualified as Pretty
import Unison.Util.Relation qualified as Relation
import Unison.Var qualified as Var

test :: Test ()
test =
  let summon = Reference.DerivedId Implicits.summonReference
      dictionary = Reference.Builtin "test.dictionary"
      b = Var.named "a" :: Symbol
      n = Type.nat External
      namespace = Builtin.names <> Names.Names (Relation.fromList [(Name.unsafeParseText "test.summon", Referent.Ref summon)]) mempty
      parsingEnv = Parser.ParsingEnv mempty (const (pure Nothing)) namespace Nothing mempty True
      (_, _, summonBody, summonType) = Implicits.summonDefinition External
      lookup = Builtin.typeLookup <> TL.TypeLookup (Map.fromList [(summon, summonType), (dictionary, n)]) Map.empty Map.empty mempty
      prepare source action =
        case runIdentity (Parsers.parseFile "given-files.u" source parsingEnv) of
          Left err -> crash (show err)
          Right file -> action file (runIdentity (Files.computeTypecheckingEnvironment (Files.ShouldUseTndr'Yes parsingEnv) [] (const (pure lookup)) file))
      check ambient source action = prepare source \file env -> action (Files.synthesizeFileWithGivens env ambient file)
      expectCycle source = check [] source \case
        Result.Result notes Nothing ->
          expect (not (null [() | Result.TypeError (Context.ErrorNote Context.UnguardedLetRecCycle {} _) <- toList notes]))
        Result.Result _ (Just _) -> crash "unguarded dictionary recursion was stored"
      success ambient source action = check ambient source \case
        Result.Result _ (Just file) -> action file
        Result.Result notes Nothing -> crash (show notes)
      hashes = Map.map (\(_, ref, _, _, typ) -> (ref, void typ)) . UF.hashTermsId
      bodyOf name file = maybe (crash "missing binding") pure (Map.lookup (Var.named name) (UF.allTerms file))
      ambientEnv mode aliases file =
        runIdentity $
          Files.computeTypecheckingEnvironmentWithGivens
            mode
            []
            (\(Defns refs _) -> pure lookup {TL.typeOfTerms = Map.restrictKeys (TL.typeOfTerms lookup) refs})
            (Map.singleton dictionary (Set.fromList (Name.unsafeParseText <$> aliases)))
            file
      expectPool expected = \case
        Left missing -> crash (show missing)
        Right (_, pool) -> expectEqual (Given.givenName <$> pool) expected
   in scope "given-files" $
        tests
          [ scope "summon-is-verified-ordinary-identity-code" $
              case Core.verifyBindings mempty [] Builtin.typeLookup [(Var.named "summon", External, summonBody, summonType)] of
                Context.Success _ () -> ok
                Context.TypeError errors _ -> crash (show errors)
                Context.CompilerBug bug errors _ -> crash (show (bug, errors)),
            scope "summon-signature-distinguishes-it-from-explicit-identity" $ do
              let explicitType = Type.forAll External b (Type.arrow External (Type.var External b) (Type.var External b))
                  hashed = Hashing.crashOnHashingWarning (Hashing.hashTermComponents (Map.singleton (Var.named "identity") (summonBody, explicitType, ())))
              case Map.elems hashed of
                [(ref, _, _, _)] -> expect (ref /= Implicits.summonReference)
                _ -> crash "missing explicit identity",
            scope "pure-qualified-given-supplies-its-result" $
              success [] "given flag : Boolean = true\ngiven inner : Boolean => Nat = 2\nanswer : Nat\nanswer = test.summon" \file -> do
                body <- bodyOf "answer" file
                expectEqual (ABT.freeVars body) (Set.fromList [Var.named "inner", Var.named "flag"]),
            scope "forward-given-is-inserted-before-hashing" $
              success [] "result : Nat\nresult = test.summon\ngiven dictionary : Nat = number\nnumber = 42" \file -> do
                body <- bodyOf "result" file
                expect (Set.member (Var.named "dictionary") (ABT.freeVars body))
                expectEqual (Map.size (UF.hashTermsId file)) 3,
            scope "self-summon-reports-a-cycle" $
              expectCycle "given loop : Nat = test.summon",
            scope "mutual-summon-reports-a-cycle" $
              expectCycle "given one : Nat = if (test.summon : Boolean) then 1 else 2\nignore : Nat -> Boolean\nignore n = true\ngiven two : Boolean = ignore test.summon",
            scope "ambiguous-boolean-must-not-select-an-ambient-nat" $
              check [Given.givenFromType (Given.Global dictionary) Given.Ambient n] "given flag : Boolean = true\ngiven other : Boolean = false\ngiven inner : Boolean => Nat = 2\nanswer : Nat\nanswer = test.summon" \case
                Result.Result notes Nothing ->
                  expect (not (null [() | Result.TypeError (Context.ErrorNote (Context.ImplicitGoalFailure _ (Goal.ResolutionFailed (Given.Ambiguous ty names))) _) <- toList notes, ty == Type.boolean External, length names == 2]))
                Result.Result _ (Just _) -> crash "silently selected the ambient Nat",
            scope "undetermined-goal-cannot-produce-a-stored-file" $
              check [] "given dictionary : Nat = 42\nresult = test.summon" \case
                Result.Result notes Nothing ->
                  expect (not (null [() | Result.TypeError (Context.ErrorNote (Context.ImplicitGoalFailure _ Goal.AnnotationRequired {}) _) <- toList notes]))
                Result.Result _ (Just _) -> crash "undetermined goal was generalized and stored",
            scope "given-provenance-survives-checked-file-construction" $
              success [] "given dictionary : Nat = 42" \file ->
                case Map.lookup (Var.named "dictionary") (UF.hashTermsId file) of
                  Just (location, _, _, _, _) -> expectEqual (sourceRole location) (Just GivenBinder)
                  _ -> crash "missing given",
            scope "ambient-dictionary-is-a-direct-reference" $
              success [Given.givenFromType (Given.Global dictionary) Given.Ambient n] "result : Nat\nresult = test.summon" \file -> do
                body <- bodyOf "result" file
                expect (Set.member dictionary (Term.termDependencies body)),
            scope "ordinary-program-hashes-are-unchanged" $
              for_ ["identity x = x\nnumber = identity 42", "number = let\n  x = 42\n  x", ""] \source ->
                prepare source \file env ->
                  case (Files.synthesizeFile env file, Files.synthesizeFileWithGivens env [] file) of
                    (Result.Result _ (Just ordinary), Result.Result _ (Just implicit)) -> expectEqual (hashes ordinary) (hashes implicit)
                    (Result.Result ordinary _, Result.Result implicit _) -> crash (show ordinary <> "\n" <> show implicit),
            scope "ordinary-watches-remain-watches" $
              success [] "given dictionary : Nat = 42\n> (test.summon : Nat)" \file -> do
                expectEqual (length (UF.watchComponents file)) 1
                expectEqual (Map.size (UF.allTerms file)) 1,
            scope "ambient-references-loaded-for-both-checking-modes" $
              prepare "result : Nat\nresult = test.summon" \file _ ->
                for_ [Files.ShouldUseTndr'No, Files.ShouldUseTndr'Yes parsingEnv] \mode ->
                  case ambientEnv mode ["dictionary"] file of
                    Left missing -> crash (show missing)
                    Right (env, pool) -> case Files.synthesizeFileWithGivens env pool file of
                      Result.Result _ (Just checked) -> do
                        body <- bodyOf "result" checked
                        expect (Set.member dictionary (Term.termDependencies body))
                      Result.Result notes Nothing -> crash (show notes),
            scope "namespace-checking-loads-and-verifies-in-both-modes" $
              prepare "result : Nat\nresult = test.summon" \file _ ->
                for_ [Files.ShouldUseTndr'No, Files.ShouldUseTndr'Yes parsingEnv] \mode ->
                  case runIdentity (Files.synthesizeFileInNamespace mode [] (const (pure lookup)) (Map.singleton dictionary (Set.singleton (Name.unsafeParseText "dictionary"))) file) of
                    Result.Result _ (Just checked) -> do
                      body <- bodyOf "result" checked
                      expect (Set.member dictionary (Term.termDependencies body))
                    Result.Result notes Nothing -> crash (show notes),
            scope "namespace-checking-rejects-missing-types" $
              prepare "" \file _ ->
                case runIdentity (Files.synthesizeFileInNamespace Files.ShouldUseTndr'No [] (const (pure mempty)) (Map.singleton dictionary (Set.singleton (Name.unsafeParseText "dictionary"))) file) of
                  Result.Result notes Nothing ->
                    expect (not (null [() | Result.TypeError (Context.ErrorNote (Context.ImplicitGoalFailure _ (Goal.MissingGivenTypes refs)) _) <- toList notes, refs == Set.singleton dictionary]))
                  Result.Result _ (Just _) -> crash "a partial dictionary pool was accepted",
            scope "namespace-checking-never-infers-goal-from-pool" $
              prepare "result = test.summon" \file _ ->
                case runIdentity (Files.synthesizeFileInNamespace (Files.ShouldUseTndr'Yes parsingEnv) [] (const (pure lookup)) (Map.singleton dictionary (Set.singleton (Name.unsafeParseText "dictionary"))) file) of
                  Result.Result notes Nothing ->
                    expect (not (null [() | Result.TypeError (Context.ErrorNote (Context.ImplicitGoalFailure _ Goal.AnnotationRequired {}) _) <- toList notes]))
                  Result.Result _ (Just _) -> crash "dictionary pool inferred an unresolved goal",
            scope "file-given-shadows-only-matching-aliases" $
              prepare "given dictionary : Nat = 42" \file _ -> do
                expectPool [] (ambientEnv Files.ShouldUseTndr'No ["dictionary"] file)
                expectPool [Given.Global dictionary] (ambientEnv Files.ShouldUseTndr'No ["dictionary", "other"] file),
            scope "ordinary-and-nested-bindings-do-not-hide-ambient-givens" $
              for_ ["dictionary = 42", "result = let\n  given dictionary : Nat = 42\n  dictionary"] \source ->
                prepare source \file _ ->
                  expectPool [Given.Global dictionary] (ambientEnv Files.ShouldUseTndr'No ["dictionary"] file),
            scope "missing-ambient-type-is-reported" $
              prepare "" \file _ ->
                case runIdentity (Files.computeTypecheckingEnvironmentWithGivens Files.ShouldUseTndr'No [] (const (pure mempty)) (Map.singleton dictionary (Set.singleton (Name.unsafeParseText "dictionary"))) file) of
                  Left missing -> expectEqual missing (Set.singleton dictionary)
                  Right _ -> crash "missing marked dictionary was silently dropped",
            scope "class-methods-use-exactly-one-dictionary" $
              success [] "structural class Box a = { get : a }\ngiven box : Box Nat = Box.Box 42\nresult : Nat\nresult = Box.get" \file -> do
                expectEqual (Map.keysSet (UF.allTerms file)) (Set.fromList (Var.named <$> ["Box.get", "box", "result"]))
                body <- bodyOf "result" file
                expect (Set.member (Var.named "box") (ABT.freeVars body)),
            scope "class-provenance-survives-file-checking" $
              success [] "structural class Box = { get : Nat }" \file ->
                case Map.lookup (Var.named "Box") (UF.dataDeclarations' file) of
                  Just (_, decl) -> expectEqual (sourceRole (DD.annotation decl)) (Just ClassDeclaration)
                  Nothing -> crash "missing class",
            scope "ordinary-records-preserve-qualified-fields" $
              success [] "structural type Box = { value : Nat => Nat }" \file ->
                expectEqual (Map.size (UF.allTerms file)) 3,
            scope "class-getters-preserve-qualified-field-functions" $
              success [] "structural class Box = { value : Nat => Nat }" \file ->
                expectEqual (Map.size (UF.allTerms file)) 1,
            scope "qualified-class-field-is-resolved-at-its-use" $
              success [] "structural class Box = { value : Nat => Nat }\ngiven nat : Nat = 42\ngiven box : Box = Box.Box (give (x -> x))\nresult : Nat\nresult = Box.value" \file ->
                expectEqual (Map.size (UF.allTerms file)) 4,
            scope "class-fields-retain-inner-quantifiers" $
              success [] "structural class Poly = { identity : forall a. a -> a }\ngiven poly : Poly = Poly.Poly (x -> x)\nresult : Nat\nresult = Poly.identity 42" \file ->
                expectEqual (Map.size (UF.allTerms file)) 3,
            scope "class-fields-resolve-file-types" $
              success [] "structural type Token = Token\nstructural class Box = { get : Token }\ngiven box : Box = Box.Box Token.Token\nresult : Token\nresult = Box.get" \_ -> ok,
            scope "class-methods-accept-explicit-dictionaries" $
              success [] "structural class Box = { get : Nat }\nresult : Nat\nresult = give Box.get (Box.Box 42)" \_ -> ok,
            scope "class-methods-retain-abilities-and-higher-kinded-parameters" $
              for_ ["structural class Action = { run : Nat ->{IO} Nat }", "structural class Functor f = { map : forall a b. (a -> b) -> f a -> f b }"] \source ->
                success [] source \_ -> ok,
            scope "classes-require-nonempty-record-bodies" $
              for_ ["structural class Bad = Bad Nat", "structural class Bad where\n  Bad : Bad", "structural class Bad = {}"] \source ->
                case runIdentity (Parsers.parseFile "bad-class.u" source parsingEnv) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann) of
                  Left _ -> ok
                  Right _ -> crash "non-record class accepted",
            scope "disabled-class-remains-an-identifier" $
              case runIdentity (Parsers.parseFile "ordinary-class.u" "class = 42" parsingEnv {Parser.allowImplicitSyntax = False}) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann) of
                Left err -> crash (show err)
                Right file -> expectEqual (length (UF.termBindings file)) 1,
            scope "namespaced-class-methods" $
              success [] "namespace nested\nstructural class Box = { get : Nat }\ngiven box : Box = Box.Box 42\nresult : Nat\nresult = Box.get" \file ->
                expectEqual (Map.keysSet (UF.allTerms file)) (Set.fromList (Var.named <$> ["nested.Box.get", "nested.box", "nested.result"])),
            scope "nested-qualified-ascriptions-preserve-stored-hashes" $
              success [] "f : Nat => Nat\nf = ((x -> x) : Nat => Nat -> Nat) 42" \checked ->
                case Map.lookup (Var.named "f") (UF.hashTerms checked) of
                  Just (_, _, _, body, typ) -> do
                    let ppe = PPE.makePPE (PPE.hqNamer 10 namespace) PPE.dontSuffixify
                        source = Text.unpack (Pretty.toPlain 80 (Pretty.syntaxToColor (Printer.prettyBindingExplicit ppe (HQ.NameOnly (Name.unsafeParseText "f")) body typ)))
                    success [] source \again -> expectEqual (hashes again) (hashes checked)
                  Nothing -> crash "missing checked definition",
            scope "record-constraint-remains-determined" $
              success [] "f : {value: Nat} => Nat\nf = (test.summon : {value: Nat})@value\ngiven dictionary : {value: Nat} = {value: 42}\nresult : Nat\nresult = f" \_ -> ok,
            scope "unused-record-constraint-can-resolve" $
              success [] "ignore : {value: Nat} => Nat\nignore = 42\ngiven dictionary : {value: Nat} = {value: 1}\nresult : Nat\nresult = ignore" \_ -> ok,
            scope "record-constraint-accepts-explicit-passing" $
              success [] "ignore : {value: Nat} => Nat\nignore = 42\ngiven dictionary : {value: Nat} = {value: 1}\nresult = give ignore dictionary" \_ -> ok,
            scope "ordinary-record-arguments-still-open-after-a-constraint" $
              success [] "f : Nat => {value: Nat} -> Nat\nf r = r@value\ngiven dictionary : Nat = 42\nresult = f {value: 1, extra: 2}" \_ -> ok,
            scope "record-search-does-not-infer-a-row-from-a-wider-given" $
              check [] "f : {value: Nat} => Nat\nf = 42\ngiven dictionary : {value: Nat, extra: Nat} = {value: 1, extra: 2}\nresult : Nat\nresult = f" \case
                Result.Result notes Nothing ->
                  expect (not (null [() | Result.TypeError (Context.ErrorNote (Context.ImplicitGoalFailure _ (Goal.ResolutionFailed (Given.NoGiven _))) _) <- toList notes]))
                Result.Result _ (Just _) -> crash "dictionary search widened a closed record goal",
            scope "run-watch-validation-is-retained" $
              check [] "run> 42" \case
                Result.Result notes Nothing ->
                  expect (not (null [() | Result.TypeError (Context.ErrorNote Context.RunWatchTypeMismatch {} _) <- toList notes]))
                Result.Result _ (Just _) -> crash "invalid run watch accepted"
          ]
