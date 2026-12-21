module Unison.Test.ClassFields (test) where

import Data.Map.Strict qualified as Map
import EasyTest
import Unison.Builtin qualified as Builtin
import Unison.DataDeclaration.Dependencies qualified as DD
import Unison.FileParsers qualified as Files
import Unison.HashQualifiedPrime qualified as HQP
import Unison.Parser.Ann (Ann)
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.PrettyPrintEnv qualified as PPE
import Unison.PrettyPrintEnv.Names qualified as NamesPPE
import Unison.Reference qualified as Reference
import Unison.Result qualified as Result
import Unison.Symbol (Symbol)
import Unison.Syntax.ClassFields qualified as ClassFields
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UF
import Unison.Var qualified as Var

test :: Test ()
test =
  scope "class-fields" $
    let parser = Parser.ParsingEnv mempty (const (pure Nothing)) Builtin.names Nothing False mempty True
        check label source fields = scope label $
          case runIdentity (Parsers.parseFile "class-hash.u" source parser) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann) of
            Left err -> crash (show err)
            Right file ->
              let env = runIdentity (Files.computeTypecheckingEnvironment (Files.ShouldUseTndr'Yes parser) [] (const (pure Builtin.typeLookup)) file)
               in case Files.synthesizeFileWithGivens env [] file of
                    Result.Result _ (Just checked) ->
                      case Map.lookup (Var.named "Box") (UF.dataDeclarationsId' checked) of
                        Nothing -> crash "missing Box"
                        Just (ref, decl) -> case DD.hashClassFieldAccessors PPE.empty (Var.named "Box") (Var.named <$> fields) (Reference.fromId ref) decl of
                          Nothing -> crash "class hashes could not be reconstructed"
                          Just hashes -> do
                            let expected = Map.fromList [(Var.named ("Box." <> field), ref) | field <- fields, Just (_, ref, _, _, _) <- [Map.lookup (Var.named ("Box." <> field)) (UF.hashTermsId checked)]]
                            expectEqual (Map.map (\(ref, _, _) -> ref) hashes) expected
                            let names = Builtin.names <> UF.typecheckedToNames checked
                                original = NamesPPE.makePPE (NamesPPE.hqNamer 10 names) NamesPPE.dontSuffixify
                                irrelevant = HQP.NameOnly (Name.unsafeParseText "BoxOther.ignored")
                                aliased = original {PPE.termNames = \r -> (irrelevant, irrelevant) : PPE.termNames original r}
                            let recover env name = fmap (map fst) (ClassFields.fields env (Reference.fromId ref) (Name.unsafeParseText name) decl)
                                expectedNames = Just (Name.unsafeParseText <$> fields)
                                absent = original {PPE.termNames = const []}
                            expectEqual (recover original "Box") expectedNames
                            expectEqual (recover aliased "Box") expectedNames
                            expectEqual (recover original "AliasBox") expectedNames
                            expectEqual (recover original ".Box") expectedNames
                            expectEqual (recover absent "Box") Nothing
                    Result.Result notes Nothing -> crash (show notes)
     in tests
          [ check "external-field-type" "structural type Token = Token\nstructural class Box = { value : Token }" ["value"],
            check "external-type-constructor" "structural type Token a = Token a\nstructural class Box = { value : Token Nat }" ["value"],
            check "nat-fields" "structural class Box = { first : Nat, second : Text }" ["first", "second"],
            check "polymorphic-class" "structural class Box a = { get : a }" ["get"],
            check "higher-rank-field" "structural class Box = { identity : forall a. a -> a }" ["identity"],
            check "higher-kinded-class" "structural class Box f = { map : forall a b. (a -> b) -> f a -> f b }" ["map"],
            check "effectful-field" "structural class Box = { run : Nat ->{IO} Nat }" ["run"],
            check "qualified-field" "structural class Box = { value : Nat => Nat }" ["value"]
          ]
