module Unison.Test.ClassPrinting (test) where

import Control.Monad.Writer (runWriter)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import EasyTest
import Unison.Builtin qualified as Builtin
import Unison.DataDeclaration.Dependencies qualified as DD
import Unison.FileParsers qualified as Files
import Unison.HashQualified qualified as HQ
import Unison.HashQualifiedPrime qualified as HQP
import Unison.Parser.Ann (Ann)
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.PrettyPrintEnv qualified as PPE
import Unison.PrettyPrintEnv.Names qualified as NamesPPE
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Reference qualified as Reference
import Unison.Result qualified as Result
import Unison.Symbol (Symbol)
import Unison.Syntax.DeclPrinter qualified as Printer
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UF
import Unison.Util.Pretty qualified as Pretty
import Unison.Var qualified as Var

test :: Test ()
test =
  scope "class-printing" $
    let parser = Parser.ParsingEnv mempty (const (pure Nothing)) Builtin.names Nothing False mempty True
        check label = checkWithPrelude label ""
        checkWithPrelude label prelude source fields = scope label $
          case runIdentity (Parsers.parseFile "class-hash.u" (prelude <> source) parser) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann) of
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
                            for_ [original, aliased] \env ->
                              case Printer.prettyClassDeclW (PPED.PrettyPrintEnvDecl env env) Printer.RenderUniqueTypeGuids'Yes (Reference.fromId ref) (HQ.NameOnly (Name.unsafeParseText "Box")) decl of
                                Nothing -> crash "class names could not be recovered"
                                Just rendered -> do
                                  let text = Text.unpack (Pretty.toPlain 80 (Pretty.syntaxToColor (fst (runWriter rendered))))
                                  file <- either (crash . ((text <> "\n") <>) . show) pure (runIdentity (Parsers.parseFile "printed-class.u" (prelude <> text) parser))
                                  let checkingEnv = runIdentity (Files.computeTypecheckingEnvironment (Files.ShouldUseTndr'Yes parser) [] (const (pure Builtin.typeLookup)) file)
                                  case Files.synthesizeFileWithGivens checkingEnv [] file of
                                    Result.Result _ (Just again) -> do
                                      expectEqual (Map.map fst (UF.dataDeclarationsId' again)) (Map.map fst (UF.dataDeclarationsId' checked))
                                      expectEqual (Map.map (\(_, r, _, _, _) -> r) (UF.hashTermsId again)) (Map.map (\(_, r, _, _, _) -> r) (UF.hashTermsId checked))
                                    Result.Result notes Nothing -> crash (text <> "\n" <> show notes)
                    Result.Result notes Nothing -> crash (show notes)
     in tests
          [ checkWithPrelude "external-field-type" "structural type Token = Token\n" "structural class Box = { value : Token }" ["value"],
            checkWithPrelude "external-type-constructor" "structural type Token a = Token a\n" "structural class Box = { value : Token Nat }" ["value"],
            check "nat-fields" "structural class Box = { first : Nat, second : Text }" ["first", "second"],
            check "polymorphic-class" "structural class Box a = { get : a }" ["get"],
            check "higher-rank-field" "structural class Box = { identity : forall a. a -> a }" ["identity"],
            check "higher-kinded-class" "structural class Box f = { map : forall a b. (a -> b) -> f a -> f b }" ["map"],
            check "effectful-field" "structural class Box = { run : Nat ->{IO} Nat }" ["run"],
            check "unique-class" "unique[abc123] class Box = { first : Nat }" ["first"],
            check "qualified-field" "structural class Box = { value : Nat => Nat }" ["value"]
          ]
