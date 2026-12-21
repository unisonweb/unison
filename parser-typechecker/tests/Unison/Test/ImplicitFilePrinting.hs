module Unison.Test.ImplicitFilePrinting (test) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import EasyTest
import Unison.Builtin qualified as Builtin
import Unison.DataDeclaration qualified as DD
import Unison.DeclNameLookup (DeclNameLookup (..))
import Unison.FileParsers qualified as Files
import Unison.Parser.Ann (Ann, SourceRole (..), sourceRole)
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.PrettyPrintEnv qualified as PPE
import Unison.PrettyPrintEnv.Names qualified as NamesPPE
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Result qualified as Result
import Unison.Symbol (Symbol)
import Unison.Syntax.ImplicitFilePrinter qualified as Printer
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UF
import Unison.Util.Defns (Defns (..))
import Unison.Util.Pretty qualified as Pretty

test :: Test ()
test =
  scope "implicit-file-printing" $
    let parser = Parser.ParsingEnv mempty (const (pure Nothing)) Builtin.names Nothing False mempty True
        check source = case runIdentity (Parsers.parseFile "roundtrip.u" source parser) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann) of
          Left err -> crash (source <> "\n" <> show err)
          Right file ->
            let env = runIdentity (Files.computeTypecheckingEnvironment (Files.ShouldUseTndr'Yes parser) [] (const (pure Builtin.typeLookup)) file)
             in case Files.synthesizeFileWithGivens env [] file of
                  Result.Result _ (Just checked) -> pure checked
                  Result.Result notes Nothing -> crash (source <> "\n" <> show notes)
        givenNames file = Set.fromList [Name.unsafeParseVar name | (name, (ann, _, _, _, _)) <- Map.toList (UF.hashTermsId file), sourceRole ann == Just GivenBinder]
        classNames file = Set.fromList [Name.unsafeParseVar name | (name, (_, decl)) <- Map.toList (UF.dataDeclarationsId' file), sourceRole (DD.annotation decl) == Just ClassDeclaration]
        render env file =
          let types = Map.mapKeys Name.unsafeParseVar (Map.map (second Right) (UF.dataDeclarationsId' file) <> Map.map (second Left) (UF.effectDeclarationsId' file))
              constructors = Map.map (map Name.unsafeParseVar . DD.constructorVars . DD.asDataDecl . snd) types
              lookup = DeclNameLookup (Map.fromList [(ctor, name) | (name, ctors) <- Map.toList constructors, ctor <- ctors]) constructors
              terms = Map.mapKeys Name.unsafeParseVar (Map.map (\(_, _, _, body, typ) -> (body, typ)) (UF.hashTermsId file))
           in Printer.renderDefns (givenNames file) (classNames file) lookup env Set.empty (Defns terms types)
        ppe file = let env = NamesPPE.makePPE (NamesPPE.hqNamer 10 (Builtin.names <> UF.typecheckedToNames file)) NamesPPE.dontSuffixify in PPED.PrettyPrintEnvDecl env env
        roundtrip label source = scope label do
          original <- check source
          rendered <- either (crash . show) pure (render (ppe original) original)
          let text = Text.unpack (Pretty.toPlain 80 (Pretty.sep "\n\n" (Map.elems rendered.types <> Map.elems rendered.terms)))
          again <- check text
          expectEqual (Map.map (\(_, ref, _, _, _) -> ref) (UF.hashTermsId again)) (Map.map (\(_, ref, _, _, _) -> ref) (UF.hashTermsId original))
          expectEqual (Map.map fst (UF.dataDeclarationsId' again)) (Map.map fst (UF.dataDeclarationsId' original))
          expectEqual (givenNames again) (givenNames original)
          expectEqual (classNames again) (classNames original)
     in tests
          [ roundtrip "class-with-external-field-type" "structural type Token = Token\nstructural class Box = { value : Token }\ngiven box : Box = Box.Box Token.Token\nresult : Token\nresult = Box.value",
            roundtrip "given-and-result" "given dictionary : Nat = 42\nidentity : Nat => Nat\nidentity = give (x -> x)\nresult : Nat\nresult = identity",
            roundtrip "class-getters-are-not-duplicated" "structural class Box = { value : Nat }\ngiven box : Box = Box.Box 42\nresult : Nat\nresult = Box.value",
            roundtrip "qualified-class-field" "structural class Box = { value : Nat => Nat }\ngiven nat : Nat = 42\ngiven box : Box = Box.Box (give (x -> x))\nresult : Nat\nresult = Box.value",
            roundtrip "ordinary-record" "structural type Box = { value : Nat }\nbox = Box.Box 42",
            roundtrip "test-watch" "test> example = [Test.Result.Ok \"ok\"]",
            roundtrip "given-test-results-remain-a-given" "given results : [Test.Result] = [Test.Result.Ok \"ok\"]",
            scope "missing-class-getter-names-fail" do
              file <- check "structural class Box = { value : Nat }"
              let env = ppe file
                  withoutNames = env {PPED.unsuffixifiedPPE = (PPED.unsuffixifiedPPE env) {PPE.termNames = const []}}
              case render withoutNames file of
                Left name -> expectEqual name (Name.unsafeParseText "Box")
                Right _ -> crash "Class provenance silently discarded"
          ]
