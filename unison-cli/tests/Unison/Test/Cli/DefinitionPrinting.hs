module Unison.Test.Cli.DefinitionPrinting (test) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import EasyTest
import Unison.Builtin qualified as Builtin
import Unison.Codebase.Editor.DisplayObject (DisplayObject (..))
import Unison.Codebase.Editor.HandleInput.FormatFile qualified as Format
import Unison.Codebase.Editor.HandleInput.ShowDefinition (DefinitionPrinters (..), implicitPrinters, renderCodePrettyWith)
import Unison.Codebase.Path qualified as Path
import Unison.Codebase.SourceMarks qualified as Marks
import Unison.FileParsers qualified as Files
import Unison.Names qualified as Names
import Unison.Parser.Ann (Ann)
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Reference qualified as Reference
import Unison.Referent qualified as Referent
import Unison.Result qualified as Result
import Unison.Symbol (Symbol)
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser
import Unison.Term qualified as Term
import Unison.Type qualified as Type
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UF
import Unison.Util.Defns (Defns (..))
import Unison.Util.Pretty qualified as Pretty
import Unison.Util.Relation qualified as Relation

test :: Test ()
test =
  scope "cli.definition-printing" $
    let name = Name.unsafeParseText
        ref = Reference.Builtin
        names = Names.Names (Relation.fromList [(name n, Referent.Ref (ref n)) | n <- ["Box.get", "answer"]]) (Relation.singleton (name "Box") (ref "Box"))
        ppe = PPE.makePPE (PPE.namer names) PPE.dontSuffixify
        pped = PPED.PrettyPrintEnvDecl ppe ppe
        terms = Map.fromList [(ref n, BuiltinObject (Type.nat mempty)) | n <- ["Box.get", "answer"]]
        types = Map.singleton (ref "Box") (BuiltinObject ())
        printers :: DefinitionPrinters (Either Text)
        printers =
          DefinitionPrinters
            { term = \(_, reference, _) -> Right (Pretty.shown reference),
              typ = \_ -> Right ("class Box", Set.singleton (name "Box.get")),
              checkAlias = const (Right ()),
              inlineDoc = const True
            }
        render selected = renderCodePrettyWith selected (const True) pped terms types mempty (Defns Set.empty Set.empty)
        canonicalRoundtrip = roundtrip False
        formatRoundtrip = roundtrip True
        roundtrip formatting source = do
          let parser = Parser.ParsingEnv mempty (const (pure Nothing)) Builtin.names Nothing mempty True
              check text = case runIdentity (Parsers.parseFile "definitions.u" text parser) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann) of
                Left err -> crash (show err)
                Right file ->
                  let env = runIdentity (Files.computeTypecheckingEnvironment (Files.ShouldUseTndr'Yes parser) [] (const (pure Builtin.typeLookup)) file)
                   in case Files.synthesizeFileWithGivens env [] file of
                        Result.Result _ (Just checked) -> pure checked
                        Result.Result notes Nothing -> crash (show notes)
              references file = Set.fromList [(ref, void typ) | (_, ref, _, _, typ) <- Map.elems (UF.hashTermsId file)]
          before <- check source
          let local = PPE.makePPE (PPE.namer (UF.typecheckedToNames before <> Builtin.names)) PPE.dontSuffixify
              pped = PPED.PrettyPrintEnvDecl local local
              terms = Map.fromList [(Reference.fromId ref, UserObject (Term.ann ann body typ)) | (ann, ref, _, body, typ) <- Map.elems (UF.hashTermsId before)]
              types = Map.fromList [(Reference.fromId ref, UserObject (Right decl)) | (ref, decl) <- Map.elems (UF.dataDeclarationsId' before)]
              verify text = do
                after <- check (Text.unpack text)
                expectEqual (references before) (references after)
                expectEqual (Set.fromList (fst <$> Map.elems (UF.dataDeclarationsId' before))) (Set.fromList (fst <$> Map.elems (UF.dataDeclarationsId' after)))
                expectEqual (Marks.fromFile before) (Marks.fromFile after)
          if formatting
            then do
              parsed <- either (crash . show) pure (runIdentity (Parsers.parseFile "definitions.u" source parser))
              edits <- Format.formatFile True (\_ _ -> pure pped) 80 (Path.Absolute mempty) (Just parsed) (Just before) Nothing >>= maybe (crash "formatting failed") pure
              let text = Format.applyTextReplacements edits (Text.pack source)
              expect (not ("give " `Text.isInfixOf` text))
              verify text
            else case renderCodePrettyWith (implicitPrinters (Marks.fromFile before) pped True (const False)) (const True) pped terms types mempty (Defns Set.empty Set.empty) of
              Left err -> crash (show err)
              Right Nothing -> crash "canonical definitions disappeared"
              Right (Just (printed, _)) -> verify (Pretty.toPlain 80 printed)
     in tests
          [ scope "generated-getters-are-not-duplicated" $ case render printers of
              Left err -> crash (Text.unpack err)
              Right Nothing -> crash "no definitions were printed"
              Right (Just (printed, count)) -> do
                expectEqual count 2
                expect (not ("Box.get" `Text.isInfixOf` Pretty.toPlain 80 printed)),
            scope "type-rendering-failure-prevents-partial-output" $ case render printers {typ = \_ -> Left "missing class fields"} of
              Left err -> expectEqual err "missing class fields"
              Right _ -> crash "failed class rendering produced source",
            scope "term-rendering-failure-prevents-partial-output" $ case render printers {term = \_ -> Left "missing signature"} of
              Left err -> expectEqual err "missing signature"
              Right _ -> crash "failed term rendering produced source",
            scope "canonical-class-with-generated-getter-roundtrips" $ canonicalRoundtrip "structural class Box = { get : Nat }\ngiven box : Box = Box.Box 42\nresult : Nat\nresult = Box.get",
            scope "canonical-qualified-body-roundtrips" $ canonicalRoundtrip "f : Nat => Nat\nf = 42\ngiven dictionary : Nat = 13\nresult : Nat\nresult = f",
            scope "canonical-unique-record-keeps-identity" $ canonicalRoundtrip "unique[abc123] type Box = { value : Nat }\nbox = Box.Box 42",
            scope "format-class-without-replacing-generated-getters" $ formatRoundtrip "structural class Box = { get : Nat }\ngiven box : Box = Box.Box 42\nresult : Nat\nresult = Box.get",
            scope "format-keeps-implicit-inference-in-source" $ formatRoundtrip "f : Nat => Nat\nf = 42\ngiven dictionary : Nat = 13\nresult : Nat\nresult = f",
            scope "format-unique-class-keeps-identity" $ formatRoundtrip "unique[abc123] class Box = { get : Nat }\ngiven box : Box = Box.Box 42"
          ]
