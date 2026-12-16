module Unison.Test.SourceFilePrinting (test) where

import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import EasyTest
import Unison.ABT qualified as ABT
import Unison.Builtin qualified as Builtin
import Unison.Builtin.Implicits qualified as Implicits
import Unison.FileParsers qualified as Files
import Unison.Names qualified as Names
import Unison.Parser.Ann (Ann, SourceRole (..), sourceRole)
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
import Unison.Syntax.SourceFilePrinter qualified as Printer
import Unison.Term qualified as Term
import Unison.Typechecker.TypeLookup qualified as TL
import Unison.UnisonFile qualified as UF
import Unison.Util.Pretty qualified as Pretty
import Unison.Util.Relation qualified as Relation

test :: Test ()
test =
  let summon = Reference.fromId Implicits.summonReference
      (_, _, _, summonType) = Implicits.summonDefinition mempty
      names = Builtin.names <> Names.Names (Relation.fromList [(Name.unsafeParseText "summon", Referent.Ref summon)]) mempty
      ppe = PPE.makePPE (PPE.hqNamer 10 names) PPE.dontSuffixify
      parser = Parser.ParsingEnv mempty (const (pure Nothing)) names Nothing mempty True
      lookup = Builtin.typeLookup <> TL.TypeLookup (Map.singleton summon summonType) mempty mempty mempty
      parse source = either (crash . ((source <> "\n") <>) . show) pure (runIdentity (Parsers.parseFile "source-file.u" source parser) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann))
      check file =
        let env = runIdentity (Files.computeTypecheckingEnvironment (Files.ShouldUseTndr'Yes parser) [] (const (pure lookup)) file)
         in case Files.synthesizeFileWithGivens env [] file of
              Result.Result _ (Just checked) -> pure checked
              Result.Result notes Nothing -> crash (show notes)
      render file = either (crash . show) (pure . Text.unpack . Pretty.toPlain 80) (Printer.render (PPED.PrettyPrintEnvDecl ppe ppe) file)
      summary checked =
        ( Map.map fst (UF.dataDeclarationsId' checked),
          sort [(ref, kind, void typ) | (_, ref, kind, _, typ) <- Map.elems (UF.hashTermsId checked)],
          Set.fromList [v | (v, (a, _, _, _, _)) <- Map.toList (UF.hashTermsId checked), sourceRole a == Just GivenBinder]
        )
      roundtrip label source = scope label do
        file <- parse source
        before <- check file
        printed <- render file
        reloaded <- parse printed
        after <- check reloaded
        expectEqual (summary before) (summary after)
        expectEqual (Map.map length (UF.watches file)) (Map.map length (UF.watches reloaded))
      rejectsRemovedAnnotation label source = scope label do
        file <- parse source
        let remove tm = case tm of
              Term.Ann' inner _ -> inner
              _ -> tm
            rewritten = file {UF.terms = fmap (second (ABT.rebuildUp' remove)) (UF.terms file)}
        case Printer.render (PPED.PrettyPrintEnvDecl ppe ppe) rewritten of
          Left Printer.MissingGivenAnnotation {} -> ok
          Left err -> crash (show err)
          Right _ -> crash "a rewrite silently removed a given's required annotation"
   in scope "source-file-printing" $
        tests
          [ roundtrip "inference-and-given" "given dictionary : Nat = 42\nresult : Nat\nresult = summon",
            roundtrip "local-given" "result : Nat\nresult = let\n  given dictionary : Nat = 42\n  summon",
            roundtrip "explicit-dictionary" "result = give summon 13",
            roundtrip "class-and-getter" "structural class Box a = { get : a }\ngiven box : Box Nat = Box.Box 42\nresult : Nat\nresult = Box.get",
            roundtrip "unique-class" "unique[abc123] class Box = { get : Nat }\ngiven box : Box = Box.Box 42",
            roundtrip "structural-record-dictionary" "given dictionary : {value: Nat} = {value: 42}\nresult : {value: Nat}\nresult = summon",
            roundtrip "record-result-of-qualified-function" "f : Nat => {value: Nat}\nf = {value: 42}\ngiven dictionary : Nat = 13\nresult : {value: Nat}\nresult = f",
            roundtrip "polymorphic-record-result" "f : forall a. a => {value: a}\nf = {value: summon}\ngiven dictionary : Nat = 13\nresult : {value: Nat}\nresult = f",
            roundtrip "ordinary-record-with-qualified-field" "structural type Box = {value: Nat => Nat}\nbox = Box.Box (give (x -> x))",
            roundtrip "ordinary-record" "structural type Box = { value : Nat }\nbox = Box.Box 42",
            roundtrip "namespace" "namespace nested\nstructural class Box = { get : Nat }\ngiven box : Box = Box.Box 42\nresult : Nat\nresult = Box.get",
            roundtrip "ordinary-watches" "given dictionary : Nat = 42\n> (summon : Nat)\n> named = (summon : Nat)",
            roundtrip "operator-watch" "> (%%) = (42 : Nat)",
            roundtrip "multiline-watch" "given dictionary : Nat = 42\n> named = let\n  value : Nat\n  value = summon\n  value",
            roundtrip "test-watches" "test> named = []\ntest> []",
            roundtrip "run-watch" "run> do 42",
            rejectsRemovedAnnotation "rewritten-top-level-given" "given dictionary : Nat = 42",
            rejectsRemovedAnnotation "rewritten-local-given" "result = let\n  given dictionary : Nat = 42\n  dictionary",
            scope "given-watch-is-rejected" $
              for_ ["", "test", "run"] \kind ->
                case runIdentity (Parsers.parseFile "given-watch.u" (kind <> "> given dictionary : Nat = 42") parser) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann) of
                  Left err -> expect ("A given declaration cannot be a watch" `Text.isInfixOf` Text.pack (show err))
                  Right _ -> crash "given watch lost its provenance",
            scope "disabled-keyword-remains-watch-binding" $
              case runIdentity (Parsers.parseFile "ordinary-watch.u" "> given = 42" parser {Parser.allowImplicitSyntax = False}) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann) of
                Left err -> crash (show err)
                Right _ -> ok
          ]
