module Unison.Test.CheckedFilePrinting (test) where

import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import EasyTest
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
import Unison.Syntax.CheckedFilePrinter qualified as Printer
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser
import Unison.Typechecker.TypeLookup qualified as TL
import Unison.UnisonFile qualified as UF
import Unison.Util.Pretty qualified as Pretty
import Unison.Util.Relation qualified as Relation
import Unison.Var qualified as Var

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
      render file = either (crash . show) (pure . Text.unpack . Pretty.toPlain 80) (Printer.render mempty (PPED.PrettyPrintEnvDecl ppe ppe) file)
      summary checked =
        ( Map.map fst (UF.dataDeclarationsId' checked),
          sort [(ref, kind, void typ) | (_, ref, kind, _, typ) <- Map.elems (UF.hashTermsId checked)],
          Set.fromList [v | (v, (a, _, _, _, _)) <- Map.toList (UF.hashTermsId checked), sourceRole a == Just GivenBinder]
        )
      roundtrip label source = scope label do
        file <- parse source
        before <- check file
        printed <- render before
        reloaded <- parse printed
        after <- check reloaded
        expectEqual (summary before) (summary after)
        expectEqual (Map.map length (UF.watches file)) (Map.map length (UF.watches reloaded))
   in scope "checked-file-printing" $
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
            roundtrip "ordinary-test-result-list-stays-ordinary" "results : [Test.Result]\nresults = []",
            roundtrip "given-test-result-list-stays-given" "given results : [Test.Result] = []",
            roundtrip "nested-delay" "result = do do 42",
            scope "added-given-does-not-reselect-a-checked-dictionary" $ do
              before <- parse "given dictionary : Nat = 42\nresult : Nat\nresult = summon" >>= check
              printed <- render before
              after <- parse (printed <> "\n\ngiven another : Nat = 13") >>= check
              let reference file = (\(_, ref, _, _, _) -> ref) <$> Map.lookup (Var.named "result") (UF.hashTermsId file)
              expect (isJust (reference before))
              expectEqual (reference before) (reference after)
          ]
