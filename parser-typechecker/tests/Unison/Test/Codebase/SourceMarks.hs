module Unison.Test.Codebase.SourceMarks (test) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import EasyTest
import Unison.Builtin qualified as Builtin
import Unison.Codebase.Branch qualified as Branch
import Unison.Codebase.BranchUtil qualified as BranchUtil
import Unison.Codebase.FileMarks qualified as FileMarks
import Unison.Codebase.Path qualified as Path
import Unison.Codebase.SourceMarks qualified as Marks
import Unison.FileParsers qualified as Files
import Unison.Name qualified as Name
import Unison.Parser.Ann (Ann)
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.Reference qualified as Reference
import Unison.Result qualified as Result
import Unison.Symbol (Symbol)
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser
import Unison.UnisonFile qualified as UF
import Unison.Util.Defns (Defns (..))

test :: Test ()
test =
  scope "codebase.source-marks" $
    let parser = Parser.ParsingEnv mempty (const (pure Nothing)) Builtin.names Nothing False mempty True
        checked source action = case runIdentity (Parsers.parseFile "marks.u" source parser) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann) of
          Left err -> crash (show err)
          Right file ->
            let env = runIdentity (Files.computeTypecheckingEnvironment (Files.ShouldUseTndr'Yes parser) [] (const (pure Builtin.typeLookup)) file)
             in case Files.synthesizeFileWithGivens env [] file of
                  Result.Result _ (Just file) -> action file
                  Result.Result notes Nothing -> crash (show notes)
        references file = bimap (fmap Reference.fromId) (fmap Reference.fromId) (UF.toDefnsIdsByName file)
        name = Name.unsafeParseText
        fixture = "namespace nested\nstructural class Box = { get : Nat }\ngiven box : Box = Box.Box 42\nordinary = 13"
     in tests
          [ scope "source-marks-select-only-declared-givens-and-classes" $ checked fixture \file ->
              expectEqual (Marks.namesFor (references file) (Marks.fromFile file)) (Defns (Set.singleton (name "nested.box")) (Set.singleton (name "nested.Box"))),
            scope "stored-namespace-provenance-matches-checked-file" $ checked fixture \file -> do
              let Defns terms types = UF.namespaceBindingsMap file
                  split = Path.splitFromName . Name.unsafeParseVar
                  adds =
                    [BranchUtil.makeAddTermName (split v) (Reference.fromId <$> ref) | (v, ref) <- Map.toList terms]
                      <> [BranchUtil.makeAddTypeName (split v) (Reference.fromId ref) | (v, ref) <- Map.toList types]
                  branch = Branch.batchUpdates (adds <> FileMarks.updates file) (Branch.empty0 :: Branch.Branch0 Identity)
              expectEqual (Marks.fromBranch branch) (Marks.fromFile file),
            scope "reused-name-does-not-transfer-a-mark" $ checked fixture \file -> do
              let defs = references file
                  other = Reference.Builtin "Replacement"
              expectEqual (Marks.namesFor (bimap (fmap (const other)) (fmap (const other)) defs) (Marks.fromFile file)) (Defns Set.empty Set.empty),
            scope "another-namespace-does-not-inherit-a-mark" $ checked fixture \file -> do
              let rename = Map.mapKeys (Name.joinDot (name "other"))
              expectEqual (Marks.namesFor (bimap rename rename (references file)) (Marks.fromFile file)) (Defns Set.empty Set.empty),
            scope "ordinary-declarations-have-no-provenance" $ checked "structural type Box = { get : Nat }\nbox = Box.Box 42" \file ->
              expectEqual (Marks.fromFile file) (Defns Set.empty Set.empty)
          ]
