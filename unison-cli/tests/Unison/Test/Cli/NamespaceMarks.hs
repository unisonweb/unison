module Unison.Test.Cli.NamespaceMarks (test) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import EasyTest
import Unison.Codebase.Branch qualified as Branch
import Unison.Codebase.Classes qualified as Classes
import Unison.Codebase.Editor.NamespaceMarks qualified as NamespaceMarks
import Unison.Codebase.Givens qualified as Givens
import Unison.Codebase.Path qualified as Path
import Unison.Codebase.SourceMarks qualified as Marks
import Unison.Prelude
import Unison.Reference qualified as Reference
import Unison.Referent qualified as Referent
import Unison.Syntax.Name qualified as Name
import Unison.Util.Defns (Defns (..))

test :: Test ()
test =
  scope "cli.namespace-marks" $
    let dictionary = Reference.Builtin "dictionary"
        box = Reference.Builtin "Box"
        name = Name.unsafeParseText
        definitions = Defns (Map.singleton (name "nested.dictionary") (Referent.Ref dictionary)) (Map.singleton (name "nested.Box") box)
        (parent, termName) = Path.splitFromName (name "nested.dictionary")
        (_, typeName) = Path.splitFromName (name "nested.Box")
        source = Branch.batchUpdates [(parent, Givens.markGivenAt (Referent.Ref dictionary) termName), (parent, Classes.markClassAt box typeName)] (Branch.fromUnconflictedDefns definitions :: Branch.Branch0 Identity)
        rebuild = Marks.fromBranch . NamespaceMarks.rebuild source
     in tests
          [ scope "survivors-retain-provenance" $ expectEqual (rebuild definitions) (Marks.fromBranch source),
            scope "deleted-definitions-stay-deleted" $ expectEqual (rebuild (Defns Map.empty Map.empty)) (Defns Set.empty Set.empty),
            scope "same-namespace-renames-retain-provenance" $ do
              let renamed = Defns (Map.singleton (name "nested.renamed") (Referent.Ref dictionary)) (Map.singleton (name "nested.Renamed") box)
              expectEqual (rebuild renamed) (Defns (Set.singleton (name "nested.renamed", dictionary)) (Set.singleton (name "nested.Renamed", box))),
            scope "new-namespace-aliases-do-not-inherit-provenance" $ do
              let moved = Defns (Map.singleton (name "other.dictionary") (Referent.Ref dictionary)) (Map.singleton (name "other.Box") box)
              expectEqual (rebuild moved) (Defns Set.empty Set.empty),
            scope "replacement-references-do-not-inherit-provenance" $ do
              let replaced = Defns (Map.singleton (name "nested.dictionary") (Referent.Ref box)) (Map.singleton (name "nested.Box") dictionary)
              expectEqual (rebuild replaced) (Defns Set.empty Set.empty)
          ]
