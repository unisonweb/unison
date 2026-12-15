-- | Restore given/class membership after rebuilding a namespace.
module Unison.Codebase.Editor.NamespaceMarks (restore, rebuild) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.Codebase.Branch (Branch0)
import Unison.Codebase.Branch qualified as Branch
import Unison.Codebase.Classes qualified as Classes
import Unison.Codebase.Givens qualified as Givens
import Unison.Codebase.Path qualified as Path
import Unison.Merge.NamespaceMarks qualified as Marks
import Unison.Merge.ThreeWay (ThreeWay (..))
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.Prelude
import Unison.Reference (TypeReference)
import Unison.Referent (Referent)
import Unison.Referent qualified as Referent
import Unison.Util.Defns (Defns (..))
import Unison.Util.Relation qualified as Relation
import Unison.Util.Star2 qualified as Star2

-- | Apply to a namespace rebuilt from surviving definitions, whose metadata
-- was discarded. Library subtrees retain the selected library branch metadata.
restore :: forall m. (Monad m) => ThreeWay (Branch0 m) -> Defns (Map Name Referent) (Map Name TypeReference) -> Branch0 m -> Branch0 m
restore branches (Defns terms types) = Branch.batchUpdates (termActions <> typeActions)
  where
    givenMarks branch = Marks.fromNames [(name, Referent.Ref ref) | (ref, names) <- Map.toList (Givens.givenTermNames branch), name <- Set.toList names]
    surviving :: (Ord r) => (Branch0 m -> Marks.Marks r) -> Map Name r -> [(Name, r)]
    surviving collect names = Map.toList (Marks.atSurvivingNames names (Marks.merge (collect <$> branches)))
    termActions = [(parent, Givens.markGivenAt ref segment) | (name, ref) <- surviving givenMarks terms, let (parent, segment) = Path.splitFromName name]
    typeActions = [(parent, Classes.markClassAt ref segment) | (name, ref) <- surviving (Marks.fromNames . classNames []) types, let (parent, segment) = Path.splitFromName name]
    classNames prefix branch =
      [(Name.fromReverseSegments (segment :| prefix), ref) | (ref, segment) <- Relation.toList (Star2.d1 (view Branch.types_ branch)), Classes.isClass ref branch]
        <> concat [classNames (segment : prefix) (Branch.head child) | (segment, child) <- Map.toList (view Branch.children_ branch)]

-- | Rebuild a temporary refactoring branch without losing marks on surviving
-- references. Callers install their selected library subtrees afterwards.
rebuild :: (Monad m) => Branch0 m -> Defns (Map Name Referent) (Map Name TypeReference) -> Branch0 m
rebuild source definitions =
  restore (ThreeWay source source source) definitions (Branch.fromUnconflictedDefns definitions)
