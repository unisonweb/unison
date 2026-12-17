-- | Three-way membership merge for per-reference namespace metadata.
module Unison.Merge.NamespaceMarks (Marks, fromNames, merge, atSurvivingNames) where

import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.Merge.ThreeWay (ThreeWay (..))
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.NameSegment (NameSegment)
import Unison.Prelude

-- The parent namespace is part of the key: aliases share metadata within
-- one namespace, while the same reference in another namespace is independent.
newtype Marks r = Marks (Set ([NameSegment], r))
  deriving stock (Eq, Show)

fromNames :: (Ord r) => [(Name, r)] -> Marks r
fromNames = Marks . Set.fromList . map (first parent)

parent :: Name -> [NameSegment]
parent = NonEmpty.tail . Name.reverseSegments

-- | A unilateral change wins over the unchanged ancestor. Boolean membership
-- has no conflicting third value, so additions and removals need no tie-breaker.
merge :: (Ord r) => ThreeWay (Marks r) -> Marks r
merge ThreeWay {lca = Marks base, alice = Marks alice, bob = Marks bob} =
  Marks ((alice `Set.intersection` bob) <> (alice `Set.difference` base) <> (bob `Set.difference` base))

-- | Keep marks only on surviving references in the corresponding namespaces.
-- Same-namespace renames retain marks, deleted definitions do not reappear,
-- and aliases added in a different namespace do not acquire unrelated marks.
atSurvivingNames :: (Ord r) => Map Name r -> Marks r -> Map Name r
atSurvivingNames survivors (Marks marks) =
  Map.filterWithKey (\name ref -> Set.member (parent name, ref) marks) survivors
