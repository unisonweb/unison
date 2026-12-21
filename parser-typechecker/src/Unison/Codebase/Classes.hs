-- | Class provenance is namespace metadata, independent of type identity.
module Unison.Codebase.Classes
  ( classSentinel,
    isClass,
    classTypeNames,
    isClassAt,
    markClassAt,
    unmarkClassAt,
  )
where

import Control.Lens (over, view)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.Codebase.Branch.Type (Branch0, types_)
import Unison.Codebase.Branch.Type qualified as Branch
import Unison.Codebase.Metadata qualified as Metadata
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.NameSegment (NameSegment)
import Unison.Reference (TermReference, TypeReference)
import Unison.Reference qualified as Reference
import Unison.Util.Relation qualified as Relation
import Unison.Util.Star2 qualified as Star2

-- | An opaque metadata tag, not a callable builtin.
classSentinel :: TermReference
classSentinel = Reference.Builtin "Builtin.Class"

isClass :: TypeReference -> Branch0 m -> Bool
isClass r b = Set.member classSentinel (Relation.lookupDom r (Star2.d2 (view types_ b)))

isClassAt :: TypeReference -> NameSegment -> Branch0 m -> Bool
isClassAt r n b = Star2.memberD1 (r, n) (view types_ b) && isClass r b

-- | Marks apply to all aliases in this namespace. Missing name/reference
-- pairs are unchanged, and unrelated metadata is preserved.
markClassAt :: TypeReference -> NameSegment -> Branch0 m -> Branch0 m
markClassAt r n b
  | Star2.memberD1 (r, n) (view types_ b) = over types_ (Metadata.insert (r, classSentinel)) b
  | otherwise = b

unmarkClassAt :: TypeReference -> NameSegment -> Branch0 m -> Branch0 m
unmarkClassAt r n b
  | Star2.memberD1 (r, n) (view types_ b) = over types_ (Metadata.delete (r, classSentinel)) b
  | otherwise = b

-- | Retain all class aliases in their exact namespaces, including libraries.
-- Shared type identity does not transfer a mark into an unmarked namespace.
classTypeNames :: Branch0 m -> Map.Map TypeReference (Set.Set Name)
classTypeNames = go []
  where
    go prefix branch =
      Map.unionsWith Set.union $
        Map.fromListWith
          Set.union
          [ (ref, Set.singleton (Name.fromReverseSegments (segment :| prefix)))
          | (ref, segment) <- Relation.toList (Star2.d1 (view types_ branch)),
            isClass ref branch
          ]
          : [go (segment : prefix) (Branch.head child) | (segment, child) <- Map.toList (view Branch.children_ branch)]
