-- | Class provenance is namespace metadata, independent of type identity.
module Unison.Codebase.Classes
  ( classSentinel,
    isClass,
    isClassAt,
    markClassAt,
    unmarkClassAt,
  )
where

import Control.Lens (over, view)
import Data.Set qualified as Set
import Unison.Codebase.Branch.Type (Branch0, types_)
import Unison.Codebase.Metadata qualified as Metadata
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
