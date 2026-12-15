module Unison.Test.Codebase.Classes (test) where

import Data.Function ((&))
import Data.Functor.Identity (Identity)
import Data.Set qualified as Set
import EasyTest
import Unison.Codebase.Branch qualified as Branch
import Unison.Codebase.Classes qualified as Classes
import Unison.Codebase.Metadata qualified as Metadata
import Unison.Hashing.V2.Convert qualified as Hashing
import Unison.NameSegment.Internal (NameSegment (NameSegment))
import Unison.Prelude (view)
import Unison.Reference qualified as Reference
import Unison.Util.Relation qualified as Relation
import Unison.Util.Star2 qualified as Star2

test :: Test ()
test =
  scope "codebase.classes" $
    let ref = Reference.Builtin "Test.Class"
        other = Reference.Builtin "Test.Other"
        tag = Reference.Builtin "Test.UnrelatedMetadata"
        a = NameSegment "a"
        b = NameSegment "b"
        missing = NameSegment "missing"
        original :: Branch.Branch0 Identity
        original = Branch.branch0 mempty (mempty & Star2.insertD1 (ref, a) & Star2.insertD1 (ref, b) & Star2.insertD1 (other, a) & Metadata.insert (ref, tag)) mempty mempty
        marked = Classes.markClassAt ref a original
        hash = Hashing.hashBranch0
     in tests
          [ scope "aliases-share-class-mark" $ do
              expect (Classes.isClassAt ref a marked)
              expect (Classes.isClassAt ref b marked)
              expect (not (Classes.isClassAt other a marked)),
            scope "missing-pairs-are-unchanged" $ do
              expectEqual (hash (Classes.markClassAt ref missing original)) (hash original)
              expectEqual (hash (Classes.markClassAt other b original)) (hash original)
              expectEqual (hash (Classes.unmarkClassAt ref missing marked)) (hash marked),
            scope "type-identities-unchanged" $
              expectEqual (Star2.d1 (view Branch.types_ marked)) (Star2.d1 (view Branch.types_ original)),
            scope "mark-preserves-unrelated-metadata" $
              expectEqual (Relation.lookupDom ref (Star2.d2 (view Branch.types_ marked))) (Set.fromList [tag, Classes.classSentinel]),
            scope "namespace-hash-records-class-mark" $ do
              expect (hash marked /= hash original)
              expectEqual (hash (Classes.unmarkClassAt ref b marked)) (hash original),
            scope "idempotent-class-marks" $ do
              expectEqual (hash (Classes.markClassAt ref a marked)) (hash marked)
              expectEqual (hash (Classes.unmarkClassAt ref a original)) (hash original),
            scope "child-namespace-is-independent" $ do
              let parent = Branch.setChildBranch (NameSegment "child") (Branch.one marked) original
              expect (not (Classes.isClass ref parent))
              expect (Classes.isClass ref marked)
          ]
