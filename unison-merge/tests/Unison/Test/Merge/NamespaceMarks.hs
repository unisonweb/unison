module Unison.Test.Merge.NamespaceMarks (test) where

import Data.Map.Strict qualified as Map
import EasyTest
import Unison.Merge.NamespaceMarks qualified as Marks
import Unison.Merge.ThreeWay (ThreeWay (..))
import Unison.Prelude
import Unison.Syntax.Name qualified as Name

test :: Test ()
test =
  scope "merge.namespace-marks" $
    let names pairs = [(Name.unsafeParseText name, ref :: Int) | (name, ref) <- pairs]
        marks = Marks.fromNames . names
        survivors = Map.fromList . names
        apply base alice bob alive = Marks.atSurvivingNames (survivors alive) (Marks.merge (ThreeWay (marks base) (marks alice) (marks bob)))
        original = [("dictionary", 1)]
     in tests
          [ scope "all-three-way-memberships" $
              for_ [(base, alice, bob) | base <- [False, True], alice <- [False, True], bob <- [False, True]] \(base, alice, bob) -> do
                let member flag = if flag then original else []
                    expected = if alice == base then bob else alice
                expectEqual (apply (member base) (member alice) (member bob) original) (survivors (member expected)),
            scope "unilateral-unmark-survives-rename" $
              expectEqual (apply original [] [("renamed", 1)] [("renamed", 1)]) Map.empty,
            scope "renames-and-aliases-retain-existing-marks" $
              expectEqual (apply original original [("renamed", 1)] [("renamed", 1), ("alias", 1)]) (survivors [("renamed", 1), ("alias", 1)]),
            scope "marks-do-not-leak-between-namespaces" $
              expectEqual (apply original original original [("dictionary", 1), ("child.dictionary", 1)]) (survivors original),
            scope "moved-mark-is-carried-by-destination" $
              expectEqual (apply original [("child.dictionary", 1)] original [("child.dictionary", 1)]) (survivors [("child.dictionary", 1)]),
            scope "deleted-and-replaced-definitions-do-not-inherit-marks" $
              expectEqual (apply original original original [("dictionary", 2)]) Map.empty,
            scope "conflicted-name-keeps-reference-membership" $
              expectEqual (apply [] [("dictionary", 1), ("dictionary", 2)] [] [("dictionary", 2)]) (survivors [("dictionary", 2)]),
            scope "independent-nested-marks-survive" $
              expectEqual (apply [] [("a.x", 1)] [("b.y", 2)] [("a.x", 1), ("b.y", 2)]) (survivors [("a.x", 1), ("b.y", 2)])
          ]
