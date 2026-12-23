-- | Exact provenance for definitions which will be rendered and rechecked.
module Unison.Codebase.SourceMarks (Marks, fromBranch, fromFile, namesFor) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.Codebase.Branch.Type (Branch0)
import Unison.Codebase.Classes qualified as Classes
import Unison.Codebase.Givens qualified as Givens
import Unison.DataDeclaration qualified as DD
import Unison.Name (Name)
import Unison.Parser.Ann (Ann, SourceRole (..), sourceRole)
import Unison.Prelude
import Unison.Reference (TermReference, TypeReference)
import Unison.Reference qualified as Reference
import Unison.Syntax.Name qualified as Name
import Unison.UnisonFile qualified as UF
import Unison.Util.Defns (Defns (..))
import Unison.Var (Var)
import Unison.WatchKind qualified as WatchKind

type Marks = Defns (Set (Name, TermReference)) (Set (Name, TypeReference))

fromBranch :: Branch0 m -> Marks
fromBranch branch = Defns (flatten (Givens.givenTermNames branch)) (flatten (Classes.classTypeNames branch))
  where
    flatten refs = Set.fromList [(name, ref) | (ref, names) <- Map.toList refs, name <- Set.toList names]

fromFile :: (Var v) => UF.TypecheckedUnisonFile v Ann -> Marks
fromFile file =
  Defns
    ( Set.fromList
        [ (Name.unsafeParseVar name, Reference.fromId ref)
        | (name, (ann, ref, watch, _, _)) <- Map.toList (UF.hashTermsId file),
          sourceRole ann == Just GivenBinder,
          WatchKind.watchKindShouldBeStoredInDatabase watch
        ]
    )
    ( Set.fromList
        [ (Name.unsafeParseVar name, Reference.fromId ref)
        | (name, (ref, decl)) <- Map.toList (UF.dataDeclarationsId' file),
          sourceRole (DD.annotation decl) == Just ClassDeclaration
        ]
    )

-- | Never transfer a mark merely because a different definition reuses a name,
-- or because the same reference has an unmarked alias in another namespace.
namesFor :: Defns (Map Name TermReference) (Map Name TypeReference) -> Marks -> Defns (Set Name) (Set Name)
namesFor definitions marks = Defns (select definitions.terms marks.terms) (select definitions.types marks.types)
  where
    select definitions marked = Map.keysSet (Map.filterWithKey (\name ref -> Set.member (name, ref) marked) definitions)
