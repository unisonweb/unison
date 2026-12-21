-- | Metadata updates for exact definitions in a checked source file.
module Unison.Codebase.FileMarks (updates) where

import Data.Map.Strict qualified as Map
import Unison.Codebase.Branch (Branch0)
import Unison.Codebase.Classes qualified as Classes
import Unison.Codebase.Givens qualified as Givens
import Unison.Codebase.Path (Path)
import Unison.Codebase.Path qualified as Path
import Unison.DataDeclaration qualified as DD
import Unison.Parser.Ann (Ann, SourceRole (..), sourceRole)
import Unison.Reference qualified as Reference
import Unison.Referent qualified as Referent
import Unison.Syntax.Name qualified as Name
import Unison.UnisonFile qualified as UF
import Unison.Var (Var)
import Unison.WatchKind qualified as WatchKind

-- | Append these actions after adding the file's definitions in the SAME
-- branch update. The mark operations check exact name/reference pairs, so
-- skipped or replaced definitions cannot mark an unrelated namespace entry.
-- Ordinary declarations preserve existing marks; explicit unmarking is separate.
updates :: (Var v) => UF.TypecheckedUnisonFile v Ann -> [(Path, Branch0 m -> Branch0 m)]
updates file = termMarks <> classMarks
  where
    termMarks =
      [ (parent, Givens.markGivenAt (Referent.fromTermReferenceId ref) segment)
      | (name, (ann, ref, watch, _, _)) <- Map.toList (UF.hashTermsId file),
        sourceRole ann == Just GivenBinder,
        WatchKind.watchKindShouldBeStoredInDatabase watch,
        let (parent, segment) = Path.splitFromName (Name.unsafeParseVar name)
      ]
    classMarks =
      [ (parent, Classes.markClassAt (Reference.fromId ref) segment)
      | (name, (ref, decl)) <- Map.toList (UF.dataDeclarationsId' file),
        sourceRole (DD.annotation decl) == Just ClassDeclaration,
        let (parent, segment) = Path.splitFromName (Name.unsafeParseVar name)
      ]
