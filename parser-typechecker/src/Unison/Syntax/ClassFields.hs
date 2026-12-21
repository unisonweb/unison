-- | Recover record field names from the qualified getter references of a class.
module Unison.Syntax.ClassFields (fields, parsedFields) where

import Data.List (unsnoc)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.DataDeclaration qualified as DD
import Unison.DataDeclaration.Dependencies qualified as DD
import Unison.HashQualifiedPrime qualified as HQ
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.Parser.Ann (Ann, SourceRole (ClassField), sourceRole)
import Unison.Prelude
import Unison.PrettyPrintEnv (PrettyPrintEnv)
import Unison.PrettyPrintEnv qualified as PPE
import Unison.Reference (TypeReference)
import Unison.Referent qualified as Referent
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Var qualified as Var
import Unison.Term (Term)
import Unison.Type qualified as Type
import Unison.Var (Var)
import Unison.Var qualified as Var

fields :: (Var v) => PrettyPrintEnv -> TypeReference -> Name -> DD.DataDeclaration v a -> Maybe [(Name, Type.Type v a)]
fields ppe ref typename decl = do
  [(_, constructor)] <- Just (DD.constructors decl)
  types <- Type.unArrows (snd (Type.unforall' constructor))
  (fieldTypes, _) <- unsnoc types
  guard (not (null fieldTypes))
  let vars = [Var.named ("_field" <> tShow i) | i <- [0 .. length fieldTypes - 1]]
      prefixes = typename : [HQ.toName original | (original, _) <- PPE.typeNames ppe ref]
  hashes <- DD.hashClassFieldAccessors ppe (Name.toVar typename) vars ref decl
  recovered <- for (zip vars fieldTypes) \(var, typ) -> do
    (getter, _, _) <- Map.lookup (Var.namespaced (Name.toVar typename :| [var])) hashes
    field <-
      listToMaybe
        [ suffix
        | prefix <- prefixes,
          (original, _) <- PPE.termNames ppe (Referent.fromTermReferenceId getter),
          Just suffix <- [Name.stripNamePrefix (Name.makeRelative prefix) (Name.makeRelative (HQ.toName original))],
          Name.parent suffix == Nothing
        ]
    pure (field, typ)
  guard (Set.size (Set.fromList (fst <$> recovered)) == length recovered)
  pure recovered

-- | Parsed getters have not been hashed yet. Their exact binder annotations
-- retain field order, including when the file's binding order changes.
parsedFields :: (Var v) => Name -> DD.DataDeclaration v a -> [(v, Ann, Term v Ann)] -> Maybe [(Name, Type.Type v a)]
parsedFields typename decl bindings = do
  [(_, constructor)] <- Just (DD.constructors decl)
  types <- Type.unArrows (snd (Type.unforall' constructor))
  (fieldTypes, _) <- unsnoc types
  let tagged =
        [ (index, Name.unqualified name)
        | (v, location, _) <- bindings,
          Just (ClassField index) <- [sourceRole location],
          let name = Name.unsafeParseVar v,
          Name.parent name == Just typename
        ]
      byIndex = Map.fromList tagged
  guard (not (null fieldTypes) && length tagged == Map.size byIndex)
  guard (Map.keys byIndex == [0 .. length fieldTypes - 1])
  pure (zip (Map.elems byIndex) fieldTypes)
