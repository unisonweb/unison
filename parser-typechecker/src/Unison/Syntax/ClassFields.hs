-- | Recover record field names from the qualified getter references of a class.
module Unison.Syntax.ClassFields (fields) where

import Data.List (unsnoc)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.DataDeclaration qualified as DD
import Unison.DataDeclaration.Dependencies qualified as DD
import Unison.HashQualifiedPrime qualified as HQ
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.Prelude
import Unison.PrettyPrintEnv (PrettyPrintEnv)
import Unison.PrettyPrintEnv qualified as PPE
import Unison.Reference (TypeReference)
import Unison.Referent qualified as Referent
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Var qualified as Var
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
