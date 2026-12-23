module U.Codebase.TypeAlias.Hashing
  ( verifyTypeAliasFormatHash,
  )
where

import Data.Bitraversable (bitraverse)
import Data.Set qualified as Set
import Data.Vector qualified as Vector
import U.Codebase.HashTags
import U.Codebase.Sqlite.HashHandle (HashMismatch (..))
import U.Codebase.Sqlite.HashHandle qualified as HH
import U.Codebase.Sqlite.LocalIds qualified as LocalIds
import U.Codebase.Sqlite.Symbol qualified as S
import U.Codebase.Sqlite.TypeAlias.Format qualified as TypeAliasFormat
import U.Codebase.Type qualified as C.Type
import U.Codebase.TypeAlias qualified as C.TypeAlias
import U.Core.ABT qualified as ABT
import Unison.Hash32 qualified as Hash32
import Unison.Hashing.V2 qualified as H2
import Unison.Hashing.V2.Convert2 qualified as H2
import Unison.Prelude
import Unison.Symbol qualified as Unison
import Unison.Var qualified as Var

-- | Verify that a stored type alias hashes to its expected component hash.
--
-- Aliases are single-element components (no recursion), so this is structurally
-- simpler than 'verifyDeclFormatHash': we resolve the local refs against the
-- lookup vectors, convert to the v1 hashing representation, hash, and compare.
verifyTypeAliasFormatHash ::
  ComponentHash ->
  TypeAliasFormat.HashTypeAliasFormat ->
  Maybe HH.TypeAliasHashingError
verifyTypeAliasFormatHash (ComponentHash expected) hashFmt =
  case resolveRefs hashFmt of
    Nothing -> Just HH.TypeAliasHashResolutionFailure
    Just resolved ->
      let h2alias = H2.v2ToH2TypeAlias (C.TypeAlias.vmap symbol2to1 resolved)
          H2.ReferenceId actual _ = H2.hashTypeAlias h2alias
       in if expected == actual
            then Nothing
            else Just (HH.TypeAliasHashMismatch (HashMismatch expected actual))
  where
    symbol2to1 :: S.Symbol -> Unison.Symbol
    symbol2to1 (S.Symbol i t) = Unison.Symbol i (Var.User t)

-- | Resolve the local-id references in the body against the alias's lookup
-- vectors, producing a body with fully-qualified ('Reference') refs.
resolveRefs :: TypeAliasFormat.HashTypeAliasFormat -> Maybe (C.TypeAlias.TypeAlias S.Symbol)
resolveRefs (TypeAliasFormat.TypeAlias ids (C.TypeAlias.TypeAliasR params body)) = do
  let bound = Set.fromList params
  guard (acyclic body)
  guard (ABT.freeVars body `Set.isSubsetOf` bound)
  resolved <- C.Type.rmapM (bitraverse substText substHash) body
  pure (C.TypeAlias.TypeAliasR params resolved)
  where
    -- Type bodies never contain recursive ABT binders. The generic binary ABT
    -- decoder accepts them, but type hashing assumes they are absent.
    acyclic term = case ABT.out term of
      ABT.Cycle _ -> False
      ABT.Var _ -> True
      ABT.Abs _ nested -> acyclic nested
      ABT.Tm children -> all acyclic children
    substText (LocalIds.LocalTextId index) = lookupLocal index (LocalIds.textLookup ids)
    substHash (LocalIds.LocalDefnId index) = Hash32.toHash <$> lookupLocal index (LocalIds.defnLookup ids)
    lookupLocal index vector = do
      -- Check before converting Word64 to Int, including on 32-bit readers.
      guard (toInteger index < toInteger (Vector.length vector))
      vector Vector.!? fromIntegral index
