-- | This module contains decoders for blobs stored in SQLite.
module U.Codebase.Sqlite.Decode
  ( DecodeError (..),

    -- * @object.bytes@
    decodeBranchFormat,
    decodeComponentLengthOnly,
    decodeDeclElement,
    decodeDeclElementNumConstructors,
    decodeDeclFormat,
    decodePatchFormat,
    decodeSyncDeclFormat,
    decodeSyncNamespaceFormat,
    decodeSyncPatchFormat,
    decodeSyncTermFormat,
    decodeSyncTermAndType,
    decodeSyncTypeAliasFormat,
    decodeTermElementDiscardingTerm,
    decodeTermElementDiscardingType,
    decodeTermElementWithType,
    decodeTermFormat,
    decodeTypeAliasFormat,

    -- * @temp_entity.blob@
    decodeTempCausalFormat,
    decodeTempDeclFormat,
    decodeTempNamespaceFormat,
    decodeTempPatchFormat,
    decodeTempTermFormat,
    decodeTempTypeAliasFormat,

    -- * @watch_result.result@
    decodeWatchResultFormat,

    -- * unsyncs
    unsyncTermComponent,
    unsyncDeclComponent,
    unsyncTypeAliasFormat,

    -- * helpers
    decodeTypeAliasEntry,
  )
where

import Data.Bytes.Get (runGetS)
import Data.Bytes.Get qualified as Get
import U.Codebase.Reference qualified as C.Reference
import U.Codebase.Sqlite.Branch.Format qualified as NamespaceFormat
import U.Codebase.Sqlite.Decl.Format qualified as DeclFormat
import U.Codebase.Sqlite.LocalIds (LocalIds)
import U.Codebase.Sqlite.ObjectType qualified as ObjectType
import U.Codebase.Sqlite.Patch.Format qualified as PatchFormat
import U.Codebase.Sqlite.Serialization as Serialization
import U.Codebase.Sqlite.Symbol (Symbol)
import U.Codebase.Sqlite.TempEntity qualified as TempEntity
import U.Codebase.Sqlite.Term.Format qualified as TermFormat
import U.Codebase.Sqlite.TypeAlias.Format qualified as TypeAliasFormat
import U.Util.Serialization (Get)
import U.Util.Serialization qualified as Serialization (lengthFramedArray)
import Unison.Prelude
import Unison.Sqlite

------------------------------------------------------------------------------------------------------------------------
-- Decode error

data DecodeError = DecodeError
  { decoder :: Text, -- the name of the decoder
    err :: String -- the error message
  }
  deriving stock (Show)
  deriving anyclass (SqliteExceptionReason, Exception)

getFromBytesOr :: Text -> Get a -> ByteString -> Either DecodeError a
getFromBytesOr decoder get bs = case runGetS get bs of
  Left err -> Left (DecodeError decoder err)
  Right a -> Right a

------------------------------------------------------------------------------------------------------------------------
-- object.bytes

decodeBranchFormat :: ByteString -> Either DecodeError NamespaceFormat.BranchFormat
decodeBranchFormat =
  getFromBytesOr "getBranchFormat" Serialization.getBranchFormat

-- Aliases are acyclic singletons. Their format byte is followed by local
-- IDs, so reading a framed array here would interpret those IDs as offsets.
decodeComponentLengthOnly :: ObjectType.ObjectType -> ByteString -> Either DecodeError (Maybe Word64)
decodeComponentLengthOnly = \case
  ObjectType.TypeAliasComponent -> const (Right (Just 1))
  ObjectType.TermComponent -> framed
  ObjectType.DeclComponent -> framed
  ObjectType.Namespace -> const (Right Nothing)
  ObjectType.Patch -> const (Right Nothing)
  where
    framed :: ByteString -> Either DecodeError (Maybe Word64)
    framed = getFromBytesOr "lengthFramedArray" do
      Get.skip 1
      len <- Serialization.lengthFramedArray
      when (len == 0) $ fail "Empty component"
      pure (Just len)

decodeDeclElement :: Word64 -> ByteString -> Either DecodeError (LocalIds, DeclFormat.Decl Symbol)
decodeDeclElement i =
  getFromBytesOr ("lookupDeclElement " <> tShow i) (Serialization.lookupDeclElement i)

decodeDeclElementNumConstructors :: Word64 -> ByteString -> Either DecodeError Int
decodeDeclElementNumConstructors i =
  getFromBytesOr ("lookupDeclElementNumConstructors " <> tShow i) (Serialization.lookupDeclElementNumConstructors i)

decodeDeclFormat :: ByteString -> Either DecodeError DeclFormat.DeclFormat
decodeDeclFormat =
  getFromBytesOr "getDeclFormat" Serialization.getDeclFormat

decodePatchFormat :: ByteString -> Either DecodeError PatchFormat.PatchFormat
decodePatchFormat =
  getFromBytesOr "getPatchFormat" Serialization.getPatchFormat

decodeSyncDeclFormat :: ByteString -> Either DecodeError DeclFormat.SyncDeclFormat
decodeSyncDeclFormat =
  getFromBytesOr "decomposeDeclFormat" Serialization.decomposeDeclFormat

decodeSyncNamespaceFormat :: ByteString -> Either DecodeError NamespaceFormat.SyncBranchFormat
decodeSyncNamespaceFormat =
  getFromBytesOr "decomposeNamespaceFormat" Serialization.decomposeBranchFormat

decodeSyncPatchFormat :: ByteString -> Either DecodeError PatchFormat.SyncPatchFormat
decodeSyncPatchFormat =
  getFromBytesOr "decomposePatchFormat" Serialization.decomposePatchFormat

decodeSyncTermFormat :: ByteString -> Either DecodeError TermFormat.SyncTermFormat
decodeSyncTermFormat =
  getFromBytesOr "decomposeTermFormat" Serialization.decomposeTermFormat

-- | N.B. The bytestring here is not the entire object.bytes column --
-- it's just the serialized term and type from 'TermFormat.SyncTermFormat'.
decodeSyncTermAndType :: ByteString -> Either DecodeError (TermFormat.Term, TermFormat.Type)
decodeSyncTermAndType =
  getFromBytesOr "getTermAndType" Serialization.getTermAndType

-- | N.B. The bytestring here is not the entire object.bytes column --
-- it's just the serialized decl from 'DeclFormat.SyncDeclFormat'.
decodeDecl :: ByteString -> Either DecodeError (DeclFormat.Decl Symbol)
decodeDecl =
  getFromBytesOr "getDeclElement" Serialization.getDeclElement

decodeTermFormat :: ByteString -> Either DecodeError TermFormat.TermFormat
decodeTermFormat =
  getFromBytesOr "getTermFormat" Serialization.getTermFormat

decodeTypeAliasFormat :: ByteString -> Either DecodeError TypeAliasFormat.TypeAliasFormat
decodeTypeAliasFormat =
  getFromBytesOr "getTypeAliasFormat" Serialization.getTypeAliasFormat

decodeSyncTypeAliasFormat :: ByteString -> Either DecodeError TypeAliasFormat.SyncTypeAliasFormat
decodeSyncTypeAliasFormat =
  getFromBytesOr "decomposeTypeAliasFormat" Serialization.decomposeTypeAliasFormat

decodeTermElementDiscardingTerm :: C.Reference.Pos -> ByteString -> Either DecodeError (LocalIds, TermFormat.Type)
decodeTermElementDiscardingTerm i =
  getFromBytesOr ("lookupTermElementDiscardingTerm " <> tShow i) (Serialization.lookupTermElementDiscardingTerm i)

decodeTermElementDiscardingType :: C.Reference.Pos -> ByteString -> Either DecodeError (LocalIds, TermFormat.Term)
decodeTermElementDiscardingType i =
  getFromBytesOr ("lookupTermElementDiscardingType " <> tShow i) (Serialization.lookupTermElementDiscardingType i)

decodeTermElementWithType ::
  C.Reference.Pos ->
  ByteString ->
  Either DecodeError (LocalIds, TermFormat.Term, TermFormat.Type)
decodeTermElementWithType i =
  getFromBytesOr ("lookupTermElement" <> tShow i) (Serialization.lookupTermElement i)

------------------------------------------------------------------------------------------------------------------------
-- temp_entity.blob

decodeTempCausalFormat :: ByteString -> Either DecodeError TempEntity.TempCausalFormat
decodeTempCausalFormat =
  getFromBytesOr "getTempCausalFormat" Serialization.getTempCausalFormat

decodeTempDeclFormat :: ByteString -> Either DecodeError TempEntity.TempDeclFormat
decodeTempDeclFormat =
  getFromBytesOr "getTempDeclFormat" Serialization.getTempDeclFormat

decodeTempNamespaceFormat :: ByteString -> Either DecodeError TempEntity.TempNamespaceFormat
decodeTempNamespaceFormat =
  getFromBytesOr "getTempNamespaceFormat" Serialization.getTempNamespaceFormat

decodeTempPatchFormat :: ByteString -> Either DecodeError TempEntity.TempPatchFormat
decodeTempPatchFormat =
  getFromBytesOr "getTempPatchFormat" Serialization.getTempPatchFormat

decodeTempTermFormat :: ByteString -> Either DecodeError TempEntity.TempTermFormat
decodeTempTermFormat =
  getFromBytesOr "getTempTermFormat" Serialization.getTempTermFormat

decodeTempTypeAliasFormat :: ByteString -> Either DecodeError TempEntity.TempTypeAliasFormat
decodeTempTypeAliasFormat =
  getFromBytesOr "getTempTypeAliasFormat" Serialization.getTempTypeAliasFormat

------------------------------------------------------------------------------------------------------------------------
-- watch_result.result

decodeWatchResultFormat :: ByteString -> Either DecodeError TermFormat.WatchResultFormat
decodeWatchResultFormat =
  getFromBytesOr "getWatchResultFormat" Serialization.getWatchResultFormat

------------------------------------------------------------------------------------------------------------------------
-- unsyncs

unsyncTermComponent :: (HasCallStack) => TermFormat.SyncLocallyIndexedComponent' t d -> Either DecodeError (TermFormat.LocallyIndexedComponent' t d)
unsyncTermComponent (TermFormat.SyncLocallyIndexedComponent terms) = do
  let phi (localIds, bs) = do
        (a, b) <- decodeSyncTermAndType bs
        pure $ (localIds, a, b)
  TermFormat.LocallyIndexedComponent <$> traverse phi terms

unsyncDeclComponent :: DeclFormat.SyncLocallyIndexedComponent' t d -> Either DecodeError (DeclFormat.LocallyIndexedComponent' t d)
unsyncDeclComponent (DeclFormat.SyncLocallyIndexedComponent decls) = do
  let phi (localIds, bs) = do
        decl <- decodeDecl bs
        pure (localIds, decl)
  DeclFormat.LocallyIndexedComponent <$> traverse phi decls

unsyncTypeAliasFormat ::
  TypeAliasFormat.SyncTypeAliasFormat' t d ->
  Either DecodeError (TypeAliasFormat.TypeAliasFormat' t d)
unsyncTypeAliasFormat (TypeAliasFormat.SyncTypeAlias localIds bs) = do
  entry <- decodeTypeAliasEntry bs
  pure (TypeAliasFormat.TypeAlias localIds entry)

decodeTypeAliasEntry :: ByteString -> Either DecodeError TypeAliasFormat.TypeAlias
decodeTypeAliasEntry =
  getFromBytesOr "getTypeAliasEntry" Serialization.getTypeAliasEntry
