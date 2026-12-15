module Unison.Test.Sync.Aliases (test) where

import Codec.Serialise qualified as Serialise
import Data.ByteString.Short qualified as Short
import EasyTest
import U.Codebase.Reference qualified as Ref
import U.Codebase.Sqlite.Serialization qualified as Serialization
import U.Codebase.Sqlite.Symbol (Symbol (..))
import U.Codebase.Sqlite.TypeAlias.Format qualified as Format
import U.Codebase.Type qualified as Type
import U.Codebase.TypeAlias qualified as Alias
import U.Core.ABT qualified as ABT
import U.Util.Serialization (putBytes)
import Unison.Hash (Hash (..))
import Unison.Hash32 qualified as Hash32
import Unison.Prelude
import Unison.Sync.Common qualified as Common
import Unison.Sync.EntityValidation qualified as Validation
import Unison.Sync.Types qualified as Sync

-- Validation is called on untrusted uploads before anything is persisted.
-- Invalid references and unbound parameters must return errors, not exceptions.
test :: Test ()
test = scope "sync.aliases" do
  let expected = Hash32.fromHash (Hash (Short.pack (replicate 64 0)))
      a = Symbol 0 "a"
      ref = ABT.tm () . Type.Ref
      nat :: Format.TypeAlias
      nat = Alias.TypeAliasR [] (ref (Ref.ReferenceBuiltin 0))
      identity = Alias.TypeAliasR [a] (ABT.var () a)
      entity locals alias = Sync.TAC (Sync.TypeAliasComponent locals (putBytes Serialization.putTypeAliasEntry alias))
      emptyLocals = Sync.LocalIds [] []
      natLocals = Sync.LocalIds ["Nat"] []
      validate = Validation.validateEntity expected
      rejected label alias = scope label $
        expect case validate (entity emptyLocals alias) of
          Just (Right (Sync.HashResolutionFailure _)) -> True
          _ -> False
      accepted label locals alias = scope label do
        let wire = entity locals alias
        case validate wire of
          Just (Right (Sync.EntityHashMismatch Sync.TypeAliasComponentType (Sync.HashMismatchForEntity {computed}))) ->
            expect (isNothing (Validation.validateEntity computed wire))
          _ -> crash "Expected the computed alias hash"
        let temp = Common.entityToTempEntity id wire
        expectEqual temp (Serialise.deserialise (Serialise.serialise temp))
  tests
    [ accepted "builtin-and-cbor-roundtrip" natLocals nat,
      accepted "parameter-and-cbor-roundtrip" emptyLocals identity,
      rejected "missing-text-index" nat,
      rejected "missing-hash-index" (Alias.TypeAliasR [] (ref (Ref.ReferenceDerived (Ref.Id 0 0)))),
      rejected "large-text-index" (Alias.TypeAliasR [] (ref (Ref.ReferenceBuiltin (fromIntegral (maxBound :: Word64))))),
      rejected "large-hash-index" (Alias.TypeAliasR [] (ref (Ref.ReferenceDerived (Ref.Id (fromIntegral (maxBound :: Word64)) 0)))),
      rejected "unbound-parameter" (Alias.TypeAliasR [] (ABT.var () a)),
      rejected "cycle-in-arrow" (Alias.TypeAliasR [a] (ABT.cycle () (ABT.tm () (Type.Arrow (ABT.var () a) (ABT.var () a))))),
      rejected "nested-cycle" (Alias.TypeAliasR [a] (ABT.tm () (Type.Arrow (ABT.var () a) (ABT.cycle () (ABT.var () a))))),
      accepted "shadowed-parameters" emptyLocals (Alias.TypeAliasR [a, a] (ABT.var () a)),
      scope "invalid-bytes" $
        expect case validate (Sync.TAC (Sync.TypeAliasComponent emptyLocals "\255")) of
          Just (Right (Sync.InvalidByteEncoding _ Sync.TypeAliasComponentType _)) -> True
          _ -> False
    ]
