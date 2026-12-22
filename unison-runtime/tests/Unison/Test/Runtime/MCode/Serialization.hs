{-# LANGUAGE OverloadedStrings #-}

-- | Round trip tests runtime serialization
module Unison.Test.Runtime.MCode.Serialization (Unison.Test.Runtime.MCode.Serialization.test) where

import Control.Monad.ST (ST, runST)
import Data.ByteString.Builder (Builder, toLazyByteString)
import Data.ByteString.Lazy (toStrict)
import Data.Primitive (Prim, PrimArray, primArrayFromList, primArrayToList)
import Data.Set qualified as Set
import EasyTest qualified as EasyTest
import GHC.Exts qualified as Exts
import Hedgehog hiding (Rec, Test, test)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Unison.Prelude
import Unison.Runtime.ANF qualified as ANF
import Unison.Runtime.Foreign.Function.Type (ForeignFunc)
import Unison.Runtime.JIT.Config qualified as JIT
import Unison.Runtime.MCode (Args (..), Arm (..), BaseFrame (..), Branch, Comb, CombIx (..), Deopt (..), FieldRef (..), FrameLayout (..), GBranch (..), GComb (..), GCombInfo (..), GInstr (..), GRef (..), GSection (..), Instr, MLit (..), Prim1, Prim2, RecordFieldMappings (..), RecordShape (..), Ref, Section, Slot (..), mkRecordShape, noNativeCell)
import Unison.Runtime.MCode.Serialize (getRecordShape, putRecordShape)
import Unison.Runtime.Machine (Combs)
import Unison.Runtime.Serialize.Get
import Unison.Runtime.Standalone (StoredCache (..), getStoredCache, putStoredCache)
import Unison.Runtime.TypeTags (PackedTag (..))
import Unison.Test.Gen
import Unison.Util.BiMap (BiMap)
import Unison.Util.BiMap qualified as BiMap
import Unison.Util.EnumContainers (EnumMap, EnumSet)
import Unison.Util.EnumContainers qualified as EC

test :: EasyTest.Test ()
test =
  void . EasyTest.scope "mcode.serialization" $ do
    success <-
      EasyTest.io $
        checkParallel $
          Group
            "roundtrip"
            [ ("SCache", sCacheRoundtrip),
              ("RecordShape", recordShapeRoundtrip)
            ]
    EasyTest.expect success

genForeignCall :: Gen ForeignFunc
genForeignCall = Gen.enumBounded

genEnumMap :: (EC.EnumKey k) => Gen k -> Gen v -> Gen (EnumMap k v)
genEnumMap genK genV = EC.mapFromList <$> Gen.list (Range.linear 0 10) ((,) <$> genK <*> genV)

genEnumSet :: Gen Word64 -> Gen (EnumSet Word64)
genEnumSet gen = EC.setFromList <$> Gen.list (Range.linear 0 10) gen

genCombs :: Gen Combs
genCombs = genEnumMap genSmallWord64 genComb

genPrimArray :: (Prim a) => Gen a -> Gen (PrimArray a)
genPrimArray gen = primArrayFromList <$> Gen.list (Range.linear 0 10) gen

genArgs :: Gen Args
genArgs =
  Gen.choice
    [ pure ZArgs,
      VArg1 <$> genSmallInt,
      VArg2 <$> genSmallInt <*> genSmallInt,
      VArgR <$> genSmallInt <*> genSmallInt,
      VArgN <$> genPrimArray genSmallInt,
      VArgV <$> genSmallInt
    ]

genCombIx :: Gen CombIx
genCombIx =
  CIx
    <$> genReference
    <*> genSmallWord64
    <*> genSmallWord64

genGRef :: Gen Ref
genGRef =
  Gen.choice
    [ Stk <$> genSmallInt,
      -- For Env, we discard the comb when serializing and replace it with the CombIx anyways, so we do
      -- the same during generation to prevent false negatives in roundtrip tests.
      do
        cix <- genCombIx
        pure $ Env cix cix,
      Dyn <$> genSmallWord64
    ]

genArm :: Gen (Arm CombIx)
genArm = Arm <$> genSmallInt <*> genSection

genBranch :: Gen Branch
genBranch =
  Gen.choice
    [ Test1 <$> genSmallWord64 <*> genArm <*> genSection,
      Test2 <$> genSmallWord64 <*> genArm <*> genSmallWord64 <*> genArm <*> genSection,
      TestW <$> genSection <*> genEnumMap genSmallWord64 genArm,
      TestT <$> genSection <*> Gen.map (Range.linear 0 10) ((,) <$> genUText <*> genSection)
    ]

genPrim1 :: Gen Prim1
genPrim1 = Gen.enumBounded

genPrim2 :: Gen Prim2
genPrim2 = Gen.enumBounded

genMLit :: Gen MLit
genMLit =
  Gen.choice
    [ MI <$> genSmallInt,
      MD <$> Gen.double (Range.linearFrac 0 100),
      MT <$> genUText,
      MM <$> genReferent,
      MY <$> genReference
    ]

genPackedTag :: Gen PackedTag
genPackedTag = PackedTag <$> genSmallWord64

genInstr :: Gen Instr
genInstr =
  Gen.choice
    [ Prim1 <$> genPrim1 <*> genSmallInt,
      Prim2 <$> genPrim2 <*> genSmallInt <*> genSmallInt,
      ForeignCall <$> Gen.bool <*> genForeignCall <*> genArgs,
      SetAff <$> genBool <*> genSmallInt <*> genSmallInt,
      Capture <$> genSmallWord64,
      Name <$> genGRef <*> genArgs,
      Info <$> Gen.string (Range.linear 0 10) Gen.alphaNum,
      Pack <$> genPackedTag <*> genArgs,
      Lit <$> genMLit,
      Print <$> genSmallInt,
      Reset
        <$> genEnumSet genSmallWord64
        <*> genSmallInt
        <*> Gen.maybe genSmallInt,
      Fork <$> genSmallInt,
      Atomically <$> genSmallInt,
      Seq <$> genArgs,
      TryForce <$> genSmallInt,
      RecPack <$> genRecordShape <*> genArgs,
      RecUnpack <$> (Exts.fromList <$> Gen.list (Range.linear 0 5) genFieldRef) <*> genSmallInt,
      RecSet <$> genFieldRef <*> genArgs
    ]

-- | Distinct field names ascending, each with a distinct number, as the
-- emitter builds them.
genRecordShape :: Gen RecordShape
genRecordShape = do
  names <- Set.toAscList <$> Gen.set (Range.linear 0 6) genSmallText
  refs <- Gen.subsequence [0 .. 50] >>= Gen.shuffle
  pure (mkRecordShape (ANF.RecordRef 0) (Exts.fromList names) (map FieldRef (take (length names) (refs ++ [51 ..]))))

genSection :: Gen Section
genSection = do
  Gen.recursive
    Gen.choice
    [ Yield <$> genArgs,
      Die <$> Gen.string (Range.linear 0 10) Gen.alphaNum,
      pure Exit
    ]
    [ App <$> Gen.bool <*> genGRef <*> genArgs,
      do
        b <- Gen.bool
        cix <- genCombIx
        args <- genArgs
        -- For Call, we discard the comb when serializing and replace it with the CombIx anyways, so we do
        -- the same during generation to prevent false negatives in roundtrip tests.
        pure $ Call b cix cix args,
      Match <$> genSmallInt <*> genBranch,
      Ins <$> genInstr <*> genSection,
      Let <$> genSection <*> genCombIx <*> genSmallInt <*> genSection <*> pure noNativeCell,
      DMatch <$> Gen.maybe genReference <*> genSmallInt <*> genBranch,
      NMatch <$> Gen.maybe genReference <*> genSmallInt <*> genBranch,
      RMatch <$> genSmallInt <*> genSection <*> genEnumMap genSmallWord64 genBranch
    ]

genCombInfo :: Gen (GCombInfo CombIx)
genCombInfo =
  LamI
    <$> Gen.int (Range.linear 0 10)
    <*> Gen.int (Range.linear 0 10)
    <*> genSection
    <*> pure noNativeCell

genComb :: Gen Comb
genComb =
  Gen.choice
    [ Comb <$> genCombInfo <*> genFrameLayout
    -- We omit cached closures from roundtrip tests since we don't currently serialize cached closure results
    -- CachedClosure
    ]

-- | A slot and a width per wide variable of an indirect let's frame, and
-- sometimes the frames the unoptimized code has there.
genFrameLayout :: Gen FrameLayout
genFrameLayout =
  FrameLayout
    <$> Gen.list (Range.linear 0 4) ((,) <$> Gen.int (Range.linear 0 10) <*> Gen.int (Range.linear 1 2))
    <*> Gen.maybe (Gen.choice [Deopt <$> Gen.list (Range.linear 1 3) genBaseFrame, Elided <$> Gen.list (Range.linear 1 3) genSlot])
    <*> Gen.int (Range.linear 0 20)
    <*> Gen.int (Range.linear 0 3)
  where
    genBaseFrame = BaseFrame <$> genSmallWord64 <*> Gen.list (Range.linear 0 4) genSlot
    genSlot =
      Gen.recursive
        Gen.choice
        [Copy <$> Gen.int (Range.linear 0 3) <*> Gen.int (Range.linear 0 10), pure Dead]
        [ PackSlot <$> genPackedTag <*> Gen.list (Range.linear 0 3) genSlot,
          RecSlot <$> genRecordShape <*> Gen.list (Range.linear 0 3) genSlot,
          SetSlot <$> genFieldRef <*> genSlot <*> genSlot
        ]

genFieldRef :: Gen FieldRef
genFieldRef = FieldRef <$> genSmallWord64

genRecordRef :: Gen ANF.RecordRef
genRecordRef = ANF.RecordRef <$> genSmallWord64

genRecordSchema :: Gen ANF.RecordSchema
genRecordSchema = ANF.RecordSchema <$> Gen.set (Range.linear 0 5) genSmallText

-- | Generated through `fromMap`, because that's the shape the codec rebuilds:
-- it stores only the forward map and derives the backward one on the way in. A
-- BiMap assembled some other way can carry a backward map that doesn't follow
-- from its forward map, and then the round trip would be testing BiMap's
-- internal invariants rather than the codec.
genBiMap :: (Ord k, Ord v) => Gen k -> Gen v -> Gen (BiMap k v)
genBiMap genK genV =
  BiMap.fromMap <$> Gen.map (Range.linear 0 10) ((,) <$> genK <*> genV)

genRecordFieldMappings :: Gen RecordFieldMappings
genRecordFieldMappings =
  RecordFieldMappings <$> genFieldRef <*> genBiMap genSmallText genFieldRef

genStoredCache :: Gen StoredCache
genStoredCache =
  SCache
    <$> (genEnumMap genSmallWord64 genCombs)
    <*> (genEnumMap genSmallWord64 genReference)
    <*> (genEnumMap genSmallWord64 genSmallWord64)
    <*> (genEnumSet genSmallWord64)
    -- don't generate inlining info for reasons below
    <*> pure (mempty, mempty)
    <*> (genEnumMap genSmallWord64 genReference)
    <*> genSmallWord64
    <*> genSmallWord64
    <*>
    -- We don't yet generate supergroups because generating valid ones is difficult.
    mempty
    <*> (Gen.map (Range.linear 0 10) ((,) <$> genReference <*> genSmallWord64))
    <*> genBiMap genRecordSchema genRecordRef
    <*> (Gen.map (Range.linear 0 10) ((,) <$> genReference <*> (Gen.set (Range.linear 0 10) genReference)))
    <*> genRecordFieldMappings
    <*> Gen.element [JIT.AllReplacements, JIT.TaggedReplacements, JIT.NoReplacements]
    <*> Gen.bool

sCacheRoundtrip :: Property
sCacheRoundtrip =
  getPutRoundtrip getStoredCache (putStoredCache) genStoredCache

-- | A shape's Eq is by field names only, so the slot arrays are compared
-- here on their own: every field must come back at the same slot.
recordShapeRoundtrip :: Property
recordShapeRoundtrip =
  property $ do
    shape <- forAll genRecordShape
    let bytes = toStrict . toLazyByteString $ putRecordShape shape
        slotsOf s = (primArrayToList (shapeKeys s), primArrayToList (shapeSlots s))
    fmap slotsOf (runST (runGetCatch getRecordShape bytes)) === Right (slotsOf shape)

getPutRoundtrip ::
  (Eq a, Show a) =>
  (forall s. Get (ST s) a) ->
  (a -> Builder) ->
  Gen a ->
  Property
getPutRoundtrip get put builder =
  property $ do
    v <- forAll builder
    let bytes = toStrict . toLazyByteString $ put v
    runST (runGetCatch get bytes) === Right v
