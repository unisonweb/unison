module Unison.Runtime.TypeTags
  ( Tag (..),
    RTag (..),
    CTag (..),
    PackedTag (..),
    packTags,
    unpackTags,
    maskTags,
    typeTag,
    builtinTypeNumber,
    isAnyTag,
    isBooleanTag,
    anyTag,
    floatTag,
    natTag,
    intTag,
    charTag,
    unitTag,
    leftTag,
    rightTag,
    noneTag,
    someTag,
    falseTag,
    trueTag,
    pairTag,
    failureTag,
    noBufTag,
    lineBufTag,
    blockBufTag,
    sizedBlockBufTag,
    readModeTag,
    writeModeTag,
    appendModeTag,
    readWriteModeTag,
    seekAbsoluteTag,
    seekRelativeTag,
    seekEndTag,
    exceptionTag,
    exceptionRaiseTag,
    stdInTag,
    stdOutTag,
    stdErrTag,
    pureEffectTag,
    seqViewElemTag,
    seqViewEmptyTag,
    mapTipTag,
    mapBinTag,
    setWrapTag,
    jsonNullTag,
    jsonBoolTag,
    jsonObjTag,
    jsonNumTag,
    jsonTextTag,
    jsonArrTag,
    jsonParseErrorTag,
    loopStepTypeNumber,
    loopStepLastId,
    loopStepEmitId,
    loopStepSkipId,
    loopStepStopId,
    loopStepEmitTag,
    loopStepSkipTag,
    loopStepLastTag,
    loopStepStopTag,
    metaTermFSplicedTag,
    metaSegmentTag,
  )
where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.List hiding (and, or)
import Data.Map qualified as Map
import U.Codebase.Reference (Reference)
import Unison.Prelude
import Unison.Runtime.Builtin.Decls qualified as Ty
import Unison.Runtime.MetaSource qualified as Meta
import Unison.Runtime.Builtin.Types (anyTypeNumber, booleanTypeNumber, builtinTypeNumbering)
import Unison.Runtime.InternalError (internalBug)
import Unison.Type qualified as Ty
import Unison.Util.EnumContainers as EC
import Prelude hiding (abs, and, or, seq)
import Prelude qualified

-- Types representing components that will go into the runtime tag of
-- a data type value. RTags correspond to references, while CTags
-- correspond to constructors.
newtype RTag = RTag Word64
  deriving stock (Eq, Ord, Show, Read)
  deriving newtype (EC.EnumKey)

newtype CTag = CTag Word16
  deriving stock (Eq, Ord, Show, Read)
  deriving newtype (EC.EnumKey)

-- | A combined tag, which is a packed representation of an RTag and a CTag
newtype PackedTag = PackedTag Word64
  deriving stock (Eq, Ord, Show, Read)
  deriving newtype (EC.EnumKey)

class Tag t where rawTag :: t -> Word64

instance Tag RTag where
  rawTag (RTag w) = w
  {-# INLINE rawTag #-}

instance Tag CTag where
  rawTag (CTag w) = fromIntegral w
  {-# INLINE rawTag #-}

packTags :: RTag -> CTag -> PackedTag
packTags (RTag rt) (CTag ct) = PackedTag (ri .|. ci)
  where
    ri = rt `shiftL` 16
    ci = fromIntegral ct

unpackTags :: PackedTag -> (RTag, CTag)
unpackTags (PackedTag w) =
  (RTag $ w `shiftR` 16, CTag . fromIntegral $ w .&. 0xFFFF)
{-# INLINE unpackTags #-}

-- Masks a packed tag to extract just the constructor tag portion
maskTags :: PackedTag -> Word64
maskTags (PackedTag w) = (w .&. 0xFFFF)

-- Extract the type tag portion of some packed tags
typeTag :: PackedTag -> Word64
typeTag (PackedTag w) = w `shiftR` 16
{-# INLINE typeTag #-}

-- | The fixed number of a builtin type ('builtinTypeNumbering'), the
-- same in every process.
builtinTypeNumber :: Reference -> Word64
builtinTypeNumber r
  | Just n <- Map.lookup r builtinTypeNumbering = n
  | otherwise = internalBug [] $ "builtinTypeNumber: not a builtin type: " ++ show r

-- | Whether a packed tag is a constructor of @Any@, or of @Boolean@: a
-- compare of the type part against a literal ('anyTypeNumber').
isAnyTag, isBooleanTag :: PackedTag -> Bool
isAnyTag t = typeTag t == anyTypeNumber
{-# INLINE isAnyTag #-}
isBooleanTag t = typeTag t == booleanTypeNumber
{-# INLINE isBooleanTag #-}

ensureRTag :: (Ord n, Show n, Num n) => String -> n -> r -> r
ensureRTag s n x
  | n > 0xFFFFFFFFFFFF =
      internalBug [] $ s ++ "@RTag: too large: " ++ show n
  | otherwise = x

ensureCTag :: (Ord n, Show n, Num n) => String -> n -> r -> r
ensureCTag s n x
  | n > 0xFFFF =
      internalBug [] $ s ++ "@CTag: too large: " ++ show n
  | otherwise = x

instance Enum RTag where
  toEnum i = ensureRTag "toEnum" i . RTag $ toEnum i
  fromEnum (RTag w) = fromEnum w

instance Enum CTag where
  toEnum i = ensureCTag "toEnum" i . CTag $ toEnum i
  fromEnum (CTag w) = fromEnum w

instance Num RTag where
  fromInteger i = ensureRTag "fromInteger" i . RTag $ fromInteger i
  (+) = internalBug [] "RTag: +"
  (*) = internalBug [] "RTag: *"
  abs = internalBug [] "RTag: abs"
  signum = internalBug [] "RTag: signum"
  negate = internalBug [] "RTag: negate"

instance Num CTag where
  fromInteger i = ensureCTag "fromInteger" i . CTag $ fromInteger i
  (+) = internalBug [] "CTag: +"
  (*) = internalBug [] "CTag: *"
  abs = internalBug [] "CTag: abs"
  signum = internalBug [] "CTag: signum"
  negate = internalBug [] "CTag: negate"

floatTag :: PackedTag
floatTag = mkSimpleTag "floatTag" Ty.floatRef

natTag :: PackedTag
natTag = mkSimpleTag "natTag" Ty.natRef

intTag :: PackedTag
intTag = mkSimpleTag "intTag" Ty.intRef

charTag :: PackedTag
charTag = mkSimpleTag "charTag" Ty.charRef

unitTag :: PackedTag
unitTag = mkSimpleTag "unitTag" Ty.unitRef

falseTag :: PackedTag
falseTag = mkEnumTag "falseTag" Ty.booleanRef 0

trueTag :: PackedTag
trueTag = mkEnumTag "trueTag" Ty.booleanRef 1

anyTag :: PackedTag
anyTag = mkEnumTag "anyTag" Ty.anyRef 0

failureTag :: PackedTag
failureTag = mkEnumTag "failureTag" Ty.failureRef 0

noneTag, someTag :: PackedTag
(noneTag, someTag)
  | [nt, st] <-
      mkTags
        "optional tags"
        Ty.optionalRef
        [Ty.noneId, Ty.someId] =
      (nt, st)
  | otherwise = internalBug [] "missing optional tags"

leftTag, rightTag :: PackedTag
(leftTag, rightTag)
  | [lt, rt] <-
      mkTags
        "either tags"
        Ty.eitherRef
        [Ty.eitherLeftId, Ty.eitherRightId] =
      (lt, rt)
  | otherwise = internalBug [] "missing either tags"

noBufTag, lineBufTag, blockBufTag, sizedBlockBufTag :: PackedTag
(noBufTag, lineBufTag, blockBufTag, sizedBlockBufTag)
  | [nt, lt, bt, st] <-
      mkTags
        "buffer mode tags"
        Ty.bufferModeRef
        [ Ty.bufferModeNoBufferingId,
          Ty.bufferModeLineBufferingId,
          Ty.bufferModeBlockBufferingId,
          Ty.bufferModeSizedBlockBufferingId
        ] =
      (nt, lt, bt, st)
  | otherwise = internalBug [] "missing buffer mode tags"

readModeTag, writeModeTag, appendModeTag, readWriteModeTag :: PackedTag
(readModeTag, writeModeTag, appendModeTag, readWriteModeTag)
  | [rt, wt, at, rwt] <-
      mkTags
        "file mode tags"
        Ty.fileModeRef
        [ Ty.fileModeReadId,
          Ty.fileModeWriteId,
          Ty.fileModeAppendId,
          Ty.fileModeReadWriteId
        ] =
      (rt, wt, at, rwt)
  | otherwise = internalBug [] "missing file mode tags"

seekAbsoluteTag, seekRelativeTag, seekEndTag :: PackedTag
(seekAbsoluteTag, seekRelativeTag, seekEndTag)
  | [at, rt, et] <-
      mkTags
        "seek mode tags"
        Ty.seekModeRef
        [ Ty.seekModeAbsoluteId,
          Ty.seekModeRelativeId,
          Ty.seekModeEndId
        ] =
      (at, rt, et)
  | otherwise = internalBug [] "missing seek mode tags"

stdInTag, stdOutTag, stdErrTag :: PackedTag
(stdInTag, stdOutTag, stdErrTag)
  | [it, ot, et] <-
      mkTags
        "standard handle tags"
        Ty.stdHandleRef
        [ Ty.stdInId,
          Ty.stdOutId,
          Ty.stdErrId
        ] =
      (it, ot, et)
  | otherwise = internalBug [] "missing standard handle tags"

exceptionTag :: Word64
exceptionRaiseTag :: PackedTag
(exceptionTag, exceptionRaiseTag)
  | Just n <- Map.lookup Ty.exceptionRef builtinTypeNumbering,
    et <- toEnum $ fromIntegral n,
    rt <- toEnum $ fromIntegral Ty.exceptionRaiseId =
      (n, packTags et rt)
  | otherwise = internalBug [] "missing Exception tag"

pairTag :: PackedTag
pairTag
  | Just n <- Map.lookup Ty.pairRef builtinTypeNumbering,
    pt <- toEnum (fromIntegral n) =
      packTags pt 0
  | otherwise = internalBug [] "missing pairTag"

seqViewEmptyTag, seqViewElemTag :: PackedTag
(seqViewEmptyTag, seqViewElemTag)
  | [emt, elt] <-
      mkTags
        "seq view tags"
        Ty.seqViewRef
        [ Ty.seqViewEmpty,
          Ty.seqViewElem
        ] =
      (emt, elt)
  | otherwise = internalBug [] "missing seq view tags"

mapTipTag, mapBinTag :: PackedTag
(mapTipTag, mapBinTag)
  | [mtt, mbt] <-
      mkTags
        "map tags"
        Ty.mapRef
        [ Ty.mapTip,
          Ty.mapBin
        ] =
      (mtt, mbt)
  | otherwise = internalBug [] "missing map tags"

setWrapTag :: PackedTag
setWrapTag
  | [swt] <-
      mkTags
        "set tag"
        Ty.setRef
        [Ty.setWrap] =
      swt
  | otherwise = internalBug [] "missing set tag"

jsonNullTag, jsonBoolTag, jsonObjTag, jsonNumTag :: PackedTag
jsonTextTag, jsonArrTag :: PackedTag
(jsonNullTag, jsonBoolTag, jsonObjTag, jsonNumTag, jsonTextTag, jsonArrTag)
  | [nlt, bot, obt, nut, txt, art] <-
      mkTags
        "json tags"
        Ty.jsonRef
        [ Ty.jsonNull,
          Ty.jsonBool,
          Ty.jsonObj,
          Ty.jsonNum,
          Ty.jsonText,
          Ty.jsonArr
        ] =
      (nlt, bot, obt, nut, txt, art)
  | otherwise = internalBug [] "missing json tags"

jsonParseErrorTag :: PackedTag
jsonParseErrorTag
  | [pet] <-
      mkTags
        "json parse error tag"
        Ty.parseErrorRef
        [Ty.jsonParseError] =
      pet
  | otherwise = internalBug [] "missing json parse error tag"

-- | A tag we use to represent the 'pure' effect case.
pureEffectTag :: PackedTag
pureEffectTag = PackedTag 0

-- | Construct a tag for a single-constructor builtin type
mkSimpleTag :: String -> Reference -> PackedTag
mkSimpleTag msg r = mkEnumTag msg r 0

mkEnumTag :: String -> Reference -> Int -> PackedTag
mkEnumTag msg r i
  | Just n <- Map.lookup r builtinTypeNumbering,
    rt <- toEnum (fromIntegral n) =
      packTags rt (toEnum i)
  | otherwise = internalBug [] $ "missing enum tag: " <> msg

mkTags :: String -> Reference -> [Word64] -> [PackedTag]
mkTags msg r cs
  | Just n <- Map.lookup r builtinTypeNumbering,
    tt <- toEnum $ fromIntegral n =
      packTags tt . toEnum . fromIntegral <$> cs
  | otherwise = internalBug [] $ "missing tag: " ++ msg

-- | The number of the type of what @Loop.transduce@'s function gives, and
-- its constructor that has a value and no state (laid out by slot:
-- "Unison.Runtime.PrimitiveArray.Lambda".fieldSlots).
loopStepTypeNumber :: Word64
loopStepTypeNumber = builtinTypeNumber Ty.loopStepRef

loopStepLastId, loopStepEmitId, loopStepSkipId, loopStepStopId :: Word64
loopStepLastId = fromIntegral Ty.loopStepLastId
loopStepEmitId = fromIntegral Ty.loopStepEmitId
loopStepSkipId = fromIntegral Ty.loopStepSkipId
loopStepStopId = fromIntegral Ty.loopStepStopId

loopStepEmitTag, loopStepSkipTag, loopStepLastTag, loopStepStopTag :: PackedTag
(loopStepEmitTag, loopStepSkipTag, loopStepLastTag, loopStepStopTag)
  | [e, s, l, t] <-
      mkTags
        "Loop.Step tags"
        Ty.loopStepRef
        [Ty.loopStepEmitId, Ty.loopStepSkipId, Ty.loopStepLastId, Ty.loopStepStopId] =
      (e, s, l, t)
  | otherwise = internalBug [] "missing Loop.Step tags"

metaSegmentTag :: PackedTag
metaSegmentTag
  | [t] <- mkTags "segment tags" Meta.segmentRef [Meta.segmentCtorId] = t
  | otherwise = internalBug [] "missing literal.Segment tag"

metaTermFSplicedTag :: PackedTag
metaTermFSplicedTag
  | [t] <- mkTags "meta TermF.Spliced tags" Meta.termFRef [Meta.termFSplicedId] = t
  | otherwise = internalBug [] "missing meta TermF.Spliced tag"
