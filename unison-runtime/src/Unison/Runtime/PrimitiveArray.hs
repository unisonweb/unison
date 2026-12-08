{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | Packed arrays of Float, Int, Nat and Boolean: the representation of
-- @MutablePrimitiveArray g a@ and @PrimitiveArray a@
-- (docs/design/numeric.md, docs/design/numerics/plan.md).
--
-- One byte array holds a header word, then the elements:
--
-- * word 0, the header: the element kind in the low two bits, the width
--   an element is stored in in the next two ('Width': 64 bits, or fewer),
--   the length in elements above them;
-- * for Floats, Ints and Nats stored in 64 bits, element @i@ is word
--   @1 + i@ (a Float as its IEEE bits);
-- * for those stored in 32, 16 or 8 bits (storage-design.md, beside this
--   file), element @i@ is the @i@th unit of that width after the header,
--   in the machine's byte order: an Int or a Nat its low bits, a Float
--   rounded to an IEEE float of that width. The array has no bytes after
--   its last element;
-- * for Bits, element @i@ is bit @i mod 64@ of word @1 + i / 64@. The bits
--   of the last word past the length are always zero, so whole words can
--   be counted and compared.
--
-- What an element is to a program doesn't depend on its width: a read
-- widens it to the 64-bit value ('getElem'), a write narrows the value
-- ('putElem'). 'readWord' and 'writeWord' are for arrays known to be
-- stored in 64 bits ('wide').
--
-- Keeping the kind and length inside the array makes the value one
-- pointer, as for the other byte arrays, and lets C code find everything
-- from the array's address.
--
-- An array can also be a /view/: its elements are bytes another value
-- owns (a pinned buffer, a mapped file, memory from C, or another array;
-- docs/design/numerics/borrowed-arrays.md). A view's byte array is two
-- words: the header with bit 63 set ('viewBit'), then the address of its
-- first element. The view keeps its owner alive by a weak pointer whose
-- key is the view's byte array. Every reader finds an array's elements
-- with 'dataPtr' (in C, @arr_data@ in cbits/numeric/array.h); an array
-- that isn't a view is laid out as above.
--
-- Arrays are allocated pinned, so the address of any array's elements
-- stays put: a view of an array, and 'dataPtr' of one, are good for as
-- long as the array is alive.
module Unison.Runtime.PrimitiveArray
  ( Kind (..),
    Width (..),
    widthBits,
    widthBytes,
    widthOfBits,
    validWidth,
    MPrimArr (..),
    PrimArr (..),
    kindCode,
    kindFromCode,
    sizeInWords,
    new,
    newOf,
    newUninit,
    newUninitOf,
    newPinnedUninit,
    newView,
    isView,
    viewBit,
    dataPtr,
    withData,
    fromStored,
    stored,
    kind,
    size,
    width,
    wide,
    tag,
    ikind,
    isize,
    iwidth,
    getElem,
    putElem,
    igetElem,
    narrow,
    widen,
    convert,
    fromBytesLE,
    toBytesLE,
    halfFromDouble,
    doubleFromHalf,
    readWord,
    writeWord,
    readBit,
    writeBit,
    copy,
    fill,
    countBits,
    freeze,
    thaw,
    unsafeFreeze,
    unsafeThaw,
    recast,
    reinterpret,
    retag,
    fromWordBytes,
    toWordBytes,
    sameMPrimArr,
    ArrList (..),
    arrList,
    arrPayload,
  )
where

import Control.Monad (forM_, when)
import Control.Monad.Primitive (RealWorld, touch)
import Data.Bits
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Unsafe qualified as BS
import Data.Int (Int16, Int32, Int8)
import Data.Primitive.ByteArray
import Data.Word (Word16, Word32, Word64, Word8, byteSwap16, byteSwap32, byteSwap64)
import Foreign.Marshal.Utils (moveBytes)
import Foreign.Ptr (Ptr, castPtr, intPtrToPtr, plusPtr, ptrToIntPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import GHC.ByteOrder (ByteOrder (..), targetByteOrder)
import GHC.Exts (Int (..), MutableArray#, mkWeakNoFinalizer#, newArray#, writeArray#)
import GHC.Float (castDoubleToWord64, castFloatToWord32, castWord32ToFloat, castWord64ToDouble, double2Float, float2Double)
import GHC.IO (IO (..))
import System.IO.Unsafe (unsafeDupablePerformIO, unsafePerformIO)

-- | Any number of arrays as one argument of an unsafe foreign call, which
-- gets a pointer to as many pointers to the arrays' heap objects (the
-- collector can't move them while the call runs). An array's words start
-- 'arrPayload' bytes into its object.
data ArrList = ArrList (MutableArray# RealWorld (MutableByteArray# RealWorld))

-- | The list of the arrays, or of the one given when there are none.
arrList :: MPrimArr -> [MPrimArr] -> IO ArrList
arrList (MPrimArr (MutableByteArray d)) as = IO \s0 ->
  case max 1 (length as) of
    I# n -> case newArray# n d s0 of
      (# s1, m #) ->
        let fill _ [] s = s
            fill (I# i) (MPrimArr (MutableByteArray a) : rest) s = case writeArray# m i a s of s' -> fill (I# i + 1) rest s'
         in case fill 0 as s1 of s2 -> (# s2, ArrList m #)

foreign import ccall unsafe "unison_numeric_arr_payload" c_arr_payload :: IO Int

-- | Where an array's bytes start in its heap object.
arrPayload :: Int
arrPayload = unsafePerformIO c_arr_payload
{-# NOINLINE arrPayload #-}

data Kind = Floats | Ints | Nats | Bits
  deriving (Eq, Ord, Show, Enum, Bounded)

kindCode :: Kind -> Word64
kindCode = fromIntegral . fromEnum

kindFromCode :: Word64 -> Kind
kindFromCode w = toEnum (fromIntegral (w .&. 3))

-- | How many bits an element is stored in. Bits arrays are W64 (their
-- words are).
data Width = W64 | W32 | W16 | W8
  deriving (Eq, Ord, Show, Enum, Bounded)

widthBits :: Width -> Int
widthBits = \case W64 -> 64; W32 -> 32; W16 -> 16; W8 -> 8

widthBytes :: Width -> Int
widthBytes w = widthBits w `shiftR` 3

widthOfBits :: Word64 -> Maybe Width
widthOfBits = \case 64 -> Just W64; 32 -> Just W32; 16 -> Just W16; 8 -> Just W8; _ -> Nothing

-- | The widths a kind's elements can be stored in.
validWidth :: Kind -> Width -> Bool
validWidth Bits w = w == W64
validWidth Floats w = w /= W8
validWidth _ _ = True

widthFromHeader :: Word64 -> Width
widthFromHeader h = toEnum (fromIntegral ((h `shiftR` 2) .&. 3))

-- | A mutable packed array. A newtype, so that its foreign wrapper is told
-- apart from a plain @MutableByteArray@.
newtype MPrimArr = MPrimArr (MutableByteArray RealWorld)

-- | An immutable packed array.
newtype PrimArr = PrimArr ByteArray

sameMPrimArr :: MPrimArr -> MPrimArr -> Bool
sameMPrimArr (MPrimArr a) (MPrimArr b) = sameMutableByteArray a b

-- | Words of data (not counting the header) for @n@ elements of a kind
-- stored in 64 bits.
sizeInWords :: Kind -> Int -> Int
sizeInWords Bits n = (n + 63) `shiftR` 6
sizeInWords _ n = n

-- | Bytes of data (not counting the header) for @n@ elements.
dataBytes :: Kind -> Width -> Int -> Int
dataBytes Bits _ n = 8 * ((n + 63) `shiftR` 6)
dataBytes _ w n = n * widthBytes w

header :: Kind -> Width -> Int -> Word64
header k w n = (fromIntegral n `shiftL` 4) .|. (fromIntegral (fromEnum w) `shiftL` 2) .|. kindCode k

-- | The header's bit that says the array is a view.
viewBit :: Word64
viewBit = 1 `shiftL` 63

-- | The length a header gives.
headerSize :: Word64 -> Int
headerSize h = fromIntegral ((h .&. complement viewBit) `shiftR` 4)
{-# INLINE headerSize #-}

-- | A zero-filled array (false for Bits), its elements stored in 64 bits.
new :: Kind -> Int -> IO MPrimArr
new k = newOf k W64

-- | A zero-filled array of elements stored in the width.
newOf :: Kind -> Width -> Int -> IO MPrimArr
newOf k w n = do
  let bytes = dataBytes k w n
  arr <- newPinnedByteArray (8 + bytes)
  setByteArray arr 8 bytes (0 :: Word8)
  writeByteArray arr 0 (header k w n)
  pure (MPrimArr arr)

-- | An array whose elements are not set: scratch that is written before
-- it is read.
newUninit :: Kind -> Int -> IO MPrimArr
newUninit k = newUninitOf k W64

newUninitOf :: Kind -> Width -> Int -> IO MPrimArr
newUninitOf k w n = do
  arr <- newPinnedByteArray (8 + dataBytes k w n)
  writeByteArray arr 0 (header k w n)
  pure (MPrimArr arr)

-- | An array of words (Floats, Ints or Nats stored in 64 bits) as another
-- of those kinds, in place: for scratch that nothing else holds.
retag :: Kind -> MPrimArr -> IO ()
retag k a@(MPrimArr arr) = do
  n <- size a
  writeByteArray arr 0 (header k W64 n)

-- | 'newUninit' (every array is pinned: its address doesn't change, so
-- code can keep it).
newPinnedUninit :: Kind -> Int -> IO MPrimArr
newPinnedUninit = newUninit

-- | A view: @n@ elements of the kind and width at the address, which
-- @owner@ keeps valid; the view keeps @owner@ alive.
newView :: Kind -> Width -> Int -> Ptr Word8 -> owner -> IO MPrimArr
newView k w n p owner = do
  arr@(MutableByteArray a) <- newByteArray 16
  writeByteArray arr 0 (header k w n .|. viewBit)
  writeByteArray arr 1 (fromIntegral (ptrToIntPtr p) :: Word64)
  IO \s -> case mkWeakNoFinalizer# a owner s of (# s', _ #) -> (# s', () #)
  pure (MPrimArr arr)

isView :: MPrimArr -> IO Bool
isView a = (`testBit` 63) <$> hdr a
{-# INLINE isView #-}

-- | The address of the first element: good while the array is alive
-- (see 'withData').
dataPtr :: MPrimArr -> IO (Ptr Word8)
dataPtr a@(MPrimArr arr) = do
  h <- hdr a
  if testBit h 63
    then viewAddr arr
    else pure (mutableByteArrayContents arr `plusPtr` 8)
{-# INLINE dataPtr #-}

viewAddr :: MutableByteArray RealWorld -> IO (Ptr Word8)
viewAddr arr = (\w -> intPtrToPtr (fromIntegral (w :: Word64))) <$> readByteArray arr 1
{-# INLINE viewAddr #-}

-- | 'dataPtr', with the array kept alive while the action runs.
withData :: MPrimArr -> (Ptr Word8 -> IO r) -> IO r
withData a@(MPrimArr arr) f = do
  p <- dataPtr a
  r <- f p
  touch arr
  pure r
{-# INLINE withData #-}

-- | An immutable array from the bytes it is stored as (the header, then
-- the elements: what 'stored' gives), pinned.
fromStored :: ByteArray -> IO PrimArr
fromStored ba
  | isByteArrayPinned ba = pure (PrimArr ba)
  | otherwise = do
      let n = sizeofByteArray ba
      c <- newPinnedByteArray n
      copyByteArray c 0 ba 0 n
      PrimArr <$> unsafeFreezeByteArray c

-- | The bytes an array is stored as: its header, then its elements (a
-- view's elements copied after a header without the view bit).
stored :: PrimArr -> IO ByteArray
stored a@(PrimArr ba)
  | testBit (indexByteArray ba 0 :: Word64) 63 = do
      MPrimArr c <- unsafeThaw a >>= freezeOwned
      unsafeFreezeByteArray c
  | otherwise = pure ba
  where
    freezeOwned m = do
      PrimArr f <- freeze m
      MPrimArr <$> unsafeThawByteArray f

hdr :: MPrimArr -> IO Word64
hdr (MPrimArr arr) = readByteArray arr 0
{-# INLINE hdr #-}

kind :: MPrimArr -> IO Kind
kind a = kindFromCode <$> hdr a

size :: MPrimArr -> IO Int
size a = headerSize <$> hdr a

width :: MPrimArr -> IO Width
width a = widthFromHeader <$> hdr a

-- | Whether the elements are stored in 64 bits (as a Bits array's words
-- are): what the kernels and compiled loops over words need.
wide :: MPrimArr -> IO Bool
wide a = (\h -> h .&. 12 == 0) <$> hdr a
{-# INLINE wide #-}

-- | The kind and the width as one number below 16: what code compiled
-- for an array depends on.
tag :: MPrimArr -> IO Int
tag a = (\h -> fromIntegral (h .&. 15)) <$> hdr a

ikind :: PrimArr -> Kind
ikind (PrimArr arr) = kindFromCode (indexByteArray arr 0)

isize :: PrimArr -> Int
isize (PrimArr arr) = headerSize (indexByteArray arr 0)

iwidth :: PrimArr -> Width
iwidth (PrimArr arr) = widthFromHeader (indexByteArray arr 0)

-- | What is stored for a value's word in a width: the low bits of an Int
-- or a Nat; a Float rounded to the nearest float of the width, once
-- (ties to even; a NaN stays one).
narrow :: Kind -> Width -> Word64 -> Word64
narrow _ W64 w = w
narrow Floats W32 w = fromIntegral (castFloatToWord32 (double2Float (castWord64ToDouble w)))
narrow Floats _ w = fromIntegral (halfFromDouble w)
narrow _ W32 w = w .&. 0xffffffff
narrow _ W16 w = w .&. 0xffff
narrow _ W8 w = w .&. 0xff
{-# INLINE narrow #-}

-- | The value's word for what is stored: a Nat's bits extended with
-- zeros, an Int's with its sign, a Float widened (exactly).
widen :: Kind -> Width -> Word64 -> Word64
widen _ W64 w = w
widen Floats W32 w = castDoubleToWord64 (float2Double (castWord32ToFloat (fromIntegral w)))
widen Floats _ w = doubleFromHalf (fromIntegral w)
widen Ints W32 w = fromIntegral (fromIntegral w :: Int32)
widen Ints W16 w = fromIntegral (fromIntegral w :: Int16)
widen Ints W8 w = fromIntegral (fromIntegral w :: Int8)
widen _ _ w = w
{-# INLINE widen #-}

-- | A Float's bits as the nearest IEEE binary16 (ties to even), rounded
-- once: by way of a 32-bit float some values round twice, to another
-- answer. Too large is an infinity, a NaN a quiet NaN with the top of
-- its payload.
halfFromDouble :: Word64 -> Word16
halfFromDouble w
  | e == 0x7ff = sign .|. (if m == 0 then 0x7c00 else 0x7e00 .|. fromIntegral (m `shiftR` 42))
  | e == 0 = sign -- below 2^-1022: zero
  | he >= 31 = sign .|. 0x7c00
  | he >= 1 = sign .|. fromIntegral ((fromIntegral he `shiftL` 10 .|. (m `shiftR` 42)) + up 42 m)
  | sh >= 64 = sign
  | otherwise = sign .|. fromIntegral ((sig `shiftR` sh) + up sh sig)
  where
    sign = fromIntegral (w `shiftR` 48) .&. 0x8000 :: Word16
    e = fromIntegral ((w `shiftR` 52) .&. 0x7ff) :: Int
    m = w .&. 0x000fffffffffffff
    sig = m .|. 0x0010000000000000
    -- the binary16 exponent field, were the value normal there
    he = e - 1023 + 15
    -- a subnormal: so many bits of the significand are below its last
    sh = 43 - he
    -- 1 if the bits of x below position s round the rest up
    up s x =
      let rest = x .&. ((1 `shiftL` s) - 1)
          half = 1 `shiftL` (s - 1) :: Word64
       in if rest > half || (rest == half && testBit x s) then 1 else 0 :: Word64

-- | The Float (its bits) an IEEE binary16 is, exactly; a NaN is quiet.
doubleFromHalf :: Word16 -> Word64
doubleFromHalf h
  | e == 31 = sign .|. 0x7ff0000000000000 .|. (if m == 0 then 0 else 0x0008000000000000 .|. (m `shiftL` 42))
  | e == 0 = sign .|. castDoubleToWord64 (fromIntegral m * 5.9604644775390625e-8) -- m * 2^-24
  | otherwise = sign .|. (fromIntegral (e - 15 + 1023) `shiftL` 52) .|. (m `shiftL` 42)
  where
    sign = fromIntegral (h .&. 0x8000) `shiftL` 48 :: Word64
    e = fromIntegral ((h `shiftR` 10) .&. 31) :: Int
    m = fromIntegral (h .&. 0x3ff) :: Word64

-- | Element @i@ as its value's word, unchecked, whatever it is stored
-- in: the bits of a Float, Int or Nat, 0 or 1 for a Boolean.
getElem :: MPrimArr -> Int -> IO Word64
getElem a@(MPrimArr arr) i = do
  h <- hdr a
  if testBit h 63
    then viewGet a h i
    else case h .&. 15 of
      0 -> readByteArray arr (1 + i)
      1 -> readByteArray arr (1 + i)
      2 -> readByteArray arr (1 + i)
      3 -> (\b -> if b then 1 else 0) <$> readBit a i
      t -> do
        let k = kindFromCode t
        case widthFromHeader t of
          W32 -> widen k W32 . fromIntegral <$> (readByteArray arr (2 + i) :: IO Word32)
          W16 -> widen k W16 . fromIntegral <$> (readByteArray arr (4 + i) :: IO Word16)
          _ -> widen k W8 . fromIntegral <$> (readByteArray arr (8 + i) :: IO Word8)
{-# INLINE getElem #-}

-- | Sets element @i@ from its value's word, narrowed to what the array
-- stores; unchecked.
putElem :: MPrimArr -> Int -> Word64 -> IO ()
putElem a@(MPrimArr arr) i w = do
  h <- hdr a
  if testBit h 63
    then viewPut a h i w
    else case h .&. 15 of
      0 -> writeByteArray arr (1 + i) w
      1 -> writeByteArray arr (1 + i) w
      2 -> writeByteArray arr (1 + i) w
      3 -> writeBit a i (w /= 0)
      t -> do
        let k = kindFromCode t
        case widthFromHeader t of
          W32 -> writeByteArray arr (2 + i) (fromIntegral (narrow k W32 w) :: Word32)
          W16 -> writeByteArray arr (4 + i) (fromIntegral (narrow k W16 w) :: Word16)
          _ -> writeByteArray arr (8 + i) (fromIntegral (narrow k W8 w) :: Word8)
{-# INLINE putElem #-}

-- | Element @i@ of a view, as 'getElem' gives it.
viewGet :: MPrimArr -> Word64 -> Int -> IO Word64
viewGet a h i = withData a \p -> case h .&. 15 of
  3 -> (\w -> if testBit (w :: Word64) (i .&. 63) then 1 else 0) <$> peekByteOff p (8 * (i `shiftR` 6))
  t -> do
    let k = kindFromCode t
    case widthFromHeader t of
      W64 -> peekByteOff p (8 * i)
      W32 -> widen k W32 . fromIntegral <$> (peekByteOff p (4 * i) :: IO Word32)
      W16 -> widen k W16 . fromIntegral <$> (peekByteOff p (2 * i) :: IO Word16)
      W8 -> widen k W8 . fromIntegral <$> (peekByteOff p i :: IO Word8)

-- | Sets element @i@ of a view, as 'putElem' does.
viewPut :: MPrimArr -> Word64 -> Int -> Word64 -> IO ()
viewPut a h i w = withData a \p -> case h .&. 15 of
  3 -> do
    let o = 8 * (i `shiftR` 6)
    x <- peekByteOff p o :: IO Word64
    pokeByteOff p o (if w /= 0 then setBit x (i .&. 63) else clearBit x (i .&. 63))
  t -> do
    let k = kindFromCode t
    case widthFromHeader t of
      W64 -> pokeByteOff p (8 * i) w
      W32 -> pokeByteOff p (4 * i) (fromIntegral (narrow k W32 w) :: Word32)
      W16 -> pokeByteOff p (2 * i) (fromIntegral (narrow k W16 w) :: Word16)
      W8 -> pokeByteOff p i (fromIntegral (narrow k W8 w) :: Word8)

-- | 'getElem' of an immutable array.
igetElem :: PrimArr -> Int -> Word64
igetElem a@(PrimArr arr) i
  | testBit (indexByteArray arr 0 :: Word64) 63 =
      unsafeDupablePerformIO (unsafeThaw a >>= \m -> getElem m i)
  | otherwise = case (ikind a, iwidth a) of
      (Bits, _) -> if testBit (indexByteArray arr (1 + (i `shiftR` 6)) :: Word64) (i .&. 63) then 1 else 0
      (_, W64) -> indexByteArray arr (1 + i)
      (k, W32) -> widen k W32 (fromIntegral (indexByteArray arr (2 + i) :: Word32))
      (k, W16) -> widen k W16 (fromIntegral (indexByteArray arr (4 + i) :: Word16))
      (k, W8) -> widen k W8 (fromIntegral (indexByteArray arr (8 + i) :: Word8))

-- | Element @i@ of a Floats, Ints or Nats array stored in 64 bits,
-- unchecked.
readWord :: MPrimArr -> Int -> IO Word64
readWord a@(MPrimArr arr) i = do
  h <- hdr a
  if testBit h 63 then withData a \p -> peekByteOff p (8 * i) else readByteArray arr (1 + i)
{-# INLINE readWord #-}

writeWord :: MPrimArr -> Int -> Word64 -> IO ()
writeWord a@(MPrimArr arr) i w = do
  h <- hdr a
  if testBit h 63 then withData a \p -> pokeByteOff p (8 * i) w else writeByteArray arr (1 + i) w
{-# INLINE writeWord #-}

-- | Element @i@ of a Bits array, unchecked.
readBit :: MPrimArr -> Int -> IO Bool
readBit a@(MPrimArr arr) i = do
  h <- hdr a
  w <-
    if testBit h 63
      then withData a \p -> peekByteOff p (8 * (i `shiftR` 6))
      else readByteArray arr (1 + (i `shiftR` 6)) :: IO Word64
  pure (testBit w (i .&. 63))
{-# INLINE readBit #-}

writeBit :: MPrimArr -> Int -> Bool -> IO ()
writeBit a@(MPrimArr arr) i b = do
  h <- hdr a
  if testBit h 63
    then viewPut a h i (if b then 1 else 0)
    else do
      let wi = 1 + (i `shiftR` 6)
      w <- readByteArray arr wi :: IO Word64
      writeByteArray arr wi (if b then setBit w (i .&. 63) else clearBit w (i .&. 63))
{-# INLINE writeBit #-}

-- | @copy dst dOff src sOff len@, unchecked; the ranges may overlap, as
-- for @memmove@. Both arrays have the same kind. Between arrays stored
-- in different widths each element is converted as a write of it would.
copy :: MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO ()
copy dst@(MPrimArr d) dOff src@(MPrimArr s) sOff len = do
  k <- kind dst
  dw <- width dst
  sw <- width src
  views <- (||) <$> isView dst <*> isView src
  case k of
    _ | dw /= sw -> forM_ [0 .. len - 1] \i -> getElem src (sOff + i) >>= putElem dst (dOff + i)
    _
      | views,
        k /= Bits || (dOff .&. 63 == 0 && sOff .&. 63 == 0 && len .&. 63 == 0) ->
          let b = widthBytes dw
              (at, n) = if k == Bits then (\o -> o `shiftR` 3, len `shiftR` 3) else ((* b), b * len)
           in withData dst \dp -> withData src \sp -> moveBytes (dp `plusPtr` at dOff) (sp `plusPtr` at sOff) n
      | views ->
          -- (bit by bit, in the order that is right if the ranges overlap)
          let go i = when (i >= 0) $ readBit src (sOff + i) >>= writeBit dst (dOff + i) >> go (i - 1)
              up i = when (i < len) $ readBit src (sOff + i) >>= writeBit dst (dOff + i) >> up (i + 1)
           in if dOff > sOff then go (len - 1) else up 0
    _
      | dw /= W64 ->
          let b = widthBytes dw
           in copyMutableByteArray d (8 + b * dOff) s (8 + b * sOff) (b * len)
    Bits
      -- whole words when both offsets are on word boundaries
      | dOff .&. 63 == 0 && sOff .&. 63 == 0 && len .&. 63 == 0 ->
          copyMutableByteArray d (8 * (1 + dOff `shiftR` 6)) s (8 * (1 + sOff `shiftR` 6)) (len `shiftR` 3)
      | sameMutableByteArray d s && dOff > sOff ->
          let go i = when (i >= 0) $ readBit src (sOff + i) >>= writeBit dst (dOff + i) >> go (i - 1)
           in go (len - 1)
      | otherwise ->
          let go i = when (i < len) $ readBit src (sOff + i) >>= writeBit dst (dOff + i) >> go (i + 1)
           in go 0
    _ -> copyMutableByteArray d (8 * (1 + dOff)) s (8 * (1 + sOff)) (8 * len)

-- | @fill dst dOff len w@, unchecked: @w@ is the value's word (0 or 1
-- for Bits), narrowed to what the array stores.
fill :: MPrimArr -> Int -> Int -> Word64 -> IO ()
fill dst@(MPrimArr d) dOff len w = do
  k <- kind dst
  v <- isView dst
  case k of
    _ | v -> forM_ [dOff .. dOff + len - 1] \i -> putElem dst i w
    Bits ->
      let b = w /= 0
          go i = when (i < len) $ writeBit dst (dOff + i) b >> go (i + 1)
       in go 0
    _ ->
      width dst >>= \case
        W64 -> setByteArray d (1 + dOff) len w
        W32 -> setByteArray d (2 + dOff) len (fromIntegral (narrow k W32 w) :: Word32)
        W16 -> setByteArray d (4 + dOff) len (fromIntegral (narrow k W16 w) :: Word16)
        W8 -> setByteArray d (8 + dOff) len (fromIntegral (narrow k W8 w) :: Word8)

-- | How many bits are true in @mOff .. mOff + len - 1@, unchecked.
countBits :: MPrimArr -> Int -> Int -> IO Int
countBits a mOff len
  | len == 0 = pure 0
  | otherwise = go (mOff `shiftR` 6) 0
  where
    end = mOff + len -- exclusive
    lastW = (end - 1) `shiftR` 6
    go !wi !acc
      | wi > lastW = pure acc
      | otherwise = do
          w <- readWord a wi
          let lo = max mOff (wi `shiftL` 6) - (wi `shiftL` 6)
              hi = min end ((wi + 1) `shiftL` 6) - (wi `shiftL` 6) -- exclusive, 1..64
              m
                | hi - lo == 64 = complement 0
                | otherwise = ((1 `shiftL` (hi - lo)) - 1) `shiftL` lo
          go (wi + 1) (acc + popCount (w .&. m))

-- | A copy (of a view, an array of its own).
freeze :: MPrimArr -> IO PrimArr
freeze a = copyOwned a >>= unsafeFreeze

-- | A copy (of a view, an array of its own).
thaw :: PrimArr -> IO MPrimArr
thaw a = unsafeThaw a >>= copyOwned

-- | An array of its own with the same header and elements.
copyOwned :: MPrimArr -> IO MPrimArr
copyOwned a@(MPrimArr arr) = do
  h <- hdr a
  if testBit h 63
    then do
      let k = kindFromCode h
          w = widthFromHeader h
          n = headerSize h
      m <- newUninitOf k w n
      when (k == Bits && n .&. 63 /= 0) $ writeWord m (sizeInWords k n - 1) 0
      copy m 0 a 0 n
      pure m
    else do
      n <- getSizeofMutableByteArray arr
      c <- newPinnedByteArray n
      copyMutableByteArray c 0 arr 0 n
      pure (MPrimArr c)

unsafeFreeze :: MPrimArr -> IO PrimArr
unsafeFreeze (MPrimArr arr) = PrimArr <$> unsafeFreezeByteArray arr

unsafeThaw :: PrimArr -> IO MPrimArr
unsafeThaw (PrimArr arr) = MPrimArr <$> unsafeThawByteArray arr

-- | The elements' bits (a Float's IEEE bits, an Int's two's complement)
-- as another of Floats, Ints and Nats, at the same width: a view of the
-- same bytes. (The caller sees that the kind has the width: there are no
-- 8-bit Floats.)
reinterpret :: Kind -> MPrimArr -> IO MPrimArr
reinterpret k a@(MPrimArr arr) = do
  h <- hdr a
  let w = widthFromHeader h
      n = headerSize h
  if testBit h 63 || isMutableByteArrayPinned arr
    then dataPtr a >>= \p -> newView k w n p a
    else do
      -- (every array is allocated pinned; one that isn't is copied)
      m <- newUninitOf k w n
      withData m \p -> copyMutableByteArrayToPtr p arr 8 (dataBytes k w n)
      pure m

-- | 'reinterpret' of an immutable array.
recast :: Kind -> PrimArr -> IO PrimArr
recast k a = unsafeThaw a >>= reinterpret k >>= unsafeFreeze

-- | The same elements stored in another width, each as a write of it
-- would store it.
convert :: Width -> PrimArr -> IO PrimArr
convert w a
  | iwidth a == w = pure a
  | otherwise = do
      let n = isize a
      m <- newUninitOf (ikind a) w n
      forM_ [0 .. n - 1] \i -> putElem m i (igetElem a i)
      unsafeFreeze m

-- | An array of a width from its elements' bytes, the least significant
-- first whatever the machine (a view of them if they are pinned); Nothing
-- for a length that isn't a multiple of the width.
fromBytesLE :: Kind -> Width -> ByteArray -> IO (Maybe PrimArr)
fromBytesLE k w bs
  | len `mod` b /= 0 = pure Nothing
  -- (a pinned byte array is shared: the array is a view of it)
  | isByteArrayPinned bs && targetByteOrder == LittleEndian =
      Just <$> (newView k w (len `div` b) (byteArrayContents bs) bs >>= unsafeFreeze)
  | otherwise = do
      let n = len `div` b
      m@(MPrimArr out) <- newUninitOf k w n
      copyByteArray out 8 bs 0 len
      when (targetByteOrder == BigEndian) $ swapElems out w (8 `div` b) n
      Just <$> unsafeFreeze m
  where
    len = sizeofByteArray bs
    b = widthBytes w

-- | The elements' bytes as they are stored, the least significant first
-- whatever the machine (a Bits array's are its words').
toBytesLE :: PrimArr -> IO ByteArray
toBytesLE a0 = do
  a@(PrimArr arr) <- stored a0 >>= fromStored
  let len = sizeofByteArray arr - 8
  out <- newByteArray len
  copyByteArray out 0 arr 8 len
  when (targetByteOrder == BigEndian) $ swapElems out (iwidth a) 0 (len `div` widthBytes (iwidth a))
  unsafeFreezeByteArray out

-- @n@ elements of a width, from the @at@th, in the other byte order
swapElems :: MutableByteArray RealWorld -> Width -> Int -> Int -> IO ()
swapElems out w at n = case w of
  W64 -> forM_ [at .. at + n - 1] \i -> readByteArray out i >>= writeByteArray out i . byteSwap64
  W32 -> forM_ [at .. at + n - 1] \i -> readByteArray out i >>= writeByteArray out i . byteSwap32
  W16 -> forM_ [at .. at + n - 1] \i -> readByteArray out i >>= writeByteArray out i . byteSwap16
  W8 -> pure ()

-- | Nats from bytes, 8 to each, the most significant first (big-endian)
-- or last; Nothing for a length that isn't a multiple of 8.
fromWordBytes :: Bool -> BS.ByteString -> IO (Maybe PrimArr)
fromWordBytes big bs
  | BS.length bs `mod` 8 /= 0 = pure Nothing
  | otherwise = do
      let n = BS.length bs `div` 8
      m@(MPrimArr out) <- newUninit Nats n
      BS.unsafeUseAsCString bs \p -> copyPtrToMutableByteArray out 8 (castPtr p :: Ptr Word8) (8 * n)
      when (big /= (targetByteOrder == BigEndian)) $
        forM_ [1 .. n] \i -> readByteArray out i >>= writeByteArray out i . byteSwap64
      Just <$> unsafeFreeze m

-- | The bytes of Nats, 8 to each, the most significant first (big-endian)
-- or last.
toWordBytes :: Bool -> PrimArr -> IO BS.ByteString
toWordBytes big a = do
  let n = isize a
      swap = big /= (targetByteOrder == BigEndian)
  BSI.create (8 * n) \p ->
    forM_ [0 .. n - 1] \i ->
      let w = igetElem a i
       in pokeByteOff p (8 * i) (if swap then byteSwap64 w else w)
