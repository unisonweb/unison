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
-- * word 0, the header: the element kind in the low two bits, the length
--   in elements above them;
-- * for Floats, Ints and Nats, element @i@ is word @1 + i@ (a Float as its
--   IEEE bits);
-- * for Bits, element @i@ is bit @i mod 64@ of word @1 + i / 64@. The bits
--   of the last word past the length are always zero, so whole words can
--   be counted and compared.
--
-- Keeping the kind and length inside the array makes the value one
-- pointer, as for the other byte arrays, and lets C code find everything
-- from the array's address.
module Unison.Runtime.PrimArray
  ( Kind (..),
    MPrimArr (..),
    PrimArr (..),
    kindCode,
    kindFromCode,
    sizeInWords,
    new,
    newUninit,
    newPinnedUninit,
    kind,
    size,
    ikind,
    isize,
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
    retag,
    fromWordBytes,
    toWordBytes,
    elemsWords,
    fromWords,
    sameMPrimArr,
    ArrList (..),
    arrList,
    arrPayload,
  )
where

import Control.Monad (forM_, when)
import Control.Monad.Primitive (RealWorld)
import Data.Bits
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Unsafe qualified as BS
import Data.Primitive.ByteArray
import Data.Word (Word64, Word8, byteSwap64)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (pokeByteOff)
import GHC.ByteOrder (ByteOrder (..), targetByteOrder)
import GHC.Exts (Int (..), MutableArray#, newArray#, writeArray#)
import GHC.IO (IO (..))
import System.IO.Unsafe (unsafePerformIO)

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

-- | A mutable packed array. A newtype, so that its foreign wrapper is told
-- apart from a plain @MutableByteArray@.
newtype MPrimArr = MPrimArr (MutableByteArray RealWorld)

-- | An immutable packed array.
newtype PrimArr = PrimArr ByteArray

sameMPrimArr :: MPrimArr -> MPrimArr -> Bool
sameMPrimArr (MPrimArr a) (MPrimArr b) = sameMutableByteArray a b

-- | Words of data (not counting the header) for @n@ elements of a kind.
sizeInWords :: Kind -> Int -> Int
sizeInWords Bits n = (n + 63) `shiftR` 6
sizeInWords _ n = n

header :: Kind -> Int -> Word64
header k n = (fromIntegral n `shiftL` 2) .|. kindCode k

-- | A zero-filled array (false for Bits).
new :: Kind -> Int -> IO MPrimArr
new k n = do
  let bytes = 8 * (1 + sizeInWords k n)
  arr <- newByteArray bytes
  setByteArray arr 0 (1 + sizeInWords k n) (0 :: Word64)
  writeByteArray arr 0 (header k n)
  pure (MPrimArr arr)

-- | An array whose elements are not set: scratch that is written before
-- it is read.
newUninit :: Kind -> Int -> IO MPrimArr
newUninit k n = do
  arr <- newByteArray (8 * (1 + sizeInWords k n))
  writeByteArray arr 0 (header k n)
  pure (MPrimArr arr)

-- | An array of words (Floats, Ints or Nats) as another of those kinds,
-- in place: for scratch that nothing else holds.
retag :: Kind -> MPrimArr -> IO ()
retag k a@(MPrimArr arr) = do
  n <- size a
  writeByteArray arr 0 (header k n)

-- | 'newUninit', pinned: its address doesn't change, so code can keep it.
newPinnedUninit :: Kind -> Int -> IO MPrimArr
newPinnedUninit k n = do
  arr <- newPinnedByteArray (8 * (1 + sizeInWords k n))
  writeByteArray arr 0 (header k n)
  pure (MPrimArr arr)

hdr :: MPrimArr -> IO Word64
hdr (MPrimArr arr) = readByteArray arr 0
{-# INLINE hdr #-}

kind :: MPrimArr -> IO Kind
kind a = kindFromCode <$> hdr a

size :: MPrimArr -> IO Int
size a = fromIntegral . (`shiftR` 2) <$> hdr a

ikind :: PrimArr -> Kind
ikind (PrimArr arr) = kindFromCode (indexByteArray arr 0)

isize :: PrimArr -> Int
isize (PrimArr arr) = fromIntegral (indexByteArray arr 0 `shiftR` 2 :: Word64)

-- | Element @i@ of a Floats, Ints or Nats array, unchecked.
readWord :: MPrimArr -> Int -> IO Word64
readWord (MPrimArr arr) i = readByteArray arr (1 + i)
{-# INLINE readWord #-}

writeWord :: MPrimArr -> Int -> Word64 -> IO ()
writeWord (MPrimArr arr) i w = writeByteArray arr (1 + i) w
{-# INLINE writeWord #-}

-- | Element @i@ of a Bits array, unchecked.
readBit :: MPrimArr -> Int -> IO Bool
readBit (MPrimArr arr) i = do
  w <- readByteArray arr (1 + (i `shiftR` 6)) :: IO Word64
  pure (testBit w (i .&. 63))
{-# INLINE readBit #-}

writeBit :: MPrimArr -> Int -> Bool -> IO ()
writeBit (MPrimArr arr) i b = do
  let wi = 1 + (i `shiftR` 6)
  w <- readByteArray arr wi :: IO Word64
  writeByteArray arr wi (if b then setBit w (i .&. 63) else clearBit w (i .&. 63))
{-# INLINE writeBit #-}

-- | @copy dst dOff src sOff len@, unchecked; the ranges may overlap, as
-- for @memmove@. Both arrays have the same kind.
copy :: MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO ()
copy dst@(MPrimArr d) dOff src@(MPrimArr s) sOff len = do
  k <- kind dst
  case k of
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

-- | @fill dst dOff len w@, unchecked. For Bits, @w@ is 0 or 1.
fill :: MPrimArr -> Int -> Int -> Word64 -> IO ()
fill dst@(MPrimArr d) dOff len w = do
  k <- kind dst
  case k of
    Bits ->
      let b = w /= 0
          go i = when (i < len) $ writeBit dst (dOff + i) b >> go (i + 1)
       in go 0
    _ -> setByteArray d (1 + dOff) len w

-- | How many bits are true in @mOff .. mOff + len - 1@, unchecked.
countBits :: MPrimArr -> Int -> Int -> IO Int
countBits (MPrimArr arr) mOff len
  | len == 0 = pure 0
  | otherwise = go (mOff `shiftR` 6) 0
  where
    end = mOff + len -- exclusive
    lastW = (end - 1) `shiftR` 6
    go !wi !acc
      | wi > lastW = pure acc
      | otherwise = do
          w <- readByteArray arr (1 + wi) :: IO Word64
          let lo = max mOff (wi `shiftL` 6) - (wi `shiftL` 6)
              hi = min end ((wi + 1) `shiftL` 6) - (wi `shiftL` 6) -- exclusive, 1..64
              m
                | hi - lo == 64 = complement 0
                | otherwise = ((1 `shiftL` (hi - lo)) - 1) `shiftL` lo
          go (wi + 1) (acc + popCount (w .&. m))

-- | A copy.
freeze :: MPrimArr -> IO PrimArr
freeze (MPrimArr arr) = do
  n <- getSizeofMutableByteArray arr
  c <- newByteArray n
  copyMutableByteArray c 0 arr 0 n
  PrimArr <$> unsafeFreezeByteArray c

-- | A copy.
thaw :: PrimArr -> IO MPrimArr
thaw (PrimArr arr) = do
  let n = sizeofByteArray arr
  c <- newByteArray n
  copyByteArray c 0 arr 0 n
  pure (MPrimArr c)

unsafeFreeze :: MPrimArr -> IO PrimArr
unsafeFreeze (MPrimArr arr) = PrimArr <$> unsafeFreezeByteArray arr

unsafeThaw :: PrimArr -> IO MPrimArr
unsafeThaw (PrimArr arr) = MPrimArr <$> unsafeThawByteArray arr

-- | The words of an array of Floats, Ints or Nats as an array of another
-- of those kinds: a copy, since the kind is in the array's header.
recast :: Kind -> PrimArr -> IO PrimArr
recast k a@(PrimArr arr) = do
  let n = isize a
  m@(MPrimArr out) <- newUninit k n
  copyByteArray out 8 arr 8 (8 * n)
  unsafeFreeze m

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
toWordBytes big a@(PrimArr arr) = do
  let n = isize a
      swap = big /= (targetByteOrder == BigEndian)
  BSI.create (8 * n) \p ->
    forM_ [0 .. n - 1] \i ->
      let w = indexByteArray arr (1 + i) :: Word64
       in pokeByteOff p (8 * i) (if swap then byteSwap64 w else w)

-- | The data words of an immutable array, for serialization and hashing:
-- @size@ words for Floats, Ints and Nats, @ceil(size / 64)@ for Bits.
elemsWords :: PrimArr -> [Word64]
elemsWords a@(PrimArr arr) =
  [indexByteArray arr (1 + i) | i <- [0 .. sizeInWords (ikind a) (isize a) - 1]]

-- | The inverse of 'elemsWords'. Padding bits of a Bits array are cleared.
fromWords :: Kind -> Int -> [Word64] -> IO PrimArr
fromWords k n ws = do
  m@(MPrimArr arr) <- new k n
  let nw = sizeInWords k n
  sequence_ [writeByteArray arr (1 + i) w | (i, w) <- zip [0 .. nw - 1] ws]
  when (k == Bits && n .&. 63 /= 0) $ do
    w <- readByteArray arr nw :: IO Word64
    writeByteArray arr nw (w .&. ((1 `shiftL` (n .&. 63)) - 1))
  unsafeFreeze m
