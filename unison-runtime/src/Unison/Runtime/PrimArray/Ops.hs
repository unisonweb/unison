{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | The operations on packed numeric arrays that take no function, and the
-- argument checks of those that do (docs/design/numeric.md). These are
-- the definitions: plain and slow, element at a time. Kernels that replace
-- them are tested against them (docs/design/numerics/plan.md).
--
-- Every operation checks all of its arguments before it writes anything:
--
-- * each slice lies inside its array;
-- * a destination is exactly one of the input ranges or disjoint from all
--   of them, except where an operation says otherwise.
module Unison.Runtime.PrimArray.Ops
  ( Failure,
    Check,
    runCheck,
    slice,
    exactOrDisjoint,
    disjoint,
    checkMap,
    checkZipWith,
    checkZipWith3,
    checkSlice,
    checkConvolve,
    checkScatterWith,
    indicesBelow,
    checkFilterIndices,
    compress,
    gather,
    gatherOr,
    bitsIndices,
    natsRange,
    SortOp (..),
    sortOp,
    sortOpReference,
    getElem,
    putElem,
  )
where

import Control.Monad (forM_, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Data.Bits (complement, shiftL, testBit, xor, (.&.))
import Data.Int (Int64)
import Data.List (sortBy)
import Data.Ord (Down (..), comparing)
import Data.Primitive.ByteArray (MutableByteArray (..))
import Data.Word (Word64)
import GHC.Exts (MutableByteArray#, RealWorld)
import Unison.Runtime.Builtin.Decls qualified as Ty
import Unison.Runtime.PrimArray (Kind (..), MPrimArr)
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.Stack (Val, pattern NatVal)
import Unison.Runtime.Stack qualified as F
import Unison.Util.Text (Text)

type Failure = F.Failure Val

type Check = ExceptT Failure IO

runCheck :: Check a -> IO (Either Failure a)
runCheck = runExceptT

outOfBounds :: Text -> Word64 -> Check a
outOfBounds name w = throwE (F.Failure Ty.arrayFailureRef (name <> ": array index out of bounds") (NatVal w))

-- | A slice of an array: the array, an offset and a length, in elements
-- (bits for Bits).
type Slice = (MPrimArr, Word64, Word64)

-- | Checks that a slice lies inside its array, without adding the offset
-- and the length (which could wrap).
slice :: Text -> Slice -> Check ()
slice name (a, off, len) = do
  n <- fromIntegral <$> lift (P.size a)
  unless (off <= n && len <= n - off) $ outOfBounds name off

overlaps :: Slice -> Slice -> Bool
overlaps (a, ao, al) (b, bo, bl) =
  P.sameMPrimArr a b && al > 0 && bl > 0 && ao < bo + bl && bo < ao + al

overlapping :: Text -> Word64 -> Check a
overlapping name w =
  throwE (F.Failure Ty.arrayFailureRef (name <> ": the destination partly overlaps an input") (NatVal w))

-- | The destination is exactly the input range, or disjoint from it.
exactOrDisjoint :: Text -> Slice -> Slice -> Check ()
exactOrDisjoint name dst@(_, dOff, dLen) src@(_, sOff, sLen) =
  when (overlaps dst src && not (dOff == sOff && dLen == sLen)) $ overlapping name dOff

-- | The destination is disjoint from the input range.
disjoint :: Text -> Slice -> Slice -> Check ()
disjoint name dst@(_, dOff, _) src =
  when (overlaps dst src) $ overlapping name dOff

-- map, scan, filter: dst dOff src sOff len
checkMap :: Text -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> Word64 -> Check ()
checkMap name dst d src s n = do
  slice name (dst, d, n)
  slice name (src, s, n)
  exactOrDisjoint name (dst, d, n) (src, s, n)

checkZipWith :: Text -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> Word64 -> Check ()
checkZipWith name dst d a ao b bo n = do
  mapM_ (slice name) [(dst, d, n), (a, ao, n), (b, bo, n)]
  exactOrDisjoint name (dst, d, n) (a, ao, n)
  exactOrDisjoint name (dst, d, n) (b, bo, n)

checkZipWith3 ::
  Text -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> Word64 -> Check ()
checkZipWith3 name dst d a ao b bo c co n = do
  mapM_ (slice name) [(dst, d, n), (a, ao, n), (b, bo, n), (c, co, n)]
  mapM_ (exactOrDisjoint name (dst, d, n)) [(a, ao, n), (b, bo, n), (c, co, n)]

-- foldLeft, reduce: src sOff len
checkSlice :: Text -> MPrimArr -> Word64 -> Word64 -> Check ()
checkSlice name src s n = slice name (src, s, n)

-- convolve: dst dOff kernel kOff kLen x xOff len; reads len + kLen - 1
-- elements of x
checkConvolve :: Text -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> Word64 -> MPrimArr -> Word64 -> Word64 -> Check ()
checkConvolve name dst d k ko kl x xo n = do
  let xl = if n == 0 then 0 else n + kl - 1
  -- n + kl - 1 could wrap: then it is certainly out of range
  when (n /= 0 && xl < n) $ outOfBounds name xo
  mapM_ (slice name) [(dst, d, n), (k, ko, kl), (x, xo, xl)]
  exactOrDisjoint name (dst, d, n) (k, ko, kl)
  exactOrDisjoint name (dst, d, n) (x, xo, xl)

-- scatterWith: dst dOff dLen src sOff index iOff len; every index < dLen,
-- and the destination is disjoint from the source and the indices
checkScatterWith :: Text -> MPrimArr -> Word64 -> Word64 -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> Word64 -> Check ()
checkScatterWith name dst d dl src s ix io n = do
  mapM_ (slice name) [(dst, d, dl), (src, s, n), (ix, io, n)]
  disjoint name (dst, d, dl) (src, s, n)
  disjoint name (dst, d, dl) (ix, io, n)
  indicesBelow name ix io n dl

-- every index[iOff + i] < bound, for i < len
indicesBelow :: Text -> MPrimArr -> Word64 -> Word64 -> Word64 -> Check ()
indicesBelow name ix@(P.MPrimArr (MutableByteArray a)) io n bound = do
  r <- lift (c_first_index_at_least a (fromIntegral io) (fromIntegral n) bound)
  when (r >= 0) do
    j <- lift (P.readWord ix (fromIntegral io + fromIntegral r))
    outOfBounds name j

foreign import ccall unsafe "unison_numeric_first_index_at_least"
  c_first_index_at_least :: MutableByteArray# RealWorld -> Int64 -> Int64 -> Word64 -> IO Int64

-- filter.indices: dst dOff src sOff len
checkFilterIndices :: Text -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> Word64 -> Check ()
checkFilterIndices = checkMap

-- | An element as a word: its bits for Floats, Ints and Nats, 0 or 1 for
-- Bits.
getElem :: MPrimArr -> Int -> IO Word64
getElem a i =
  P.kind a >>= \case
    Bits -> (\b -> if b then 1 else 0) <$> P.readBit a i
    _ -> P.readWord a i

putElem :: MPrimArr -> Int -> Word64 -> IO ()
putElem a i w =
  P.kind a >>= \case
    Bits -> P.writeBit a i (w /= 0)
    _ -> P.writeWord a i w

-- compress dst dOff mask mOff src sOff len: the count written
compress :: Text -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> Word64 -> Check Word64
compress name dst d m mo src s n = do
  mapM_ (slice name) [(dst, d, n), (m, mo, n), (src, s, n)]
  disjoint name (dst, d, n) (m, mo, n)
  exactOrDisjoint name (dst, d, n) (src, s, n)
  k <- lift (P.kind src)
  lift $
    if k /= Bits
      then fromIntegral <$> c_compress (arr dst) (i64 d) (arr m) (i64 mo) (arr src) (i64 s) (i64 n)
      else go 0 0
  where
    go i k
      | i == n = pure k
      | otherwise = do
          keep <- P.readBit m (fromIntegral (mo + i))
          if keep
            then do
              getElem src (fromIntegral (s + i)) >>= putElem dst (fromIntegral (d + k))
              go (i + 1) (k + 1)
            else go (i + 1) k

-- gather dst dOff src sOff sLen index iOff len
gather :: Text -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> Word64 -> MPrimArr -> Word64 -> Word64 -> Check ()
gather name dst d src s sl ix io n = do
  gatherChecks name dst d src s sl ix io n
  indicesBelow name ix io n sl
  gatherWith def0 dst d src s sl ix io n
  where
    def0 = 0

-- gatherOr def dst dOff src sOff sLen index iOff len
gatherOr :: Text -> Word64 -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> Word64 -> MPrimArr -> Word64 -> Word64 -> Check ()
gatherOr name def dst d src s sl ix io n = do
  gatherChecks name dst d src s sl ix io n
  gatherWith def dst d src s sl ix io n

-- dst[i] = src[index[i]], or def for an index out of [0, sLen): in C for
-- word elements
gatherWith :: Word64 -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> Word64 -> MPrimArr -> Word64 -> Word64 -> Check ()
gatherWith def dst d src s sl ix io n = do
  k <- lift (P.kind src)
  lift $
    if k /= Bits
      then c_gather (arr dst) (i64 d) (arr src) (i64 s) sl def (arr ix) (i64 io) (i64 n)
      else forM_ (upTo n) \i -> do
        j <- P.readWord ix (fromIntegral (io + i))
        w <- if j < sl then getElem src (fromIntegral (s + j)) else pure def
        putElem dst (fromIntegral (d + i)) w

-- the destination is disjoint from the source, and may be exactly the
-- index range, since each output reads its own index first
gatherChecks :: Text -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> Word64 -> MPrimArr -> Word64 -> Word64 -> Check ()
gatherChecks name dst d src s sl ix io n = do
  mapM_ (slice name) [(dst, d, n), (src, s, sl), (ix, io, n)]
  disjoint name (dst, d, n) (src, s, sl)
  exactOrDisjoint name (dst, d, n) (ix, io, n)

-- Bits.indices dst dOff mask mOff len: the count written
bitsIndices :: Text -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> Word64 -> Check Word64
bitsIndices name dst d m mo n = do
  mapM_ (slice name) [(dst, d, n), (m, mo, n)]
  lift $ go 0 0
  where
    go i k
      | i == n = pure k
      | otherwise = do
          b <- P.readBit m (fromIntegral (mo + i))
          if b
            then P.writeWord dst (fromIntegral (d + k)) i >> go (i + 1) (k + 1)
            else go (i + 1) k

-- Nats.range dst dOff start step len
natsRange :: Text -> MPrimArr -> Word64 -> Word64 -> Word64 -> Word64 -> Check ()
natsRange name dst d start step n = do
  slice name (dst, d, n)
  lift $ forM_ (upTo n) \i ->
    P.writeWord dst (fromIntegral (d + i)) (start + i * step)

-- | The sorting family, the same for every element type.
data SortOp
  = Sort
  | SortDescending
  | SortIndices
  | SortDescendingIndices
  | MinIndex
  | MaxIndex
  | SearchIndices
  | SmallestIndices
  | LargestIndices
  deriving (Eq, Show, Enum, Bounded)

-- | The key an element sorts by, as an unsigned word: numeric.md's order.
-- Floats: @-0.0@ before @+0.0@, every NaN equal to every other and after
-- @+inf@. (Mapping the sign bit flipped for positive numbers and every bit
-- flipped for negative ones orders the non-NaN floats.)
sortKey :: Kind -> Word64 -> Word64
sortKey k w = case k of
  Floats
    | isNaNBits w -> maxBound
    | testBit w 63 -> complement w
    | otherwise -> w `xor` (1 `shiftL` 63)
  Ints -> w `xor` (1 `shiftL` 63)
  Nats -> w
  Bits -> w
  where
    isNaNBits x = x .&. 0x7ff0000000000000 == 0x7ff0000000000000 && x .&. 0x000fffffffffffff /= 0

-- | One of the sorting family. The arguments are, by operation:
--
-- * sort, sort.descending, sort.indices, sort.descending.indices:
--   dst dOff src sOff len
-- * min.index, max.index: src sOff len (the result is the index)
-- * search.indices: dst dOff sorted sOff sLen queries qOff len
-- * smallest.indices, largest.indices: k dst dOff src sOff len
sortOp :: Text -> SortOp -> [Either MPrimArr Word64] -> Check Word64
sortOp = sortOpWith True

-- | The sorting family element at a time in Haskell: the definition the C
-- kernels are tested against, and what Bits use.
sortOpReference :: Text -> SortOp -> [Either MPrimArr Word64] -> Check Word64
sortOpReference = sortOpWith False

-- With @fast@, Floats, Ints and Nats go to the C kernels (the radix sort).
sortOpWith :: Bool -> Text -> SortOp -> [Either MPrimArr Word64] -> Check Word64
sortOpWith fast name op args = case (op, args) of
  (_, [Left dst, Right d, Left src, Right s, Right n])
    | op `elem` [Sort, SortDescending, SortIndices, SortDescendingIndices] -> do
        slice name (dst, d, n)
        slice name (src, s, n)
        exactOrDisjoint name (dst, d, n) (src, s, n)
        k <- lift (P.kind src)
        if fast && k /= Bits
          then
            cSort name dst d src s n k (op `elem` [SortDescending, SortDescendingIndices]) (op `elem` [SortIndices, SortDescendingIndices]) n
          else do
            xs <- lift (elems src s n)
            let order = if op `elem` [Sort, SortIndices] then ascending k else descending k
                sorted = sortBy order (zip [0 ..] xs)
                out
                  | op `elem` [Sort, SortDescending] = map snd sorted
                  | otherwise = map fst sorted
            lift $ forM_ (zip [0 ..] out) \(i, w) -> putElem dst (fromIntegral (d + i)) w
        pure 0
  (_, [Left src, Right s, Right n])
    | op `elem` [MinIndex, MaxIndex] -> do
        slice name (src, s, n)
        when (n == 0) $ outOfBounds name s
        k <- lift (P.kind src)
        if fast && k /= Bits
          then lift $ fromIntegral <$> c_extreme_index (arr src) (i64 s) (i64 n) (kindCode k) (if op == MaxIndex then 1 else 0)
          else do
            xs <- lift (elems src s n)
            let order = if op == MinIndex then ascending k else descending k
            -- the first index of the sort: the first of the extreme elements
            pure (fst (foldl1 (\a b -> if order b a == LT then b else a) (zip [0 ..] xs)))
  (SearchIndices, [Left dst, Right d, Left sorted, Right s, Right sl, Left qs, Right qo, Right n]) -> do
    mapM_ (slice name) [(dst, d, n), (sorted, s, sl), (qs, qo, n)]
    disjoint name (dst, d, n) (sorted, s, sl)
    exactOrDisjoint name (dst, d, n) (qs, qo, n)
    k <- lift (P.kind sorted)
    if fast && k /= Bits
      then lift $ c_search (arr dst) (i64 d) (arr sorted) (i64 s) (i64 sl) (arr qs) (i64 qo) (i64 n) (kindCode k)
      else lift $ forM_ (upTo n) \i -> do
        q <- getElem qs (fromIntegral (qo + i))
        let key = sortKey k
            go lo m
              | m == 0 = pure lo
              | otherwise = do
                  let h = m `div` 2
                  x <- getElem sorted (fromIntegral (s + lo + h))
                  if key x < key q then go (lo + h + 1) (m - h - 1) else go lo h
        r <- go 0 sl
        putElem dst (fromIntegral (d + i)) r
    pure 0
  (_, [Right kk, Left dst, Right d, Left src, Right s, Right n])
    | op `elem` [SmallestIndices, LargestIndices] -> do
        when (kk > n) $ outOfBounds name kk
        slice name (dst, d, kk)
        slice name (src, s, n)
        exactOrDisjoint name (dst, d, kk) (src, s, n)
        k <- lift (P.kind src)
        if fast && k /= Bits
          then cSort name dst d src s n k (op == LargestIndices) True kk
          else do
            xs <- lift (elems src s n)
            let order = if op == SmallestIndices then ascending k else descending k
                out = take (fromIntegral kk) (map fst (sortBy order (zip [0 ..] xs)))
            lift $ forM_ (zip [0 ..] out) \(i, w) -> putElem dst (fromIntegral (d + i)) w
        pure 0
  _ -> error ("Unison.Runtime.PrimArray.Ops.sortOp: bad arguments for " <> show op)
  where
    -- stable either way: equal keys keep their index order
    ascending k = comparing (sortKey k . snd)
    descending k = comparing (Down . sortKey k . snd)
    elems a s n = mapM (\i -> getElem a (fromIntegral (s + i))) (upTo n)

-- * The C kernels (cbits/numeric/kernels.c)

arr :: MPrimArr -> MutableByteArray# RealWorld
arr (P.MPrimArr (MutableByteArray a)) = a

i64 :: Word64 -> Int64
i64 = fromIntegral

kindCode :: Kind -> Int64
kindCode = fromIntegral . P.kindCode

-- sort, sort.descending, sort.indices and sort.descending.indices, and
-- their first count (smallest.indices, largest.indices)
cSort :: Text -> MPrimArr -> Word64 -> MPrimArr -> Word64 -> Word64 -> Kind -> Bool -> Bool -> Word64 -> Check ()
cSort name dst d src s n k desc indices count = do
  r <- lift $ c_sort (arr dst) (i64 d) (arr src) (i64 s) (i64 n) (kindCode k) (flag desc) (flag indices) (i64 count)
  when (r /= 0) $ throwE (F.Failure Ty.arrayFailureRef (name <> ": out of memory") (NatVal n))
  where
    flag b = if b then 1 else 0

foreign import ccall unsafe "unison_numeric_sort"
  c_sort ::
    MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> Int64 -> Int64 -> Int64 -> Int64 -> IO Int64

foreign import ccall unsafe "unison_numeric_compress"
  c_compress ::
    MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO Int64

foreign import ccall unsafe "unison_numeric_gather"
  c_gather ::
    MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Word64 -> Word64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_extreme_index"
  c_extreme_index :: MutableByteArray# RealWorld -> Int64 -> Int64 -> Int64 -> Int64 -> IO Int64

foreign import ccall unsafe "unison_numeric_search"
  c_search ::
    MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> Int64 -> IO ()

-- | 0, 1, ..., n - 1
upTo :: Word64 -> [Word64]
upTo n = if n == 0 then [] else [0 .. n - 1]
