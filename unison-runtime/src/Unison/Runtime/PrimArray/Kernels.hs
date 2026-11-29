{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | The vector kernels of the numeric array operations (cbits/numeric),
-- called on a packed array's bytes (docs/design/numerics/plan.md).
--
-- The calls are @unsafe@: no GC can run during one, so an unpinned array
-- stays where it is. They are unchecked; the caller has checked the slices.
module Unison.Runtime.PrimArray.Kernels
  ( reduceAddF64,
    scanAddF64,
    Fn (..),
    recognize,
    kernelMap,
    kernelZipWith,
    kernelReduce,
    kernelScan,
    kernelZipWith3,
    kernelFilter,
  )
where

import Data.Int (Int64)
import Data.Primitive.ByteArray (MutableByteArray (..), indexByteArray, sizeofByteArray)
import Data.Text (Text)
import Data.Word (Word64)
import GHC.Exts (MutableByteArray#, RealWorld)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import Unison.Reference (pattern Builtin)
import Unison.Runtime.MCode (CombIx (..))
import Unison.Runtime.Optimizations (Optimization (Kernels), optimizationSetting)
import Unison.Runtime.PrimArray (Kind (..), MPrimArr (..))
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.Stack (Closure, Val (..), pattern PAp)

foreign import ccall unsafe "unison_numeric_reduce_add_f64"
  c_reduce_add_f64 :: MutableByteArray# RealWorld -> Int64 -> Int64 -> Double -> IO Double

foreign import ccall unsafe "unison_numeric_scan_add_f64"
  c_scan_add_f64 ::
    MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> Double -> IO ()

-- | @reduce z Float.+@ over @src[sOff] .. src[sOff + len - 1]@, in the
-- tree order of numeric.md.
reduceAddF64 :: MPrimArr -> Int -> Int -> Double -> IO Double
reduceAddF64 (MPrimArr (MutableByteArray a)) off n z =
  c_reduce_add_f64 a (fromIntegral off) (fromIntegral n) z

-- | @scan z Float.+ dst dOff src sOff len@, in the block order of
-- numeric.md.
scanAddF64 :: MPrimArr -> Int -> MPrimArr -> Int -> Int -> Double -> IO ()
scanAddF64 (MPrimArr (MutableByteArray d)) doff (MPrimArr (MutableByteArray s)) soff n z =
  c_scan_add_f64 d (fromIntegral doff) s (fromIntegral soff) (fromIntegral n) z

-- * Recognizing a function

-- | A function an operation was given, as far as the kernels care: a
-- builtin by name, alone or applied to its first argument (as a word: a
-- Float's bits, an Int's or a Nat's value).
data Fn
  = Fn Text
  | FnK Text Word64
  deriving (Show)

-- | Whether kernels are on (@UNISON_OPTIMIZATIONS=-kernels@ turns them off).
kernelsOn :: Bool
kernelsOn = optimizationSetting Kernels /= Just False
{-# NOINLINE kernelsOn #-}

-- | The function a closure is, if it is a builtin alone or applied to one
-- unboxed argument.
recognize :: Val -> Maybe Fn
recognize (Val _ c) = closure c
  where
    closure :: Closure -> Maybe Fn
    closure (PAp (CIx (Builtin name) _ 0) _ (u, _))
      | sizeofByteArray u == 0 = Just (Fn name)
      | sizeofByteArray u == 8 = Just (FnK name (indexByteArray u 0))
    closure _ = Nothing

-- * The kernels

type Zip = MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO ()

type KMapF = MutableByteArray# RealWorld -> Int64 -> Double -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO ()

type KMapU = MutableByteArray# RealWorld -> Int64 -> Word64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO ()

type Map1 = MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_zip_add_f64" zip_add_f64 :: Zip

foreign import ccall unsafe "unison_numeric_zip_sub_f64" zip_sub_f64 :: Zip

foreign import ccall unsafe "unison_numeric_zip_mul_f64" zip_mul_f64 :: Zip

foreign import ccall unsafe "unison_numeric_zip_div_f64" zip_div_f64 :: Zip

foreign import ccall unsafe "unison_numeric_zip_min_f64" zip_min_f64 :: Zip

foreign import ccall unsafe "unison_numeric_zip_max_f64" zip_max_f64 :: Zip

foreign import ccall unsafe "unison_numeric_zip_add_u64" zip_add_u64 :: Zip

foreign import ccall unsafe "unison_numeric_zip_sub_u64" zip_sub_u64 :: Zip

foreign import ccall unsafe "unison_numeric_zip_mul_u64" zip_mul_u64 :: Zip

foreign import ccall unsafe "unison_numeric_zip_drop_u64" zip_drop_u64 :: Zip

foreign import ccall unsafe "unison_numeric_zip_and_u64" zip_and_u64 :: Zip

foreign import ccall unsafe "unison_numeric_zip_or_u64" zip_or_u64 :: Zip

foreign import ccall unsafe "unison_numeric_zip_xor_u64" zip_xor_u64 :: Zip

foreign import ccall unsafe "unison_numeric_kmap_add_f64" kmap_add_f64 :: KMapF

foreign import ccall unsafe "unison_numeric_kmap_sub_f64" kmap_sub_f64 :: KMapF

foreign import ccall unsafe "unison_numeric_kmap_mul_f64" kmap_mul_f64 :: KMapF

foreign import ccall unsafe "unison_numeric_kmap_div_f64" kmap_div_f64 :: KMapF

foreign import ccall unsafe "unison_numeric_kmap_min_f64" kmap_min_f64 :: KMapF

foreign import ccall unsafe "unison_numeric_kmap_max_f64" kmap_max_f64 :: KMapF

foreign import ccall unsafe "unison_numeric_kmap_add_u64" kmap_add_u64 :: KMapU

foreign import ccall unsafe "unison_numeric_kmap_sub_u64" kmap_sub_u64 :: KMapU

foreign import ccall unsafe "unison_numeric_kmap_mul_u64" kmap_mul_u64 :: KMapU

foreign import ccall unsafe "unison_numeric_kmap_drop_u64" kmap_drop_u64 :: KMapU

foreign import ccall unsafe "unison_numeric_kmap_and_u64" kmap_and_u64 :: KMapU

foreign import ccall unsafe "unison_numeric_kmap_or_u64" kmap_or_u64 :: KMapU

foreign import ccall unsafe "unison_numeric_kmap_xor_u64" kmap_xor_u64 :: KMapU

foreign import ccall unsafe "unison_numeric_map_sqrt_f64" map_sqrt_f64 :: Map1

foreign import ccall unsafe "unison_numeric_map_i2f" map_i2f :: Map1

foreign import ccall unsafe "unison_numeric_map_n2f" map_n2f :: Map1

type ReduceF = MutableByteArray# RealWorld -> Int64 -> Int64 -> Double -> IO Double

type ReduceU = MutableByteArray# RealWorld -> Int64 -> Int64 -> Word64 -> IO Word64

foreign import ccall unsafe "unison_numeric_reduce_min_f64" c_reduce_min_f64 :: ReduceF

foreign import ccall unsafe "unison_numeric_reduce_max_f64" c_reduce_max_f64 :: ReduceF

foreign import ccall unsafe "unison_numeric_reduce_add_u64" c_reduce_add_u64 :: ReduceU

foreign import ccall unsafe "unison_numeric_reduce_mul_u64" c_reduce_mul_u64 :: ReduceU

foreign import ccall unsafe "unison_numeric_reduce_and_u64" c_reduce_and_u64 :: ReduceU

foreign import ccall unsafe "unison_numeric_reduce_or_u64" c_reduce_or_u64 :: ReduceU

foreign import ccall unsafe "unison_numeric_reduce_xor_u64" c_reduce_xor_u64 :: ReduceU

-- comparisons into Bits, and filter by a comparison with a scalar
type KCmpF = MutableByteArray# RealWorld -> Int64 -> Double -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO ()

type KCmpU = MutableByteArray# RealWorld -> Int64 -> Word64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO ()

type KFilterF = MutableByteArray# RealWorld -> Int64 -> Double -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO Int64

type KFilterU = MutableByteArray# RealWorld -> Int64 -> Word64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO Int64

foreign import ccall unsafe "unison_numeric_cmp_lt_f64" cmp_lt_f64 :: Zip

foreign import ccall unsafe "unison_numeric_cmp_gt_f64" cmp_gt_f64 :: Zip

foreign import ccall unsafe "unison_numeric_cmp_le_f64" cmp_le_f64 :: Zip

foreign import ccall unsafe "unison_numeric_cmp_ge_f64" cmp_ge_f64 :: Zip

foreign import ccall unsafe "unison_numeric_cmp_eq_f64" cmp_eq_f64 :: Zip

foreign import ccall unsafe "unison_numeric_cmp_ne_f64" cmp_ne_f64 :: Zip

foreign import ccall unsafe "unison_numeric_cmp_lt_u64" cmp_lt_u64 :: Zip

foreign import ccall unsafe "unison_numeric_cmp_gt_u64" cmp_gt_u64 :: Zip

foreign import ccall unsafe "unison_numeric_cmp_le_u64" cmp_le_u64 :: Zip

foreign import ccall unsafe "unison_numeric_cmp_ge_u64" cmp_ge_u64 :: Zip

foreign import ccall unsafe "unison_numeric_cmp_eq_u64" cmp_eq_u64 :: Zip

foreign import ccall unsafe "unison_numeric_cmp_lt_i64" cmp_lt_i64 :: Zip

foreign import ccall unsafe "unison_numeric_cmp_gt_i64" cmp_gt_i64 :: Zip

foreign import ccall unsafe "unison_numeric_cmp_le_i64" cmp_le_i64 :: Zip

foreign import ccall unsafe "unison_numeric_cmp_ge_i64" cmp_ge_i64 :: Zip

foreign import ccall unsafe "unison_numeric_kcmp_lt_f64" kcmp_lt_f64 :: KCmpF

foreign import ccall unsafe "unison_numeric_kcmp_gt_f64" kcmp_gt_f64 :: KCmpF

foreign import ccall unsafe "unison_numeric_kcmp_le_f64" kcmp_le_f64 :: KCmpF

foreign import ccall unsafe "unison_numeric_kcmp_ge_f64" kcmp_ge_f64 :: KCmpF

foreign import ccall unsafe "unison_numeric_kcmp_eq_f64" kcmp_eq_f64 :: KCmpF

foreign import ccall unsafe "unison_numeric_kcmp_ne_f64" kcmp_ne_f64 :: KCmpF

foreign import ccall unsafe "unison_numeric_kcmp_lt_u64" kcmp_lt_u64 :: KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_gt_u64" kcmp_gt_u64 :: KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_le_u64" kcmp_le_u64 :: KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_ge_u64" kcmp_ge_u64 :: KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_eq_u64" kcmp_eq_u64 :: KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_lt_i64" kcmp_lt_i64 :: KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_gt_i64" kcmp_gt_i64 :: KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_le_i64" kcmp_le_i64 :: KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_ge_i64" kcmp_ge_i64 :: KCmpU

foreign import ccall unsafe "unison_numeric_kfilter_lt_f64" kfilter_lt_f64 :: KFilterF

foreign import ccall unsafe "unison_numeric_kfilter_gt_f64" kfilter_gt_f64 :: KFilterF

foreign import ccall unsafe "unison_numeric_kfilter_le_f64" kfilter_le_f64 :: KFilterF

foreign import ccall unsafe "unison_numeric_kfilter_ge_f64" kfilter_ge_f64 :: KFilterF

foreign import ccall unsafe "unison_numeric_kfilter_eq_f64" kfilter_eq_f64 :: KFilterF

foreign import ccall unsafe "unison_numeric_kfilter_ne_f64" kfilter_ne_f64 :: KFilterF

foreign import ccall unsafe "unison_numeric_kfilter_lt_u64" kfilter_lt_u64 :: KFilterU

foreign import ccall unsafe "unison_numeric_kfilter_gt_u64" kfilter_gt_u64 :: KFilterU

foreign import ccall unsafe "unison_numeric_kfilter_le_u64" kfilter_le_u64 :: KFilterU

foreign import ccall unsafe "unison_numeric_kfilter_ge_u64" kfilter_ge_u64 :: KFilterU

foreign import ccall unsafe "unison_numeric_kfilter_eq_u64" kfilter_eq_u64 :: KFilterU

foreign import ccall unsafe "unison_numeric_kfilter_lt_i64" kfilter_lt_i64 :: KFilterU

foreign import ccall unsafe "unison_numeric_kfilter_gt_i64" kfilter_gt_i64 :: KFilterU

foreign import ccall unsafe "unison_numeric_kfilter_le_i64" kfilter_le_i64 :: KFilterU

foreign import ccall unsafe "unison_numeric_kfilter_ge_i64" kfilter_ge_i64 :: KFilterU

foreign import ccall unsafe "unison_numeric_zip3_muladd_f64"
  zip3_muladd_f64 ::
    MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO ()

-- | A comparison builtin: the kind of its operands, and its kernels.
data Comparison
  = CmpF Zip KCmpF KFilterF
  | CmpU Kind Zip KCmpU KFilterU

comparison :: Text -> Maybe Comparison
comparison = \case
  "Float.<" -> Just (CmpF cmp_lt_f64 kcmp_lt_f64 kfilter_lt_f64)
  "Float.>" -> Just (CmpF cmp_gt_f64 kcmp_gt_f64 kfilter_gt_f64)
  "Float.<=" -> Just (CmpF cmp_le_f64 kcmp_le_f64 kfilter_le_f64)
  "Float.>=" -> Just (CmpF cmp_ge_f64 kcmp_ge_f64 kfilter_ge_f64)
  "Float.==" -> Just (CmpF cmp_eq_f64 kcmp_eq_f64 kfilter_eq_f64)
  "Float.!=" -> Just (CmpF cmp_ne_f64 kcmp_ne_f64 kfilter_ne_f64)
  "Nat.<" -> Just (CmpU Nats cmp_lt_u64 kcmp_lt_u64 kfilter_lt_u64)
  "Nat.>" -> Just (CmpU Nats cmp_gt_u64 kcmp_gt_u64 kfilter_gt_u64)
  "Nat.<=" -> Just (CmpU Nats cmp_le_u64 kcmp_le_u64 kfilter_le_u64)
  "Nat.>=" -> Just (CmpU Nats cmp_ge_u64 kcmp_ge_u64 kfilter_ge_u64)
  "Nat.==" -> Just (CmpU Nats cmp_eq_u64 kcmp_eq_u64 kfilter_eq_u64)
  "Int.<" -> Just (CmpU Ints cmp_lt_i64 kcmp_lt_i64 kfilter_lt_i64)
  "Int.>" -> Just (CmpU Ints cmp_gt_i64 kcmp_gt_i64 kfilter_gt_i64)
  "Int.<=" -> Just (CmpU Ints cmp_le_i64 kcmp_le_i64 kfilter_le_i64)
  "Int.>=" -> Just (CmpU Ints cmp_ge_i64 kcmp_ge_i64 kfilter_ge_i64)
  "Int.==" -> Just (CmpU Ints cmp_eq_u64 kcmp_eq_u64 kfilter_eq_u64)
  _ -> Nothing

foreign import ccall unsafe "unison_numeric_scan_add_u64"
  c_scan_add_u64 ::
    MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> Word64 -> IO ()

-- | A binary builtin with an elementwise kernel: its kernels, and the kind
-- of its operands and result.
data Binary
  = BinF Zip KMapF
  | BinU Kind Zip KMapU

binary :: Text -> Maybe Binary
binary = \case
  "Float.+" -> Just (BinF zip_add_f64 kmap_add_f64)
  "Float.-" -> Just (BinF zip_sub_f64 kmap_sub_f64)
  "Float.*" -> Just (BinF zip_mul_f64 kmap_mul_f64)
  "Float./" -> Just (BinF zip_div_f64 kmap_div_f64)
  "Float.min" -> Just (BinF zip_min_f64 kmap_min_f64)
  "Float.max" -> Just (BinF zip_max_f64 kmap_max_f64)
  "Nat.+" -> Just (BinU Nats zip_add_u64 kmap_add_u64)
  "Nat.*" -> Just (BinU Nats zip_mul_u64 kmap_mul_u64)
  "Nat.drop" -> Just (BinU Nats zip_drop_u64 kmap_drop_u64)
  "Nat.and" -> Just (BinU Nats zip_and_u64 kmap_and_u64)
  "Nat.or" -> Just (BinU Nats zip_or_u64 kmap_or_u64)
  "Nat.xor" -> Just (BinU Nats zip_xor_u64 kmap_xor_u64)
  "Int.+" -> Just (BinU Ints zip_add_u64 kmap_add_u64)
  "Int.-" -> Just (BinU Ints zip_sub_u64 kmap_sub_u64)
  "Int.*" -> Just (BinU Ints zip_mul_u64 kmap_mul_u64)
  "Int.and" -> Just (BinU Ints zip_and_u64 kmap_and_u64)
  "Int.or" -> Just (BinU Ints zip_or_u64 kmap_or_u64)
  "Int.xor" -> Just (BinU Ints zip_xor_u64 kmap_xor_u64)
  _ -> Nothing

-- | A unary builtin with a kernel: the kernel, the source kind, the
-- destination kind.
unary :: Text -> Maybe (Map1, Kind, Kind)
unary = \case
  "Float.sqrt" -> Just (map_sqrt_f64, Floats, Floats)
  "Int.toFloat" -> Just (map_i2f, Ints, Floats)
  "Nat.toFloat" -> Just (map_n2f, Nats, Floats)
  _ -> Nothing

-- Each kernel entry runs the kernel and returns True when it recognizes
-- the function and the arrays have the kinds it expects, and otherwise
-- does nothing and returns False, and the generic loop runs. The slices
-- have been checked.

kinds :: [MPrimArr] -> IO [Kind]
kinds = mapM P.kind

-- | map f dst dOff src sOff len
kernelMap :: Val -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO Bool
kernelMap f dst@(MPrimArr (MutableByteArray d)) dOff src@(MPrimArr (MutableByteArray s)) sOff n
  | not kernelsOn = pure False
  | otherwise = case recognize f of
      Just (Fn name) | Just (k, sk, dk) <- unary name -> do
        ks <- kinds [src, dst]
        if ks == [sk, dk] then True <$ k d (i64 dOff) s (i64 sOff) (i64 n) else pure False
      Just (FnK name w) | Just c <- comparison name -> do
        ks <- kinds [src, dst]
        case c of
          CmpF _ k _ | ks == [Floats, Bits] -> True <$ k d (i64 dOff) (castWord64ToDouble w) s (i64 sOff) (i64 n)
          CmpU kd _ k _ | ks == [kd, Bits] -> True <$ k d (i64 dOff) w s (i64 sOff) (i64 n)
          _ -> pure False
      Just (FnK name w) | Just b <- binary name -> do
        ks <- kinds [src, dst]
        case b of
          BinF _ k | ks == [Floats, Floats] -> True <$ k d (i64 dOff) (castWord64ToDouble w) s (i64 sOff) (i64 n)
          BinU kd _ k | ks == [kd, kd] -> True <$ k d (i64 dOff) w s (i64 sOff) (i64 n)
          _ -> pure False
      _ -> pure False

-- | zipWith f dst dOff a aOff b bOff len
kernelZipWith :: Val -> MPrimArr -> Int -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO Bool
kernelZipWith f dst@(MPrimArr (MutableByteArray d)) dOff a@(MPrimArr (MutableByteArray x)) aOff b@(MPrimArr (MutableByteArray y)) bOff n
  | not kernelsOn = pure False
  | otherwise = case recognize f >>= named of
      Just name | Just c <- comparison name -> do
        ks <- kinds [dst, a, b]
        let run z = True <$ z d (i64 dOff) x (i64 aOff) y (i64 bOff) (i64 n)
        case c of
          CmpF z _ _ | ks == [Bits, Floats, Floats] -> run z
          CmpU kd z _ _ | ks == [Bits, kd, kd] -> run z
          _ -> pure False
      Just name | Just op <- binary name -> do
        ks <- kinds [dst, a, b]
        let run z = True <$ z d (i64 dOff) x (i64 aOff) y (i64 bOff) (i64 n)
        case op of
          BinF z _ | all (== Floats) ks -> run z
          BinU kd z _ | all (== kd) ks -> run z
          _ -> pure False
      _ -> pure False
  where
    named (Fn name) = Just name
    named _ = Nothing

-- | reduce z f src sOff len: the result's word, if a kernel ran
kernelReduce :: Val -> Val -> MPrimArr -> Int -> Int -> IO (Maybe Word64)
kernelReduce (Val zu _) f src@(MPrimArr (MutableByteArray s)) off n
  | not kernelsOn = pure Nothing
  | otherwise = do
      k <- P.kind src
      let z = fromIntegral zu :: Word64
      case recognize f of
        Just (Fn "Float.+")
          | k == Floats ->
              Just . castDoubleToWord64 <$> reduceAddF64 src off n (castWord64ToDouble z)
        Just (Fn name)
          | k == Floats,
            Just r <- lookup name [("Float.min", c_reduce_min_f64), ("Float.max", c_reduce_max_f64)] ->
              Just . castDoubleToWord64 <$> r s (i64 off) (i64 n) (castWord64ToDouble z)
          | k `elem` [Nats, Ints],
            Just r <- lookup name integerReduces ->
              Just <$> r s (i64 off) (i64 n) z
        _ -> pure Nothing
  where
    integerReduces =
      [ (t <> op, r)
      | t <- ["Nat.", "Int."],
        (op, r) <- [("+", c_reduce_add_u64), ("*", c_reduce_mul_u64), ("and", c_reduce_and_u64), ("or", c_reduce_or_u64), ("xor", c_reduce_xor_u64)]
      ]

-- | scan z f dst dOff src sOff len
kernelScan :: Val -> Val -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO Bool
kernelScan (Val zu _) f dst@(MPrimArr (MutableByteArray d)) dOff src@(MPrimArr (MutableByteArray s)) sOff n
  | not kernelsOn = pure False
  | otherwise = do
      ks <- kinds [dst, src]
      let z = fromIntegral zu :: Word64
      case recognize f of
        Just (Fn "Float.+")
          | ks == [Floats, Floats] ->
              True <$ scanAddF64 dst dOff src sOff n (castWord64ToDouble z)
        Just (Fn name)
          | name `elem` ["Nat.+", "Int.+"],
            ks `elem` [[Nats, Nats], [Ints, Ints]] ->
              True <$ c_scan_add_u64 d (i64 dOff) s (i64 sOff) (i64 n) z
        _ -> pure False

i64 :: Int -> Int64
i64 = fromIntegral

-- | zipWith3 f dst dOff a aOff b bOff c cOff len
kernelZipWith3 :: Val -> MPrimArr -> Int -> MPrimArr -> Int -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO Bool
kernelZipWith3 f dst@(MPrimArr (MutableByteArray d)) dOff a@(MPrimArr (MutableByteArray x)) aOff b@(MPrimArr (MutableByteArray y)) bOff c@(MPrimArr (MutableByteArray z)) cOff n
  | not kernelsOn = pure False
  | otherwise = case recognize f of
      Just (Fn "Float.mulAdd") -> do
        ks <- kinds [dst, a, b, c]
        if all (== Floats) ks
          then True <$ zip3_muladd_f64 d (i64 dOff) x (i64 aOff) y (i64 bOff) z (i64 cOff) (i64 n)
          else pure False
      _ -> pure False

-- | filter p dst dOff src sOff len: the count, if a kernel ran
kernelFilter :: Val -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO (Maybe Word64)
kernelFilter p dst@(MPrimArr (MutableByteArray d)) dOff src@(MPrimArr (MutableByteArray s)) sOff n
  | not kernelsOn = pure Nothing
  | otherwise = case recognize p of
      Just (FnK name w) | Just c <- comparison name -> do
        ks <- kinds [dst, src]
        case c of
          CmpF _ _ k | ks == [Floats, Floats] -> Just . fromIntegral <$> k d (i64 dOff) (castWord64ToDouble w) s (i64 sOff) (i64 n)
          CmpU kd _ _ k | ks == [kd, kd] -> Just . fromIntegral <$> k d (i64 dOff) w s (i64 sOff) (i64 n)
          _ -> pure Nothing
      _ -> pure Nothing
