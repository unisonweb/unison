{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE MagicHash #-}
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
  )
where

import Data.Int (Int64)
import Data.Primitive.ByteArray (MutableByteArray (..), indexByteArray, sizeofByteArray)
import Data.Text (Text)
import Data.Word (Word64)
import GHC.Exts (MutableByteArray#, RealWorld)
import GHC.Float (castWord64ToDouble, castDoubleToWord64)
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

foreign import ccall unsafe "unison_numeric_sum_u64"
  c_sum_u64 :: MutableByteArray# RealWorld -> Int64 -> Int64 -> IO Word64

foreign import ccall unsafe "unison_numeric_product_u64"
  c_product_u64 :: MutableByteArray# RealWorld -> Int64 -> Int64 -> IO Word64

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
  | otherwise = case recognize f >>= named >>= binary of
      Just op -> do
        ks <- kinds [dst, a, b]
        let run z = True <$ z d (i64 dOff) x (i64 aOff) y (i64 bOff) (i64 n)
        case op of
          BinF z _ | all (== Floats) ks -> run z
          BinU kd z _ | all (== kd) ks -> run z
          _ -> pure False
      Nothing -> pure False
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
        Just (Fn "Float.+") | k == Floats ->
          Just . castDoubleToWord64 <$> reduceAddF64 src off n (castWord64ToDouble z)
        -- associative and commutative: z enters once per lane, eight times
        Just (Fn name)
          | name `elem` ["Nat.+", "Int.+"], k `elem` [Nats, Ints] ->
              Just . (+ 8 * z) <$> c_sum_u64 s (i64 off) (i64 n)
          | name `elem` ["Nat.*", "Int.*"], k `elem` [Nats, Ints] ->
              Just . (* (z ^ (8 :: Int))) <$> c_product_u64 s (i64 off) (i64 n)
        _ -> pure Nothing

-- | scan z f dst dOff src sOff len
kernelScan :: Val -> Val -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO Bool
kernelScan (Val zu _) f dst@(MPrimArr (MutableByteArray d)) dOff src@(MPrimArr (MutableByteArray s)) sOff n
  | not kernelsOn = pure False
  | otherwise = do
      ks <- kinds [dst, src]
      let z = fromIntegral zu :: Word64
      case recognize f of
        Just (Fn "Float.+") | ks == [Floats, Floats] ->
          True <$ scanAddF64 dst dOff src sOff n (castWord64ToDouble z)
        Just (Fn name)
          | name `elem` ["Nat.+", "Int.+"], ks `elem` [[Nats, Nats], [Ints, Ints]] ->
              True <$ c_scan_add_u64 d (i64 dOff) s (i64 sOff) (i64 n) z
        _ -> pure False

i64 :: Int -> Int64
i64 = fromIntegral
