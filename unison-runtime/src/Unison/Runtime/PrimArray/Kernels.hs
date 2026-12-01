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
    scanAddU64,
    Fn (..),
    recognize,
    kernelMap,
    kernelZipWith,
    kernelReduce,
    kernelScan,
    kernelZipWith3,
    kernelFilter,
    kernelScatterWith,
    -- for the compiled lambdas (Unison.Runtime.PrimArray.Lambda)
    Binary (..),
    BinForm (..),
    binary,
    shift,
    unary,
    Map1,
    Zip,
    KCmpU,
    ZipC,
    KMapC,
    Scatter,
    scatterOp,
    scatterWithKernel,
    map_copy,
    fillU64,
    zip3_muladd_f64,
    kzip3_muladd_f64,
    firstIndexAtLeast,
    comparisonKernels,
    not_bits,
    p_not_bits,
    p_zip3_muladd_f64,
    p_kzip3_muladd_f64,
    compressWords,
  )
where

import Data.Int (Int64)
import Data.Primitive.ByteArray (MutableByteArray (..), indexByteArray, sizeofByteArray)
import Data.Text (Text)
import Data.Word (Word64)
import Foreign.Ptr (FunPtr, castFunPtr)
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

scanAddU64 :: MPrimArr -> Int -> MPrimArr -> Int -> Int -> Word64 -> IO ()
scanAddU64 (MPrimArr (MutableByteArray d)) doff (MPrimArr (MutableByteArray s)) soff n z =
  c_scan_add_u64 d (fromIntegral doff) s (fromIntegral soff) (fromIntegral n) z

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

foreign import ccall "&unison_numeric_zip_add_f64" p_zip_add_f64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_zip_sub_f64" zip_sub_f64 :: Zip

foreign import ccall "&unison_numeric_zip_sub_f64" p_zip_sub_f64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_zip_mul_f64" zip_mul_f64 :: Zip

foreign import ccall "&unison_numeric_zip_mul_f64" p_zip_mul_f64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_zip_div_f64" zip_div_f64 :: Zip

foreign import ccall "&unison_numeric_zip_div_f64" p_zip_div_f64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_zip_min_f64" zip_min_f64 :: Zip

foreign import ccall "&unison_numeric_zip_min_f64" p_zip_min_f64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_zip_max_f64" zip_max_f64 :: Zip

foreign import ccall "&unison_numeric_zip_max_f64" p_zip_max_f64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_zip_add_u64" zip_add_u64 :: Zip

foreign import ccall "&unison_numeric_zip_add_u64" p_zip_add_u64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_zip_sub_u64" zip_sub_u64 :: Zip

foreign import ccall "&unison_numeric_zip_sub_u64" p_zip_sub_u64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_zip_mul_u64" zip_mul_u64 :: Zip

foreign import ccall "&unison_numeric_zip_mul_u64" p_zip_mul_u64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_zip_drop_u64" zip_drop_u64 :: Zip

foreign import ccall "&unison_numeric_zip_drop_u64" p_zip_drop_u64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_zip_and_u64" zip_and_u64 :: Zip

foreign import ccall "&unison_numeric_zip_and_u64" p_zip_and_u64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_zip_or_u64" zip_or_u64 :: Zip

foreign import ccall "&unison_numeric_zip_or_u64" p_zip_or_u64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_zip_xor_u64" zip_xor_u64 :: Zip

foreign import ccall "&unison_numeric_zip_xor_u64" p_zip_xor_u64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_kmap_add_f64" kmap_add_f64 :: KMapF

foreign import ccall "&unison_numeric_kmap_add_f64" p_kmap_add_f64 :: FunPtr KMapF

foreign import ccall unsafe "unison_numeric_kmap_sub_f64" kmap_sub_f64 :: KMapF

foreign import ccall "&unison_numeric_kmap_sub_f64" p_kmap_sub_f64 :: FunPtr KMapF

foreign import ccall unsafe "unison_numeric_kmap_mul_f64" kmap_mul_f64 :: KMapF

foreign import ccall "&unison_numeric_kmap_mul_f64" p_kmap_mul_f64 :: FunPtr KMapF

foreign import ccall unsafe "unison_numeric_kmap_div_f64" kmap_div_f64 :: KMapF

foreign import ccall "&unison_numeric_kmap_div_f64" p_kmap_div_f64 :: FunPtr KMapF

foreign import ccall unsafe "unison_numeric_kmap_min_f64" kmap_min_f64 :: KMapF

foreign import ccall "&unison_numeric_kmap_min_f64" p_kmap_min_f64 :: FunPtr KMapF

foreign import ccall unsafe "unison_numeric_kmap_max_f64" kmap_max_f64 :: KMapF

foreign import ccall "&unison_numeric_kmap_max_f64" p_kmap_max_f64 :: FunPtr KMapF

foreign import ccall unsafe "unison_numeric_kmap_add_u64" kmap_add_u64 :: KMapU

foreign import ccall "&unison_numeric_kmap_add_u64" p_kmap_add_u64 :: FunPtr KMapU

foreign import ccall unsafe "unison_numeric_kmap_sub_u64" kmap_sub_u64 :: KMapU

foreign import ccall "&unison_numeric_kmap_sub_u64" p_kmap_sub_u64 :: FunPtr KMapU

foreign import ccall unsafe "unison_numeric_kmap_mul_u64" kmap_mul_u64 :: KMapU

foreign import ccall "&unison_numeric_kmap_mul_u64" p_kmap_mul_u64 :: FunPtr KMapU

foreign import ccall unsafe "unison_numeric_kmap_drop_u64" kmap_drop_u64 :: KMapU

foreign import ccall "&unison_numeric_kmap_drop_u64" p_kmap_drop_u64 :: FunPtr KMapU

foreign import ccall unsafe "unison_numeric_kmap_and_u64" kmap_and_u64 :: KMapU

foreign import ccall "&unison_numeric_kmap_and_u64" p_kmap_and_u64 :: FunPtr KMapU

foreign import ccall unsafe "unison_numeric_kmap_or_u64" kmap_or_u64 :: KMapU

foreign import ccall "&unison_numeric_kmap_or_u64" p_kmap_or_u64 :: FunPtr KMapU

foreign import ccall unsafe "unison_numeric_kmap_xor_u64" kmap_xor_u64 :: KMapU

foreign import ccall "&unison_numeric_kmap_xor_u64" p_kmap_xor_u64 :: FunPtr KMapU

foreign import ccall unsafe "unison_numeric_map_sqrt_f64" map_sqrt_f64 :: Map1

foreign import ccall "&unison_numeric_map_sqrt_f64" p_map_sqrt_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_i2f" map_i2f :: Map1

foreign import ccall "&unison_numeric_map_i2f" p_map_i2f :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_n2f" map_n2f :: Map1

foreign import ccall "&unison_numeric_map_n2f" p_map_n2f :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_trunc_f2i" map_trunc_f2i :: Map1

foreign import ccall "&unison_numeric_map_trunc_f2i" p_map_trunc_f2i :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_round_f2i" map_round_f2i :: Map1

foreign import ccall "&unison_numeric_map_round_f2i" p_map_round_f2i :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_ceil_f2i" map_ceil_f2i :: Map1

foreign import ccall "&unison_numeric_map_ceil_f2i" p_map_ceil_f2i :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_floor_f2i" map_floor_f2i :: Map1

foreign import ccall "&unison_numeric_map_floor_f2i" p_map_floor_f2i :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_abs_f64" map_abs_f64 :: Map1

foreign import ccall "&unison_numeric_map_abs_f64" p_map_abs_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_exp_f64" map_exp_f64 :: Map1

foreign import ccall "&unison_numeric_map_exp_f64" p_map_exp_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_log_f64" map_log_f64 :: Map1

foreign import ccall "&unison_numeric_map_log_f64" p_map_log_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_sin_f64" map_sin_f64 :: Map1

foreign import ccall "&unison_numeric_map_sin_f64" p_map_sin_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_cos_f64" map_cos_f64 :: Map1

foreign import ccall "&unison_numeric_map_cos_f64" p_map_cos_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_tan_f64" map_tan_f64 :: Map1

foreign import ccall "&unison_numeric_map_tan_f64" p_map_tan_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_asin_f64" map_asin_f64 :: Map1

foreign import ccall "&unison_numeric_map_asin_f64" p_map_asin_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_acos_f64" map_acos_f64 :: Map1

foreign import ccall "&unison_numeric_map_acos_f64" p_map_acos_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_atan_f64" map_atan_f64 :: Map1

foreign import ccall "&unison_numeric_map_atan_f64" p_map_atan_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_sinh_f64" map_sinh_f64 :: Map1

foreign import ccall "&unison_numeric_map_sinh_f64" p_map_sinh_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_cosh_f64" map_cosh_f64 :: Map1

foreign import ccall "&unison_numeric_map_cosh_f64" p_map_cosh_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_tanh_f64" map_tanh_f64 :: Map1

foreign import ccall "&unison_numeric_map_tanh_f64" p_map_tanh_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_asinh_f64" map_asinh_f64 :: Map1

foreign import ccall "&unison_numeric_map_asinh_f64" p_map_asinh_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_acosh_f64" map_acosh_f64 :: Map1

foreign import ccall "&unison_numeric_map_acosh_f64" p_map_acosh_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_atanh_f64" map_atanh_f64 :: Map1

foreign import ccall "&unison_numeric_map_atanh_f64" p_map_atanh_f64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_neg_i64" map_neg_i64 :: Map1

foreign import ccall "&unison_numeric_map_neg_i64" p_map_neg_i64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_sgn_i64" map_sgn_i64 :: Map1

foreign import ccall "&unison_numeric_map_sgn_i64" p_map_sgn_i64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_inc_u64" map_inc_u64 :: Map1

foreign import ccall "&unison_numeric_map_inc_u64" p_map_inc_u64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_compl_u64" map_compl_u64 :: Map1

foreign import ccall "&unison_numeric_map_compl_u64" p_map_compl_u64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_trunc0_i64" map_trunc0_i64 :: Map1

foreign import ccall "&unison_numeric_map_trunc0_i64" p_map_trunc0_i64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_pop_u64" map_pop_u64 :: Map1

foreign import ccall "&unison_numeric_map_pop_u64" p_map_pop_u64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_clz_u64" map_clz_u64 :: Map1

foreign import ccall "&unison_numeric_map_clz_u64" p_map_clz_u64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_ctz_u64" map_ctz_u64 :: Map1

foreign import ccall "&unison_numeric_map_ctz_u64" p_map_ctz_u64 :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_copy" map_copy :: Map1

foreign import ccall "&unison_numeric_map_copy" p_map_copy :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_even_bits" map_even_bits :: Map1

foreign import ccall "&unison_numeric_map_even_bits" p_map_even_bits :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_map_odd_bits" map_odd_bits :: Map1

foreign import ccall "&unison_numeric_map_odd_bits" p_map_odd_bits :: FunPtr Map1

type ZipC = MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO Int64

type KMapC = MutableByteArray# RealWorld -> Int64 -> Word64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO Int64

foreign import ccall unsafe "unison_numeric_zip_div_u64" zip_div_u64 :: ZipC

foreign import ccall "&unison_numeric_zip_div_u64" p_zip_div_u64 :: FunPtr ZipC

foreign import ccall unsafe "unison_numeric_kmap_div_u64" kmap_div_u64 :: KMapC

foreign import ccall "&unison_numeric_kmap_div_u64" p_kmap_div_u64 :: FunPtr KMapC

foreign import ccall unsafe "unison_numeric_zip_mod_u64" zip_mod_u64 :: ZipC

foreign import ccall "&unison_numeric_zip_mod_u64" p_zip_mod_u64 :: FunPtr ZipC

foreign import ccall unsafe "unison_numeric_kmap_mod_u64" kmap_mod_u64 :: KMapC

foreign import ccall "&unison_numeric_kmap_mod_u64" p_kmap_mod_u64 :: FunPtr KMapC

foreign import ccall unsafe "unison_numeric_zip_div_i64" zip_div_i64 :: ZipC

foreign import ccall "&unison_numeric_zip_div_i64" p_zip_div_i64 :: FunPtr ZipC

foreign import ccall unsafe "unison_numeric_kmap_div_i64" kmap_div_i64 :: KMapC

foreign import ccall "&unison_numeric_kmap_div_i64" p_kmap_div_i64 :: FunPtr KMapC

foreign import ccall unsafe "unison_numeric_zip_mod_i64" zip_mod_i64 :: ZipC

foreign import ccall "&unison_numeric_zip_mod_i64" p_zip_mod_i64 :: FunPtr ZipC

foreign import ccall unsafe "unison_numeric_kmap_mod_i64" kmap_mod_i64 :: KMapC

foreign import ccall "&unison_numeric_kmap_mod_i64" p_kmap_mod_i64 :: FunPtr KMapC

foreign import ccall unsafe "unison_numeric_zip_shl_u64" zip_shl_u64 :: ZipC

foreign import ccall "&unison_numeric_zip_shl_u64" p_zip_shl_u64 :: FunPtr ZipC

foreign import ccall unsafe "unison_numeric_kmap_shl_u64" kmap_shl_u64 :: KMapC

foreign import ccall "&unison_numeric_kmap_shl_u64" p_kmap_shl_u64 :: FunPtr KMapC

foreign import ccall unsafe "unison_numeric_zip_shr_u64" zip_shr_u64 :: ZipC

foreign import ccall "&unison_numeric_zip_shr_u64" p_zip_shr_u64 :: FunPtr ZipC

foreign import ccall unsafe "unison_numeric_kmap_shr_u64" kmap_shr_u64 :: KMapC

foreign import ccall "&unison_numeric_kmap_shr_u64" p_kmap_shr_u64 :: FunPtr KMapC

foreign import ccall unsafe "unison_numeric_zip_shr_i64" zip_shr_i64 :: ZipC

foreign import ccall "&unison_numeric_zip_shr_i64" p_zip_shr_i64 :: FunPtr ZipC

foreign import ccall unsafe "unison_numeric_kmap_shr_i64" kmap_shr_i64 :: KMapC

foreign import ccall "&unison_numeric_kmap_shr_i64" p_kmap_shr_i64 :: FunPtr KMapC

foreign import ccall unsafe "unison_numeric_zip_pow_f64" zip_pow_f64 :: Zip

foreign import ccall "&unison_numeric_zip_pow_f64" p_zip_pow_f64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_kmap_pow_f64" kmap_pow_f64 :: KMapF

foreign import ccall "&unison_numeric_kmap_pow_f64" p_kmap_pow_f64 :: FunPtr KMapF

foreign import ccall unsafe "unison_numeric_zip_logbase_f64" zip_logbase_f64 :: Zip

foreign import ccall "&unison_numeric_zip_logbase_f64" p_zip_logbase_f64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_kmap_logbase_f64" kmap_logbase_f64 :: KMapF

foreign import ccall "&unison_numeric_kmap_logbase_f64" p_kmap_logbase_f64 :: FunPtr KMapF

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

foreign import ccall "&unison_numeric_cmp_lt_f64" p_cmp_lt_f64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_cmp_gt_f64" cmp_gt_f64 :: Zip

foreign import ccall "&unison_numeric_cmp_gt_f64" p_cmp_gt_f64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_cmp_le_f64" cmp_le_f64 :: Zip

foreign import ccall "&unison_numeric_cmp_le_f64" p_cmp_le_f64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_cmp_ge_f64" cmp_ge_f64 :: Zip

foreign import ccall "&unison_numeric_cmp_ge_f64" p_cmp_ge_f64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_cmp_eq_f64" cmp_eq_f64 :: Zip

foreign import ccall "&unison_numeric_cmp_eq_f64" p_cmp_eq_f64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_cmp_ne_f64" cmp_ne_f64 :: Zip

foreign import ccall "&unison_numeric_cmp_ne_f64" p_cmp_ne_f64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_cmp_lt_u64" cmp_lt_u64 :: Zip

foreign import ccall "&unison_numeric_cmp_lt_u64" p_cmp_lt_u64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_cmp_gt_u64" cmp_gt_u64 :: Zip

foreign import ccall "&unison_numeric_cmp_gt_u64" p_cmp_gt_u64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_cmp_le_u64" cmp_le_u64 :: Zip

foreign import ccall "&unison_numeric_cmp_le_u64" p_cmp_le_u64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_cmp_ge_u64" cmp_ge_u64 :: Zip

foreign import ccall "&unison_numeric_cmp_ge_u64" p_cmp_ge_u64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_cmp_eq_u64" cmp_eq_u64 :: Zip

foreign import ccall "&unison_numeric_cmp_eq_u64" p_cmp_eq_u64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_cmp_lt_i64" cmp_lt_i64 :: Zip

foreign import ccall "&unison_numeric_cmp_lt_i64" p_cmp_lt_i64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_cmp_gt_i64" cmp_gt_i64 :: Zip

foreign import ccall "&unison_numeric_cmp_gt_i64" p_cmp_gt_i64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_cmp_le_i64" cmp_le_i64 :: Zip

foreign import ccall "&unison_numeric_cmp_le_i64" p_cmp_le_i64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_cmp_ge_i64" cmp_ge_i64 :: Zip

foreign import ccall "&unison_numeric_cmp_ge_i64" p_cmp_ge_i64 :: FunPtr Zip

foreign import ccall unsafe "unison_numeric_kcmp_lt_f64" kcmp_lt_f64 :: KCmpF

foreign import ccall "&unison_numeric_kcmp_lt_f64" p_kcmp_lt_f64 :: FunPtr KCmpF

foreign import ccall unsafe "unison_numeric_kcmp_gt_f64" kcmp_gt_f64 :: KCmpF

foreign import ccall "&unison_numeric_kcmp_gt_f64" p_kcmp_gt_f64 :: FunPtr KCmpF

foreign import ccall unsafe "unison_numeric_kcmp_le_f64" kcmp_le_f64 :: KCmpF

foreign import ccall "&unison_numeric_kcmp_le_f64" p_kcmp_le_f64 :: FunPtr KCmpF

foreign import ccall unsafe "unison_numeric_kcmp_ge_f64" kcmp_ge_f64 :: KCmpF

foreign import ccall "&unison_numeric_kcmp_ge_f64" p_kcmp_ge_f64 :: FunPtr KCmpF

foreign import ccall unsafe "unison_numeric_kcmp_eq_f64" kcmp_eq_f64 :: KCmpF

foreign import ccall "&unison_numeric_kcmp_eq_f64" p_kcmp_eq_f64 :: FunPtr KCmpF

foreign import ccall unsafe "unison_numeric_kcmp_ne_f64" kcmp_ne_f64 :: KCmpF

foreign import ccall "&unison_numeric_kcmp_ne_f64" p_kcmp_ne_f64 :: FunPtr KCmpF

foreign import ccall unsafe "unison_numeric_kcmp_lt_u64" kcmp_lt_u64 :: KCmpU

foreign import ccall "&unison_numeric_kcmp_lt_u64" p_kcmp_lt_u64 :: FunPtr KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_gt_u64" kcmp_gt_u64 :: KCmpU

foreign import ccall "&unison_numeric_kcmp_gt_u64" p_kcmp_gt_u64 :: FunPtr KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_le_u64" kcmp_le_u64 :: KCmpU

foreign import ccall "&unison_numeric_kcmp_le_u64" p_kcmp_le_u64 :: FunPtr KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_ge_u64" kcmp_ge_u64 :: KCmpU

foreign import ccall "&unison_numeric_kcmp_ge_u64" p_kcmp_ge_u64 :: FunPtr KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_eq_u64" kcmp_eq_u64 :: KCmpU

foreign import ccall "&unison_numeric_kcmp_eq_u64" p_kcmp_eq_u64 :: FunPtr KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_lt_i64" kcmp_lt_i64 :: KCmpU

foreign import ccall "&unison_numeric_kcmp_lt_i64" p_kcmp_lt_i64 :: FunPtr KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_gt_i64" kcmp_gt_i64 :: KCmpU

foreign import ccall "&unison_numeric_kcmp_gt_i64" p_kcmp_gt_i64 :: FunPtr KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_le_i64" kcmp_le_i64 :: KCmpU

foreign import ccall "&unison_numeric_kcmp_le_i64" p_kcmp_le_i64 :: FunPtr KCmpU

foreign import ccall unsafe "unison_numeric_kcmp_ge_i64" kcmp_ge_i64 :: KCmpU

foreign import ccall "&unison_numeric_kcmp_ge_i64" p_kcmp_ge_i64 :: FunPtr KCmpU

foreign import ccall "&unison_numeric_cmp_ne_u64" p_cmp_ne_u64 :: FunPtr Zip

foreign import ccall "&unison_numeric_kcmp_ne_u64" p_kcmp_ne_u64 :: FunPtr KCmpU

foreign import ccall unsafe "unison_numeric_not_bits" not_bits :: Map1

foreign import ccall "&unison_numeric_not_bits" p_not_bits :: FunPtr Map1

foreign import ccall unsafe "unison_numeric_compress"
  c_compress ::
    MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO Int64

-- | compress for word elements: the elements of src whose mask bit is set,
-- to dst from dOff; the count.
compressWords :: MPrimArr -> Int -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO Int
compressWords (MPrimArr (MutableByteArray d)) dOff (MPrimArr (MutableByteArray m)) mOff (MPrimArr (MutableByteArray s)) sOff n =
  fromIntegral <$> c_compress d (i64 dOff) m (i64 mOff) s (i64 sOff) (i64 n)

-- | A comparison's kernels into Bits: on two arrays, and with the scalar
-- first (its word), by the builtin's name.
comparisonKernels :: Text -> Maybe (Bool, FunPtr Zip, FunPtr ())
comparisonKernels = \case
  "Nat.!=" -> Just (False, p_cmp_ne_u64, castFunPtr p_kcmp_ne_u64)
  "Int.!=" -> Just (False, p_cmp_ne_u64, castFunPtr p_kcmp_ne_u64)
  name -> case comparison name of
    Just (CmpF _ _ _ z k) -> Just (True, z, castFunPtr k)
    Just (CmpU _ _ _ _ z k) -> Just (False, z, castFunPtr k)
    Nothing -> Nothing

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

foreign import ccall unsafe "unison_numeric_kzip3_muladd_f64"
  kzip3_muladd_f64 ::
    MutableByteArray# RealWorld -> Int64 -> Double -> MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO ()

foreign import ccall "&unison_numeric_kzip3_muladd_f64"
  p_kzip3_muladd_f64 ::
    FunPtr (MutableByteArray# RealWorld -> Int64 -> Double -> MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO ())

foreign import ccall unsafe "unison_numeric_fill_u64"
  c_fill_u64 :: MutableByteArray# RealWorld -> Int64 -> Word64 -> Int64 -> IO ()

-- | Fills @n@ words of an array from @off@ with @w@ (not for Bits).
fillU64 :: MPrimArr -> Int -> Word64 -> Int -> IO ()
fillU64 (MPrimArr (MutableByteArray a)) off w n = c_fill_u64 a (i64 off) w (i64 n)

foreign import ccall unsafe "unison_numeric_first_index_at_least"
  c_first_index_at_least :: MutableByteArray# RealWorld -> Int64 -> Int64 -> Word64 -> IO Int64

-- | The first @i < n@ with @index[off + i] >= bound@.
firstIndexAtLeast :: MPrimArr -> Int -> Int -> Word64 -> IO (Maybe Int)
firstIndexAtLeast (MPrimArr (MutableByteArray a)) off n bound = do
  r <- c_first_index_at_least a (i64 off) (i64 n) bound
  pure (if r < 0 then Nothing else Just (fromIntegral r))

-- scatterWith f: dst dOff src sOff index iOff len
type Scatter = MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_scatter_set_u64" scatter_set_u64 :: Scatter

foreign import ccall unsafe "unison_numeric_scatter_add_f64" scatter_add_f64 :: Scatter

foreign import ccall unsafe "unison_numeric_scatter_sub_f64" scatter_sub_f64 :: Scatter

foreign import ccall unsafe "unison_numeric_scatter_mul_f64" scatter_mul_f64 :: Scatter

foreign import ccall unsafe "unison_numeric_scatter_div_f64" scatter_div_f64 :: Scatter

foreign import ccall unsafe "unison_numeric_scatter_min_f64" scatter_min_f64 :: Scatter

foreign import ccall unsafe "unison_numeric_scatter_max_f64" scatter_max_f64 :: Scatter

foreign import ccall unsafe "unison_numeric_scatter_add_u64" scatter_add_u64 :: Scatter

foreign import ccall unsafe "unison_numeric_scatter_sub_u64" scatter_sub_u64 :: Scatter

foreign import ccall unsafe "unison_numeric_scatter_mul_u64" scatter_mul_u64 :: Scatter

foreign import ccall unsafe "unison_numeric_scatter_drop_u64" scatter_drop_u64 :: Scatter

foreign import ccall unsafe "unison_numeric_scatter_and_u64" scatter_and_u64 :: Scatter

foreign import ccall unsafe "unison_numeric_scatter_or_u64" scatter_or_u64 :: Scatter

foreign import ccall unsafe "unison_numeric_scatter_xor_u64" scatter_xor_u64 :: Scatter

-- | The scatter kernel of a combining builtin, and the kinds it takes
-- (the destination's and the source's, the same).
scatterOp :: Text -> Maybe (Scatter, [Kind])
scatterOp = \case
  "Float.+" -> f scatter_add_f64
  "Float.-" -> f scatter_sub_f64
  "Float.*" -> f scatter_mul_f64
  "Float./" -> f scatter_div_f64
  "Float.min" -> f scatter_min_f64
  "Float.max" -> f scatter_max_f64
  "Nat.+" -> n scatter_add_u64
  "Nat.*" -> n scatter_mul_u64
  "Nat.drop" -> n scatter_drop_u64
  "Nat.and" -> n scatter_and_u64
  "Nat.or" -> n scatter_or_u64
  "Nat.xor" -> n scatter_xor_u64
  "Int.+" -> i scatter_add_u64
  "Int.-" -> i scatter_sub_u64
  "Int.*" -> i scatter_mul_u64
  "Int.and" -> i scatter_and_u64
  "Int.or" -> i scatter_or_u64
  "Int.xor" -> i scatter_xor_u64
  -- plain scatter, from the lambda _ x -> x
  "set" -> Just (scatter_set_u64, [Floats, Ints, Nats])
  _ -> Nothing
  where
    f k = Just (k, [Floats])
    n k = Just (k, [Nats])
    i k = Just (k, [Ints])

-- | scatterWith f dst dOff src sOff index iOff len, for a recognized
-- builtin f; the indices have been checked.
kernelScatterWith :: Val -> MPrimArr -> Int -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO Bool
kernelScatterWith f dst dOff src sOff ix iOff n
  | not kernelsOn = pure False
  | otherwise = case recognize f of
      Just (Fn name) | Just (k, ks) <- scatterOp name -> scatterWithKernel k ks dst dOff src sOff ix iOff n
      _ -> pure False

foreign import ccall unsafe "unison_numeric_zip3_muladd_f64"
  zip3_muladd_f64 ::
    MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO ()

foreign import ccall "&unison_numeric_zip3_muladd_f64"
  p_zip3_muladd_f64 ::
    FunPtr (MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO ())

-- | Runs a scatter kernel if the destination and source have one of its
-- kinds.
scatterWithKernel :: Scatter -> [Kind] -> MPrimArr -> Int -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO Bool
scatterWithKernel k ks dst@(MPrimArr (MutableByteArray d)) dOff src@(MPrimArr (MutableByteArray s)) sOff (MPrimArr (MutableByteArray x)) iOff n = do
  dk <- P.kind dst
  sk <- P.kind src
  if dk == sk && dk `elem` ks
    then True <$ k d (i64 dOff) s (i64 sOff) x (i64 iOff) (i64 n)
    else pure False

-- | A comparison builtin: the kind of its operands, and its kernels.
data Comparison
  = CmpF Zip KCmpF KFilterF (FunPtr Zip) (FunPtr KCmpF)
  | CmpU Kind Zip KCmpU KFilterU (FunPtr Zip) (FunPtr KCmpU)

comparison :: Text -> Maybe Comparison
comparison = \case
  "Float.<" -> Just (CmpF cmp_lt_f64 kcmp_lt_f64 kfilter_lt_f64 p_cmp_lt_f64 p_kcmp_lt_f64)
  "Float.>" -> Just (CmpF cmp_gt_f64 kcmp_gt_f64 kfilter_gt_f64 p_cmp_gt_f64 p_kcmp_gt_f64)
  "Float.<=" -> Just (CmpF cmp_le_f64 kcmp_le_f64 kfilter_le_f64 p_cmp_le_f64 p_kcmp_le_f64)
  "Float.>=" -> Just (CmpF cmp_ge_f64 kcmp_ge_f64 kfilter_ge_f64 p_cmp_ge_f64 p_kcmp_ge_f64)
  "Float.==" -> Just (CmpF cmp_eq_f64 kcmp_eq_f64 kfilter_eq_f64 p_cmp_eq_f64 p_kcmp_eq_f64)
  "Float.!=" -> Just (CmpF cmp_ne_f64 kcmp_ne_f64 kfilter_ne_f64 p_cmp_ne_f64 p_kcmp_ne_f64)
  "Nat.<" -> Just (CmpU Nats cmp_lt_u64 kcmp_lt_u64 kfilter_lt_u64 p_cmp_lt_u64 p_kcmp_lt_u64)
  "Nat.>" -> Just (CmpU Nats cmp_gt_u64 kcmp_gt_u64 kfilter_gt_u64 p_cmp_gt_u64 p_kcmp_gt_u64)
  "Nat.<=" -> Just (CmpU Nats cmp_le_u64 kcmp_le_u64 kfilter_le_u64 p_cmp_le_u64 p_kcmp_le_u64)
  "Nat.>=" -> Just (CmpU Nats cmp_ge_u64 kcmp_ge_u64 kfilter_ge_u64 p_cmp_ge_u64 p_kcmp_ge_u64)
  "Nat.==" -> Just (CmpU Nats cmp_eq_u64 kcmp_eq_u64 kfilter_eq_u64 p_cmp_eq_u64 p_kcmp_eq_u64)
  "Int.<" -> Just (CmpU Ints cmp_lt_i64 kcmp_lt_i64 kfilter_lt_i64 p_cmp_lt_i64 p_kcmp_lt_i64)
  "Int.>" -> Just (CmpU Ints cmp_gt_i64 kcmp_gt_i64 kfilter_gt_i64 p_cmp_gt_i64 p_kcmp_gt_i64)
  "Int.<=" -> Just (CmpU Ints cmp_le_i64 kcmp_le_i64 kfilter_le_i64 p_cmp_le_i64 p_kcmp_le_i64)
  "Int.>=" -> Just (CmpU Ints cmp_ge_i64 kcmp_ge_i64 kfilter_ge_i64 p_cmp_ge_i64 p_kcmp_ge_i64)
  "Int.==" -> Just (CmpU Ints cmp_eq_u64 kcmp_eq_u64 kfilter_eq_u64 p_cmp_eq_u64 p_kcmp_eq_u64)
  _ -> Nothing

foreign import ccall unsafe "unison_numeric_scan_add_u64"
  c_scan_add_u64 ::
    MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> Word64 -> IO ()

-- | A binary builtin with an elementwise kernel: the kinds of its operands
-- and of its result, its kernel on two arrays and its kernel with the
-- scalar first. A kernel returns False, having written nothing, when an
-- operand would make the builtin fail; the generic loop then raises.
data Binary = Binary
  { binSrc :: Kind,
    binDst :: Kind,
    binZip :: MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO Bool,
    binKMap :: MutableByteArray# RealWorld -> Int64 -> Word64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO Bool,
    -- | the C kernels, for plans run in C (Unison.Runtime.PrimArray.Lambda):
    -- the form of the scalar-first kernel's scalar and result, and the two
    binForm :: BinForm,
    binZipP :: FunPtr (),
    binKMapP :: FunPtr ()
  }

-- | A binary kernel's form: the scalar a Double, a word, or a word with
-- the result whether the kernel ran (a checked operation).
data BinForm = BinFloat | BinWord | BinChecked
  deriving (Eq)

binF :: (Zip, FunPtr Zip) -> (KMapF, FunPtr KMapF) -> Binary
binF (z, zp) (k, kp) =
  Binary Floats Floats (\d o x xo y yo n -> True <$ z d o x xo y yo n) (\d o w x xo n -> True <$ k d o (castWord64ToDouble w) x xo n) BinFloat (castFunPtr zp) (castFunPtr kp)

binU :: Kind -> Kind -> (Zip, FunPtr Zip) -> (KMapU, FunPtr KMapU) -> Binary
binU sk dk (z, zp) (k, kp) = Binary sk dk (\d o x xo y yo n -> True <$ z d o x xo y yo n) (\d o w x xo n -> True <$ k d o w x xo n) BinWord (castFunPtr zp) (castFunPtr kp)

binC :: Kind -> (ZipC, FunPtr ZipC) -> (KMapC, FunPtr KMapC) -> Binary
binC kd (z, zp) (k, kp) = Binary kd kd (\d o x xo y yo n -> (/= 0) <$> z d o x xo y yo n) (\d o w x xo n -> (/= 0) <$> k d o w x xo n) BinChecked (castFunPtr zp) (castFunPtr kp)

binary :: Text -> Maybe Binary
binary = \case
  "Float.+" -> Just (binF (zip_add_f64, p_zip_add_f64) (kmap_add_f64, p_kmap_add_f64))
  "Float.-" -> Just (binF (zip_sub_f64, p_zip_sub_f64) (kmap_sub_f64, p_kmap_sub_f64))
  "Float.*" -> Just (binF (zip_mul_f64, p_zip_mul_f64) (kmap_mul_f64, p_kmap_mul_f64))
  "Float./" -> Just (binF (zip_div_f64, p_zip_div_f64) (kmap_div_f64, p_kmap_div_f64))
  "Float.min" -> Just (binF (zip_min_f64, p_zip_min_f64) (kmap_min_f64, p_kmap_min_f64))
  "Float.max" -> Just (binF (zip_max_f64, p_zip_max_f64) (kmap_max_f64, p_kmap_max_f64))
  "Float.pow" -> Just (binF (zip_pow_f64, p_zip_pow_f64) (kmap_pow_f64, p_kmap_pow_f64))
  "Float.logBase" -> Just (binF (zip_logbase_f64, p_zip_logbase_f64) (kmap_logbase_f64, p_kmap_logbase_f64))
  "Nat.+" -> Just (binU Nats Nats (zip_add_u64, p_zip_add_u64) (kmap_add_u64, p_kmap_add_u64))
  "Nat.*" -> Just (binU Nats Nats (zip_mul_u64, p_zip_mul_u64) (kmap_mul_u64, p_kmap_mul_u64))
  "Nat.-" -> Just (binU Nats Ints (zip_sub_u64, p_zip_sub_u64) (kmap_sub_u64, p_kmap_sub_u64))
  "Nat.sub" -> Just (binU Nats Ints (zip_sub_u64, p_zip_sub_u64) (kmap_sub_u64, p_kmap_sub_u64))
  "Nat.drop" -> Just (binU Nats Nats (zip_drop_u64, p_zip_drop_u64) (kmap_drop_u64, p_kmap_drop_u64))
  "Nat.and" -> Just (binU Nats Nats (zip_and_u64, p_zip_and_u64) (kmap_and_u64, p_kmap_and_u64))
  "Nat.or" -> Just (binU Nats Nats (zip_or_u64, p_zip_or_u64) (kmap_or_u64, p_kmap_or_u64))
  "Nat.xor" -> Just (binU Nats Nats (zip_xor_u64, p_zip_xor_u64) (kmap_xor_u64, p_kmap_xor_u64))
  "Nat./" -> Just (binC Nats (zip_div_u64, p_zip_div_u64) (kmap_div_u64, p_kmap_div_u64))
  "Nat.mod" -> Just (binC Nats (zip_mod_u64, p_zip_mod_u64) (kmap_mod_u64, p_kmap_mod_u64))
  "Int.+" -> Just (binU Ints Ints (zip_add_u64, p_zip_add_u64) (kmap_add_u64, p_kmap_add_u64))
  "Int.-" -> Just (binU Ints Ints (zip_sub_u64, p_zip_sub_u64) (kmap_sub_u64, p_kmap_sub_u64))
  "Int.*" -> Just (binU Ints Ints (zip_mul_u64, p_zip_mul_u64) (kmap_mul_u64, p_kmap_mul_u64))
  "Int.and" -> Just (binU Ints Ints (zip_and_u64, p_zip_and_u64) (kmap_and_u64, p_kmap_and_u64))
  "Int.or" -> Just (binU Ints Ints (zip_or_u64, p_zip_or_u64) (kmap_or_u64, p_kmap_or_u64))
  "Int.xor" -> Just (binU Ints Ints (zip_xor_u64, p_zip_xor_u64) (kmap_xor_u64, p_kmap_xor_u64))
  "Int./" -> Just (binC Ints (zip_div_i64, p_zip_div_i64) (kmap_div_i64, p_kmap_div_i64))
  "Int.mod" -> Just (binC Ints (zip_mod_i64, p_zip_mod_i64) (kmap_mod_i64, p_kmap_mod_i64))
  _ -> Nothing

-- | The shifts: the value's kind, the amounts are Nats.
shift :: Text -> Maybe (Kind, ZipC, KMapC, FunPtr ZipC, FunPtr KMapC)
shift = \case
  "Nat.shiftLeft" -> Just (Nats, zip_shl_u64, kmap_shl_u64, p_zip_shl_u64, p_kmap_shl_u64)
  "Nat.shiftRight" -> Just (Nats, zip_shr_u64, kmap_shr_u64, p_zip_shr_u64, p_kmap_shr_u64)
  "Int.shiftLeft" -> Just (Ints, zip_shl_u64, kmap_shl_u64, p_zip_shl_u64, p_kmap_shl_u64)
  "Int.shiftRight" -> Just (Ints, zip_shr_i64, kmap_shr_i64, p_zip_shr_i64, p_kmap_shr_i64)
  _ -> Nothing

-- | A unary builtin with a kernel: the kernel, the source kind, the
-- destination kind, and the kernel's address.
unary :: Text -> Maybe (Map1, Kind, Kind, FunPtr Map1)
unary = \case
  "Float.sqrt" -> Just (map_sqrt_f64, Floats, Floats, p_map_sqrt_f64)
  "Int.toFloat" -> Just (map_i2f, Ints, Floats, p_map_i2f)
  "Nat.toFloat" -> Just (map_n2f, Nats, Floats, p_map_n2f)
  "Float.truncate" -> Just (map_trunc_f2i, Floats, Ints, p_map_trunc_f2i)
  "Float.round" -> Just (map_round_f2i, Floats, Ints, p_map_round_f2i)
  "Float.ceiling" -> Just (map_ceil_f2i, Floats, Ints, p_map_ceil_f2i)
  "Float.floor" -> Just (map_floor_f2i, Floats, Ints, p_map_floor_f2i)
  "Float.abs" -> Just (map_abs_f64, Floats, Floats, p_map_abs_f64)
  "Float.exp" -> Just (map_exp_f64, Floats, Floats, p_map_exp_f64)
  "Float.log" -> Just (map_log_f64, Floats, Floats, p_map_log_f64)
  "Float.sin" -> Just (map_sin_f64, Floats, Floats, p_map_sin_f64)
  "Float.cos" -> Just (map_cos_f64, Floats, Floats, p_map_cos_f64)
  "Float.tan" -> Just (map_tan_f64, Floats, Floats, p_map_tan_f64)
  "Float.asin" -> Just (map_asin_f64, Floats, Floats, p_map_asin_f64)
  "Float.acos" -> Just (map_acos_f64, Floats, Floats, p_map_acos_f64)
  "Float.atan" -> Just (map_atan_f64, Floats, Floats, p_map_atan_f64)
  "Float.sinh" -> Just (map_sinh_f64, Floats, Floats, p_map_sinh_f64)
  "Float.cosh" -> Just (map_cosh_f64, Floats, Floats, p_map_cosh_f64)
  "Float.tanh" -> Just (map_tanh_f64, Floats, Floats, p_map_tanh_f64)
  "Float.asinh" -> Just (map_asinh_f64, Floats, Floats, p_map_asinh_f64)
  "Float.acosh" -> Just (map_acosh_f64, Floats, Floats, p_map_acosh_f64)
  "Float.atanh" -> Just (map_atanh_f64, Floats, Floats, p_map_atanh_f64)
  "Float.toRepresentation" -> Just (map_copy, Floats, Nats, p_map_copy)
  "Float.fromRepresentation" -> Just (map_copy, Nats, Floats, p_map_copy)
  "Int.negate" -> Just (map_neg_i64, Ints, Ints, p_map_neg_i64)
  "Int.signum" -> Just (map_sgn_i64, Ints, Ints, p_map_sgn_i64)
  "Int.increment" -> Just (map_inc_u64, Ints, Ints, p_map_inc_u64)
  "Int.complement" -> Just (map_compl_u64, Ints, Ints, p_map_compl_u64)
  "Int.truncate0" -> Just (map_trunc0_i64, Ints, Nats, p_map_trunc0_i64)
  "Int.popCount" -> Just (map_pop_u64, Ints, Nats, p_map_pop_u64)
  "Int.leadingZeros" -> Just (map_clz_u64, Ints, Nats, p_map_clz_u64)
  "Int.trailingZeros" -> Just (map_ctz_u64, Ints, Nats, p_map_ctz_u64)
  "Int.toRepresentation" -> Just (map_copy, Ints, Nats, p_map_copy)
  "Int.fromRepresentation" -> Just (map_copy, Nats, Ints, p_map_copy)
  "Int.isEven" -> Just (map_even_bits, Ints, Bits, p_map_even_bits)
  "Int.isOdd" -> Just (map_odd_bits, Ints, Bits, p_map_odd_bits)
  "Nat.increment" -> Just (map_inc_u64, Nats, Nats, p_map_inc_u64)
  "Nat.complement" -> Just (map_compl_u64, Nats, Nats, p_map_compl_u64)
  "Nat.popCount" -> Just (map_pop_u64, Nats, Nats, p_map_pop_u64)
  "Nat.leadingZeros" -> Just (map_clz_u64, Nats, Nats, p_map_clz_u64)
  "Nat.trailingZeros" -> Just (map_ctz_u64, Nats, Nats, p_map_ctz_u64)
  "Nat.toInt" -> Just (map_copy, Nats, Ints, p_map_copy)
  "Nat.isEven" -> Just (map_even_bits, Nats, Bits, p_map_even_bits)
  "Nat.isOdd" -> Just (map_odd_bits, Nats, Bits, p_map_odd_bits)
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
      Just (Fn name) | Just (k, sk, dk, _) <- unary name -> do
        ks <- kinds [src, dst]
        if ks == [sk, dk] then True <$ k d (i64 dOff) s (i64 sOff) (i64 n) else pure False
      Just (FnK name w) | Just c <- comparison name -> do
        ks <- kinds [src, dst]
        case c of
          CmpF _ k _ _ _ | ks == [Floats, Bits] -> True <$ k d (i64 dOff) (castWord64ToDouble w) s (i64 sOff) (i64 n)
          CmpU kd _ k _ _ _ | ks == [kd, Bits] -> True <$ k d (i64 dOff) w s (i64 sOff) (i64 n)
          _ -> pure False
      Just (FnK name w) | Just b <- binary name -> do
        ks <- kinds [src, dst]
        if ks == [binSrc b, binDst b]
          then binKMap b d (i64 dOff) w s (i64 sOff) (i64 n)
          else pure False
      Just (FnK name w) | Just (vk, _, k, _, _) <- shift name -> do
        ks <- kinds [src, dst]
        if ks == [Nats, vk] then (/= 0) <$> k d (i64 dOff) w s (i64 sOff) (i64 n) else pure False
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
          CmpF z _ _ _ _ | ks == [Bits, Floats, Floats] -> run z
          CmpU kd z _ _ _ _ | ks == [Bits, kd, kd] -> run z
          _ -> pure False
      Just name | Just op <- binary name -> do
        ks <- kinds [dst, a, b]
        if ks == [binDst op, binSrc op, binSrc op]
          then binZip op d (i64 dOff) x (i64 aOff) y (i64 bOff) (i64 n)
          else pure False
      Just name | Just (vk, z, _, _, _) <- shift name -> do
        ks <- kinds [dst, a, b]
        if ks == [vk, vk, Nats]
          then (/= 0) <$> z d (i64 dOff) x (i64 aOff) y (i64 bOff) (i64 n)
          else pure False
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
          CmpF _ _ k _ _ | ks == [Floats, Floats] -> Just . fromIntegral <$> k d (i64 dOff) (castWord64ToDouble w) s (i64 sOff) (i64 n)
          CmpU kd _ _ k _ _ | ks == [kd, kd] -> Just . fromIntegral <$> k d (i64 dOff) w s (i64 sOff) (i64 n)
          _ -> pure Nothing
      _ -> pure Nothing
