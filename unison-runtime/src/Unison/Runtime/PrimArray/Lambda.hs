{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Compiled lambdas (numeric.md, "Compiling lambdas"): a function given to
-- a numeric array operation whose body is a straight line of numeric
-- builtins runs as passes over blocks, each pass a builtin's kernel.
--
-- The plan comes from the closure itself: a partial application carries
-- its combinator's code (MCode), and a lambda whose body uses only numeric
-- primitives, literals, its arguments and captured numbers is a sequence
-- of 'Prim1', 'Prim2' and 'Lit' instructions (and the foreign call of
-- @Float.mulAdd@) ending in a 'Yield'. Slot @i@ of the frame is the lifted
-- combinator's @i@-th parameter: the captured values, then the arguments;
-- each instruction pushes its result.
--
-- Each element goes through the same builtins in the same order as a call
-- of the lambda would, so the passes give the generic loop's bits. A step
-- that would fail (a division by zero) refuses its block before writing
-- anything; the operation then reports how many elements it finished, and
-- the generic loop does the rest, raising where it would have.
module Unison.Runtime.PrimArray.Lambda
  ( Plan,
    plan,
    lambdaMap,
    lambdaZipWith,
    lambdaZipWith3,
    lambdaConvolve,
    lambdaScatterWith,
    lambdaFilter,
    blockSize,
  )
where

import Control.Monad (replicateM)
import Data.Int (Int64)
import Data.IntMap.Strict qualified as IM
import Data.Primitive.ByteArray (MutableByteArray (..))
import Data.Primitive.PrimArray (primArrayToList)
import Data.Text (Text)
import Data.Word (Word64)
import GHC.Exts (MutableByteArray#, RealWorld)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import Unison.Runtime.Foreign.Function.Type (ForeignFunc (Float_mulAdd))
import Unison.Runtime.MCode
  ( Args (..),
    GCombInfo (..),
    GInstr (..),
    GSection (..),
    MLit (..),
    Prim1 (..),
    Prim2 (..),
  )
import Unison.Runtime.Optimizations (Optimization (Kernels), optimizationSetting)
import Unison.Runtime.PrimArray (Kind (..), MPrimArr (..))
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.PrimArray.Kernels
  ( Binary (..),
    KCmpU,
    KMapC,
    Map1,
    Zip,
    ZipC,
    binary,
    comparisonKernels,
    compressWords,
    fillU64,
    kzip3_muladd_f64,
    map_copy,
    not_bits,
    scatterOp,
    scatterWithKernel,
    shift,
    unary,
    zip3_muladd_f64,
  )
import Unison.Runtime.Stack (Val (..), segToList, pattern PAp, pattern UnboxedTypeTag)

-- * Plans

-- | An operand of a step: an argument of the lambda, a number (a literal
-- or a captured value), or the result of an earlier step.
data Opnd = OArg !Int | OConst !Word64 | OStep !Int

data Op
  = Op1 Map1
  | Op2 Binary
  | -- the value, then the amount (a Nat)
    OpShift ZipC KMapC
  | -- Float.mulAdd
    OpFma
  | -- a comparison, into Bits: on two arrays, and with the scalar first
    OpCmp Zip KCmpU
  | -- Boolean.not
    OpNot

-- | What a step gives: a word per element, or a bit (a Boolean).
data Ty = TWord | TBits
  deriving (Eq)

opTy :: Op -> Ty
opTy = \case
  OpCmp {} -> TBits
  OpNot -> TBits
  _ -> TWord

data Step = Step Op [Opnd]

-- | The steps in order, the result, and its type.
data Plan = Plan [Step] Opnd Ty

-- | The plan of a closure taking @nargs@ arguments, if it is a lambda
-- within the recognized forms.
plan :: Int -> Val -> Maybe Plan
plan nargs (Val _ (PAp _ (LamI arity _ sect _) seg))
  | arity == length caps + nargs,
    Just ws <- traverse number caps =
      body (map OConst ws ++ map OArg [0 .. nargs - 1]) [] sect
  where
    caps = segToList seg
    number (Val u (UnboxedTypeTag _)) = Just (fromIntegral u)
    number _ = Nothing
plan _ _ = Nothing

-- | Walks the code with the frame, top first (slot 0, the first parameter,
-- until something is pushed), and the steps so far, last first. Each
-- step's operands must have the types it takes: words, except for not.
body :: [Opnd] -> [Step] -> GSection comb -> Maybe Plan
body stk acc = \case
  Ins (Lit l) k -> lit l >>= \w -> body (OConst w : stk) acc k
  Ins (Prim1 NOTB i) k -> do
    a <- at i
    typed TBits [a]
    push (Step OpNot [a]) k
  Ins (Prim1 p i) k -> do
    m <- prim1 p
    a <- at i
    typed TWord [a]
    push (Step (Op1 m) [a]) k
  Ins (Prim2 p i j) k -> do
    op <- prim2 p
    a <- at i
    b <- at j
    typed TWord [a, b]
    push (Step op [a, b]) k
  Ins (ForeignCall _ Float_mulAdd (VArgN is)) k
    | [i, j, l] <- primArrayToList is -> do
        os <- traverse at [i, j, l]
        typed TWord os
        push (Step OpFma os) k
  Yield (VArg1 i) -> done =<< at i
  Yield (VArgV i) | length stk - i == 1 -> done =<< at 0
  _ -> Nothing
  where
    at i = case drop i stk of
      o : _ | i >= 0 -> Just o
      _ -> Nothing
    push s = body (OStep (length acc) : stk) (s : acc)
    steps = reverse acc
    tyOf = \case
      OStep k | Step op _ <- steps !! k -> opTy op
      _ -> TWord
    typed t os = if all ((== t) . tyOf) os then Just () else Nothing
    done r = Just (Plan steps r (tyOf r))

lit :: MLit -> Maybe Word64
lit = \case
  MI i -> Just (fromIntegral i)
  MN w -> Just w
  MD d -> Just (castDoubleToWord64 d)
  _ -> Nothing

-- | The kernel of a one-argument primitive, by the builtin it implements.
prim1 :: Prim1 -> Maybe Map1
prim1 p = (\(m, _, _) -> m) <$> (name >>= unary)
  where
    name = case p of
      SQRT -> Just "Float.sqrt"
      ABSF -> Just "Float.abs"
      EXPF -> Just "Float.exp"
      LOGF -> Just "Float.log"
      SINF -> Just "Float.sin"
      COSF -> Just "Float.cos"
      TANF -> Just "Float.tan"
      ASIN -> Just "Float.asin"
      ACOS -> Just "Float.acos"
      ATAN -> Just "Float.atan"
      SINH -> Just "Float.sinh"
      COSH -> Just "Float.cosh"
      TANH -> Just "Float.tanh"
      ASNH -> Just "Float.asinh"
      ACSH -> Just "Float.acosh"
      ATNH -> Just "Float.atanh"
      ITOF -> Just "Int.toFloat"
      NTOF -> Just "Nat.toFloat"
      TRNF -> Just "Float.truncate"
      RNDF -> Just "Float.round"
      CEIL -> Just "Float.ceiling"
      FLOR -> Just "Float.floor"
      NEGI -> Just "Int.negate"
      SGNI -> Just "Int.signum"
      INCI -> Just "Int.increment"
      INCN -> Just "Nat.increment"
      COMN -> Just "Nat.complement"
      COMI -> Just "Int.complement"
      POPC -> Just "Nat.popCount"
      LZRO -> Just "Nat.leadingZeros"
      TZRO -> Just "Nat.trailingZeros"
      TRNC -> Just "Int.truncate0"
      _ -> Nothing

-- | The builtin a two-argument primitive implements.
prim2Name :: Prim2 -> Maybe Text
prim2Name = \case
  ADDF -> Just "Float.+"
  SUBF -> Just "Float.-"
  MULF -> Just "Float.*"
  DIVF -> Just "Float./"
  MINF -> Just "Float.min"
  MAXF -> Just "Float.max"
  POWF -> Just "Float.pow"
  LOGB -> Just "Float.logBase"
  ADDN -> Just "Nat.+"
  ADDI -> Just "Int.+"
  SUBI -> Just "Int.-"
  SUBN -> Just "Nat.sub"
  MULN -> Just "Nat.*"
  MULI -> Just "Int.*"
  DRPN -> Just "Nat.drop"
  DIVN -> Just "Nat./"
  DIVI -> Just "Int./"
  MODN -> Just "Nat.mod"
  MODI -> Just "Int.mod"
  ANDN -> Just "Nat.and"
  ANDI -> Just "Int.and"
  IORN -> Just "Nat.or"
  IORI -> Just "Int.or"
  XORN -> Just "Nat.xor"
  XORI -> Just "Int.xor"
  SHLN -> Just "Nat.shiftLeft"
  SHRN -> Just "Nat.shiftRight"
  SHLI -> Just "Int.shiftLeft"
  SHRI -> Just "Int.shiftRight"
  _ -> Nothing

prim2 :: Prim2 -> Maybe Op
prim2 p
  | Just name <- cmpName p = uncurry OpCmp <$> comparisonKernels name
prim2 p = do
  name <- prim2Name p
  case (binary name, shift name) of
    (Just b, _) -> Just (Op2 b)
    (_, Just (_, z, k)) -> Just (OpShift z k)
    _ -> Nothing

-- | The comparison a primitive is (greater-than is less-than with the
-- operands swapped, in the code).
cmpName :: Prim2 -> Maybe Text
cmpName = \case
  LESF -> Just "Float.<"
  LEQF -> Just "Float.<="
  EQLF -> Just "Float.=="
  NEQF -> Just "Float.!="
  LESN -> Just "Nat.<"
  LEQN -> Just "Nat.<="
  EQLN -> Just "Nat.=="
  NEQN -> Just "Nat.!="
  LESI -> Just "Int.<"
  LEQI -> Just "Int.<="
  EQLI -> Just "Int.=="
  NEQI -> Just "Int.!="
  _ -> Nothing

-- * Running a plan

-- | Elements per block: the intermediates of a block stay in the first
-- level cache.
blockSize :: Int
blockSize = 1024

-- | An operand bound for one block: a slice of an array, or a number.
data Bound = BVec !MPrimArr !Int | BScalar !Word64

-- | An argument of the lambda for the whole operation: an array from an
-- offset, advancing with the blocks, or a number.
data Arg = AVec !MPrimArr !Int | AScalar !Word64

-- | Scratch arrays: one block per step, three for broadcast operands, and
-- one-element arrays for steps on numbers.
data Scratch = Scratch
  { steps :: [MPrimArr],
    bcast :: [MPrimArr],
    ones :: [MPrimArr],
    oneOut :: MPrimArr
  }

scratch :: Plan -> IO Scratch
scratch (Plan ss _ _) =
  Scratch
    <$> mapM (\(Step op _) -> P.new (if opTy op == TBits then Bits else Nats) blockSize) ss
    <*> replicateM 3 (P.new Nats blockSize)
    <*> replicateM 3 (P.new Nats 1)
    <*> P.new Nats 1

-- | Runs one block of @m@ elements, writing the result to the destination
-- slice; False if a step refused (nothing written to the destination).
runBlock :: Scratch -> Plan -> [Bound] -> MPrimArr -> Int -> Int -> IO Bool
runBlock sc (Plan ss res rty) args dst dOff m = go 0 IM.empty ss
  where
    lastIx = length ss - 1
    resultIx = case res of
      OStep k -> k
      _ -> -1
    resolve env = \case
      OArg j -> args !! j
      OConst w -> BScalar w
      OStep k -> env IM.! k
    go _ env [] = True <$ finish (resolve env res)
    go k env (Step op os : rest) = do
      let bs = map (resolve env) os
      r <-
        if all isScalar bs
          then fmap BScalar <$> scalarStep op [w | BScalar w <- bs]
          else do
            let (out, oo)
                  | k == lastIx && k == resultIx = (dst, dOff)
                  | otherwise = (steps sc !! k, 0)
            ok <- vecStep op out oo bs m
            pure (if ok then Just (BVec out oo) else Nothing)
      case r of
        Nothing -> pure False
        Just b -> go (k + 1) (IM.insert k b env) rest
    finish = \case
      BVec a ao
        | sameSlice a ao -> pure ()
        | rty == TBits -> P.copy dst dOff a ao m
        | otherwise -> raw2 map_copy dst dOff a ao m
      BScalar w
        | rty == TBits -> P.fill dst dOff m w
        | otherwise -> fillU64 dst dOff w m
    sameSlice a ao = ao == dOff && P.sameMPrimArr a dst
    isScalar (BScalar _) = True
    isScalar _ = False

    -- a step on numbers: the same kernel, on one element
    scalarStep op ws = do
      P.writeWord (oneOut sc) 0 0
      sequence_ [P.writeWord a 0 w | (a, w) <- zip (ones sc) ws]
      ok <- vecStep op (oneOut sc) 0 [BVec a 0 | (a, _) <- zip (ones sc) ws] 1
      if ok then Just <$> P.readWord (oneOut sc) 0 else pure Nothing

    -- an operand as a slice, broadcasting a number into scratch block i
    asVec i = \case
      BVec a ao -> pure (a, ao)
      BScalar w -> do
        let b = bcast sc !! i
        fillU64 b 0 w m
        pure (b, 0)

    vecStep :: Op -> MPrimArr -> Int -> [Bound] -> Int -> IO Bool
    vecStep op out oo bs n = case (op, bs) of
      (Op1 k, [x]) -> do
        (a, ao) <- asVec 0 x
        True <$ raw2 k out oo a ao n
      (Op2 b, [BScalar w, y]) -> do
        (a, ao) <- asVec 1 y
        kmap (binKMap b) out oo w a ao n
      (Op2 b, [x, y]) -> do
        (a, ao) <- asVec 0 x
        (c, co) <- asVec 1 y
        zipK (binZip b) out oo a ao c co n
      (OpShift _ k, [BScalar w, y]) -> do
        (a, ao) <- asVec 1 y
        kmap (\d o w' x xo l -> (/= 0) <$> k d o w' x xo l) out oo w a ao n
      (OpShift z _, [x, y]) -> do
        (a, ao) <- asVec 0 x
        (c, co) <- asVec 1 y
        zipK (\d o p po q qo l -> (/= 0) <$> z d o p po q qo l) out oo a ao c co n
      (OpFma, [BScalar w, y, z]) -> do
        (b, bo) <- asVec 1 y
        (c, co) <- asVec 2 z
        True <$ fma1 out oo (castWord64ToDouble w) b bo c co n
      (OpCmp _ k, [BScalar w, y]) -> do
        (a, ao) <- asVec 1 y
        True <$ kcmpK k out oo w a ao n
      (OpCmp z _, [x, y]) -> do
        (a, ao) <- asVec 0 x
        (c, co) <- asVec 1 y
        True <$ zip0 z out oo a ao c co n
      (OpNot, [BVec a ao]) -> True <$ raw2 not_bits out oo a ao n
      (OpFma, [x, y, z]) -> do
        (a, ao) <- asVec 0 x
        (b, bo) <- asVec 1 y
        (c, co) <- asVec 2 z
        True <$ fma3 out oo a ao b bo c co n
      _ -> pure False

-- raw calls: arrays and offsets to the kernels' arguments
raw2 :: Map1 -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO ()
raw2 k (MPrimArr (MutableByteArray d)) o (MPrimArr (MutableByteArray a)) ao n = k d (i64 o) a (i64 ao) (i64 n)

zipK ::
  (MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO Bool) ->
  MPrimArr ->
  Int ->
  MPrimArr ->
  Int ->
  MPrimArr ->
  Int ->
  Int ->
  IO Bool
zipK k (MPrimArr (MutableByteArray d)) o (MPrimArr (MutableByteArray a)) ao (MPrimArr (MutableByteArray b)) bo n =
  k d (i64 o) a (i64 ao) b (i64 bo) (i64 n)

kmap ::
  (MutableByteArray# RealWorld -> Int64 -> Word64 -> MutableByteArray# RealWorld -> Int64 -> Int64 -> IO Bool) ->
  MPrimArr ->
  Int ->
  Word64 ->
  MPrimArr ->
  Int ->
  Int ->
  IO Bool
kmap k (MPrimArr (MutableByteArray d)) o w (MPrimArr (MutableByteArray a)) ao n = k d (i64 o) w a (i64 ao) (i64 n)

zip0 :: Zip -> MPrimArr -> Int -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO ()
zip0 k (MPrimArr (MutableByteArray d)) o (MPrimArr (MutableByteArray a)) ao (MPrimArr (MutableByteArray b)) bo n =
  k d (i64 o) a (i64 ao) b (i64 bo) (i64 n)

kcmpK :: KCmpU -> MPrimArr -> Int -> Word64 -> MPrimArr -> Int -> Int -> IO ()
kcmpK k (MPrimArr (MutableByteArray d)) o w (MPrimArr (MutableByteArray a)) ao n = k d (i64 o) w a (i64 ao) (i64 n)

fma1 :: MPrimArr -> Int -> Double -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO ()
fma1 (MPrimArr (MutableByteArray d)) o k (MPrimArr (MutableByteArray b)) bo (MPrimArr (MutableByteArray c)) co n =
  kzip3_muladd_f64 d (i64 o) k b (i64 bo) c (i64 co) (i64 n)

fma3 :: MPrimArr -> Int -> MPrimArr -> Int -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO ()
fma3 (MPrimArr (MutableByteArray d)) o (MPrimArr (MutableByteArray a)) ao (MPrimArr (MutableByteArray b)) bo (MPrimArr (MutableByteArray c)) co n =
  zip3_muladd_f64 d (i64 o) a (i64 ao) b (i64 bo) c (i64 co) (i64 n)

i64 :: Int -> Int64
i64 = fromIntegral

-- | Runs a plan over @n@ elements, block by block; how many elements were
-- written (@n@, or the start of the block a step refused).
runPlan :: Plan -> [Arg] -> MPrimArr -> Int -> Int -> IO Int
runPlan p args dst dOff n = do
  sc <- scratch p
  let loop i
        | i >= n = pure n
        | otherwise = do
            let m = min blockSize (n - i)
                at = \case
                  AVec a o -> BVec a (o + i)
                  AScalar w -> BScalar w
            ok <- runBlock sc p (map at args) dst (dOff + i) m
            if ok then loop (i + m) else pure i
  loop 0

-- | Whether kernels are on (@UNISON_OPTIMIZATIONS=-kernels@ turns them off).
kernelsOn :: Bool
kernelsOn = optimizationSetting Kernels /= Just False
{-# NOINLINE kernelsOn #-}

-- | The plan for an operation's function, its input arrays and its
-- destination, if any: the inputs not Bits, whose elements are packed, and
-- the destination Bits exactly when the lambda gives a Boolean.
planFor :: Int -> Val -> [MPrimArr] -> MPrimArr -> IO (Maybe Plan)
planFor nargs f ins dst
  | not kernelsOn = pure Nothing
  | Just p@(Plan _ _ ty) <- plan nargs f = do
      iks <- mapM P.kind ins
      dk <- P.kind dst
      pure $
        if all (/= Bits) iks && (dk == Bits) == (ty == TBits)
          then Just p
          else Nothing
  | otherwise = pure Nothing

-- * The operations

--
-- Each returns how many elements it wrote, 0 when the function is not a
-- recognized lambda; the generic loop does the rest.

-- | map f dst dOff src sOff len
lambdaMap :: Val -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO Int
lambdaMap f dst d src s n =
  planFor 1 f [src] dst >>= \case
    Just p -> runPlan p [AVec src s] dst d n
    Nothing -> pure 0

-- | zipWith f dst dOff a aOff b bOff len
lambdaZipWith :: Val -> MPrimArr -> Int -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO Int
lambdaZipWith f dst d a ao b bo n =
  planFor 2 f [a, b] dst >>= \case
    Just p -> runPlan p [AVec a ao, AVec b bo] dst d n
    Nothing -> pure 0

-- | zipWith3 f dst dOff a aOff b bOff c cOff len
lambdaZipWith3 :: Val -> MPrimArr -> Int -> MPrimArr -> Int -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO Int
lambdaZipWith3 f dst d a ao b bo c co n =
  planFor 3 f [a, b, c] dst >>= \case
    Just p -> runPlan p [AVec a ao, AVec b bo, AVec c co] dst d n
    Nothing -> pure 0

-- | convolve step z dst dOff kernel kOff kLen x xOff len: for each block
-- of outputs, the accumulators start at z, and each tap runs the step's
-- passes with acc the block, k the tap and x the input shifted by the tap.
-- Not when the destination is the kernel's array: the serial loop
-- overwrites taps that later outputs read.
lambdaConvolve :: Val -> Val -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> MPrimArr -> Int -> Int -> IO Int
lambdaConvolve st (Val zu _) dst d kern ko kl x xo n
  | P.sameMPrimArr dst kern = pure 0
  | otherwise =
      planFor 3 st [kern, x] dst >>= \case
        Nothing -> pure 0
        Just p -> do
          sc <- scratch p
          acc <- P.new Nats blockSize
          taps <- mapM (\t -> P.readWord kern (ko + t)) [0 .. kl - 1]
          let z = fromIntegral zu
              outer i
                | i >= n = pure n
                | otherwise = do
                    let m = min blockSize (n - i)
                    fillU64 acc 0 z m
                    ok <- tapsLoop (xo + i) m taps
                    if ok
                      then raw2 map_copy dst (d + i) acc 0 m >> outer (i + m)
                      else pure i
              tapsLoop _ _ [] = pure True
              tapsLoop xp m (k : ks) = do
                ok <- runBlock sc p [BVec acc 0, BScalar k, BVec x xp] acc 0 m
                if ok then tapsLoop (xp + 1) m ks else pure False
          outer 0

-- | scatterWith f dst dOff src sOff index iOff len, for f the lambda
-- @_ x -> x@ (plain scatter) or @old x -> old op x@ with op a combining
-- builtin; the indices have been checked. True if it ran.
lambdaScatterWith :: Val -> MPrimArr -> Int -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO Bool
lambdaScatterWith f dst d src s ix io n
  | not kernelsOn = pure False
  | otherwise = case plan 2 f of
      Just (Plan [] (OArg 1) _) -> run "set"
      Just (Plan [Step _ [OArg 0, OArg 1]] (OStep 0) TWord)
        | Just name <- scatterName f -> run name
      _ -> pure False
  where
    run name = case scatterOp name of
      Just (k, ks) -> scatterWithKernel k ks dst d src s ix io n
      Nothing -> pure False

-- the builtin of a lambda @old x -> old op x@
scatterName :: Val -> Maybe Text
scatterName (Val _ (PAp _ (LamI 2 _ (Ins (Prim2 p 0 1) (Yield _)) _) _)) = prim2Name p
scatterName _ = Nothing

-- | filter p dst dOff src sOff len, for p a lambda giving a Boolean: the
-- mask of the whole slice first, so that a step that refuses leaves the
-- destination untouched (Nothing, and the generic loop runs), then
-- compress. The count written.
lambdaFilter :: Val -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO (Maybe Int)
lambdaFilter p dst d src s n = do
  mask <- P.new Bits n
  planFor 1 p [src, dst] mask >>= \case
    Just pl -> do
      done <- runPlan pl [AVec src s] mask 0 n
      if done < n
        then pure Nothing
        else Just <$> compressWords dst d mask 0 src s n
    Nothing -> pure Nothing
