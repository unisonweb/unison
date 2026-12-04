{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnliftedFFITypes #-}
{-# LANGUAGE ViewPatterns #-}

-- | Compiled lambdas (numeric.md, "Compiling lambdas"): a function given to
-- a numeric array operation whose body is a straight line of numeric
-- builtins runs as passes over blocks, each pass a builtin's kernel (in C,
-- cbits/numeric/plan.c), or under the JIT as one fused loop over the
-- elements (Unison.Runtime.PrimArray.Fused, "Fused loops" below).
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
    lambdaScatterWith,
    lambdaFilter,
    blockSize,
    -- for loops (Unison.Runtime.Loop.Blocks)
    Arg (..),
    planBits,
    planChecked,
    planFails,
    Encoded (..),
    Lam (..),
    PlanInfo (..),
    planInfo,
    lambda,
    lambdaShaped,
    ArgShape (..),
    WTy (..),
    VShape (..),
    eraseV,
    joinV,
    unifyV,
    sumLayout,
    lambdaTypedR,
    resultShape,
    pattern AFields,
    shapeWidth,
    lambdaShapedR,
    lamPassthrough,
    FoldLeaf (..),
    Carried (..),
    CarriedT (..),
    foldLeaves,
    passPlan,
    planScaledSum,
    planGivesConst,
    lamInsertArg,
    lamConst,
    lamConstPart,
    lamSum2,
    planArity,
    planFit,
    lamSum2Parts,
    lamSplitAdd,
    lamSplitMulAdd,
    lamAddConstParts,
    convolveWith,
    convolveRunner,
    lamAddConst,
    encodeLam,
    planIR,
    planFloat,
    numbered,
    fusable,
    encode,
    freeEncoded,
    runEncoded,
    kernelsOn,
  )
where

import Control.Monad (foldM, zipWithM)
import Data.Functor ((<&>))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.IntMap.Strict qualified as IM
import Data.List (intercalate, mapAccumL)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Primitive.ByteArray (MutableByteArray (..))
import Data.Primitive.PrimArray (primArrayToList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import Debug.Trace (trace)
import System.Environment (lookupEnv)
import Foreign.C.String (CString, peekCString)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrArray, newForeignPtr, touchForeignPtr, withForeignPtr)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Marshal.Array (pokeArray, withArray)
import Foreign.Ptr (FunPtr, Ptr, castFunPtr, castFunPtrToPtr, nullFunPtr, nullPtr, ptrToIntPtr)
import GHC.Exts (MutableArray#, MutableByteArray#, RealWorld)
import GHC.Float (castDoubleToWord64)
import System.IO.Unsafe (unsafeDupablePerformIO, unsafePerformIO)
import System.Info (arch)
import Unison.Runtime.Foreign.Function.Type (ForeignFunc (Float_mulAdd))
import Unison.Runtime.MCode
  ( Args (..),
    Arm (..),
    CombIx,
    GBranch (..),
    GComb (Comb),
    GCombInfo (..),
    GInstr (..),
    GRef (..),
    GSection (..),
    MLit (..),
    Prim1 (..),
    Prim2 (..),
    RComb (..),
  )
import Unison.Runtime.Optimizations (Optimization (Kernels), optimizationSetting)
import Unison.Runtime.PrimArray (Kind (..), MPrimArr (..))
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.PrimArray.Fused (fusedLoop)
import Unison.Runtime.PrimArray.Kernels
  ( BinForm (..),
    Binary (..),
    binary,
    comparisonKernels,
    compressWords,
    fillU64,
    map_copy,
    p_kzip3_muladd_f64,
    p_not_bits,
    p_zip3_muladd_f64,
    scatterOp,
    scatterWithKernel,
    shift,
    unary,
  )
import Unison.Runtime.Stack (UnboxedTypeTag (..), Val (..), segToList, pattern PAp, pattern UnboxedTypeTag)
import Unison.Runtime.TypeTags qualified as TT
import Unison.Runtime.Wide (wideWidth)
import Unison.Type qualified as Rf
import Unison.Util.EnumContainers (mapToList)

-- * Plans

-- | An operand of a step: an argument of the lambda, a number (a literal
-- or a captured value), or the result of an earlier step.
data Opnd = OArg !Int | OConst !Word64 | OStep !Int

-- Each operation is a C kernel (its address), run by the plan runner in
-- cbits/numeric/plan.c.
data Op
  = Op1 (FunPtr ())
  | -- on two arrays, and with the scalar first
    Op2 BinForm (FunPtr ()) (FunPtr ())
  | -- the value, then the amount (a Nat); checked
    OpShift (FunPtr ()) (FunPtr ())
  | -- Float.mulAdd
    OpFma
  | -- a comparison, into Bits: whether on Floats, on two arrays, and with
    -- the scalar first
    OpCmp Bool (FunPtr ()) (FunPtr ())
  | -- Boolean.not
    OpNot
  | -- the condition (Bits) chooses the second operand or the third (both
    -- computed): a pure @if@ in a lambda
    OpSelect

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
prim1 :: Prim1 -> Maybe (FunPtr ())
prim1 p = (\(_, _, _, k) -> castFunPtr k) <$> (prim1Name p >>= unary)

-- | The builtin a one-argument primitive implements.
prim1Name :: Prim1 -> Maybe Text
prim1Name p = case p of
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

-- | What a builtin of numbers gives.
resultTy :: Text -> WTy
resultTy name
  | name `elem` ["Float.truncate", "Float.round", "Float.ceiling", "Float.floor"] = WInt
  | name `elem` ["Nat.toFloat", "Int.toFloat"] = WFloat
  | name == "Int.truncate0" = WNat
  | name == "Nat.sub" = WInt
  | "Float." `T.isPrefixOf` name = WFloat
  | "Int." `T.isPrefixOf` name = WInt
  | otherwise = WNat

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
  | Just name <- cmpName p = (\(f, z, k) -> OpCmp f (castFunPtr z) k) <$> comparisonKernels name
prim2 p = do
  name <- prim2Name p
  case (binary name, shift name) of
    (Just b, _) -> Just (Op2 (binForm b) (binZipP b) (binKMapP b))
    (_, Just (_, _, _, z, k)) -> Just (OpShift (castFunPtr z) (castFunPtr k))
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

-- | Whether the plan gives Booleans (Bits).
planBits :: Plan -> Bool
planBits (Plan _ _ t) = t == TBits

-- | Whether a step of the plan can fail (refuse its block).
planChecked :: Plan -> Bool
planChecked (Plan ss _ _) = any (\(Step op _) -> snd (stepOp op)) ss

-- | Whether a step of the plan can fail for some arguments: a checked
-- step, unless what it checks is a number of the code that passes (a
-- division or modulo by a number that isn't 0 or -1, a shift by fewer than
-- 64).
planFails :: Plan -> Bool
planFails (Plan ss _ _) = any bad ss
  where
    bad (Step op os) = snd (stepOp op) && not (safe op os)
    safe op os = case (op, os) of
      (OpShift {}, [_, OConst c]) -> c < 64
      (Op2 BinChecked _ _, [_, OConst c]) -> c /= 0 && c /= maxBound
      _ -> False

-- | A plan as plan.c reads it, and a scratch for running it, which are
-- used until 'freeEncoded'. Scratch comes from a pool, back to which
-- 'freeEncoded' gives it; one never given back is freed by the garbage
-- collector, as is the plan.
data Encoded = Encoded
  { encProg :: !(Ptr Int64),
    encScratch :: !(Ptr ()),
    encProgFP :: !(ForeignPtr Int64),
    encScratchFP :: !(ForeignPtr ()),
    encSteps :: !Int,
    encPlan :: !Plan,
    -- | the captured values, the plan's first arguments
    encArgs :: ![Arg],
    encCaps :: !(Ptr Word64),
    encCapsFP :: !(ForeignPtr Word64),
    encNCaps :: !Int
  }

-- | A lambda as the loop runner runs it: a plan from its code alone, whose
-- first arguments are the values the closure captured (so closures of one
-- lambda share the plan, which is cached by the code), and those values.
-- A lambda whose captured values and arguments don't fit the runner's
-- three has its captured values in the plan instead, planned each time.
data Lam = Lam
  { lamPlan :: !Plan,
    lamProg :: !(ForeignPtr Int64),
    lamCaps :: ![Word64],
    -- | what a fused loop needs of the plan; shared by every lambda of
    -- the same code, so it is worked out once
    lamInfo :: PlanInfo
  }

-- | What a fused loop needs of a plan: the plan numbered ('numbered'), its
-- numbers, the words that stand for it in a loop's key (their count
-- first), and whether it can be fused at all.
data PlanInfo = PlanInfo
  { piPlan :: Plan,
    piNums :: [Word64],
    piKey :: [Int64],
    piFusable :: Bool,
    -- | a number for the numbered plan, the same for equal plans: what a
    -- walk's key holds in place of 'piKey', which is long to build and to
    -- compare on every run
    piId :: Int64
  }

-- | The numbers given to plans' keys so far.
planIds :: IORef (Map.Map [Int64] Int64)
planIds = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE planIds #-}

planId :: [Int64] -> Int64
planId k = unsafePerformIO . atomicModifyIORef' planIds $ \m -> case Map.lookup k m of
  Just i -> (m, i)
  Nothing -> let i = fromIntegral (Map.size m) in (Map.insert k i m, i)
{-# NOINLINE planId #-}

planInfo :: Plan -> PlanInfo
planInfo p =
  let (np, ws) = numbered p
      k = encode np
   in PlanInfo np ws (fromIntegral (length k) : k) (fusable p) (planId k)

-- | The plans of lambdas by their code and number of arguments, or
-- Nothing for code that doesn't plan.
lamCache :: IORef (Map.Map (CombIx, [VShape], [Maybe WTy]) (Maybe (VShape, [(Plan, ForeignPtr Int64, PlanInfo)])))
lamCache = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE lamCache #-}

-- | The same for lambdas whose captured values are functions that capture
-- nothing: by the lambda's code and theirs.
funCache :: IORef (Map.Map (CombIx, [VShape], [CombIx]) (Maybe (VShape, [(Plan, ForeignPtr Int64, PlanInfo)])))
funCache = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE funCache #-}

lambda :: Int -> Val -> IO (Maybe Lam)
lambda nargs f =
  lambdaShaped (replicate nargs AWord) f <&> \case
    Just [l] -> Just l
    _ -> Nothing

-- | An argument of a lambda as a loop gives it, or its result: a word, or
-- a tuple of these, nested as deep as it likes (the unit is the tuple of
-- none; @(a, b)@ is the pair of @a@ and @(b, ())@ underneath). Each word
-- in it, a leaf, is a value of its own to a plan.
data ArgShape = AWord | ATuple [ArgShape] | ASum [ArgShape]
  deriving (Eq, Ord, Show)

-- | What a word of a value is, for building the value back: a number of
-- one of the four kinds, or a Boolean (a word of 0 or 1).
data WTy = WNat | WInt | WFloat | WChar | WBool
  deriving (Eq, Ord, Show)

-- | A value's shape with the types of its words (Nothing: not known), as
-- a lambda takes it or gives it. A sum is its type's number and the
-- constructors it can be, each with its fields; its words are the tag,
-- then the fields by position, field j of every constructor sharing the
-- words at j (so a word's type depends on the constructor).
data VShape = VWord (Maybe WTy) | VTuple [VShape] | VSum !Word64 [(Word64, [VShape])]
  deriving (Eq, Ord, Show)

-- | The shape without the types: a sum is its tag and the fields by
-- position, each as the first constructor that has it lays it out.
eraseV :: VShape -> ArgShape
eraseV = \case
  VWord _ -> AWord
  VTuple vs -> ATuple (map eraseV vs)
  VSum _ cs -> ASum (map eraseV (sumLayout cs))

-- | The fields of a sum by position: for each, the first constructor's
-- that has it.
sumLayout :: [(Word64, [VShape])] -> [VShape]
sumLayout cs = [v | j <- [0 .. maximum (0 : map (length . snd) cs) - 1], v : _ <- [[fs !! j | (_, fs) <- cs, length fs > j]]]

-- | Of two types a word can have, as two branches give it: the one, or
-- not known.
joinTy :: Maybe WTy -> Maybe WTy -> Maybe WTy
joinTy a b = if a == b then a else Nothing

joinV :: VShape -> VShape -> Maybe VShape
joinV = joinVWith joinTy

-- | Two shapes of values of one type (an accumulator's z and its
-- function's result): a word's type is whichever of the two knows it.
unifyV :: VShape -> VShape -> Maybe VShape
unifyV = joinVWith (\a b -> maybe b Just a)

joinVWith :: (Maybe WTy -> Maybe WTy -> Maybe WTy) -> VShape -> VShape -> Maybe VShape
joinVWith jt = go
  where
    go (VWord a) (VWord b) = Just (VWord (jt a b))
    go (VTuple as) (VTuple bs) | length as == length bs = VTuple <$> zipWithM go as bs
    go (VSum r cs) (VSum r' cs') | r == r' = VSum r <$> joinConsWith jt cs cs'
    go _ _ = Nothing

-- | The constructors of either of two sums, each with its fields' types
-- from both where both have it.
joinCons :: [(Word64, [VShape])] -> [(Word64, [VShape])] -> Maybe [(Word64, [VShape])]
joinCons = joinConsWith joinTy

joinConsWith :: (Maybe WTy -> Maybe WTy -> Maybe WTy) -> [(Word64, [VShape])] -> [(Word64, [VShape])] -> Maybe [(Word64, [VShape])]
joinConsWith jt cs cs' = do
  both <- traverse (\(c, fs) -> maybe (Just (c, fs)) (\gs -> if length fs == length gs then (c,) <$> zipWithM (joinVWith jt) fs gs else Nothing) (lookup c cs')) cs
  pure (both ++ [(c, gs) | (c, gs) <- cs', c `notElem` map fst cs])

-- | A shape with no types known.
untyped :: ArgShape -> Maybe VShape
untyped = \case
  AWord -> Just (VWord Nothing)
  ATuple as -> VTuple <$> traverse untyped as
  ASum _ -> Nothing

-- | The type of a captured number.
valTy :: Val -> Maybe WTy
valTy = \case
  Val _ (UnboxedTypeTag t) -> case t of
    NatTag -> Just WNat
    IntTag -> Just WInt
    FloatTag -> Just WFloat
    CharTag -> Just WChar
    _ -> Nothing
  _ -> Nothing

-- | A tuple of so many words.
pattern AFields :: Int -> ArgShape
pattern AFields n <- (flatFields -> Just n)
  where
    AFields n = ATuple (replicate n AWord)

flatFields :: ArgShape -> Maybe Int
flatFields = \case
  ATuple cs | all (== AWord) cs -> Just (length cs)
  _ -> Nothing

-- | The words of a shape: its leaves, in order.
shapeWidth :: ArgShape -> Int
shapeWidth = \case
  AWord -> 1
  ATuple cs -> sum (map shapeWidth cs)
  ASum fs -> 1 + sum (map shapeWidth fs)

-- | 'lambdaShapedR', without the result's shape.
lambdaShaped :: [ArgShape] -> Val -> IO (Maybe [Lam])
lambdaShaped shapes f = fmap snd <$> lambdaShapedR shapes f

-- | 'lambdaTypedR' with no types known, for a result that isn't a sum.
lambdaShapedR :: [ArgShape] -> Val -> IO (Maybe (ArgShape, [Lam]))
lambdaShapedR shapes f = case traverse untyped shapes of
  Nothing -> pure Nothing
  Just vs ->
    lambdaTypedR vs f <&> \case
      Just (v, ls) | not (hasSumV v) -> Just (eraseV v, ls)
      _ -> Nothing
  where
    hasSumV = \case
      VSum {} -> True
      VTuple vs -> any hasSumV vs
      _ -> False

-- | A lambda whose arguments have the given shapes, as one plan for each
-- field of its result (one for a word; a tuple's fields otherwise), all
-- over the same arguments: the captured values, then each argument's
-- leaves. Cached by the code and the shapes. With the shape of the result.
lambdaTypedR :: [VShape] -> Val -> IO (Maybe (VShape, [Lam]))
lambdaTypedR shapes (Val _ (PAp cix (LamI arity _ sect _) seg))
  | arity == ncaps + length shapes,
    Nothing <- traverse number caps,
    Just cs <- traverse capture caps =
      -- a captured function: planned into the plan where it is called.
      -- The plan depends on the function, so it is kept by both codes when
      -- every captured value is a function that captures nothing itself,
      -- and planned each time otherwise.
      let fresh = case planShaped cs sect of
            Nothing -> pure Nothing
            Just (sh, ps) -> Just . (sh,) <$> traverse (\p -> (p,,planInfo p) <$> encodeProg p) ps
          lams = fmap (fmap (map (\(p, prog, inf) -> Lam p prog [] inf)))
       in case traverse bare caps of
            Nothing -> lams <$> fresh
            Just fs -> do
              cache <- readIORef funCache
              lams <$> case Map.lookup (cix, shapes, fs) cache of
                Just e -> pure e
                Nothing -> do
                  e <- fresh
                  atomicModifyIORef' funCache \m -> (Map.insert (cix, shapes, fs) e m, ())
                  pure e
  | arity == ncaps + length shapes,
    Just ws <- traverse number caps,
    capTys <- map valTy caps =
      -- (the captured numbers are the plan's first arguments, however
      -- many: one plan for the code, whatever they are)
      do
        cache <- readIORef lamCache
        entry <- case Map.lookup (cix, shapes, capTys) cache of
          Just e -> pure e
          Nothing -> do
            e <- case planShaped (zipWith (\k t -> SW (OArg k) t) [0 .. ncaps - 1] capTys) sect of
              Nothing -> pure Nothing
              Just (sh, ps) -> Just . (sh,) <$> traverse (\p -> (p,,planInfo p) <$> encodeProg p) ps
            atomicModifyIORef' lamCache \m -> (Map.insert (cix, shapes, capTys) e m, ())
            pure e
        pure (fmap (map (\(p, prog, inf) -> Lam p prog ws inf)) <$> entry)
  where
    caps = segToList seg
    ncaps = length caps
    number :: Val -> Maybe Word64
    number (Val u (UnboxedTypeTag _)) = Just (fromIntegral u)
    number _ = Nothing
    -- the code of a function that captures nothing
    bare = \case
      Val _ (PAp c (LamI {}) sg) | null (segToList sg) -> Just c
      _ -> Nothing
    capture v = case number v of
      Just w -> Just (SW (OConst w) (valTy v))
      Nothing -> case v of
        Val _ (PAp _ (LamI {}) _) -> Just (SC v)
        _ -> Nothing
    planShaped = planTyped shapes
lambdaTypedR _ _ = pure Nothing

-- | The frame of a lambda's code: the captured values, then the
-- arguments, each a word, a tuple of the next fields, or a sum; planned,
-- with the result's typed shape.
planTyped :: [VShape] -> [SO] -> GSection (RComb Val) -> Maybe (VShape, [Plan])
planTyped shapes capOps code =
  -- the arguments come after the captured values that are arguments
  -- too (none, when they are in the plan)
  let start = length [() | SW (OArg _) _ <- capOps]
      (_, argOps) = foldl (\(k, acc) sh -> let w = shapeWidth (eraseV sh) in (k + w, acc ++ [argOp sh [k .. k + w - 1]])) (start, []) shapes
      -- a tuple is its first component paired with the rest's tuple;
      -- a sum is its tag, then its fields by position
      argOp sh ks = case sh of
        VWord t -> SW (OArg (head ks)) t
        VTuple cs ->
          let starts = scanl (+) 0 (map (shapeWidth . eraseV) cs)
           in foldr (\(c, st) t -> SP [argOp c (drop st ks), t]) (SP []) (zip cs starts)
        VSum r cs ->
          let lay = sumLayout cs
              starts = scanl (+) 1 (map (shapeWidth . eraseV) lay)
           in SS r (OArg (head ks)) cs [argOp c (drop st ks) | (c, st) <- zip lay starts]
   in case bodyS (capOps ++ argOps) [] code >>= booleanResult of
        Just (acc, r) | Just v <- soV r ->
          let steps = reverse acc
              os = leaves r
           in Just (v, [pruned (Plan steps o (tyIn steps o)) | o <- os])
        _ -> Nothing

-- | The typed shape of what a lambda gives for arguments of these shapes,
-- if it plans: for an accumulator's constructors, found by planning its
-- function until they don't grow.
resultShape :: [VShape] -> Val -> Maybe VShape
resultShape shapes (Val _ (PAp _ (LamI arity _ sect _) seg))
  | arity == length caps + length shapes = do
      capOps <-
        if all isNum caps
          then Just (zipWith (\k v -> SW (OArg k) (valTy v)) [0 ..] caps)
          else traverse capture caps
      fst <$> planTyped shapes capOps sect
  where
    caps = segToList seg
    isNum = \case
      Val _ (UnboxedTypeTag _) -> True
      _ -> False
    capture v = case v of
      Val u (UnboxedTypeTag _) -> Just (SW (OConst (fromIntegral u)) (valTy v))
      Val _ (PAp _ (LamI {}) _) -> Just (SC v)
      _ -> Nothing
resultShape _ _ = Nothing

-- | A result that is a Boolean built as a constructor (a literal, or a
-- choice of them) as a Boolean computed: whether its tag isn't false's.
booleanResult :: ([Step], SO) -> Maybe ([Step], SO)
booleanResult (acc, r) = case r of
  -- a Boolean held as a word, 0 or 1
  SW o (Just WBool) | tyIn (reverse acc) o == TWord -> do
    ne <- prim2 NEQN
    Just (Step ne [o, OConst 0] : acc, SW (OStep (length acc)) (Just WBool))
  SS rt t _ _ | rt == TT.typeTag TT.trueTag -> do
    ne <- prim2 NEQN
    Just (Step ne [t, OConst (TT.maskTags TT.falseTag)] : acc, SW (OStep (length acc)) (Just WBool))
  _ -> Just (acc, r)

-- | The plan without the steps its result doesn't need: a function that
-- gives a tuple has a plan for each word, and each was planned with the
-- steps of them all. A step that can fail stays, with what it needs (the
-- function fails where it does, whichever word is asked for).
pruned :: Plan -> Plan
pruned p@(Plan steps r ty)
  | IM.size live == length steps = p
  | otherwise = Plan [Step op (map re os) | (i, Step op os) <- zip [0 ..] steps, IM.member i live] (re r) ty
  where
    n = length steps
    stepsOf i = [j | Step _ os <- take 1 (drop i steps), OStep j <- os]
    need seen i
      | IM.member i seen = seen
      | otherwise = foldl need (IM.insert i () seen) (stepsOf i)
    roots = [i | OStep i <- [r]] ++ [i | (i, Step op _) <- zip [0 ..] steps, snd (stepOp op)]
    -- each kept step's new index
    live = IM.fromList (zip (IM.keys (foldl need IM.empty (filter (< n) roots))) [0 ..])
    re = \case
      OStep i -> OStep (IM.findWithDefault i i live)
      o -> o

-- | The shape of a planned value, with its words' types, if it is made
-- of words.
soV :: SO -> Maybe VShape
soV = \case
  SW _ t -> Just (VWord t)
  SP [] -> Just (VTuple [])
  SP [h, t] -> do
    hs <- soV h
    soV t >>= \case
      VTuple ts -> Just (VTuple (hs : ts))
      _ -> Nothing
  SS r _ cs _ -> Just (VSum r cs)
  _ -> Nothing

-- | A planned value with its words' types as a shape gives them: a
-- sum's field in the arm of one constructor has that constructor's.
retype :: VShape -> SO -> SO
retype v o = case (v, o) of
  (VWord t, SW x _) -> SW x t
  (VTuple (h : vs), SP [a, b]) -> SP [retype h a, retype (VTuple vs) b]
  (VSum _ cs, SS r t _ fs) -> SS r t cs fs
  _ -> o

-- | With UNISON_PLAN_TRACE set, each code a lambda's plan stops at is
-- printed, with the planned values on the stack: why a lambda runs on the
-- generic path.
planTrace :: Bool
planTrace = unsafePerformIO (maybe False (const True) <$> lookupEnv "UNISON_PLAN_TRACE")
{-# NOINLINE planTrace #-}

soName :: SO -> String
soName = \case
  SW _ _ -> "w"
  SP fs -> "(" ++ unwords (map soName fs) ++ ")"
  SS _ _ cs fs -> "<" ++ show (map fst cs) ++ " " ++ unwords (map soName fs) ++ ">"
  SC _ -> "fn"
  SJ -> "_"

-- | An operand during planning: a word, a tuple (its fields), a sum, or
-- a captured function.
--
-- A sum is its type's number, a word holding its constructor's number
-- (the tag), the constructors it can be, and its fields by position:
-- field j of every constructor shares the value at j (overlapped). Where
-- one constructor has a field that another doesn't, the value there means
-- nothing on the other's lanes, which only that constructor's arm reads.
data SO = SW Opnd (Maybe WTy) | SP [SO] | SS !Word64 Opnd [(Word64, [VShape])] [SO] | SC Val | SJ

leaves :: SO -> [Opnd]
leaves = \case
  SW o _ -> [o]
  SP fs -> concatMap leaves fs
  SS _ t _ fs -> t : concatMap leaves fs
  SC _ -> [OArg (-1)]
  SJ -> [OArg (-1)]

tyIn :: [Step] -> Opnd -> Ty
tyIn steps = \case
  OStep k | Step op _ <- steps !! k -> opTy op
  _ -> TWord

-- | 'body', with tuples: a @Pack@ of a pair or the unit builds one, a
-- match of one with its one arm takes it apart, and a match of a
-- Boolean with two arms that each give a result is a select of the two
-- (both computed). The steps so far are last first; gives them and the
-- result.
bodyS :: [SO] -> [Step] -> GSection (RComb Val) -> Maybe ([Step], SO)
bodyS = bodyD 0 []

-- | The guard is where the code runs: the conditions (Booleans, each
-- true or false there) of the arms it is in. Every arm is computed on
-- every lane, so a checked step in one has its operand that can fail
-- replaced, on the lanes outside its guard, by one that can't (a divisor
-- of 1, a shift of 0): it fails only where the code would.
bodyD :: Int -> [(Opnd, Bool)] -> [SO] -> [Step] -> GSection (RComb Val) -> Maybe ([Step], SO)
bodyD depth guard stk acc = \case
  Ins (Lit l) k -> lit l >>= \w -> go (SW (OConst w) (litTy l) : stk) acc k
  Ins (Prim1 NOTB i) k -> do
    a0 <- atW i
    -- (a Boolean held as a word, 0 or 1: as a bit first)
    (acc1, a) <-
      if ty a0 == TBits
        then Just (acc, a0)
        else prim2 NEQN <&> \ne -> (Step ne [a0, OConst 0] : acc, OStep (length acc))
    pushAt acc1 WBool (Step OpNot [a]) k
  Ins (Prim1 p i) k -> do
    m <- prim1 p
    a <- atW i
    typed TWord [a]
    push (maybe WNat resultTy (prim1Name p)) (Step (Op1 m) [a]) k
  Ins (Prim2 p i j) k -> do
    op <- prim2 p
    a <- atW i
    b0 <- atW j
    typed TWord [a, b0]
    -- (a checked step under a guard: its second operand made safe outside)
    (acc1, b) <- case op of
      _ | null guard || not (snd (stepOp op)) -> Just (acc, b0)
      OpShift {} -> safeOutside acc b0 0
      _ -> safeOutside acc b0 1
    pushAt acc1 (case cmpName p of Just _ -> WBool; Nothing -> maybe WNat resultTy (prim2Name p)) (Step op [a, b]) k
  Ins (ForeignCall _ Float_mulAdd (VArgN is)) k
    | [i, j, l] <- primArrayToList is -> do
        os <- traverse atW [i, j, l]
        typed TWord os
        push WFloat (Step OpFma os) k
  -- a constructor as a wide variable (Unison.Runtime.Wide): its value,
  -- above slots for its fields that a plan doesn't read
  Ins (PackWide t _ args) k ->
    bodyD depth guard stk acc (Ins (Pack t args) (Yield (VArg1 0))) >>= \(acc', v) ->
      go (v : replicate (wideWidth - 1) SJ ++ stk) acc' k
  Ins (Pack t args) k
    | t == TT.pairTag || t == TT.unitTag -> do
        fs <- traverse at (argList args)
        go (SP fs : stk) acc k
    -- any other constructor: a sum, known to be this one
    | otherwise -> do
        fs <- traverse at (argList args)
        vs <- if all value fs then traverse soV fs else Nothing
        go (SS (TT.typeTag t) (OConst (TT.maskTags t)) [(TT.maskTags t, vs)] fs : stk) acc k
  DMatch ref i br
    | Just (n, arm) <- oneArm br,
      Just (SP fs) <- atM i,
      length fs == n ->
        go (fs ++ stk) acc arm
    | Just (no, yes) <- boolArms br,
      Just (SW c0 ct) <- atM i,
      ty c0 == TBits || ct == Just WBool || ref == Just Rf.booleanRef -> do
        -- (a Boolean held as a word, 0 or 1: as a bit)
        (acc0, c) <-
          if ty c0 == TBits
            then Just (acc, c0)
            else prim2 NEQN <&> \ne -> (Step ne [c0, OConst 0] : acc, OStep (length acc))
        (accT, rT) <- bodyD depth (guard ++ [(c, True)]) stk acc0 yes
        (accF, rF) <- bodyD depth (guard ++ [(c, False)]) stk accT no
        joinSel c rT rF accF
    -- a match of a sum: the arm of each constructor it can be, chosen
    -- by its tag
    | Just (SS _ t cs fs) <- atM i,
      Just (def, arms) <- branchArms br -> do
        let ctags = map fst cs
            armOf c = [(n, code) | (u, Arm n code) <- arms, u == c]
            covered = [c | c <- ctags, not (null (armOf c))]
            -- an arm's fields, with its constructor's types
            fieldsOf u n = zipWith retype (fromMaybe [] (lookup u cs)) (take n fs)
            alts =
              [(Just u, fieldsOf u n, code) | (u, Arm n code) <- arms, u `elem` ctags]
                ++ [(Nothing, [], d) | Just d <- [def], length covered < length ctags]
        -- each arm binds the fields of its constructor, which it has
        if and [n <= length fs && Just n == (length <$> lookup u cs) | (u, Arm n _) <- arms, u `elem` ctags]
          then choose t alts
          else Nothing
  -- a match of a number: each arm where it is that number, the default
  -- elsewhere
  NMatch _ i br
    | Just (SW x _) <- atM i,
      ty x == TWord,
      Just (Just def, arms) <- branchArms br ->
        choose x ([(Just u, [], code) | (u, Arm 0 code) <- arms] ++ [(Nothing, [], def)])
  -- a binding that plans (an @if@ whose result is used further on): its
  -- result is the next value
  -- (Under the wide convention, Unison.Runtime.MCode.Wide, such a
  -- binding's one variable has slots below its value, which hold nothing
  -- a plan reads.)
  Let b _ _ k _ -> do
    (acc', r) <- go stk acc b
    go (r : replicate (wideWidth - 1) SJ ++ stk) acc' k
  -- a wide variable boxed where it escapes: the same value
  Ins (Box _) k -> go stk acc k
  -- a call of a known function: its body, on these arguments (to a
  -- depth: a function that calls itself doesn't plan)
  Call _ _ (RComb (Comb (LamI arity _ code _) _)) args
    | depth < 8,
      Just as <- traverse at (argList args),
      arity == length as ->
        bodyD (depth + 1) guard as acc code
  -- a tail call of a captured function: its body, with its captured
  -- numbers and these arguments
  App _ (Stk i) args
    | Just (SC (Val _ (PAp _ (LamI arity _ code _) seg))) <- atM i,
      Just fcaps <- traverse num (segToList seg),
      Just as <- traverse at (argList args),
      arity == length fcaps + length as ->
        go (zipWith (\w v -> SW (OConst w) (valTy v)) fcaps (segToList seg) ++ as) acc code
  Yield (VArg1 i) -> (acc,) <$> at i
  Yield (VArgR i n) | n == wideWidth -> (acc,) <$> at i
  -- what a primitive pushed (MCode emits this only right after one, which
  -- pushes one value; the frame's size, which says it too, isn't kept here)
  Yield (VArgV _) -> (acc,) <$> at 0
  sec | planTrace -> trace ("plan refused: " ++ take 1500 (show sec) ++ "\n  stack: " ++ unwords (map soName stk)) Nothing
  _ -> Nothing
  where
    go = bodyD depth guard
    -- the guard as one Boolean, a step (or a condition as it is)
    guardBit ac = case guard of
      [(c, True)] -> Just (ac, c)
      [(c, False)] -> Just (Step OpNot [c] : ac, OStep (length ac))
      _ -> do
        andN <- prim2 ANDN
        ne <- prim2 NEQN
        let word ac' (c, pol) = (Step OpSelect [c, OConst (if pol then 1 else 0), OConst (if pol then 0 else 1)] : ac', OStep (length ac'))
            (ac1, ws) = foldl (\(a', os) g -> let (a'', o) = word a' g in (a'', os ++ [o])) (ac, []) guard
        (ac2, w) <- case ws of
          w0 : rest -> Just (foldl (\(a', x) y -> (Step andN [x, y] : a', OStep (length a'))) (ac1, w0) rest)
          [] -> Nothing
        Just (Step ne [w, OConst 0] : ac2, OStep (length ac2))
    -- an operand where the guard holds, a safe one elsewhere
    safeOutside ac o safe = do
      (ac1, g) <- guardBit ac
      Just (Step OpSelect [g, o, OConst safe] : ac1, OStep (length ac1))
    pushAt ac t st k = if length ac >= 60 then Nothing else go (SW (OStep (length ac)) (Just t) : stk) (st : ac) k
    atM i = case drop i stk of
      SJ : _ -> Nothing
      o : _ | i >= 0 -> Just o
      _ -> Nothing
    at = atM
    atW i =
      atM i >>= \case
        SW o _ -> Just o
        _ -> Nothing
    num = \case
      Val u (UnboxedTypeTag _) -> Just (fromIntegral u)
      _ -> Nothing
    -- (plan.c runs at most 64 steps)
    push t st k = if length acc >= 60 then Nothing else go (SW (OStep (length acc)) (Just t) : stk) (st : acc) k
    litTy = \case
      MI _ -> Just WInt
      MD _ -> Just WFloat
      _ -> Just WNat
    ty = tyIn (reverse acc)
    typed t os = if all ((== t) . ty) os then Just () else Nothing
    argList = \case
      ZArgs -> []
      VArg1 i -> [i]
      VArg2 i j -> [i, j]
      VArgN is -> primArrayToList is
      _ -> [-1]
    -- a value a field can hold
    value = \case
      SW o _ -> ty o == TWord
      SP fs -> all value fs
      SS _ _ _ fs -> all value fs
      _ -> False
    -- a branch's default, if it has one, and its arms by number
    branchArms = \case
      Test1 u a d -> Just (Just d, [(u, a)])
      Test2 u a v b d -> Just (Just d, [(u, a), (v, b)])
      TestW d m -> Just (Just d, mapToList m)
      _ -> Nothing
    -- alternatives, each with the number that chooses it (the last's is
    -- not tested: it is what's left) and the values it pushes, all
    -- computed and joined by selects on the tag
    choose t alts = do
      eq <- prim2 EQLN
      let live = [alt | alt@(k, _, _) <- alts, statically k]
          known = case t of
            OConst _ -> True
            _ -> False
          -- the conditions first: each arm is guarded by its own
          (acc0, conds) =
            if known
              then (acc, map (const Nothing) live)
              else
                foldl
                  ( \(ac, cs) (k, _, _) -> case k of
                      Just u -> (Step eq [t, OConst u] : ac, cs ++ [Just (OStep (length ac))])
                      Nothing -> (ac, cs ++ [Nothing])
                  )
                  (acc, [])
                  live
          tested = [c | Just c <- conds]
          guardOf c
            | known = guard
            | otherwise = case c of
                Just o -> guard ++ [(o, True)]
                Nothing -> guard ++ [(o, False) | o <- tested]
      (accN, rs) <-
        foldM
          (\(ac, rs) ((_, fs, sec), c) -> (\(ac', r) -> (ac', rs ++ [(c, r)])) <$> bodyD depth (guardOf c) (fs ++ stk) ac sec)
          (acc0, [])
          (zip live conds)
      (accJ, r) <- case reverse rs of
        [] -> Nothing
        (_, rl) : rest -> foldM (\(ac, r) (c, rk) -> c >>= \o -> joinSel o rk r ac) (accN, rl) rest
      if length accJ > 60 then Nothing else Just (accJ, r)
      where
        -- a known tag takes only its own arm (or the default)
        statically k = case t of
          OConst w -> case k of
            Just u -> u == w
            Nothing -> w `notElem` [u | (Just u, _, _) <- alts]
          _ -> True
    -- a Boolean's two arms, false's then true's
    boolArms = \case
      Test1 0 (Arm 0 no) yes -> Just (no, yes)
      Test1 1 (Arm 0 yes) no -> Just (no, yes)
      Test2 0 (Arm 0 no) 1 (Arm 0 yes) _ -> Just (no, yes)
      Test2 1 (Arm 0 yes) 0 (Arm 0 no) _ -> Just (no, yes)
      _ -> Nothing
    oneArm = \case
      Test1 0 (Arm n arm) _ -> Just (n, arm)
      TestW _ m | [(0, Arm n arm)] <- mapToList m -> Just (n, arm)
      _ -> Nothing
    -- a select of each field of the two results
    joinSel c (SW a ta) (SW b tb) acc'
      | all ((== TWord) . tyIn (reverse acc')) [a, b] =
          Just (Step OpSelect [c, a, b] : acc', SW (OStep (length acc')) (joinTy ta tb))
    joinSel c (SP as) (SP bs) acc'
      | length as == length bs =
          foldM (\(ac, outs) (a, b) -> (\(ac', o) -> (ac', outs ++ [o])) <$> joinSel c a b ac) (acc', []) (zip as bs)
            <&> \(ac, outs) -> (ac, SP outs)
    joinSel c (SS r ta cs fa) (SS r' tb cs' fb) acc'
      | r == r' = do
          (ac1, t) <- case (ta, tb) of
            (OConst a, OConst b) | a == b -> Just (acc', SW ta (Just WNat))
            _ -> joinSel c (SW ta (Just WNat)) (SW tb (Just WNat)) acc'
          (ac2, fs) <-
            foldM
              ( \(ac, outs) j -> case (drop j fa, drop j fb) of
                  (a : _, b : _) -> (\(ac', o) -> (ac', outs ++ [o])) <$> joinSel c a b ac
                  (a : _, []) -> Just (ac, outs ++ [a])
                  ([], b : _) -> Just (ac, outs ++ [b])
                  _ -> Nothing
              )
              (ac1, [])
              [0 .. max (length fa) (length fb) - 1]
          cons <- joinCons cs cs'
          case t of
            SW t' _ -> Just (ac2, SS r t' cons fs)
            _ -> Nothing
    -- Booleans in different forms (a bit, a word of 0 or 1, a literal):
    -- both as words
    joinSel c a b acc'
      | boolish acc' a && boolish acc' b && not (bothSums a b) = do
          (ac1, a') <- boolWord acc' a
          (ac2, b') <- boolWord ac1 b
          case (a', b') of
            (SW _ _, SW _ _) -> joinSel c a' b' ac2
            _ -> Nothing
    joinSel _ _ _ _ = Nothing
    bothSums SS {} SS {} = True
    bothSums _ _ = False
    boolType = TT.typeTag TT.trueTag
    trueC = TT.maskTags TT.trueTag
    boolish ac = \case
      SW o t -> tyIn (reverse ac) o == TBits || t == Just WBool
      SS rt _ _ _ -> rt == boolType
      _ -> False
    boolWord ac = \case
      SW o _
        | tyIn (reverse ac) o == TBits ->
            Just (Step OpSelect [o, OConst 1, OConst 0] : ac, SW (OStep (length ac)) (Just WBool))
      w@(SW _ (Just WBool)) -> Just (ac, w)
      SS _ (OConst k) _ _ -> Just (ac, SW (OConst (if k == trueC then 1 else 0)) (Just WBool))
      SS _ t _ _ -> do
        eq <- prim2 EQLN
        let bit = OStep (length ac)
        Just (Step OpSelect [bit, OConst 1, OConst 0] : Step eq [t, OConst trueC] : ac, SW (OStep (length ac + 1)) (Just WBool))
      _ -> Nothing

encodeProg :: Plan -> IO (ForeignPtr Int64)
encodeProg p = do
  let ws = encode p
  prog <- mallocForeignPtrArray (max 1 (length ws))
  withForeignPtr prog \q -> pokeArray q ws
  pure prog

-- | @c@, if the lambda is @i -> i Nat.+ c@ or @i -> c Nat.+ i@ (a loop's
-- offset into an array), or @c@ is 0 and it is @i -> i@.
lamAddConst :: Lam -> Maybe Word64
lamAddConst l = (\(c, js) -> c + sum (map (lamCaps l !!) js)) <$> lamAddConstParts l

-- | 'lamAddConst''s number in parts: a number of the code, plus the
-- captured values of these indices.
lamAddConstParts :: Lam -> Maybe (Word64, [Int])
lamAddConstParts (Lam p _ ws _) = case p of
  Plan [Step (Op2 _ z _) [a, b]] (OStep 0) TWord
    | Just bn <- binary "Nat.+",
      z == binZipP bn ->
        case (a, b) of
          (OArg i, o) | i == k -> value o
          (o, OArg i) | i == k -> value o
          _ -> Nothing
  Plan [] (OArg i) TWord | i == k -> Just (0, [])
  _ -> Nothing
  where
    k = length ws
    value = \case
      OConst c -> Just (c, [])
      OArg j | j < k -> Just (0, [j])
      _ -> Nothing

-- | @j@, if the lambda gives its @j@-th argument (counting each field of
-- a tuple) as it is.
lamPassthrough :: Lam -> Maybe Int
lamPassthrough (Lam p _ ws _) = case p of
  Plan [] (OArg i) TWord | i >= length ws -> Just (i - length ws)
  _ -> Nothing

-- | A word of a fold's accumulator that the joint step (every word's
-- plan, once for each element) needn't run:
--
-- * a count: the fold only adds a number to it at each element (that
--   number times the number of elements);
-- * a sum: it only adds a word of the element (the wrapping sum of those
--   words, the same in any order);
-- * a carried step: one operation (or the two of @acc * c + t@, or a
--   comparison choosing between the two: a least or greatest) of the
--   word and a value that the accumulator isn't in, which is worked out
--   for the whole block first, as a map is, and then carried through the
--   block in order by a loop for that operation.
data FoldLeaf = FCount !Word64 | FSum !Int | FSerial !Carried

-- | A carried step: its form and kernels (plan.c's
-- unison_numeric_loop_fold_serial), the number of @acc * c + t@, and t.
data Carried = Carried
  { carForm :: !Int,
    carKernel :: !(FunPtr ()),
    carKernel2 :: !(FunPtr ()),
    carConst :: !Word64,
    carT :: !CarriedT
  }

-- | The other operand of a carried step: a number, a word of the
-- element, or a lambda of the fold's function's arguments (the
-- accumulator's unused) that gives it.
data CarriedT = TConst !Word64 | TElem !Int | TPlan !Lam

-- | Which words of an accumulator of k words are such, by the plans of
-- the fold's function (one for each word; their arguments the captured
-- values, the accumulator's words and the element's). A word that
-- another word's plan reads is none: that plan needs it at every
-- element. With closed, counts and sums (a fold, which keeps only the
-- last accumulator); with serial, carried steps.
foldLeaves :: Bool -> Bool -> Int -> [Lam] -> IO [Maybe FoldLeaf]
foldLeaves closed serial k ls = sequence (zipWith leaf [0 ..] ls)
  where
    reads j (Lam (Plan ss r _) _ ws _) =
      or [i == length ws + j | OArg i <- r : concat [os | Step _ os <- ss]]
    leaf :: Int -> Lam -> IO (Maybe FoldLeaf)
    leaf j l
      | or [reads j l' | (i, l') <- zip [0 :: Int ..] ls, i /= j] = pure Nothing
      | closed, Just f <- closedForm = pure (Just f)
      | serial = fmap FSerial <$> carried
      | otherwise = pure Nothing
      where
        Plan ss r _ = lamPlan l
        ws = lamCaps l
        nc = length ws
        me = \case
          OArg i -> i == nc + j
          _ -> False
        closedForm = case lamPlan l of
          Plan [] (OArg i) TWord | i == nc + j -> Just (FCount 0)
          Plan [Step op [a, b]] (OStep 0) TWord | stepOp op == ("add_u64", False) -> case (a, b) of
            (o, x) | me o -> other x
            (x, o) | me o -> other x
            _ -> Nothing
          _ -> Nothing
        other = \case
          OConst c -> Just (FCount c)
          OArg i
            | i < nc -> Just (FCount (ws !! i))
            | i >= nc + k -> Just (FSum (i - nc - k))
          _ -> Nothing
        nsteps = length ss
        stepAt i = case drop i ss of
          s : _ | i >= 0 -> Just s
          _ -> Nothing
        -- the steps a value needs, if the accumulator is in none of them
        -- and none can fail (a gap's garbage would fail it)
        free :: Opnd -> Maybe (IM.IntMap ())
        free = go IM.empty
          where
            go seen = \case
              OConst _ -> Just seen
              OArg i | i < nc || i >= nc + k -> Just seen
              OArg _ -> Nothing
              OStep i
                | IM.member i seen -> Just seen
                | Just (Step op os) <- stepAt i, not (snd (stepOp op)), fusableOp op -> foldl (\m o -> m >>= \s -> go s o) (Just (IM.insert i () seen)) os
                | otherwise -> Nothing
        fusableOp op = not (null (fst (stepOp op)))
        -- t, when the steps it needs and the carried ones are all the plan
        tOf :: Int -> Opnd -> IO (Maybe CarriedT)
        tOf ncarried o = case free o of
          Just need
            | IM.size need + ncarried == nsteps,
              tyIn ss o == TWord -> case o of
                OConst c -> pure (Just (TConst c))
                OArg i
                  | i < nc -> pure (Just (TConst (ws !! i)))
                  | otherwise -> pure (Just (TElem (i - nc - k)))
                OStep _ -> do
                  let p = pruned (Plan ss o TWord)
                  prog <- encodeProg p
                  pure (Just (TPlan (Lam p prog ws (planInfo p))))
          _ -> pure Nothing
        same a b = case (a, b) of
          (OArg x, OArg y) -> x == y
          (OConst x, OConst y) -> x == y
          (OStep x, OStep y) -> x == y
          _ -> False
        number = \case
          OConst c -> Just c
          OArg i | i < nc -> Just (ws !! i)
          _ -> Nothing
        carried :: IO (Maybe Carried)
        carried = case r of
          OStep last | Just (Step op os) <- stepAt last -> case (op, os) of
            -- acc * c + t
            (Op2 _ addK _, [a, b])
              | fst (stepOp op) `elem` ["add_u64", "add_f64"],
                Just (mulFirst, mi, t) <- case (a, b) of
                  (OStep m, t) | Just _ <- mulOf m -> Just (True, m, t)
                  (t, OStep m) | Just _ <- mulOf m -> Just (False, m, t)
                  _ -> Nothing,
                Just (mulK, mulName, accFirst, c) <- mulOf mi,
                (mulName == "mul_u64") == (fst (stepOp op) == "add_u64") ->
                  fmap (Carried (2 + fromEnum accFirst + 2 * fromEnum mulFirst) mulK addK c) <$> tOf 2 t
            -- acc op t, t op acc
            (Op2 _ z _, [a, b])
              | serialOp op, me a, not (me b) -> fmap (Carried 0 z nullFunPtr 0) <$> tOf 1 b
              | serialOp op, me b, not (me a) -> fmap (Carried 1 z nullFunPtr 0) <$> tOf 1 a
            -- a comparison of acc and t that chooses one of them
            (OpSelect, [OStep ci, p, q])
              | Just (Step (OpCmp _ z _) [u, v]) <- stepAt ci,
                Just (accFirst, t) <- if me u && not (me v) then Just (True, v) else if me v && not (me u) then Just (False, u) else Nothing,
                Just accWhen <- if me p && same q t then Just True else if me q && same p t then Just False else Nothing ->
                  fmap (Carried (6 + fromEnum accFirst + 2 * fromEnum accWhen) z nullFunPtr 0) <$> tOf 2 t
            _ -> pure Nothing
          _ -> pure Nothing
        -- the operations plan.c has serial loops for
        serialOp op =
          fst (stepOp op)
            `elem` [ "add_f64",
                     "sub_f64",
                     "mul_f64",
                     "div_f64",
                     "min_f64",
                     "max_f64",
                     "pow_f64",
                     "logbase_f64",
                     "add_u64",
                     "sub_u64",
                     "mul_u64",
                     "drop_u64",
                     "and_u64",
                     "or_u64",
                     "xor_u64",
                     "div_u64",
                     "mod_u64",
                     "div_i64",
                     "mod_i64",
                     "shl_u64",
                     "shr_u64",
                     "shr_i64"
                   ]
        -- step m as acc * c: mul's kernel and name, whether acc is first, c
        mulOf m = case stepAt m of
          Just (Step op@(Op2 _ z _) [a, b])
            | fst (stepOp op) `elem` ["mul_u64", "mul_f64"] ->
                if me a then (z,fst (stepOp op),True,) <$> number b else if me b then (z,fst (stepOp op),False,) <$> number a else Nothing
          _ -> Nothing

-- | The lambda with one more argument, unused, before its own argument
-- of this index (the captured values aside).
lamInsertArg :: Int -> Lam -> IO Lam
lamInsertArg at (Lam (Plan ss r ty) _ ws _) = do
  let nc = length ws
      re = \case
        OArg i | i >= nc + at -> OArg (i + 1)
        o -> o
      p = Plan [Step op (map re os) | Step op os <- ss] (re r) ty
  prog <- encodeProg p
  pure (Lam p prog ws (planInfo p))

-- | For a plan of two arguments (after so many captured values) of whole
-- numbers: @Just (x, Nothing)@ if it gives their sum, and @Just (x, Just
-- k)@ if it gives argument x times k plus the other argument, k a number
-- of the plan: a captured value (Left, its index) or one of the numbered
-- plan's numbers (Right, its position). (An index that is a parent's
-- value and a stride times the child's index, in either order.)
planScaledSum :: Int -> Plan -> Maybe (Int, Maybe (Either Int Int))
planScaledSum nc (Plan ss r TWord) = case (ss, r) of
  ([Step add [OArg i, OArg j]], OStep 0)
    | named "add_u64" add, [i, j] `elem` [[nc, nc + 1], [nc + 1, nc]] -> Just (0, Nothing)
  ([Step mul [p, q], Step add [u, v]], OStep 1)
    | named "mul_u64" mul,
      named "add_u64" add,
      Just (x, k) <- scaled p q,
      rest u v == Just (1 - x) ->
        Just (x, Just k)
  _ -> Nothing
  where
    named nm op = stepOp op == (nm, False)
    arg = \case
      OArg i | i >= nc, i < nc + 2 -> Just (i - nc)
      _ -> Nothing
    number = \case
      OConst j -> Just (Right (fromIntegral j))
      OArg i | i < nc -> Just (Left i)
      _ -> Nothing
    scaled p q = case (arg p, number q, number p, arg q) of
      (Just x, Just k, _, _) -> Just (x, k)
      (_, _, Just k, Just x) -> Just (x, k)
      _ -> Nothing
    rest u v = case (u, v) of
      (OStep 0, o) -> arg o
      (o, OStep 0) -> arg o
      _ -> Nothing
planScaledSum _ _ = Nothing

-- | Whether the plan (after so many captured values) gives the same
-- number whatever its arguments: one of its numbers, or a captured value.
planGivesConst :: Int -> Plan -> Bool
planGivesConst nc = \case
  Plan [] (OConst _) TWord -> True
  Plan [] (OArg i) TWord -> i < nc
  _ -> False

-- | The plan that gives its argument of this index.
passPlan :: Int -> Plan
passPlan i = Plan [] (OArg i) TWord

-- | @c@, if the lambda gives @c@ whatever its argument.
lamConst :: Lam -> Maybe Word64
lamConst (Lam p _ ws _) = case p of
  Plan [] (OConst c) TWord -> Just c
  Plan [] (OArg i) TWord | i < length ws -> Just (ws !! i)
  _ -> Nothing

-- | If the lambda gives the same number whatever its arguments: a number
-- of its code, or which of its captured values.
lamConstPart :: Lam -> Maybe (Either Int Word64)
lamConstPart (Lam p _ ws _) = case p of
  Plan [] (OConst c) TWord -> Just (Right c)
  Plan [] (OArg i) TWord | i < length ws -> Just (Left i)
  _ -> Nothing

-- | @c@, if the lambda of two arguments gives their sum plus @c@ (by
-- @Nat.+@, in any grouping).
lamSum2 :: Lam -> Maybe Word64
lamSum2 l = (\(c, js) -> c + sum (map (lamCaps l !!) js)) <$> lamSum2Parts l

-- | 'lamSum2''s number in parts: a number of the code, plus the captured
-- values of these indices.
lamSum2Parts :: Lam -> Maybe (Word64, [Int])
lamSum2Parts (Lam (Plan ss r TWord) _ ws _) = do
  add <- binZipP <$> binary "Nat.+"
  let k = length ws
      -- each step's (count of the first argument, of the second, the number)
      value done = \case
        OArg i
          | i == k -> Just (1, 0, (0, []))
          | i == k + 1 -> Just (0, 1, (0, []))
          | i < k -> Just (0, 0, (0, [i]))
        OConst c -> Just (0 :: Int, 0 :: Int, (c, []))
        OStep j | j < length done -> Just (done !! j)
        _ -> Nothing
      step done (Step (Op2 _ z _) [a, b]) | z == add = do
        (a1, a2, (ac, aj)) <- value done a
        (b1, b2, (bc, bj)) <- value done b
        Just (done ++ [(a1 + b1, a2 + b2, (ac + bc, aj ++ bj))])
      step _ _ = Nothing
  done <- foldM step [] ss
  (1, 1, c) <- value done r
  Just c
lamSum2Parts _ = Nothing

-- | For a lambda that gives its argument of this index (the captured
-- values aside) plus something that doesn't read that argument: the
-- lambda of the something, without the argument. Nothing if it isn't of
-- that form, or a step of the something can fail.
lamSplitAdd :: Int -> Lam -> IO (Maybe Lam)
lamSplitAdd at (Lam (Plan ss (OStep j) TWord) _ ws _)
  | Just add <- binZipP <$> binary "Nat.+",
    not (null ss),
    j == length ss - 1,
    Step (Op2 _ z _) [a, b] <- last ss,
    z == add,
    Just o <- other a b,
    all (\(Step _ os) -> not (any me os)) (init ss) = do
      let re = \case
            OArg i | i > nc + at -> OArg (i - 1)
            x -> x
          p = Plan [Step op (map re os) | Step op os <- init ss] (re o) TWord
      if planFails p
        then pure Nothing
        else do
          prog <- encodeProg p
          pure (Just (Lam p prog ws (planInfo p)))
  where
    nc = length ws
    me = \case
      OArg i -> i == nc + at
      _ -> False
    other a b
      | me a, not (me b) = Just b
      | me b, not (me a) = Just a
      | otherwise = Nothing
lamSplitAdd _ _ = pure Nothing

-- | For a lambda that gives its argument of this index (the captured
-- values aside) times something fixed, plus something that doesn't read
-- that argument (or plus nothing): the lambda of what is added, without
-- the argument (Nothing: it is 0), and the multiplier: a number, or which
-- of the lambda's arguments (the captured values counted first). Nothing
-- if it isn't of that form, or a step of what is added can fail.
lamSplitMulAdd :: Int -> Lam -> IO (Maybe (Maybe Lam, Either Word64 Int))
lamSplitMulAdd at (Lam (Plan ss (OStep j) TWord) _ ws _)
  | n >= 1,
    j == n - 1,
    n == 1,
    Step op [a, b] <- last ss,
    mul op,
    Just k <- times a b =
      pure (Just (Nothing, k))
  | n >= 2,
    j == n - 1,
    Just add <- binZipP <$> binary "Nat.+",
    Step (Op2 _ z _) [a, b] <- last ss,
    z == add,
    Step op [x, y] <- ss !! (n - 2),
    mul op,
    Just k <- times x y,
    Just o <- added a b,
    all (\(Step _ os) -> not (any me os)) (take (n - 2) ss) = do
      let re = \case
            OArg i | i > nc + at -> OArg (i - 1)
            v -> v
          p = Plan [Step o' (map re os) | Step o' os <- take (n - 2) ss] (re o) TWord
      if planFails p
        then pure Nothing
        else do
          prog <- encodeProg p
          pure (Just (Just (Lam p prog ws (planInfo p)), k))
  where
    n = length ss
    nc = length ws
    mul op = fst (stepOp op) == "mul_u64"
    me = \case
      OArg i -> i == nc + at
      _ -> False
    fixed = \case
      OConst c -> Just (Left c)
      OArg i | i /= nc + at -> Just (Right i)
      _ -> Nothing
    times x y
      | me x = fixed y
      | me y = fixed x
      | otherwise = Nothing
    product' = \case
      OStep i -> i == n - 2
      _ -> False
    early = \case
      OStep i -> i < n - 2
      v -> not (me v)
    added a b
      | product' a, early b = Just b
      | product' b, early a = Just a
      | otherwise = Nothing
lamSplitMulAdd _ _ = pure Nothing

-- | The lambda with a scratch to run it, until 'freeEncoded'.
encodeLam :: Lam -> IO Encoded
encodeLam (Lam p@(Plan ss _ _) prog ws _) = do
  let k = length ss
  sc <- takeScratch k
  caps <- mallocForeignPtrArray (max 1 (length ws))
  withForeignPtr caps \q -> pokeArray q ws
  pure (Encoded (unsafeForeignPtrToPtr prog) (unsafeForeignPtrToPtr sc) prog sc k p (map AScalar ws) (unsafeForeignPtrToPtr caps) caps (length ws))

freeEncoded :: Encoded -> IO ()
freeEncoded e = do
  putScratch (encSteps e) (encScratchFP e)
  touchForeignPtr (encProgFP e)
  touchForeignPtr (encCapsFP e)

-- | Plan scratch not in use, by number of steps.
scratchPool :: IORef (IM.IntMap [ForeignPtr ()])
scratchPool = unsafePerformIO (newIORef IM.empty)
{-# NOINLINE scratchPool #-}

takeScratch :: Int -> IO (ForeignPtr ())
takeScratch k =
  atomicModifyIORef'
    scratchPool
    ( \m -> case IM.lookup k m of
        Just (s : rest) -> (IM.insert k rest m, Just s)
        _ -> (m, Nothing)
    )
    >>= \case
      Just s -> pure s
      Nothing -> newForeignPtr p_plan_scratch_free =<< c_plan_scratch (fromIntegral k)

putScratch :: Int -> ForeignPtr () -> IO ()
putScratch k s = do
  -- (it keeps what it worked out of the plan it was with)
  withForeignPtr s c_plan_scratch_reset
  atomicModifyIORef' scratchPool \m ->
    let have = IM.findWithDefault [] k m
     in (if length have < 16 then IM.insert k (s : have) m else m, ())

foreign import ccall unsafe "unison_numeric_plan_scratch_reset"
  c_plan_scratch_reset :: Ptr () -> IO ()

foreign import ccall unsafe "&unison_numeric_plan_scratch_free"
  p_plan_scratch_free :: FunPtr (Ptr () -> IO ())

-- | Elements per block: the intermediates of a block stay in the first
-- level cache. (cbits/numeric/plan.c's BLOCK.)
blockSize :: Int
blockSize = 1024

-- | An argument of the lambda for the whole operation: an array from an
-- offset, advancing with the blocks, or a number.
data Arg = AVec !MPrimArr !Int | AScalar !Word64

-- | How many arguments a plan reads: one more than the last it names (a
-- lambda's captured numbers, then the fields of its arguments), and at
-- least one. The parameters of the plan's function in a loop's IR.
planArity :: Plan -> Int
planArity (Plan ss res _) = maximum (1 : [j + 1 | OArg j <- res : concat [os | Step _ os <- ss]])

-- | A call's arguments for the plan's function: as many as it has
-- parameters (those past the last it reads dropped; z for any missing).
planFit :: Plan -> a -> [a] -> [a]
planFit p z xs = take (planArity p) (xs ++ repeat z)

-- | The plan as the words plan.c reads: the number of steps, the result
-- (an operand) and whether it is Bits, then each step: its operation, the
-- kernel on arrays, the kernel with the scalar first, whether it gives
-- Bits, and its up to three operands.
encode :: Plan -> [Int64]
encode (Plan ss res rty) =
  [fromIntegral (length ss)] ++ opnd res ++ [bit rty] ++ concatMap step ss
  where
    bit t = if t == TBits then 1 else 0
    opnd = \case
      OArg j -> [0, fromIntegral j]
      OConst w -> [1, fromIntegral w]
      OStep k -> [2, fromIntegral k]
    step (Step op os) =
      let (code, v, k) = case op of
            Op1 f -> (1, f, nullFunPtr)
            Op2 BinFloat z q -> (2, z, q)
            Op2 BinWord z q -> (3, z, q)
            Op2 BinChecked z q -> (4, z, q)
            OpShift z q -> (4, z, q)
            OpCmp True z q -> (5, z, q)
            OpCmp False z q -> (6, z, q)
            OpFma -> (7, castFunPtr p_zip3_muladd_f64, castFunPtr p_kzip3_muladd_f64)
            OpNot -> (8, castFunPtr p_not_bits, nullFunPtr)
            OpSelect -> (9, nullFunPtr, nullFunPtr)
       in [code, addr v, addr k, bit (opTy op), fromIntegral (length os)]
            ++ take 6 (concatMap opnd os ++ repeat 0)
    addr f = fromIntegral (ptrToIntPtr (castFunPtrToPtr f))

foreign import ccall unsafe "unison_numeric_run_plan_list"
  c_run_plan_list ::
    Ptr Int64 ->
    Ptr () ->
    MutableByteArray# RealWorld ->
    Int64 ->
    MutableArray# RealWorld (MutableByteArray# RealWorld) ->
    Ptr Int64 ->
    Ptr Word64 ->
    Ptr Int64 ->
    Int64 ->
    Int64 ->
    IO Int64

foreign import ccall unsafe "unison_numeric_plan_scratch" c_plan_scratch :: Int64 -> IO (Ptr ())

foreign import ccall unsafe "unison_numeric_plan_scratch_free" c_plan_scratch_free :: Ptr () -> IO ()

-- | Runs an encoded plan over @n@ elements (one foreign call: plan.c runs
-- the blocks), with the given scratch or null for its own; how many
-- elements were written (@n@, or the start of the block a step refused).
runEncoded :: Ptr Int64 -> Ptr () -> [Arg] -> MPrimArr -> Int -> Int -> IO Int
runEncoded prog sc args dst@(MPrimArr (MutableByteArray d)) dOff n = do
  -- (a number's place in the list holds the destination, unused)
  P.ArrList arrs <- P.arrList dst [case a of AVec x _ -> x; AScalar _ -> dst | a <- args]
  withArray [case a of { AVec _ o -> i64 o; AScalar _ -> 0 } | a <- args] \offs ->
    withArray [case a of { AVec _ _ -> 0; AScalar w -> w } | a <- args] \ws ->
      withArray [case a of { AVec _ _ -> 1; AScalar _ -> 0 } | a <- args] \isvec ->
        fromIntegral <$> c_run_plan_list prog sc d (i64 dOff) arrs offs ws isvec (i64 (length args)) (i64 n)

i64 :: Int -> Int64
i64 = fromIntegral

-- | Runs a plan over @n@ elements, block by block; how many elements were
-- written (@n@, or the start of the block a step refused).
runPlan :: Plan -> [Arg] -> MPrimArr -> Int -> Int -> IO Int
runPlan p args dst dOff n = withArray (encode p) $ \prog -> runEncoded prog nullPtr args dst dOff n

-- * Fused loops

--
-- Under the JIT, a plan becomes one loop over the elements, each element
-- through every step (Unison.Runtime.PrimArray.Fused): IR generated here,
-- each step a call of its operation's scalar function (cbits/numeric/ops.c,
-- the same C expression as the kernel's), which LLVM inlines and
-- vectorizes. A loop returns how many elements it wrote, as 'runPlan'
-- does: all of them, or where a checked operation would fail.

foreign import ccall unsafe "unison_numeric_op_of" c_op_of :: Ptr () -> IO CString

-- | The scalar function of a kernel (cbits/numeric/kernels.c,
-- unison_numeric_op_of): its name in ops.c, or "" for none.
opOf :: FunPtr () -> String
opOf f = unsafeDupablePerformIO $ do
  c <- c_op_of (castFunPtrToPtr f)
  if c == nullPtr then pure "" else peekCString c
{-# NOINLINE opOf #-}

-- | The scalar function a step calls, and whether it can fail.
stepOp :: Op -> (String, Bool)
stepOp = \case
  Op1 f -> (opOf f, False)
  Op2 form z _ -> (opOf z, form == BinChecked)
  OpShift z _ -> (opOf z, True)
  OpCmp _ z _ -> (opOf z, False)
  OpFma -> ("fma", False)
  OpNot -> ("not", False)
  -- (not a function: the loops' IR has a select of its own)
  OpSelect -> ("select", False)

-- | Whether the plan's result is a Float computed by a step: a loop that
-- carries it round (a fold's accumulator) keeps it as a double, so that
-- it stays in a float register. (Only that: the bits are the same.)
planFloat :: Plan -> Bool
planFloat (Plan ss r _) = case r of
  OStep k | Step op os : _ <- drop k ss -> case op of
    Op2 {} -> f64 op
    Op1 {} -> f64 op || fst (stepOp op) `elem` ["i2f", "n2f"]
    OpFma -> True
    OpSelect
      | [OStep ci, _, _] <- os, Step (OpCmp fl _ _) _ : _ <- drop ci ss -> fl
    _ -> False
  _ -> False
  where
    f64 op = let nm = fst (stepOp op) in drop (length nm - 4) nm == "_f64"

fusable :: Plan -> Bool
fusable (Plan ss _ _) = all (\(Step op _) -> not (null (fst (stepOp op)))) ss

-- | The plan with each number replaced by its position among the plan's
-- numbers (steps in order, then the result), and the numbers: a loop takes
-- its numbers as arguments, so plans that differ only in them share it.
numbered :: Plan -> (Plan, [Word64])
numbered (Plan ss r t) = (Plan ss' r' t, reverse ws)
  where
    num acc = \case
      OConst w -> (w : acc, OConst (fromIntegral (length acc)))
      o -> (acc, o)
    (acc1, ss') = mapAccumL (\acc (Step op os) -> Step op <$> mapAccumL num acc os) [] ss
    (ws, r') = num acc1 r

-- | What a loop does with the plan: an elementwise operation of n arrays
-- (map, zipWith, zipWith3; into Bits when the plan gives Booleans), or
-- convolve.
data Shape = Elementwise Int | Convolve

shapeTag :: Shape -> Int64
shapeTag = \case
  Elementwise k -> fromIntegral k
  Convolve -> 100

-- | The loop's IR: @sym@, the loop, written with explicit vectors of eight
-- elements and a scalar tail, so that it vectorizes whatever LLVM's loop
-- vectorizer would decide; @sym_vbody@, eight elements, and @sym_body@,
-- one (internal functions LLVM inlines into the loop), each returning the
-- result and whether a step would fail. In the vector body an operation
-- that is one instruction (IEEE arithmetic, the integer operations,
-- comparisons, the conversions) is that instruction on eight lanes, the
-- same operation as its expression in cbits/numeric/ops.h; any other calls
-- its scalar function (ops.c) lane by lane. Eight lanes is the C kernels'
-- width too: LLVM maps them onto four NEON registers, two AVX2 or one
-- AVX-512 register. The plan's numbers are numbered ('numbered').
loopIR :: Shape -> Plan -> String -> Text
loopIR shape p sym = T.pack (unlines (ds ++ fs ++ m shape))
  where
    (ds, fs, m) = loopParts p sym

-- | A numbered plan's functions (see 'loopIR'): @sym_body@ on one element
-- and @sym_vbody@ on eight, each taking three arguments and a pointer to
-- the plan's numbers and giving the result and whether a step would fail;
-- and the declarations they need, which are the same for every plan.
planIR :: Plan -> String -> ([String], [String])
planIR p sym = let (ds, fs, _) = loopParts p sym in (ds, fs)

loopParts :: Plan -> String -> ([String], [String], Shape -> [String])
loopParts (Plan ss res rty) sym = (declarations, body ++ vbody, main)
  where
    nconsts = length [() | Step _ os <- ss, OConst _ <- os] + case res of OConst _ -> 1; _ -> 0
    arity = planArity (Plan ss res rty)
    checked = any (\(Step op _) -> snd (stepOp op)) ss
    v8 = "<8 x i64>"
    d8 = "<8 x double>"
    declarations =
      [ "declare <8 x double> @llvm.sqrt.v8f64(<8 x double>)",
        "declare <8 x double> @llvm.fabs.v8f64(<8 x double>)",
        "declare <8 x double> @llvm.rint.v8f64(<8 x double>)",
        "declare <8 x double> @llvm.fma.v8f64(<8 x double>, <8 x double>, <8 x double>)",
        "declare <8 x i64> @llvm.fptosi.sat.v8i64.v8f64(<8 x double>)",
        "declare <8 x i64> @llvm.ctpop.v8i64(<8 x i64>)",
        "declare <8 x i64> @llvm.ctlz.v8i64(<8 x i64>, i1)",
        "declare <8 x i64> @llvm.cttz.v8i64(<8 x i64>, i1)",
        "declare i1 @llvm.vector.reduce.or.v8i1(<8 x i1>)"
      ]
    constLoads =
      concat
        [ ["  %c" ++ show j ++ "p = getelementptr i64, ptr %k, i64 " ++ show j, "  %c" ++ show j ++ " = load i64, ptr %c" ++ show j ++ "p"]
        | j <- [0 .. nconsts - 1]
        ]
    failRet ty = if checked then ["fail:", "  ret { " ++ ty ++ ", i1 } { " ++ ty ++ " zeroinitializer, i1 true }"] else []
    ret ty r =
      [ "  %r0 = insertvalue { " ++ ty ++ ", i1 } poison, " ++ ty ++ " " ++ r ++ ", 0",
        "  %r1 = insertvalue { " ++ ty ++ ", i1 } %r0, i1 false, 1",
        "  ret { " ++ ty ++ ", i1 } %r1"
      ]
    -- the scalar body: each step a call of its scalar function
    sopnd = \case
      OArg j -> "%v" ++ show j
      OConst j -> "%c" ++ show j
      OStep k -> "%s" ++ show k
    sargs os = intercalate ", " ["i64 " ++ sopnd o | o <- os]
    body =
      ["define internal { i64, i1 } @" ++ sym ++ "_body(" ++ intercalate ", " ["i64 %v" ++ show j | j <- [0 .. arity - 1]] ++ ", ptr noalias readonly %k) alwaysinline {", "entry:"]
        ++ constLoads
        ++ concat (zipWith sstep [0 :: Int ..] ss)
        ++ ret "i64" (sopnd res)
        ++ failRet "i64"
        ++ ["}"]
    sstep k (Step op os) =
      let (nm, chk) = stepOp op
          sk = show k
          call = case (nm, map sopnd os) of
            -- a comparison of two Floats choosing one of them (a least or
            -- greatest): the select on doubles, so that a value carried
            -- round a loop (a fold's accumulator) stays in a float
            -- register instead of crossing to it for each comparison
            ("select", [c, a, b])
              | floatPick os ->
                  [ "  %q" ++ sk ++ " = trunc i64 " ++ c ++ " to i1",
                    "  %sa" ++ sk ++ " = bitcast i64 " ++ a ++ " to double",
                    "  %sb" ++ sk ++ " = bitcast i64 " ++ b ++ " to double",
                    "  %sd" ++ sk ++ " = select i1 %q" ++ sk ++ ", double %sa" ++ sk ++ ", double %sb" ++ sk,
                    "  %s" ++ sk ++ " = bitcast double %sd" ++ sk ++ " to i64"
                  ]
            ("select", [c, a, b]) ->
              [ "  %q" ++ sk ++ " = trunc i64 " ++ c ++ " to i1",
                "  %s" ++ sk ++ " = select i1 %q" ++ sk ++ ", i64 " ++ a ++ ", i64 " ++ b
              ]
            _ -> ["  %s" ++ sk ++ " = call i64 @unison_op_" ++ nm ++ "(" ++ sargs os ++ ")"]
       in if chk
            then
              [ "  %b" ++ sk ++ " = call i64 @unison_bad_" ++ nm ++ "(" ++ sargs os ++ ")",
                "  %f" ++ sk ++ " = icmp ne i64 %b" ++ sk ++ ", 0",
                "  br i1 %f" ++ sk ++ ", label %fail, label %ok" ++ sk,
                "ok" ++ sk ++ ":"
              ]
                ++ call
            else call
    -- whether a select chooses between the two operands of its
    -- condition, a comparison of Floats
    floatPick = \case
      [OStep ci, a, b]
        | Step (OpCmp True _ _) [u, v] : _ <- drop ci ss ->
            (sopnd a, sopnd b) `elem` [(sopnd u, sopnd v), (sopnd v, sopnd u)]
      _ -> False
    -- the vector body
    vopnd = \case
      OArg j -> "%v" ++ show j
      OConst j -> "%c" ++ show j ++ "v"
      OStep k -> "%s" ++ show k
    vbody =
      ["define internal { " ++ v8 ++ ", i1 } @" ++ sym ++ "_vbody(" ++ intercalate ", " [v8 ++ " %v" ++ show j | j <- [0 .. arity - 1]] ++ ", ptr noalias readonly %k) alwaysinline {", "entry:"]
        ++ constLoads
        ++ concat
          [ [ "  %c" ++ sj ++ "i = insertelement " ++ v8 ++ " poison, i64 %c" ++ sj ++ ", i64 0",
              "  %c" ++ sj ++ "v = shufflevector " ++ v8 ++ " %c" ++ sj ++ "i, " ++ v8 ++ " poison, <8 x i32> zeroinitializer"
            ]
          | j <- [0 .. nconsts - 1],
            let sj = show j
          ]
        ++ concat (zipWith vstep [0 :: Int ..] ss)
        ++ ret v8 (vopnd res)
        ++ failRet v8
        ++ ["}"]
    vstep k (Step op os) =
      let (nm, chk) = stepOp op
          sk = show k
          t n = "%t" ++ sk ++ "_" ++ show (n :: Int)
          out = "%s" ++ sk
          xs = map vopnd os
          x = xs !! 0
          y = xs !! 1
          z = xs !! 2
          asD n r = "  " ++ t n ++ " = bitcast " ++ v8 ++ " " ++ r ++ " to " ++ d8
          fromD r = "  " ++ out ++ " = bitcast " ++ d8 ++ " " ++ r ++ " to " ++ v8
          fbin instr = [asD 0 x, asD 1 y, "  " ++ t 2 ++ " = " ++ instr ++ " " ++ d8 ++ " " ++ t 0 ++ ", " ++ t 1, fromD (t 2)]
          ibin instr = ["  " ++ out ++ " = " ++ instr ++ " " ++ v8 ++ " " ++ x ++ ", " ++ y]
          fcmp c = [asD 0 x, asD 1 y, "  " ++ t 2 ++ " = fcmp " ++ c ++ " " ++ d8 ++ " " ++ t 0 ++ ", " ++ t 1, zext (t 2)]
          icmp c = ["  " ++ t 2 ++ " = icmp " ++ c ++ " " ++ v8 ++ " " ++ x ++ ", " ++ y, zext (t 2)]
          zext r = "  " ++ out ++ " = zext <8 x i1> " ++ r ++ " to " ++ v8
          fun1 f = [asD 0 x, "  " ++ t 1 ++ " = call " ++ d8 ++ " @" ++ f ++ "(" ++ d8 ++ " " ++ t 0 ++ ")", fromD (t 1)]
          -- a check on eight lanes: to fail if any lane's operands fail
          guard c =
            [ "  %f" ++ sk ++ " = call i1 @llvm.vector.reduce.or.v8i1(<8 x i1> " ++ c ++ ")",
              "  br i1 %f" ++ sk ++ ", label %fail, label %ok" ++ sk,
              "ok" ++ sk ++ ":"
            ]
          shiftOk instr =
            ["  " ++ t 0 ++ " = icmp slt " ++ v8 ++ " " ++ y ++ ", zeroinitializer"]
              ++ guard (t 0)
              ++ [ "  " ++ t 1 ++ " = icmp uge " ++ v8 ++ " " ++ y ++ ", splat (i64 64)",
                   "  " ++ t 2 ++ " = " ++ instr ++ " " ++ v8 ++ " " ++ x ++ ", " ++ y,
                   "  " ++ out ++ " = select <8 x i1> " ++ t 1 ++ ", " ++ v8 ++ " zeroinitializer, " ++ v8 ++ " " ++ t 2
                 ]
          -- lane by lane through the scalar functions
          lanes =
            let ext l = ["  " ++ t (100 + 10 * l + j) ++ " = extractelement " ++ v8 ++ " " ++ (xs !! j) ++ ", i64 " ++ show l | j <- [0 .. length xs - 1]]
                largs l = intercalate ", " ["i64 " ++ t (100 + 10 * l + j) | j <- [0 .. length xs - 1]]
                badl l = ["  " ++ t (300 + l) ++ " = call i64 @unison_bad_" ++ nm ++ "(" ++ largs l ++ ")"]
                orl l = ["  " ++ t (400 + l) ++ " = or i64 " ++ (if l == 0 then "0" else t (400 + l - 1)) ++ ", " ++ t (300 + l)]
                opl l =
                  [ "  " ++ t (500 + l) ++ " = call i64 @unison_op_" ++ nm ++ "(" ++ largs l ++ ")",
                    "  " ++ (if l == 7 then out else t (600 + l)) ++ " = insertelement " ++ v8 ++ " " ++ (if l == 0 then "poison" else t (600 + l - 1)) ++ ", i64 " ++ t (500 + l) ++ ", i64 " ++ show l
                  ]
             in concatMap ext [0 .. 7]
                  ++ ( if chk
                         then
                           concatMap (\l -> badl l ++ orl l) [0 .. 7]
                             ++ [ "  %f" ++ sk ++ " = icmp ne i64 " ++ t 407 ++ ", 0",
                                  "  br i1 %f" ++ sk ++ ", label %fail, label %ok" ++ sk,
                                  "ok" ++ sk ++ ":"
                                ]
                         else []
                     )
                  ++ concatMap opl [0 .. 7]
       in case nm of
            "select" ->
              [ "  " ++ t 0 ++ " = trunc " ++ v8 ++ " " ++ x ++ " to <8 x i1>",
                "  " ++ out ++ " = select <8 x i1> " ++ t 0 ++ ", " ++ v8 ++ " " ++ y ++ ", " ++ v8 ++ " " ++ z
              ]
            "add_f64" -> fbin "fadd"
            "sub_f64" -> fbin "fsub"
            "mul_f64" -> fbin "fmul"
            "div_f64" -> fbin "fdiv"
            -- Haskell's: min x y = if x <= y then x else y
            "min_f64" -> [asD 0 x, asD 1 y, "  " ++ t 2 ++ " = fcmp ole " ++ d8 ++ " " ++ t 0 ++ ", " ++ t 1, "  " ++ t 3 ++ " = select <8 x i1> " ++ t 2 ++ ", " ++ d8 ++ " " ++ t 0 ++ ", " ++ d8 ++ " " ++ t 1, fromD (t 3)]
            "max_f64" -> [asD 0 x, asD 1 y, "  " ++ t 2 ++ " = fcmp ole " ++ d8 ++ " " ++ t 0 ++ ", " ++ t 1, "  " ++ t 3 ++ " = select <8 x i1> " ++ t 2 ++ ", " ++ d8 ++ " " ++ t 1 ++ ", " ++ d8 ++ " " ++ t 0, fromD (t 3)]
            "add_u64" -> ibin "add"
            "sub_u64" -> ibin "sub"
            "mul_u64" -> ibin "mul"
            "and_u64" -> ibin "and"
            "or_u64" -> ibin "or"
            "xor_u64" -> ibin "xor"
            "drop_u64" ->
              [ "  " ++ t 0 ++ " = icmp uge " ++ v8 ++ " " ++ y ++ ", " ++ x,
                "  " ++ t 1 ++ " = sub " ++ v8 ++ " " ++ x ++ ", " ++ y,
                "  " ++ out ++ " = select <8 x i1> " ++ t 0 ++ ", " ++ v8 ++ " zeroinitializer, " ++ v8 ++ " " ++ t 1
              ]
            "lt_f64" -> fcmp "olt"
            "gt_f64" -> fcmp "ogt"
            "le_f64" -> fcmp "ole"
            "ge_f64" -> fcmp "oge"
            "eq_f64" -> fcmp "oeq"
            "ne_f64" -> fcmp "une"
            "lt_u64" -> icmp "ult"
            "gt_u64" -> icmp "ugt"
            "le_u64" -> icmp "ule"
            "ge_u64" -> icmp "uge"
            "eq_u64" -> icmp "eq"
            "ne_u64" -> icmp "ne"
            "lt_i64" -> icmp "slt"
            "gt_i64" -> icmp "sgt"
            "le_i64" -> icmp "sle"
            "ge_i64" -> icmp "sge"
            "sqrt_f64" -> fun1 "llvm.sqrt.v8f64"
            "abs_f64" -> fun1 "llvm.fabs.v8f64"
            "i2f" -> ["  " ++ t 0 ++ " = sitofp " ++ v8 ++ " " ++ x ++ " to " ++ d8, fromD (t 0)]
            "n2f" -> ["  " ++ t 0 ++ " = uitofp " ++ v8 ++ " " ++ x ++ " to " ++ d8, fromD (t 0)]
            -- d2i: NaN gives 0, out of range saturates, as fptosi.sat
            "trunc_f2i" -> [asD 0 x, "  " ++ out ++ " = call " ++ v8 ++ " @llvm.fptosi.sat.v8i64.v8f64(" ++ d8 ++ " " ++ t 0 ++ ")"]
            "round_f2i" ->
              [ asD 0 x,
                "  " ++ t 1 ++ " = call " ++ d8 ++ " @llvm.rint.v8f64(" ++ d8 ++ " " ++ t 0 ++ ")",
                "  " ++ out ++ " = call " ++ v8 ++ " @llvm.fptosi.sat.v8i64.v8f64(" ++ d8 ++ " " ++ t 1 ++ ")"
              ]
            -- ceil_d2i and floor_d2i: the truncation, then plus or minus one
            -- when x - n has that sign
            "ceil_f2i" -> roundTo "ogt" "add"
            "floor_f2i" -> roundTo "olt" "sub"
            "neg_i64" -> ["  " ++ out ++ " = sub " ++ v8 ++ " zeroinitializer, " ++ x]
            "sgn_i64" ->
              [ "  " ++ t 0 ++ " = icmp sgt " ++ v8 ++ " " ++ x ++ ", zeroinitializer",
                "  " ++ t 1 ++ " = icmp slt " ++ v8 ++ " " ++ x ++ ", zeroinitializer",
                "  " ++ t 2 ++ " = select <8 x i1> " ++ t 1 ++ ", " ++ v8 ++ " splat (i64 -1), " ++ v8 ++ " zeroinitializer",
                "  " ++ out ++ " = select <8 x i1> " ++ t 0 ++ ", " ++ v8 ++ " splat (i64 1), " ++ v8 ++ " " ++ t 2
              ]
            "inc_u64" -> ["  " ++ out ++ " = add " ++ v8 ++ " " ++ x ++ ", splat (i64 1)"]
            "compl_u64" -> ["  " ++ out ++ " = xor " ++ v8 ++ " " ++ x ++ ", splat (i64 -1)"]
            "trunc0_i64" ->
              [ "  " ++ t 0 ++ " = icmp slt " ++ v8 ++ " " ++ x ++ ", zeroinitializer",
                "  " ++ out ++ " = select <8 x i1> " ++ t 0 ++ ", " ++ v8 ++ " zeroinitializer, " ++ v8 ++ " " ++ x
              ]
            "pop_u64" -> ["  " ++ out ++ " = call " ++ v8 ++ " @llvm.ctpop.v8i64(" ++ v8 ++ " " ++ x ++ ")"]
            -- 64 for zero, as the expressions say
            "clz_u64" -> ["  " ++ out ++ " = call " ++ v8 ++ " @llvm.ctlz.v8i64(" ++ v8 ++ " " ++ x ++ ", i1 false)"]
            "ctz_u64" -> ["  " ++ out ++ " = call " ++ v8 ++ " @llvm.cttz.v8i64(" ++ v8 ++ " " ++ x ++ ", i1 false)"]
            "fma" ->
              [ asD 0 x,
                asD 1 y,
                asD 2 z,
                "  " ++ t 3 ++ " = call " ++ d8 ++ " @llvm.fma.v8f64(" ++ d8 ++ " " ++ t 0 ++ ", " ++ d8 ++ " " ++ t 1 ++ ", " ++ d8 ++ " " ++ t 2 ++ ")",
                fromD (t 3)
              ]
            "not" -> ["  " ++ out ++ " = xor " ++ v8 ++ " " ++ x ++ ", splat (i64 1)"]
            -- checked: no lane may fail, then the operation
            "div_u64" -> ["  " ++ t 0 ++ " = icmp eq " ++ v8 ++ " " ++ y ++ ", zeroinitializer"] ++ guard (t 0) ++ ibin "udiv"
            "mod_u64" -> ["  " ++ t 0 ++ " = icmp eq " ++ v8 ++ " " ++ y ++ ", zeroinitializer"] ++ guard (t 0) ++ ibin "urem"
            "shl_u64" -> shiftOk "shl"
            "shr_u64" -> shiftOk "lshr"
            "shr_i64" ->
              ["  " ++ t 0 ++ " = icmp slt " ++ v8 ++ " " ++ y ++ ", zeroinitializer"]
                ++ guard (t 0)
                ++ [ "  " ++ t 1 ++ " = icmp uge " ++ v8 ++ " " ++ y ++ ", splat (i64 64)",
                     "  " ++ t 2 ++ " = select <8 x i1> " ++ t 1 ++ ", " ++ v8 ++ " splat (i64 63), " ++ v8 ++ " " ++ y,
                     "  " ++ out ++ " = ashr " ++ v8 ++ " " ++ x ++ ", " ++ t 2
                   ]
            _ -> lanes
      where
        roundTo c instr =
          let sk = show k
              t n = "%t" ++ sk ++ "_" ++ show (n :: Int)
              x = vopnd (head os)
           in [ "  " ++ t 0 ++ " = bitcast " ++ v8 ++ " " ++ x ++ " to " ++ d8,
                "  " ++ t 1 ++ " = call " ++ v8 ++ " @llvm.fptosi.sat.v8i64.v8f64(" ++ d8 ++ " " ++ t 0 ++ ")",
                "  " ++ t 2 ++ " = sitofp " ++ v8 ++ " " ++ t 1 ++ " to " ++ d8,
                "  " ++ t 3 ++ " = fsub " ++ d8 ++ " " ++ t 0 ++ ", " ++ t 2,
                "  " ++ t 4 ++ " = fcmp " ++ c ++ " " ++ d8 ++ " " ++ t 3 ++ ", zeroinitializer",
                "  " ++ t 5 ++ " = " ++ instr ++ " " ++ v8 ++ " " ++ t 1 ++ ", splat (i64 1)",
                "  %s" ++ sk ++ " = select <8 x i1> " ++ t 4 ++ ", " ++ v8 ++ " " ++ t 5 ++ ", " ++ v8 ++ " " ++ t 1
              ]
    -- one element (scalar) or eight (vector) from the values vs: ends in
    -- block <pfx>ok with the value %<pfx>v; to failL if a step would fail
    element pfx vs failL = call1 pfx ("i64", "_body") vs failL
    velement pfx vs failL = call1 pfx (v8, "_vbody") vs failL
    call1 pfx (ty, suffix) vs failL =
      [ "  %" ++ pfx ++ "r = call { " ++ ty ++ ", i1 } @" ++ sym ++ suffix ++ "(" ++ intercalate ", " [ty ++ " " ++ v | v <- take arity (vs ++ repeat (if ty == "i64" then "0" else "zeroinitializer"))] ++ ", ptr %k)",
        "  %" ++ pfx ++ "f = extractvalue { " ++ ty ++ ", i1 } %" ++ pfx ++ "r, 1",
        "  br i1 %" ++ pfx ++ "f, label %" ++ failL ++ ", label %" ++ pfx ++ "ok",
        pfx ++ "ok:",
        "  %" ++ pfx ++ "v = extractvalue { " ++ ty ++ ", i1 } %" ++ pfx ++ "r, 0"
      ]
    -- the arguments' elements (ty: i64 or the vector) at index ix: %<pfx>a<j>
    loads ty nargs pfx ix =
      concat
        [ [ "  %" ++ pfx ++ "a" ++ sj ++ "i = add i64 %o" ++ sj ++ ", " ++ ix,
            "  %" ++ pfx ++ "a" ++ sj ++ "p = getelementptr i64, ptr %p" ++ sj ++ ", i64 %" ++ pfx ++ "a" ++ sj ++ "i",
            "  %" ++ pfx ++ "a" ++ sj ++ " = load " ++ ty ++ ", ptr %" ++ pfx ++ "a" ++ sj ++ "p, align 8"
          ]
        | j <- [0 .. nargs - 1],
          let sj = show j
        ]
    vals nargs pfx = ["%" ++ pfx ++ "a" ++ show j | j <- [0 .. nargs - 1]]
    -- stores eight elements at p: on arm64 as four stores of two, in
    -- order, which the backend pairs (stp) without the instruction
    -- scheduler the JIT turns off (jit_llvm.c); one store of eight came out
    -- as one pair and two single stores out of order, a third slower
    vstore r p
      | arch == "aarch64" =
          concat
            [ [ "  " ++ r ++ "h" ++ show j ++ " = shufflevector " ++ v8 ++ " " ++ r ++ ", " ++ v8 ++ " poison, <2 x i32> <i32 " ++ show (2 * j) ++ ", i32 " ++ show (2 * j + 1) ++ ">",
                "  " ++ r ++ "q" ++ show j ++ " = getelementptr i64, ptr " ++ p ++ ", i64 " ++ show (2 * j),
                "  store <2 x i64> " ++ r ++ "h" ++ show j ++ ", ptr " ++ r ++ "q" ++ show j ++ ", align 8"
              ]
            | j <- [0 .. 3 :: Int]
            ]
      | otherwise = ["  store " ++ v8 ++ " " ++ r ++ ", ptr " ++ p ++ ", align 8"]
    -- sets bit pos of the destination to v (0 or 1)
    setBit pfx pos v =
      [ "  %" ++ pfx ++ "wi = lshr i64 " ++ pos ++ ", 6",
        "  %" ++ pfx ++ "bi = and i64 " ++ pos ++ ", 63",
        "  %" ++ pfx ++ "wp = getelementptr i64, ptr %d, i64 %" ++ pfx ++ "wi",
        "  %" ++ pfx ++ "old = load i64, ptr %" ++ pfx ++ "wp",
        "  %" ++ pfx ++ "m = shl i64 1, %" ++ pfx ++ "bi",
        "  %" ++ pfx ++ "nm = xor i64 %" ++ pfx ++ "m, -1",
        "  %" ++ pfx ++ "cl = and i64 %" ++ pfx ++ "old, %" ++ pfx ++ "nm",
        "  %" ++ pfx ++ "vb = shl i64 " ++ v ++ ", %" ++ pfx ++ "bi",
        "  %" ++ pfx ++ "new = or i64 %" ++ pfx ++ "cl, %" ++ pfx ++ "vb",
        "  store i64 %" ++ pfx ++ "new, ptr %" ++ pfx ++ "wp"
      ]
    main = \case
      Elementwise nargs ->
        [ "define i64 @" ++ sym ++ "(ptr %dst, i64 %doff, ptr %a0, i64 %o0, ptr %a1, i64 %o1, ptr %a2, i64 %o2, ptr noalias readonly %k, i64 %n) {",
          "entry:",
          "  %d = getelementptr i8, ptr %dst, i64 8"
        ]
          ++ ["  %p" ++ show j ++ " = getelementptr i8, ptr %a" ++ show j ++ ", i64 8" | j <- [0 .. nargs - 1]]
          ++ (if rty == TBits then bitsLoop nargs else wordLoop nargs)
          ++ ["}"]
      Convolve -> convolveLoop
    -- words: eight at a time, then one at a time; a failure returns the
    -- start of its eight, before which everything is written
    wordLoop nargs =
      [ "  %nv = and i64 %n, -8",
        "  br label %vloop",
        "vloop:",
        "  %i = phi i64 [ 0, %entry ], [ %i8, %vok ]",
        "  %vend = icmp sge i64 %i, %nv",
        "  br i1 %vend, label %stail, label %vbody",
        "vbody:"
      ]
        ++ loads v8 nargs "v" "%i"
        ++ velement "v" (vals nargs "v") "vfail"
        ++ [ "  %vdi = add i64 %doff, %i",
             "  %vdp = getelementptr i64, ptr %d, i64 %vdi"
           ]
        ++ vstore "%vv" "%vdp"
        ++ [ "  %i8 = add i64 %i, 8",
             "  br label %vloop",
             "stail:",
             "  %si = phi i64 [ %i, %vloop ], [ %si1, %eok ]",
             "  %send = icmp sge i64 %si, %n",
             "  br i1 %send, label %done, label %sbody",
             "sbody:"
           ]
        ++ loads "i64" nargs "e" "%si"
        ++ element "e" (vals nargs "e") "sfail"
        ++ [ "  %di = add i64 %doff, %si",
             "  %dp = getelementptr i64, ptr %d, i64 %di",
             "  store i64 %ev, ptr %dp",
             "  %si1 = add i64 %si, 1",
             "  br label %stail",
             "vfail:",
             "  ret i64 %i",
             "sfail:",
             "  ret i64 %si",
             "done:",
             "  ret i64 %n"
           ]
    -- Bits: bit by bit up to a byte boundary of the destination, then
    -- eight elements to a byte, then bit by bit (Bits are words, and the
    -- hosts little-endian, so byte b holds bits 8b to 8b + 7)
    bitsLoop nargs =
      [ "  br label %head",
        "head:",
        "  %ih = phi i64 [ 0, %entry ], [ %ih1, %hok ]",
        "  %hend = icmp sge i64 %ih, %n",
        "  br i1 %hend, label %done, label %head2",
        "head2:",
        "  %hpos = add i64 %doff, %ih",
        "  %hal = and i64 %hpos, 7",
        "  %haligned = icmp eq i64 %hal, 0",
        "  br i1 %haligned, label %vloop, label %headb",
        "headb:"
      ]
        ++ loads "i64" nargs "h" "%ih"
        ++ element "h" (vals nargs "h") "failh"
        ++ setBit "h" "%hpos" "%hv"
        ++ [ "  %ih1 = add i64 %ih, 1",
             "  br label %head",
             "vloop:",
             "  %i = phi i64 [ %ih, %head2 ], [ %i8, %vok ]",
             "  %i8e = add i64 %i, 8",
             "  %vfits = icmp sle i64 %i8e, %n",
             "  br i1 %vfits, label %vbody, label %tail",
             "vbody:"
           ]
        ++ loads v8 nargs "v" "%i"
        ++ velement "v" (vals nargs "v") "failv"
        ++ [ "  %vb = trunc " ++ v8 ++ " %vv to <8 x i1>",
             "  %vbyte = bitcast <8 x i1> %vb to i8",
             "  %vpos = add i64 %doff, %i",
             "  %vbi = lshr i64 %vpos, 3",
             "  %vbp = getelementptr i8, ptr %d, i64 %vbi",
             "  store i8 %vbyte, ptr %vbp",
             "  %i8 = add i64 %i, 8",
             "  br label %vloop",
             "tail:",
             "  %it = phi i64 [ %i, %vloop ], [ %it1, %tok ]",
             "  %tend = icmp sge i64 %it, %n",
             "  br i1 %tend, label %done, label %tailb",
             "tailb:",
             "  %tpos = add i64 %doff, %it"
           ]
        ++ loads "i64" nargs "t" "%it"
        ++ element "t" (vals nargs "t") "failt"
        ++ setBit "t" "%tpos" "%tv"
        ++ [ "  %it1 = add i64 %it, 1",
             "  br label %tail",
             "failh:",
             "  ret i64 %ih",
             "failv:",
             "  ret i64 %i",
             "failt:",
             "  ret i64 %it",
             "done:",
             "  ret i64 %n"
           ]
    -- convolve: a block of accumulators at a time, each tap a pass over the
    -- block, eight at a time then one at a time; the block is written to
    -- the destination once every tap is done, and a failure returns the
    -- block's start
    -- each output's accumulator stays in a register across the taps
    -- (eight outputs at once, then one at a time); it returns how many
    -- outputs it wrote: all, or where a step would fail
    convolveLoop =
      [ "define i64 @" ++ sym ++ "(ptr %dst, i64 %doff, ptr %kern, i64 %ko, i64 %kl, ptr %x, i64 %xo, ptr noalias readonly %k, i64 %z, i64 %n) {",
        "entry:",
        "  %d = getelementptr i8, ptr %dst, i64 8",
        "  %kp = getelementptr i8, ptr %kern, i64 8",
        "  %xp = getelementptr i8, ptr %x, i64 8",
        "  %zi = insertelement " ++ v8 ++ " poison, i64 %z, i64 0",
        "  %zv = shufflevector " ++ v8 ++ " %zi, " ++ v8 ++ " poison, <8 x i32> zeroinitializer",
        "  %nv = and i64 %n, -8",
        "  br label %vel",
        "vel:",
        "  %e = phi i64 [ 0, %entry ], [ %e8, %vout ]",
        "  %vend = icmp sge i64 %e, %nv",
        "  br i1 %vend, label %sel, label %vtap",
        "vtap:",
        "  %t = phi i64 [ 0, %vel ], [ %t1, %qok ]",
        "  %qav = phi " ++ v8 ++ " [ %zv, %vel ], [ %qv, %qok ]",
        "  %tend = icmp sge i64 %t, %kl",
        "  br i1 %tend, label %vout, label %vtapb",
        "vtapb:",
        "  %kti = add i64 %ko, %t",
        "  %ktp = getelementptr i64, ptr %kp, i64 %kti",
        "  %kt = load i64, ptr %ktp",
        "  %kti8 = insertelement " ++ v8 ++ " poison, i64 %kt, i64 0",
        "  %ktv = shufflevector " ++ v8 ++ " %kti8, " ++ v8 ++ " poison, <8 x i32> zeroinitializer",
        "  %qx0 = add i64 %xo, %e",
        "  %qxi = add i64 %qx0, %t",
        "  %qxp = getelementptr i64, ptr %xp, i64 %qxi",
        "  %qxv = load " ++ v8 ++ ", ptr %qxp, align 8"
      ]
        ++ velement "q" ["%qav", "%ktv", "%qxv"] "vfail"
        ++ [ "  %t1 = add i64 %t, 1",
             "  br label %vtap",
             "vout:",
             "  %vdi = add i64 %doff, %e",
             "  %vdp = getelementptr i64, ptr %d, i64 %vdi"
           ]
        ++ vstore "%qav" "%vdp"
        ++ [ "  %e8 = add i64 %e, 8",
             "  br label %vel",
             "sel:",
             "  %es = phi i64 [ %e, %vel ], [ %es1, %sout ]",
             "  %sdone = icmp sge i64 %es, %n",
             "  br i1 %sdone, label %done, label %stap",
             "stap:",
             "  %st = phi i64 [ 0, %sel ], [ %st1, %cok ]",
             "  %av = phi i64 [ %z, %sel ], [ %cv, %cok ]",
             "  %stend = icmp sge i64 %st, %kl",
             "  br i1 %stend, label %sout, label %stapb",
             "stapb:",
             "  %ski = add i64 %ko, %st",
             "  %skp = getelementptr i64, ptr %kp, i64 %ski",
             "  %sk = load i64, ptr %skp",
             "  %sx0 = add i64 %xo, %es",
             "  %sxi = add i64 %sx0, %st",
             "  %sxq = getelementptr i64, ptr %xp, i64 %sxi",
             "  %xv = load i64, ptr %sxq"
           ]
        ++ element "c" ["%av", "%sk", "%xv"] "sfail"
        ++ [ "  %st1 = add i64 %st, 1",
             "  br label %stap",
             "sout:",
             "  %sdi = add i64 %doff, %es",
             "  %sdp = getelementptr i64, ptr %d, i64 %sdi",
             "  store i64 %av, ptr %sdp",
             "  %es1 = add i64 %es, 1",
             "  br label %sel",
             "vfail:",
             "  ret i64 %e",
             "sfail:",
             "  ret i64 %es",
             "done:",
             "  ret i64 %n",
             "}"
           ]

type ElemLoop =
  MutableByteArray# RealWorld ->
  Int64 ->
  MutableByteArray# RealWorld ->
  Int64 ->
  MutableByteArray# RealWorld ->
  Int64 ->
  MutableByteArray# RealWorld ->
  Int64 ->
  Ptr Word64 ->
  Int64 ->
  IO Int64

foreign import ccall unsafe "dynamic" callElemLoop :: FunPtr ElemLoop -> ElemLoop

type ConvLoop =
  MutableByteArray# RealWorld ->
  Int64 ->
  MutableByteArray# RealWorld ->
  Int64 ->
  Int64 ->
  MutableByteArray# RealWorld ->
  Int64 ->
  Ptr Word64 ->
  Word64 ->
  Int64 ->
  IO Int64

foreign import ccall unsafe "dynamic" callConvLoop :: FunPtr ConvLoop -> ConvLoop

-- | The fused loop of a plan for a shape, if the JIT has it (asking for
-- it otherwise), with the plan's numbers.
loopFor :: Shape -> Plan -> IO (Maybe (FunPtr (), [Word64]))
loopFor shape p
  | not (fusable p) = pure Nothing
  | otherwise = do
      let (np, ws) = numbered p
      fmap (,ws) <$> fusedLoop (shapeTag shape : encode np) (loopIR shape np)

-- | 'loopFor' for a lambda's plan: the same loop, by the same key, from
-- what is worked out once for the lambda's code.
loopForInfo :: Shape -> PlanInfo -> IO (Maybe (FunPtr (), [Word64]))
loopForInfo shape info
  | not (piFusable info) = pure Nothing
  | otherwise =
      fmap (,piNums info) <$> fusedLoop (shapeTag shape : drop 1 (piKey info)) (loopIR shape (piPlan info))

-- | An elementwise operation over @n@ elements of the given slices: the
-- fused loop when there is one, else the blocks.
runElementwise :: Plan -> [(MPrimArr, Int)] -> MPrimArr -> Int -> Int -> IO Int
runElementwise p ins dst@(MPrimArr dm) d n =
  loopFor (Elementwise (length ins)) p >>= \case
    Nothing -> runPlan p [AVec a o | (a, o) <- ins] dst d n
    Just (f, ws) -> withArray (ws ++ [0]) $ \kp ->
      case take 3 ([(m, o) | (MPrimArr m, o) <- ins] ++ repeat (dm, 0)) of
        [(MutableByteArray a0, o0), (MutableByteArray a1, o1), (MutableByteArray a2, o2)]
          | MutableByteArray dd <- dm ->
              fromIntegral <$> callElemLoop (castFunPtr f) dd (i64 d) a0 (i64 o0) a1 (i64 o1) a2 (i64 o2) kp (i64 n)
        _ -> runPlan p [AVec a o | (a, o) <- ins] dst d n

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
    Just p -> runElementwise p [(src, s)] dst d n
    Nothing -> pure 0

-- | convolve by a plan of three arguments (the accumulator, a tap, an
-- input) from z: the fused loop when the JIT has it, else the taps as
-- passes over blocks of outputs. How many outputs were written.
convolveWith :: Plan -> Word64 -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> MPrimArr -> Int -> Int -> IO Int
convolveWith p zu dst d kern ko kl x xo n =
  loopFor Convolve p >>= \case
    Just (f, ws)
      | MPrimArr (MutableByteArray dd) <- dst,
        MPrimArr (MutableByteArray kk) <- kern,
        MPrimArr (MutableByteArray xx) <- x ->
          withArray (ws ++ [0]) $ \kp ->
            fromIntegral <$> callConvLoop (castFunPtr f) dd (i64 d) kk (i64 ko) (i64 kl) xx (i64 xo) kp (fromIntegral zu) (i64 n)
    _ -> convolveBlocks
  where
    convolveBlocks = withArray (encode p) $ \prog -> do
      let Plan ss _ _ = p
      sc <- c_plan_scratch (fromIntegral (length ss))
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
                  then copyWords dst (d + i) acc 0 m >> outer (i + m)
                  else pure i
          tapsLoop _ _ [] = pure True
          tapsLoop xp m (k : ks) = do
            r <- runEncoded prog sc [AVec acc 0, AScalar k, AVec x xp] acc 0 m
            if r == m then tapsLoop (xp + 1) m ks else pure False
      r <- outer 0
      r <$ c_plan_scratch_free sc

-- | 'convolveWith' for one plan, run many times (a walk's blocks): the
-- fused loop looked up, or the plan encoded with its scratch, once; and
-- what gives the scratch back.
convolveRunner :: Lam -> IO (Word64 -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> MPrimArr -> Int -> Int -> IO Int, IO ())
convolveRunner (Lam p@(Plan ss _ _) _ _ info) =
  loopForInfo Convolve info >>= \case
    Just (f, ws) -> do
      kfp <- mallocForeignPtrArray (length ws + 1)
      withForeignPtr kfp \q -> pokeArray q (ws ++ [0])
      let run zu (MPrimArr (MutableByteArray dd)) d (MPrimArr (MutableByteArray kk)) ko kl (MPrimArr (MutableByteArray xx)) xo n =
            withForeignPtr kfp \kp ->
              fromIntegral <$> callConvLoop (castFunPtr f) dd (i64 d) kk (i64 ko) (i64 kl) xx (i64 xo) kp (fromIntegral zu) (i64 n)
      pure (run, pure ())
    Nothing -> do
      prog <- encodeProg p
      let k = length ss
      sc <- takeScratch k
      acc <- P.new Nats blockSize
      let run zu dst d kern ko kl x xo n = withForeignPtr prog \pp -> withForeignPtr sc \scp -> do
            taps <- mapM (\t -> P.readWord kern (ko + t)) [0 .. kl - 1]
            let outer i
                  | i >= n = pure n
                  | otherwise = do
                      let m = min blockSize (n - i)
                      fillU64 acc 0 zu m
                      ok <- tapsLoop (xo + i) m taps
                      if ok
                        then copyWords dst (d + i) acc 0 m >> outer (i + m)
                        else pure i
                tapsLoop _ _ [] = pure True
                tapsLoop xp m (t : ts) = do
                  r <- runEncoded pp scp [AVec acc 0, AScalar t, AVec x xp] acc 0 m
                  if r == m then tapsLoop (xp + 1) m ts else pure False
            outer 0
      pure (run, putScratch k sc)

copyWords :: MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO ()
copyWords (MPrimArr (MutableByteArray d)) o (MPrimArr (MutableByteArray a)) ao n = map_copy d (i64 o) a (i64 ao) (i64 n)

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
      done <- runElementwise pl [(src, s)] mask 0 n
      if done < n
        then pure Nothing
        else Just <$> compressWords dst d mask 0 src s n
    Nothing -> pure Nothing
