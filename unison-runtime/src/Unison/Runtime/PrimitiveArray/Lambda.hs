{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnliftedFFITypes #-}
{-# LANGUAGE ViewPatterns #-}

-- | Compiled lambdas (the PrimitiveArray README): a function given to
-- a numeric array operation whose body is a straight line of numeric
-- builtins runs as passes over blocks, each pass a builtin's kernel (in C,
-- cbits/numeric/plan.c), or under the JIT as one fused loop over the
-- elements (Unison.Runtime.PrimitiveArray.Fused, "Fused loops" below).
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
module Unison.Runtime.PrimitiveArray.Lambda
  ( Plan,
    plan,
    lambdaScatterWith,
    planScatterWith,
    nativeHalf,
    -- for loops (Unison.Runtime.Loop.IR)
    Arg (..),
    planBits,
    planFails,
    Encoded (..),
    Lam (..),
    PlanInfo (..),
    planInfo,
    lambda,
    ArgShape (..),
    WTy (..),
    VShape (..),
    eraseV,
    joinV,
    unifyV,
    sumLayout,
    fieldSlots,
    fieldKeys,
    sumKeys,
    lambdaTypedR,
    normal,
    normalizer,
    Cap (..),
    capOf,
    capLeaves,
    resultShape,
    shapeWidth,
    lamPassthrough,
    lamReindex,
    lamReads,
    lamConstant,
    lamWord,
    lamGives,
    lamBranchWhere,
    capturedCount,
    lamConst,
    lamConstPart,
    planFit,
    lamSum2Parts,
    lamAffine,
    lamNatAdd,
    lamNatDrop,
    lamArgument,
    lamOrderless,
    planGivesFloat,
    planUsesFloat,
    Affine (..),
    lamAddConstParts,
    encodeLam,
    planIR,
    numbered,
    fusable,
    encode,
    freeEncoded,
    runEncoded,
    kernelsOn,
  )
where

import Control.Monad (foldM, zipWithM)
import Data.Foldable qualified as Foldable
import Data.Functor ((<&>))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.IntMap.Strict qualified as IM
import Data.List (intercalate, mapAccumL)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Primitive.ByteArray (MutableByteArray (..))
import Data.Primitive.PrimArray (primArrayToList)
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import Debug.Trace (trace)
import Foreign.C.String (CString, peekCString)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrArray, newForeignPtr, touchForeignPtr, withForeignPtr)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Marshal.Array (pokeArray, withArray)
import Foreign.Ptr (FunPtr, Ptr, castFunPtr, castFunPtrToPtr, nullFunPtr, nullPtr, ptrToIntPtr)
import GHC.Exts (MutableArray#, MutableByteArray#, RealWorld)
import GHC.Float (castDoubleToWord64)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafeDupablePerformIO, unsafePerformIO)
import System.Info (arch)
import Unison.Runtime.Foreign.Function.Type (ForeignFunc (Float_mulAdd, Float_round16, Float_round32))
import Unison.Runtime.MCode
  ( Args (..),
    Arm (..),
    CombIx,
    GBranch (..),
    GComb (CachedVal, Comb),
    GCombInfo (..),
    GInstr (..),
    GSection (..),
    MLit (..),
    Prim1 (..),
    Prim2 (..),
    RComb (..),
    RCombInfo,
  )
import Unison.Runtime.Optimizations (Optimization (Kernels), optimizationSetting)
import Unison.Runtime.PrimitiveArray (MPrimArr (..))
import Unison.Runtime.PrimitiveArray qualified as P
import Unison.Runtime.PrimitiveArray.Kernels
  ( BinForm (..),
    Binary (..),
    binary,
    comparisonKernels,
    p_kzip3_muladd_f64,
    p_not_bits,
    p_zip3_muladd_f64,
    scatterOp,
    scatterWithKernel,
    shift,
    unary,
  )
import Unison.Runtime.Stack (UnboxedTypeTag (..), Val (..), segToList, unboxedTypeTagFromInt, pattern BoxedVal, pattern DataC, pattern PAp, pattern PApV, pattern UnboxedTypeTag)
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
    stepsQ = Seq.fromList steps
    tyOf = \case
      OStep k | Just (Step op _) <- Seq.lookup k stepsQ -> opTy op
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
  ATN2 -> Just "Float.atan2"
  POWN -> Just "Nat.pow"
  POWI -> Just "Int.pow"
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
  VSum r cs -> ASum (map eraseV (sumLayout r cs))

-- | The fields of a sum by position: for each, the first constructor's
-- that has it.
sumLayout :: Word64 -> [(Word64, [VShape])] -> [VShape]
sumLayout r cs = [slotShape k | k <- sumKeys r cs]
  where
    slotShape k = case [f | (c, fs) <- cs, (k', f) <- zip (fieldKeys r c fs) fs, k' == k] of
      [] -> VTuple []
      f : more -> foldl (\x y -> fromMaybe x (joinV x y)) f more

-- | What a field is, as far as where it goes among a sum's fields: a word,
-- a tuple of these, or a sum of a type (whichever of its constructors).
data FieldKind = KWord | KTuple [FieldKind] | KSum !Word64
  deriving (Eq, Ord, Show)

kindOf :: VShape -> FieldKind
kindOf = \case
  VWord _ -> KWord
  VTuple vs -> KTuple (map kindOf vs)
  VSum r _ -> KSum r

-- | Where a field goes among its sum's fields (its slot): fields of one
-- kind share a slot from one constructor to the next, the first of a
-- constructor's fields of a kind with the first of another's, and so on;
-- fields of different kinds never do (a word with a tuple, as @Left Nat@
-- and @Right (Nat, Nat)@ would by position). @Loop.Step@'s: its state's
-- slot and its value's, whichever constructor has them, so that a
-- @Last@'s value lines up with an @Emit@'s and not with its state.
data SlotKey = SlotKey !Int FieldKind !Int
  deriving (Eq, Ord, Show)

fieldKeys :: Word64 -> Word64 -> [VShape] -> [SlotKey]
fieldKeys r c fs
  | r == TT.loopStepTypeNumber = [SlotKey role KWord 0 | (role, _) <- zip (if c == TT.loopStepLastId then [2] else [1, 2]) fs]
  | otherwise = snd (mapAccumL key Map.empty fs)
  where
    key seen f =
      let k = kindOf f
          n = Map.findWithDefault 0 k seen
       in (Map.insert k (n + 1) seen, SlotKey 0 k n)

-- | A sum's slots, in order: its constructors' keys (both of
-- @Loop.Step@'s, whichever constructors it has).
sumKeys :: Word64 -> [(Word64, [VShape])] -> [SlotKey]
sumKeys r cs
  | r == TT.loopStepTypeNumber = [SlotKey 1 KWord 0, SlotKey 2 KWord 0]
  | otherwise = Set.toAscList (Set.fromList (concat [fieldKeys r c fs | (c, fs) <- cs]))

-- | Where each of a constructor's fields goes among its sum's fields: its
-- slots' places in the sum's layout.
fieldSlots :: Word64 -> [(Word64, [VShape])] -> Word64 -> [Int]
fieldSlots r cs c = case lookup c cs of
  Just fs ->
    let places = Map.fromList (zip (sumKeys r cs) [0 ..])
     in [Map.findWithDefault 0 k places | k <- fieldKeys r c fs]
  Nothing -> []

-- | A constructor's fields (and their shapes) at their slots: a hole where
-- it has none.
placeSlots :: Word64 -> Word64 -> [VShape] -> [SO] -> [SO]
placeSlots r c vs fs =
  let m = Map.fromList (zip (fieldKeys r c vs) fs)
   in [Map.findWithDefault SH k m | k <- sumKeys r [(c, vs)]]

-- | A sum's fields, laid out for one set of constructors, laid out for
-- another (with more of them): each by its slot's key, a hole where there
-- is none.
reslot :: Word64 -> [(Word64, [VShape])] -> [(Word64, [VShape])] -> [SO] -> [SO]
reslot r from to fs =
  let m = Map.fromList (zip (sumKeys r from) fs)
   in [Map.findWithDefault SH k m | k <- sumKeys r to]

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

-- | What 'normal' does: set by the runtime to its partial evaluator
-- (Unison.Runtime.Machine.loopFunction), which this module can't name.
-- Until it is set a function is its own normal form.
-- It gives Nothing for a function to be read as it is.
normalizer :: IORef (Val -> IO (Maybe Val))
normalizer = unsafePerformIO (newIORef (\_ -> pure Nothing))
{-# NOINLINE normalizer #-}

-- | What 'normal' made of each function before: by the function's code and
-- the shapes of what it captured ('capKey'), the code made for those (or
-- Nothing: the function as it is).
normals :: IORef (Map.Map (CombIx, [CapKey]) (Maybe (CombIx, RCombInfo Val)))
normals = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE normals #-}

-- | A captured value's shape: 'Cap' without the leaves' values.
data CapKey = KNum | KFn CombIx [CapKey] | KData Word64 [CapKey] | KOther
  deriving (Eq, Ord)

capKey :: Cap -> CapKey
capKey = \case
  CapNum _ -> KNum
  CapFn c cs -> KFn c (map capKey cs)
  CapData (TT.PackedTag t) cs -> KData t (map capKey cs)
  CapOther _ -> KOther

-- | A function given to a loop in the form the planner reads: the same
-- function, of code in which the calls of known functions are unfolded
-- and the program's constants are their values. The work is done once
-- for a function's code, by whoever lowers a graph (a graph's program is
-- kept by its shape, so not on each run).
--
-- What was made is kept here by the function's code and the shapes of
-- what it captured, so asking again is a lookup and a new closure.
normal :: Val -> IO Val
normal f = case f of
  Val _ (PAp cix (LamI {}) seg) -> do
    let caps = map capOf (segToList seg)
        key = (cix, map capKey caps)
        over = \case
          Just (c, comb) -> BoxedVal (PApV c comb (capLeaves caps))
          Nothing -> f
    Map.lookup key <$> readIORef normals >>= \case
      Just made -> pure (over made)
      Nothing -> do
        g <- readIORef normalizer
        made <-
          g f <&> \case
            Just (Val _ (PAp c comb _)) -> Just (c, comb)
            _ -> Nothing
        atomicModifyIORef' normals \m -> (Map.insert key made m, ())
        pure (over made)
  _ -> pure f

-- | A lambda whose arguments have the given shapes, as one plan for each
-- field of its result (one for a word; a tuple's fields otherwise), all
-- over the same arguments: the captured values, then each argument's
-- leaves. Cached by the code and the shapes. With the shape of the result.
lambdaTypedR :: [VShape] -> Val -> IO (Maybe (VShape, [Lam]))
lambdaTypedR shapes (Val _ (PAp cix (LamI arity _ sect _) seg))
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
    planShaped = planTyped shapes
lambdaTypedR _ _ = pure Nothing

-- | A value a function captured, as far as a loop looks into it: a number;
-- a closure of a function with what it captured; a constructor (a tuple, a
-- record) with its fields; or anything else. The numbers and the other
-- values are its /leaves/. A loop's function in the planner's form
-- ('normal') is a closure of the leaves of what the function captured, in
-- order, over code made for the rest: the codes and constructors.
data Cap = CapNum Val | CapFn CombIx [Cap] | CapData TT.PackedTag [Cap] | CapOther Val

capOf :: Val -> Cap
capOf v = case v of
  Val _ (UnboxedTypeTag _) -> CapNum v
  Val _ (PAp c (LamI {}) sg) -> CapFn c (map capOf (segToList sg))
  Val _ (DataC t fs) -> CapData t (map capOf fs)
  _ -> CapOther v

-- | The leaves of captured values, in order.
capLeaves :: [Cap] -> [Val]
capLeaves = concatMap \case
  CapNum v -> [v]
  CapFn _ cs -> capLeaves cs
  CapData _ cs -> capLeaves cs
  CapOther v -> [v]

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
          let lay = sumLayout r cs
              starts = scanl (+) 1 (map (shapeWidth . eraseV) lay)
           in SS r (OArg (head ks)) cs [argOp c (drop st ks) | (c, st) <- zip lay starts]
   in case bodyS (capOps ++ argOps) Seq.empty code >>= booleanResult of
        Just (acc, r)
          | Just v <- soV r ->
              let os = leaves r
               in Just (v, [pruned (Plan (Foldable.toList acc) o (tyIn acc o)) | o <- os])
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
          else Nothing
      fst <$> planTyped shapes capOps sect
  where
    caps = segToList seg
    isNum = \case
      Val _ (UnboxedTypeTag _) -> True
      _ -> False
resultShape _ _ = Nothing

-- | A result that is a Boolean built as a constructor (a literal, or a
-- choice of them) as a Boolean computed: whether its tag isn't false's.
booleanResult :: (Seq Step, SO) -> Maybe (Seq Step, SO)
booleanResult (acc, r) = case r of
  -- a Boolean held as a word, 0 or 1
  SW o (Just WBool) | tyIn acc o == TWord -> do
    ne <- prim2 NEQN
    Just (acc |> Step ne [o, OConst 0], SW (OStep (Seq.length acc)) (Just WBool))
  SS rt t _ _ | rt == TT.typeTag TT.trueTag -> do
    ne <- prim2 NEQN
    Just (acc |> Step ne [t, OConst (TT.maskTags TT.falseTag)], SW (OStep (Seq.length acc)) (Just WBool))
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
  (VSum _ cs, SS r t cs0 fs) -> SS r t cs (reslot r cs0 cs fs)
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
  SJ -> "_"
  SH -> "-"

-- | An operand during planning: a word, a tuple (its fields) or a sum.
--
-- A sum is its type's number, a word holding its constructor's number
-- (the tag), the constructors it can be, and its fields by position:
-- field j of every constructor shares the value at j (overlapped). Where
-- one constructor has a field that another doesn't, the value there means
-- nothing on the other's lanes, which only that constructor's arm reads.
-- (SH: a slot of a sum that the constructor it is has no field in)
data SO = SW Opnd (Maybe WTy) | SP [SO] | SS !Word64 Opnd [(Word64, [VShape])] [SO] | SJ | SH

leaves :: SO -> [Opnd]
leaves = \case
  SW o _ -> [o]
  SP fs -> concatMap leaves fs
  SS _ t _ fs -> t : concatMap leaves fs
  SJ -> [OArg (-1)]
  SH -> []

-- | The type of an operand: a step's is its operation's. (A step that
-- isn't there, which no operand made by these steps names, is a word.)
tyIn :: Seq Step -> Opnd -> Ty
tyIn steps = \case
  OStep k | Just (Step op _) <- Seq.lookup k steps -> opTy op
  _ -> TWord

-- | Whether generated code may use LLVM's @half@: where the machine has
-- instructions to convert a 16-bit float to and from a Float (arm64).
-- Elsewhere the conversion is the runtime's own, in C.
nativeHalf :: Bool
nativeHalf = arch == "aarch64"

-- | The most steps a plan is given: plan.c runs up to 1,024 (MAX_STEPS,
-- with a block of memory for each), and a few are added after this is
-- checked.
maxSteps :: Int
maxSteps = 1000

-- | 'body', with tuples: a @Pack@ of a pair or the unit builds one, a
-- match of one with its one arm takes it apart, and a match of a
-- Boolean with two arms that each give a result is a select of the two
-- (both computed). The steps so far are last first; gives them and the
-- result.
bodyS :: [SO] -> Seq Step -> GSection (RComb Val) -> Maybe (Seq Step, SO)
bodyS = bodyD 0 []

-- | The guard is where the code runs: the conditions (Booleans, each
-- true or false there) of the arms it is in. Every arm is computed on
-- every lane, so a checked step in one has its operand that can fail
-- replaced, on the lanes outside its guard, by one that can't (a divisor
-- of 1, a shift of 0): it fails only where the code would.
bodyD :: Int -> [(Opnd, Bool)] -> [SO] -> Seq Step -> GSection (RComb Val) -> Maybe (Seq Step, SO)
bodyD depth guard stk acc = \case
  Ins (Lit l) k -> lit l >>= \w -> go (SW (OConst w) (litTy l) : stk) acc k
  Ins (Prim1 NOTB i) k -> do
    -- (a Boolean built as a constructor, what a builtin's own @if@ gives:
    -- as a word)
    (accB, a0) <-
      atM i >>= \case
        SW o _ -> Just (acc, o)
        v@SS {}
          | boolish acc v ->
              boolWord acc v >>= \case
                (ac, SW o _) -> Just (ac, o)
                _ -> Nothing
        _ -> Nothing
    -- (a Boolean held as a word, 0 or 1: as a bit first)
    (acc1, a) <-
      if tyIn accB a0 == TBits
        then Just (accB, a0)
        else prim2 NEQN <&> \ne -> (accB |> Step ne [a0, OConst 0], OStep (Seq.length accB))
    pushAt acc1 WBool (Step OpNot [a]) k
  Ins (Prim1 p i) k -> do
    m <- prim1 p
    a <- atW i
    typed TWord [a]
    push (maybe WNat resultTy (prim1Name p)) (Step (Op1 m) [a]) k
  -- a cast (Nat.toInt, Float.toRepresentation, Char.toNat): the same
  -- word, of the type the code names
  Ins (Prim2 CAST i j) k -> do
    a <- atW i
    typed TWord [a]
    atM j >>= \case
      SW (OConst t) _ -> go (SW a (castTy (fromIntegral t)) : stk) acc k
      _ -> Nothing
  -- the comparisons of any two values, on two numbers of one type: what
  -- 'Unison.Runtime.Stack.compareVal' gives for them
  Ins (Prim2 p i j) k
    | p `elem` [EQLU, LESU, LEQU, CMPU] -> do
        a <- atM i
        b <- atM j
        (acc1, r, t) <- universal p a b
        go (SW r (Just t) : stk) acc1 k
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
  -- Float.round32 and Float.round16
  Ins (ForeignCall _ ff (VArg1 i)) k
    | Just name <- lookup ff [(Float_round32, "Float.round32"), (Float_round16, "Float.round16")] -> do
        (_, _, _, m) <- unary name
        a <- atW i
        typed TWord [a]
        push WFloat (Step (Op1 (castFunPtr m)) [a]) k
  -- a constructor as a wide variable (Unison.Runtime.Wide): its value,
  -- above slots for its fields that a plan doesn't read
  Ins (PackWide t _ args) k ->
    bodyD depth guard stk acc (Ins (Pack t args) (Yield (VArg1 0))) >>= \(acc', v) ->
      go (v : replicate (wideWidth - 1) SJ ++ stk) acc' k
  Ins (Pack t args) k
    | t == TT.pairTag || t == TT.unitTag -> do
        fs <- traverse at (argList args)
        go (SP fs : stk) acc k
    -- any other constructor: a sum, known to be this one (a Boolean
    -- field, a bit or a Boolean constructor: as a word, 0 or 1)
    | otherwise -> do
        fs0 <- traverse at (argList args)
        (acc', fs) <-
          foldM
            ( \(ac, out) f ->
                if bitField ac f
                  then (\(ac', w) -> (ac', out ++ [w])) <$> boolWord ac f
                  else Just (ac, out ++ [f])
            )
            (acc, [])
            fs0
        -- (whether each field is a value a field can hold, with the steps
        -- that made its words)
        let valueIn ac = \case
              SW o _ -> tyIn ac o == TWord
              SP gs -> all (valueIn ac) gs
              SS _ _ _ gs -> all (valueIn ac) gs
              SH -> True
              _ -> False
        vs <- if all (valueIn acc') fs then traverse soV fs else Nothing
        go (SS (TT.typeTag t) (OConst (TT.maskTags t)) [(TT.maskTags t, vs)] (placeSlots (TT.typeTag t) (TT.maskTags t) vs fs) : stk) acc' k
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
            else prim2 NEQN <&> \ne -> (acc |> Step ne [c0, OConst 0], OStep (Seq.length acc))
        (accT, rT) <- bodyD depth (guard ++ [(c, True)]) stk acc0 yes
        (accF, rF) <- bodyD depth (guard ++ [(c, False)]) stk accT no
        joinSel c rT rF accF
    -- a match of a sum: the arm of each constructor it can be, chosen
    -- by its tag
    | Just (SS r t cs fs) <- atM i,
      Just (def, arms) <- branchArms br -> do
        let ctags = map fst cs
            armOf c = [(n, code) | (u, Arm n code) <- arms, u == c]
            covered = [c | c <- ctags, not (null (armOf c))]
            -- an arm's fields, with its constructor's types
            fieldsOf u _ = zipWith retype (fromMaybe [] (lookup u cs)) [f | j <- fieldSlots r cs u, f : _ <- [drop j fs]]
            alts =
              [(Just u, fieldsOf u n, code) | (u, Arm n code) <- arms, u `elem` ctags]
                ++ [(Nothing, [], d) | Just d <- [def], length covered < length ctags]
        -- each arm binds the fields of its constructor, which it has
        if and [all (< length fs) (fieldSlots r cs u) && Just n == (length <$> lookup u cs) | (u, Arm n _) <- arms, u `elem` ctags]
          then choose t alts
          else Nothing
  -- a match of a number: each arm where it is that number, the default
  -- elsewhere
  NMatch _ i br
    | Just (SW x _) <- atM i,
      ty x == TWord,
      Just (Just def, arms) <- branchArms br ->
        choose x ([(Just u, [], code) | (u, Arm 0 code) <- arms] ++ [(Nothing, [], def)])
  -- a match of a word a primitive pushed: a Boolean's, or a number's
  Match i br
    | Just (SW x t) <- atM i ->
        if ty x == TBits || t == Just WBool
          then go stk acc (DMatch (Just Rf.booleanRef) i br)
          else go stk acc (NMatch Nothing i br)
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
  -- a constant of the program, worked out before: its value, a number
  Call _ _ (RComb (CachedVal _ v)) ZArgs
    | Val u (UnboxedTypeTag _) <- v -> Just (acc, SW (OConst (fromIntegral u)) (valTy v))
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
      [(c, False)] -> Just (ac |> Step OpNot [c], OStep (Seq.length ac))
      _ -> do
        andN <- prim2 ANDN
        ne <- prim2 NEQN
        let word ac' (c, pol) = (ac' |> Step OpSelect [c, OConst (if pol then 1 else 0), OConst (if pol then 0 else 1)], OStep (Seq.length ac'))
            (ac1, ws) = foldl (\(a', os) g -> let (a'', o) = word a' g in (a'', os ++ [o])) (ac, []) guard
        (ac2, w) <- case ws of
          w0 : rest -> Just (foldl (\(a', x) y -> (a' |> Step andN [x, y], OStep (Seq.length a'))) (ac1, w0) rest)
          [] -> Nothing
        Just (ac2 |> Step ne [w, OConst 0], OStep (Seq.length ac2))
    -- an operand where the guard holds, a safe one elsewhere
    safeOutside ac o safe = do
      (ac1, g) <- guardBit ac
      Just (ac1 |> Step OpSelect [g, o, OConst safe], OStep (Seq.length ac1))
    pushAt ac t st k = if Seq.length ac >= maxSteps then Nothing else go (SW (OStep (Seq.length ac)) (Just t) : stk) (ac |> st) k
    atM i = case drop i stk of
      SJ : _ -> Nothing
      o : _ | i >= 0 -> Just o
      _ -> Nothing
    at = atM
    atW i =
      atM i >>= \case
        SW o _ -> Just o
        _ -> Nothing
    push t st k = if Seq.length acc >= maxSteps then Nothing else go (SW (OStep (Seq.length acc)) (Just t) : stk) (acc |> st) k
    castTy :: Int -> Maybe WTy
    castTy t = case unboxedTypeTagFromInt t of
      NatTag -> Just WNat
      IntTag -> Just WInt
      FloatTag -> Just WFloat
      CharTag -> Just WChar
      _ -> Nothing
    -- Equality is of the words (a Float's bits: a NaN equals itself, and
    -- the two zeros differ). The order is a Nat's, an Int's or a Char's,
    -- and for Floats the order of 'Unison.Runtime.Stack.compareAsFloat',
    -- which is an Int's order of each word's key: the word, or for one
    -- that isn't positive, minus the word without its sign bit.
    universal p (SW a ta) (SW b tb)
      | all ((== TWord) . ty) [a, b] = case p of
          EQLU -> prim2 EQLN <&> \eq -> (acc |> Step eq [a, b], OStep (Seq.length acc), WBool)
          _ -> do
            t <- maybe tb Just ta
            (acc1, a', b', lt, le) <- case t of
              WNat -> (acc,a,b,,) <$> prim2 LESN <*> prim2 LEQN
              WChar -> (acc,a,b,,) <$> prim2 LESN <*> prim2 LEQN
              WInt -> (acc,a,b,,) <$> prim2 LESI <*> prim2 LEQI
              WFloat -> do
                (ac1, ka) <- floatKey acc a
                (ac2, kb) <- floatKey ac1 b
                (ac2,ka,kb,,) <$> prim2 LESI <*> prim2 LEQI
              WBool -> Nothing
            case p of
              LESU -> Just (acc1 |> Step lt [a', b'], OStep (Seq.length acc1), WBool)
              LEQU -> Just (acc1 |> Step le [a', b'], OStep (Seq.length acc1), WBool)
              -- compare: -1, 0 or 1
              _ -> do
                let n = Seq.length acc1
                Just
                  ( acc1
                      |> Step lt [a', b']
                      |> Step le [a', b']
                      |> Step OpSelect [OStep (n + 1), OConst 0, OConst 1]
                      |> Step OpSelect [OStep n, OConst (fromIntegral (-1 :: Int)), OStep (n + 2)],
                    OStep (n + 3),
                    WInt
                  )
    universal _ _ _ = Nothing
    floatKey ac x = do
      lt <- prim2 LESI
      andI <- prim2 ANDI
      sub <- prim2 SUBI
      let n = Seq.length ac
      Just
        ( ac
            |> Step lt [OConst 0, x]
            |> Step andI [x, OConst 0x7fffffffffffffff]
            |> Step sub [OConst 0, OStep (n + 1)]
            |> Step OpSelect [OStep n, x, OStep (n + 2)],
          OStep (n + 3)
        )
    litTy = \case
      MI _ -> Just WInt
      MD _ -> Just WFloat
      _ -> Just WNat
    ty = tyIn acc
    typed t os = if all ((== t) . ty) os then Just () else Nothing
    argList = \case
      ZArgs -> []
      VArg1 i -> [i]
      VArg2 i j -> [i, j]
      VArgN is -> primArrayToList is
      _ -> [-1]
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
                      Just u -> (ac |> Step eq [t, OConst u], cs ++ [Just (OStep (Seq.length ac))])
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
      if Seq.length accJ > maxSteps then Nothing else Just (accJ, r)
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
    -- (a slot one side's constructor has no field in: the other's)
    joinSel _ SH b acc' = Just (acc', b)
    joinSel _ a SH acc' = Just (acc', a)
    -- a select of each field of the two results
    joinSel c (SW a ta) (SW b tb) acc'
      | all ((== TWord) . tyIn acc') [a, b] =
          Just (acc' |> Step OpSelect [c, a, b], SW (OStep (Seq.length acc')) (joinTy ta tb))
    joinSel c (SP as) (SP bs) acc'
      | length as == length bs =
          foldM (\(ac, outs) (a, b) -> (\(ac', o) -> (ac', outs ++ [o])) <$> joinSel c a b ac) (acc', []) (zip as bs)
            <&> \(ac, outs) -> (ac, SP outs)
    joinSel c (SS r ta cs fa) (SS r' tb cs' fb) acc'
      | r == r' = do
          (ac1, t) <- case (ta, tb) of
            (OConst a, OConst b) | a == b -> Just (acc', SW ta (Just WNat))
            _ -> joinSel c (SW ta (Just WNat)) (SW tb (Just WNat)) acc'
          cons <- joinCons cs cs'
          -- (each side's fields at the slots of both's constructors)
          (ac2, fs) <-
            foldM
              (\(ac, outs) (a, b) -> (\(ac', o) -> (ac', outs ++ [o])) <$> joinSel c a b ac)
              (ac1, [])
              (zip (reslot r cs cons fa) (reslot r cs' cons fb))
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
    -- (a field that is a bit, or a Boolean constructor: not yet a word)
    bitField ac = \case
      SW o _ -> tyIn ac o == TBits
      f@SS {} -> boolish ac f
      _ -> False
    boolish ac = \case
      SW o t -> tyIn ac o == TBits || t == Just WBool
      SS rt _ _ _ -> rt == boolType
      _ -> False
    boolWord ac = \case
      SW o _
        | tyIn ac o == TBits ->
            Just (ac |> Step OpSelect [o, OConst 1, OConst 0], SW (OStep (Seq.length ac)) (Just WBool))
      w@(SW _ (Just WBool)) -> Just (ac, w)
      SS _ (OConst k) _ _ -> Just (ac, SW (OConst (if k == trueC then 1 else 0)) (Just WBool))
      SS _ t _ _ -> do
        eq <- prim2 EQLN
        let bit = OStep (Seq.length ac)
        Just (ac |> Step eq [t, OConst trueC] |> Step OpSelect [bit, OConst 1, OConst 0], SW (OStep (Seq.length ac + 1)) (Just WBool))
      _ -> Nothing

encodeProg :: Plan -> IO (ForeignPtr Int64)
encodeProg p = do
  let ws = encode p
  prog <- mallocForeignPtrArray (max 1 (length ws))
  withForeignPtr prog \q -> pokeArray q ws
  pure prog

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

-- | @c@, if the lambda gives @c@ whatever its argument.
lamConst :: Lam -> Maybe Word64
lamConst (Lam p _ ws _) = case p of
  Plan [] (OConst c) TWord -> Just c
  Plan [] (OArg i) TWord | w : _ <- drop i ws -> Just w
  _ -> Nothing

-- | If the lambda gives the same number whatever its arguments: a number
-- of its code, or which of its captured values.
lamConstPart :: Lam -> Maybe (Either Int Word64)
lamConstPart (Lam p _ ws _) = case p of
  Plan [] (OConst c) TWord -> Just (Right c)
  Plan [] (OArg i) TWord | i < length ws -> Just (Left i)
  _ -> Nothing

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
        OStep j -> Seq.lookup j done
        _ -> Nothing
      step done (Step (Op2 _ z _) [a, b]) | z == add = do
        (a1, a2, (ac, aj)) <- value done a
        (b1, b2, (bc, bj)) <- value done b
        Just (done |> (a1 + b1, a2 + b2, (ac + bc, aj ++ bj)))
      step _ _ = Nothing
  done <- foldM step Seq.empty ss
  (1, 1, c) <- value done r
  Just c
lamSum2Parts _ = Nothing

-- | Whether a plan's result is a Float's word, as far as its last
-- operation says: one on Floats.
planGivesFloat :: Plan -> Bool
planGivesFloat (Plan ss r _) = case r of
  OStep j | Step op _ : _ <- drop j ss -> let name = fst (stepOp op) in name == "fma" || drop (length name - 4) name == "_f64"
  _ -> False

-- | Whether any step of a plan works on Floats.
planUsesFloat :: Plan -> Bool
planUsesFloat (Plan ss _ _) = or [name == "fma" || drop (length name - 4) name == "_f64" | Step op _ <- ss, let name = fst (stepOp op)]

-- | The sum of two words, and the first less the second (0 if the second
-- is the greater), as lambdas: for a count the loops' IR keeps of its own
-- (where each segment of a flattened loop starts).
lamNatAdd, lamNatDrop :: IO (Maybe Lam)
lamNatAdd = lamBinary "Nat.+"
lamNatDrop = lamBinary "Nat.drop"

-- | For a lambda of two words that is one operation whose result is the
-- same bits however its arguments are ordered and grouped (a wrapping sum
-- or product, a bitwise and, or, xor): the operation's identity. The order
-- a @reduce@ or a @scan@ combines in can't be seen with one.
lamOrderless :: Lam -> Maybe Word64
lamOrderless (Lam p _ caps _) = case p of
  Plan [Step (Op2 _ z _) [OArg i, OArg j]] (OStep 0) TWord
    | null caps,
      (i, j) == (0, 1) || (i, j) == (1, 0) ->
        case [e | (name, e) <- [("Nat.+", 0), ("Nat.*", 1), ("Nat.and", maxBound), ("Nat.or", 0), ("Nat.xor", 0)], Just b <- [binary name], z == binZipP b] of
          e : _ -> Just e
          [] -> Nothing
  _ -> Nothing

-- | The lambda that gives one of its arguments (a word): for a total the
-- loops' IR makes of its own (the last of some values: a fold by the
-- function that gives its second argument).
lamArgument :: Int -> IO Lam
lamArgument j = do
  let p = Plan [] (OArg j) TWord
  prog <- encodeProg p
  pure (Lam p prog [] (planInfo p))

-- | A lambda that reads its arguments from other places: where the given
-- one reads argument i (its captured numbers first, then its arguments'
-- words), this one reads argument (at i). For a function applied to some
-- of the words of a larger value.
lamReindex :: (Int -> Int) -> Lam -> IO Lam
lamReindex at (Lam (Plan ss r t) _ caps _) = do
  let o = \case
        OArg i -> OArg (at i)
        x -> x
      p = Plan [Step op (map o os) | Step op os <- ss] (o r) t
  prog <- encodeProg p
  pure (Lam p prog caps (planInfo p))

-- | The number a lambda always gives, whatever its arguments, as far as
-- its plan shows: a constant, or a select of two that are the same.
lamConstant :: Lam -> Maybe Word64
lamConstant (Lam (Plan ss r _) _ _ _) = value r
  where
    steps = Seq.fromList ss
    value = \case
      OConst c -> Just c
      OStep j | Just (Step OpSelect [_, a, b]) <- Seq.lookup j steps -> do
        x <- value a
        y <- value b
        if x == y then Just x else Nothing
      _ -> Nothing

-- | The arguments a lambda's plan reads (its captured numbers first, then
-- its arguments' words).
lamReads :: Lam -> [Int]
lamReads (Lam (Plan ss r _) _ _ _) = [i | OArg i <- r : concat [os | Step _ os <- ss]]

-- | How many numbers a lambda in the planner's form ('normal') captured:
-- the arguments its plans take first.
capturedCount :: Val -> Int
capturedCount = \case
  Val _ (PAp _ (LamI {}) seg) -> length (segToList seg)
  _ -> 0

-- | A lambda that gives a Boolean, giving it as a word, 0 or 1: for an
-- accumulator, whose words a total keeps. Any other lambda as it is.
lamWord :: Lam -> IO Lam
lamWord lam@(Lam (Plan steps out t) _ caps _)
  | t == TBits = do
      let p = Plan (steps ++ [Step OpSelect [out, OConst 1, OConst 0]]) (OStep (length steps)) TWord
      prog <- encodeProg p
      pure (Lam p prog caps (planInfo p))
  | otherwise = pure lam

-- | Whether a lambda of words gives the given word, as a lambda of the same
-- arguments that gives that Boolean: of one whose result is an @if@
-- between two numbers (a tag of a sum, as a 'Loop.transduce' step's), its
-- condition, or that negated. Nothing for any other lambda.
lamGives :: Word64 -> Lam -> IO (Maybe Lam)
lamGives w (Lam (Plan steps out TWord) _ caps _)
  | OStep j <- out,
    j == length steps - 1,
    Step OpSelect [c@(OStep _), OConst a, OConst b] : _ <- drop j steps,
    (a == w) /= (b == w) = do
      let kept = take j steps
          p =
            if a == w
              then Plan kept c TBits
              else Plan (kept ++ [Step OpNot [c]]) (OStep j) TBits
      prog <- encodeProg p
      pure (Just (Lam p prog caps (planInfo p)))
lamGives _ _ = pure Nothing

-- | Of a lambda whose result is an @if@ on the same condition as another's
-- (of the same arguments), whose @if@ chooses between two numbers, one of
-- them the given word: the branch it takes where that one gives the word.
-- (A transduce's value where its tag is Emit: the lambda of the value,
-- read only there.) Nothing if the two conditions aren't worked out alike.
lamBranchWhere :: Lam -> Word64 -> Lam -> IO (Maybe Lam)
lamBranchWhere (Lam (Plan tsteps tout TWord) _ tcaps _) w (Lam (Plan vsteps vout TWord) _ caps _)
  | tcaps == caps,
    OStep jt <- tout,
    Step OpSelect [ct, OConst a, OConst b] : _ <- drop jt tsteps,
    (a == w) /= (b == w),
    OStep jv <- vout,
    jv == length vsteps - 1,
    Step OpSelect [cv, x, y] : _ <- drop jv vsteps,
    alike (20 :: Int) ct cv = do
      let pick = if a == w then x else y
          p = case pick of
            OStep _ -> Plan (take jv vsteps) pick TWord
            _ -> Plan [] pick TWord
      prog <- encodeProg p
      pure (Just (Lam p prog caps (planInfo p)))
  where
    tseq = Seq.fromList tsteps
    vseq = Seq.fromList vsteps
    -- (an operand of each worked out by the same steps)
    alike n o1 o2 = case (o1, o2) of
      (OArg i, OArg j) -> i == j
      (OConst c, OConst d) -> c == d
      (OStep i, OStep j)
        | n > 0,
          Just (Step op1 os1) <- Seq.lookup i tseq,
          Just (Step op2 os2) <- Seq.lookup j vseq ->
            sameOp op1 op2 && length os1 == length os2 && and (zipWith (alike (n - 1)) os1 os2)
      _ -> False
    sameOp o1 o2 = case (o1, o2) of
      (Op1 f, Op1 g) -> f == g
      (Op2 fa f1 f2, Op2 fb g1 g2) -> fa == fb && f1 == g1 && f2 == g2
      (OpShift f1 f2, OpShift g1 g2) -> f1 == g1 && f2 == g2
      (OpFma, OpFma) -> True
      (OpCmp a1 f1 f2, OpCmp b1 g1 g2) -> a1 == b1 && f1 == g1 && f2 == g2
      (OpNot, OpNot) -> True
      (OpSelect, OpSelect) -> True
      _ -> False
-- (a value that is an argument or a number, after steps that can't fail
-- and that nothing reads: the argument or number alone)
lamBranchWhere _ _ (Lam p@(Plan (_ : _) out TWord) _ caps _)
  | not (isStep out),
    not (planFails p) = do
      let p' = Plan [] out TWord
      prog <- encodeProg p'
      pure (Just (Lam p' prog caps (planInfo p')))
  where
    isStep = \case OStep _ -> True; _ -> False
lamBranchWhere _ _ _ = pure Nothing

lamBinary :: Text -> IO (Maybe Lam)
lamBinary name = case binary name of
  Nothing -> pure Nothing
  Just b -> do
    let p = Plan [Step (Op2 (binForm b) (binZipP b) (binKMapP b)) [OArg 0, OArg 1]] (OStep 0) TWord
    prog <- encodeProg p
    pure (Just (Lam p prog [] (planInfo p)))

-- | A number, or a lambda that gives one.
type Fixed = Either Word64 Lam

-- | What 'lamAffine' finds of a lambda of words, for one of its
-- arguments: the lambda gives the argument times 'affStep' plus
-- 'affBase', as words (so a step of -1 is the word of all ones), where
-- neither reads the argument (each a number, or a lambda of the other
-- arguments), provided each of 'affGuards' (a step and a base of the same
-- kind) stays at least 0 and below 2^62 for every value the argument
-- takes: they are the operands of the lambda's @Nat.drop@s and their
-- differences, which are then never below 0, so that dropping is
-- subtracting.
data Affine = Affine {affStep :: Fixed, affBase :: Fixed, affGuards :: [(Fixed, Fixed)]}

-- | Whether a lambda is affine in its argument of this index (the
-- captured values aside): made of that argument, numbers and the other
-- arguments by sums, differences, and products with something that
-- doesn't read it. Nothing if it isn't, or what is left can fail.
lamAffine :: Int -> Lam -> IO (Maybe Affine)
lamAffine at (Lam (Plan ss res TWord) _ ws _) = case go Seq.empty Seq.empty [] ss of
  Just (new, syms, guards) | Just (A k r) <- sym new syms res -> do
    fk <- fixed new k
    fr <- fixed new r
    gs <- mapM (\(gk, gr) -> (\x y -> (,) <$> x <*> y) <$> fixed new gk <*> fixed new gr) guards
    pure (Affine <$> fk <*> fr <*> sequence gs)
  _ -> pure Nothing
  where
    nc = length ws
    re i = if i > nc + at then i - 1 else i
    -- an operand as a value: fixed, or the argument times one fixed
    -- thing plus another (operands of the steps built so far)
    sym _ syms = \case
      OArg i
        | i == nc + at -> Just (A (OConst 1) (OConst 0))
        | otherwise -> Just (F (OArg (re i)))
      OConst c -> Just (F (OConst c))
      OStep j -> Seq.lookup j syms
    opOf' name = (\b -> Op2 (binForm b) (binZipP b) (binKMapP b)) <$> binary name
    -- an operation on fixed things: worked out if they are numbers, else a
    -- step
    emit new name x y = case (name, x, y) of
      (Plus, OConst a, OConst b) -> Just (new, OConst (a + b))
      (Minus, OConst a, OConst b) -> Just (new, OConst (a - b))
      (Times, OConst a, OConst b) -> Just (new, OConst (a * b))
      (Plus, OConst 0, _) -> Just (new, y)
      (Plus, _, OConst 0) -> Just (new, x)
      (Minus, _, OConst 0) -> Just (new, x)
      (Times, OConst 1, _) -> Just (new, y)
      (Times, _, OConst 1) -> Just (new, x)
      (Times, OConst 0, _) -> Just (new, OConst 0)
      (Times, _, OConst 0) -> Just (new, OConst 0)
      _ -> do
        op <- opOf' (case name of Plus -> "Nat.+"; Minus -> "Nat.sub"; Times -> "Nat.*")
        Just (new |> Step op [x, y], OStep (Seq.length new))
    go new syms guards = \case
      [] -> Just (new, syms, guards)
      Step op os : rest -> do
        vs <- traverse (sym new syms) os
        case vs of
          _ | all isF vs -> go (new |> Step op [o | F o <- vs]) (syms |> F (OStep (Seq.length new))) guards rest
          [x, y] -> case fst (stepOp op) of
            "add_u64" -> do
              (n1, k) <- emit new Plus (kOf x) (kOf y)
              (n2, r) <- emit n1 Plus (rOf x) (rOf y)
              go n2 (syms |> A k r) guards rest
            "sub_u64" -> do
              (n1, k) <- emit new Minus (kOf x) (kOf y)
              (n2, r) <- emit n1 Minus (rOf x) (rOf y)
              go n2 (syms |> A k r) guards rest
            "drop_u64" -> do
              (n1, k) <- emit new Minus (kOf x) (kOf y)
              (n2, r) <- emit n1 Minus (rOf x) (rOf y)
              go n2 (syms |> A k r) (guards ++ [(kOf x, rOf x), (kOf y, rOf y), (k, r)]) rest
            "mul_u64" | isF x || isF y -> do
              let (f, a) = if isF x then (rOf x, y) else (rOf y, x)
              (n1, k) <- emit new Times (kOf a) f
              (n2, r) <- emit n1 Times (rOf a) f
              go n2 (syms |> A k r) guards rest
            _ -> Nothing
          _ -> Nothing
    isF = \case
      F _ -> True
      A _ _ -> False
    kOf = \case
      F _ -> OConst 0
      A k _ -> k
    rOf = \case
      F o -> o
      A _ r -> r
    -- a fixed operand as a number, or as the lambda of the steps it needs
    fixed new = \case
      OConst c -> pure (Just (Left c))
      o -> do
        let need = reach o
            reach = \case
              OStep j -> j : concat [reach x | Just (Step _ xs) <- [Seq.lookup j new], x <- xs]
              _ -> []
            kept = [j | j <- [0 .. Seq.length new - 1], j `elem` need]
            ren = \case
              OStep j -> OStep (length (takeWhile (/= j) kept))
              x -> x
            p = Plan [Step op (map ren xs) | j <- kept, Just (Step op xs) <- [Seq.lookup j new]] (ren o) TWord
        if planFails p
          then pure Nothing
          else do
            prog <- encodeProg p
            pure (Just (Right (Lam p prog ws (planInfo p))))
lamAffine _ _ = pure Nothing

-- | A value in 'lamAffine': fixed, or the argument times the first plus
-- the second.
data Sym = F Opnd | A Opnd Opnd

data Arith = Plus | Minus | Times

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

-- * Fused loops

--
-- Under the JIT, a plan becomes one loop over the elements, each element
-- through every step (Unison.Runtime.PrimitiveArray.Fused): IR generated here,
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
            -- Float.round16 where the machine converts to and from 16-bit
            -- floats itself (arm64): its instructions, which a loop can
            -- do several at a time, in place of the conversion in C
            ("round16_f64", [a])
              | nativeHalf ->
                  [ "  %ha" ++ sk ++ " = bitcast i64 " ++ a ++ " to double",
                    "  %hb" ++ sk ++ " = fptrunc double %ha" ++ sk ++ " to half",
                    "  %hc" ++ sk ++ " = fpext half %hb" ++ sk ++ " to double",
                    "  %s" ++ sk ++ " = bitcast double %hc" ++ sk ++ " to i64"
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
          -- (an operation's operands: one, two or three of them; an operand
          -- an operation doesn't have isn't read)
          (x, y, z) = case xs ++ repeat "poison" of
            a : b : c : _ -> (a, b, c)
            _ -> ("poison", "poison", "poison")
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
            let ext l = ["  " ++ t (100 + 10 * l + j) ++ " = extractelement " ++ v8 ++ " " ++ xj ++ ", i64 " ++ show l | (j, xj) <- zip [0 ..] xs]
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
            "round32_f64" ->
              [ asD 0 x,
                "  " ++ t 1 ++ " = fptrunc " ++ d8 ++ " " ++ t 0 ++ " to <8 x float>",
                "  " ++ t 2 ++ " = fpext <8 x float> " ++ t 1 ++ " to " ++ d8,
                fromD (t 2)
              ]
            "round16_f64"
              | nativeHalf ->
                  [ asD 0 x,
                    "  " ++ t 1 ++ " = fptrunc " ++ d8 ++ " " ++ t 0 ++ " to <8 x half>",
                    "  " ++ t 2 ++ " = fpext <8 x half> " ++ t 1 ++ " to " ++ d8,
                    fromD (t 2)
                  ]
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

-- | Whether kernels are on (@UNISON_OPTIMIZATIONS=-kernels@ turns them off).
kernelsOn :: Bool
kernelsOn = optimizationSetting Kernels /= Just False
{-# NOINLINE kernelsOn #-}

-- * The operations

--
-- Each returns how many elements it wrote, 0 when the function is not a
-- recognized lambda; the generic loop does the rest.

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

-- | scatterWith f dst index values len for any f that plans to one word
-- with no step that can fail: each pair in order, the element at its
-- index becoming f of it and the pair's value, which is the words of the
-- given shape, one from each array at its offset (at most three). The
-- arrays' elements are of any width, and dst may be of Booleans. Nothing
-- if f isn't such a function; else whether every index is in dst's
-- bounds, and the scatter itself, to run once, later (the indices and the
-- values are read then).
planScatterWith :: Val -> MPrimArr -> (MPrimArr, Int) -> VShape -> [(MPrimArr, Int)] -> Int -> IO (Maybe (Bool, IO ()))
planScatterWith f0 dst@(MPrimArr (MutableByteArray d)) (MPrimArr (MutableByteArray ix), io) xsh xs n
  | not kernelsOn || null xs = pure Nothing
  | otherwise = do
      dk <- P.kind dst
      let dty = case dk of
            P.Floats -> WFloat
            P.Ints -> WInt
            P.Nats -> WNat
            P.Bits -> WBool
      f <- normal f0
      lambdaTypedR [VWord (Just dty), xsh] f >>= \case
        Just (VWord _, [lam])
          | not (planFails (lamPlan lam)),
            planBits (lamPlan lam) == (dk == P.Bits) -> do
              e <- encodeLam lam
              -- (a column for each word of the values, however many)
              P.ArrList cols <- P.arrList dst (map fst xs)
              let call check =
                    withArray (map (i64 . snd) xs) \offs ->
                      c_scatter_plan (encProg e) (encScratch e) (encCaps e) (i64 (encNCaps e)) d ix (i64 io) cols offs (i64 (length xs)) (i64 n) check
              inside <- call 1
              pure (Just (inside == 1, call 0 >> freeEncoded e))
        _ -> pure Nothing

foreign import ccall unsafe "unison_numeric_scatter_plan"
  c_scatter_plan ::
    Ptr Int64 ->
    Ptr () ->
    Ptr Word64 ->
    Int64 ->
    MutableByteArray# RealWorld ->
    MutableByteArray# RealWorld ->
    Int64 ->
    MutableArray# RealWorld (MutableByteArray# RealWorld) ->
    Ptr Int64 ->
    Int64 ->
    Int64 ->
    Int64 ->
    IO Int64

-- the builtin of a lambda @old x -> old op x@
scatterName :: Val -> Maybe Text
scatterName (Val _ (PAp _ (LamI 2 _ (Ins (Prim2 p 0 1) (Yield _)) _) _)) = prim2Name p
scatterName _ = Nothing
