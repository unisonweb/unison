{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | What the one IR of loops needs of values: a result of a walk, the
-- refusal that sends a graph to the generic path, and a value of numbers,
-- tuples and constructors as words and back.
module Unison.Runtime.Loop.IR.Values
  ( enabled,
    Result (..),
    Refused (..),
    refuse,
    boxV,
    boxable,
    valueV,
    wordsIn,
    Acc (..),
    accOf,
    packBits,
    copyInto,
    copyWords,
    storeWords,
  )
where

import Control.Exception (Exception, throwIO)
import Control.Monad (when)
import Data.Int (Int64)
import Data.Maybe (isJust)
import Data.Primitive.ByteArray (MutableByteArray (..))
import Data.Word (Word64)
import GHC.Exts (MutableByteArray#, RealWorld)
import GHC.Stack (HasCallStack, callStack, prettyCallStack)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import Unison.Runtime.PrimitiveArray (MPrimArr (..))
import Unison.Runtime.PrimitiveArray qualified as P
import Unison.Runtime.PrimitiveArray.Kernels (map_copy)
import Unison.Runtime.PrimitiveArray.Lambda
  ( ArgShape (..),
    VShape (..),
    WTy (..),
    eraseV,
    kernelsOn,
    resultShape,
    shapeWidth,
    sumLayout,
    unifyV,
  )
import Unison.Runtime.Stack
  ( Closure,
    UnboxedTypeTag (..),
    Val (..),
    charTypeTag,
    floatTypeTag,
    getBoxedVal,
    intTypeTag,
    natTypeTag,
    unitClosure,
    pattern BoolVal,
    pattern BoxedVal,
    pattern Data1,
    pattern Data2,
    pattern Data3,
    pattern Data4,
    pattern Data5,
    pattern Data6,
    pattern Enum,
    pattern UnboxedTypeTag,
  )
import Unison.Runtime.TypeTags qualified as TT

i64 :: Int -> Int64
i64 = fromIntegral

-- | Whether walks are tried (@UNISON_OPTIMIZATIONS=-kernels@ turns them
-- off, with the kernels, so that everything runs on the generic path).
enabled :: Bool
enabled = kernelsOn

-- | A result of a walk, for each result asked for, in order.
data Result
  = -- | a reduction or fold: the scalar's slot
    RScalar (Maybe Val)
  | -- | a write: the number of slots, and the write itself, to do after
    -- every node
    RWrite Word64 (IO ())
  | -- | a collect: the values, in the first so many words of an array,
    -- and what to read them in ('Unison.Runtime.Loop.IR.Eval.reading':
    -- the array can be another run's afterwards)
    RCollect MPrimArr Int (IO () -> IO Bool)
  | -- | a collect of Booleans: each a word, 0 or 1 ('packBits')
    RCollectBits MPrimArr Int (IO () -> IO Bool)
  | -- | a collectBoxed: the values
    RBoxed [Val]

data Refused = Refused
  deriving (Show)

instance Exception Refused

refuse :: (HasCallStack) => IO a
refuse = do
  when refuseTrace (hPutStrLn stderr ("loop: refused at " ++ prettyCallStack callStack))
  throwIO Refused

-- | With UNISON_LOOP_TRACE=where set, each refusal of a walk's compile
-- prints where it happened.
refuseTrace :: Bool
refuseTrace = unsafePerformIO ((== Just "where") <$> lookupEnv "UNISON_LOOP_TRACE")
{-# NOINLINE refuseTrace #-}

-- | The tag of a word of a type.
tyTag :: WTy -> Maybe Closure
tyTag = \case
  WNat -> Just natTypeTag
  WInt -> Just intTypeTag
  WFloat -> Just floatTypeTag
  WChar -> Just charTypeTag
  WBool -> Nothing

-- | The types of a shape's words, in order, where one type says it (a
-- sum's fields: not).
wordTys :: VShape -> [Maybe WTy]
wordTys = \case
  VWord t -> [t]
  VTuple vs -> concatMap wordTys vs
  v@(VSum {}) -> Just WNat : replicate (shapeWidth (eraseV v) - 1) Nothing

-- | A value from its words, by its typed shape, with the words left
-- over; Nothing where a word's type isn't known.
boxV :: VShape -> [Word64] -> Maybe (Val, [Word64])
boxV v ws = case (v, ws) of
  (VWord (Just t), w : rest) -> Just (wordVal t w, rest)
  (VWord Nothing, _) -> Nothing
  (VTuple [], _) -> Just (BoxedVal unitClosure, ws)
  (VTuple (c : cs), _) -> do
    (a, ws') <- boxV c ws
    (b, ws'') <- boxV (VTuple cs) ws'
    Just (BoxedVal (Data2 TT.pairTag a b), ws'')
  (VSum r cs, tag : rest) -> do
    let lay = sumLayout' cs
        widths = map (shapeWidth . eraseV) lay
        (here, after) = splitAt (sum widths) rest
        starts = scanl (+) 0 widths
    fs <- lookup tag cs
    vals <- sequence [fst <$> boxV f (drop st here) | (f, st) <- zip fs starts]
    let t = TT.packTags (toEnum (fromIntegral r)) (toEnum (fromIntegral tag))
    c <- case vals of
      [] -> Just (Enum t)
      [a] -> Just (Data1 t a)
      [a, b] -> Just (Data2 t a b)
      [a, b, c] -> Just (Data3 t a b c)
      [a, b, c, d] -> Just (Data4 t a b c d)
      [a, b, c, d, e] -> Just (Data5 t a b c d e)
      [a, b, c, d, e, g] -> Just (Data6 t a b c d e g)
      _ -> Nothing
    Just (BoxedVal c, after)
  _ -> Nothing
  where
    wordVal t w = case t of
      WBool -> BoolVal (w /= 0)
      _ -> maybe (BoxedVal unitClosure) (Val (fromIntegral w)) (tyTag t)
    sumLayout' = sumLayout

-- | Whether every value of a shape can be built from its words.
boxable :: VShape -> Bool
boxable = \case
  VWord t -> isJust t
  VTuple vs -> all boxable vs
  VSum _ cs -> all (\(_, fs) -> length fs <= 6 && all boxable fs) cs

-- | The word and tag of an unboxed value.
unboxed :: Val -> Maybe (Word64, Closure)
-- (a constructor of no fields can be unboxed too: its tag in the word)
unboxed (Val _ (UnboxedTypeTag (WitnessTag _))) = Nothing
unboxed v@(Val u (UnboxedTypeTag _)) = Just (fromIntegral u, getBoxedVal v)
unboxed _ = Nothing

-- | An accumulator of words: the shape of its leaves, z's words with
-- their tags (where one tag says a word's type), and its typed shape.
data Acc = Acc {accShape :: ArgShape, accZs :: [(Word64, Maybe Closure)], accV :: VShape}

-- | The accumulator of a fold, scan or reduce from z, by its function and
-- the elements' typed shape (for reduce and scan, whose elements are
-- accumulators too: same): a tuple of numbers, or a sum, however nested.
-- A sum's constructors are z's and those the function gives, planned
-- again until they don't grow.
accOf :: Val -> Bool -> VShape -> Val -> Maybe Acc
accOf f same xv z = do
  v0 <- valueV z
  start <- if same then unifyV v0 xv else Just v0
  v <- grow (8 :: Int) start
  ws <- wordsIn v z
  if boxable v then Just () else Nothing
  Just (Acc (eraseV v) (zip ws (map (>>= tyTag) (wordTys v))) v)
  where
    grow 0 _ = Nothing
    grow k v = do
      r <- resultShape [v, if same then v else xv] f
      v' <- unifyV v r
      if v' == v then Just v else grow (k - 1) v'

-- | The typed shape of a value made of numbers, tuples and constructors.
valueV :: Val -> Maybe VShape
valueV v = case v of
  _ | Just (_, c) <- unboxed v -> VWord . Just <$> closureTy c
  -- (a Boolean: a word, 0 or 1, as a function's Boolean result is)
  BoolVal _ -> Just (VWord (Just WBool))
  BoxedVal (Enum t) | t == TT.unitTag -> Just (VTuple [])
  BoxedVal (Data2 t a rest) | t == TT.pairTag -> do
    av <- valueV a
    valueV rest >>= \case
      VTuple vs -> Just (VTuple (av : vs))
      _ -> Nothing
  Val u (UnboxedTypeTag (WitnessTag 0)) -> valueV (BoxedVal (Enum (TT.PackedTag (fromIntegral u))))
  BoxedVal c | Just (t, fs) <- dataOf c -> do
    fvs <- traverse valueV fs
    Just (VSum (TT.typeTag t) [(TT.maskTags t, fvs)])
  _ -> Nothing
  where
    closureTy = \case
      UnboxedTypeTag t -> case t of
        NatTag -> Just WNat
        IntTag -> Just WInt
        FloatTag -> Just WFloat
        CharTag -> Just WChar
        _ -> Nothing
      _ -> Nothing

-- | A constructor's tag and fields (not a pair's or the unit's).
dataOf :: Closure -> Maybe (TT.PackedTag, [Val])
dataOf = \case
  Enum t | ok t -> Just (t, [])
  Data1 t a | ok t -> Just (t, [a])
  Data2 t a b | ok t -> Just (t, [a, b])
  Data3 t a b c | ok t -> Just (t, [a, b, c])
  Data4 t a b c d | ok t -> Just (t, [a, b, c, d])
  Data5 t a b c d e | ok t -> Just (t, [a, b, c, d, e])
  Data6 t a b c d e g | ok t -> Just (t, [a, b, c, d, e, g])
  _ -> Nothing
  where
    ok t = t /= TT.pairTag && t /= TT.unitTag

-- | A value's words in a shape: a sum's tag, then each field position,
-- its constructor's field there or zeros.
wordsIn :: VShape -> Val -> Maybe [Word64]
wordsIn sh v = case sh of
  VWord (Just WBool) | BoolVal b <- v -> Just [if b then 1 else 0]
  VWord _ -> (\(w, _) -> [w]) <$> unboxed v
  VTuple [] -> Just []
  VTuple (c : cs) -> case v of
    BoxedVal (Data2 _ a rest) -> (++) <$> wordsIn c a <*> wordsIn (VTuple cs) rest
    _ -> Nothing
  VSum _ cs -> case v of
    Val u (UnboxedTypeTag (WitnessTag 0)) -> wordsIn sh (BoxedVal (Enum (TT.PackedTag (fromIntegral u))))
    BoxedVal c | Just (t, fs) <- dataOf c -> do
      let lay = sumLayout cs
      parts <- sequence [if j < length fs then wordsIn l (fs !! j) else Just (replicate (shapeWidth (eraseV l)) 0) | (j, l) <- zip [0 ..] lay]
      Just (TT.maskTags t : concat parts)
    _ -> Nothing

-- | So many words (each 0 or 1) as bits from the start of a Bits array.
packBits :: MPrimArr -> MPrimArr -> Int -> IO ()
packBits dst src n = c_words_to_bits (arrOf dst) 0 (arrOf src) 0 (arrOf src) 0 (i64 n)

-- | The first n words of src as the first n elements of dst, each
-- stored as a write of it would be.
copyInto :: MPrimArr -> MPrimArr -> Int -> IO ()
copyInto dst src n = storeWords dst 0 src 0 n

-- | So many words of src (an array of words) as elements of dst, an
-- array of a program's: copied when dst holds words too, else each
-- stored as a write of it would be (in fewer bits, or as a bit).
storeWords :: MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO ()
storeWords dst o src so n = do
  plain <- (&&) <$> ((/= P.Bits) <$> P.kind dst) <*> P.wide dst
  if plain
    then copyWords dst o src so n
    else c_store_words (arrOf dst) (i64 o) (arrOf src) (i64 so) (i64 n)

copyWords :: MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO ()
copyWords (MPrimArr (MutableByteArray d)) o (MPrimArr (MutableByteArray a)) ao k = map_copy d (i64 o) a (i64 ao) (i64 k)

arrOf :: MPrimArr -> MutableByteArray# RealWorld
arrOf (MPrimArr (MutableByteArray a)) = a

foreign import ccall unsafe "unison_numeric_loop_store_words"
  c_store_words :: Arr -> Int64 -> Arr -> Int64 -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_loop_words_to_bits"
  c_words_to_bits :: Arr -> Int64 -> Arr -> Int64 -> Arr -> Int64 -> Int64 -> IO ()

type Arr = MutableByteArray# RealWorld
