{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | What the one IR of loops needs of values: a result of a walk, the
-- refusal that sends a graph to the generic path, and a value of numbers,
-- tuples and constructors as words and back.
module Unison.Runtime.Loop.IR.Values
  ( enabled,
    Result (..),
    Refused (..),
    refuse,
    refuseTrace,
    boxV,
    boxable,
    valueV,
    wordsIn,
    columnsOf,
    Acc (..),
    accOf,
    packBits,
    copyInto,
    copyWords,
    storeWords,
    partitionWords,
  )
where

import Control.Exception (Exception, throwIO)
import Control.Monad (forM_, replicateM, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.IntMap.Strict qualified as IM
import Data.List (sortOn)
import Data.Maybe (isJust)
import Data.Primitive.Array qualified as PA
import Data.Primitive.ByteArray (MutableByteArray (..))
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Exts (Array#, Int (I#), MutableByteArray#, RealWorld, StableName#, eqStableName#, isTrue#, makeStableName#, mkWeak#, stableNameToInt#)
import GHC.IO (IO (..))
import GHC.Stack (HasCallStack, callStack, prettyCallStack)
import GHC.Stats (RTSStats (..), getRTSStats, getRTSStatsEnabled)
import GHC.Weak (Weak (..), deRefWeak)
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
    joinV,
    kernelsOn,
    resultShape,
    shapeWidth,
    sumLayout,
    fieldSlots,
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
  | -- | a partition: each key's count, and the writes, to do after every
    -- read of the run
    RPartition P.PrimArr (IO ())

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
    let lay = sumLayout r cs
        widths = map (shapeWidth . eraseV) lay
        (here, after) = splitAt (sum widths) rest
        starts = scanl (+) 0 widths
    fs <- lookup tag cs
    vals <- sequence [fst <$> boxV f (drop (starts !! sl) here) | (f, sl) <- zip fs (fieldSlots r tag (length fs))]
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
  VSum r cs -> case v of
    Val u (UnboxedTypeTag (WitnessTag 0)) -> wordsIn sh (BoxedVal (Enum (TT.PackedTag (fromIntegral u))))
    BoxedVal c | Just (t, fs) <- dataOf c -> do
      let lay = sumLayout r cs
          at = zip (fieldSlots r (TT.maskTags t) (length fs)) fs
      parts <- sequence [maybe (Just (replicate (shapeWidth (eraseV l)) 0)) (wordsIn l) (lookup k at) | (k, l) <- zip [0 ..] lay]
      Just (TT.maskTags t : concat parts)
    _ -> Nothing

-- | An array of values made of numbers, tuples and constructors (the
-- elements of a @Loop.readBoxed@), as columns: the shape of every element
-- (a sum's constructors: the ones the elements have, by tag), and for
-- each of its words an array of that word of each element. Nothing for
-- an empty array, or one with an element of another kind.
--
-- The columns of an array are kept for as long as the array is alive, so
-- that the runs after the first that read it don't lay it out again.
columnsOf :: PA.Array Val -> IO (Maybe (VShape, [MPrimArr]))
columnsOf arr =
  laidOut arr >>= \case
    Just found -> pure (Just found)
    Nothing
      | n == 0 -> pure Nothing
      | otherwise -> do
          t0 <- getMonotonicTimeNSec
          g0 <- gcNs
          r <- maybe (pure Nothing) (layOut 0 . byTag) (prefixShape 0 Nothing)
          forM_ r \found -> do
            keepLaidOut arr found
            when layOutTrace do
              t1 <- getMonotonicTimeNSec
              g1 <- gcNs
              hPutStrLn stderr ("loop: laid out an array of " ++ show n ++ " elements as " ++ show (length (snd found)) ++ " columns in " ++ show ((t1 - t0) `div` 1000) ++ " us, " ++ show ((g1 - g0) `div` 1000) ++ " us of it collecting garbage")
          pure r
  where
    n = PA.sizeofArray arr
    -- (the shape of the first few elements, joined: what the pass starts
    -- with, so that it rarely starts again)
    prefixShape :: Int -> Maybe VShape -> Maybe VShape
    prefixShape !i acc
      | i >= min n 1024 = acc
      | otherwise = case valueV (PA.indexArray arr i) of
          Nothing -> Nothing
          Just v -> case acc of
            Nothing -> prefixShape (i + 1) (Just v)
            Just a -> joinV a v >>= prefixShape (i + 1) . Just
    -- (in one pass, with the shape of the elements so far: an element of
    -- another shape, a constructor or a type of a word not seen yet, joins
    -- it, and the pass starts again. Each start sees more of the type, so
    -- there are few)
    layOut :: Int -> VShape -> IO (Maybe (VShape, [MPrimArr]))
    layOut starts sh
      | w == 0 || starts > 64 = pure Nothing
      | otherwise = do
          cols <- replicateM w (P.new P.Nats n)
          let colArr = PA.arrayFromList cols
              write = writer sh (\c -> P.putElem (PA.indexArray colArr c)) 0
              fill i
                | i >= n = pure (Just (sh, cols))
                | otherwise =
                    let v = PA.indexArray arr i
                     in write v i >>= \case
                          True -> fill (i + 1)
                          False -> case valueV v >>= joinV sh of
                            Just sh' | sh' /= sh -> layOut (starts + 1) (byTag sh')
                            _ -> pure Nothing
          fill 0
      where
        w = shapeWidth (eraseV sh)
    byTag = \case
      VTuple vs -> VTuple (map byTag vs)
      VSum t cs -> VSum t (sortOn fst [(c, map byTag fs) | (c, fs) <- cs])
      v -> v

-- | The time spent collecting garbage so far, where the runtime keeps it.
gcNs :: IO Int64
gcNs =
  getRTSStatsEnabled >>= \case
    True -> gc_elapsed_ns <$> getRTSStats
    False -> pure 0

-- | With UNISON_LOOP_TRACE set, each array laid out as columns, and the
-- time it took, is printed.
layOutTrace :: Bool
layOutTrace = unsafePerformIO (isJust <$> lookupEnv "UNISON_LOOP_TRACE")
{-# NOINLINE layOutTrace #-}

-- | What writes a value of a shape as its words, from the given column on
-- ('wordsIn', worked out once for the shape): the write of a column (by
-- its number) is given an element's number and the word. False for a
-- value that isn't of the shape (a constructor the shape doesn't have,
-- or a word of another type). (A sum's field positions a constructor
-- doesn't have are left as they are: zeros, in new columns.)
writer :: VShape -> (Int -> Int -> Word64 -> IO ()) -> Int -> Val -> Int -> IO Bool
writer sh col at = case sh of
  VWord (Just WBool) -> \v i -> case v of
    BoolVal b -> True <$ put i (if b then 1 else 0)
    _ -> pure False
  VWord t -> \v i -> case v of
    Val u c@(UnboxedTypeTag tt)
      | notWitness tt && maybe True (\ty -> wordTy c == Just ty) t -> True <$ put i (fromIntegral u)
    _ -> pure False
  VTuple [] -> \v _ -> pure case v of
    BoxedVal (Enum t) -> t == TT.unitTag
    _ -> False
  VTuple (c : cs) ->
    let first = writer c col at
        rest = writer (VTuple cs) col (at + shapeWidth (eraseV c))
     in \v i -> case v of
          BoxedVal (Data2 t a r) | t == TT.pairTag -> first a i `andThen` rest r i
          _ -> pure False
  VSum r cs ->
    let lay = sumLayout r cs
        starts = scanl (+) (at + 1) (map (shapeWidth . eraseV) lay)
        -- (each constructor's fields: written as the layout's positions
        -- have them, whatever their words' types, as 'wordsIn' does, and
        -- checked against the constructor's own)
        field l st own =
          let wr = writer (untypedWords l) col st
           in \x i -> if conforms own x then wr x i else pure False
        byCon = [(ct, fieldsWriter [field (lay !! sl) (starts !! sl) own | (own, sl) <- zip fs (fieldSlots r ct (length fs))]) | (ct, fs) <- cs]
        go v i = case v of
          Val u (UnboxedTypeTag (WitnessTag 0)) -> go (BoxedVal (Enum (TT.PackedTag (fromIntegral u)))) i
          BoxedVal c
            | Just t <- tagOf c,
              TT.typeTag t == r,
              Just fw <- lookup (TT.maskTags t) byCon ->
                put i (TT.maskTags t) >> fw c i
          _ -> pure False
     in go
  where
    put = col at
    notWitness = \case
      WitnessTag _ -> False
      _ -> True

andThen :: IO Bool -> IO Bool -> IO Bool
andThen a b = a >>= \ok -> if ok then b else pure False
{-# INLINE andThen #-}

-- | A constructor's tag (not a pair's or the unit's, which are tuples).
tagOf :: Closure -> Maybe TT.PackedTag
tagOf = \case
  Enum t -> ok t
  Data1 t _ -> ok t
  Data2 t _ _ -> ok t
  Data3 t _ _ _ -> ok t
  Data4 t _ _ _ _ -> ok t
  Data5 t _ _ _ _ _ -> ok t
  Data6 t _ _ _ _ _ _ -> ok t
  _ -> Nothing
  where
    ok t = if t /= TT.pairTag && t /= TT.unitTag then Just t else Nothing

-- | What writes a constructor's fields, by their writers: false for a
-- constructor of another number of fields.
fieldsWriter :: [Val -> Int -> IO Bool] -> Closure -> Int -> IO Bool
fieldsWriter = \case
  [] -> \c _ -> pure case c of Enum _ -> True; _ -> False
  [f] -> \c i -> case c of Data1 _ a -> f a i; _ -> pure False
  [f, g] -> \c i -> case c of Data2 _ a b -> f a i `andThen` g b i; _ -> pure False
  [f, g, h] -> \c i -> case c of Data3 _ a b d -> f a i `andThen` g b i `andThen` h d i; _ -> pure False
  fs -> \c i -> case dataOf c of
    Just (_, xs) | length xs == length fs -> foldr (\(f, x) k -> f x i `andThen` k) (pure True) (zip fs xs)
    _ -> pure False

-- | A shape with its words' types left out (not a Boolean's: its word is
-- read from the value differently).
untypedWords :: VShape -> VShape
untypedWords = \case
  VWord (Just WBool) -> VWord (Just WBool)
  VWord _ -> VWord Nothing
  VTuple vs -> VTuple (map untypedWords vs)
  VSum r cs -> VSum r [(c, map untypedWords fs) | (c, fs) <- cs]

-- | Whether a value is of a shape: its constructors among the shape's, its
-- words of the shape's types.
conforms :: VShape -> Val -> Bool
conforms sh v = case sh of
  VWord (Just WBool) -> case v of BoolVal _ -> True; _ -> False
  VWord t -> case unboxed v of
    Just (_, c) -> maybe True (\ty -> wordTy c == Just ty) t
    Nothing -> False
  VTuple [] -> case v of BoxedVal (Enum t) -> t == TT.unitTag; _ -> False
  VTuple (c : cs) -> case v of
    BoxedVal (Data2 t a rest) | t == TT.pairTag -> conforms c a && conforms (VTuple cs) rest
    _ -> False
  VSum r cs -> case v of
    Val u (UnboxedTypeTag (WitnessTag 0)) -> conforms sh (BoxedVal (Enum (TT.PackedTag (fromIntegral u))))
    BoxedVal c
      | Just (t, fs) <- dataOf c,
        TT.typeTag t == r,
        Just ls <- lookup (TT.maskTags t) cs ->
          length ls == length fs && and (zipWith conforms ls fs)
    _ -> False

wordTy :: Closure -> Maybe WTy
wordTy = \case
  UnboxedTypeTag t -> case t of
    NatTag -> Just WNat
    IntTag -> Just WInt
    FloatTag -> Just WFloat
    CharTag -> Just WChar
    _ -> Nothing
  _ -> Nothing

-- | The arrays laid out as columns, by the hash of each array's stable
-- name: each entry the name, and a weak pointer keyed on the array that
-- holds its columns (so they are kept as long as the array is alive, and
-- don't keep it alive). The weak pointer's finalizer removes the entry.
laidOutArrays :: IORef (IM.IntMap [Entry])
laidOutArrays = unsafePerformIO (newIORef IM.empty)
{-# NOINLINE laidOutArrays #-}

data Entry = Entry ArrayName (Weak (VShape, [MPrimArr]))

-- | An array's stable name: the same for the same array, whatever box
-- holds it.
data ArrayName = ArrayName (StableName# (Array# Val))

arrayName :: PA.Array Val -> IO ArrayName
arrayName (PA.Array a) = IO \s -> case makeStableName# a s of (# s', n #) -> (# s', ArrayName n #)

nameHash :: ArrayName -> Int
nameHash (ArrayName n) = I# (stableNameToInt# n)

sameName :: ArrayName -> ArrayName -> Bool
sameName (ArrayName a) (ArrayName b) = isTrue# (eqStableName# a b)

laidOut :: PA.Array Val -> IO (Maybe (VShape, [MPrimArr]))
laidOut arr = do
  name <- arrayName arr
  entries <- IM.findWithDefault [] (nameHash name) <$> readIORef laidOutArrays
  case [w | Entry n w <- entries, sameName n name] of
    w : _ -> deRefWeak w
    [] -> pure Nothing

keepLaidOut :: PA.Array Val -> (VShape, [MPrimArr]) -> IO ()
keepLaidOut arr@(PA.Array a) found = do
  name <- arrayName arr
  let h = nameHash name
      IO forget = atomicModifyIORef' laidOutArrays \m ->
        (IM.update (\es -> case [e | e@(Entry n _) <- es, not (sameName n name)] of [] -> Nothing; es' -> Just es') h m, ())
  w <- IO \s -> case mkWeak# a found forget s of (# s', w #) -> (# s', Weak w #)
  atomicModifyIORef' laidOutArrays \m -> (IM.insertWith (++) h [Entry name w] m, ())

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

-- | A counting sort: the values of n pairs (a key word, a value word)
-- grouped by key into dst, keys 0 to k - 1 in order, each key's in the
-- pairs' order. Each key's count, and the writes. Nothing for a key of k
-- or more, or more values than dst holds (the generic path raises).
partitionWords :: Int -> MPrimArr -> MPrimArr -> MPrimArr -> Int -> IO (Maybe (P.PrimArr, IO ()))
partitionWords k dst keys vals n = do
  size <- P.size dst
  counts <- P.new P.Nats k
  let count j
        | j >= n = pure True
        | otherwise = do
            key <- fromIntegral <$> P.readWord keys j
            if key >= k
              then pure False
              else do
                c <- P.readWord counts key
                P.writeWord counts key (c + 1)
                count (j + 1)
  ok <- count 0
  if not ok || n > size
    then pure Nothing
    else do
      cursors <- P.new P.Nats k
      let starts i at
            | i >= k = pure ()
            | otherwise = do
                P.writeWord cursors i at
                c <- P.readWord counts i
                starts (i + 1) (at + c)
          place j
            | j >= n = pure ()
            | otherwise = do
                key <- fromIntegral <$> P.readWord keys j
                at <- P.readWord cursors key
                P.writeWord cursors key (at + 1)
                P.readWord vals j >>= P.putElem dst (fromIntegral at)
                place (j + 1)
      frozen <- P.unsafeFreeze counts
      pure (Just (frozen, starts 0 0 >> place 0))

