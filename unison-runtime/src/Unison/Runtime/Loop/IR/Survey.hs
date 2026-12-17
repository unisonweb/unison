-- | A run's graph as its /shape/ and its /values/
-- ("Unison.Runtime.Loop.IR"): the shape is what a program lowered
-- from the graph depends on (the operations and how they are joined, the
-- code of each function, the kinds of the arrays, the shapes of the
-- scalars), and the values are everything else (the scalars' words, the
-- numbers the functions captured, offsets, the arrays themselves), which
-- the program takes as parameters. Two runs of one shape run one
-- program.
module Unison.Runtime.Loop.IR.Survey
  ( Key,
    Words (..),
    Survey (..),
    keyOf,
    keyIs,
    nParams,
    paramList,
    NodeInfo (..),
    survey,
  )
where

import Control.Exception (Exception, throwIO, try)
import Control.Monad (forM_, when)
import Data.Bits (shiftL, shiftR, xor, (.|.))
import Data.IORef
import Data.IntMap.Strict qualified as IM
import Data.Primitive.ByteArray
import Data.Word (Word64)
import Unison.Runtime.Loop.Graph
import Unison.Runtime.Loop.IR.Values (columnsOf, refuse, valueV, wordsIn)
import Unison.Runtime.MCode (CombIx, pattern LamI)
import Unison.Runtime.PrimitiveArray (MPrimArr)
import Unison.Runtime.PrimitiveArray qualified as P
import Unison.Runtime.PrimitiveArray.Lambda (Cap (..), VShape (..), WTy (..), capOf, lamConst, lambda)
import Unison.Runtime.Stack (Val (..), segToList, pattern PAp)
import Unison.Runtime.TypeTags qualified as TT

-- | Some of an array's words: from a place, so many.
data Words = Words !ByteArray !Int !Int

-- | A shape, kept: the words that say it (the operations, how they are
-- joined, the kinds of the arrays, the shapes of the values) and the code
-- of its functions in order.
data Key = Key !ByteArray [CombIx]

-- | A survey's shape, to keep.
keyOf :: Survey -> Key
keyOf sv =
  let Words a at n = sShape sv
   in Key (cloneByteArray a (at * 8) (n * 8)) (sCode sv)

-- | Whether a survey's shape is the kept one.
keyIs :: Survey -> Key -> Bool
keyIs sv (Key b cs) =
  let Words a at n = sShape sv
   in sizeofByteArray b == n * 8 && compareByteArrays a (at * 8) b 0 (n * 8) == EQ && cs == sCode sv

-- | What the lowering needs to know of a node's values: where its
-- parameters start (a scalar's words; an operation's starting value's
-- words and then its function's captured numbers; a write's offset),
-- which of the run's arrays it reads or writes, and, for a function that
-- gives the same number whatever its argument and is a loop's length,
-- that number (it is part of the shape: such a loop can be unrolled).
-- And its depth: how many loops it is inside.
data NodeInfo = NodeInfo
  { niIndex :: !Int,
    niParams :: !Int,
    niArray :: !Int,
    niBaked :: !(Maybe Word64),
    niDepth :: !Int
  }

data Survey = Survey
  { -- | a hash of the shape's words
    sHash :: !Int,
    -- | the shape's words, and its functions' code in order
    sShape :: !Words,
    sCode :: ![CombIx],
    -- | the run's words
    sParams :: !Words,
    sArrays :: ![MPrimArr],
    -- | each node's, by its id (worked out when a program is lowered)
    sNodes :: IM.IntMap NodeInfo,
    -- | the same, last first
    sInfos :: ![(Int, NodeInfo)],
    -- | whether a program lowered from the graph can be kept for its shape
    -- (not when a function captured something a plan takes as it is but
    -- the shape can't name)
    sKeep :: !Bool,
    -- | the shape of each readBoxed's elements, by its node's id
    sShapes :: IM.IntMap VShape,
    -- | whether the given scalars are all of the graph's scalar space but
    -- the results themselves (so the run has nothing else to work out)
    sWhole :: !Bool
  }

key :: Node v -> Int
key = fromIntegral . nodeId

nParams :: Survey -> Int
nParams sv = let Words _ _ n = sParams sv in n

paramList :: Survey -> [Word64]
paramList sv = let Words a at n = sParams sv in [indexByteArray a (at + i) | i <- [0 .. n - 1]]

-- | The shape and the values of the graph under the given results, given
-- the scalars the run has already.
survey :: (Node Val -> Maybe (Maybe Val)) -> [Node Val] -> IO Survey
survey scalarOf sinks = attempt 16 96
  where
    -- (with room for so many of the run's words and of the shape's: more,
    -- if that isn't enough)
    attempt pcap kcap =
      try (surveyIn pcap kcap scalarOf sinks) >>= \case
        Right sv -> pure sv
        Left Full -> attempt (4 * pcap) (4 * kcap)

-- | A survey's scratch array has no room left.
data Full = Full
  deriving (Show)

instance Exception Full

-- | The nodes whose places a survey keeps in its scratch array (the ones
-- after them: in a map).
seenCap :: Int
seenCap = 64

surveyIn :: Int -> Int -> (Node Val -> Maybe (Maybe Val)) -> [Node Val] -> IO Survey
surveyIn pcap kcap scalarOf sinks = do
  -- one scratch array: counts (the shape's words, the run's words), flags
  -- (keep, whole), the number of nodes seen, then the run's words, the
  -- shape's, and each node seen (its id, its number, its depth)
  let kbase = 8 + pcap
      sbase = kbase + kcap
  sc <- newByteArray ((sbase + 3 * seenCap) * 8)
  let reg i (v :: Int) = writeByteArray sc i v
  reg 0 0 >> reg 1 0 >> reg 2 1 >> reg 3 1 >> reg 4 0
  cixs <- newIORef []
  arrs <- newIORef []
  infos <- newIORef []
  more <- newIORef IM.empty
  shapes <- newIORef IM.empty
  let -- a word to a region (0: the shape's, 1: the run's)
      push (slot :: Int) (w :: Word64) = do
        n <- readByteArray sc slot
        if n < (if slot == 0 then kcap else pcap)
          then do
            writeByteArray sc ((if slot == 0 then kbase else 8) + n) w
            writeByteArray sc slot (n + 1 :: Int)
          else throwIO Full
      regOf i = readByteArray sc i :: IO Int
      setReg i (v :: Int) = writeByteArray sc i v
      -- a node seen already: its number and its depth
      seen (k :: Int) = do
        n <- regOf 4
        let go j
              | j >= min n seenCap = if n > seenCap then fmap (\ni -> (niIndex ni, niDepth ni)) . IM.lookup k <$> readIORef more else pure Nothing
              | otherwise = do
                  k' <- readByteArray sc (sbase + 3 * j)
                  if k' == k
                    then (\i d -> Just (i, d)) <$> readByteArray sc (sbase + 3 * j + 1) <*> readByteArray sc (sbase + 3 * j + 2)
                    else go (j + 1)
        go 0
      note (k :: Int) ni = do
        n <- regOf 4
        if n < seenCap
          then do
            writeByteArray sc (sbase + 3 * n) k
            writeByteArray sc (sbase + 3 * n + 1) (niIndex ni)
            writeByteArray sc (sbase + 3 * n + 2) (niDepth ni)
          else modifyIORef' more (IM.insert k ni)
        setReg 4 (n + 1)
        modifyIORef' infos ((k, ni) :)
      kpush = push 0
      -- (each piece of the shape says what it is, so the words read one way)
      ki (c :: Int) = kpush ((fromIntegral (c + 16) `shiftL` 3) .|. 1)
      kw w = kpush 2 >> kpush w
      kc cix = kpush 3 >> modifyIORef' cixs (cix :)
      ks sh = kpush 4 >> shape sh
      shape = \case
        VWord Nothing -> kpush 0
        VWord (Just t) ->
          kpush case t of
            WNat -> 1
            WInt -> 2
            WFloat -> 3
            WChar -> 4
            WBool -> 5
        VTuple vs -> kpush 8 >> kpush (fromIntegral (length vs)) >> mapM_ shape vs
        VSum t cs -> do
          kpush 9 >> kpush t >> kpush (fromIntegral (length cs))
          forM_ cs \(ct, fs) -> kpush ct >> kpush (fromIntegral (length fs)) >> mapM_ shape fs
      param w = push 1 w
      nparams = regOf 1
      unkept = setReg 2 0
      array a = do
        as <- readIORef arrs
        case [i | (i, b) <- zip [0 ..] as, P.sameMPrimArr a b] of
          i : _ -> pure i
          [] -> length as <$ writeIORef arrs (as ++ [a])
      -- a function: its code, and what it captured, as far as a loop
      -- looks into it ('Cap'): the numbers are values, which its plans
      -- take as arguments in this order; the codes of the functions it
      -- captured and the constructors of the data are part of the shape
      fn f = case f of
        Val _ (PAp cix (LamI {}) seg) -> do
          kc cix
          let caps = segToList seg
          ki (length caps)
          mapM_ (cap . capOf) caps
        _ -> ki (-1)
      cap = \case
        CapNum c@(Val u _) -> tag c >> param (fromIntegral u)
        CapFn cix cs -> ki 200 >> kc cix >> ki (length cs) >> mapM_ cap cs
        CapData (TT.PackedTag t) cs -> ki 201 >> kw t >> ki (length cs) >> mapM_ cap cs
        CapOther _ -> ki (-2) >> unkept
      -- (a number's kind is part of the shape: plans are typed)
      tag v = case valueV v of
        Just sh -> ks sh
        Nothing -> ki (-2)
      identities v = case valueV v of
        Just sh | Just ws <- wordsIn sh v -> forM_ ws \w -> ki (if w == 0 then 0 else if w == 1 then 1 else if w == maxBound then 2 else 3)
        _ -> ki (-3)
      -- a value: its shape, its words
      value v = case valueV v of
        Just sh | Just ws <- wordsIn sh v -> ks sh >> mapM_ param ws
        _ -> ki (-3) >> unkept
      -- (with whether the node is a loop's lengths: an expand's argument)
      visit isLength nd = do
        done <- seen (key nd)
        case done of
          Just found -> pure found
          Nothing -> do
            let result = any ((== key nd) . key) sinks
            (at, arr, baked, depth) <- case if result then Nothing else scalarOf nd of
              Just (Just v) -> do
                at <- nparams
                (at, -1, Nothing, 0) <$ (ki 100 >> value v)
              Just Nothing -> (0, -1, Nothing, 0) <$ ki 101
              Nothing -> do
                cs <- case nodeOp nd of
                  Expand x -> (: []) <$> visit True x
                  -- (the loop, the function's loop, and which node its
                  -- argument is)
                  FlatMap p b l -> mapM (visit False) [l, b, p]
                  o -> mapM (visit False) (children o)
                at <- nparams
                (arr, baked) <- op isLength nd
                mapM_ (ki . fst) cs
                let depth = case (nodeOp nd, map snd cs) of
                      (Scalar _, _) -> 0
                      (Naturals, _) -> 1
                      (Expand _, d : _) -> d + 1
                      (Reduce {}, d : _) -> d - 1
                      (Fold {}, d : _) -> d - 1
                      (FoldLeft {}, d : _) -> d - 1
                      (Broadcast {}, [_, d]) -> d
                      (Spread {}, [_, d]) -> d
                      (Write {}, _) -> 0
                      (Scatter {}, _) -> 0
                      (Collect {}, _) -> 0
                      (CollectBoxed _, _) -> 0
                      (Flatten _, d : _) -> d - 1
                      (Parents _, d : _) -> d - 1
                      (FlatMap {}, d : _) -> d + 1
                      (Under {}, [dc, dl]) -> dc + dl
                      (_, d : _) -> d
                      (_, []) -> 0
                when (depth == 0 && not result) (setReg 3 0)
                pure (at, arr, baked, depth)
            i <- regOf 4
            note (key nd) (NodeInfo i at arr baked depth)
            pure (i, depth)
      plain c = ((-1), Nothing) <$ ki c
      op isLength nd = case nodeOp nd of
        Scalar _ -> plain 1
        Naturals -> plain 21
        Expand _ -> plain 2
        Index _ -> plain 3
        Read a _ -> do
          -- (the kind and the width its elements are stored in: the
          -- program made for the pipeline depends on both)
          kind <- P.tag a
          i <- array a
          (i, Nothing) <$ (ki 4 >> ki kind >> ki i)
        -- (its elements as columns of words, one array each, in order: the
        -- node's array is the first. The elements' shape is the shape's)
        ReadBoxed a _ ->
          columnsOf a >>= \case
            Just (sh, cols@(_ : _)) -> do
              i : _ <- mapM array cols
              modifyIORef' shapes (IM.insert (key nd) sh)
              (i, Nothing) <$ (ki 30 >> ks sh >> ki i)
            _ -> refuse
        Search a _ -> do
          kind <- P.tag a
          i <- array a
          (i, Nothing) <$ (ki 22 >> ki kind >> ki i)
        Map f _ -> do
          ki 5
          fn f
          -- a loop's length that is the same number for every parent
          baked <- if isLength then (>>= lamConst) <$> lambda 1 f else pure Nothing
          forM_ baked kw
          pure (-1, baked)
        ZipWith f _ _ -> plain 6 <* fn f
        Filter f _ -> plain 7 <* fn f
        TakeThrough f _ -> plain 20 <* fn f
        Scan z f _ -> plain 8 <* (value z >> fn f)
        ScanLeft z f _ -> plain 9 <* (value z >> fn f)
        Broadcast _ _ -> plain 10
        Spread _ _ -> plain 11
        -- (and whether each word of its starting value is 0, 1 or every bit
        -- set: an identity that 'lamOrderless' can name, which the program
        -- takes as a constant, so that a loop can leave at a cut)
        Reduce z f _ -> plain 12 <* (value z >> fn f >> identities z)
        FoldLeft z f _ -> plain 13 <* (value z >> fn f)
        Fold z f _ -> plain 31 <* (value z >> fn f)
        -- (its three functions' numbers in order: left, right, both)
        AlignWith l r f _ _ -> plain 14 <* (fn l >> fn r >> fn f)
        ZipExact f _ _ -> plain 23 <* fn f
        Optionally _ -> plain 24
        Somes _ -> plain 15
        Write dst off _ -> do
          kind <- P.tag dst
          i <- array dst
          ki 16 >> ki kind >> ki i
          param off
          pure (i, Nothing)
        Scatter _ _ _ _ -> plain 17
        Collect _ _ -> plain 18
        CollectBoxed _ -> plain 19
        Flatten _ -> plain 25
        Parents _ -> plain 26
        Concat _ _ -> plain 32
        Placeholder -> plain 27
        FlatMap {} -> plain 28
        Under {} -> plain 29
  is <- mapM (visit False) sinks
  mapM_ (ki . fst) is
  nk <- readByteArray sc 0
  np <- readByteArray sc 1
  keep <- readByteArray sc 2
  whole <- readByteArray sc 3
  let kat = kbase
      hash !h !i
        | i == nk = pure h
        | otherwise = do
            w <- readByteArray sc (kat + i)
            let h' = (h `xor` w) * 0x100000001b3
            hash (h' `xor` (h' `shiftR` 29)) (i + 1)
  h <- hash (0xcbf29ce484222325 :: Word64) 0
  frozen <- unsafeFreezeByteArray sc
  cs <- readIORef cixs
  as <- readIORef arrs
  ns <- readIORef infos
  shs <- readIORef shapes
  pure (Survey (fromIntegral h) (Words frozen kat nk) cs (Words frozen 8 np) as (IM.fromList ns) ns (keep /= (0 :: Int)) shs (whole /= (0 :: Int)))
