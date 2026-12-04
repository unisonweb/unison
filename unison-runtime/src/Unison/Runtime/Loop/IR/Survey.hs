-- | A run's graph as its /shape/ and its /values/
-- (docs/design/numerics/loop-ir.md): the shape is what a program lowered
-- from the graph depends on (the operations and how they are joined, the
-- code of each function, the kinds of the arrays, the shapes of the
-- scalars), and the values are everything else (the scalars' words, the
-- numbers the functions captured, offsets, the arrays themselves), which
-- the program takes as parameters. Two runs of one shape run one
-- program.
module Unison.Runtime.Loop.IR.Survey
  ( Key,
    keyHash,
    Survey (..),
    nParams,
    paramList,
    NodeInfo (..),
    survey,
    captured,
  )
where

import Control.Monad (forM_, when)
import Data.Bits (shiftL, shiftR, xor, (.|.))
import Data.IORef
import Data.Primitive.ByteArray
import Data.IntMap.Strict qualified as IM
import Data.Word (Word64)
import Unison.Runtime.Loop.Blocks (valueV, wordsIn)
import Unison.Runtime.Loop.Graph
import Unison.Runtime.MCode (CombIx, pattern LamI)
import Unison.Runtime.PrimArray (MPrimArr)
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.PrimArray.Lambda (VShape (..), WTy (..), lamConst, lambda)
import Unison.Runtime.Stack (Val (..), segToList, pattern PAp, pattern UnboxedTypeTag)

-- | A shape: words that say it (the operations, how they are joined, the
-- kinds of the arrays, the shapes of the values), the code of its
-- functions in order, and a hash of the words.
data Key = Key !Int !ByteArray [CombIx]

instance Eq Key where
  Key h a cs == Key h' b ds =
    h == h'
      && sizeofByteArray a == sizeofByteArray b
      && compareByteArrays a 0 b 0 (sizeofByteArray a) == EQ
      && cs == ds

keyHash :: Key -> Int
keyHash (Key h _ _) = h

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
  { sKey :: !Key,
    -- | the run's words
    sParams :: !ByteArray,
    sArrays :: [MPrimArr],
    sNodes :: IM.IntMap NodeInfo,
    -- | whether a program lowered from the graph can be kept for its shape
    -- (not when a function captured something a plan takes as it is but
    -- the shape can't name)
    sKeep :: Bool,
    -- | whether the given scalars are all of the graph's scalar space but
    -- the results themselves (so the run has nothing else to work out)
    sWhole :: Bool
  }

key :: Node v -> Int
key = fromIntegral . nodeId

-- | A function's captured numbers that its plans take as arguments: all
-- of what it captured, when every one is a number (as
-- 'Unison.Runtime.PrimArray.Lambda.lambdaTypedR' has it).
captured :: Val -> [Word64]
captured = \case
  Val _ (PAp _ (LamI {}) seg)
    | Just ws <- traverse number (segToList seg) -> ws
  _ -> []
  where
    number = \case
      Val u (UnboxedTypeTag _) -> Just (fromIntegral u)
      _ -> Nothing

nParams :: Survey -> Int
nParams sv = sizeofByteArray (sParams sv) `div` 8

paramList :: Survey -> [Word64]
paramList sv = [indexByteArray (sParams sv) i | i <- [0 .. nParams sv - 1]]

-- | The shape and the values of the graph under the given results, given
-- the scalars the run has already.
survey :: (Node Val -> Maybe (Maybe Val)) -> [Node Val] -> IO Survey
survey scalarOf sinks = do
  -- counts: the shape's words, the run's words; flags: keep, whole
  regs <- newByteArray 32
  writeByteArray regs 0 (0 :: Int)
  writeByteArray regs 1 (0 :: Int)
  writeByteArray regs 2 (1 :: Int)
  writeByteArray regs 3 (1 :: Int)
  kb <- newIORef =<< newByteArray (64 * 8)
  pb <- newIORef =<< newByteArray (16 * 8)
  cixs <- newIORef []
  arrs <- newIORef []
  nodes <- newIORef IM.empty
  lengths <- newIORef IM.empty
  let push ref slot (w :: Word64) = do
        n <- readByteArray regs slot
        buf <- readIORef ref
        cap <- (`div` 8) <$> getSizeofMutableByteArray buf
        buf' <-
          if n < cap
            then pure buf
            else do
              b <- resizeMutableByteArray buf (cap * 16)
              b <$ writeIORef ref b
        writeByteArray buf' n w
        writeByteArray regs slot (n + 1 :: Int)
      -- (each piece of the shape says what it is, so the words read one way)
      ki (c :: Int) = push kb 0 ((fromIntegral (c + 16) `shiftL` 3) .|. 1)
      kw w = push kb 0 2 >> push kb 0 w
      kc cix = push kb 0 3 >> modifyIORef' cixs (cix :)
      ks sh = push kb 0 4 >> shape sh
      shape = \case
        VWord Nothing -> push kb 0 0
        VWord (Just t) ->
          push kb 0 case t of
            WNat -> 1
            WInt -> 2
            WFloat -> 3
            WChar -> 4
            WBool -> 5
        VTuple vs -> push kb 0 8 >> push kb 0 (fromIntegral (length vs)) >> mapM_ shape vs
        VSum t cs -> do
          push kb 0 9 >> push kb 0 t >> push kb 0 (fromIntegral (length cs))
          forM_ cs \(ct, fs) -> push kb 0 ct >> push kb 0 (fromIntegral (length fs)) >> mapM_ shape fs
      param w = push pb 1 w
      nparams = readByteArray regs 1 :: IO Int
      unkept = writeByteArray regs 2 (0 :: Int)
      array a = do
        as <- readIORef arrs
        case [i | (i, b) <- zip [0 ..] as, P.sameMPrimArr a b] of
          i : _ -> pure i
          [] -> length as <$ writeIORef arrs (as ++ [a])
      -- a function: its code, and what it captured (numbers that its plans
      -- take as arguments are values; others are part of the shape)
      fn f = case f of
        Val _ (PAp cix (LamI {}) seg) -> do
          kc cix
          let caps = segToList seg
          ki (length caps)
          case traverse number caps of
            Just ws -> forM_ (zip ws caps) \(w, c) -> tag c >> param w
            Nothing -> forM_ caps \c -> case c of
              Val u (UnboxedTypeTag _) -> tag c >> kw (fromIntegral u)
              Val _ (PAp cix' (LamI {}) sg) | null (segToList sg) -> kc cix'
              _ -> unkept
        _ -> ki (-1)
      number = \case
        Val u (UnboxedTypeTag _) -> Just (fromIntegral u :: Word64)
        _ -> Nothing
      -- (a number's kind is part of the shape: plans are typed)
      tag v = case valueV v of
        Just sh -> ks sh
        Nothing -> ki (-2)
      -- a value: its shape, its words
      value v = case valueV v of
        Just sh | Just ws <- wordsIn sh v -> ks sh >> mapM_ param ws
        _ -> ki (-3) >> unkept
      visit nd = do
        done <- IM.lookup (key nd) <$> readIORef nodes
        case done of
          Just ni -> pure (niIndex ni, niDepth ni)
          Nothing -> do
            let result = any ((== key nd) . key) sinks
            (at, arr, baked, depth) <- case if result then Nothing else scalarOf nd of
              Just (Just v) -> do
                at <- nparams
                (at, -1, Nothing, 0) <$ (ki 100 >> value v)
              Just Nothing -> (0, -1, Nothing, 0) <$ ki 101
              Nothing -> do
                -- (an expand's argument is a loop's lengths)
                case nodeOp nd of
                  Expand x -> modifyIORef' lengths (IM.insert (key x) ())
                  _ -> pure ()
                cs <- mapM visit (children (nodeOp nd))
                at <- nparams
                (arr, baked) <- op nd
                mapM_ (ki . fst) cs
                let depth = case (nodeOp nd, map snd cs) of
                      (Scalar _, _) -> 0
                      (Expand _, d : _) -> d + 1
                      (Reduce {}, d : _) -> d - 1
                      (Fold {}, d : _) -> d - 1
                      (Broadcast {}, [_, d]) -> d
                      (Spread {}, [_, d]) -> d
                      (Write {}, _) -> 0
                      (Scatter {}, _) -> 0
                      (Collect {}, _) -> 0
                      (CollectBoxed _, _) -> 0
                      (_, d : _) -> d
                      (_, []) -> 0
                when (depth == 0 && not result) (writeByteArray regs 3 (0 :: Int))
                pure (at, arr, baked, depth)
            i <- IM.size <$> readIORef nodes
            modifyIORef' nodes (IM.insert (key nd) (NodeInfo i at arr baked depth))
            pure (i, depth)
      plain c = ((-1), Nothing) <$ ki c
      op nd = case nodeOp nd of
        Scalar _ -> plain 1
        Expand _ -> plain 2
        Index _ -> plain 3
        Read a _ -> do
          kind <- P.kind a
          i <- array a
          (i, Nothing) <$ (ki 4 >> ki (fromEnum kind) >> ki i)
        Map f _ -> do
          ki 5
          fn f
          -- a loop's length that is the same number for every parent
          isLength <- IM.member (key nd) <$> readIORef lengths
          baked <- if isLength then (>>= lamConst) <$> lambda 1 f else pure Nothing
          forM_ baked kw
          pure (-1, baked)
        ZipWith f _ _ -> plain 6 <* fn f
        Filter f _ -> plain 7 <* fn f
        Scan z f _ -> plain 8 <* (value z >> fn f)
        ScanLeft z f _ -> plain 9 <* (value z >> fn f)
        Broadcast _ _ -> plain 10
        Spread _ _ -> plain 11
        Reduce z f _ -> plain 12 <* (value z >> fn f)
        Fold z f _ -> plain 13 <* (value z >> fn f)
        OrElse _ _ -> plain 14
        Somes _ -> plain 15
        Write dst off _ -> do
          kind <- P.kind dst
          i <- array dst
          ki 16 >> ki (fromEnum kind) >> ki i
          param off
          pure (i, Nothing)
        Scatter _ _ _ _ -> plain 17
        Collect _ _ -> plain 18
        CollectBoxed _ -> plain 19
  is <- mapM visit sinks
  mapM_ (ki . fst) is
  nk <- readByteArray regs 0
  np <- readByteArray regs 1
  keep <- readByteArray regs 2
  whole <- readByteArray regs 3
  kbuf <- readIORef kb
  let hash !h !i
        | i == nk = pure h
        | otherwise = do
            w <- readByteArray kbuf i
            let h' = (h `xor` w) * 0x100000001b3
            hash (h' `xor` (h' `shiftR` 29)) (i + 1)
  h <- hash (0xcbf29ce484222325 :: Word64) 0
  kwords <- freezeByteArray kbuf 0 (nk * 8)
  pwords <- flip (`freezeByteArray` 0) (np * 8) =<< readIORef pb
  cs <- readIORef cixs
  as <- readIORef arrs
  ns <- readIORef nodes
  pure (Survey (Key (fromIntegral h) kwords cs) pwords as ns (keep /= (0 :: Int)) (whole /= (0 :: Int)))
