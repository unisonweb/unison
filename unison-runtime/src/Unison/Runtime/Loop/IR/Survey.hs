-- | A run's graph as its /shape/ and its /values/
-- (docs/design/numerics/loop-ir.md): the shape is what a program lowered
-- from the graph depends on (the operations and how they are joined, the
-- code of each function, the kinds of the arrays, the shapes of the
-- scalars), and the values are everything else (the scalars' words, the
-- numbers the functions captured, offsets, the arrays themselves), which
-- the program takes as parameters. Two runs of one shape run one
-- program.
module Unison.Runtime.Loop.IR.Survey
  ( K (..),
    Survey (..),
    NodeInfo (..),
    survey,
    captured,
  )
where

import Control.Monad (forM_)
import Data.IORef
import Data.IntMap.Strict qualified as IM
import Data.Word (Word64)
import Unison.Runtime.Loop.Blocks (valueV, wordsIn)
import Unison.Runtime.Loop.Graph
import Unison.Runtime.MCode (CombIx, pattern LamI)
import Unison.Runtime.PrimArray (MPrimArr)
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.PrimArray.Lambda (VShape, lamConst, lambda)
import Unison.Runtime.Stack (Val (..), segToList, pattern PAp, pattern UnboxedTypeTag)

-- | A piece of a shape.
data K
  = KI !Int
  | KW !Word64
  | KC !CombIx
  | KS !VShape
  deriving (Eq, Ord)

-- | What the lowering needs to know of a node's values: where its
-- parameters start (a scalar's words; an operation's starting value's
-- words and then its function's captured numbers; a write's offset),
-- which of the run's arrays it reads or writes, and, for a function that
-- gives the same number whatever its argument and is a loop's length,
-- that number (it is part of the shape: such a loop can be unrolled).
data NodeInfo = NodeInfo
  { niParams :: !Int,
    niArray :: !Int,
    niBaked :: !(Maybe Word64)
  }

data Survey = Survey
  { sKey :: [K],
    sParams :: [Word64],
    sArrays :: [MPrimArr],
    sNodes :: IM.IntMap NodeInfo,
    -- | whether a program lowered from the graph can be kept for its shape
    -- (not when a function captured something a plan takes as it is but
    -- the shape can't name)
    sKeep :: Bool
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

-- | The shape and the values of the graph under the given results, given
-- the scalars the run has already.
survey :: (Node Val -> Maybe (Maybe Val)) -> [Node Val] -> IO Survey
survey scalarOf sinks = do
  ks <- newIORef []
  ps <- newIORef []
  np <- newIORef (0 :: Int)
  arrs <- newIORef []
  nodes <- newIORef IM.empty
  seen <- newIORef IM.empty
  keep <- newIORef True
  lengths <- newIORef IM.empty
  let k x = modifyIORef' ks (x :)
      param w = modifyIORef' ps (w :) >> modifyIORef' np (+ 1)
      array a = do
        as <- readIORef arrs
        case [i | (i, b) <- zip [0 ..] as, P.sameMPrimArr a b] of
          i : _ -> pure i
          [] -> length as <$ writeIORef arrs (as ++ [a])
      -- a function: its code, and what it captured (numbers that its plans
      -- take as arguments are values; others are part of the shape)
      fn f = case f of
        Val _ (PAp cix (LamI {}) seg) -> do
          k (KC cix)
          let caps = segToList seg
          k (KI (length caps))
          case traverse number caps of
            Just ws -> forM_ (zip ws caps) \(w, c) -> tag c >> param w
            Nothing -> forM_ caps \c -> case c of
              Val u (UnboxedTypeTag _) -> tag c >> k (KW (fromIntegral u))
              Val _ (PAp cix' (LamI {}) sg) | null (segToList sg) -> k (KC cix')
              _ -> writeIORef keep False
        _ -> k (KI (-1))
      number = \case
        Val u (UnboxedTypeTag _) -> Just (fromIntegral u :: Word64)
        _ -> Nothing
      -- (a number's kind is part of the shape: plans are typed)
      tag v = case valueV v of
        Just sh -> k (KS sh)
        Nothing -> k (KI (-2))
      -- a value: its shape, its words
      value v = case valueV v of
        Just sh | Just ws <- wordsIn sh v -> k (KS sh) >> mapM_ param ws
        _ -> k (KI (-3)) >> writeIORef keep False
      visit nd = do
        done <- IM.lookup (key nd) <$> readIORef seen
        case done of
          Just i -> pure (i :: Int)
          Nothing -> do
            (at, arr, baked) <- case if any ((== key nd) . key) sinks then Nothing else scalarOf nd of
              Just (Just v) -> do
                at <- readIORef np
                (at, -1, Nothing) <$ (k (KI 100) >> value v)
              Just Nothing -> (0, -1, Nothing) <$ k (KI 101)
              Nothing -> do
                -- (an expand's argument is a loop's lengths)
                case nodeOp nd of
                  Expand x -> modifyIORef' lengths (IM.insert (key x) ())
                  _ -> pure ()
                cs <- mapM visit (children (nodeOp nd))
                at <- readIORef np
                (arr, baked) <- op nd
                mapM_ (k . KI) cs
                pure (at, arr, baked)
            i <- IM.size <$> readIORef seen
            modifyIORef' seen (IM.insert (key nd) i)
            modifyIORef' nodes (IM.insert (key nd) (NodeInfo at arr baked))
            pure i
      plain c = ((-1), Nothing) <$ k (KI c)
      op nd = case nodeOp nd of
        Scalar _ -> plain 1
        Expand _ -> plain 2
        Index _ -> plain 3
        Read a _ -> do
          kind <- P.kind a
          i <- array a
          (i, Nothing) <$ (k (KI 4) >> k (KI (fromEnum kind)) >> k (KI i))
        Map f _ -> do
          k (KI 5)
          fn f
          -- a loop's length that is the same number for every parent
          isLength <- IM.member (key nd) <$> readIORef lengths
          baked <- if isLength then (>>= lamConst) <$> lambda 1 f else pure Nothing
          forM_ baked (k . KW)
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
          k (KI 16) >> k (KI (fromEnum kind)) >> k (KI i)
          param off
          pure (i, Nothing)
        Scatter _ _ _ _ -> plain 17
        Collect _ _ -> plain 18
        CollectBoxed _ -> plain 19
  is <- mapM visit sinks
  mapM_ (k . KI) is
  ok <- readIORef keep
  Survey <$> (reverse <$> readIORef ks) <*> (reverse <$> readIORef ps) <*> readIORef arrs <*> readIORef nodes <*> pure ok
