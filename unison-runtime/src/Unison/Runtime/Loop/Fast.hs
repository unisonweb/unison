{-# LANGUAGE OverloadedStrings #-}

-- | The short way for the commonest run (docs/design/numerics/loops-plan.md,
-- L2): one write of a flat elementwise pipeline, the loop that replaces
-- @MutablePrimitiveArray.map@ and @zipWith@.
--
-- A run's general path ('Unison.Runtime.Loop', 'Unison.Runtime.Loop.Blocks')
-- works out a graph's depths, spaces, passes and results before its first
-- element, which costs more than a thousand elements do. When the whole
-- graph is
--
-- > write dst off x
--
-- with @x@ made of @map@ and @zipWith@ by planned lambdas over reads of
-- arrays at the indices of one @expand (scalar n)@ (or those plus a
-- number), nothing of that is needed: the nodes are the fused loop's
-- description ('Unison.Runtime.Loop.Fuse') as they stand. This reads them
-- off, checks what the general path checks, and runs the loop.
--
-- It gives up, and the general path runs, on anything else, including
-- everything that fails (the general path raises the failure), a
-- destination the run reads, and a loop the JIT hasn't compiled yet.
module Unison.Runtime.Loop.Fast (fastDone, fastStep) where

import Control.Monad (forM_, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Maybe (MaybeT (..))
import Data.Functor ((<&>))
import Data.IORef
import Data.Text (Text)
import Data.Word (Word64)
import Unison.Runtime.Loop.Blocks qualified as Blocks
import Unison.Runtime.Loop.Fuse (Desc (..), Export (..), fuse, plain, runFused)
import Unison.Runtime.Loop.Graph
import Unison.Runtime.Loop.Shape qualified as Shape
import Unison.Runtime.PrimArray (Kind (..), MPrimArr)
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.PrimArray.Fused (fusedAvailable)
import Unison.Runtime.PrimArray.Kernels (Fn (..), kernelFilter, kernelReduce, kernelScan, kernelScatterWith, recognize)
import Unison.Runtime.PrimArray.Lambda (ArgShape (..), Lam (..), convolveRunner, lamAddConst, lamConst, lambda, lambdaFilter, lambdaMap, lambdaScatterWith, lambdaShaped, planBits, planChecked)
import Unison.Runtime.PrimArray.Ops qualified as Ops
import Unison.Runtime.Stack (BuiltinForeign (..), Val (..), unitClosure, pattern BoxedVal, pattern NatVal, pattern UnboxedTypeTag)

-- | The run's result, if the graph is one of the shapes this handles
-- without a step and its loop is ready.
fastDone :: Node Val -> IO (Maybe Val)
fastDone root@(Node _ op)
  | Blocks.enabled = case op of
      -- (then a loop kept for the graph's shape, if there is one)
      Write dst off x -> runMaybeT (writeOf dst off x) >>= maybe (Shape.hit root) (pure . Just)
      Fold {} -> Shape.hit root
      Reduce z f x -> runMaybeT (reduceOf z f x) >>= maybe (Shape.hit root) (pure . Just)
      Scatter f dst ix vs -> runMaybeT (scatterOf f dst ix vs) >>= maybe (Shape.hit root) (pure . Just)
      _ -> pure Nothing
fastDone _ = pure Nothing

-- | A scatter of one array's slice at the indices in another's, by a
-- function the builtin @scatterWith@ has a kernel for: that kernel, once
-- every index is known to be in the destination.
scatterOf :: Val -> MPrimArr -> Node Val -> Node Val -> MaybeT IO Val
scatterOf f dst (Node _ (Read ixs ii)) (Node _ (Read src si)) = do
  st <- lift (newIORef (St [] [] 0 Nothing []))
  (io, n) <- slice st ixs ii
  (s, _) <- slice st src si
  ik <- lift (P.kind ixs)
  unless (ik == Nats) give
  dk <- lift (P.kind dst)
  when (dk == Bits) give
  -- the builtin's kernels read the destination as they write it, which
  -- is the loop's order only when it isn't one of the inputs
  when (P.sameMPrimArr dst ixs || P.sameMPrimArr dst src) give
  size <- lift (P.size dst)
  inside <- lift (Ops.runCheck (Ops.indicesBelow "Loop.Sink.scatterWith" ixs (fromIntegral io) (fromIntegral n) (fromIntegral size)))
  either (const give) pure inside
  ok <-
    lift (kernelScatterWith f dst 0 src s ixs io n) >>= \case
      True -> pure True
      False -> lift (lambdaScatterWith f dst 0 src s ixs io n)
  unless ok give
  pure (BoxedVal unitClosure)
scatterOf _ _ _ _ = give

-- | The step that gets the run's result, for the shapes that need one (a
-- collect calls its constructor). 'fastDone' has been tried. @general@ is
-- the general path, for a result that turns out not to be as expected
-- after the step.
fastStep :: IO (Step Val) -> Node Val -> IO (Maybe (Step Val))
fastStep general root@(Node _ op)
  | Blocks.enabled = case op of
      Collect new x ->
        runMaybeT (collectOf general new x) >>= \case
          Just r -> pure (Just r)
          -- a loop kept for the graph's shape: its values into the
          -- constructor's array
          Nothing ->
            Shape.hitCollect root <&> fmap \(buf, count) ->
              Call new [NatVal (fromIntegral count)] \case
                BoxedVal b | Just a <- maybeUnwrapBuiltin b -> do
                  size <- P.size a
                  if size >= count
                    then Done (BoxedVal (wrapBuiltin a)) <$ Blocks.copyInto a buf count
                    else general
                _ -> general
      _ -> pure Nothing
fastStep _ _ = pure Nothing

-- | A collect of a filtered slice: the builtin @filter@'s kernel or loop
-- into a buffer, then the new array, made by the constructor (a step).
collectOf :: IO (Step Val) -> Val -> Node Val -> MaybeT IO (Step Val)
collectOf general new (Node _ (Filter p (Node _ (Read arr ix)))) = do
  st <- lift (newIORef (St [] [] 0 Nothing []))
  (c, n) <- slice st arr ix
  when (n > filterMost) give
  k <- lift (P.kind arr)
  buf <- lift (P.newUninit k n)
  count <- filterTo p buf 0 arr c n
  pure . Call new [NatVal (fromIntegral count)] $ \case
    BoxedVal b | Just a <- maybeUnwrapBuiltin b -> do
      ka <- P.kind a
      size <- P.size a
      if ka == k && size >= count
        then Done (BoxedVal (wrapBuiltin a)) <$ Blocks.copyInto a buf count
        else general
    _ -> general
collectOf _ _ _ = give

-- | The slice's elements that pass, packed from the offset: their number.
filterTo :: Val -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> MaybeT IO Int
filterTo p dst d src s n =
  lift (kernelFilter p dst d src s n) >>= \case
    Just k -> pure (fromIntegral k)
    Nothing -> MaybeT (lambdaFilter p dst d src s n)

-- | A reduce of an array's slice by a function with a kernel: the kernel
-- the builtin @reduce@ runs, which combines in the same order.
reduceOf :: Val -> Val -> Node Val -> MaybeT IO Val
reduceOf z@(Val _ ztag@(UnboxedTypeTag _)) f (Node _ (Read arr ix)) = do
  st <- lift (newIORef (St [] [] 0 Nothing []))
  (c, n) <- slice st arr ix
  w <- MaybeT (kernelReduce z f arr c n)
  pure (Val (fromIntegral w) ztag)
-- a filtered slice, mapped, reduced: the builtins' way, each a kernel or
-- a compiled loop over a buffer of the elements that passed
reduceOf z@(Val _ ztag@(UnboxedTypeTag _)) f x
  | (gs, Node _ (Filter p (Node _ (Read arr ix)))) <- maps [] x = do
      -- (under the JIT the walk's loop does it in one pass, the
      -- reduction in its registers)
      jit <- lift fusedAvailable
      when jit give
      st <- lift (newIORef (St [] [] 0 Nothing []))
      (c, n) <- slice st arr ix
      when (n > filterMost) give
      k <- lift (P.kind arr)
      -- a reduction has z in its holes, at their slots: packing the
      -- elements that pass gives the same only for an operation of
      -- whole numbers that is associative and commutative, from its
      -- identity
      let identities =
            [ (t <> op, w)
            | t <- ["Nat.", "Int."],
              (op, w) <- [("+", 0), ("*", 1), ("and", maxBound), ("or", 0), ("xor", 0)]
            ] ::
              [(Text, Word64)]
          exact = case (recognize f, z) of
            (Just (Fn name), Val zu _) -> k `elem` [Nats, Ints] && lookup name identities == Just (fromIntegral zu)
            _ -> False
      unless exact give
      buf <- lift (P.newUninit k n)
      count <- filterTo p buf 0 arr c n
      when (count > 0) $ forM_ gs \g -> do
        done <- lift (lambdaMap g buf 0 buf 0 count)
        unless (done == count) give
      w <- MaybeT (kernelReduce z f buf 0 count)
      pure (Val (fromIntegral w) ztag)
  where
    -- the maps over a node, innermost first
    maps acc (Node _ (Map g y)) = maps (g : acc) y
    maps acc y = (acc, y)
reduceOf _ _ _ = give

-- | The most slots the builtins' way of filtering is used for: it makes
-- the mask of every slot before it packs any, which past the caches is
-- slower than the walk's blocks (at 10 million floats, 548 ps a slot
-- against 407).
filterMost :: Int
filterMost = 1048576

-- | A read at the space's indices plus a number, as a slice in bounds: its
-- offset and length.
slice :: IORef St -> MPrimArr -> Node Val -> MaybeT IO (Int, Int)
slice st arr ix = do
  c <- offset st ix
  n <- maybe give pure . stSpace =<< lift (readIORef st)
  k <- lift (P.kind arr)
  when (k == Bits) give
  size <- lift (P.size arr)
  -- checked once: the loop's offsets into the array are in bounds
  unless (n == 0 || (c >= 0 && c <= size && n <= size - c)) give
  pure (if n == 0 then 0 else c, n)

give :: MaybeT IO a
give = MaybeT (pure Nothing)

-- | The nodes seen so far, last first, with their positions, and the
-- space's length: every expand's, which must agree.
data St = St
  { stNodes :: ![(Word64, Int)],
    stDescs :: ![Desc],
    stCount :: !Int,
    stSpace :: !(Maybe Int),
    -- | the arrays read, each with the offset it is read from
    stArrays :: ![(MPrimArr, Int)]
  }

writeOf :: MPrimArr -> Word64 -> Node Val -> MaybeT IO Val
-- a scan of an array's slice by a function with a kernel, into another
-- array: the kernel the builtin @scan@ runs
writeOf dst off (Node _ (Scan z f (Node _ (Read arr ix)))) = do
  st <- lift (newIORef (St [] [] 0 Nothing []))
  (c, n) <- slice st arr ix
  o <- destination dst off n
  when (P.sameMPrimArr dst arr) give
  ok <- lift (kernelScan z f dst o arr c n)
  unless ok give
  pure (NatVal (fromIntegral n))
-- the slots of a filtered slice that pass, packed (the reference's
-- @compact@: a child slot under each): the builtin @filter@. With room for
-- every slot, as the builtin asks, no write can fail.
writeOf dst off (Node _ (Broadcast l (Node _ (Expand (Node _ (Map one l'))))))
  | nodeId l == nodeId l',
    Filter p (Node _ (Read arr ix)) <- nodeOp l = do
      k1 <- MaybeT (lambda 1 one)
      unless (lamConst k1 == Just 1) give
      st <- lift (newIORef (St [] [] 0 Nothing []))
      (c, n) <- slice st arr ix
      when (n > filterMost) give
      o <- destination dst off n
      when (P.sameMPrimArr dst arr) give
      NatVal . fromIntegral <$> filterTo p dst o arr c n
-- the reference's @convolve@ (a fold over pairs of tap and input, in a
-- child space): the builtin @convolve@'s loop, with no child slots
writeOf dst off (Node _ (Fold z@(Val _ (UnboxedTypeTag _)) f x))
  | Just len <- convolveLength x = do
      n <- case len of
        Val u (UnboxedTypeTag _) | u >= 0 -> pure u
        _ -> give
      (l, kern, kOff, kLen, xarr, xOff, xsize) <- MaybeT (Blocks.recognizeConvolve (rootIndices n) x f)
      when (planChecked (lamPlan l)) give
      -- every output's inputs in bounds, else the general path raises
      unless (n == 0 || (xOff >= 0 && kLen >= 0 && xOff + n - 1 + kLen <= xsize)) give
      o <- destination dst off n
      when (P.sameMPrimArr dst kern || P.sameMPrimArr dst xarr) give
      let Val zu _ = z
      (conv, release) <- lift (convolveRunner l)
      r <- lift (conv (fromIntegral zu) dst o kern kOff kLen xarr xOff n)
      lift release
      unless (r == n) give
      pure (NatVal (fromIntegral n))
  where
    -- the length of the space of outputs, from where 'recognizeConvolve'
    -- finds it: under the kernel's read
    convolveLength nd
      | ZipWith _ a _ <- nodeOp nd,
        Read _ ka <- nodeOp a,
        Map _ j <- nodeOp ka,
        Expand lnode <- nodeOp j,
        Map _ r <- nodeOp lnode,
        Expand (Node _ (Scalar v)) <- nodeOp r =
          Just v
      | otherwise = Nothing
    -- the indices of a root space of the outputs' length
    rootIndices n nd = case nodeOp nd of
      Expand (Node _ (Scalar (Val u (UnboxedTypeTag _)))) -> u == n
      _ -> False
writeOf dst off x = do
  -- a write of an array as it is has nothing to fuse
  unless (computes x) give
  jit <- lift fusedAvailable
  unless jit give
  st <- lift (newIORef (St [] [] 0 Nothing []))
  px <- place st x
  s <- lift (readIORef st)
  n <- maybe give pure (stSpace s)
  o <- destination dst off n
  -- a destination the run reads is written after every read: by this
  -- loop only when it is read at the slots it is written at (a map in
  -- place), where each slot's reads come before its write. (These plans
  -- check nothing and the slices are inside, so the loop can't stop
  -- partway.)
  when (any (\(a, c) -> P.sameMPrimArr dst a && c /= o) (stArrays s)) give
  f <- MaybeT (fuse (reverse (stDescs s)) [ToArray px dst (plain off)])
  let block base
        | base >= n = pure True
        | otherwise = do
            ok <- runFused f base (min Blocks.inPlaceBlock (n - base))
            if ok then block (base + Blocks.inPlaceBlock) else pure False
  ok <- lift (block 0)
  -- not expected of plans that check nothing; the destination isn't read,
  -- so the general path can do it all again
  unless ok give
  pure (NatVal (fromIntegral n))
  where
    computes nd = case nodeOp nd of
      Map {} -> True
      ZipWith {} -> True
      _ -> False

-- | A write's offset, if its slots are in the destination's bounds.
destination :: MPrimArr -> Word64 -> Int -> MaybeT IO Int
destination dst off n = do
  k <- lift (P.kind dst)
  when (k == Bits) give
  size <- lift (P.size dst)
  let o = fromIntegral off :: Int
  unless (o >= 0 && o <= size && n <= size - o) give
  pure o

-- | A node's position in the loop's description, adding it if it is new.
place :: IORef St -> Node Val -> MaybeT IO Int
place st nd@(Node i op) = do
  s <- lift (readIORef st)
  case lookup i (stNodes s) of
    Just p -> pure p
    Nothing -> do
      d <- case op of
        Expand _ -> DIota <$ space st nd
        Read arr ix -> do
          (c, _) <- slice st arr ix
          lift (modifyIORef' st \t -> t {stArrays = (arr, c) : stArrays t})
          pure (DSlice arr (plain (fromIntegral c)))
        Map f y -> do
          py <- place st y
          l <- planned [AWord] f
          pure (DPlan (lamInfo l) (map plain (lamCaps l)) [py])
        ZipWith f a b -> do
          pa <- place st a
          pb <- place st b
          l <- planned [AWord, AWord] f
          pure (DPlan (lamInfo l) (map plain (lamCaps l)) [pa, pb])
        _ -> give
      lift . atomicModifyIORef' st $ \t ->
        let p = stCount t
         in (t {stNodes = (i, p) : stNodes t, stDescs = d : stDescs t, stCount = p + 1}, p)

-- | A lambda of words to a word that checks nothing.
planned :: [ArgShape] -> Val -> MaybeT IO Lam
planned shapes f =
  lift (lambdaShaped shapes f) >>= \case
    Just [l] | not (planBits (lamPlan l)), not (planChecked (lamPlan l)) -> pure l
    _ -> give

-- | Notes the length of an expand of a number.
space :: IORef St -> Node Val -> MaybeT IO ()
space st = \case
  Node _ (Expand (Node _ (Scalar (Val u (UnboxedTypeTag _))))) -> do
    s <- lift (readIORef st)
    case stSpace s of
      Nothing -> do
        when (u < 0) give
        lift (writeIORef st s {stSpace = Just u})
      Just n -> unless (u == n) give
  _ -> give

-- | @c@, when the node holds @c + i@ at slot @i@: the space's indices, or
-- those plus a number.
offset :: IORef St -> Node Val -> MaybeT IO Int
offset st ix = case nodeOp ix of
  Expand _ -> 0 <$ space st ix
  Map f y@(Node _ (Expand _)) -> do
    space st y
    l <- MaybeT (lambda 1 f)
    maybe give (pure . fromIntegral) (lamAddConst l)
  _ -> give
