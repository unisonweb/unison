{-# LANGUAGE ScopedTypeVariables #-}

-- | The generic path of loops (Loop/README.md, beside this file): a run
-- materializes the graph node by node, the way the reference
-- implementation (Loop/reference.u) defines each operation.
-- Every faster path is checked against this one.
--
-- A node's slots are a value or a gap at each path of its space. The
-- space is kept level by level: for each slot of a level, the size of the
-- segment under it, or nothing for a gap (a parent gap, with no segment).
--
-- The structural work is Haskell. Applying a Unison function is not
-- something Haskell can do, so a run is a coroutine: it runs until it
-- needs a function applied, then returns the call ('Call') to the
-- intermediate code driving it (@Loop.run@, in
-- "Unison.Runtime.Builtin.Loop"), which applies the function and resumes
-- the run with the result. The functions of a loop are pure, and the
-- constructor given to @collect@ is only ever applied, so nothing here
-- depends on when a call happens.
module Unison.Runtime.Loop
  ( start,
    wholeDone,
    resume,
    LoopFailure (..),
  )
where

import Control.Exception (Exception, throwIO, try)
import Control.Monad (foldM, forM, forM_, join, unless, when, zipWithM, zipWithM_)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (ContT (..))
import Data.Functor ((<&>))
import Data.IORef
import Data.IntMap.Strict qualified as IM
import Data.IntSet qualified as IS
import Data.List (tails)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Primitive.Array qualified as PA
import Data.Vector qualified as V
import Data.Word (Word64)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import Unison.Runtime.Builtin.Decls qualified as Ty
import Unison.Runtime.Loop.Graph
import Unison.Runtime.Loop.IR.Values qualified as Values
import Unison.Runtime.Loop.IR.Walk qualified as IR
import Unison.Runtime.PrimitiveArray (MPrimArr)
import Unison.Runtime.PrimitiveArray qualified as P
import Unison.Runtime.PrimitiveArray.Ops qualified as Ops
import Unison.Runtime.Stack
  ( BuiltinForeign (..),
    Val (..),
    floatTypeTag,
    pattern BoolVal,
    pattern BoxedVal,
    pattern IntVal,
    pattern NatVal,
  )
import Unison.Runtime.Stack qualified as F
import Unison.Runtime.TypeTags qualified as TT
import Unison.Util.Text (Text)
import Unison.Util.Text qualified as Util.Text

-- | A failure a run raises, as a Unison exception.
newtype LoopFailure = LoopFailure (F.Failure Val)

instance Show LoopFailure where
  show (LoopFailure (F.Failure _ msg _)) = "LoopFailure " <> show (Util.Text.toString msg)

instance Exception LoopFailure

-- | The slots of a node: its space, level by level from the scalar's one
-- slot down, and the deepest level's values.
data Slots = Slots
  { -- | for each slot of each level, the size of its segment, or Nothing
    -- for a gap; empty for the scalar space
    shape :: [V.Vector (Maybe Int)],
    -- | each slot of the deepest level, in path order
    vals :: V.Vector (Maybe Val)
  }

depth :: Slots -> Int
depth = length . shape

-- | The segments of the deepest level, one per slot of the level above;
-- the scalar's one slot is a segment of one.
segments :: Slots -> [Maybe (V.Vector (Maybe Val))]
segments (Slots [] vs) = [Just vs]
segments (Slots sh vs) = go 0 (V.toList (last sh))
  where
    go _ [] = []
    go i (Nothing : rest) = Nothing : go i rest
    go i (Just n : rest) = Just (V.slice i n vs) : go (i + n) rest

-- | The slots with each segment replaced.
withSegments :: Slots -> [Maybe (V.Vector (Maybe Val))] -> Slots
withSegments s segs = s {vals = V.concat (catMaybes segs)}

-- | The space one level up: the slots of the level above, each its
-- segment's result, a gap for a parent gap.
up :: Slots -> [Maybe Val] -> Slots
up (Slots sh _) xs = Slots (init sh) (V.fromList xs)

-- | A run's state: each node's slots once computed, and the writes asked
-- for, in order, with the indices each writes.
data Run = Run
  { memo :: IORef (IM.IntMap Slots),
    writes :: IORef [(MPrimArr, IS.IntSet, M ())],
    -- | each node's depth
    depths :: IM.IntMap Int,
    -- | the results a walk could compute (Unison.Runtime.Loop.IR.Walk): in
    -- the scalar space, reading a root space; none when walks are off
    sinks :: [Node Val],
    -- | the walks of writes done in place, after every node and before
    -- the other writes
    finals :: IORef [M ()],
    -- | the graph's nodes, children first
    nodes :: [Node Val],
    -- | the nodes over the space of @Loop.nats@ ('endlessOf')
    endless :: IS.IntSet,
    -- | the nodes of a flatMap's function that read its argument
    -- ('boundOf')
    bounds :: IS.IntSet,
    -- | Rows with no last slot (@Loop.nats@ in a function given to
    -- @Loop.flatMap@) are worked out as far as so many slots ('cap'), and
    -- a segment that goes on past them is /open/: for a node, at each
    -- level, the segments that are ('opens'). An open segment's slots are
    -- right as far as they go: a @takeThrough@ that passes inside one
    -- closes it, and a result that needs a whole open segment starts the
    -- run again with twice the slots ('retry').
    cap :: Int,
    opens :: IORef (IM.IntMap [IS.IntSet]),
    -- | the segments that a @takeThrough@ closed, or that are made from
    -- such: they have no length of their own, only an end, so a later
    -- @takeThrough@ that passes inside one ends it there
    ends :: IORef (IM.IntMap [IS.IntSet]),
    -- | how many functions' loops are being worked out
    inBody :: IORef Int,
    retry :: IO (Step Val)
  }

-- | A result needs more slots of an open segment: the run again, with more.
newtype NeedMore = NeedMore (IO (Step Val))

instance Show NeedMore where
  show _ = "NeedMore"

instance Exception NeedMore

needMore :: Run -> M a
needMore run = io (throwIO (NeedMore (retry run)))

-- | A node's open segments, level by level; none: the empty list.
openOf :: Run -> Node Val -> M [IS.IntSet]
openOf run n = io (fromMaybe [] . IM.lookup (key n) <$> readIORef (opens run))

setOpen :: Run -> Node Val -> [IS.IntSet] -> M ()
setOpen run nd o =
  io . modifyIORef' (opens run) $
    if all IS.null o then IM.delete (key nd) else IM.insert (key nd) o

endOf :: Run -> Node Val -> M [IS.IntSet]
endOf run n = io (fromMaybe [] . IM.lookup (key n) <$> readIORef (ends run))

setEnd :: Run -> Node Val -> [IS.IntSet] -> M ()
setEnd run nd o =
  io . modifyIORef' (ends run) $
    if all IS.null o then IM.delete (key nd) else IM.insert (key nd) o

-- | The open segments of the deepest level, and of the levels above it.
deepestOpen :: [IS.IntSet] -> IS.IntSet
deepestOpen = \case
  [] -> IS.empty
  o -> last o

aboveOpen :: [IS.IntSet] -> [IS.IntSet]
aboveOpen = \case
  [] -> []
  o -> init o

-- | As many levels as a depth.
levelsOpen :: Int -> [IS.IntSet] -> [IS.IntSet]
levelsOpen d = \case
  [] -> replicate d IS.empty
  o -> o

type M = ContT (Step Val) IO

io :: IO a -> M a
io = lift

-- | A read of a buffer that can be read once ('Eval.reading'): a second
-- read is of a run that has ended.
once :: IO Bool -> IO ()
once act = act >>= \ok -> unless ok (throwIO (LoopFailure (F.Failure Ty.miscFailureRef "Loop.run: the run has ended" unitVal)))

-- | The result of applying a function.
apply :: Val -> [Val] -> M Val
apply f args = ContT \k -> pure (Call f args k)

failWith :: Text -> M a
failWith msg = io (throwIO (LoopFailure (F.Failure Ty.miscFailureRef msg unitVal)))

outOfBounds :: Text -> Int -> IO a
outOfBounds name i =
  throwIO (LoopFailure (F.Failure Ty.arrayFailureRef (name <> ": array index out of bounds") (NatVal (fromIntegral i))))

unitVal :: Val
unitVal = BoxedVal F.unitClosure

-- | A run of the loop, not started.
start :: Node Val -> IO (Phase Val)
start root
  -- (the one IR runs every graph itself)
  | IR.mode /= IR.Off =
      pure . Start $ case nodeOp root of
        Collect {} -> whole root >>= maybe (startGeneral root) pure
        _ -> startGeneral root
  | otherwise = pure (Start (startGeneral root))

-- | A run that is one result of the one IR, with no scalar to work out
-- first: the result, without the run's bookkeeping. Nothing if the graph
-- isn't that, or the program was abandoned (nothing has been written).
whole :: Node Val -> IO (Maybe (Step Val))
-- (a scalar as an Optional: the scalar's run, a gap giving None)
whole (Node _ (Optionally n)) =
  IR.walkWhole n <&> \case
    Just (Values.RScalar v) -> Just (Done (optionalVal v))
    _ -> Nothing
whole root =
  IR.walkWhole root >>= \case
    Nothing -> pure Nothing
    Just r -> case (nodeOp root, r) of
      (_, Values.RScalar (Just v)) -> pure (Just (Done v))
      (Write {}, Values.RWrite count w) -> Just (Done (NatVal count)) <$ w
      (Scatter {}, Values.RWrite _ w) -> Just (Done unitVal) <$ w
      (Partition {}, Values.RPartition counts w) -> Just (Done (BoxedVal (wrapBuiltin counts))) <$ w
      (Collect new _, Values.RCollect buf count done) -> pure (Just (collected new count (\arr -> once (done (Values.copyInto arr buf count)))))
      (Collect new _, Values.RCollectBits buf count done) -> pure (Just (collected new count (\arr -> once (done (Values.packBits arr buf count)))))
      (_, Values.RBoxed xs) -> pure (Just (Done (BoxedVal (wrapBuiltin (PA.arrayFromList xs :: PA.Array Val)))))
      _ -> pure Nothing
  where
    collected new count fill =
      Call new [NatVal (fromIntegral count)] \res -> do
        arr <- case res of
          BoxedVal c | Just a <- maybeUnwrapBuiltin c -> pure a
          _ -> throwIO (LoopFailure (F.Failure Ty.miscFailureRef "Loop.Sink.collect: the constructor did not give an array" unitVal))
        size <- P.size arr
        when (size < count) (outOfBounds "Loop.Sink.collect" size)
        Done (BoxedVal (wrapBuiltin arr)) <$ fill arr

-- | 'whole', when it needs no step.
wholeDone :: Node Val -> IO (Maybe Val)
wholeDone root = case nodeOp root of
  Collect {} -> pure Nothing
  _ ->
    (<$> whole root) \case
      Just (Done v) -> Just v
      _ -> Nothing

-- | The general path: every node, by walks where they apply.
startGeneral :: Node Val -> IO (Step Val)
startGeneral = startGeneralAt 8

-- | (With how many slots a row with no last slot is worked out as far
-- as: a multiple of 8, which scan's order is by.)
startGeneralAt :: Int -> Node Val -> IO (Step Val)
startGeneralAt slotsCap root = do
  let nodes = graph root
      ds = foldl (\m nd -> IM.insert (key nd) (depthIn m nd) m) IM.empty nodes
      depthOf' nd = ds IM.! key nd
      -- (the one IR takes a result from any depth)
      sinkOf nd = case nodeOp nd of
        Reduce _ _ x -> depthOf' x == 1
        Fold _ _ x -> depthOf' x == 1
        FoldLeft _ _ x -> depthOf' x == 1
        Write _ _ x -> depthOf' x >= 1
        Collect _ x -> depthOf' x >= 1
        CollectBoxed x -> depthOf' x >= 1
        Partition _ _ x -> depthOf' x >= 1
        Scatter _ _ i x -> depthOf' i >= 1 && depthOf' x == depthOf' i
        _ -> False
  -- a write staged by a walk is not checked against the run's other
  -- writes, so walks are off when an array is written twice
  dsts <- concat <$> mapM written nodes
  twice <- or <$> sequence [(P.sameMPrimArr a b &&) <$> pure True | (i, a) <- zip [0 :: Int ..] dsts, (j, b) <- zip [0 ..] dsts, i < j]
  -- (what a function given to a flatMap made from its argument is not a
  -- result of the run: its flatMap computes it for each slot's value)
  let bound = boundOf nodes
      ss = if IR.mode /= IR.Off && not twice then filter (\nd -> sinkOf nd && IS.notMember (key nd) bound) nodes else []
  let again
        | slotsCap >= 2 ^ (22 :: Int) = throwIO (LoopFailure (F.Failure Ty.miscFailureRef "Loop.flatMap: of a loop with no last slot that no Loop.takeThrough ends" unitVal))
        | otherwise = startGeneralAt (slotsCap * 2) root
  run <- Run <$> newIORef IM.empty <*> newIORef [] <*> pure ds <*> pure ss <*> newIORef [] <*> pure nodes <*> pure (endlessOf nodes) <*> pure bound <*> pure slotsCap <*> newIORef IM.empty <*> newIORef IM.empty <*> newIORef 0 <*> pure again
  runContT (runLoop run root) (pure . Done)
  where
    written nd = pure case nodeOp nd of
      Write a _ _ -> [a]
      Scatter _ a _ _ -> [a]
      Partition _ a _ -> [a]
      _ -> []

key :: Node v -> Int
key = fromIntegral . nodeId

-- | The nodes that read the argument of a function given to @Loop.flatMap@
-- (a 'Placeholder') that no flatMap of their own graphs is of: those of a
-- function's loop that read its argument. Given the graph's nodes, children
-- first.
boundOf :: [Node Val] -> IS.IntSet
boundOf nodes = IM.keysSet (IM.filter (not . IS.null) free)
  where
    -- each node's placeholders that no flatMap below it is of
    free = foldl (\m nd -> IM.insert (key nd) (freeIn m nd) m) IM.empty nodes
    freeIn m nd = case nodeOp nd of
      Placeholder -> IS.singleton (key nd)
      FlatMap p b l -> IS.union (of' m l) (IS.delete (key p) (of' m b))
      op -> IS.unions (map (of' m) (children op))
    of' m n = fromMaybe IS.empty (IM.lookup (key n) m)

-- | The nodes of a function's loop that read its argument, directly or
-- through other nodes: what is computed again for each slot's value.
readers :: Node Val -> Node Val -> [Node Val]
readers p b = [nd | nd <- nodes, key nd /= key p, IS.member (key nd) reads]
  where
    nodes = graph b
    reads = foldl (\m nd -> if key nd == key p || any (\c -> IS.member (key c) m) (children (nodeOp nd)) then IS.insert (key nd) m else m) IS.empty nodes

-- * Segments with no last slot

-- | The nodes over the space of @Loop.nats@ (Loop/README.md):
-- it, and the loops made from it slot by slot. Given the graph's nodes,
-- children first.
endlessOf :: [Node Val] -> IS.IntSet
endlessOf = foldl (\m nd -> if over m nd then IS.insert (key nd) m else m) IS.empty
  where
    over m nd = case nodeOp nd of
      Naturals -> True
      Scalar _ -> False
      Expand _ -> False
      Reduce {} -> False
      Fold {} -> False
      FoldLeft {} -> False
      Write {} -> False
      Scatter {} -> False
      Collect {} -> False
      CollectBoxed _ -> False
      Partition {} -> False
      -- (a level under each slot, as an expand's)
      FlatMap {} -> False
      Under {} -> False
      Flatten _ -> False
      Unflatten {} -> False
      Parents _ -> False
      -- (worked out whole, with its open segments, as flatten is)
      Concat {} -> False
      Broadcast _ c -> has m c
      Spread _ t -> has m t
      -- (of one with no last slot and one with a length: a parent gap,
      -- since the lengths differ, so over no space; 'evalOp' gives it)
      ZipExact _ a b -> has m a && has m b
      op -> any (has m) (children op)
    has m n = IS.member (key n) m

-- | Before a node is computed from its loops: if one of them is over the
-- space of @Loop.nats@, the node is computed here, with the run's other
-- results over that space that are ready, and this gives True.
--
-- A segment with no last slot is worked out a slot at a time, every node
-- over it in turn, each with whether it has /ended/ by the slot (every
-- slot from it on is a gap): a @takeThrough@ once a slot has passed its
-- test, the others as their loops have. A result reads the slots before
-- its loop's end, so the slots are worked out until every result's loop
-- has ended, and no further: nothing after an end is run. A loop that
-- never ends is not stopped.
endlessly :: Run -> Node Val -> M Bool
endlessly run nd = case nodeOp nd of
  -- (it works its function's loop out itself, as far as the cap)
  FlatMap {} -> pure False
  op
    | not (any over (children op)) -> pure False
    | over nd -> pure False
  -- (of one with no last slot and one with a length: 'evalOp' gives its
  -- parent gap)
  ZipExact {} -> pure False
  -- (what isn't a result of the loop's slots before its end reads the
  -- loop as a whole: worked out as far as the cap, as a function's loop
  -- is, and a result that needs more than that starts again with more)
  op | not (result op) -> do
    io (modifyIORef' (inBody run) (+ 1))
    s <- evalOp run nd
    inheritOpen run nd
    io (modifyIORef' (inBody run) (subtract 1))
    io (modifyIORef' (memo run) (IM.insert (key nd) s))
    pure True
  _ -> do
    done <- io (readIORef (memo run))
    -- (where nothing cuts the loop a result reads, it could only run for
    -- ever: a failure instead)
    unless (cut nd) $
      failWith (Util.Text.pack (opName (nodeOp nd)) <> ": of a loop with no last slot that no Loop.takeThrough ends")
    let pending = [c | c <- nodes run, key c /= key nd, IM.notMember (key c) done, result (nodeOp c), any over (children (nodeOp c)), cut c]
        -- (one whose scalars are computed, or need no result over the space)
        free c = all (\i -> IM.member (key i) done || not (any over (graph i))) (let (_, ss, _) = upstream [c] in ss)
        results = nd : filter free pending
        (_, scalars, withLength) = upstream results
    given <- IM.fromList <$> forM scalars \i -> (key i,) . scalarOf <$> eval run i
    -- the root loops with a length combined with these: whole
    bounded <- IM.fromList <$> forM withLength \i -> (key i,) <$> eval run i
    let -- whether a loop over the space has a gap for the root's one parent
        -- slot (no segment): from a loop with a length that has one, as
        -- the two line up
        rootGap x
          | not (over x) = case IM.lookup (key x) bounded of
              Just sl -> case shape sl of
                [lvl] -> maybe True (const False) (join (lvl V.!? 0))
                _ -> False
              Nothing -> False
          | otherwise = case nodeOp x of
              ZipWith _ a b -> rootGap a || rootGap b
              ZipExact _ a b -> rootGap a || rootGap b
              AlignWith _ _ _ a b -> rootGap a && rootGap b
              Concat a b -> rootGap a && rootGap b
              Broadcast _ c -> rootGap c
              Spread _ t -> rootGap t
              op -> any rootGap (children op)
    carried <- io (newIORef IM.empty)
    let go :: Int -> IM.IntMap [Maybe Val] -> IM.IntMap Int -> M (IM.IntMap [Maybe Val], IM.IntMap Int)
        go j kept ends = do
          -- a slot: only what a result that hasn't ended reads of it
          seen <- io (newIORef IM.empty)
          let need = slot (endless run) bounded given j seen carried
              -- whether a result's loop has ended by the slot
              endedBy c = case nodeOp c of
                -- (a pair where both hold one)
                Scatter _ _ i v -> need i >>= \(_, e) -> if e then pure True else snd <$> need v
                op -> and <$> mapM (fmap snd . need) (filter over (children op))
              live = [c | c <- results, IM.notMember (key c) ends]
          flags <- mapM endedBy live
          let ends' = foldl (\m (c, e) -> if e then IM.insert (key c) j m else m) ends (zip live flags)
              still = IM.elems (IM.fromList [(key x, x) | (c, False) <- zip live flags, x <- children (nodeOp c), over x])
          if null still
            then pure (kept, ends')
            else do
              vs <- io (readIORef seen)
              go (j + 1) (foldl (\m x -> IM.insertWith (++) (key x) [maybe Nothing fst (IM.lookup (key x) vs)] m) kept still) ends'
    (kept, ends) <- go 0 IM.empty IM.empty
    -- each result, from the slots before its loop's end
    forM_ results \c -> do
      let n = ends IM.! key c
          mine = filter over (children (nodeOp c))
      forM_ mine \x ->
        io . modifyIORef' (memo run) . IM.insert (key x) $
          if rootGap x
            then Slots [V.singleton Nothing] V.empty
            else Slots [V.singleton (Just n)] (V.fromList (take n (reverse (IM.findWithDefault [] (key x) kept))))
      s <- evalOp run c
      io (modifyIORef' (memo run) (\m -> IM.insert (key c) s (foldr (IM.delete . key) m mine)))
    pure True
  where
    over n = IS.member (key n) (endless run)
    result = \case
      Reduce {} -> True
      Fold {} -> True
      FoldLeft {} -> True
      Collect {} -> True
      CollectBoxed _ -> True
      Partition {} -> True
      Scatter {} -> True
      -- (the slots before its loop's end are a segment of that length:
      -- what an expand puts a space under, and what a write numbers)
      Expand _ -> True
      Write {} -> True
      _ -> False
    -- whether a takeThrough could end the loop a result reads
    cut c = case nodeOp c of
      Scatter _ _ i v -> ends i || ends v
      op -> all ends (filter over (children op))
    ends n = case nodeOp n of
      -- (a loop with a length)
      _ | not (over n) -> True
      TakeThrough {} -> True
      Transduce {} -> True
      Unflatten l _ -> ends l
      Naturals -> False
      Index x -> ends x
      ZipWith _ a b -> ends a || ends b
      ZipExact _ a b -> ends a || ends b
      AlignWith _ _ _ a b -> ends a && ends b
      Broadcast _ c -> ends c
      Spread _ t -> ends t
      op -> any ends (filter over (children op))
    -- the nodes over the space that some results read, children first,
    -- the scalars those read, and the root loops with a length they are
    -- combined with
    upstream cs =
      let visit (seen, ls, ss, bs) n
            | IS.member (key n) seen = (seen, ls, ss, bs)
            | over n =
                let (seen', ls', ss', bs') = foldl visit (IS.insert (key n) seen, ls, ss, bs) (children (nodeOp n))
                 in (seen', n : ls', ss', bs')
            | depths run IM.! key n == 0 = (IS.insert (key n) seen, ls, n : ss, bs)
            | otherwise = (IS.insert (key n) seen, ls, ss, n : bs)
          (_, ls0, ss0, bs0) = foldl visit (IS.empty, [], [], []) (concatMap (filter over . children . nodeOp) cs)
       in (reverse ls0, reverse ss0, reverse bs0)

-- | What a node keeps from one slot of a segment to the next.
data Carried
  = -- | a @takeThrough@: a slot has passed its test
    Passed
  | -- | a @scanLeft@'s running value
    Running Val
  | -- | a @scan@: the running value before the slot's block of 8, and the
    -- slots of the block so far
    Block Val [Val]

-- | A node's value at a slot of a segment with no last slot, and whether
-- the node has ended by the slot: worked out when first asked for, with
-- what it reads of the slot. So what nothing reads any more (the loop of
-- a @takeThrough@ that a slot has passed) isn't run. Given the nodes over
-- the space, the scalars' values, the slot's values so far and what the
-- nodes carry from slot to slot.
slot :: IS.IntSet -> IM.IntMap Slots -> IM.IntMap (Maybe Val) -> Int -> IORef (IM.IntMap (Maybe Val, Bool)) -> IORef (IM.IntMap Carried) -> Node Val -> M (Maybe Val, Bool)
slot over bounded given j seen carrying nd =
  io (IM.lookup k <$> readIORef seen) >>= \case
    Just r -> pure r
    Nothing -> do
      carried <- io (readIORef carrying)
      (v, e, c) <- work carried
      io (modifyIORef' seen (IM.insert k (v, e)))
      forM_ c \c' -> io (modifyIORef' carrying (IM.insert k c'))
      pure (v, e)
  where
    k = key nd
    number = Just (NatVal (fromIntegral j))
    at :: Text -> Node Val -> M (Maybe Val, Bool)
    at name x
      | IS.member (key x) over = slot over bounded given j seen carrying x
      -- a root loop with a length: its slot, and whether it has ended by
      -- it (a parent gap: no slots)
      | Just s <- IM.lookup (key x) bounded = pure case shape s of
          [lvl] | Just (Just n) <- lvl V.!? 0 -> (if j < n then vals s V.! j else Nothing, j >= n)
          _ -> (Nothing, True)
      | otherwise = failWith (name <> ": not a loop of a root space")
    work :: IM.IntMap Carried -> M (Maybe Val, Bool, Maybe Carried)
    work carried = case nodeOp nd of
      Naturals -> pure (number, False, Nothing)
      -- (every slot before its loop's end holds its number)
      Index x -> do
        (_, e) <- at "Loop.index" x
        pure (if e then Nothing else number, e, Nothing)
      Read arr x -> do
        (v, e) <- at "Loop.read" x
        size <- io (P.size arr)
        r <- forM v \i -> do
          i' <- natOf i
          unless (i' < size) . io $ outOfBounds "Loop.read" i'
          io (primRead arr i')
        pure (r, e, Nothing)
      ReadBoxed arr x -> do
        (v, e) <- at "Loop.readBoxed" x
        r <- forM v \i -> do
          i' <- natOf i
          unless (i' < PA.sizeofArray arr) . io $ outOfBounds "Loop.readBoxed" i'
          pure (PA.indexArray arr i')
        pure (r, e, Nothing)
      Search arr x -> do
        (v, e) <- at "Loop.searchSorted" x
        r <- forM v (io . searchIn arr)
        pure (r, e, Nothing)
      Map f x -> do
        (v, e) <- at "Loop.map" x
        r <- traverse (\a -> apply f [a]) v
        pure (r, e, Nothing)
      Filter p x -> do
        (v, e) <- at "Loop.filter" x
        r <- case v of
          Nothing -> pure Nothing
          Just a -> (\b -> if b then Just a else Nothing) <$> (apply p [a] >>= boolOf)
        pure (r, e, Nothing)
      Somes x -> do
        (v, e) <- at "Loop.somes" x
        r <- join <$> traverse optionalOf v
        pure (r, e, Nothing)
      TakeThrough p x -> case IM.lookup k carried of
        -- (its loop isn't read again)
        Just Passed -> pure (Nothing, True, Nothing)
        _ ->
          at "Loop.takeThrough" x >>= \case
            (Nothing, e) -> pure (Nothing, e, Nothing)
            (Just a, e) -> do
              hit <- apply p [a] >>= boolOf
              pure (Just a, e, if hit then Just Passed else Nothing)
      Transduce z f x -> case IM.lookup k carried of
        -- (it has ended: its loop isn't read again)
        Just Passed -> pure (Nothing, True, Nothing)
        c ->
          at "Loop.transduce" x >>= \case
            (Nothing, e) -> pure (Nothing, e, Nothing)
            (Just a, e) -> do
              let st = case c of
                    Just (Running v) -> v
                    _ -> z
              apply f [st, a] >>= stepOf >>= \case
                (Just st', b) -> pure (b, e, Just (Running st'))
                (Nothing, Just b) -> pure (Just b, e, Just Passed)
                (Nothing, Nothing) -> pure (Nothing, True, Just Passed)
      ZipWith f a b -> zipSlot "Loop.zipWith" f a b
      -- (both with no last slot: the lengths aren't compared)
      ZipExact f a b -> zipSlot "Loop.zipExactWith" f a b
      AlignWith l r f a b -> do
        (va, ea) <- at "Loop.alignWith" a
        (vb, eb) <- at "Loop.alignWith" b
        -- (past one side's end, that side is a gap)
        let va' = if ea then Nothing else va
            vb' = if eb then Nothing else vb
        v <- case (va', vb') of
          (Just x, Just y) -> Just <$> apply f [x, y]
          (Just x, Nothing) -> Just <$> apply l [x]
          (Nothing, Just y) -> Just <$> apply r [y]
          (Nothing, Nothing) -> pure Nothing
        pure (v, ea && eb, Nothing)
      ScanLeft z f x -> do
        (v, e) <- at "Loop.scanLeft" x
        let acc = case IM.lookup k carried of
              Just (Running a) -> a
              _ -> z
        case v of
          Nothing -> pure (Nothing, e, Nothing)
          Just a -> do
            acc' <- apply f [acc, a]
            pure (Just acc', e, Just (Running acc'))
      -- in scan's order: the slot's block of 8 as far as the slot
      Scan z f x -> do
        (v, e) <- at "Loop.scan" x
        let (before, block) = case IM.lookup k carried of
              Just (Block c b) -> (c, b)
              _ -> (z, [])
            block' = block ++ [fromMaybe z v]
        outs <- scanOrder before f block'
        let out = last outs
        pure (out <$ v, e, Just (if length block' == 8 then Block out [] else Block before block'))
      Broadcast p c -> do
        (v, e) <- at "Loop.broadcast" c
        pure (join (IM.lookup (key p) given) <* v, e, Nothing)
      Spread s t -> do
        (v, e) <- at "Loop.spread" t
        pure (join (IM.lookup (key s) given) <* v, e, Nothing)
      op -> failWith (Util.Text.pack (opName op) <> ": not of the slots of a loop with no last slot")
    -- (a loop with a length and one with none: the result has the length,
    -- so it ends where the one with a length does, and holds gaps past
    -- the other's end. Two with none: it ends where either does.)
    zipSlot name f a b = do
      let sized x = IS.notMember (key x) over
      (va, ea) <- at name a
      if ea && (sized a || not (sized b))
        then pure (Nothing, True, Nothing)
        else do
          (vb, eb) <- at name b
          let ended = case (sized a, sized b) of
                (True, False) -> ea
                (False, True) -> eb
                _ -> ea || eb
          r <- case (va, vb) of
            (Just x, Just y) | not (ea || eb) -> Just <$> apply f [x, y]
            _ -> pure Nothing
          pure (r, ended, Nothing)

-- | Continues a run: from the start, or with the result of the function
-- it was waiting for. Gives the next phase, or the failure it raised.
resume :: Phase Val -> Val -> IO (Either (F.Failure Val) (Phase Val))
resume ph v = do
  -- (a result that needed more slots of a row with no last slot: the run
  -- again, as often as it does)
  let more act =
        try act >>= \case
          Left (NeedMore again) -> more again
          Right x -> pure x
  r <- try . more $ case ph of
    Start m -> m
    Waiting _ _ k -> k v
    Finished _ -> throwIO (LoopFailure (F.Failure Ty.miscFailureRef "Loop.run: the run has ended" unitVal))
    Broken -> throwIO (LoopFailure (F.Failure Ty.miscFailureRef "Loop.run: the run has ended" unitVal))
  pure case r of
    Left (LoopFailure e) -> Left e
    Right (Done x) -> Right (Finished x)
    Right (Call f args k) -> Right (Waiting f args k)

-- | Every read, then every write, then the scalar's value.
runLoop :: Run -> Node Val -> M Val
runLoop run root = do
  s <- eval run root
  ws <- io (reverse <$> readIORef (writes run))
  checkOverlaps ws
  -- the writes in place first: they read the arrays as they were
  io (writeIORef (writes run) [])
  sequence_ . reverse =<< io (readIORef (finals run))
  ws' <- io (reverse <$> readIORef (writes run))
  sequence_ [w | (_, _, w) <- ws ++ ws']
  case V.toList (vals s) of
    [Just r] -> pure r
    -- (a sink's result is never a gap: valueOptional makes a gap None)
    _ -> failWith "Loop.Sink.run: the result is a gap"

-- | Two writes to one array whose indices meet raise, before anything is
-- written.
checkOverlaps :: [(MPrimArr, IS.IntSet, M ())] -> M ()
checkOverlaps ws =
  forM_ (tails ws) \case
    (a, is, _) : rest ->
      forM_ rest \(b, js, _) ->
        when (P.sameMPrimArr a b && not (IS.disjoint is js)) $
          failWith "Loop.run: two writes overlap"
    [] -> pure ()

eval :: Run -> Node Val -> M Slots
eval run nd =
  io (IM.lookup k <$> readIORef (memo run)) >>= \case
    Just s -> pure s
    Nothing -> do
      walked <-
        if any ((== k) . key) (sinks run)
          then walkFor run nd
          else pure False
      if walked
        then io ((IM.! k) <$> readIORef (memo run))
        else do
          -- (a function's loop is worked out whole, as far as the cap)
          body <- io (readIORef (inBody run))
          done <- if IS.null (endless run) || body > 0 then pure False else endlessly run nd
          if done
            then io ((IM.! k) <$> readIORef (memo run))
            else do
              s <- evalOp run nd
              inheritOpen run nd
              io (modifyIORef' (memo run) (IM.insert k s))
              pure s
  where
    k = key nd

-- | A node over its loop's own slots has that loop's open segments, and
-- the ones a cut ended.
inheritOpen :: Run -> Node Val -> M ()
inheritOpen run nd = do
  mine <- io (IM.member (key nd) <$> readIORef (opens run))
  unless mine case nodeOp nd of
    Index n -> same n
    Read _ n -> same n
    ReadBoxed _ n -> same n
    Search _ n -> same n
    Map _ n -> same n
    Somes n -> same n
    Filter _ n -> same n
    Scan _ _ n -> same n
    ScanLeft _ _ n -> same n
    Spread _ t -> same t
    Expand n -> do
      openOf run n >>= \o -> unless (null o) (setOpen run nd (o ++ [IS.empty]))
      endOf run n >>= \o -> unless (null o) (setEnd run nd (o ++ [IS.empty]))
    Parents n -> do
      openOf run n >>= setOpen run nd . aboveOpen
      endOf run n >>= setEnd run nd . aboveOpen
    _ -> pure ()
  where
    same n = do
      openOf run n >>= setOpen run nd
      endOf run n >>= setEnd run nd

-- | The scalars a result's root space reads: its expands' lengths and the
-- values spread over it.
scalarInputs :: Run -> Node Val -> [Node Val]
scalarInputs run sink = go IS.empty (children (nodeOp sink))
  where
    depthOf nd = depths run IM.! key nd
    go _ [] = []
    go seen (nd : rest)
      | IS.member (key nd) seen = go seen rest
      -- (a scalar of a function's argument is one for each slot of its
      -- flatMap's loop: the walk works it out, with the function's loop)
      -- (a scalar made from a loop's parents is lowered with the loop:
      -- worked out here, it would be the whole loop worked out on the
      -- generic path, for its shape)
      | depthOf nd == 0 && IS.notMember (key nd) (bounds run) && not (ofParents nd) = nd : go (IS.insert (key nd) seen) rest
      | otherwise = go (IS.insert (key nd) seen) (children (nodeOp nd) ++ rest)
    -- (through the scalar space only: a result is computed on its own)
    ofParents nd = case nodeOp nd of
      Parents _ -> True
      Reduce {} -> False
      Fold {} -> False
      FoldLeft {} -> False
      Collect {} -> False
      CollectBoxed _ -> False
      op -> any (\c -> depthOf c == 0 && ofParents c) (children op)

-- | Computes the result by a walk, with the others over the same space
-- that are ready; False if the walk refused it.
walkFor :: Run -> Node Val -> M Bool
walkFor run sink = do
  ok <- walkFor' run sink
  when (loopTrace && not ok) . io $ hPutStrLn stderr ("loop: the walk for " ++ opName (nodeOp sink) ++ " refused; the generic path runs it")
  pure ok

-- | With UNISON_LOOP_TRACE set, each result a walk refuses (so the
-- generic path computes it) is printed.
loopTrace :: Bool
loopTrace = unsafePerformIO (isJust <$> lookupEnv "UNISON_LOOP_TRACE")
{-# NOINLINE loopTrace #-}

walkFor' :: Run -> Node Val -> M Bool
walkFor' run sink = do
  mapM_ (eval run) (scalarInputs run sink)
  others <- together run sink
  mapM_ (mapM_ (eval run) . scalarInputs run) others
  done0 <- io (readIORef (memo run))
  -- (only a node of the scalar space: an earlier result of this run that
  -- the generic path computed leaves the nodes of its loops in the memo
  -- too, and those are not scalars)
  let lookup0 nd
        | IM.lookup (key nd) (depths run) == Just 0 = scalarOf <$> IM.lookup (key nd) done0
        | otherwise = Nothing
      walk batch =
        io (IR.walk lookup0 batch) >>= \case
          Just rs | length rs == length batch -> True <$ zipWithM_ (record run) batch rs
          _ -> pure False
  if null others
    then walk [sink]
    else walk (sink : others) >>= \ok -> if ok then pure True else walk [sink]

-- | The other results of the run that are computed with the given one,
-- in one pass: those not computed yet that read a loop it reads, and
-- whose scalars need no result that isn't computed yet.
together :: Run -> Node Val -> M [Node Val]
together run sink
  | length (sinks run) < 2 = pure []
  | otherwise = do
      done <- io (readIORef (memo run))
      let pending = [s | s <- sinks run, not (IM.member (key s) done)]
          waits = IS.fromList (map key pending)
          loopsOf s = IS.fromList [key n | n <- concatMap graph (children (nodeOp s)), depths run IM.! key n >= 1]
          mine = loopsOf sink
          free i = IM.member (key i) done || not (any (\n -> IS.member (key n) waits) (graph i))
      pure [s | s <- pending, key s /= key sink, not (IS.disjoint mine (loopsOf s)), all free (scalarInputs run s)]

-- | A walk's result, as the node's slots.
record :: Run -> Node Val -> Values.Result -> M ()
record run nd r = do
  s <- case (nodeOp nd, r) of
    (_, Values.RScalar v) -> pure (scalarSlots v)
    (Write dst _ _, Values.RWrite count w) -> do
      addWrite run dst IS.empty (io w)
      pure (scalarSlots (Just (NatVal count)))
    (Scatter _ dst _ _, Values.RWrite _ w) -> do
      addWrite run dst IS.empty (io w)
      pure (scalarSlots (Just unitVal))
    (Partition _ dst _, Values.RPartition counts w) -> do
      addWrite run dst IS.empty (io w)
      pure (scalarSlots (Just (BoxedVal (wrapBuiltin counts))))
    (Collect new _, Values.RCollect buf count done) -> do
      res <- apply new [NatVal (fromIntegral count)]
      arr <- case res of
        BoxedVal c | Just a <- maybeUnwrapBuiltin c -> pure a
        _ -> failWith "Loop.Sink.collect: the constructor did not give an array"
      size <- io (P.size arr)
      when (size < count) . io $ outOfBounds "Loop.Sink.collect" size
      io (once (done (Values.copyInto arr buf count)))
      pure (scalarSlots (Just (BoxedVal (wrapBuiltin arr))))
    (Collect new _, Values.RCollectBits buf count done) -> do
      res <- apply new [NatVal (fromIntegral count)]
      arr <- case res of
        BoxedVal c | Just a <- maybeUnwrapBuiltin c -> pure a
        _ -> failWith "Loop.Sink.collect: the constructor did not give an array"
      size <- io (P.size arr)
      when (size < count) . io $ outOfBounds "Loop.Sink.collect" size
      io (once (done (Values.packBits arr buf count)))
      pure (scalarSlots (Just (BoxedVal (wrapBuiltin arr))))
    (_, Values.RBoxed xs) -> do
      let arr :: PA.Array Val = PA.arrayFromList xs
      pure (scalarSlots (Just (BoxedVal (wrapBuiltin arr))))
    _ -> failWith "Loop: a walk's result does not match its node"
  io (modifyIORef' (memo run) (IM.insert (key nd) s))

scalarSlots :: Maybe Val -> Slots
scalarSlots v = Slots [] (V.singleton v)

evalOp :: Run -> Node Val -> M Slots
evalOp run nd = case nodeOp nd of
  Scalar x -> pure (Slots [] (V.singleton (Just x)))
  -- (its slots are worked out one at a time: 'endlessly')
  Naturals -> do
    body <- io (readIORef (inBody run))
    if body == 0
      then failWith "Loop.nats: a loop with no last slot, read as a whole"
      else do
        -- (in a function given to flatMap: as far as the cap, and open)
        setOpen run nd [IS.singleton 0]
        pure (Slots [V.singleton (Just (cap run))] (V.generate (cap run) (Just . NatVal . fromIntegral)))
  Expand n -> do
    s <- eval run n
    lens <- forM (V.toList (vals s)) \case
      Nothing -> pure Nothing
      Just v -> Just <$> natOf v
    pure $
      Slots
        (shape s ++ [V.fromList lens])
        (V.fromList [Just (NatVal (fromIntegral j)) | Just l <- lens, j <- [0 .. l - 1]])
  Index n -> do
    s <- eval run n
    pure . withSegments s $
      fmap (fmap \seg -> V.generate (V.length seg) (Just . NatVal . fromIntegral)) (segments s)
  Read arr n -> do
    s <- eval run n
    size <- io (P.size arr)
    vs <- forM (vals s) \case
      Nothing -> pure Nothing
      Just v -> do
        j <- natOf v
        unless (j < size) . io $ outOfBounds "Loop.read" j
        Just <$> io (primRead arr j)
    pure s {vals = vs}
  ReadBoxed arr n -> do
    s <- eval run n
    vs <- forM (vals s) \case
      Nothing -> pure Nothing
      Just v -> do
        j <- natOf v
        unless (j < PA.sizeofArray arr) . io $ outOfBounds "Loop.readBoxed" j
        pure (Just (PA.indexArray arr j))
    pure s {vals = vs}
  Search arr n -> do
    s <- eval run n
    vs <- forM (vals s) (traverse (io . searchIn arr))
    pure s {vals = vs}
  Map f n -> do
    s <- eval run n
    vs <- forM (vals s) (traverse \x -> apply f [x])
    pure s {vals = vs}
  ZipWith f a b -> zippedWith run nd Shorter f a b
  ZipExact f a b
    | IS.member (key a) (endless run) /= IS.member (key b) (endless run) ->
        -- (a root whose one parent slot is a gap: one side has a length,
        -- the other none)
        pure (Slots [V.singleton Nothing] V.empty)
    | otherwise -> zippedWith run nd Exact f a b
  AlignWith l r f a b -> do
    s <- eval run a
    t <- eval run b
    (sh, ps, o) <- linedUp run nd Longer a b s t
    setOpen run nd o
    vs <- forM ps \case
      (Just x, Just y) -> Just <$> apply f [x, y]
      (Just x, Nothing) -> Just <$> apply l [x]
      (Nothing, Just y) -> Just <$> apply r [y]
      (Nothing, Nothing) -> pure Nothing
    pure (Slots sh (V.fromList vs))
  Optionally n -> do
    s <- eval run n
    pure (scalarSlots (Just (optionalVal (scalarOf s))))
  Somes n -> do
    s <- eval run n
    vs <- traverse (fmap join . traverse optionalOf) (vals s)
    pure s {vals = vs}
  Filter p n -> do
    s <- eval run n
    vs <- forM (vals s) \case
      Nothing -> pure Nothing
      Just x -> do
        b <- apply p [x] >>= boolOf
        pure (if b then Just x else Nothing)
    pure s {vals = vs}
  -- rows of the lengths' values, from each parent's segment of xs in order:
  -- a row past the end of it has gaps there, and the rest of it is left out;
  -- a gap in the lengths is no row (a parent gap), and uses none of it
  Unflatten ls xs -> do
    l <- eval run ls
    x <- eval run xs
    ox <- openOf run xs
    ex <- endOf run xs
    unless (IS.null (deepestOpen ox) && IS.null (deepestOpen ex)) $
      failWith "Loop.unflatten: rows of a loop with no last slot"
    when (depth l /= depth x || length (segments l) /= length (segments x)) $
      failWith "Loop.unflatten: the lengths and the loop are of different spaces"
    let rowsOf off xv = \case
          [] -> pure []
          Nothing : rest -> (Nothing :) <$> rowsOf off xv rest
          Just v : rest -> do
            n <- natOf v
            let row = V.generate n \i -> join (xv V.!? (off + i))
            (Just row :) <$> rowsOf (off + n) xv rest
    rows <- forM (zip (segments l) (segments x)) \case
      (Just lseg, xseg) -> rowsOf 0 (fromMaybe V.empty xseg) (V.toList lseg)
      (Nothing, _) -> pure []
    let rs = concat rows
    pure (Slots (shape l ++ [V.fromList (map (fmap V.length) rs)]) (V.concat (catMaybes rs)))
  -- (of the scalar's slot: the step once, from z)
  Transduce z f n | depths run IM.! key n == 0 -> do
    s <- eval run n
    r <- case V.toList (vals s) of
      [Just x] ->
        apply f [z, x] >>= stepOf <&> \case
          (_, b) -> b
      _ -> pure Nothing
    pure s {vals = V.singleton r}
  Transduce z f n -> do
    s <- eval run n
    o <- openOf run n
    e <- endOf run n
    -- each segment from z over its present slots: a gap passes the state on;
    -- no state ends the segment, after the slot where there is a value
    let go _ acc [] = pure (reverse acc, False)
        go st acc (Nothing : rest) = go st (Nothing : acc) rest
        go st acc (Just x : rest) =
          apply f [st, x] >>= stepOf >>= \case
            (Just st', b) -> go st' (b : acc) rest
            (Nothing, Just b) -> pure (reverse (Just b : acc), True)
            (Nothing, Nothing) -> pure (reverse acc, True)
    segs <- forM (zip [0 ..] (segments s)) \(i, mseg) -> forM mseg \seg ->
      (\(xs, closed) -> (V.fromList xs, IS.member i (deepestOpen o) && not closed)) <$> go z [] (V.toList seg)
    unless (IS.null (deepestOpen o) && IS.null (deepestOpen e)) do
      let stillOpen = IS.fromList [i | (i, Just (_, True)) <- zip [0 ..] segs]
      setOpen run nd (aboveOpen (levelsOpen (depth s) o) ++ [stillOpen])
      setEnd run nd (aboveOpen (levelsOpen (depth s) e) ++ [IS.difference (IS.union (deepestOpen o) (deepestOpen e)) stillOpen])
    pure (Slots (init (shape s) ++ [V.fromList (map (fmap (V.length . fst)) segs)]) (V.concat [v | Just (v, _) <- segs]))
  TakeThrough p n -> do
    s <- eval run n
    o <- openOf run n
    e <- endOf run n
    -- each segment up to the slot that passes, and ended by it (one with a
    -- length as well as one without); an open one that none passes in
    -- stays open
    let cut acc [] = pure (reverse acc, False)
        cut acc (Nothing : rest) = cut (Nothing : acc) rest
        cut acc (Just x : rest) = do
          hit <- apply p [x] >>= boolOf
          if hit then pure (reverse (Just x : acc), True) else cut (Just x : acc) rest
    segs <- forM (zip [0 ..] (segments s)) \(i, mseg) -> forM mseg \seg ->
      (\(xs, closed) -> (V.fromList xs, IS.member i (deepestOpen o) && not closed)) <$> cut [] (V.toList seg)
    unless (IS.null (deepestOpen o) && IS.null (deepestOpen e)) do
      -- (a segment with no length of its own, open or ended by a cut)
      let stillOpen = IS.fromList [i | (i, Just (_, True)) <- zip [0 ..] segs]
      setOpen run nd (aboveOpen (levelsOpen (depth s) o) ++ [stillOpen])
      setEnd run nd (aboveOpen (levelsOpen (depth s) e) ++ [IS.difference (IS.union (deepestOpen o) (deepestOpen e)) stillOpen])
    pure (Slots (init (shape s) ++ [V.fromList (map (fmap (V.length . fst)) segs)]) (V.concat [v | Just (v, _) <- segs]))
  Scan z f n -> do
    s <- eval run n
    segs <- forM (segments s) $ traverse \seg -> do
      sums <- scanOrder z f (map (fromMaybe z) (V.toList seg))
      pure (V.zipWith (\h x -> x <$ h) seg (V.fromList sums))
    pure (withSegments s segs)
  ScanLeft z f n -> do
    s <- eval run n
    segs <- forM (segments s) $ traverse \seg -> do
      let step (acc, out) = \case
            Nothing -> pure (acc, Nothing : out)
            Just x -> do
              acc' <- apply f [acc, x]
              pure (acc', Just acc' : out)
      (_, out) <- foldM step (z, []) (V.toList seg)
      pure (V.fromList (reverse out))
    pure (withSegments s segs)
  -- the parent's slots lined up with the child's parent space (the
  -- child's shape less its last level) as zipWith lines up two loops,
  -- each child segment taking its parent's slot
  Broadcast p c -> do
    a <- eval run p
    s <- eval run c
    when (depth s /= depth a + 1) $ failWith "Loop.broadcast: not a child of the first loop's space"
    oa <- openOf run p
    oc <- openOf run c
    ea <- endOf run p
    ec <- endOf run c
    let (sh, ps, _) = lineUpOpen Shorter (deepestOpen oa, deepestOpen ea) (deepestOpen (aboveOpen oc), deepestOpen (aboveOpen ec)) (shape a) (init (shape s))
    let lastLevel = last (shape s)
        starts = V.prescanl' (+) 0 (V.map (fromMaybe 0) lastLevel)
        segOf i = (\n -> V.slice (starts V.! i) n (vals s)) <$> (lastLevel V.! i)
        rows = [(ia >>= (vals a V.!), ic >>= segOf) | (ia, ic) <- ps]
    -- (the first loop's rows as far as they are worked out: the second's
    -- space under them is as open as they are)
    let merge x y = zipWith IS.union (levelsOpen (depth a) x ++ [IS.empty]) (levelsOpen (depth s) y)
    setOpen run nd (merge oa oc)
    setEnd run nd (merge ea ec)
    pure $
      Slots
        (sh ++ [V.fromList [V.length <$> seg | (_, seg) <- rows]])
        (V.concat [fmap (x <*) seg | (x, Just seg) <- rows])
  Spread v t -> do
    x <- scalarOf <$> eval run v
    s <- eval run t
    pure s {vals = fmap (\y -> x <* y) (vals s)}
  Reduce z f n -> do
    s <- eval run n
    closed n
    rs <- forM (segments s) $ traverse \seg ->
      reduceOrder z f (map (fromMaybe z) (V.toList seg))
    pure (up s rs)
  -- the last of the segment's scan, in scan's order (z for an empty
  -- segment)
  Fold z f n -> do
    s <- eval run n
    closed n
    rs <- forM (segments s) $ traverse \seg -> do
      sums <- scanOrder z f (map (fromMaybe z) (V.toList seg))
      pure (if null sums then z else last sums)
    pure (up s rs)
  FoldLeft z f n -> do
    s <- eval run n
    closed n
    rs <- forM (segments s) $ traverse \seg ->
      foldM (\acc -> maybe (pure acc) \x -> apply f [acc, x]) z (V.toList seg)
    pure (up s rs)
  Write dst off n -> do
    s <- eval run n
    whole n
    size <- io (P.size dst)
    let count = V.length (vals s)
        o = fromIntegral off :: Int
        -- for a scalar or a root, the length is known before the loop, so
        -- the bounds are checked before anything is written; from a nested
        -- space the writes stop where they fail
        known = depth s <= 1
    when (known && (off > fromIntegral size || count > size - o)) . io $
      outOfBounds "Loop.Sink.into" (o + count)
    let targets = [(o + j, x) | (j, Just x) <- zip [0 ..] (V.toList (vals s))]
        write = forM_ targets \(j, x) -> do
          when (j >= size) $ outOfBounds "Loop.Sink.into" j
          primWrite dst j x
    addWrite run dst (IS.fromList [j | (j, _) <- targets, j < size]) (io write)
    pure (Slots [] (V.singleton (Just (NatVal (fromIntegral count)))))
  Scatter f dst ix vs -> do
    let name :: Text
        name = "Loop.Sink.scatterWith"
    is <- eval run ix
    s <- eval run vs
    size <- io (P.size dst)
    -- (the indices and the values lined up as zipWith lines them up)
    pairs <-
      fmap catMaybes . forM (snd (pairsOf Shorter is s)) $ \case
        (Just i, Just x) -> do
          j <- natOf i
          pure (Just (j, x))
        _ -> pure Nothing
    forM_ pairs \(j, _) -> when (j >= size) . io $ outOfBounds name j
    -- each element is read as its write happens, after every read of
    -- the run, so values at one index combine in order
    addWrite run dst (IS.fromList (map fst pairs)) $ forM_ pairs \(j, x) -> do
      cur <- io (primRead dst j)
      io . primWrite dst j =<< apply f [cur, x]
    pure (Slots [] (V.singleton (Just unitVal)))
  -- the values grouped by key, keys 0 to k - 1 in order, each key's in
  -- path order; each key's count
  Partition kv dst n -> do
    s <- eval run n
    whole n
    k <- natOf kv
    pairs <- forM (catMaybes (V.toList (vals s))) \case
      BoxedVal (F.Data2 t a (BoxedVal (F.Data2 t' b _))) | t == TT.pairTag, t' == TT.pairTag -> (,b) <$> natOf a
      _ -> failWith "Loop.Sink.partition: expected a pair"
    forM_ pairs \(key, _) -> when (key >= k) . io $ outOfBounds "Loop.Sink.partition" key
    size <- io (P.size dst)
    when (length pairs > size) . io $ outOfBounds "Loop.Sink.partition" size
    let counts = IM.fromListWith (+) [(key, 1 :: Int) | (key, _) <- pairs]
        starts = IM.fromList (zip [0 .. k - 1] (scanl (+) 0 [IM.findWithDefault 0 i counts | i <- [0 .. k - 1]]))
        place (cur, out) (key, x) = let at = IM.findWithDefault 0 key cur in (IM.insert key (at + 1) cur, (at, x) : out)
        placed = reverse (snd (foldl place (starts, []) pairs))
    addWrite run dst (IS.fromList (map fst placed)) $ forM_ placed \(j, x) -> io (primWrite dst j x)
    arr <- io (P.new P.Nats k)
    io $ forM_ [0 .. k - 1] \i -> P.writeWord arr i (fromIntegral (IM.findWithDefault 0 i counts))
    frozen <- io (P.unsafeFreeze arr)
    pure (Slots [] (V.singleton (Just (BoxedVal (wrapBuiltin frozen)))))
  Collect new n -> do
    s <- eval run n
    whole n
    let xs = catMaybes (V.toList (vals s))
    r <- apply new [NatVal (fromIntegral (length xs))]
    arr <- case r of
      BoxedVal c | Just a <- maybeUnwrapBuiltin c -> pure a
      _ -> failWith "Loop.Sink.collect: the constructor did not give an array"
    size <- io (P.size arr)
    when (size < length xs) . io $ outOfBounds "Loop.Sink.collect" size
    io (forM_ (zip [0 ..] xs) \(j, x) -> primWrite arr j x)
    pure (Slots [] (V.singleton (Just (BoxedVal (wrapBuiltin arr)))))
  Flatten n -> do
    s <- eval run n
    case reverse (shape s) of
      rows : outer : above -> do
        o <- openOf run n
        e <- endOf run n
        let (oRows, oOuter) = case reverse o of
              r : u : _ -> (r, u)
              _ -> (IS.empty, IS.empty)
            (eRows, eOuter) = case reverse e of
              r : u : _ -> (r, u)
              _ -> (IS.empty, IS.empty)
            -- (rows that end at a cut, joined: a segment with no length)
            endedOuter =
              let walk _ [] = []
                  walk ri ((_, Nothing) : rest) = walk ri rest
                  walk ri ((j, Just k) : rest) = [j | any (`IS.member` eRows) [ri .. ri + k - 1] || IS.member j eOuter] ++ walk (ri + k) rest
               in IS.fromList (walk 0 (zip [0 ..] (V.toList outer)))
            -- each slot of the level above: the sizes of its rows, added up
            go _ [] = []
            go rs (Nothing : rest) = Nothing : go rs rest
            go rs (Just k : rest) = let (mine, others) = splitAt k rs in Just (sum (catMaybes mine)) : go others rest
            -- with open rows: a slot's rows as far as the first open one
            -- (what is after it is never reached), and open with it
            starts = V.scanl (+) 0 (V.map (fromMaybe 0) rows)
            cut _ [] = []
            cut ri ((_, Nothing) : rest) = Nothing : cut ri rest
            cut ri ((j, Just k) : rest) =
              let mine = [ri .. ri + k - 1]
                  (before, from) = break (`IS.member` oRows) mine
                  kept = before ++ take 1 from
                  slice r = maybe V.empty (\sz -> V.slice (starts V.! r) sz (vals s)) (rows V.! r)
               in Just (V.concat (map slice kept), not (null from) || IS.member j oOuter) : cut (ri + k) rest
        setEnd run nd (reverse (drop 2 (reverse (levelsOpen (depth s) e))) ++ [endedOuter])
        if IS.null oRows && IS.null oOuter
          then pure s {shape = reverse (V.fromList (go (V.toList rows) (V.toList outer)) : above)}
          else do
            let segs = cut 0 (zip [0 ..] (V.toList outer))
            setOpen run nd (reverse (drop 2 (reverse o)) ++ [IS.fromList [j | (j, Just (_, True)) <- zip [0 ..] segs]])
            pure (Slots (reverse (V.fromList (map (fmap (V.length . fst)) segs) : above)) (V.concat [v | Just (v, _) <- segs]))
      _ -> failWith "Loop.flatten: of a loop with fewer than two levels"
  Parents n -> do
    s <- eval run n
    case reverse (shape s) of
      rows : above -> pure (Slots (reverse above) (V.map (unitVal <$) rows))
      [] -> failWith "Loop.parents: of a scalar"
  -- under each parent slot, the first's segment then the second's, the
  -- levels above lined up as an alignWith's are. A first that is open (it
  -- goes on past the slots worked out) is all there is so far: the second
  -- isn't reached, and the result is open. One that a cut ended is as long
  -- as its slots, and the second follows.
  Concat a b -> do
    s <- eval run a
    t <- eval run b
    d <- pure (depth s)
    oa <- levelsOpen d <$> openOf run a
    ob <- levelsOpen d <$> openOf run b
    ea <- levelsOpen d <$> endOf run a
    eb <- levelsOpen d <$> endOf run b
    let (above, parents, aboveO, aboveE) = lineUpLevels Longer (init oa, init ea) (init ob, init eb) (init (shape s)) (init (shape t))
        segS = V.fromList (segments s)
        segT = V.fromList (segments t)
        isIn o = maybe False (`IS.member` deepestOpen o)
        one (mi, mj) =
          let x = mi >>= \i -> join (segS V.!? i)
              y = mj >>= \j -> join (segT V.!? j)
           in case (x, y) of
                (Nothing, Nothing) -> (Nothing, False, False)
                (Just u, _) | isIn oa mi -> (Just u, True, False)
                (Just u, Nothing) -> (Just u, False, isIn ea mi)
                (Nothing, Just w) -> (Just w, isIn ob mj, isIn eb mj && not (isIn ob mj))
                (Just u, Just w) -> (Just (u <> w), isIn ob mj, (isIn ea mi || isIn eb mj) && not (isIn ob mj))
        rs = map one parents
        opened = IS.fromList [k | (k, (_, True, _)) <- zip [0 ..] rs]
        ended = IS.fromList [k | (k, (_, _, True)) <- zip [0 ..] rs]
    unless (IS.null opened && all IS.null aboveO) (setOpen run nd (aboveO ++ [opened]))
    unless (IS.null ended && all IS.null aboveE) (setEnd run nd (aboveE ++ [ended]))
    pure (Slots (above ++ [V.fromList [fmap V.length x | (x, _, _) <- rs]]) (V.concat [v | (Just v, _, _) <- rs]))
  -- (in the memo while its flatMap computes the function's loop for a
  -- slot's value, and not otherwise)
  Under {} -> failWith "Loop.flatMap: a loop of the compiled path, on the generic path"
  Placeholder -> failWith "Loop.flatMap: the loop given to the function was run outside its flatMap"
  FlatMap p b l -> do
    -- (the loop too as far as the cap, if it has no last slot: rows
    -- without end)
    io (modifyIORef' (inBody run) (+ 1))
    s <- eval run l
    io (modifyIORef' (inBody run) (subtract 1))
    oL <- openOf run l
    let again = IS.fromList (key p : map key (readers p b))
        forget = io (modifyIORef' (memo run) (\m -> IM.withoutKeys m again) >> modifyIORef' (opens run) (\m -> IM.withoutKeys m again) >> modifyIORef' (ends run) (\m -> IM.withoutKeys m again))
    rows <- forM (V.toList (vals s)) \case
      Nothing -> pure Nothing
      Just x -> do
        forget
        io (modifyIORef' (memo run) (IM.insert (key p) (scalarSlots (Just x))))
        io (modifyIORef' (inBody run) (+ 1))
        t <- eval run b
        io (modifyIORef' (inBody run) (subtract 1))
        open <- IS.member 0 . deepestOpen <$> openOf run b
        ended <- IS.member 0 . deepestOpen <$> endOf run b
        pure case shape t of
          [lvl] | Just (Just _) <- lvl V.!? 0 -> Just (vals t, (open, ended))
          -- (the function's loop is a gap: no segment)
          _ -> Nothing
    forget
    eL <- endOf run l
    setEnd run nd (levelsOpen (depth s) eL ++ [IS.fromList [i | (i, Just (_, (_, True))) <- zip [0 ..] rows]])
    setOpen run nd (levelsOpen (depth s) oL ++ [IS.fromList [i | (i, Just (_, (True, _))) <- zip [0 ..] rows]])
    pure (Slots (shape s ++ [V.fromList (map (fmap (V.length . fst)) rows)]) (V.concat (map fst (catMaybes rows))))
  CollectBoxed n -> do
    s <- eval run n
    whole n
    let arr :: PA.Array Val = PA.arrayFromList (catMaybes (V.toList (vals s)))
    pure (Slots [] (V.singleton (Just (BoxedVal (wrapBuiltin arr)))))
  where
    -- a total of each segment needs each segment whole
    closed n = do
      o <- openOf run n
      unless (IS.null (deepestOpen o)) (needMore run)
      setOpen run nd (aboveOpen o)
      endOf run n >>= setEnd run nd . aboveOpen
    -- a result of every slot needs every segment whole
    whole n = do
      o <- openOf run n
      unless (all IS.null o) (needMore run)

-- | Two loops, where both have values.
zippedWith :: Run -> Node Val -> LineUp -> Val -> Node Val -> Node Val -> M Slots
zippedWith run nd how f a b = do
  s <- eval run a
  t <- eval run b
  (sh, ps, o) <- linedUp run nd how a b s t
  setOpen run nd o
  vs <- forM ps \case
    (Just x, Just y) -> Just <$> apply f [x, y]
    _ -> pure Nothing
  pure (Slots sh (V.fromList vs))

addWrite :: Run -> MPrimArr -> IS.IntSet -> M () -> M ()
addWrite run dst is w = io (modifyIORef' (writes run) ((dst, is, w) :))

-- | The scalar space's one slot.
scalarOf :: Slots -> Maybe Val
scalarOf s = case V.toList (vals s) of
  [x] | null (shape s) -> x
  _ -> Nothing

-- | How two loops' slots line up, where two segments under one parent
-- slot have different lengths (Loop/API.md, Combining loops): the shorter ('Loop.zipWith'), the longer ('Loop.alignWith'),
-- or neither, leaving a parent gap ('Loop.zipExactWith'). Loops in the same
-- space line up the same way each time.
data LineUp = Shorter | Longer | Exact

-- | Two spaces of one depth lined up, level by level from the scalar's
-- one slot: the result's shape, and for each slot of its deepest level
-- the slot of each side there (Nothing past that side's end, or under its
-- parent gap).
--
-- The deepest levels can have open segments (worked out as far as some
-- slots, with more after them: "Run"'s 'opens'): with the result's open
-- segments. Two open segments line up as far as the
-- shorter, and the result is open. An open one and one with a length: as
-- far as the one with a length if it is no longer (the shorter of them
-- has that length; the longer is open); else as far as the open one, and
-- open. Of two of the same length, an open one has no length to be the
-- same: a parent gap.
--
-- A segment that a cut ended (the second pair of sets) has no length
-- either, only an end. The shorter of one and a segment with a length has
-- that length (past the end, that side is a gap); of two, it ends where
-- either does. One and a segment with a length are not of the same
-- length.
lineUpOpen :: LineUp -> (IS.IntSet, IS.IntSet) -> (IS.IntSet, IS.IntSet) -> [V.Vector (Maybe Int)] -> [V.Vector (Maybe Int)] -> ([V.Vector (Maybe Int)], [(Maybe Int, Maybe Int)], IS.IntSet)
lineUpOpen how (oa, ea) (ob, eb) ss0 ts0
  | ss0 == ts0 && plain = (ss0, [(Just i, Just i) | i <- [0 .. width ss0 - 1]], IS.empty)
  | plain = let (sh, ps) = go [(Just 0, Just 0)] ss0 ts0 in (sh, ps, IS.empty)
  | otherwise = deepest [(Just 0, Just 0)] ss0 ts0
  where
    plain = IS.null oa && IS.null ob && IS.null ea && IS.null eb
    -- the levels above the deepest as they are; the deepest by the rule
    -- for open segments
    deepest ps [s] [t] =
      let starts v = V.prescanl' (+) 0 (V.map (fromMaybe 0) v)
          (os, ot) = (starts s, starts t)
          seg v o mi = mi >>= \i -> (o V.! i,) <$> (v V.! i)
          from a n = [Just (a + i) | i <- [0 .. n - 1]]
          isOpen o = maybe False (`IS.member` o)
          one (ms, mt) = case (seg s os ms, seg t ot mt, isOpen oa ms, isOpen ob mt) of
            (Just (a, n), Just (b, m), False, False) -> case how of
              Shorter -> case (isOpen ea ms, isOpen eb mt) of
                -- (the one with a length's length)
                (True, False) -> (Just m, [(if i < n then Just (a + i) else Nothing, Just (b + i)) | i <- [0 .. m - 1]], False)
                (False, True) -> (Just n, [(Just (a + i), if i < m then Just (b + i) else Nothing) | i <- [0 .. n - 1]], False)
                _ -> let k = min n m in (Just k, zip (from a k) (from b k), False)
              Exact
                | isOpen ea ms /= isOpen eb mt -> (Nothing, [], False)
                | isOpen ea ms -> let k = min n m in (Just k, zip (from a k) (from b k), False)
                | n == m -> (Just n, zip (from a n) (from b n), False)
                | otherwise -> (Nothing, [], False)
              Longer ->
                let k = max n m
                    side c l i = if i < l then Just (c + i) else Nothing
                 in (Just k, [(side a n i, side b m i) | i <- [0 .. k - 1]], False)
            (Just (a, n), Just (b, m), True, True) -> let k = min n m in (Just k, zip (from a k) (from b k), True)
            (Just (a, n), Just (b, m), pa, _) ->
              -- (one open, one with a length: l the open one's slots, c the other's)
              let (l, c) = if pa then (n, m) else (m, n)
                  both k = zip (from a k) (from b k)
               in case how of
                    Shorter
                      | c <= l -> (Just c, both c, False)
                      | otherwise -> (Just l, both l, True)
                    Exact -> (Nothing, [], False)
                    Longer
                      | c <= l ->
                          let side x len i = if i < len then Just (x + i) else Nothing
                           in (Just l, [(side a n i, side b m i) | i <- [0 .. l - 1]], True)
                      | otherwise -> (Just l, both l, True)
            (Just (a, n), Nothing, pa, _) | Longer <- how -> (Just n, [(x, Nothing) | x <- from a n], pa)
            (Nothing, Just (b, m), _, pb) | Longer <- how -> (Just m, [(Nothing, y) | y <- from b m], pb)
            _ -> (Nothing, [], False)
          rs = map one ps
       in ([V.fromList [k | (k, _, _) <- rs]], concat [p | (_, p, _) <- rs], IS.fromList [i | (i, (_, _, True)) <- zip [0 ..] rs])
    deepest ps (s : ss) (t : ts) =
      let (sh1, ps1) = go ps [s] [t]
          (sh, pairs, o) = deepest ps1 ss ts
       in (sh1 ++ sh, pairs, o)
    deepest ps _ _ = ([], ps, IS.empty)
    -- (the slots of the deepest level)
    width = \case
      [] -> 1
      sh -> sum (map (fromMaybe 0) (V.toList (last sh)))
    go ps (s : ss) (t : ts) =
      let starts v = V.prescanl' (+) 0 (V.map (fromMaybe 0) v)
          (os, ot) = (starts s, starts t)
          -- (where a parent's segment starts, and its length)
          seg v o mi = mi >>= \i -> (o V.! i,) <$> (v V.! i)
          from a n = [Just (a + i) | i <- [0 .. n - 1]]
          one (ms, mt) = case (seg s os ms, seg t ot mt) of
            (Just (a, n), Just (b, m)) -> case how of
              Shorter -> let k = min n m in (Just k, zip (from a k) (from b k))
              Exact
                | n == m -> (Just n, zip (from a n) (from b n))
                | otherwise -> (Nothing, [])
              Longer ->
                let k = max n m
                    side c l i = if i < l then Just (c + i) else Nothing
                 in (Just k, [(side a n i, side b m i) | i <- [0 .. k - 1]])
            (Just (a, n), Nothing) | Longer <- how -> (Just n, [(x, Nothing) | x <- from a n])
            (Nothing, Just (b, m)) | Longer <- how -> (Just m, [(Nothing, y) | y <- from b m])
            _ -> (Nothing, [])
          rs = map one ps
          (sh, deepest) = go (concatMap snd rs) ss ts
       in (V.fromList (map fst rs) : sh, deepest)
    go ps _ _ = ([], ps)

-- | Two loops' slots lined up: the result's shape, and each slot's pair of
-- values.
pairsOf :: LineUp -> Slots -> Slots -> ([V.Vector (Maybe Int)], [(Maybe Val, Maybe Val)])
pairsOf how s t = (\(sh, ps, _) -> (sh, ps)) (pairsOpen how (IS.empty, IS.empty) (IS.empty, IS.empty) s t)

pairsOpen :: LineUp -> (IS.IntSet, IS.IntSet) -> (IS.IntSet, IS.IntSet) -> Slots -> Slots -> ([V.Vector (Maybe Int)], [(Maybe Val, Maybe Val)], IS.IntSet)
pairsOpen how oa ob s t = (sh, [(at s a, at t b) | (a, b) <- ps], o)
  where
    (sh, ps, o) = lineUpOpen how oa ob (shape s) (shape t)
    at x = (>>= (vals x V.!))

-- | Two loops' shapes lined up level by level, each level by the rule
-- for open segments ('lineUpOpen''s deepest): the result's shape, the pairs
-- of the deepest level's slots, and the result's open segments and the
-- segments a cut ended, level by level (each by its segment's number in
-- its level). Of two loops whose rows have no last slot (a flatMap's
-- loops cut by a takeThrough), lined up where their shapes differ.
lineUpLevels :: LineUp -> ([IS.IntSet], [IS.IntSet]) -> ([IS.IntSet], [IS.IntSet]) -> [V.Vector (Maybe Int)] -> [V.Vector (Maybe Int)] -> ([V.Vector (Maybe Int)], [(Maybe Int, Maybe Int)], [IS.IntSet], [IS.IntSet])
lineUpLevels how (oas, eas) (obs, ebs) = go [(Just 0, Just 0)] oas eas obs ebs
  where
    go ps (oa : oas') (ea : eas') (ob : obs') (eb : ebs') (s : ss) (t : ts) =
      let starts v = V.prescanl' (+) 0 (V.map (fromMaybe 0) v)
          (os, ot) = (starts s, starts t)
          seg v o mi = mi >>= \i -> (o V.! i,) <$> (v V.! i)
          from a n = [Just (a + i) | i <- [0 .. n - 1]]
          isIn o = maybe False (`IS.member` o)
          one (ms, mt) =
            let (k, pairs, open) = level (ms, mt)
                -- (a segment with no length, only an end: of the longer,
                -- either side's; of the shorter, both)
                na = isIn oa ms || isIn ea ms
                nb = isIn ob mt || isIn eb mt
                ended = isJust k && not open && (case how of Longer -> na || nb; _ -> na && nb)
             in (k, pairs, open, ended)
          level (ms, mt) = case (seg s os ms, seg t ot mt, isIn oa ms, isIn ob mt) of
            (Just (a, n), Just (b, m), False, False) -> case how of
              Shorter -> case (isIn ea ms, isIn eb mt) of
                (True, False) -> (Just m, [(if i < n then Just (a + i) else Nothing, Just (b + i)) | i <- [0 .. m - 1]], False)
                (False, True) -> (Just n, [(Just (a + i), if i < m then Just (b + i) else Nothing) | i <- [0 .. n - 1]], False)
                _ -> let k = min n m in (Just k, zip (from a k) (from b k), False)
              Exact
                | isIn ea ms /= isIn eb mt -> (Nothing, [], False)
                | isIn ea ms -> let k = min n m in (Just k, zip (from a k) (from b k), False)
                | n == m -> (Just n, zip (from a n) (from b n), False)
                | otherwise -> (Nothing, [], False)
              Longer ->
                let k = max n m
                    side c l i = if i < l then Just (c + i) else Nothing
                 in (Just k, [(side a n i, side b m i) | i <- [0 .. k - 1]], False)
            (Just (a, n), Just (b, m), True, True) -> let k = min n m in (Just k, zip (from a k) (from b k), True)
            (Just (a, n), Just (b, m), pa, _) ->
              let (l, c) = if pa then (n, m) else (m, n)
                  both k = zip (from a k) (from b k)
               in case how of
                    Shorter
                      | c <= l -> (Just c, both c, False)
                      | otherwise -> (Just l, both l, True)
                    Exact -> (Nothing, [], False)
                    Longer
                      | c <= l ->
                          let side x len i = if i < len then Just (x + i) else Nothing
                           in (Just l, [(side a n i, side b m i) | i <- [0 .. l - 1]], True)
                      | otherwise -> (Just l, both l, True)
            (Just (a, n), Nothing, pa, _) | Longer <- how -> (Just n, [(x, Nothing) | x <- from a n], pa)
            (Nothing, Just (b, m), _, pb) | Longer <- how -> (Just m, [(Nothing, y) | y <- from b m], pb)
            _ -> (Nothing, [], False)
          rs = map one ps
          (sh, deepest, opens, ends) = go (concat [p | (_, p, _, _) <- rs]) oas' eas' obs' ebs' ss ts
       in ( V.fromList [k | (k, _, _, _) <- rs] : sh,
            deepest,
            IS.fromList [i | (i, (_, _, True, _)) <- zip [0 ..] rs] : opens,
            IS.fromList [i | (i, (_, _, _, True)) <- zip [0 ..] rs] : ends
          )
    go ps _ _ _ _ _ _ = ([], ps, [], [])

-- | Two loops lined up, with their open segments: the pairs, and the
-- result's open segments, level by level.
linedUp :: Run -> Node Val -> LineUp -> Node Val -> Node Val -> Slots -> Slots -> M ([V.Vector (Maybe Int)], [(Maybe Val, Maybe Val)], [IS.IntSet])
linedUp run nd' how a b s t = do
  oa <- openOf run a
  ob <- openOf run b
  ea <- endOf run a
  eb <- endOf run b
  -- (open rows of rows, of different shapes: every level by the rule for
  -- open segments. Of the same shapes, the levels above the deepest line
  -- up as they are, below)
  if any (not . IS.null) (aboveOpen oa ++ aboveOpen ob ++ aboveOpen ea ++ aboveOpen eb) && init (shape s) /= init (shape t)
    then do
      let d = depth s
          (sh, ps, opens, ends) = lineUpLevels how (levelsOpen d oa, levelsOpen d ea) (levelsOpen d ob, levelsOpen d eb) (shape s) (shape t)
          at x = (>>= (vals x V.!))
      unless (all IS.null ends) (setEnd run nd' ends)
      pure (sh, [(at s i, at t j) | (i, j) <- ps], opens)
    else linedUpSame run nd' how a b s t (oa, ea) (ob, eb)

-- | 'linedUp' of two loops whose levels above the deepest have no open
-- segments, or are of the same shapes.
linedUpSame :: Run -> Node Val -> LineUp -> Node Val -> Node Val -> Slots -> Slots -> ([IS.IntSet], [IS.IntSet]) -> ([IS.IntSet], [IS.IntSet]) -> M ([V.Vector (Maybe Int)], [(Maybe Val, Maybe Val)], [IS.IntSet])
linedUpSame run nd' how _ _ s t (oa, ea) (ob, eb) = do
  let (sh, ps, o) = pairsOpen how (deepestOpen oa, deepestOpen ea) (deepestOpen ob, deepestOpen eb) s t
      above = zipWith IS.union (levelsOpen (depth s) oa) (levelsOpen (depth t) ob)
      -- A result's segment has no length of its own if both segments it
      -- is of have none (the shorter of them), or either (the longer).
      -- The loops line up by their parents' slots where the shapes above
      -- are the same, which is where this is asked.
      none x os es = IS.member x (deepestOpen os) || IS.member x (deepestOpen es)
      parents = case sh of
        [] -> 0
        _ -> V.length (last sh)
      ended = IS.fromList [i | i <- [0 .. parents - 1], let na = none i oa ea, let nb = none i ob eb, case how of Longer -> na || nb; _ -> na && nb, not (IS.member i o)]
      aboveE = zipWith IS.union (levelsOpen (depth s) ea) (levelsOpen (depth t) eb)
  unless (IS.null ended && all IS.null aboveE) (setEnd run nd' (if null aboveE then [] else init aboveE ++ [ended]))
  pure (sh, ps, if null above then [] else init above ++ [o])

-- | An Optional, as a value.
optionalVal :: Maybe Val -> Val
optionalVal = \case
  Nothing -> BoxedVal (F.Enum TT.noneTag)
  Just v -> BoxedVal (F.Data1 TT.someTag v)

natOf :: Val -> M Int
natOf = \case
  NatVal w -> pure (fromIntegral w)
  _ -> failWith "Loop: expected a Nat"

optionalOf :: Val -> M (Maybe Val)
optionalOf = \case
  BoxedVal (F.Enum t) | t == TT.noneTag -> pure Nothing
  Val u (F.UnboxedTypeTag (F.WitnessTag 0)) | TT.PackedTag (fromIntegral u) == TT.noneTag -> pure Nothing
  BoxedVal (F.Data1 t v) | t == TT.someTag -> pure (Just v)
  _ -> failWith "Loop.somes: expected an Optional"

-- | What transduce's function gave (a @Loop.Step@): the next state, if
-- any, and the slot's value, if any.
stepOf :: Val -> M (Maybe Val, Maybe Val)
stepOf = \case
  BoxedVal (F.Data2 t s b) | t == TT.loopStepEmitTag -> pure (Just s, Just b)
  BoxedVal (F.Data1 t s) | t == TT.loopStepSkipTag -> pure (Just s, Nothing)
  BoxedVal (F.Data1 t b) | t == TT.loopStepLastTag -> pure (Nothing, Just b)
  BoxedVal (F.Enum t) | t == TT.loopStepStopTag -> pure (Nothing, Nothing)
  Val u (F.UnboxedTypeTag (F.WitnessTag 0)) | TT.PackedTag (fromIntegral u) == TT.loopStepStopTag -> pure (Nothing, Nothing)
  _ -> failWith "Loop.transduce: expected a Loop.Step"

boolOf :: Val -> M Bool
boolOf = \case
  BoolVal b -> pure b
  _ -> failWith "Loop.filter: expected a Boolean"

-- | the Loop README's order of reduce: rounds of trees of 16 vectors of 8 lanes
-- into 8 accumulators, then the step down, then the lanes, then the rest
-- one at a time.
reduceOrder :: Val -> Val -> [Val] -> M Val
reduceOrder z f xs = do
  (a, i) <- rounds (replicate 8 z) 0 >>= \r -> foldM stepDown r [8, 4, 2, 1]
  let at = pure . (a !!)
  s <-
    join2
      (join2 (join2 (at 0) (at 4)) (join2 (at 2) (at 6)))
      (join2 (join2 (at 1) (at 5)) (join2 (at 3) (at 7)))
  foldM (\acc x -> apply f [acc, x]) s (V.toList (V.drop i arr))
  where
    arr = V.fromList xs
    n = V.length arr
    f2 x y = apply f [x, y]
    join2 :: M Val -> M Val -> M Val
    join2 mx my = do
      x <- mx
      y <- my
      f2 x y
    lanes = zipWithM f2
    tree :: Int -> Int -> M [Val]
    tree k i
      | k == 1 = pure (V.toList (V.slice i 8 arr))
      | otherwise = do
          l <- tree (k `div` 2) i
          r <- tree (k `div` 2) (i + 8 * (k `div` 2))
          lanes l r
    rounds a i
      | i + 128 <= n = do
          t <- tree 16 i
          a' <- lanes a t
          rounds a' (i + 128)
      | otherwise = pure (a, i)
    stepDown (a, i) k
      | i + 8 * k <= n = do
          t <- tree k i
          a' <- lanes a t
          pure (a', i + 8 * k)
      | otherwise = pure (a, i)

-- | the Loop README's order of scan: a tree within each block of 8, a running
-- value across blocks. (A last block of fewer than 8 is the tree as far as
-- it goes: each lane is of the lanes up to it, so the order doesn't depend
-- on how many elements follow.)
scanOrder :: Val -> Val -> [Val] -> M [Val]
scanOrder z f xs = go z 0 []
  where
    arr = V.fromList xs
    n = V.length arr
    f2 x y = apply f [x, y]
    block :: [Val] -> M [Val]
    block p0 = do
      let lanes = [0 .. length p0 - 1]
      p1 <- forM lanes \j ->
        if odd j then f2 (p0 !! (j - 1)) (p0 !! j) else pure (p0 !! j)
      p2 <- forM lanes \j ->
        if j == 2 || j == 3
          then f2 (p1 !! 1) (p1 !! j)
          else
            if j == 6 || j == 7
              then f2 (p1 !! 5) (p1 !! j)
              else pure (p1 !! j)
      forM lanes \j -> if j >= 4 then f2 (p2 !! 3) (p2 !! j) else pure (p2 !! j)
    go :: Val -> Int -> [[Val]] -> M [Val]
    go c i out
      | i < n = do
          let m = min 8 (n - i)
          b <- block (V.toList (V.slice i m arr))
          outs <- mapM (f2 c) b
          go (last outs) (i + m) (outs : out)
      | otherwise = pure (concat (reverse out))

-- | A value's place in a sorted array: the binary search of
-- @search.indices@ (PrimitiveArray/API.md) over
-- the whole array, in the sort's order. On a sorted array that is how
-- many of its elements are less than the value.
searchIn :: MPrimArr -> Val -> IO Val
searchIn a v = do
  k <- P.kind a
  size <- P.size a
  let key = Ops.sortKey k
      q = key case (k, v) of
        (P.Bits, BoolVal b) -> if b then 1 else 0
        _ -> fromIntegral (getUnboxedVal v)
      go lo m
        | m == 0 = pure lo
        | otherwise = do
            let h = m `div` 2
            x <- P.getElem a (lo + h)
            if key x < q then go (lo + h + 1) (m - h - 1) else go lo h
  NatVal . fromIntegral <$> go 0 size

primRead :: MPrimArr -> Int -> IO Val
primRead a i =
  P.kind a >>= \case
    P.Floats -> (\w -> Val (fromIntegral w) floatTypeTag) <$> P.getElem a i
    P.Ints -> IntVal . fromIntegral <$> P.getElem a i
    P.Nats -> NatVal <$> P.getElem a i
    P.Bits -> BoolVal <$> P.readBit a i

primWrite :: MPrimArr -> Int -> Val -> IO ()
primWrite a i v =
  P.kind a >>= \case
    P.Bits -> P.writeBit a i (case v of BoolVal b -> b; _ -> False)
    _ -> P.putElem a i (fromIntegral (getUnboxedVal v) :: Word64)
