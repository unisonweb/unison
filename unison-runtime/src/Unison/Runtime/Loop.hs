{-# LANGUAGE ScopedTypeVariables #-}

-- | The generic path of loops (docs/design/numerics/loops-plan.md, L1): a
-- run materializes the graph node by node, the way the reference
-- implementation (docs/design/numeric-loops.u) defines each operation.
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

import Control.Applicative ((<|>))
import Control.Exception (Exception, throwIO, try)
import Control.Monad (foldM, forM, forM_, join, unless, when, zipWithM, zipWithM_)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (ContT (..))
import Data.IORef
import Data.IntMap.Strict qualified as IM
import Data.IntSet qualified as IS
import Data.List (tails)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import Data.Primitive.Array qualified as PA
import Data.Vector qualified as V
import Data.Word (Word64)
import Unison.Runtime.Builtin.Decls qualified as Ty
import Unison.Runtime.Loop.Graph
import Unison.Runtime.Loop.IR.Values qualified as Values
import Unison.Runtime.Loop.IR.Walk qualified as IR
import Unison.Runtime.PrimArray (MPrimArr)
import Unison.Runtime.PrimArray qualified as P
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
    finals :: IORef [M ()]
  }

type M = ContT (Step Val) IO

io :: IO a -> M a
io = lift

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
  | unbounded root = pure (Start (startNats root))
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
whole root
  | unbounded root = pure Nothing
  | otherwise = wholeOf root

wholeOf :: Node Val -> IO (Maybe (Step Val))
wholeOf root =
  IR.walkWhole root >>= \case
    Nothing -> pure Nothing
    Just r -> case (nodeOp root, r) of
      (_, Values.RScalar (Just v)) -> pure (Just (Done v))
      (Write {}, Values.RWrite count w) -> Just (Done (NatVal count)) <$ w
      (Scatter {}, Values.RWrite _ w) -> Just (Done unitVal) <$ w
      (Collect new _, Values.RCollect buf count) -> pure (Just (collected new count (\arr -> Values.copyInto arr buf count)))
      (Collect new _, Values.RCollectBits buf count) -> pure (Just (collected new count (\arr -> Values.packBits arr buf count)))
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
startGeneral = startWith [] (\_ -> pure ())

-- | 'startGeneral', with other results to compute in the same run, and a
-- check made once every node is computed and before anything is written.
startWith :: [Node Val] -> (Run -> M ()) -> Node Val -> IO (Step Val)
startWith extras check root = do
  let nodes = graphOf (root : extras)
      ds = foldl (\m nd -> IM.insert (key nd) (depthIn m nd) m) IM.empty nodes
      depthOf' nd = ds IM.! key nd
      -- (the one IR takes a result from any depth)
      sinkOf nd = case nodeOp nd of
        Reduce _ _ x -> depthOf' x == 1
        Fold _ _ x -> depthOf' x == 1
        Write _ _ x -> depthOf' x >= 1
        Collect _ x -> depthOf' x >= 1
        CollectBoxed x -> depthOf' x >= 1
        Scatter _ _ i x -> depthOf' i >= 1 && depthOf' x == depthOf' i
        _ -> False
  -- a write staged by a walk is not checked against the run's other
  -- writes, so walks are off when an array is written twice
  dsts <- concat <$> mapM written nodes
  twice <- or <$> sequence [(P.sameMPrimArr a b &&) <$> pure True | (i, a) <- zip [0 :: Int ..] dsts, (j, b) <- zip [0 ..] dsts, i < j]
  let ss = if IR.mode /= IR.Off && not twice then filter sinkOf nodes else []
  run <- Run <$> newIORef IM.empty <*> newIORef [] <*> pure ds <*> pure ss <*> newIORef []
  runContT (runLoop run check root) (pure . Done)
  where
    written nd = pure case nodeOp nd of
      Write a _ _ -> [a]
      Scatter _ a _ _ -> [a]
      _ -> []

key :: Node v -> Int
key = fromIntegral . nodeId

-- | Whether the graph reads @Loop.nats@.
unbounded :: Node Val -> Bool
unbounded root = any (\nd -> case nodeOp nd of Naturals -> True; _ -> False) (graph root)

-- | A prefix of @Loop.nats@ that was too short: a result still reads
-- slots after it.
data NatsShort = NatsShort

instance Show NatsShort where
  show _ = "NatsShort"

instance Exception NatsShort

-- | What a graph that reads @Loop.nats@ needs to end. A loop over the
-- space of @Loop.nats@ is /cut/ once every slot from some point on is a
-- gap: a @takeThrough@ is cut once a slot has passed its test, and a loop
-- made from cut ones is cut as its operation has it (a map of a cut loop
-- is cut; an @orElse@ is cut when both of its loops are). Each result
-- that reads the space gives a test here, of which @takeThrough@s have
-- had a slot pass, for whether what it reads is cut. With them come the
-- @takeThrough@s of the space. A graph that can't end is refused: one
-- with a result that no @takeThrough@ cuts, a write by slot number, or a
-- space expanded from the slots of @Loop.nats@.
natsNeeds :: Node Val -> Either Text ([(Int -> Bool) -> Bool], [Node Val])
natsNeeds root = do
  (_, needs, cuts) <- foldM step (IM.empty, [], []) (graph root)
  if all (\need -> need (const True)) needs
    then Right (needs, cuts)
    else Left "Loop.nats: a result reads a loop that no Loop.takeThrough ends"
  where
    never _ = False
    -- (each node that is over the space, with when it is cut)
    step (m, needs, cuts) nd =
      let cut n = IM.lookup (key n) m
          over n = isJust (cut n)
          set c = Right (IM.insert (key nd) c m, needs, cuts)
          skip = Right (m, needs, cuts)
          like n = maybe skip set (cut n)
          need c = Right (m, c : needs, cuts)
          pair name a b both = case (cut a, cut b) of
            (Just x, Just y) -> both (\h -> x h) (\h -> y h)
            (Nothing, Nothing) -> skip
            _ -> Left (name <> ": different spaces")
       in case nodeOp nd of
            Naturals -> set never
            Scalar _ -> skip
            Expand n
              | over n -> Left "Loop.expand: a space under the slots of Loop.nats has no end"
              | otherwise -> skip
            Index n -> if over n then set never else skip
            Read _ n -> like n
            Map _ n -> like n
            Somes n -> like n
            Filter _ n -> like n
            Scan _ _ n -> like n
            ScanLeft _ _ n -> like n
            TakeThrough _ n -> case cut n of
              Nothing -> skip
              Just c -> Right (IM.insert (key nd) (\h -> h (key nd) || c h) m, needs, nd : cuts)
            ZipWith _ a b -> pair "Loop.zipWith" a b \x y -> set (\h -> x h || y h)
            OrElse a b -> pair "Loop.orElse" a b \x y -> set (\h -> x h && y h)
            Broadcast _ c -> like c
            Spread _ t -> like t
            Reduce _ _ n -> maybe skip need (cut n)
            Fold _ _ n -> maybe skip need (cut n)
            Collect _ n -> maybe skip need (cut n)
            CollectBoxed n -> maybe skip need (cut n)
            Scatter _ _ i v -> pair "Loop.Sink.scatterWith" i v \x y -> need (\h -> x h || y h)
            Write _ _ n
              | over n -> Left "Loop.Sink.into: a loop of Loop.nats has no end to write to"
              | otherwise -> skip

-- | A run of a graph that reads @Loop.nats@: the run of the graph with
-- the first @n@ numbers in its place, for an @n@ at which every result is
-- cut ('natsNeeds'); the slots after a cut are gaps, which no result
-- reads, so any such @n@ gives the same results. The lengths tried grow
-- by a factor of four. A prefix may run slots after the cut, and one of
-- them may fail where the loop itself wouldn't; so when a prefix fails,
-- shorter ones are tried, down to the longest that was too short: only if
-- none between ends the loop is the failure the loop's own.
startNats :: Node Val -> IO (Step Val)
startNats root = case natsNeeds root of
  Left msg -> throwIO (LoopFailure (F.Failure Ty.miscFailureRef msg unitVal))
  Right (needs, cuts) -> natsRun needs cuts root

natsRun :: [(Int -> Bool) -> Bool] -> [Node Val] -> Node Val -> IO (Step Val)
natsRun needs cuts root = grow 0 256
  where
    limit = 2 ^ (60 :: Int) :: Int
    grow short n
      | n > limit = throwIO (LoopFailure (F.Failure Ty.miscFailureRef "Loop.nats: the loop did not end" unitVal))
      | otherwise =
          guarded (prefix n) \case
            Nothing -> grow n (4 * n)
            Just e -> between short n e
    -- (a prefix of short was too short; one of long raised e)
    between short long e
      | long - short <= 1 = throwIO e
      | otherwise =
          let mid = short + (long - short) `div` 2
           in guarded (prefix mid) \case
                Nothing -> between mid long e
                Just e' -> between short mid e'
    guarded m h =
      try (try m) >>= \case
        Left NatsShort -> h Nothing
        Right (Left (e :: LoopFailure)) -> h (Just e)
        Right (Right (Done v)) -> pure (Done v)
        Right (Right (Call f args k)) -> pure (Call f args \v -> guarded (k v) h)
    prefix n = do
      -- the graph with a range of n for Loop.nats, and for each
      -- takeThrough of its space a result that is empty until a slot
      -- passes its test
      copies <- newIORef IM.empty
      found <- newIORef []
      range <- node . Expand =<< node (Scalar (NatVal (fromIntegral n)))
      one <- node (Scalar (NatVal 1))
      let copy nd =
            (IM.lookup (key nd) <$> readIORef copies) >>= \case
              Just c -> pure c
              Nothing -> do
                c <- case nodeOp nd of
                  Naturals -> pure range
                  op -> node =<< mapChildren copy op
                modifyIORef' copies (IM.insert (key nd) c)
                when (any ((== key nd) . key) cuts) case nodeOp c of
                  TakeThrough p _ -> do
                    hit <- node . CollectBoxed =<< node . Spread one =<< node (Filter p c)
                    modifyIORef' found ((key nd, hit) :)
                  _ -> pure ()
                pure c
      root' <- copy root
      hits <- readIORef found
      let check run = do
            passed <- forM hits \(k, hit) -> do
              s <- eval run hit
              size <- case scalarOf s of
                Just (BoxedVal c) | Just (arr :: PA.Array Val) <- maybeUnwrapBuiltin c -> pure (PA.sizeofArray arr)
                _ -> failWith "Loop.nats: a cut's result is not an array"
              pure (k, size > 0)
            let has k = fromMaybe False (lookup k passed)
            unless (all (\need -> need has) needs) (io (throwIO NatsShort))
      startWith (map snd hits) check root'

-- | The nodes reachable from the root, each once, children first.
graph :: Node Val -> [Node Val]
graph root = graphOf [root]

graphOf :: [Node Val] -> [Node Val]
graphOf roots = reverse (snd (foldl go (IS.empty, []) roots))
  where
    go (seen, acc) nd
      | IS.member (key nd) seen = (seen, acc)
      | otherwise =
          let (seen', acc') = foldl go (IS.insert (key nd) seen, acc) (children (nodeOp nd))
           in (seen', nd : acc')

-- | A node's depth, given its children's.
depthIn :: IM.IntMap Int -> Node Val -> Int
depthIn m (Node _ op) = case op of
  Scalar _ -> 0
  Naturals -> 1
  Expand n -> d n + 1
  Reduce _ _ n -> d n - 1
  Fold _ _ n -> d n - 1
  Write {} -> 0
  Scatter {} -> 0
  Collect {} -> 0
  CollectBoxed _ -> 0
  Broadcast _ c -> d c
  Spread _ t -> d t
  _ -> case children op of
    n : _ -> d n
    [] -> 0
  where
    d n = m IM.! key n

-- | Continues a run: from the start, or with the result of the function
-- it was waiting for. Gives the next phase, or the failure it raised.
resume :: Phase Val -> Val -> IO (Either (F.Failure Val) (Phase Val))
resume ph v = do
  r <- try case ph of
    Start m -> m
    Waiting _ _ k -> k v
    Finished _ -> throwIO (LoopFailure (F.Failure Ty.miscFailureRef "Loop.run: the run has ended" unitVal))
    Broken -> throwIO (LoopFailure (F.Failure Ty.miscFailureRef "Loop.run: the run has ended" unitVal))
  pure case r of
    Left (LoopFailure e) -> Left e
    Right (Done x) -> Right (Finished x)
    Right (Call f args k) -> Right (Waiting f args k)

-- | Every read, then every write, then the scalar's value.
runLoop :: Run -> (Run -> M ()) -> Node Val -> M Val
runLoop run check root = do
  s <- eval run root
  check run
  ws <- io (reverse <$> readIORef (writes run))
  checkOverlaps ws
  -- the writes in place first: they read the arrays as they were
  io (writeIORef (writes run) [])
  sequence_ . reverse =<< io (readIORef (finals run))
  ws' <- io (reverse <$> readIORef (writes run))
  sequence_ [w | (_, _, w) <- ws ++ ws']
  case V.toList (vals s) of
    [Just r] -> pure r
    _ -> failWith "Loop.run: the result is a gap"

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
eval run nd@(Node _ op) =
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
          s <- evalOp run op
          io (modifyIORef' (memo run) (IM.insert k s))
          pure s
  where
    k = key nd

-- | The scalars a result's root space reads: its expands' lengths and the
-- values spread over it.
scalarInputs :: Run -> Node Val -> [Node Val]
scalarInputs run sink = go IS.empty (children (nodeOp sink))
  where
    depthOf nd = depths run IM.! key nd
    go _ [] = []
    go seen (nd : rest)
      | IS.member (key nd) seen = go seen rest
      | depthOf nd == 0 = nd : go (IS.insert (key nd) seen) rest
      | otherwise = go (IS.insert (key nd) seen) (children (nodeOp nd) ++ rest)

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
  let lookup0 nd = scalarOf <$> IM.lookup (key nd) done0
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
    (Collect new _, Values.RCollect buf count) -> do
      res <- apply new [NatVal (fromIntegral count)]
      arr <- case res of
        BoxedVal c | Just a <- maybeUnwrapBuiltin c -> pure a
        _ -> failWith "Loop.Sink.collect: the constructor did not give an array"
      size <- io (P.size arr)
      when (size < count) . io $ outOfBounds "Loop.Sink.collect" size
      io (Values.copyInto arr buf count)
      pure (scalarSlots (Just (BoxedVal (wrapBuiltin arr))))
    (Collect new _, Values.RCollectBits buf count) -> do
      res <- apply new [NatVal (fromIntegral count)]
      arr <- case res of
        BoxedVal c | Just a <- maybeUnwrapBuiltin c -> pure a
        _ -> failWith "Loop.Sink.collect: the constructor did not give an array"
      size <- io (P.size arr)
      when (size < count) . io $ outOfBounds "Loop.Sink.collect" size
      io (Values.packBits arr buf count)
      pure (scalarSlots (Just (BoxedVal (wrapBuiltin arr))))
    (_, Values.RBoxed xs) -> do
      let arr :: PA.Array Val = PA.arrayFromList xs
      pure (scalarSlots (Just (BoxedVal (wrapBuiltin arr))))
    _ -> failWith "Loop: a walk's result does not match its node"
  io (modifyIORef' (memo run) (IM.insert (key nd) s))

scalarSlots :: Maybe Val -> Slots
scalarSlots v = Slots [] (V.singleton v)

evalOp :: Run -> Op Val -> M Slots
evalOp run = \case
  Scalar x -> pure (Slots [] (V.singleton (Just x)))
  Naturals -> failWith "Loop.nats: not run as a prefix"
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
  Map f n -> do
    s <- eval run n
    vs <- forM (vals s) (traverse \x -> apply f [x])
    pure s {vals = vs}
  ZipWith f a b -> do
    s <- eval run a
    t <- eval run b
    sameShape "Loop.zipWith: different spaces" s t
    vs <- V.zipWithM both (vals s) (vals t)
    pure s {vals = vs}
    where
      both (Just x) (Just y) = Just <$> apply f [x, y]
      both _ _ = pure Nothing
  OrElse a b -> do
    s <- eval run a
    t <- eval run b
    sameShape "Loop.orElse: different spaces" s t
    pure s {vals = V.zipWith (<|>) (vals s) (vals t)}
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
  TakeThrough p n -> do
    s <- eval run n
    let go _ [] = pure []
        go True (_ : rest) = (Nothing :) <$> go True rest
        go False (Nothing : rest) = (Nothing :) <$> go False rest
        go False (Just x : rest) = do
          hit <- apply p [x] >>= boolOf
          (Just x :) <$> go hit rest
    segs <- forM (segments s) $ traverse \seg -> V.fromList <$> go False (V.toList seg)
    pure (withSegments s segs)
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
  Broadcast p c -> do
    a <- eval run p
    s <- eval run c
    when (depth s == 0) $ failWith "Loop.broadcast: not a child of the first loop's space"
    -- the child's parent space is the child's shape less its last level
    unless (shape a == init (shape s) && V.length (vals a) == V.length (last (shape s))) $
      failWith "Loop.broadcast: not a child of the first loop's space"
    let segs = zipWith (\x -> fmap (fmap (\y -> x <* y))) (V.toList (vals a)) (segments s)
    pure (withSegments s segs)
  Spread v t -> do
    x <- scalarOf <$> eval run v
    s <- eval run t
    pure s {vals = fmap (\y -> x <* y) (vals s)}
  Reduce z f n -> do
    s <- eval run n
    rs <- forM (segments s) $ traverse \seg ->
      reduceOrder z f (map (fromMaybe z) (V.toList seg))
    pure (up s rs)
  Fold z f n -> do
    s <- eval run n
    rs <- forM (segments s) $ traverse \seg ->
      foldM (\acc -> maybe (pure acc) \x -> apply f [acc, x]) z (V.toList seg)
    pure (up s rs)
  Write dst off n -> do
    s <- eval run n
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
    sameShape (name <> ": different spaces") is s
    size <- io (P.size dst)
    pairs <-
      fmap catMaybes . forM (zip (V.toList (vals is)) (V.toList (vals s))) $ \case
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
  Collect new n -> do
    s <- eval run n
    let xs = catMaybes (V.toList (vals s))
    r <- apply new [NatVal (fromIntegral (length xs))]
    arr <- case r of
      BoxedVal c | Just a <- maybeUnwrapBuiltin c -> pure a
      _ -> failWith "Loop.Sink.collect: the constructor did not give an array"
    size <- io (P.size arr)
    when (size < length xs) . io $ outOfBounds "Loop.Sink.collect" size
    io (forM_ (zip [0 ..] xs) \(j, x) -> primWrite arr j x)
    pure (Slots [] (V.singleton (Just (BoxedVal (wrapBuiltin arr)))))
  CollectBoxed n -> do
    s <- eval run n
    let arr :: PA.Array Val = PA.arrayFromList (catMaybes (V.toList (vals s)))
    pure (Slots [] (V.singleton (Just (BoxedVal (wrapBuiltin arr)))))

addWrite :: Run -> MPrimArr -> IS.IntSet -> M () -> M ()
addWrite run dst is w = io (modifyIORef' (writes run) ((dst, is, w) :))

-- | The scalar space's one slot.
scalarOf :: Slots -> Maybe Val
scalarOf s = case V.toList (vals s) of
  [x] | null (shape s) -> x
  _ -> Nothing

-- | Spaces are the same when their segment sizes are, level by level.
sameShape :: Text -> Slots -> Slots -> M ()
sameShape msg s t =
  unless (shape s == shape t && V.length (vals s) == V.length (vals t)) $ failWith msg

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

boolOf :: Val -> M Bool
boolOf = \case
  BoolVal b -> pure b
  _ -> failWith "Loop.filter: expected a Boolean"

-- | numeric.md's order of reduce: rounds of trees of 16 vectors of 8 lanes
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

-- | numeric.md's order of scan: a tree within each block of 8, a running
-- value across blocks, then the last elements one at a time.
scanOrder :: Val -> Val -> [Val] -> M [Val]
scanOrder z f xs = go z 0 []
  where
    arr = V.fromList xs
    n = V.length arr
    f2 x y = apply f [x, y]
    block :: [Val] -> M [Val]
    block p0 = do
      p1 <- forM [0 .. 7] \j ->
        if odd j then f2 (p0 !! (j - 1)) (p0 !! j) else pure (p0 !! j)
      p2 <- forM [0 .. 7] \j ->
        if j == 2 || j == 3
          then f2 (p1 !! 1) (p1 !! j)
          else
            if j == 6 || j == 7
              then f2 (p1 !! 5) (p1 !! j)
              else pure (p1 !! j)
      forM [0 .. 7] \j -> if j >= 4 then f2 (p2 !! 3) (p2 !! j) else pure (p2 !! j)
    go :: Val -> Int -> [[Val]] -> M [Val]
    go c i out
      | i + 8 <= n = do
          b <- block (V.toList (V.slice i 8 arr))
          outs <- mapM (f2 c) b
          go (last outs) (i + 8) (outs : out)
      | otherwise = do
          (_, rest) <-
            foldM
              (\(acc, os) x -> do acc' <- f2 acc x; pure (acc', acc' : os))
              (c, [])
              (V.toList (V.drop i arr))
          pure (concat (reverse out) ++ reverse rest)

primRead :: MPrimArr -> Int -> IO Val
primRead a i =
  P.kind a >>= \case
    P.Floats -> (\w -> Val (fromIntegral w) floatTypeTag) <$> P.readWord a i
    P.Ints -> IntVal . fromIntegral <$> P.readWord a i
    P.Nats -> NatVal <$> P.readWord a i
    P.Bits -> BoolVal <$> P.readBit a i

primWrite :: MPrimArr -> Int -> Val -> IO ()
primWrite a i v =
  P.kind a >>= \case
    P.Bits -> P.writeBit a i (case v of BoolVal b -> b; _ -> False)
    _ -> P.writeWord a i (fromIntegral (getUnboxedVal v) :: Word64)
