-- | Loops kept by the shape of their graph
-- (docs/design/numerics/loops-plan.md, L2).
--
-- A run's analysis ('Unison.Runtime.Loop', 'Unison.Runtime.Loop.Blocks')
-- costs microseconds, more than the loop does for a few thousand slots.
-- When it ends in one write computed by one fused loop, what it found is
-- kept ('store') under the graph's shape: the loop, and where each of the
-- loop's arrays and numbers came from in the graph. A later run of a graph
-- of the same shape ('hit') fills the loop's table from its own nodes,
-- checks what the analysis checked of the numbers, and runs the loop.
--
-- The shape is everything the analysis looks at but the numbers: the
-- operations and how they are joined, each function's code (and that its
-- captured values are numbers, or functions that capture nothing: their
-- codes), the kinds of the arrays and which of them are the same array,
-- and the types of the starting values. The numbers (lengths, offsets,
-- captured values, starting values, sizes) are the table's.
--
-- @UNISON_LOOP_SHAPE=off@ turns this off. @UNISON_LOOP_SHAPE=verify@ runs
-- the analysis every time and raises if what it finds differs from what
-- this would have run with.
module Unison.Runtime.Loop.Shape
  ( hit,
    store,
  )
where

import Control.Exception (throwIO)
import Control.Monad (forM, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Maybe (MaybeT (..))
import Data.IORef
import Data.Int (Int64)
import Data.IntMap.Strict qualified as IM
import Data.Map.Strict qualified as Map
import Data.Primitive.ByteArray (mutableByteArrayContents)
import Data.Vector qualified as V
import Data.Word (Word64)
import Foreign.Ptr (FunPtr, ptrToWordPtr)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Unison.Runtime.Loop.Blocks qualified as Blocks
import Unison.Runtime.Loop.Blocks (Recipe (..))
import Unison.Runtime.Loop.Fuse (Src (..), bindFused, runFused)
import Unison.Runtime.Loop.Graph
import Unison.Runtime.Loop.Nest (bindNested, runNested)
import Unison.Runtime.MCode (CombIx, GCombInfo (..))
import Unison.Runtime.PrimArray (Kind (..), MPrimArr (..))
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.Stack (UnboxedTypeTag (..), Val (..), segToList, pattern NatVal, pattern PAp, pattern UnboxedTypeTag)

data Setting = Off | On | Verify
  deriving (Eq)

setting :: Setting
setting = unsafePerformIO do
  lookupEnv "UNISON_LOOP_SHAPE" <&> \case
    Just "off" -> Off
    Just "verify" -> Verify
    _ -> On
  where
    (<&>) = flip fmap
{-# NOINLINE setting #-}

-- | What is kept for a shape. Nodes are named by their positions in the
-- graph's order ('survey'); a source's node is its position.
data Entry = Entry
  { eNested :: Bool,
    eFun :: FunPtr (),
    -- | for each of the loop's arrays, a node that holds it
    eArrays :: [Int],
    eTable :: [Src],
    eDirect :: Bool,
    eMask :: Bool,
    eReduce :: Bool,
    eLens :: [Int],
    eSlices :: [(Int, Src)]
  }

-- | A shape: the operations and how they are joined, as numbers, and the
-- codes of the functions, in the graph's order.
type Shape = ([Int64], [CombIx])

entries :: IORef (Map.Map Shape Entry)
entries = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE entries #-}

-- | A graph in order: its shape, its nodes by position, and the position
-- of each id.
data Survey = Survey Shape (V.Vector (Node Val)) (IM.IntMap Int)

data St = St
  { stPos :: !(IM.IntMap Int),
    stDepth :: !(IM.IntMap Int),
    stNodes :: ![Node Val],
    stCount :: !Int,
    stKey :: ![Int64],
    stCodes :: ![CombIx],
    stArrays :: ![MPrimArr]
  }

give :: MaybeT IO a
give = MaybeT (pure Nothing)

-- | The graph of a run that is one write over a root space (with at most
-- child spaces below it) whose scalars are all numbers given outright.
-- Nothing for any other graph.
survey :: Node Val -> IO (Maybe Survey)
survey root = runMaybeT do
  -- the root's own space is the scalar's
  case nodeOp root of
    Write {} -> pure ()
    Reduce {} -> pure ()
    _ -> give
  st <- lift (newIORef (St IM.empty IM.empty [] 0 [] [] []))
  let emit ws = lift (modifyIORef' st \s -> s {stKey = foldl (flip (:)) (stKey s) ws})
      code c = lift (modifyIORef' st \s -> s {stCodes = c : stCodes s})
      array a = do
        k <- lift (P.kind a)
        s <- lift (readIORef st)
        let seen = reverse (stArrays s)
        i <- case [j | (j, b) <- zip [0 :: Int ..] seen, P.sameMPrimArr a b] of
          j : _ -> pure j
          [] -> length seen <$ lift (writeIORef st s {stArrays = a : stArrays s})
        emit [fromIntegral (fromEnum k), fromIntegral i]
      lam nargs f = case f of
        Val _ (PAp cix (LamI {}) seg) -> do
          let caps = segToList seg
          code cix
          if all number caps
            then do
              -- (more, and the values are in the plan: 'Lambda.lambdaShaped')
              when (length caps + nargs > 3) give
              emit [fromIntegral (length caps)]
            else do
              mapM_
                ( \case
                    Val _ (PAp c' (LamI {}) sg) | null (segToList sg) -> code c'
                    _ -> give
                )
                caps
              emit [-(fromIntegral (length caps))]
        _ -> give
      number = \case
        Val _ (UnboxedTypeTag _) -> True
        _ -> False
      tagOf = \case
        Val _ (UnboxedTypeTag t) -> emit [tagCode t]
        _ -> give
      visit :: Bool -> Node Val -> MaybeT IO Int
      visit isRoot nd = do
        s <- lift (readIORef st)
        case IM.lookup (key nd) (stPos s) of
          Just p -> do
            emit [-1 - fromIntegral p]
            pure (stDepth s IM.! key nd)
          Nothing -> do
            let p = stCount s
            lift (writeIORef st s {stPos = IM.insert (key nd) p (stPos s), stNodes = nd : stNodes s, stCount = p + 1})
            d <- case nodeOp nd of
              Scalar v -> 0 <$ (emit [1] >> tagOf v)
              Expand x -> emit [2] >> ((+ 1) <$> visit False x)
              Index x -> emit [3] >> visit False x
              Read a x -> emit [4] >> array a >> visit False x
              Map f x -> emit [5] >> lam 1 f >> visit False x
              ZipWith f a b -> emit [6] >> lam 2 f >> visit False a >>= \d -> d <$ visit False b
              Filter f x -> emit [7] >> lam 1 f >> visit False x
              Broadcast q c -> emit [8] >> visit False q >> visit False c
              Spread q t -> emit [9] >> visit False q >> visit False t
              Reduce z f x | isRoot -> emit [13] >> tagOf z >> lam 2 f >> (0 <$ visit False x)
              Reduce z f x -> emit [10] >> tagOf z >> lam 2 f >> (subtract 1 <$> visit False x)
              Fold z f x -> emit [11] >> tagOf z >> lam 2 f >> (subtract 1 <$> visit False x)
              Write a _ x | isRoot -> emit [12] >> array a >> (0 <$ visit False x)
              _ -> give
            -- every scalar is a number given outright, but the write
            case nodeOp nd of
              Scalar _ -> pure ()
              _ | isRoot -> pure ()
              _ -> when (d <= 0) give
            lift (modifyIORef' st \t -> t {stDepth = IM.insert (key nd) d (stDepth t)})
            pure d
  _ <- visit True root
  s <- lift (readIORef st)
  pure (Survey (stKey s, stCodes s) (V.fromList (reverse (stNodes s))) (stPos s))

tagCode :: UnboxedTypeTag -> Int64
tagCode = \case
  CharTag -> 1
  FloatTag -> 2
  IntTag -> 3
  NatTag -> 4
  WitnessTag n -> 16 + fromIntegral n

key :: Node v -> Int
key = fromIntegral . nodeId

-- | A number of the table, from the graph's nodes.
value :: V.Vector (Node Val) -> Maybe Word64 -> Src -> MaybeT IO Word64
value nodes off = go
  where
    go = \case
      SConst w -> pure w
      SCap p j -> case fn (nodeOp (nodes V.! fromIntegral p)) of
        Just (Val _ (PAp _ _ seg)) | Val u (UnboxedTypeTag _) : _ <- drop j (segToList seg) -> pure (fromIntegral u)
        _ -> give
      SScalar p -> case nodeOp (nodes V.! fromIntegral p) of
        Scalar (Val u (UnboxedTypeTag _)) -> pure (fromIntegral u)
        _ -> give
      SSizeOf p -> case nodeOp (nodes V.! fromIntegral p) of
        Read a _ -> fromIntegral <$> lift (P.size a)
        _ -> give
      SZ p -> case nodeOp (nodes V.! fromIntegral p) of
        Reduce (Val u (UnboxedTypeTag _)) _ _ -> pure (fromIntegral u)
        Fold (Val u (UnboxedTypeTag _)) _ _ -> pure (fromIntegral u)
        _ -> give
      SWriteOff -> maybe give pure off
      SSum ss -> sum <$> mapM go ss
      -- the run's scratch: filled in by the run
      SScratch {} -> pure 0
      SUnknown -> give
    fn = \case
      Map f _ -> Just f
      ZipWith f _ _ -> Just f
      Filter f _ -> Just f
      Reduce _ f _ -> Just f
      Fold _ f _ -> Just f
      _ -> Nothing

-- | A run as an entry would do it: the space's length, the loop's arrays
-- and its table (scratch addresses not yet in).
data Bound = Bound Int [MPrimArr] [Word64]

-- | The entry's loop bound to this graph, if what the analysis checked
-- holds here.
bind :: Entry -> V.Vector (Node Val) -> Node Val -> MaybeT IO Bound
bind e nodes root = do
  let off = case nodeOp root of
        Write _ o _ -> Just o
        _ -> Nothing
  lens <- mapM (\p -> value nodes off (SScalar (fromIntegral p))) (eLens e)
  n <- case lens of
    w : ws | all (== w) ws -> pure (fromIntegral w :: Int)
    _ -> give
  when (n < 0) give
  -- each slice inside its array
  mapM_
    ( \(p, src) -> do
        c <- (fromIntegral :: Word64 -> Int) <$> value nodes off src
        size <- case nodeOp (nodes V.! p) of
          Read a _ -> lift (P.size a)
          _ -> give
        unless (n == 0 || (c >= 0 && c <= size && n <= size - c)) give
    )
    (eSlices e)
  -- the write inside the destination
  case nodeOp root of
    Write dst o' _ -> do
      size <- lift (P.size dst)
      let o = fromIntegral o' :: Int
      unless (o >= 0 && o <= size && n <= size - o) give
    _ -> pure ()
  arrays <- forM (eArrays e) \p -> case nodeOp (nodes V.! p) of
    Read a _ -> pure a
    Write a _ _ -> pure a
    _ -> give
  table <- mapM (value nodes off) (eTable e)
  pure (Bound n arrays table)

-- | What 'hit' found, for 'store' to check under @verify@.
data Pending = NoEntry | Refused | Would Entry Bound

pending :: IORef Pending
pending = unsafePerformIO (newIORef NoEntry)
{-# NOINLINE pending #-}

-- | The run's result by a loop kept for the graph's shape, if there is
-- one and it takes this run.
hit :: Node Val -> IO (Maybe Val)
hit root
  | setting /= Off = do
      when (setting == Verify) (writeIORef pending NoEntry)
      m <- readIORef entries
      if Map.null m
        then pure Nothing
        else
          survey root >>= \case
            Nothing -> pure Nothing
            Just (Survey k nodes _) -> case Map.lookup k m of
              Nothing -> pure Nothing
              Just e -> do
                b <- runMaybeT (bind e nodes root)
                if setting == Verify
                  then Nothing <$ writeIORef pending (maybe Refused (Would e) b)
                  else maybe (pure Nothing) (run e root) b
hit _ = pure Nothing

run :: Entry -> Node Val -> Bound -> IO (Maybe Val)
run e root (Bound n arrays table) = do
  let wb = if eNested e then Blocks.nestedBlock else Blocks.walkBlock
      blk = max 1 (min wb n)
      stride = if eDirect e then Blocks.inPlaceBlock else wb
  -- the scratch the loop stores into, when it doesn't write the
  -- destination itself
  scratch <-
    if eDirect e
      then pure Nothing
      else do
        v <- P.newPinnedUninit Nats blk
        mk <- if eMask e then Just <$> P.newPinnedUninit Bits blk else pure Nothing
        -- a write is staged whole; a reduction takes each block
        stage <- if eReduce e then pure v else P.newUninit Nats n
        smask <- if eMask e && not (eReduce e) then Just <$> P.new Bits n else pure Nothing
        pure (Just (v, mk, stage, smask))
  let fill = \case
        (SScratch _ False, _) | Just (v, _, _, _) <- scratch -> addr v
        (SScratch _ True, _) | Just (_, Just mk, _, _) <- scratch -> addr mk
        (_, w) -> w
      table' = map fill (zip (eTable e) table)
  loop <-
    if eNested e
      then runNested <$> bindNested (eFun e) arrays table'
      else (\f base m -> (\ok -> if ok then m else -1) <$> runFused f base m) <$> bindFused (eFun e) arrays table'
  let blocks each base
        | base >= n = pure True
        | otherwise = do
            done <- loop base (min stride (n - base))
            if done <= 0
              then pure False
              else do
                more <- each base done
                if more then blocks each (base + done) else pure False
  case nodeOp root of
    Write dst off _ -> do
      let o = fromIntegral off :: Int
          each base done = do
            case scratch of
              Just (v, mk, stage, smask) -> do
                Blocks.copyWords stage base v 0 done
                mapM_ (\sm -> Blocks.copyMask sm base mk done) smask
              Nothing -> pure ()
            pure True
      ok <- blocks each 0
      if not ok
        then pure Nothing
        else do
          case scratch of
            Just (_, _, stage, Nothing) -> Blocks.copyWords dst o stage 0 n
            Just (_, _, stage, Just sm) -> Blocks.maskedCopy dst o stage sm n
            Nothing -> pure ()
          pure (Just (NatVal (fromIntegral n)))
    Reduce (Val zu ztag@(UnboxedTypeTag _)) f _
      | Just (v, mk, _, _) <- scratch ->
          Blocks.reduceOver f (fromIntegral zu) blk >>= \case
            Nothing -> pure Nothing
            Just (step, end, release) -> do
              ok <- blocks (\_ done -> step v mk done) 0
              w <- if ok then end else pure Nothing
              release
              pure ((\x -> Val (fromIntegral x) ztag) <$> w)
    _ -> pure Nothing
  where
    addr (MPrimArr a) = fromIntegral (ptrToWordPtr (mutableByteArrayContents a))

-- | Keeps what a run's analysis found, for the graph's shape. The run was
-- the one write, computed by the recipe's loop, and it succeeded.
store :: Node Val -> Recipe -> IO ()
store root rc
  | setting /= Off,
    SUnknown `notElem` concatMap flat (rcTable rc ++ map snd (rcSlices rc)) =
      survey root >>= \case
        Nothing -> pure ()
        Just (Survey k nodes pos) -> do
          let at i = IM.lookup (fromIntegral i) pos
              src = \case
                SCap i j -> (\p -> SCap (fromIntegral p) j) <$> at i
                SScalar i -> SScalar . fromIntegral <$> at i
                SSizeOf i -> SSizeOf . fromIntegral <$> at i
                SZ i -> SZ . fromIntegral <$> at i
                SSum ss -> SSum <$> traverse src ss
                s -> Just s
              holder a =
                case [p | (p, nd) <- zip [0 ..] (V.toList nodes), holds a (nodeOp nd)] of
                  p : _ -> Just p
                  [] -> Nothing
              holds a = \case
                Read b _ -> P.sameMPrimArr a b
                Write b _ _ -> P.sameMPrimArr a b
                _ -> False
              entry =
                Entry (rcNested rc) (rcFun rc)
                  <$> traverse holder (rcArrays rc)
                  <*> traverse src (rcTable rc)
                  <*> pure (rcDirect rc)
                  <*> pure (rcMask rc)
                  <*> pure (rcReduce rc)
                  <*> traverse at (rcLens rc)
                  <*> traverse (\(i, s) -> (,) <$> at i <*> src s) (rcSlices rc)
          case entry of
            Nothing -> pure ()
            Just e -> do
              when (setting == Verify) do
                p <- readIORef pending
                writeIORef pending NoEntry
                case p of
                  NoEntry -> pure ()
                  Refused -> mismatch "the cache refused a run the analysis took"
                  Would e0 (Bound _ arrays table) -> do
                    -- what the entry would have run, against what ran
                    again <- runMaybeT (bind e nodes root)
                    let same = case again of
                          Just (Bound _ arrays' table') ->
                            eFun e0 == rcFun rc
                              && eDirect e0 == rcDirect rc
                              && eMask e0 == rcMask rc
                              && eReduce e0 == rcReduce rc
                              && length arrays == length (rcArrays rc)
                              && and (zipWith P.sameMPrimArr arrays (rcArrays rc))
                              && and (zipWith P.sameMPrimArr arrays' (rcArrays rc))
                              && known table == known (rcValues rc)
                              && known table' == known (rcValues rc)
                          Nothing -> False
                        known ws = [w | (s, w) <- zip (rcTable rc) ws, not (scratchy s)]
                    unless same (mismatch "the cache's loop differs from the analysis's")
              atomicModifyIORef' entries \m -> (Map.insert k e m, ())
  where
    flat = \case
      SSum ss -> concatMap flat ss
      s -> [s]
    scratchy = \case
      SScratch {} -> True
      _ -> False
    mismatch msg = throwIO (userError ("Loop.Shape (UNISON_LOOP_SHAPE=verify): " ++ msg))
store _ _ = pure ()
