{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | Loops over blocks (docs/design/numerics/loops-plan.md, L3): the
-- results that read a root space (a reduction, a fold, a write, a collect)
-- computed by walking the space in blocks of 'walkBlock' slots, each node a
-- pass over the block, so that nothing the size of the space is
-- materialized between nodes.
--
-- A walk takes the results that can be computed together, all over one
-- root space, with the values of the scalars they read already known (the
-- caller, "Unison.Runtime.Loop", computes those first; a reduction spread
-- back into its own loop is computed by an earlier walk). A node's value in
-- a block is a slice of words, its own scratch or a view of an array, and a
-- mask of its gaps (none when it has none).
--
-- Tuples are gone after the first step. Each node of the graph is lowered
-- ('Low') to a leaf for each word of its values ('Info'): a loop of tuples
-- is a tuple of loops of words, sharing their gaps. A function of tuples
-- is planned as a plan for each word of its result, each of all the words
-- of its arguments, so an elementwise node's leaves are plans (or one of
-- the arguments' leaves as it is), and a fold's, a scan's or a
-- reduction's are the words of its state, which step together. The
-- passes, the fused loops ("Unison.Runtime.Loop.Fuse",
-- "Unison.Runtime.Loop.Nest") and the results see leaves only.
--
-- A walk refuses ('Nothing') what it cannot do, and the caller computes it
-- on the generic path, which gives the same result or raises: a lambda that
-- does not plan, values that are not numbers or tuples of them, a
-- deeper space, a step that would fail, an index out of bounds. So a walk
-- never raises, and its writes are staged: they are done with the run's
-- other writes, after every node.
module Unison.Runtime.Loop.Blocks
  ( Result (..),
    Refused (..),
    refuse,
    -- for the one IR's lowering (Unison.Runtime.Loop.IR.Lower)
    Acc (..),
    accOf,
    boxV,
    boxable,
    valueV,
    wordsIn,
    wordTys,
    Mode (..),
    walk,
    walkWith,
    reduceOver,
    reduceRoundsOver,
    foldOver,
    scatterOver,
    forWrite,
    Prepared,
    runPrepared,
    dropPrepared,
    preparedRecipe,
    Recipe (..),
    walkBlock,
    acrossBlock,
    nestedBlock,
    copyWords,
    copyMask,
    maskedCopy,
    enabled,
    copyInto,
    inPlaceBlock,
    recognizeConvolve,
    packBits,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (Exception, finally, throwIO, try)
import Control.Monad (foldM, forM, forM_, unless, when)
import Data.Functor ((<&>))
import Data.IORef
import Data.Int (Int64)
import Data.IntMap.Strict qualified as IM
import Data.IntSet qualified as IS
import Data.List (nub)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe)
import Data.Primitive.Array (MutableArray, newArray, readArray, writeArray)
import Data.Primitive.ByteArray (MutableByteArray (..))
import Data.Word (Word64)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray, withArray)
import Foreign.Ptr (FunPtr, Ptr)
import Foreign.Storable (peek, poke)
import GHC.Exts (MutableArray#, MutableByteArray#, RealWorld)
import GHC.Float (castWord64ToDouble)
import GHC.Stack (HasCallStack, callStack, prettyCallStack)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafeInterleaveIO, unsafePerformIO)
import Unison.Runtime.Loop.Across (Across (..), fuseAcross, probeAcross, runAcross)
import Unison.Runtime.Loop.Fuse (Desc (..), Export (..), FoldLoop, ScanTupleLoop, Src (..), W (..), foldLoop, fuse, fusedParts, plain, runFoldLoop, runFused, runScanLoop, runScanTupleLoop, runTupleLoop, scanLoop, scanTupleLoop, tupleLoop)
import Unison.Runtime.Loop.Graph
import Unison.Runtime.Loop.Nest (childRoom, fuseNested, nestedParts, runNested)
import Unison.Runtime.PrimArray (Kind (..), MPrimArr (..))
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.PrimArray.Fused (fusedAvailable)
import Unison.Runtime.PrimArray.Kernels (Fn (..), compressWords, kernelScatterWith, map_copy, recognize, scanAddF64, scanAddU64)
import Unison.Runtime.PrimArray.Lambda
  ( Arg (..),
    ArgShape (..),
    Carried (..),
    VShape (..),
    WTy (..),
    eraseV,
    joinV,
    unifyV,
    resultShape,
    lambdaTypedR,
    sumLayout,
    CarriedT (..),
    Encoded (..),
    FoldLeaf (..),
    Lam (..),
    PlanInfo (piFusable),
    convolveRunner,
    encodeLam,
    foldLeaves,
    freeEncoded,
    kernelsOn,
    lamAddConst,
    lamAddConstParts,
    lamConst,
    lamInsertArg,
    lamPassthrough,
    lamSum2,
    lamSum2Parts,
    lambda,
    lambdaScatterWith,
    lambdaShaped,
    passPlan,
    planBits,
    planChecked,
    runEncoded,
    shapeWidth,
    pattern AFields,
  )
import Unison.Runtime.PrimArray.Ops qualified as Ops
import Unison.Runtime.Stack
  ( Closure,
    UnboxedTypeTag (..),
    Val (..),
    charTypeTag,
    floatTypeTag,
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
  | -- | a collect: the values, in the first so many words of an array
    RCollect MPrimArr Int
  | -- | a collect of Booleans: each a word, 0 or 1 ('packBits')
    RCollectBits MPrimArr Int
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

-- | A node's value in a block: m words of an array from an offset, and
-- the mask of its gaps (a Bits array from bit 0; none when there are no
-- gaps).
data BV = BV !MPrimArr !Int !(Maybe MPrimArr)

-- | A pass: the node's value in the block from base, m slots, given the
-- values of the nodes before it.
type Pass = Vals -> Int -> Int -> IO BV

-- | The values of the space's nodes in the current block, by their
-- position in the walk.
type Vals = MutableArray RealWorld BV

-- | A result: a step for each block, then the finish.
data Consumer = Consumer (Vals -> Int -> Int -> IO ()) (IO Result)

-- | The walk of a root space for the given results (each a node of the
-- scalar space reading a node of a root space), the scalars they read
-- given by @scalar@ (a value or a gap; Nothing if not known); Nothing if
-- it refuses.
walk :: Mode -> (Node Val -> Int) -> (Node Val -> Maybe (Maybe Val)) -> [Node Val] -> IO (Maybe [Result])
walk mode depthOf scalar sinks = fmap fst <$> walkWith mode depthOf scalar sinks

-- | 'walk', and how the walk can be run again for a graph of the same
-- shape, if it can ('Recipe').
walkWith :: Mode -> (Node Val -> Int) -> (Node Val -> Maybe (Maybe Val)) -> [Node Val] -> IO (Maybe ([Result], Maybe Recipe))
walkWith mode depthOf scalar sinks =
  prepare False mode depthOf scalar sinks >>= \case
    Nothing -> pure Nothing
    Just (_, _, p) -> fmap (,preparedRecipe p) <$> runPrepared p

-- | A walk compiled and ready to run, holding its scratch until it has
-- run or is dropped.
data Prepared = Prepared (IO (Maybe [Result])) (IO ()) (Maybe Recipe)

-- | Runs a prepared walk (once), then gives back its scratch.
runPrepared :: Prepared -> IO (Maybe [Result])
runPrepared (Prepared r _ _) = r

-- | Gives back the scratch of a prepared walk that won't run.
dropPrepared :: Prepared -> IO ()
dropPrepared (Prepared _ release _) = release

-- | How to run the walk again for another graph of the same shape, when
-- it is one write computed by one fused loop
-- ("Unison.Runtime.Loop.Shape").
preparedRecipe :: Prepared -> Maybe Recipe
preparedRecipe (Prepared _ _ r) = r

-- | A walk that is one write by one fused loop: the loop, the arrays it
-- was given and where its table's numbers came from (and what they were),
-- and what the analysis checked on the way.
data Recipe = Recipe
  { rcNested :: Bool,
    rcFun :: FunPtr (),
    rcArrays :: [MPrimArr],
    rcTable :: [Src],
    rcValues :: [Word64],
    -- | the loop writes the destination itself; otherwise it stores in
    -- scratch the blocks of the nodes the result reads
    rcDirect :: Bool,
    -- | for each node stored, in the result's order, whether it has gaps
    rcMasks :: [Bool],
    -- | the scalars (their nodes' ids) that give the space's length, which
    -- agree
    rcLens :: [Word64],
    -- | the reads that are slices (their nodes' ids) and their offsets,
    -- each inside its array for the space's length
    rcSlices :: [(Word64, Src)],
    -- | the walk had two loops to choose from, by what the run's first
    -- parents read ('Unison.Runtime.Loop.Across'): the loop kept for the
    -- shape is the first run's, which another run's analysis needn't
    -- agree with
    rcEither :: Bool,
    -- | the loop is the one that takes parents together, whose blocks
    -- 'Unison.Runtime.Loop.Across.runAcross' runs
    rcAcross :: Bool
  }

-- | How results write: 'Staged', to be done after every node, or
-- 'Direct', into the destination as the walk goes. A direct write is for
-- a walk that can't fail once started (see 'directLength').
data Mode = Staged | Direct
  deriving (Eq)

-- | The walk of a write alone, compiled once: the number of slots it
-- writes, and whether it writes directly. It does if it can't fail once
-- its blocks start (every read of the space is a slice, checked before
-- the first block, and no step is checked), and then it is to run at the
-- end of the run; otherwise it is staged, as 'walk' would have it.
forWrite :: (Node Val -> Int) -> (Node Val -> Maybe (Maybe Val)) -> Node Val -> IO (Maybe (Word64, Bool, Prepared))
forWrite depthOf scalar sink = prepare True Direct depthOf scalar [sink]

-- | Compiles a walk; with @ifSafe@, in the mode given only if it can't
-- fail once started, and staged otherwise. The number of slots, whether
-- it is in the mode given, and the walk.
prepare :: Bool -> Mode -> (Node Val -> Int) -> (Node Val -> Maybe (Maybe Val)) -> [Node Val] -> IO (Maybe (Word64, Bool, Prepared))
prepare ifSafe mode0 depthOf scalar sinks0 = do
  frees <- newIORef []
  let release = readIORef frees >>= sequence_
  r <- try (go frees)
  case r of
    Left Refused -> Nothing <$ release
    Right (n, asAsked, recipe, blocks) ->
      let go' = do
            res <- try blocks `finally` release
            pure case res of
              Left Refused -> Nothing
              Right x -> Just x
       in pure (Just (n, asAsked, Prepared go' release recipe))
  where
    go frees = do
      -- a result that reads a root node packed (the reference's @compact@:
      -- a child slot under each slot that isn't a gap) reads the root
      -- node, leaving out its gaps: no child space
      unpacked <- forM sinks0 \sk -> case nodeOp sk of
        Write dst off x -> packedOf x <&> maybe (sk, False) (\l -> (Node (nodeId sk) (Write dst off l), True))
        Collect new x -> packedOf x <&> maybe (sk, False) (\l -> (Node (nodeId sk) (Collect new l), False))
        CollectBoxed x -> packedOf x <&> maybe (sk, False) (\l -> (Node (nodeId sk) (CollectBoxed l), False))
        _ -> pure (sk, False)
      let sinks = map fst unpacked
          packed = IS.fromList [key sk | (sk, True) <- unpacked]
          isPacked sk = IS.member (key sk) packed
      -- the nodes of the root space, each once, in topological order
      let roots = topo depthOf (concatMap (children . nodeOp) sinks)
      -- one root space, and the scalars it reads; at most one child space,
      -- below it, from one expand
      forM_ roots \nd -> do
        unless (depthOf nd `elem` [1, 2]) refuse
        case nodeOp nd of
          Spread s _ -> when (depthOf s /= 0) refuse
          _ -> pure ()
      let childExpands = [nd | nd@(Node _ (Expand _)) <- roots, depthOf nd == 2]
          nested = not (null childExpands)
      when (length childExpands > 1) refuse
      -- the space's length: every expand's, which must agree
      lens <- forM [s | Node _ (Expand s) <- roots, depthOf s == 0] \s -> case scalar s of
        Just (Just (Val u (UnboxedTypeTag _))) -> pure (Just (fromIntegral u :: Int))
        Just Nothing -> pure Nothing
        _ -> refuse
      (n, parentGap) <- case nub lens of
        [Just k] -> pure (k, False)
        [Nothing] -> pure (0, True)
        _ -> refuse
      -- like scratch, a lambda's is made when a pass first runs it: under
      -- a fused loop none does
      let encode l = unsafeInterleaveIO do
            e <- encodeLam l
            modifyIORef' frees (freeEncoded e :)
            pure e
          wb = if nested then nestedBlock else walkBlock
          -- (scratch of the root space is a root walk's block either way:
          -- a walk whose child space no pass visits goes in those)
          blk = max 1 (min walkBlock n)
          -- scratch is made when a pass first uses it: a walk compiles
          -- every node, and runs only those something reads
          scratch k = unsafeInterleaveIO (P.newUninit k blk)
          scratchC k = unsafeInterleaveIO (P.newUninit k childCap)
      dead <- P.new Bits blk
      ctx <- Ctx <$> newIORef 0 <*> newIORef 0 <*> unsafeInterleaveIO (P.newUninit Nats blk) <*> newIORef Nothing
      flds <- Fields <$> newIORef [] <*> newIORef (length roots) <*> newIORef IS.empty <*> pure frees
      -- each node lowered to its leaves, a word each: what everything
      -- after this sees
      let compileNode m (i, nd)
            | depthOf nd == 2 || isNestedReduce nd = do
                low@(Low _ ls) <-
                  compileNested flds depthOf scalar encode scratch scratchC ctx m i nd >>= \case
                    Just low -> pure low
                    Nothing -> compile flds scalar encode scratchC dead n m i nd
                -- a read at the parent's number plus the child index is a
                -- slice of the array under each parent, to the fused loop
                seg <- segSlice depthOf scalar m nd
                let leaf inf = inf {idesc = case (seg, ls) of (Just d, [_]) -> Just d; _ -> idesc inf, itarget = Nothing, iiota = False}
                pure (IM.insert (key nd) low {lowLeaves = map leaf ls} m)
            | otherwise = (\low -> IM.insert (key nd) low m) <$> compile flds scalar encode scratch dead n m i nd
          isNestedReduce nd = case nodeOp nd of
            Reduce _ _ x -> depthOf x == 2
            Fold _ _ x -> depthOf x == 2
            _ -> False
      lows <- foldM compileNode IM.empty (zip [0 ..] roots)
      let leavesOf nd = lowLeaves (lows IM.! key nd)
          -- a node's first leaf: its only one, when its values are words
          info = fmap (\low -> case lowLeaves low of l : _ -> l; [] -> error "Loop.Blocks: a node without leaves") lows
      let asAsked = (not ifSafe || all (all isafe . leavesOf) roots) && IS.null packed
          mode = if asAsked then mode0 else Staged
      noDeps <- readIORef (fNoDeps flds)
      -- only the passes whose values something reads: a read at an offset
      -- reads no index
      let deps nd | IS.member (key nd) noDeps = []
          deps nd = case nodeOp nd of
            Read _ _ | islice (info IM.! key nd) -> []
            Expand s | depthOf s == 0 -> []
            Spread _ t -> [t]
            Broadcast p t | depthOf p == 0 -> [t]
            op -> children op
          -- a write in place that is the only reader of a pass with no
          -- gaps has the pass write into the destination
          uses = IM.fromListWith (+) [(key c, 1 :: Int) | nd <- roots, c <- deps nd] `IM.union` IM.empty
          sinkUses = IM.fromListWith (+) [(key c, 1 :: Int) | sk <- sinks, c <- children (nodeOp sk)]
          retargeted sk = case (mode, nodeOp sk) of
            (Direct, Write _ _ c)
              | not (isPacked sk),
                inf <- info IM.! key c,
                isJust (itarget inf),
                not (igaps inf),
                IM.findWithDefault 0 (key c) uses == 0,
                IM.findWithDefault 0 (key c) sinkUses == 1 ->
                  True
            _ -> False
          sinkDeps sk = case nodeOp sk of
            Write _ _ c | retargeted sk -> deps c
            op -> children op
          needed = foldr need IS.empty (concatMap sinkDeps sinks)
          need nd seen
            | IS.member (key nd) seen = seen
            | otherwise = foldr need (IS.insert (key nd) seen) (deps nd)
          passes = [(iidx inf, depthOf nd == 2, ipass inf) | nd <- roots, IS.member (key nd) needed, inf <- leavesOf nd]
      nslots <- readIORef (fNext flds)
      vs <- newArray (max 1 nslots) (BV dead 0 Nothing)
      jit0 <- fusedAvailable
      -- a reduction of a node that only it reads, under the JIT: the
      -- loop does its whole rounds in registers ('ToRounds'), instead of
      -- storing the node's block for a second pass. By the reduction's
      -- node: the node reduced, the function, z and its tag, and the
      -- accumulators.
      roundsOf <-
        if not jit0 || nested || parentGap
          then pure IM.empty
          else fmap (IM.fromList . catMaybes) . forM sinks $ \sk -> case nodeOp sk of
            Reduce z f x
              | Just (zw, ztag) <- unboxed z,
                depthOf x /= 2,
                [xl] <- leavesOf x,
                IM.findWithDefault 0 (key x) sinkUses == 1 ->
                  lambda 2 f >>= \case
                    -- (a sum of an array as it is has its kernel)
                    Just l
                      | not (planBits (lamPlan l)),
                        piFusable (lamInfo l),
                        not (islice xl && isJust (lamSum2 l)) -> do
                          acc <- P.newPinnedUninit Nats 8
                          P.fill acc 0 8 zw
                          pure (Just (key sk, (key x, l, zw, ztag, acc, sk)))
                    _ -> pure Nothing
            _ -> pure Nothing
      let roundOf c = listToMaybe [r | r@(x, _, _, _, _, _) <- IM.elems roundsOf, x == key c]
      -- under the JIT, the passes as one loop, storing only what the
      -- results read (Unison.Runtime.Loop.Fuse)
      let targets = IS.fromList [key c | sk@(Node _ (Write _ _ c)) <- sinks, retargeted sk]
          fnodes = [nd | nd <- roots, IS.member (key nd) needed || IS.member (key nd) targets]
          -- the leaves a fused loop computes, in order, and their
          -- positions in it
          fleaves = concatMap leavesOf fnodes
          posOf = IM.fromList (zip (map iidx fleaves) [0 ..])
          pos slot = posOf IM.! slot
          descsOf = map ($ pos) <$> traverse idesc fleaves
          read' = nubOn key [c | sk <- sinks, not (retargeted sk), c <- children (nodeOp sk)]
          -- a read at an offset is a view of the array, which the results
          -- read as it is; a walk with nothing else to compute isn't fused
          -- (but for one a reduction in rounds reads: the loop loads it)
          views = [c | c <- read', islice (info IM.! key c), isNothing (roundOf c)]
          computed = filter (\c -> not (islice (info IM.! key c)) || isJust (roundOf c)) read'
          computes nd = case nodeOp nd of
            _ | length (leavesOf nd) > 1 -> True
            Map {} -> True
            ZipWith {} -> True
            OrElse {} -> True
            Somes {} -> True
            Filter {} -> True
            Read {} -> not (islice (info IM.! key nd)) || isJust (roundOf nd)
            Reduce {} -> True
            Fold {} -> True
            _ -> False
          jit = jit0
      childOuts <- newIORef (dead, [])
      -- a reduction of tuples at the root, under the JIT: the nested
      -- loop's reduction, with the root space the one segment of one
      -- parent
      rootTuple <- case sinks of
        [Node _ (Reduce z f x)]
          | jit,
            not nested,
            not parentGap,
            Just (Acc zsh zs zv) <- accOf f False (typedLow (lows IM.! key x)) z,
            zsh /= AWord,
            Just descs <- descsOf ->
              fmap (zv,zs,) <$> tupleReduceLoop n f zv zs descs (map (pos . iidx) (leavesOf x))
        _ -> pure Nothing
      twoLoops <- newIORef False
      across <- newIORef False
      -- results that are only copied out, block by block, can come in
      -- blocks of any length: as many parents as
      -- 'Unison.Runtime.Loop.Across.runAcross' has rows to take together
      let copied = nested && null views && IS.null packed && all (\sk -> case nodeOp sk of Write {} -> True; Collect {} -> True; _ -> False) sinks
          oblk = if copied then max 1 (min acrossBlock n) else blk
      fused <- case descsOf of
        Just descs
          | jit,
            any computes fnodes,
            isNothing rootTuple -> do
              -- what the results read: a block for each leaf
              scratchOut <- fmap concat . forM (filter ((/= 2) . depthOf) computed) $ \c ->
                forM (leavesOf c) \l -> do
                  v <- P.newPinnedUninit Nats oblk
                  -- (a reduction in rounds has z in its gaps already)
                  mm <- if igaps l && isNothing (roundOf c) then Just <$> P.newPinnedUninit Bits oblk else pure Nothing
                  pure (c, iidx l, v, mm)
              -- of the child space: every child slot under a call's parents,
              -- its gaps a word a slot (made a mask after the call)
              childOut <- fmap concat . forM (filter ((== 2) . depthOf) computed) $ \c ->
                forM (leavesOf c) \l -> do
                  v <- P.newPinnedUninit Nats childRoom
                  mm <-
                    if igaps l
                      then (\w b -> Just (w, b)) <$> P.newPinnedUninit Nats childRoom <*> P.newUninit Bits childRoom
                      else pure Nothing
                  pure (c, iidx l, v, mm)
              countCell <- P.newPinnedUninit Nats 1
              writeIORef childOuts (countCell, [(slot, v, mm) | (_, slot, v, mm) <- childOut])
              let exports =
                    [ case roundOf c of
                        Just (_, l, zw, _, acc, sk) -> ToRounds (pos slot) (lamInfo l) (capsOf sk l) (W zw (SZ (nodeId sk))) acc v
                        Nothing -> ToScratch (pos slot) v mm
                    | (c, slot, v, mm) <- scratchOut
                    ]
                      ++ [ToArray (pos (iidx (info IM.! key c))) dst (W off SWriteOff) | sk@(Node _ (Write dst off c)) <- sinks, retargeted sk]
                      ++ [ToChild (pos slot) v (fst <$> mm) | (_, slot, v, mm) <- childOut]
                      ++ [ToChildCount countCell | not (null childOut)]
              -- the loop over a block: the slots it did, or -1
              -- a child space: eight parents at once where that suits the
              -- run (what its first parents read lies together across
              -- them), else a parent at a time. While the first is being
              -- compiled the walk is in passes, so that no loop is kept for
              -- the shape before it is known which.
              let aParent = fmap (\f -> (runNested f, nestedParts f)) <$> fuseNested descs exports
              loop <-
                if nested
                  then
                    fuseAcross descs exports >>= \case
                      NotAcross -> aParent
                      AcrossPending -> pure Nothing
                      AcrossReady f -> do
                        writeIORef twoLoops True
                        -- (a fold is a chain a parent: eight parents' chains
                        -- at once are worth each parent reading slots of its
                        -- own, a load a parent)
                        let folds = or [True | DFoldLeaf {} <- descs]
                        suits <- if n >= 8 then (if folds then pure True else probeAcross f) else pure False
                        if suits
                          then do
                            writeIORef across True
                            -- (nothing kept per block: the blocks needn't be
                            -- multiples of 128)
                            r <- runAcross f (copied || null scratchOut && null childOut && null views && all retargeted sinks)
                            pure (Just (r, nestedParts f))
                          else aParent
                  else fmap (\f -> (\base m -> (\ok -> if ok then m else -1) <$> runFused f base m, fusedParts f)) <$> fuse descs exports
              pure ((\(r, parts) -> (r, scratchOut, parts)) <$> loop)
        _ -> pure Nothing
      consumers <- forM sinks \sk -> case fused of
        _
          | Just (zv, _, loop) <- rootTuple ->
              pure . Consumer (\_ _ _ -> pure ()) $
                loop >>= maybe refuse (\ws -> pure (RScalar (Just (boxAcc zv ws))))
        Just (_, outs, _)
          | Just (_, l, _, ztag, acc, _) <- IM.lookup (key sk) roundsOf,
            v : _ <- [v | (c, _, v, _) <- outs, Just (x, _, _, _, _, _) <- [roundOf c], x == key (case nodeOp sk of Reduce _ _ x' -> x'; _ -> sk)] -> do
              -- the loop did the whole rounds: the slots after them
              e <- encode l
              (finish, end) <- reduceEnds e acc
              pure (Consumer (\_ _ m -> roundsStep finish v m) ((\w -> RScalar (Just (Val (fromIntegral w) ztag))) <$> end))
        Just _ | retargeted sk -> do
          -- the loop writes the destination itself: its bounds, as
          -- 'consumer' checks them for the passes
          case nodeOp sk of
            Write dst off _ -> do
              k <- P.kind dst
              when (k == Bits) refuse
              size <- P.size dst
              let o = fromIntegral off :: Int
              unless (o >= 0 && o <= size && n <= size - o) refuse
            _ -> refuse
          pure (Consumer (\_ _ _ -> pure ()) (pure (RWrite (fromIntegral n) (pure ()))))
        _ -> consumer mode (retargeted sk) (isPacked sk) encode scratch n parentGap lows (\nd -> depthOf nd == 2) (readIORef (ctxT ctx)) sk
      -- the slots of the block it did: all, but for a fused loop over
      -- long segments, which stops at a multiple of 128
      let run' vs' base m = case fused of
            Nothing -> do
              forM_ passes \(i, child, p) -> do
                -- a pass of the child space runs over its slots under the block
                m' <- if child then readIORef (ctxT ctx) else pure m
                writeArray vs' i =<< p vs' base m'
              pure m
            Just (f, outs, _) -> do
              done <- f base m
              unless (done > 0 || m == 0) refuse
              forM_ outs \(_, slot, v, mm) -> writeArray vs' slot (BV v 0 mm)
              -- the child slots the call stored
              (cell, cos') <- readIORef childOuts
              unless (null cos') do
                t <- fromIntegral <$> P.readWord cell 0
                writeIORef (ctxT ctx) t
                forM_ cos' \(slot, v, mm) -> case mm of
                  Nothing -> writeArray vs' slot (BV v 0 Nothing)
                  Just (w, b) -> do
                    c_words_to_bits (arrOf b) 0 (arrOf w) 0 (arrOf w) 0 (i64 t)
                    writeArray vs' slot (BV v 0 (Just b))
              forM_ views \c -> let inf = info IM.! key c in writeArray vs' (iidx inf) =<< ipass inf vs' base done
              pure done
      -- a fused loop that only writes arrays in place keeps nothing per
      -- block, so its blocks are as long as a foreign call should be
      let inPlace = case fused of
            Just (_, [], _) -> null views && all retargeted sinks
            _ -> False
          flat = nested && isNothing fused && not (or [child | (_, child, _) <- passes])
      slices <- readIORef (fSlices flds)
      either' <- readIORef twoLoops
      across' <- readIORef across
      let stride
            | inPlace = inPlaceBlock
            | across', copied = acrossBlock
            | flat = walkBlock
            | otherwise = wb
      -- (the loops kept by shape store words: not for results of Booleans)
      let boolSink = any (\sk -> any (any ibits . leavesOf) (children (nodeOp sk))) sinks
      let lenIds = [nodeId s | Node _ (Expand s) <- roots, depthOf s == 0]
          recipe = case (fused, sinks) of
            (Just (_, outs, (fp, arrs, srcs)), [sk])
              | null views,
                IS.null packed,
                not boolSink ->
                  let rc direct = Just (Recipe nested fp arrs (map wSrc srcs) (map wVal srcs) direct [isJust mm | (_, _, _, mm) <- outs] lenIds [(i, wSrc w) | (i, w) <- slices] either' across')
                      -- (each a node of one leaf)
                      stores cs = map (\(c, _, _, _) -> key c) outs == map key cs && all ((== 1) . length . leavesOf) cs
                   in case nodeOp sk of
                        Write _ _ c
                          | null outs, inPlace -> rc True
                          | stores [c], mode == Staged, not (retargeted sk) -> rc False
                        Reduce _ _ x | stores [x], not parentGap -> rc False
                        Fold z _ x | stores [x], not parentGap, isJust (unboxed z) -> rc False
                        Collect _ x | stores [x] -> rc False
                        Scatter _ _ i x | stores [i, x] -> rc False
                        _ -> Nothing
            _ -> Nothing
      pure . (fromIntegral n,asAsked,recipe,) $ do
        -- a child space in passes (no fused loop): a block's child
        -- slots have to fit their scratch, so a block has as many
        -- parents as the block before says will half fill it, from 128
        -- (blocks are multiples of 128, for reduce's and scan's orders)
        let sized = nested && isNothing fused && not flat
            block s base
              | base >= n = pure ()
              | otherwise = do
                  let m = min s (n - base)
                  writeIORef (ctxM ctx) m
                  done <- run' vs base m
                  forM_ consumers \(Consumer step _) -> step vs base done
                  s' <-
                    if sized
                      then
                        readIORef (ctxT ctx) <&> \t ->
                          let fit = if t <= 0 then 2 * s else (done * (childCap `div` 2)) `div` t
                           in max 128 (min stride (min (2 * s) ((fit `div` 128) * 128)))
                      else pure s
                  block s' (base + done)
        -- (a reduction of tuples under the JIT is one loop, at the end)
        unless (isJust rootTuple) (block (if sized then min stride 128 else stride) 0)
        forM consumers \(Consumer _ fin) -> fin

key :: Node v -> Int
key = fromIntegral . nodeId

nubOn :: (a -> Int) -> [a] -> [a]
nubOn f = go IS.empty
  where
    go _ [] = []
    go seen (x : xs)
      | IS.member (f x) seen = go seen xs
      | otherwise = x : go (IS.insert (f x) seen) xs

-- | @c@, when the node holds @c + i@ at slot @i@ (the space's own index,
-- or that plus a number): a read at it is a slice of the array.
sliceOffset :: IM.IntMap Low -> Node Val -> IO (Maybe W)
sliceOffset lows x
  | iiota (leaf1 lows x) = pure (Just (W 0 (SConst 0)))
  | Map f y <- nodeOp x,
    IM.member (key y) lows,
    iiota (leaf1 lows y) =
      (>>= \l -> partsOf x l <$> lamAddConstParts l) <$> lambda 1 f
  | otherwise = pure Nothing

-- | A number that is a number of a lambda's code plus some of its
-- captured values (the lambda the node's function).
partsOf :: Node Val -> Lam -> (Word64, [Int]) -> W
partsOf nd l (c, js) = W (c + sum (map (lamCaps l !!) js)) (SSum (SConst c : [SCap (nodeId nd) j | j <- js]))

-- | A lambda's captured values, as numbers of the node's function.
capsOf :: Node Val -> Lam -> [W]
capsOf nd l = [W w (SCap (nodeId nd) j) | (j, w) <- zip [0 ..] (lamCaps l)]

-- | The nodes below the given ones that are in the root space (not the
-- scalars they read), each once, children first.
topo :: (Node Val -> Int) -> [Node Val] -> [Node Val]
topo depthOf = reverse . snd . foldl visit (IM.empty, [])
  where
    visit (seen, acc) nd
      | IM.member (key nd) seen = (seen, acc)
      | otherwise =
          let (seen', acc') = foldl visit (IM.insert (key nd) () seen, acc) (rootChildren (nodeOp nd))
           in (seen', nd : acc')
    rootChildren = \case
      Expand s | depthOf s == 0 -> []
      Spread _ t -> [t]
      Broadcast p t | depthOf p == 0 -> [t]
      op -> children op

-- | A leaf of a walk: one word a slot. A node of the graph whose values
-- are words is one; a node whose values are tuples is lowered ('Low') to
-- a leaf for each word in them, so that everything after (the passes, the
-- fused loops, the results) sees only words. Its pass, whether it can
-- have gaps, and the tag of its values when known (for collectBoxed).
data Info = Info
  { ipass :: Pass,
    igaps :: Bool,
    itag :: Maybe Closure,
    iiota :: Bool,
    isafe :: Bool,
    iidx :: Int,
    -- | the pass with its values written into the given array from the
    -- given offset, for a write that is its only reader
    itarget :: Maybe (MPrimArr -> Int -> Vals -> Int -> IO ()),
    -- | a read at an offset: a view of the array, reading no index
    islice :: Bool,
    -- | the leaf as a fused loop computes it, given the positions of
    -- leaves (by their 'iidx'; Unison.Runtime.Loop.Fuse)
    idesc :: Maybe ((Int -> Int) -> Desc),
    -- | its values are Booleans: a word each, 0 or 1
    ibits :: Bool
  }

-- | A leaf of words.
mkLeaf :: Pass -> Bool -> Maybe Closure -> Bool -> Bool -> Int -> Maybe (MPrimArr -> Int -> Vals -> Int -> IO ()) -> Bool -> Maybe ((Int -> Int) -> Desc) -> Info
mkLeaf p h t io s ix tg sl d = Info p h t io s ix tg sl d False

-- | A leaf whose block another leaf's pass leaves at its place (the pass
-- of a node's first leaf computes them all).
sibling :: Bool -> Maybe Closure -> Bool -> Int -> Maybe ((Int -> Int) -> Desc) -> Info
sibling gaps tag safe slot desc = mkLeaf (\vs _ _ -> readArray vs slot) gaps tag False safe slot Nothing False desc

-- | What a node of the graph is lowered to: the shape of its values, and
-- a leaf for each word of the shape, in order.
data Low = LowV
  { lowShape :: ArgShape,
    lowLeaves :: [Info],
    -- | the shape with its words' types, where the leaves' tags don't
    -- say them all (a sum's fields, whose types depend on the
    -- constructor)
    lowTyped :: Maybe VShape
  }

pattern Low :: ArgShape -> [Info] -> Low
pattern Low sh ls <- LowV sh ls _
  where
    Low sh ls = LowV sh ls Nothing

{-# COMPLETE Low #-}

-- | What a word of a leaf is, as its tag says.
leafTy :: Info -> Maybe WTy
leafTy i
  | ibits i = Just WBool
  | otherwise = case itag i of
      Just (UnboxedTypeTag t) -> case t of
        NatTag -> Just WNat
        IntTag -> Just WInt
        FloatTag -> Just WFloat
        CharTag -> Just WChar
        _ -> Nothing
      _ -> Nothing

-- | The tag of a word of a type.
tyTag :: WTy -> Maybe Closure
tyTag = \case
  WNat -> Just natTypeTag
  WInt -> Just intTypeTag
  WFloat -> Just floatTypeTag
  WChar -> Just charTypeTag
  WBool -> Nothing

-- | A node's values' shape with their words' types.
typedLow :: Low -> VShape
typedLow low = case lowTyped low of
  Just v -> v
  Nothing -> fst (go (lowShape low) (lowLeaves low))
  where
    go sh ls = case sh of
      AWord -> (VWord (leafTy =<< listToMaybe ls), drop 1 ls)
      ATuple cs ->
        let (vs, rest) = foldl (\(acc, l) c -> let (v, l') = go c l in (acc ++ [v], l')) ([], ls) cs
         in (VTuple vs, rest)
      ASum fs -> (VWord Nothing, drop (shapeWidth (ASum fs)) ls)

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


-- | A node of words.
one :: Info -> Low
one i = Low AWord [i]

-- | A node's first leaf (its only one, when its values are words).
leaf1 :: IM.IntMap Low -> Node Val -> Info
leaf1 lows nd = case lowLeaves (lows IM.! key nd) of
  l : _ -> l
  [] -> error "Loop.Blocks: a node without leaves"

kindTag :: Kind -> Maybe Closure
kindTag = \case
  Floats -> Just floatTypeTag
  Ints -> Just intTypeTag
  Nats -> Just natTypeTag
  Bits -> Nothing

-- | The word and tag of an unboxed value.
unboxed :: Val -> Maybe (Word64, Closure)
-- (a constructor of no fields can be unboxed too: its tag in the word)
unboxed (Val _ (UnboxedTypeTag (WitnessTag _))) = Nothing
unboxed v@(Val u (UnboxedTypeTag _)) = Just (fromIntegral u, getBoxedVal v)
unboxed _ = Nothing

compile ::
  Fields ->
  (Node Val -> Maybe (Maybe Val)) ->
  (Lam -> IO Encoded) ->
  (Kind -> IO MPrimArr) ->
  MPrimArr ->
  Int ->
  IM.IntMap Low ->
  Int ->
  Node Val ->
  IO Low
compile flds scalar encode scratch dead n lows idx nd0@(Node _ op) = case op of
  Expand _ -> one <$> iota
  Index _ -> one <$> iota
  -- a Bits array at the space's indices: each bit a word
  Read arr x | bitsArray arr -> do
    size <- P.size arr
    cw <- maybe refuse pure =<< sliceOffset lows x
    let c = fromIntegral (wVal cw) :: Int
    unless (n == 0 || (c >= 0 && c <= size && n <= size - c)) refuse
    out <- scratch Nats
    let pass _ base m = BV out 0 Nothing <$ c_bits_to_words (arrOf out) 0 (arrOf arr) (i64 (c + base)) (i64 m)
    -- (not safe: a write of Booleans is staged, never direct)
    pure (one (mkLeaf pass False Nothing False False idx Nothing False Nothing) {ibits = True})
  Read arr x -> do
    k <- P.kind arr
    when (k == Bits) refuse
    size <- P.size arr
    let xi = get x
        slice cw = do
          let c = fromIntegral (wVal cw) :: Int
          -- checked once: a loop's offsets into an array are all in bounds
          -- (an offset past 2^63 comes out negative)
          unless (n == 0 || (c >= 0 && c <= size && n <= size - c)) refuse
          modifyIORef' (fSlices flds) ((nodeId nd0, cw) :)
          pure (one (mkLeaf (\_ base _ -> pure (BV arr (c + base) Nothing)) False (kindTag k) False True idx Nothing True (Just \_ -> DSlice arr cw)))
    sliceOffset lows x >>= \case
      Just c -> slice c
      _ -> do
        out <- scratch Nats
        let pass vs _ m = do
              BV xa xo xm <- at vs x
              r <- c_gather (arrOf out) (arrOf arr) (fromIntegral size) (arrOf xa) (i64 xo) (maskOf xm) (i64 m)
              when (r >= 0) refuse
              pure (BV out 0 xm)
        pure (one (mkLeaf pass (igaps xi) (kindTag k) False False idx Nothing False (Just \pos -> DGather arr (W (fromIntegral size) (SSizeOf (nodeId nd0))) (pos (sl x)))))
  Map f x -> elementwise f [x]
  ZipWith f a b -> elementwise f [a, b]
  -- each word of the first where it holds a value, else the second's; a
  -- gap where both have one (every leaf of a node has the node's gaps)
  OrElse a b -> do
    let as = leaves a
        bs = leaves b
    unless (shape a == shape b && length as == length bs) refuse
    outs <- mapM (const (scratch Nats)) as
    mk <- scratch Bits
    slots <- newSlots flds idx (length as)
    let pass vs _ m = do
          xs <- mapM (readArray vs . iidx) as
          ys <- mapM (readArray vs . iidx) bs
          rs <- case (xs, ys) of
            (BV _ _ Nothing : _, _) -> pure xs
            (BV _ _ (Just am) : _, BV _ _ bm : _) -> do
              forM_ (zip3 outs xs ys) \(o, BV xa xo _, BV ya yo _) ->
                c_or_else (arrOf o) (arrOf xa) (i64 xo) (arrOf am) (arrOf ya) (i64 yo) (i64 m)
              mask <- case bm of
                Nothing -> pure Nothing
                Just bmk -> Just mk <$ c_mask_or (arrOf mk) (arrOf am) (arrOf bmk) (i64 m)
              pure [BV o 0 mask | o <- outs]
            _ -> refuse
          forM_ (zip (drop 1 slots) (drop 1 rs)) (uncurry (writeArray vs))
          case rs of
            r : _ -> pure r
            [] -> refuse
        gaps = igaps (get a) && igaps (get b)
    let typed = joinV (typedLow (lows IM.! key a)) (typedLow (lows IM.! key b))
    pure . (\(Low sh ls) -> LowV sh ls typed) . Low (shape a) $
      [ (if j == (0 :: Int) then mkLeaf pass gaps tag False safe slot Nothing False desc else sibling gaps tag safe slot desc) {ibits = ibits xl}
      | (j, (slot, xl, yl)) <- zip [0 ..] (zip3 slots as bs),
        let tag = itag xl <|> itag yl
            desc = Just \pos -> DOrElse (pos (iidx xl)) (pos (iidx yl))
            -- (a write of Booleans is staged, never direct)
            safe = not (ibits xl)
      ]
  -- an Optional's Some field, where its tag is Some: the field's leaves
  -- as they are, under a mask of the tag
  Somes x
    | VSum r cs <- typedLow (lows IM.! key x),
      r == TT.typeTag TT.someTag,
      Just [fv] <- lookup someC cs,
      tl : fls <- leaves x -> do
        let width = shapeWidth (eraseV fv)
            fields = take width fls
        unless (length fields == width) refuse
        mk <- scratch Bits
        slots <- newSlots flds idx width
        let pass vs _ m = do
              BV ta to tm <- readArray vs (iidx tl)
              c_tag_mask (arrOf mk) (arrOf ta) (i64 to) someC (maskOf tm) (i64 m)
              ins <- mapM (readArray vs . iidx) fields
              let bvs = [BV a o (Just mk) | BV a o _ <- ins]
              forM_ (zip (drop 1 slots) (drop 1 bvs)) (uncurry (writeArray vs))
              case bvs of
                bv : _ -> pure bv
                [] -> refuse
            tys = wordTys fv
            tagOf j = case drop j tys of
              Just t : _ -> tyTag t
              _ -> Nothing
        when (width == 0) refuse
        pure $
          LowV
            (eraseV fv)
            [ (if j == (0 :: Int) then mkLeaf pass True (tagOf j) False True slot Nothing False desc else sibling True (tagOf j) True slot desc) {ibits = ibits xl}
            | (j, (slot, xl)) <- zip [0 ..] (zip slots fields),
              let desc = Just \pos -> DTagged (pos (iidx tl)) someC (pos (iidx xl))
            ]
            (Just fv)
    where
      someC = TT.maskTags TT.someTag
  Filter p x -> do
    let xs = leaves x
        xf = map iidx xs
    l <- maybe refuse pure =<< (lambdaTypedR [typedLow (lows IM.! key x)] p <&> \case Just (_, [l]) -> Just l; _ -> Nothing)
    unless (planBits (lamPlan l)) refuse
    e <- encode l
    let ok = not (planChecked (lamPlan l))
    bits <- scratch Bits
    mk <- scratch Bits
    let maskOfBlock vs m = do
          ins <- mapM (readArray vs) xf
          run e [AVec a o | BV a o _ <- ins] bits 0 m
          let BV _ _ xm = head ins
          andMasks mk xm (Just bits) m
    slots <- newSlots flds idx (length xs)
    -- each leaf as it is, where the predicate (of all the leaves) holds:
    -- the first leaf's pass makes the mask
    let pass vs _ m = do
          mm <- maskOfBlock vs m
          ins <- mapM (readArray vs) xf
          let bvs = [BV a o mm | BV a o _ <- ins]
          forM_ (zip (drop 1 slots) (drop 1 bvs)) \(s', bv) -> writeArray vs s' bv
          pure (head bvs)
        desc xl = case xs of
          [_] -> Just \pos -> DFilter (lamInfo l) (capsOf nd0 l) (pos (iidx xl))
          _ -> Just \pos -> DFilterOf (lamInfo l) (capsOf nd0 l) (map pos xf) (pos (iidx xl))
    pure . (\(Low sh ls) -> LowV sh ls (lowTyped (lows IM.! key x))) . Low (shape x) $
      [ (if j == (0 :: Int) then mkLeaf pass True (itag xl) False ok slot Nothing False (desc xl) else sibling True (itag xl) ok slot (desc xl)) {ibits = ibits xl}
      | (j, (slot, xl)) <- zip [0 ..] (zip slots xs)
      ]
  Spread s t -> one <$> spread s t
  Broadcast s t -> one <$> spread s t
  -- values that are tuples of words: a leaf for each
  Scan z f x
    | Just (Acc zsh zs zv) <- accOf f True (typedLow (lows IM.! key x)) z,
      zsh /= AWord -> do
        let xf = map iidx (leaves x)
        unless (shape x == zsh) refuse
        tf <- tupleFun encode f zv
        jit <- fusedAvailable
        sl' <- if jit then scanTupleLoop (map lamPlan (tfLams tf)) (lamCaps (head (tfLams tf))) else pure Nothing
        outs <- mapM (const (scratch Nats)) zs
        sels <- mapM (const (scratch Nats)) zs
        slots <- newSlots flds idx (length zs)
        carry <- newIORef (map fst zs)
        let pass vs _ m = do
              bvs@(BV _ _ xm : _) <- mapM (readArray vs) xf
              -- z in the gaps
              srcs <- forM (zip3 bvs sels zs) \(BV a o _, sel, (zw, _)) -> selected sel zw (BV a o xm) m
              c <- readIORef carry
              writeIORef carry =<< scanTuple tf sl' c srcs [(o, 0) | o <- outs] m
              forM_ (drop 1 (zip slots outs)) \(s', o) -> writeArray vs s' (BV o 0 xm)
              pure (BV (head outs) 0 xm)
        pure (typedAs zv $ multi zsh pass (igaps (get x)) (tfOk tf) slots (map snd zs) (map (const Nothing) zs))
  Scan z f x -> do
    (zw, ztag) <- maybe refuse pure (unboxed z)
    (scanK, ok) <- case recognize f of
      Just (Fn name)
        | name == "Float.+", ztag `sameTag` floatTypeTag -> pure (\d o s so m c -> scanAddF64 d o s so m (castWord64ToDouble c), True)
        | name `elem` ["Nat.+", "Int.+"] -> pure (\d o s so m c -> scanAddU64 d o s so m c, True)
      -- any other function that plans: its own loop under the JIT, the
      -- plan a block of 8 at a time without
      _ -> do
        (e, safe, l) <- planned 2 f
        jit <- fusedAvailable
        sl <- if jit then scanLoop (lamPlan l) (lamCaps l) else pure Nothing
        let run' d o s so m c = do
              (done, _) <- withWord c \p -> case sl of
                Just loop -> runScanLoop loop p s so d o m
                Nothing -> (/= 0) <$> c_scan_plan (encProg e) (encScratch e) (encCaps e) (i64 (encNCaps e)) (arrOf d) (i64 o) (arrOf s) (i64 so) (i64 m) p
              unless done refuse
        pure (run', safe)
    out <- scratch Nats
    carry <- newIORef zw
    let into d o vs m = do
          BV xa xo xm <- at vs x
          c <- readIORef carry
          case xm of
            Nothing -> scanK d o xa xo m c
            Just mk -> do
              c_select (arrOf out) (arrOf xa) (i64 xo) (maskOf (Just mk)) zw (i64 m)
              scanK d o out 0 m c
          when (m > 0) $ writeIORef carry =<< P.readWord d (o + m - 1)
        pass vs _ m = do
          into out 0 vs m
          BV _ _ xm <- at vs x
          pure (BV out 0 xm)
    pure (one (mkLeaf pass (igaps (get x)) (Just ztag) False ok idx (Just into) False Nothing))
  -- the accumulator a tuple of words, however nested: a leaf for each
  ScanLeft z f x
    | Just (Acc zsh zs zv) <- accOf f False (typedLow (lows IM.! key x)) z,
      zsh /= AWord -> do
        let xf = map iidx (leaves x)
        (step, ok) <- tupleFolder False True encode f zv (typedLow (lows IM.! key x))
        outs <- mapM (const (scratch Nats)) zs
        slots <- newSlots flds idx (length zs)
        acc <- newIORef (map fst zs)
        let pass vs _ m = do
              bvs@(BV _ _ xm : _) <- mapM (readArray vs) xf
              c <- readIORef acc
              writeIORef acc =<< step c bvs m (Just outs)
              forM_ (drop 1 (zip slots outs)) \(s', o) -> writeArray vs s' (BV o 0 xm)
              pure (BV (head outs) 0 xm)
        pure (typedAs zv $ multi zsh pass (igaps (get x)) ok slots (map snd zs) (map (const Nothing) zs))
  ScanLeft z f x -> do
    (zw, ztag) <- maybe refuse pure (unboxed z)
    (e, ok, l) <- planned 2 f
    out <- scratch Nats
    acc <- newIORef zw
    fl <- fusedFold l 1
    pl <- wordStep encode False (isNothing fl) l
    let pass vs _ m = do
          BV xa xo xm <- at vs x
          c <- readIORef acc
          c' <- case (pl, fl) of
            (Just step, _) -> step c [BV xa xo xm] m (Just out)
            (_, Just loop) -> foldFused loop c [BV xa xo xm] m (Just out)
            _ -> fold e c xa xo xm m (Just out)
          writeIORef acc c'
          pure (BV out 0 xm)
    pure (one (mkLeaf pass (igaps (get x)) (Just ztag) False ok idx Nothing False Nothing))
  _ -> refuse
  where
    leaves nd = lowLeaves (lows IM.! key nd)
    shape nd = lowShape (lows IM.! key nd)
    get = leaf1 lows
    sl nd = iidx (get nd)
    at vs nd = readArray vs (sl nd)
    -- a function of the nodes' values, elementwise: a leaf for each word
    -- of its result, each a plan of all the arguments' leaves, or one of
    -- those leaves as it is
    elementwise f ins = do
      let inLeaves = concatMap leaves ins
          slotsIn = map iidx inLeaves
          firsts = map sl ins
          gaps = any (igaps . get) ins
      (rv, ls) <- maybe refuse pure =<< lambdaTypedR (map (typedLow . (lows IM.!) . key) ins) f
      let rsh = eraseV rv
          -- the tag of each word of the result, where its type is known
          rtag j = case drop j (wordTys rv) of
            Just t : _ -> tyTag t
            _ -> Nothing
      mk <- scratch Bits
      -- the gaps of every argument
      let mask vs m = case firsts of
            [a] -> readArray vs a <&> \(BV _ _ am) -> am
            [a, b] -> do
              BV _ _ am <- readArray vs a
              BV _ _ bm <- readArray vs b
              andMasks mk am bm m
            _ -> refuse
          args vs = mapM (readArray vs) slotsIn <&> \bvs -> [AVec a o | BV a o _ <- bvs]
          plan l = Just \pos -> DPlan (lamInfo l) (capsOf nd0 l) (map pos slotsIn)
      case ls of
        -- one word from words: the plan's loop, which a write that is
        -- its only reader has write the destination
        [l]
          | rsh == AWord,
            not (planBits (lamPlan l)),
            isNothing (lamPassthrough l) -> do
              e <- encode l
              out <- scratch Nats
              let into d o vs m = args vs >>= \as -> run e as d o m
                  pass vs _ m = into out 0 vs m >> (BV out 0 <$> mask vs m)
              pure (one (mkLeaf pass gaps (rtag 0) False (not (planChecked (lamPlan l))) idx (Just into) False (plan l)))
        -- a Boolean for each slot: the plan's bits, each as a word
        [l]
          | rsh == AWord,
            planBits (lamPlan l) -> do
              e <- encode l
              out <- scratch Nats
              bits <- scratch Bits
              let pass vs _ m = do
                    as <- args vs
                    run e as bits 0 m
                    c_bits_to_words (arrOf out) 0 (arrOf bits) 0 (i64 m)
                    BV out 0 <$> mask vs m
              -- (not safe: a write of Booleans is staged, never direct)
              pure (one (mkLeaf pass gaps Nothing False False idx Nothing False (plan l)) {ibits = True})
        _ -> do
          outs <- forM ls \l -> case lamPassthrough l of
            Just j -> pure (Left j, True)
            Nothing -> do
              when (planBits (lamPlan l)) refuse
              e <- encode l
              o <- scratch Nats
              pure (Right (e, o), not (planChecked (lamPlan l)))
          slots <- newSlots flds idx (length ls)
          -- the first leaf's pass computes them all
          let pass vs _ m = do
                bvsIn <- mapM (readArray vs) slotsIn
                mm <- mask vs m
                bvs <- forM (map fst outs) \case
                  Left j -> let BV a o _ = bvsIn !! j in pure (BV a o mm)
                  Right (e, o) -> BV o 0 mm <$ run e [AVec a ao | BV a ao _ <- bvsIn] o 0 m
                forM_ (zip (drop 1 slots) (drop 1 bvs)) \(s', bv) -> writeArray vs s' bv
                pure (head bvs)
              safe = all snd outs
              -- a leaf that is one of the arguments' keeps what that one
              -- is (its tag, that it is Booleans), under every argument's
              -- gaps
              leafOf j slot l = case lamPassthrough l of
                Just a ->
                  let src = inLeaves !! a
                      desc = Just \pos -> DAlias (pos (iidx src)) (map pos firsts)
                   in (if j == (0 :: Int) then mkLeaf pass gaps (itag src) False safe slot Nothing False desc else sibling gaps (itag src) safe slot desc) {ibits = ibits src}
                Nothing -> if j == 0 then mkLeaf pass gaps (rtag j) False safe slot Nothing False (plan l) else sibling gaps (rtag j) safe slot (plan l)
          pure (LowV rsh (zipWith3 leafOf [0 ..] slots ls) (Just rv))
    -- the leaves of a node whose first leaf's pass computes them all
    multi shape' pass gaps safe slots tags descs =
      Low shape' $
        [ if j == (0 :: Int) then mkLeaf pass gaps tag False safe slot Nothing False desc else sibling gaps tag safe slot desc
        | (j, (slot, (tag, desc))) <- zip [0 ..] (zip slots (zip tags descs))
        ]
    iota = do
      out <- scratch Nats
      pure (mkLeaf (\_ base m -> BV out 0 Nothing <$ c_iota (arrOf out) (i64 base) (i64 m)) False (Just natTypeTag) True True idx Nothing False (Just (const DIota)))
    planned k f = do
      l <- maybe refuse pure =<< lambda k f
      when (planBits (lamPlan l)) refuse
      e <- encode l
      pure (e, not (planChecked (lamPlan l)), l)
    spread s t = do
      let ti = get t
      case scalar s of
        Just Nothing ->
          pure (mkLeaf (\vs _ _ -> at vs t <&> \(BV ta to _) -> BV ta to (Just dead)) True Nothing False True idx Nothing False (Just \pos -> DSpread Nothing (pos (sl t))))
        Just (Just v) | Just (w, tag) <- unboxed v -> do
          out <- scratch Nats
          P.fill out 0 (max 1 (min walkBlock n)) w
          pure (mkLeaf (\vs _ _ -> at vs t <&> \(BV _ _ tm) -> BV out 0 tm) (igaps ti) (Just tag) False True idx Nothing False (Just \pos -> DSpread (Just (W w (SScalar (nodeId s)))) (pos (sl t))))
        _ -> refuse

-- | What compiling a walk's nodes keeps beside them.
data Fields = Fields
  { -- | the reads that are slices, with their offsets: each was checked
    -- to be inside its array
    fSlices :: IORef [(Word64, W)],
    -- | the next place for a leaf's block
    fNext :: IORef Int,
    -- | nodes computed without their inputs' blocks (a recognized
    -- convolve)
    fNoDeps :: IORef IS.IntSet,
    -- | what to give back when the walk ends
    fFrees :: IORef [IO ()]
  }

-- | Places for the leaves of a node of so many: its own, then new ones.
newSlots :: Fields -> Int -> Int -> IO [Int]
newSlots fs idx k = do
  when (k < 1) refuse
  rest <- forM [2 .. k] \_ -> atomicModifyIORef' (fNext fs) \i -> (i + 1, i)
  pure (idx : rest)

-- | The child space under the current block (L5): its number of slots,
-- the number of parents in the block, each parent's segment size (0 for a
-- parent gap), and the parents' gaps.
data Ctx = Ctx
  { ctxT :: IORef Int,
    ctxM :: IORef Int,
    ctxLens :: MPrimArr,
    ctxMask :: IORef (Maybe MPrimArr)
  }

-- | Parents per block of a walk with a child space, and the most child
-- slots under one block (more, and the walk refuses).
nestedBlock, childCap :: Int
nestedBlock = 1024
childCap = 65536

-- | The nodes a walk with a child space computes differently: the child
-- space's own nodes that look at segments, and the parents' reductions of
-- it. Nothing for the others, which 'compile' takes (elementwise on the
-- child slots).
compileNested ::
  Fields ->
  (Node Val -> Int) ->
  (Node Val -> Maybe (Maybe Val)) ->
  (Lam -> IO Encoded) ->
  (Kind -> IO MPrimArr) ->
  (Kind -> IO MPrimArr) ->
  Ctx ->
  IM.IntMap Low ->
  Int ->
  Node Val ->
  IO (Maybe Low)
compileNested flds depthOf scalar encode scratch scratchC ctx lows idx nd0@(Node _ op) = case op of
  -- the child space: a segment under each parent holding a length
  Expand x -> do
    out <- scratchC Nats
    let pass vs _ _ = do
          m <- readIORef (ctxM ctx)
          BV la lo lm <- at vs x
          c_select (arrOf (ctxLens ctx)) (arrOf la) (i64 lo) (maskOf lm) 0 (i64 m)
          t <- fromIntegral <$> c_seg_total (arrOf (ctxLens ctx)) (i64 m) (i64 childCap)
          when (t < 0) refuse
          _ <- c_seg_iota (arrOf out) (arrOf (ctxLens ctx)) (i64 m)
          writeIORef (ctxT ctx) t
          writeIORef (ctxMask ctx) lm
          pure (BV out 0 Nothing)
    -- (not safe: the block's segments may be more than its scratch holds)
    pure (Just (one ((info0 pass False (Just natTypeTag) False) {idesc = Just \pos -> DExpand (pos (sl x))})))
  Index _ -> do
    out <- scratchC Nats
    let pass _ _ _ = do
          m <- readIORef (ctxM ctx)
          _ <- c_seg_iota (arrOf out) (arrOf (ctxLens ctx)) (i64 m)
          pure (BV out 0 Nothing)
    pure (Just (one ((info0 pass False (Just natTypeTag) True) {idesc = Just (const DChildIota)})))
  -- each child slot gets its parent's value
  -- from the scalar space, as a spread
  Broadcast p c | not (IM.member (key p) lows) -> compileNested flds depthOf scalar encode scratch scratchC ctx lows idx (Node 0 (Spread p c))
  Broadcast p c -> do
    out <- scratchC Nats
    mk <- scratchC Bits
    let pass vs _ _ = do
          m <- readIORef (ctxM ctx)
          BV pa po pm <- at vs p
          BV _ _ cm <- at vs c
          c_seg_broadcast (arrOf out) (arrOf pa) (i64 po) (arrOf (ctxLens ctx)) (i64 m)
          mask <- case (pm, cm) of
            (Nothing, Nothing) -> pure Nothing
            _ -> Just mk <$ c_seg_mask (arrOf mk) (maskOf pm) (maskOf cm) (arrOf (ctxLens ctx)) (i64 m)
          pure (BV out 0 mask)
    pure (Just (one ((info0 pass (igaps (get p) || igaps (get c)) (itag (get p)) True) {idesc = if depthOf p == 1 then Just \pos -> DBroadcast (pos (sl p)) (pos (sl c)) else Nothing})))
  Spread s t -> case scalar s of
    Just Nothing -> do
      dead <- P.new Bits childCap
      pure (Just (one ((info0 (\vs _ _ -> at vs t <&> \(BV ta to _) -> BV ta to (Just dead)) True Nothing True) {idesc = Just \pos -> DSpread Nothing (pos (sl t))})))
    Just (Just v) | Just (w, tag) <- unboxed v -> do
      out <- scratchC Nats
      P.fill out 0 childCap w
      pure (Just (one ((info0 (\vs _ _ -> at vs t <&> \(BV _ _ tm) -> BV out 0 tm) (igaps (get t)) (Just tag) True) {idesc = Just \pos -> DSpread (Just (W w (SScalar (nodeId s)))) (pos (sl t))})))
    _ -> refuse
  -- within segments, running values that are tuples (or sums): the fused
  -- nested loop's; without it (or while it compiles), each segment scanned
  -- from z by the root's tuple scan, z in the gaps
  Scan z f x
    | Just (Acc zsh zs zv) <- accOf f True (typedLow (lows IM.! key x)) z,
      zsh /= AWord -> do
        let xf = map iidx (leaves x)
        unless (shape x == zsh) refuse
        tf <- tupleFun encode f zv
        slots <- newSlots flds idx (length zs)
        sels <- mapM (const (scratchC Nats)) zs
        outs <- mapM (const (scratchC Nats)) zs
        let descs =
              [ Just \pos -> DSegScan False (W zw SUnknown) (lamInfo l) (capsOf nd0 l) (length zs) g (map pos xf)
              | (g, (l, (zw, _))) <- zip [0 ..] (zip (tfLams tf) zs)
              ]
            pass vs _ t = do
              m <- readIORef (ctxM ctx)
              bvs <- mapM (readArray vs) xf
              let xm = case bvs of
                    BV _ _ mm : _ -> mm
                    [] -> Nothing
              srcs <- forM (zip3 bvs sels zs) \(BV a o _, sel, (zw, _)) -> selected sel zw (BV a o xm) t
              -- (every segment of the block in one call)
              ok <-
                withTFun tf \plans scs pass k caps ncaps ->
                  withArray (map fst zs) \zp ->
                    withArray (map (i64 . snd) srcs) \soffs -> do
                      P.ArrList ss <- P.arrList allLive (map fst srcs)
                      P.ArrList ds <- P.arrList allLive outs
                      c_seg_scan_tuple plans scs pass k caps ncaps zp ss soffs ds (arrOf (ctxLens ctx)) (i64 m)
              when (ok == 0) refuse
              forM_ (drop 1 (zip slots outs)) \(s', o) -> writeArray vs s' (BV o 0 xm)
              case outs of
                o : _ -> pure (BV o 0 xm)
                [] -> refuse
        pure (Just (typedAs zv $ childPassed zsh pass (igaps (get x)) (tfOk tf) slots (map snd zs) descs))
  ScanLeft z f x
    | Just (Acc zsh zs zv) <- accOf f False (typedLow (lows IM.! key x)) z,
      zsh /= AWord -> do
        let xf = map iidx (leaves x)
        ls <-
          lambdaTypedR [zv, typedLow (lows IM.! key x)] f >>= \case
            Just (rv, ls@(_ : _)) | eraseV rv == zsh, length ls == length zs, not (any (planBits . lamPlan) ls) -> pure ls
            _ -> refuse
        slots <- newSlots flds idx (length zs)
        es <- mapM encode ls
        outs <- mapM (const (scratchC Nats)) zs
        let descs =
              [ Just \pos -> DSegScan True (W zw SUnknown) (lamInfo l) (capsOf nd0 l) (length zs) g (map pos xf)
              | (g, (l, (zw, _))) <- zip [0 ..] (zip ls zs)
              ]
            k = length zs
            passes = [maybe (-1) fromIntegral (lamPassthrough l) | l <- ls] :: [Int64]
            -- without the fused loop (or while it compiles): each segment
            -- folded from z by plan runs, each slot's accumulator kept
            pass vs _ _ = do
              m <- readIORef (ctxM ctx)
              bvs <- mapM (readArray vs) xf
              let xm = case bvs of
                    BV _ _ mm : _ -> mm
                    [] -> Nothing
              e0 <- maybe refuse pure (listToMaybe es)
              ok <-
                withArray (map fst zs) \zp ->
                  withArray (map encProg es) \plans ->
                    withArray (map encScratch es) \scs ->
                      withArray passes \pp ->
                        withArray [i64 o | BV _ o _ <- bvs] \offs -> do
                          P.ArrList ss <- P.arrList allLive [a | BV a _ _ <- bvs]
                          P.ArrList os <- P.arrList allLive outs
                          c_seg_fold_tuple plans scs pp (i64 k) (encCaps e0) (i64 (encNCaps e0)) zp ss offs (i64 (length bvs)) (maskOf xm) (arrOf (ctxLens ctx)) (i64 m) os
              when (ok == 0) refuse
              forM_ (drop 1 (zip slots outs)) \(s', o) -> writeArray vs s' (BV o 0 xm)
              case outs of
                o : _ -> pure (BV o 0 xm)
                [] -> refuse
        pure (Just (typedAs zv $ childPassed zsh pass (igaps (get x)) (not (any (planChecked . lamPlan) ls)) slots (map snd zs) descs))
  Scan z f x -> do
    (zw, ztag) <- maybe refuse pure (unboxed z)
    f64 <- case recognize f of
      Just (Fn name)
        | name == "Float.+", ztag `sameTag` floatTypeTag -> pure 1
        | name `elem` ["Nat.+", "Int.+"] -> pure 0
      _ -> refuse
    out <- scratchC Nats
    let pass vs _ t = do
          m <- readIORef (ctxM ctx)
          BV xa xo xm <- at vs x
          c_select (arrOf out) (arrOf xa) (i64 xo) (maskOf xm) zw (i64 t)
          c_seg_scan_add f64 (arrOf out) (arrOf out) (arrOf (ctxLens ctx)) (i64 m) zw
          pure (BV out 0 xm)
    -- to the fused loop: the function's plan
    desc <- lambda 2 f <&> fmap \l pos -> DSegScan False (W zw (SZ (nodeId nd0))) (lamInfo l) (capsOf nd0 l) 1 0 [pos (sl x)]
    pure (Just (one ((info0 pass (igaps (get x)) (Just ztag) True) {idesc = desc})))
  ScanLeft z f x -> do
    (zw, ztag) <- maybe refuse pure (unboxed z)
    (e, ok, l) <- planned f
    out <- scratchC Nats
    parents <- scratch Nats
    let pass vs _ _ = do
          m <- readIORef (ctxM ctx)
          BV xa xo xm <- at vs x
          when (xo /= 0) refuse
          r <- c_seg_fold (encProg e) (encScratch e) (encCaps e) (i64 (encNCaps e)) (arrOf xa) (maskOf xm) (arrOf (ctxLens ctx)) (i64 m) zw (arrOf parents) 1 (arrOf out)
          when (r == 0) refuse
          pure (BV out 0 xm)
    pure (Just (one ((info0 pass (igaps (get x)) (Just ztag) ok) {idesc = Just \pos -> DSegScan True (W zw (SZ (nodeId nd0))) (lamInfo l) (capsOf nd0 l) 1 0 [pos (sl x)]})))
  -- each segment reduced into a tuple of words: a block for each
  Reduce z f x
    | Just (Acc zsh zs zv) <- accOf f True (typedLow (lows IM.! key x)) z,
      zsh /= AWord -> do
        let xf = map iidx (leaves x)
        unless (shape x == zsh) refuse
        tf <- tupleFun encode f zv
        outs <- mapM (const (scratch Nats)) zs
        slots <- newSlots flds idx (length zs)
        let descs =
              [ Just \pos -> DReduceLeaf (W zw SUnknown) (lamInfo l) (capsOf nd0 l) (length zs) g (map pos xf)
              | (g, (l, (zw, _))) <- zip [0 ..] (zip (tfLams tf) zs)
              ]
        -- without the JIT: a parent at a time
        let pass vs _ _ = do
              m <- readIORef (ctxM ctx)
              bvs <- mapM (readArray vs) xf
              -- (gaps within the segments are the generic path's here)
              when (any (\(BV _ _ mm) -> isJust mm) bvs) refuse
              let go i start
                    | i >= m = pure ()
                    | otherwise = do
                        len <- fromIntegral <$> P.readWord (ctxLens ctx) i
                        ws <- reduceTupleC tf (map fst zs) [(a, o + start) | BV a o _ <- bvs] len
                        forM_ (zip outs ws) \(o, w) -> P.writeWord o i w
                        go (i + 1) (start + len)
              go (0 :: Int) (0 :: Int)
              mask <- readIORef (ctxMask ctx)
              forM_ (drop 1 (zip slots outs)) \(s', o) -> writeArray vs s' (BV o 0 mask)
              pure (BV (head outs) 0 mask)
        pure (Just (typedAs zv $ multi zsh pass (tfOk tf) slots (map snd zs) descs))
  -- a window shorter than a vector: reduce's order is the lanes' tree
  -- of z, then the window's slots in order, which is a fold
  Reduce z f x
    | Just (zw, ztag) <- unboxed z,
      Nothing <- lows IM.!? key nd0 -> do
        short <-
          recognizeWindow (\nd -> IM.member (key nd) lows && iiota (leaf1 lows nd)) x <&> \case
            Just (kLen, _, _, _) -> kLen < 8
            Nothing -> False
        start <-
          if not short
            then pure Nothing
            else
              lambda 2 f >>= \case
                Just l
                  | null (lamCaps l),
                    not (planBits (lamPlan l)) -> do
                      e <- encodeLam l
                      acc <- P.new Nats 8
                      P.fill acc 0 8 zw
                      (_, end) <- reduceEnds e acc
                      w <- either (\Refused -> Nothing) Just <$> try end
                      w <$ freeEncoded e
                _ -> pure Nothing
        low <- maybe (pure Nothing) (\z' -> windowLow zw z' ztag f x) start
        maybe (segReduce z f x) (pure . Just) low
  Reduce z f x -> segReduce z f x
  -- each segment folded into a tuple of words, however nested: a block
  -- for each word
  Fold z f x
    | Just (Acc zsh zs zv) <- accOf f False (typedLow (lows IM.! key x)) z,
      zsh /= AWord -> do
        let xf = map iidx (leaves x)
        ls <-
          lambdaTypedR [zv, typedLow (lows IM.! key x)] f >>= \case
            Just (rv, ls) | eraseV rv == zsh, length ls == length zs -> pure ls
            _ -> refuse
        -- (a carried step's other operand is worked out for a whole block,
        -- not for each segment: see below)
        (step, ok) <- tupleFolder False False encode f zv (typedLow (lows IM.! key x))
        outs <- mapM (const (scratch Nats)) zs
        slots <- newSlots flds idx (length zs)
        let descs =
              [ Just \pos -> DFoldLeaf (W zw SUnknown) (lamInfo l) (capsOf nd0 l) (length zs) g (map pos xf)
              | (g, (l, (zw, _))) <- zip [0 ..] (zip ls zs)
              ]
        -- every word carried by one operation: each a serial loop over the
        -- segments
        serial <-
          foldLeaves False True (length zs) ls >>= \ps -> case sequence ps of
            Just cs
              | Just cars <- traverse (\case FSerial c -> Just c; _ -> Nothing) cs ->
                  Just <$> segSerial encode ctx [(car, zw, o) | (car, ((zw, _), o)) <- zip cars (zip zs outs)]
            _ -> pure Nothing
        -- else, without the JIT: a parent at a time
        let pass vs _ _ | Just run <- serial = do
              m <- readIORef (ctxM ctx)
              bvs <- mapM (readArray vs) xf
              run bvs m
              mask <- readIORef (ctxMask ctx)
              forM_ (drop 1 (zip slots outs)) \(s', o) -> writeArray vs s' (BV o 0 mask)
              pure (BV (head outs) 0 mask)
            pass vs _ _ = do
              m <- readIORef (ctxM ctx)
              bvs <- mapM (readArray vs) xf
              -- (gaps within the segments are the generic path's here)
              when (any (\(BV _ _ mm) -> isJust mm) bvs) refuse
              let go i start
                    | i >= m = pure ()
                    | otherwise = do
                        len <- fromIntegral <$> P.readWord (ctxLens ctx) i
                        acc <- step (map fst zs) [BV a (o + start) Nothing | BV a o _ <- bvs] len Nothing
                        forM_ (zip outs acc) \(o, w) -> P.writeWord o i w
                        go (i + 1) (start + len)
              go (0 :: Int) (0 :: Int)
              mask <- readIORef (ctxMask ctx)
              forM_ (drop 1 (zip slots outs)) \(s', o) -> writeArray vs s' (BV o 0 mask)
              pure (BV (head outs) 0 mask)
        pure (Just (typedAs zv $ multi zsh pass ok slots (map snd zs) descs))
  Fold z f x
    | Just (zw, ztag) <- unboxed z ->
        recognizeConvolve (\nd -> IM.member (key nd) lows && iiota (leaf1 lows nd)) x f >>= \case
          Just (lf, kern, kOff, kLen, xarr, xOff, xsize) -> do
            -- convolve: the taps as passes over the outputs (or its fused
            -- loop), with no child slots
            out <- scratch Nats
            modifyIORef' (fNoDeps flds) (IS.insert (key nd0))
            (conv, release) <- convolveRunner lf
            modifyIORef' (fFrees flds) (release :)
            let pass _ base m = do
                  -- the block's inputs in bounds, else the general walk
                  when (m > 0 && xOff + base + m - 1 + kLen > xsize) refuse
                  r <- conv zw out 0 kern kOff kLen xarr (xOff + base) m
                  when (r < m) refuse
                  pure (BV out 0 Nothing)
            pure (Just (one (info0 pass False (Just ztag) (not (planChecked (lamPlan lf))))))
          Nothing ->
            -- the same of a window alone (no taps): each output's fold in
            -- a register across its window
            windowLow zw zw ztag f x >>= maybe (Just . one <$> nestedFold zw ztag f x) (pure . Just)
  Fold {} -> refuse
  _ -> pure Nothing
  where
    -- each segment back into its parent's slot
    segReduce z f x = do
      (zw, ztag) <- maybe refuse pure (unboxed z)
      (e, ok, l) <- planned f
      sel <- scratchC Nats
      out <- scratch Nats
      let pass vs _ _ = do
            m <- readIORef (ctxM ctx)
            t <- readIORef (ctxT ctx)
            BV xa xo xm <- at vs x
            c_select (arrOf sel) (arrOf xa) (i64 xo) (maskOf xm) zw (i64 t)
            r <- c_seg_reduce (encProg e) (encScratch e) (encCaps e) (i64 (encNCaps e)) (arrOf sel) (arrOf (ctxLens ctx)) (i64 m) zw (arrOf out)
            when (r == 0) refuse
            BV out 0 <$> readIORef (ctxMask ctx)
      pure (Just (one ((info0 pass True (Just ztag) ok) {idesc = Just \pos -> DReduceLeaf (W zw (SZ (nodeId nd0))) (lamInfo l) (capsOf nd0 l) 1 0 [pos (sl x)]})))
    -- a fold by f from z' of each window of an array (x a window: see
    -- 'recognizeWindow'), by the convolve loop with taps it doesn't read
    windowLow (_ :: Word64) z' ztag f x =
      recognizeWindow (\nd -> IM.member (key nd) lows && iiota (leaf1 lows nd)) x >>= \case
        Nothing -> pure Nothing
        Just (kLen, xarr, xOff, xsize) ->
          lambda 2 f >>= \case
            Just l
              | null (lamCaps l),
                not (planBits (lamPlan l)) -> do
                  lf <- lamInsertArg 1 l
                  kern <- P.new Nats (max 1 kLen)
                  out <- scratch Nats
                  modifyIORef' (fNoDeps flds) (IS.insert (key nd0))
                  (conv, release) <- convolveRunner lf
                  modifyIORef' (fFrees flds) (release :)
                  let pass _ base m = do
                        when (m > 0 && xOff + base + m - 1 + kLen > xsize) refuse
                        r <- conv z' out 0 kern 0 kLen xarr (xOff + base) m
                        when (r < m) refuse
                        pure (BV out 0 Nothing)
                  pure (Just (one (info0 pass False (Just ztag) (not (planChecked (lamPlan lf))))))
            _ -> pure Nothing
    leaves nd = lowLeaves (lows IM.! key nd)
    shape nd = lowShape (lows IM.! key nd)
    get = leaf1 lows
    sl nd = iidx (get nd)
    at vs nd = readArray vs (sl nd)
    -- the leaves of a parent node whose first leaf's pass computes them
    -- all (a gap where the parent has no segment)
    multi shape' pass safe slots tags descs =
      Low shape' $
        [ if j == (0 :: Int) then (info0 pass True tag safe) {iidx = slot, idesc = desc} else sibling True tag safe slot desc
        | (j, (slot, (tag, desc))) <- zip [0 ..] (zip slots (zip tags descs))
        ]
    -- the leaves of a child node whose first leaf's pass computes them all
    childPassed shape' pass gaps safe slots tags descs =
      Low shape' $
        [ if j == (0 :: Int) then (info0 pass gaps tag safe) {iidx = slot, idesc = desc} else sibling gaps tag safe slot desc
        | (j, (slot, (tag, desc))) <- zip [0 ..] (zip slots (zip tags descs))
        ]
    nestedFold zw ztag f x = do
      let xf = map iidx (leaves x)
      l <- maybe refuse pure =<< (lambdaShaped [AWord, shape x] f <&> \case Just [l] -> Just l; _ -> Nothing)
      when (planBits (lamPlan l)) refuse
      e <- encode l
      let ok = not (planChecked (lamPlan l))
      out <- scratch Nats
      -- carried by one operation: a serial loop over the segments
      serial <-
        foldLeaves False True 1 [l] >>= \case
          [Just (FSerial car)] -> Just <$> segSerial encode ctx [(car, zw, out)]
          _ -> pure Nothing
      let pass vs _ _ | Just run <- serial = do
            m <- readIORef (ctxM ctx)
            bvs <- mapM (readArray vs) xf
            run bvs m
            BV out 0 <$> readIORef (ctxMask ctx)
          pass vs _ _ = do
            m <- readIORef (ctxM ctx)
            bvs <- mapM (readArray vs) xf
            when (any (\(BV _ o _) -> o /= 0) bvs) refuse
            r <- case bvs of
              [BV xa _ xm] ->
                c_seg_fold (encProg e) (encScratch e) (encCaps e) (i64 (encNCaps e)) (arrOf xa) (maskOf xm) (arrOf (ctxLens ctx)) (i64 m) zw (arrOf out) 0 (arrOf out)
              [BV a1 _ xm, BV a2 _ _] ->
                c_seg_fold_n (encProg e) (encScratch e) (encCaps e) (i64 (encNCaps e)) (arrOf a1) (arrOf a2) 2 (maskOf xm) (arrOf (ctxLens ctx)) (i64 m) zw (arrOf out) 0 (arrOf out)
              _ -> refuse
            when (r == 0) refuse
            BV out 0 <$> readIORef (ctxMask ctx)
      -- to a fused loop: of the elements' leaves
      pure (info0 pass True (Just ztag) ok) {idesc = Just \pos -> DFoldLeaf (W zw (SZ (nodeId nd0))) (lamInfo l) (capsOf nd0 l) 1 0 (map pos xf)}
    info0 pass gaps tag safe = mkLeaf pass gaps tag False safe idx Nothing False Nothing
    planned f = do
      l <- maybe refuse pure =<< lambda 2 f
      when (planBits (lamPlan l)) refuse
      e <- encode l
      pure (e, not (planChecked (lamPlan l)), l)

-- | A read of the child space at a number plus the child index, plus a
-- parent's value if it has one (a node of the root space without gaps,
-- or a scalar): what the fused loop reads as a slice of the array under
-- each parent, checked once a parent.
segSlice :: (Node Val -> Int) -> (Node Val -> Maybe (Maybe Val)) -> IM.IntMap Low -> Node Val -> IO (Maybe ((Int -> Int) -> Desc))
segSlice depthOf scalar lows nd = case nodeOp nd of
  Read arr x | depthOf nd == 2 -> do
    k <- P.kind arr
    size <- fromIntegral <$> P.size arr
    let slice c mp = Just \pos -> DSegSlice arr (W size (SSizeOf (nodeId nd))) c ((pos . iidx . leaf1 lows) <$> mp)
        iota j =
          depthOf j == 2 && case nodeOp j of
            Expand _ -> True
            Index _ -> True
            _ -> False
        -- a parent's value over the segments: the number, or the node
        parent p = case nodeOp p of
          Broadcast q _
            | depthOf q == 1, IM.member (key q) lows, not (igaps (leaf1 lows q)) -> Just (W 0 (SConst 0), Just q)
            | depthOf q == 0, Just (Just v) <- scalar q, Just (w, _) <- unboxed v -> Just (W w (SScalar (nodeId q)), Nothing)
          Spread q _ | Just (Just v) <- scalar q, Just (w, _) <- unboxed v -> Just (W w (SScalar (nodeId q)), Nothing)
          _ -> Nothing
    if k == Bits
      then pure Nothing
      else case nodeOp x of
        _ | iota x -> pure (slice (W 0 (SConst 0)) Nothing)
        Map f j | iota j -> lambda 1 f <&> (>>= \l -> lamAddConstParts l >>= \c -> slice (partsOf x l c) Nothing)
        ZipWith f a b
          | iota b, Just (w, mp) <- parent a -> sum2 f w mp slice
          | iota a, Just (w, mp) <- parent b -> sum2 f w mp slice
        _ -> pure Nothing
  _ -> pure Nothing
  where
    sum2 f (W w ws) mp slice =
      lambda 2 f <&> (>>= \l -> lamSum2Parts l >>= \c -> let W cv cs = partsOf x' l c in slice (W (cv + w) (SSum [cs, ws])) mp)
    x' = case nodeOp nd of
      Read _ x -> x
      _ -> nd

-- | The walk Loop.convolve builds, below a fold: the fold's plan (of
-- the accumulator, a tap and an input), the kernel and its offset and
-- length, and the input and its offset. Its arrays must be in bounds for
-- every output (else the general walk runs, and raises where it should).
-- @iota@ says whether a node holds its space's indices.
recognizeConvolve :: (Node Val -> Bool) -> Node Val -> Val -> IO (Maybe (Lam, MPrimArr, Int, Int, MPrimArr, Int, Int))
recognizeConvolve iota x f = case nodeOp x of
  ZipWith pf a b
    | Read kern ka <- nodeOp a,
      Map kf j <- nodeOp ka,
      Expand lnode <- nodeOp j,
      Map cf r2 <- nodeOp lnode,
      iota r2,
      Read xarr xb <- nodeOp b,
      ZipWith af p q <- nodeOp xb,
      Broadcast r j' <- nodeOp p,
      key j' == key j,
      key q == key j,
      iota r -> do
        pair <- lambdaShaped [AWord, AWord] pf
        lk <- lambda 1 kf
        lc <- lambda 1 cf
        la <- lambda 2 af
        lf <- lambdaShaped [AWord, AFields 2] f
        kk <- P.kind kern
        xk <- P.kind xarr
        ksize <- P.size kern
        xsize <- P.size xarr
        pure $ case (pair, lk >>= lamAddConst, lc >>= lamConst, la >>= lamSum2, lf) of
          (Just [l0, l1], Just kOff, Just kLen, Just xOff, Just [l])
            | lamPassthrough l0 == Just 0,
              lamPassthrough l1 == Just 1,
              null (lamCaps l),
              not (planBits (lamPlan l)),
              kk /= Bits,
              xk /= Bits,
              fromIntegral kOff + fromIntegral kLen <= ksize ->
                Just (l, kern, fromIntegral kOff, fromIntegral kLen, xarr, fromIntegral xOff, xsize)
          _ -> Nothing
  _ -> pure Nothing

-- | A window of an array under each parent: a read at the parent's index
-- plus the child's (plus a number), every segment the same length. The
-- length, the array, the offset and the array's size. @iota@ says
-- whether a node holds its space's indices.
recognizeWindow :: (Node Val -> Bool) -> Node Val -> IO (Maybe (Int, MPrimArr, Int, Int))
recognizeWindow iota x = case nodeOp x of
  Read xarr xb
    | ZipWith af p q <- nodeOp xb,
      Broadcast r j <- nodeOp p,
      key q == key j,
      Expand lnode <- nodeOp j,
      Map cf r2 <- nodeOp lnode,
      iota r2,
      iota r -> do
        lc <- lambda 1 cf
        la <- lambda 2 af
        xk <- P.kind xarr
        xsize <- P.size xarr
        pure $ case (lc >>= lamConst, la >>= lamSum2) of
          (Just kLen, Just xOff) | xk /= Bits, kLen < 4096 -> Just (fromIntegral kLen, xarr, fromIntegral xOff, xsize)
          _ -> Nothing
  _ -> pure Nothing

-- | The consumer of a result.
consumer :: Mode -> Bool -> Bool -> (Lam -> IO Encoded) -> (Kind -> IO MPrimArr) -> Int -> Bool -> IM.IntMap Low -> (Node Val -> Bool) -> IO Int -> Node Val -> IO Consumer
consumer mode retarget packed encode scratch n parentGap lows childOf childCount (Node _ op) = case op of
  -- Booleans (a word each in the walk) into a Bits array: staged, then
  -- packed where they aren't gaps
  Write dst off x | boolean x || bitsArray dst -> do
    unless (boolean x && bitsArray dst && not packed && not (childOf x)) refuse
    size <- P.size dst
    let o = fromIntegral off
    unless (o >= 0 && o <= size && n <= size - o) refuse
    stage <- P.newUninit Nats n
    smask <- if igaps (get x) then Just <$> P.new Bits n else pure Nothing
    let step vs base m = do
          BV xa xo xm <- at vs x
          copyWords stage base xa xo m
          forM_ smask \sm -> copyMask sm base xm m
    pure . Consumer step . pure . RWrite (fromIntegral n) $
      c_words_to_bits (arrOf dst) (i64 o) (arrOf stage) 0 (arrOf (fromMaybe stage smask)) (maybe 0 (const 1) smask) (i64 n)
  Collect _ x | boolean x -> do
    when (childOf x) refuse
    buf <- P.newUninit Nats n
    count <- newIORef 0
    let step vs _ m = do
          BV xa xo xm <- at vs x
          c <- readIORef count
          k <- case xm of
            Nothing -> m <$ copyWords buf c xa xo m
            Just mk -> compressWords buf c mk 0 xa xo m
          writeIORef count (c + k)
    pure . Consumer step $ RCollectBits buf <$> readIORef count
  -- (anything else of Booleans but a boxed collect is the generic path's)
  _ | not (isBoxed op), any boolean (children op) -> refuse
  -- the slots that aren't gaps, packed from the offset
  Write dst off x | packed -> do
    k <- P.kind dst
    when (k == Bits) refuse
    size <- P.size dst
    let o = fromIntegral off
    stage <- P.newUninit Nats n
    count <- newIORef 0
    let step vs _ m = do
          BV xa xo xm <- at vs x
          c <- readIORef count
          j <- case xm of
            Nothing -> m <$ copyWords stage c xa xo m
            Just mk -> compressWords stage c mk 0 xa xo m
          writeIORef count (c + j)
    pure . Consumer step $ do
      c <- readIORef count
      -- (past the end, the generic path writes what fits and raises)
      unless (o >= 0 && o <= size && c <= size - o) refuse
      pure (RWrite (fromIntegral c) (copyWords dst o stage 0 c))
  -- from the child space: every child slot in path order, a block's as
  -- many as its parents' segments hold, so the stage grows. A write past
  -- the destination's end is the generic path's, which writes what fits
  -- and raises.
  Write dst off x | childOf x -> do
    k <- P.kind dst
    when (k == Bits) refuse
    size <- P.size dst
    let o = fromIntegral off
    stage <- newGrow Nats (max 64 n)
    smask <- newGrow Bits (max 64 n)
    total <- newIORef 0
    -- whether any slot so far is a gap: the mask is kept from the first
    gappy <- newIORef False
    let step vs _ _ = do
          t <- childCount
          BV xa xo xm <- at vs x
          p' <- readIORef total
          sv <- room stage p' (p' + t)
          copyWords sv p' xa xo t
          had <- readIORef gappy
          when (had || isJust xm) do
            sm <- room smask p' (p' + t)
            -- every slot before the first mask is a value
            unless had do
              forM_ [0, childCap .. p' - 1] \q -> c_mask_put (arrOf sm) (i64 q) (maskOf Nothing) (i64 (min childCap (p' - q)))
              writeIORef gappy True
            c_mask_put (arrOf sm) (i64 p') (maskOf xm) (i64 t)
          writeIORef total (p' + t)
    pure . Consumer step $ do
      c <- readIORef total
      unless (o >= 0 && o <= size && c <= size - o) refuse
      sv <- room stage c c
      sm <- room smask c c
      had <- readIORef gappy
      pure . RWrite (fromIntegral c) $
        if had
          then c_masked_copy (arrOf dst) (i64 o) (arrOf sv) 0 (arrOf sm) (i64 c)
          else copyWords dst o sv 0 c
  Collect _ x | childOf x -> do
    buf <- newGrow Nats (max 64 n)
    count <- newIORef 0
    let step vs _ _ = do
          t <- childCount
          BV xa xo xm <- at vs x
          c <- readIORef count
          b <- room buf c (c + t)
          k <- case xm of
            Nothing -> t <$ copyWords b c xa xo t
            Just mk -> compressWords b c mk 0 xa xo t
          writeIORef count (c + k)
    pure . Consumer step $ do
      c <- readIORef count
      b <- room buf c c
      pure (RCollect b c)
  -- values that are tuples of words: staged whole, z in the gaps, then
  -- reduced by plan runs (under the JIT a loop does it: 'prepare')
  Reduce z f x
    | Just (Acc zsh zs zv) <- accOf f True (typedLow (lows IM.! key x)) z,
      zsh /= AWord -> do
        let xf = map iidx (leaves x)
            sx = shape x
        unless (sx == zsh) refuse
        tf <- tupleFun encode f zv
        stages <- mapM (const (P.newUninit Nats n)) zs
        sel <- scratch Nats
        let step vs base m = do
              bvs@(BV _ _ xm : _) <- mapM (readArray vs) xf
              forM_ (zip3 bvs stages zs) \(BV a o _, st, (zw, _)) -> do
                (a', o') <- selected sel zw (BV a o xm) m
                copyWords st base a' o' m
        pure . Consumer step $
          if parentGap
            then pure (RScalar Nothing)
            else (\ws -> RScalar (Just (boxAcc zv ws))) <$> reduceTupleC tf (map fst zs) [(st, 0) | st <- stages] n
  Reduce z f x -> do
    (zw, ztag) <- maybe refuse pure (unboxed z)
    e <- planned f
    sel <- scratch Nats
    (stepB, finish) <- reduceBlocks e zw sel
    let step vs _ m = at vs x >>= \xv -> stepB xv m
    pure . Consumer step $
      if parentGap
        then pure (RScalar Nothing)
        else (\w -> RScalar (Just (Val (fromIntegral w) ztag))) <$> finish
  -- the accumulator a tuple of words, however nested
  Fold z f x
    | Just (Acc zsh zs zv) <- accOf f False (typedLow (lows IM.! key x)) z,
      zsh /= AWord -> do
        let xf = map iidx (leaves x)
        (stepT, _) <- tupleFolder True True encode f zv (typedLow (lows IM.! key x))
        acc <- newIORef (map fst zs)
        let step vs _ m = do
              bvs <- mapM (readArray vs) xf
              c <- readIORef acc
              writeIORef acc =<< stepT c bvs m Nothing
        pure . Consumer step $
          if parentGap
            then pure (RScalar Nothing)
            else (\ws -> RScalar (Just (boxAcc zv ws))) <$> readIORef acc
  Fold z f x -> do
    (zw, ztag) <- maybe refuse pure (unboxed z)
    let xf = map iidx (leaves x)
        sx = shape x
    (e, l) <- plannedShaped [AWord, sx] f
    acc <- newIORef zw
    fl <- fusedFold l (length xf)
    pl <- wordStep encode True (isNothing fl) l
    let step vs _ m = do
          bvs <- mapM (readArray vs) xf
          foldBlock e fl pl acc bvs m
    pure . Consumer step $
      if parentGap
        then pure (RScalar Nothing)
        else (\w -> RScalar (Just (Val (fromIntegral w) ztag))) <$> readIORef acc
  Write dst off x -> do
    k <- P.kind dst
    when (k == Bits) refuse
    size <- P.size dst
    let o = fromIntegral off
    -- (an offset past 2^63 comes out negative)
    unless (o >= 0 && o <= size && n <= size - o) refuse
    case mode of
      Direct
        | retarget,
          Just into <- itarget (get x) ->
            pure (Consumer (\vs base m -> into dst (o + base) vs m) (pure (RWrite (fromIntegral n) (pure ()))))
      Direct -> do
        let step vs base m = do
              BV xa xo xm <- at vs x
              case xm of
                Nothing -> copyWords dst (o + base) xa xo m
                Just mk -> c_masked_copy (arrOf dst) (i64 (o + base)) (arrOf xa) (i64 xo) (arrOf mk) (i64 m)
        pure (Consumer step (pure (RWrite (fromIntegral n) (pure ()))))
      Staged -> do
        -- not cleared: every block's step fills its slots
        stage <- P.newUninit Nats n
        smask <- if igaps (get x) then Just <$> P.new Bits n else pure Nothing
        let step vs base m = do
              BV xa xo xm <- at vs x
              copyWords stage base xa xo m
              forM_ smask \sm -> copyMask sm base xm m
        pure . Consumer step . pure . RWrite (fromIntegral n) $ case smask of
          Nothing -> copyWords dst o stage 0 n
          Just sm -> c_masked_copy (arrOf dst) (i64 o) (arrOf stage) 0 (maskOf (Just sm)) (i64 n)
  Collect _ x -> do
    -- not cleared: only the slots the steps fill are read
    buf <- P.newUninit Nats n
    count <- newIORef 0
    let step vs _ m = do
          BV xa xo xm <- at vs x
          c <- readIORef count
          k <- case xm of
            Nothing -> m <$ copyWords buf c xa xo m
            Just mk -> compressWords buf c mk 0 xa xo m
          writeIORef count (c + k)
    pure . Consumer step $ RCollect buf <$> readIORef count
  -- the live pairs of index and value, packed and their indices checked
  -- block by block, then the builtin scatterWith's kernel over them all,
  -- with the run's other writes: values at one index combine in order
  Scatter f dst ix xs -> do
    (stepS, end) <- scatterBlocks f dst n (scratch Bits)
    let step vs _ m = do
          iv <- at vs ix
          xv <- at vs xs
          stepS iv xv m
    pure (Consumer step (pure (RWrite 0 end)))
  CollectBoxed x -> do
    -- a value is built from its words, by the types its shape gives
    -- them (a sum's constructor by its tag)
    let vx = typedLow (lows IM.! key x)
        xf = map iidx (leaves x)
    unless (boxable vx) refuse
    out <- newIORef []
    let step vs _ m0 = do
          m <- if childOf x then childCount else pure m0
          bvs <- mapM (readArray vs) xf
          let xm = case bvs of
                BV _ _ mk : _ -> mk
                [] -> Nothing
          forM_ [0 .. m - 1] \i -> do
            ok <- case xm of
              Nothing -> pure True
              Just mk -> P.readBit mk i
            when ok do
              ws <- forM bvs \(BV xa xo _) -> P.readWord xa (xo + i)
              case boxV vx ws of
                Just (v, _) -> modifyIORef' out (v :)
                Nothing -> error "Loop.Blocks: a value whose words don't build it"
    pure . Consumer step $ RBoxed . reverse <$> readIORef out
  _ -> refuse
  where
    leaves nd = lowLeaves (lows IM.! key nd)
    shape nd = lowShape (lows IM.! key nd)
    get = leaf1 lows
    at vs nd = readArray vs (iidx (get nd))
    -- a node of Booleans
    boolean nd = any ibits (leaves nd)
    -- (a fold or reduce of Booleans: its function takes them as words of
    -- 0 or 1, which the plans know for Booleans by their matches)
    isBoxed = \case
      CollectBoxed _ -> True
      Fold {} -> True
      Reduce {} -> True
      _ -> False
    planned f = do
      l <- maybe refuse pure =<< lambda 2 f
      when (planBits (lamPlan l)) refuse
      encode l
    plannedShaped shapes f = do
      l <- maybe refuse pure =<< (lambdaShaped shapes f <&> \case Just [l] -> Just l; _ -> Nothing)
      when (planBits (lamPlan l)) refuse
      (,l) <$> encode l

-- | A reduction over a walk's blocks, in reduce's order, from z: a step
-- for each block's values (every block but the last a multiple of 128
-- slots), then the result. With scratch a block long, for the gaps.
reduceBlocks :: Encoded -> Word64 -> MPrimArr -> IO (BV -> Int -> IO (), IO Word64)
reduceBlocks e zw sel = do
  acc <- P.new Nats 8
  P.fill acc 0 8 zw
  (finish, end) <- reduceEnds e acc
  let step xv m = do
        (a, o) <- selected sel zw xv m
        let full = (m `div` 128) * 128
        ok <- c_reduce_rounds (encProg e) (encScratch e) (encCaps e) (i64 (encNCaps e)) (arrOf acc) (arrOf a) (i64 o) (i64 full)
        when (ok == 0) refuse
        -- only the last block has a part round: the end of the space
        when (full < m) $ finish a (o + full) (m - full)
  pure (step, end)

-- | The end of a reduction whose whole rounds are in the eight
-- accumulators: what takes the slots after the last whole round (an
-- array from an offset, so many; z already in the gaps), and the
-- result.
reduceEnds :: Encoded -> MPrimArr -> IO (MPrimArr -> Int -> Int -> IO (), IO Word64)
reduceEnds e acc = do
  result <- newIORef Nothing
  let finish a o k = do
        (ok, w) <- withWord 0 \p -> c_reduce_finish (encProg e) (encScratch e) (encCaps e) (i64 (encNCaps e)) (arrOf acc) (arrOf a) (i64 o) (i64 k) p
        when (ok == 0) refuse
        writeIORef result (Just w)
      end =
        readIORef result >>= \case
          Just w -> pure w
          -- the space ended with a full round
          Nothing -> finish acc 0 0 >> (maybe refuse pure =<< readIORef result)
  pure (finish, end)

-- | A block of a reduction that a fused loop does in rounds
-- ('Fuse.ToRounds'): the slots after the block's last whole round, which
-- the loop stored at their slots (only the space's last block has any).
roundsStep :: (MPrimArr -> Int -> Int -> IO ()) -> MPrimArr -> Int -> IO ()
roundsStep finish v m =
  let full = (m `div` 128) * 128
   in when (full < m) (finish v full (m - full))

-- | The same for a loop kept by shape: the accumulators (a pinned array
-- of 8, which this fills with z) and the function give the step for a
-- block (the loop's scratch and the block's length; False if it
-- refuses), the result, and what gives back the plan's scratch.
reduceRoundsOver :: Val -> Word64 -> MPrimArr -> IO (Maybe (MPrimArr -> Int -> IO Bool, IO (Maybe Word64), IO ()))
reduceRoundsOver f zw acc =
  lambda 2 f >>= \case
    Just l | not (planBits (lamPlan l)) -> do
      e <- encodeLam l
      P.fill acc 0 8 zw
      (finish, end) <- reduceEnds e acc
      pure
        ( Just
            ( \v m -> either (\Refused -> False) (const True) <$> try (roundsStep finish v m),
              either (\Refused -> Nothing) Just <$> try end,
              freeEncoded e
            )
        )
    _ -> pure Nothing

-- | A fold's step over a block: the accumulator on.
foldBlock :: Encoded -> Maybe FoldLoop -> Maybe LeafStep -> IORef Word64 -> [BV] -> Int -> IO ()
foldBlock e fl pl acc bvs m = do
  c <- readIORef acc
  writeIORef acc =<< case (pl, fl) of
    -- a count, a wrapping sum or a carried step: no plan run per element
    (Just step, _) -> step c bvs m Nothing
    (_, Just loop) -> foldFused loop c bvs m Nothing
    _ -> foldFields e c bvs m

-- | A fold by the function from z over blocks of words, for a loop kept
-- by shape ("Unison.Runtime.Loop.Shape"): a step for a block's values and
-- mask (False if it refuses), the result, and what gives back its
-- scratch. Nothing if the function doesn't plan.
foldOver :: Val -> Word64 -> IO (Maybe (MPrimArr -> Maybe MPrimArr -> Int -> IO Bool, IO Word64, IO ()))
foldOver f zw =
  lambdaShaped [AWord, AWord] f >>= \case
    Just [l] | not (planBits (lamPlan l)) -> do
      e <- encodeLam l
      fl <- fusedFold l 1
      acc <- newIORef zw
      made <- newIORef []
      pl <- wordStep (\l' -> encodeLam l' >>= \e' -> e' <$ modifyIORef made (e' :)) True (isNothing fl) l
      let step v mk m = either (\Refused -> False) (const True) <$> try (foldBlock e fl pl acc [BV v 0 mk] m)
      pure (Just (step, readIORef acc, freeEncoded e >> (mapM_ freeEncoded =<< readIORef made)))
    _ -> pure Nothing

-- | A scatter into dst by the function, of at most n pairs, for a loop
-- kept by shape: a step for a block's indices and values with their masks
-- (False if it refuses: an index outside), and the write of them all.
-- Nothing if the function has no kernel for the destination's kind.
scatterOver :: Val -> MPrimArr -> Int -> Int -> IO (Maybe ((MPrimArr, Maybe MPrimArr) -> (MPrimArr, Maybe MPrimArr) -> Int -> IO Bool, IO ()))
scatterOver f dst n blk =
  try (scatterBlocks f dst n (unsafeInterleaveIO (P.newUninit Bits blk))) <&> \case
    Left Refused -> Nothing
    Right (step, end) ->
      Just (\(ia, im) (va, vm) m -> either (\Refused -> False) (const True) <$> try (step (BV ia 0 im) (BV va 0 vm) m), end)

-- | A scatter's blocks: the live pairs of index and value packed, their
-- indices checked, then the builtin scatterWith's kernel over them all.
-- Refuses a function without a kernel for the destination's kind.
scatterBlocks :: Val -> MPrimArr -> Int -> IO MPrimArr -> IO (BV -> BV -> Int -> IO (), IO ())
scatterBlocks f dst n scratchBits = do
  dk <- P.kind dst
  when (dk == Bits) refuse
  size <- P.size dst
  -- whether there is a kernel for the function on this kind: asked with
  -- no elements
  none <- P.new dk 0
  noIx <- P.new Nats 0
  let kernel src idx k =
        kernelScatterWith f dst 0 src 0 idx 0 k >>= \case
          True -> pure True
          False -> lambdaScatterWith f dst 0 src 0 idx 0 k
  ready <- kernel none noIx 0
  unless ready refuse
  si <- P.newUninit Nats n
  sv <- P.newUninit dk n
  mk <- scratchBits
  count <- newIORef 0
  let step (BV ia io im) (BV va vo vm) m = do
        c <- readIORef count
        k <-
          andMasks mk im vm m >>= \case
            Nothing -> m <$ (copyWords si c ia io m >> copyWords sv c va vo m)
            Just b -> compressWords si c b 0 ia io m >>= \k -> k <$ compressWords sv c b 0 va vo m
        inside <- Ops.runCheck (Ops.indicesBelow "Loop.Sink.scatterWith" si (fromIntegral c) (fromIntegral k) (fromIntegral size))
        either (const refuse) pure inside
        writeIORef count (c + k)
  pure (step, readIORef count >>= \c -> () <$ kernel sv si c)

-- | A reduction by the function from z over blocks of at most so many
-- slots, for a loop kept by shape ("Unison.Runtime.Loop.Shape"): a step
-- for a block's values and mask (False if it refuses), the result, and
-- what gives back its scratch. Nothing if the function doesn't plan.
reduceOver :: Val -> Word64 -> Int -> IO (Maybe (MPrimArr -> Maybe MPrimArr -> Int -> IO Bool, IO (Maybe Word64), IO ()))
reduceOver f zw blk =
  lambda 2 f >>= \case
    Just l | not (planBits (lamPlan l)) -> do
      e <- encodeLam l
      sel <- unsafeInterleaveIO (P.newUninit Nats blk)
      (step, end) <- reduceBlocks e zw sel
      let ok act = either (\Refused -> Nothing) Just <$> try act
      pure (Just (\v mk m -> maybe False (const True) <$> ok (step (BV v 0 mk) m), ok end, freeEncoded e))
    _ -> pure Nothing

-- | @l@, when the node is @l@ packed: @broadcast l (expand (map (_ -> 1)
-- l))@, a child slot under each slot of @l@ that isn't a gap.
packedOf :: Node Val -> IO (Maybe (Node Val))
packedOf nd = case nodeOp nd of
  Broadcast l (Node _ (Expand (Node _ (Map one l'))))
    | nodeId l == nodeId l' ->
        lambda 1 one <&> \case
          Just k | lamConst k == Just 1 -> Just l
          _ -> Nothing
  _ -> pure Nothing

-- | A node's values as the accumulator's typed shape says.
typedAs :: VShape -> Low -> Low
typedAs v low = low {lowTyped = Just v}

-- | An accumulator's value from its words.
boxAcc :: VShape -> [Word64] -> Val
boxAcc v ws = maybe (error "Loop.Blocks: an accumulator whose words don't build it") fst (boxV v ws)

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

-- | A fold whose accumulator is a tuple of words, of the given shape
-- (L6), over elements of a shape, by a function planned as a plan for
-- each word of the accumulator, each of the captured values, the
-- accumulator's words and the element's: the step over a block from an
-- accumulator (the elements' blocks, a word each), giving the next (with
-- outs, scanLeft: each slot's accumulator, a word to an array), and
-- whether no step is checked. Refuses a function that doesn't plan so,
-- one whose result isn't the accumulator's shape, and more words than a
-- plan takes.
-- The words that 'foldLeaves' finds aren't in that joint step: with peel
-- (a fold, which keeps only the last accumulator) counts come from the
-- number of live slots and sums from a sum of the block; and without the
-- JIT a word that is carried by one operation has its other operand
-- worked out for the block as a map is, then a loop of its own.
tupleFolder :: Bool -> Bool -> (Lam -> IO Encoded) -> Val -> VShape -> VShape -> IO ([Word64] -> [BV] -> Int -> Maybe [MPrimArr] -> IO [Word64], Bool)
tupleFolder peel serial encode f zv xv =
  lambdaTypedR [zv, xv] f >>= \case
    Just (rv, ls@(l0 : _))
      | eraseV rv == zsh,
        length ls == k,
        not (any (planBits . lamPlan) ls) -> do
          es <- mapM encode ls
          jit <- fusedAvailable
          -- (under the JIT the words left are one fused loop)
          peels <- mapM (leafStep encode k) =<< foldLeaves peel (serial && not jit) k ls
          let nc = length (lamCaps l0)
              -- a peeled word is passed through by the joint step
              joint = [maybe (lamPlan l) (const (passPlan (nc + j))) pl | (j, l, pl) <- zip3 [0 ..] ls peels]
              passes = [maybe (maybe (-1) fromIntegral (lamPassthrough l)) (const j) pl | (j, l, pl) <- zip3 [0 ..] ls peels] :: [Int64]
          fl <- if jit && not (all isJust peels) then tupleLoop joint (lamCaps l0) nx else pure Nothing
          let step acc bvs m outs
                | all isJust peels = peelBlock peels acc bvs m outs
                | any isJust peels = stepJ acc bvs m outs >>= \acc' -> peelBlock peels acc' bvs m outs
                | otherwise = stepJ acc bvs m outs
              stepJ acc bvs m outs =
                allocaArray k \p -> do
                  pokeArray p acc
                  let srcs = [(a, o) | BV a o _ <- bvs]
                      mask = case bvs of
                        BV _ _ mm : _ -> mm
                        [] -> Nothing
                  ok <- case fl of
                    Just loop -> runTupleLoop loop p srcs mask m outs
                    Nothing ->
                      withArray (map encProg es) \plans ->
                        withArray (map encScratch es) \scs ->
                          withArray passes \pass ->
                            withArray (map (i64 . snd) srcs) \offs -> do
                              P.ArrList ss <- P.arrList allLive (map fst srcs)
                              P.ArrList os <- P.arrList allLive (fromMaybe [] outs)
                              (/= 0) <$> c_fold_tuple plans scs pass (i64 k) (encCaps (head es)) (i64 (encNCaps (head es))) p ss offs (i64 nx) (maskOf mask) (i64 m) (maybe 0 (const 1) outs) os
                  unless ok refuse
                  peekArray k p
          pure (step, not (any (planChecked . lamPlan) ls))
    _ -> refuse
  where
    zsh = eraseV zv
    k = shapeWidth zsh
    nx = shapeWidth (eraseV xv)

-- | A word's step over a block ('foldLeaves'), from its value to its
-- next: the block's elements (a word each) and length, and with an out
-- each slot's value (scanLeft).
type LeafStep = Word64 -> [BV] -> Int -> Maybe MPrimArr -> IO Word64

leafStep :: (Lam -> IO Encoded) -> Int -> Maybe FoldLeaf -> IO (Maybe LeafStep)
leafStep encode k = \case
  Nothing -> pure Nothing
  Just (FCount 0) -> pure (Just \a _ _ _ -> pure a)
  Just (FCount c) -> pure . Just $ \a bvs m _ ->
    let mask = maskIn bvs
     in (\n -> a + c * fromIntegral n) <$> c_live_count (maskOf mask) (has mask) (i64 m)
  Just (FSum e) -> pure . Just $ \a bvs m _ -> case drop e bvs of
    BV xa xo _ : _ -> let mask = maskIn bvs in (a +) <$> c_sum_words (arrOf xa) (i64 xo) (maskOf mask) (has mask) (i64 m)
    [] -> refuse
  Just (FSerial (Carried form k1 k2 cst t)) -> do
    source <- carriedSource encode k t
    pure . Just $ \a bvs m out -> do
      (ta, to, tw, hasT) <- source bvs m
      let mask = maskIn bvs
      (r, a') <- withWord a \p ->
        c_fold_serial k1 k2 (i64 form) cst p (arrOf ta) hasT (i64 to) tw (maskOf mask) (has mask) (i64 m) (maybe 0 (const 1) out) (arrOf (fromMaybe ta out))
      when (r /= 1) refuse
      pure a'
  where
    maskIn = \case
      BV _ _ mm : _ -> mm
      [] -> Nothing
    has = maybe 0 (const 1)

-- | A carried step's other operand over a block of so many slots (the
-- elements' blocks, a word each): its array and offset, or its number
-- (the last 0): the element's word, or the plan's values in a buffer (the
-- accumulator's k arguments unused).
carriedSource :: (Lam -> IO Encoded) -> Int -> CarriedT -> IO ([BV] -> Int -> IO (MPrimArr, Int, Word64, Int64))
carriedSource encode k = \case
  TConst w -> pure \_ _ -> pure (allLive, 0, w, 0)
  TElem e -> pure \bvs _ -> case drop e bvs of
    BV xa xo _ : _ -> pure (xa, xo, 0, 1)
    [] -> refuse
  TPlan l -> do
    e <- encode l
    buf <- newIORef Nothing
    pure \bvs m -> do
      tb <-
        readIORef buf >>= \case
          Just (a, cap) | cap >= m -> pure a
          _ -> do
            a <- P.newUninit Nats (max m walkBlock)
            a <$ writeIORef buf (Just (a, max m walkBlock))
      n <- runEncoded (encProg e) (encScratch e) (encArgs e ++ replicate k (AScalar 0) ++ [AVec xa xo | BV xa xo _ <- bvs]) tb 0 m
      when (n /= m) refuse
      pure (tb, 0, 0, 1)

-- | Folds within segments by carried steps (one for each word of the
-- accumulator, each from its z): the pass over a block of m parents,
-- each word's results to its out. The other operands are worked out
-- for all the child slots at once.
segSerial :: (Lam -> IO Encoded) -> Ctx -> [(Carried, Word64, MPrimArr)] -> IO ([BV] -> Int -> IO ())
segSerial encode ctx words = do
  let k = length words
  srcs <- mapM (\(car, _, _) -> carriedSource encode k (carT car)) words
  pure \bvs m -> do
    total <- fromIntegral <$> c_seg_total (arrOf (ctxLens ctx)) (i64 m) maxBound
    let mask = case bvs of
          BV _ _ mm : _ -> mm
          [] -> Nothing
    forM_ (zip words srcs) \((Carried form k1 k2 cst _, zw, out), src) -> do
      (ta, to, tw, hasT) <- src bvs total
      r <- c_seg_fold_serial k1 k2 (i64 form) cst zw (arrOf ta) hasT (i64 to) tw (maskOf mask) (maybe 0 (const 1) mask) (arrOf (ctxLens ctx)) (i64 m) (arrOf out)
      when (r /= 1) refuse

-- | The words with steps of their own over a block.
peelBlock :: [Maybe LeafStep] -> [Word64] -> [BV] -> Int -> Maybe [MPrimArr] -> IO [Word64]
peelBlock peels acc bvs m outs =
  forM (zip3 peels acc [0 ..]) \case
    (Just step, a, j) -> step a bvs m (outs >>= \os -> case drop j os of o : _ -> Just o; [] -> Nothing)
    (Nothing, a, _) -> pure a

-- | The step of a fold's accumulator of one word, if it needs no plan run
-- for each element: with closed, a count or a sum; with serial, a
-- carried step.
wordStep :: (Lam -> IO Encoded) -> Bool -> Bool -> Lam -> IO (Maybe LeafStep)
wordStep encode closed serial l =
  foldLeaves closed serial 1 [l] >>= \case
    [p] -> leafStep encode 1 p
    _ -> pure Nothing

-- | Whether the array is of Booleans.
bitsArray :: MPrimArr -> Bool
bitsArray a = unsafePerformIO (P.kind a) == Bits

-- | So many words (each 0 or 1) as bits from the start of a Bits array.
packBits :: MPrimArr -> MPrimArr -> Int -> IO ()
packBits dst src n = c_words_to_bits (arrOf dst) 0 (arrOf src) 0 (arrOf src) 0 (i64 n)

-- | A function of two values of a shape giving one (reduce's and scan's,
-- over tuples of up to four words), as a plan for each word, each of the
-- captured values and the words of the two values.
data TFun = TFun {tfLams :: [Lam], _tfEncs :: [Encoded], tfOk :: Bool}

tupleFun :: (Lam -> IO Encoded) -> Val -> VShape -> IO TFun
tupleFun encode f zv =
  lambdaTypedR [zv, zv] f >>= \case
    Just (rv, ls@(_ : _))
      | eraseV rv == zsh,
        length ls == k,
        not (any (planBits . lamPlan) ls) -> do
          es <- mapM encode ls
          pure (TFun ls es (not (any (planChecked . lamPlan) ls)))
    _ -> refuse
  where
    zsh = eraseV zv
    k = shapeWidth zsh

-- | The function's plans as plan.c takes them.
withTFun :: TFun -> (Ptr (Ptr Int64) -> Ptr (Ptr ()) -> Ptr Int64 -> Int64 -> Ptr Word64 -> Int64 -> IO a) -> IO a
withTFun (TFun ls es _) act =
  withArray (map encProg es) \plans ->
    withArray (map encScratch es) \scs ->
      withArray [maybe (-1) fromIntegral (lamPassthrough l) | l <- ls] \pass ->
        act plans scs pass (i64 (length ls)) (encCaps (head es)) (i64 (encNCaps (head es)))

-- | reduce over n values of tuples (a word of each from an array and its
-- offset, no gaps) from z, in reduce's order, by plan runs.
reduceTupleC :: TFun -> [Word64] -> [(MPrimArr, Int)] -> Int -> IO [Word64]
reduceTupleC tf zs srcs n =
  withTFun tf \plans scs pass k caps ncaps ->
    withArray zs \zp ->
      withArray (map (i64 . snd) srcs) \offs ->
        allocaArray (length zs) \res -> do
          P.ArrList ss <- P.arrList allLive (map fst srcs)
          ok <- c_reduce_tuple plans scs pass k caps ncaps zp ss offs (i64 n) res
          when (ok == 0) refuse
          peekArray (length zs) res

-- | scan over a block of n values of tuples from a running value, into
-- arrays: the next running value. By its fused loop, or by plan runs.
scanTuple :: TFun -> Maybe ScanTupleLoop -> [Word64] -> [(MPrimArr, Int)] -> [(MPrimArr, Int)] -> Int -> IO [Word64]
scanTuple tf sl carry srcs dsts n =
  allocaArray (length carry) \cp -> do
    pokeArray cp carry
    ok <- case sl of
      Just loop -> runScanTupleLoop loop cp srcs dsts n
      Nothing ->
        withTFun tf \plans scs pass k caps ncaps ->
          withArray (map (i64 . snd) srcs) \soffs ->
            withArray (map (i64 . snd) dsts) \doffs -> do
              P.ArrList ss <- P.arrList allLive (map fst srcs)
              P.ArrList ds <- P.arrList allLive (map fst dsts)
              (/= 0) <$> c_scan_tuple plans scs pass k caps ncaps cp ss soffs ds doffs (i64 n)
    unless ok refuse
    peekArray (length carry) cp

-- | A reduction of tuples over a root space of n slots, as the fused
-- nested loop does one (L5): the root's nodes (their descriptions, for a
-- flat loop) as the child space under one parent whose segment is the
-- space, reduced by the function into the leaves xs. The loop, ready to
-- run: the result's words, or nothing if a step would fail. Nothing if
-- the JIT doesn't have it yet or it isn't a shape the loop takes.
tupleReduceLoop :: Int -> Val -> VShape -> [(Word64, Maybe Closure)] -> [Desc] -> [Int] -> IO (Maybe (IO (Maybe [Word64])))
tupleReduceLoop n f zv zs descs xs =
  lambdaTypedR [zv, zv] f >>= \case
    Just (rv, ls)
      | eraseV rv == eraseV zv,
        length ls == length zs -> do
          shifted <- mapM child descs
          case sequence shifted of
            Nothing -> pure Nothing
            Just ds -> do
              outs <- mapM (const (P.newPinnedUninit Nats 1)) zs
              let k = length zs
                  base = 3 + length ds
                  reduces =
                    [ DReduceLeaf (plain zw) (lamInfo l) (map plain (lamCaps l)) k g (map (+ 3) xs)
                    | (g, (l, (zw, _))) <- zip [0 ..] (zip ls zs)
                    ]
                  -- a parent, its segment's length, the child space
                  all' = [DIota, DSpread (Just (plain (fromIntegral n))) 0, DExpand 1] ++ ds ++ reduces
                  exports = [ToScratch (base + g) o Nothing | (g, o) <- zip [0 ..] outs]
              fuseNested all' exports <&> fmap \loop -> do
                done <- runNested loop 0 1
                if done == 1 then Just <$> mapM (\o -> P.readWord o 0) outs else pure Nothing
    _ -> pure Nothing
  where
    -- a root node as a node of the child space, after the three above
    child = \case
      DIota -> pure (Just DChildIota)
      DSlice arr c -> P.size arr <&> \size -> Just (DSegSlice arr (plain (fromIntegral size)) c Nothing)
      DGather a s x -> pure (Just (DGather a s (x + 3)))
      DPlan p c ys -> pure (Just (DPlan p c (map (+ 3) ys)))
      DFilter p c x -> pure (Just (DFilter p c (x + 3)))
      DAlias x ms -> pure (Just (DAlias (x + 3) (map (+ 3) ms)))
      DFilterOf p c ys x -> pure (Just (DFilterOf p c (map (+ 3) ys) (x + 3)))
      DSpread v x -> pure (Just (DSpread v (x + 3)))
      _ -> pure Nothing

-- | An array that grows: its kind, the array, and its room.
data Grow = Grow Kind (IORef MPrimArr) (IORef Int)

newGrow :: Kind -> Int -> IO Grow
newGrow k cap = Grow k <$> (newIORef =<< P.new k cap) <*> newIORef cap

-- | The array with room for so many slots, the first @used@ kept.
room :: Grow -> Int -> Int -> IO MPrimArr
room (Grow k ref cap) used need = do
  c <- readIORef cap
  a <- readIORef ref
  if need <= c
    then pure a
    else do
      let c' = max need (2 * c)
      b <- P.new k c'
      if k == Bits
        then forM_ [0 .. (used + 63) `div` 64 - 1] \w -> P.writeWord b w =<< P.readWord a w
        else copyWords b 0 a 0 used
      writeIORef ref b
      writeIORef cap c'
      pure b

-- | Under the JIT, a fold's fused loop (Unison.Runtime.Loop.Fuse), for
-- elements of so many fields (one or two).
fusedFold :: Lam -> Int -> IO (Maybe FoldLoop)
fusedFold l nx = do
  jit <- fusedAvailable
  if jit && nx `elem` [1, 2] then foldLoop (lamPlan l) (lamCaps l) nx else pure Nothing

-- | A fold over a block by its fused loop, from c; with outs, scanLeft.
foldFused :: FoldLoop -> Word64 -> [BV] -> Int -> Maybe MPrimArr -> IO Word64
foldFused loop c bvs m outs = do
  (src1, src2, mk) <- case bvs of
    [BV a o mm] -> pure ((a, o), (a, o), mm)
    [BV a o mm, BV b p _] -> pure ((a, o), (b, p), mm)
    _ -> refuse
  (ok, c') <- withWord c \p -> runFoldLoop loop p src1 src2 mk m outs
  unless ok refuse
  pure c'

-- | A left fold over a block whose elements are words or tuples of two (a
-- field per block), from c, skipping gaps.
foldFields :: Encoded -> Word64 -> [BV] -> Int -> IO Word64
foldFields e c bvs m = case bvs of
  [BV xa xo xm] -> fold e c xa xo xm m Nothing
  [BV a1 o1 xm, BV a2 o2 _] -> do
    (ok, c') <- withWord c \p ->
      c_fold_n (encProg e) (encScratch e) (encCaps e) (i64 (encNCaps e)) p (arrOf a1) (i64 o1) (arrOf a2) (i64 o2) 2 (maskOf xm) (i64 m) 0 (arrOf a1)
    when (ok == 0) refuse
    pure c'
  _ -> refuse

-- | Slots per block of a walk: a multiple of 128, so that reduce's rounds
-- line up with the blocks, and small enough that a few blocks of
-- intermediates stay in the first level cache.
walkBlock :: Int
walkBlock = 4096

-- | The parents in a block of a walk whose loop takes them together and
-- whose results are only copied out: enough rows for the strips of
-- 'Unison.Runtime.Loop.Across.runAcross' to be worth their while.
acrossBlock :: Int
acrossBlock = 65536

-- | The slots a fused loop that writes in place does in one call: about
-- 30 microseconds of work, which is as long as the unsafe foreign call
-- should hold off the collector.
inPlaceBlock :: Int
inPlaceBlock = 262144

-- | The block's values with z in the gaps: the values themselves when
-- there are none.
selected :: MPrimArr -> Word64 -> BV -> Int -> IO (MPrimArr, Int)
selected _ _ (BV xa xo Nothing) _ = pure (xa, xo)
selected sel z (BV xa xo mk) m = (sel, 0) <$ c_select (arrOf sel) (arrOf xa) (i64 xo) (maskOf mk) z (i64 m)

-- | A left fold over a block from c, skipping gaps; with outs, each slot's
-- accumulator.
fold :: Encoded -> Word64 -> MPrimArr -> Int -> Maybe MPrimArr -> Int -> Maybe MPrimArr -> IO Word64
fold e c xa xo xm m outs = do
  (ok, c') <- withWord c \p ->
    c_fold (encProg e) (encScratch e) (encCaps e) (i64 (encNCaps e)) p (arrOf xa) (i64 xo) (maskOf xm) (i64 m) (maybe 0 (const 1) outs) (arrOf (maybe xa id outs))
  when (ok == 0) refuse
  pure c'

run :: Encoded -> [Arg] -> MPrimArr -> Int -> Int -> IO ()
run e args out o m = do
  r <- runEncoded (encProg e) (encScratch e) (encArgs e ++ args) out o m
  when (r < m) refuse

andMasks :: MPrimArr -> Maybe MPrimArr -> Maybe MPrimArr -> Int -> IO (Maybe MPrimArr)
andMasks _ Nothing b _ = pure b
andMasks _ a Nothing _ = pure a
andMasks out a b m = Just out <$ c_mask_and (arrOf out) (maskOf a) (maskOf b) (i64 m)

-- | The first n words of src into dst.
copyInto :: MPrimArr -> MPrimArr -> Int -> IO ()
copyInto dst src n = copyWords dst 0 src 0 n

copyWords :: MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO ()
copyWords (MPrimArr (MutableByteArray d)) o (MPrimArr (MutableByteArray a)) ao k = map_copy d (i64 o) a (i64 ao) (i64 k)

-- | The words of src that are live in the mask, into dst from an offset.
maskedCopy :: MPrimArr -> Int -> MPrimArr -> MPrimArr -> Int -> IO ()
maskedCopy dst o src mask n = c_masked_copy (arrOf dst) (i64 o) (arrOf src) 0 (arrOf mask) (i64 n)

-- | The block's mask into a space-long mask at base: by words when the
-- base is a multiple of 64 (as a block's is, but for one of
-- 'Unison.Runtime.Loop.Across.runAcross', whose blocks are whole rows of
-- parents), else bit by bit.
copyMask :: MPrimArr -> Int -> Maybe MPrimArr -> Int -> IO ()
copyMask sm base mk m
  | base `mod` 64 == 0 = forM_ [0 .. (m - 1) `div` 64] \w -> do
      x <- maybe (pure maxBound) (\a -> P.readWord a w) mk
      P.writeWord sm (base `div` 64 + w) x
  | Just a <- mk = c_mask_put (arrOf sm) (i64 base) (arrOf a) (i64 m)
  | otherwise = forM_ [0, childCap .. m - 1] \q -> c_mask_put (arrOf sm) (i64 (base + q)) (maskOf Nothing) (i64 (min childCap (m - q)))

sameTag :: Closure -> Closure -> Bool
sameTag a b = isJust (unboxedTag a) && unboxedTag a == unboxedTag b
  where
    unboxedTag c = case Val 0 c of
      Val _ (UnboxedTypeTag t) -> Just (show t)
      _ -> Nothing

i64 :: Int -> Int64
i64 = fromIntegral

-- * The C passes (cbits/numeric/plan.c)

arrOf :: MPrimArr -> MutableByteArray# RealWorld
arrOf (MPrimArr (MutableByteArray a)) = a

-- | A mask's array: every slot live when there are no gaps.
maskOf :: Maybe MPrimArr -> MutableByteArray# RealWorld
maskOf m = arrOf (fromMaybe allLive m)

allLive :: MPrimArr
allLive = unsafePerformIO do
  a <- P.new Bits childCap
  forM_ [0 .. childCap `div` 64 - 1] \w -> P.writeWord a w maxBound
  pure a
{-# NOINLINE allLive #-}

-- | Runs the action with a word in memory, then gives its result and the
-- word.
withWord :: Word64 -> (Ptr Word64 -> IO a) -> IO (a, Word64)
withWord w k = alloca \p -> do
  poke p w
  r <- k p
  (r,) <$> peek p

type Arr = MutableByteArray# RealWorld

type Arrs = MutableArray# RealWorld (MutableByteArray# RealWorld)

foreign import ccall unsafe "unison_numeric_loop_reduce_rounds"
  c_reduce_rounds :: Ptr Int64 -> Ptr () -> Ptr Word64 -> Int64 -> Arr -> Arr -> Int64 -> Int64 -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_reduce_finish"
  c_reduce_finish :: Ptr Int64 -> Ptr () -> Ptr Word64 -> Int64 -> Arr -> Arr -> Int64 -> Int64 -> Ptr Word64 -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_fold"
  c_fold :: Ptr Int64 -> Ptr () -> Ptr Word64 -> Int64 -> Ptr Word64 -> Arr -> Int64 -> Arr -> Int64 -> Int64 -> Arr -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_iota"
  c_iota :: Arr -> Int64 -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_loop_gather"
  c_gather :: Arr -> Arr -> Int64 -> Arr -> Int64 -> Arr -> Int64 -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_masked_copy"
  c_masked_copy :: Arr -> Int64 -> Arr -> Int64 -> Arr -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_loop_bits_to_words"
  c_bits_to_words :: Arr -> Int64 -> Arr -> Int64 -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_loop_words_to_bits"
  c_words_to_bits :: Arr -> Int64 -> Arr -> Int64 -> Arr -> Int64 -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_loop_mask_put"
  c_mask_put :: Arr -> Int64 -> Arr -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_loop_select"
  c_select :: Arr -> Arr -> Int64 -> Arr -> Word64 -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_loop_live_count"
  c_live_count :: Arr -> Int64 -> Int64 -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_fold_serial"
  c_fold_serial :: FunPtr () -> FunPtr () -> Int64 -> Word64 -> Ptr Word64 -> Arr -> Int64 -> Int64 -> Word64 -> Arr -> Int64 -> Int64 -> Int64 -> Arr -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_seg_fold_serial"
  c_seg_fold_serial :: FunPtr () -> FunPtr () -> Int64 -> Word64 -> Word64 -> Arr -> Int64 -> Int64 -> Word64 -> Arr -> Int64 -> Arr -> Int64 -> Arr -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_sum_words"
  c_sum_words :: Arr -> Int64 -> Arr -> Int64 -> Int64 -> IO Word64

foreign import ccall unsafe "unison_numeric_loop_mask_and"
  c_mask_and :: Arr -> Arr -> Arr -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_loop_or_else"
  c_or_else :: Arr -> Arr -> Int64 -> Arr -> Arr -> Int64 -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_loop_tag_mask"
  c_tag_mask :: Arr -> Arr -> Int64 -> Word64 -> Arr -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_loop_mask_or"
  c_mask_or :: Arr -> Arr -> Arr -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_loop_seg_total"
  c_seg_total :: Arr -> Int64 -> Int64 -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_seg_iota"
  c_seg_iota :: Arr -> Arr -> Int64 -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_seg_broadcast"
  c_seg_broadcast :: Arr -> Arr -> Int64 -> Arr -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_loop_seg_mask"
  c_seg_mask :: Arr -> Arr -> Arr -> Arr -> Int64 -> IO ()

foreign import ccall unsafe "unison_numeric_loop_seg_reduce"
  c_seg_reduce :: Ptr Int64 -> Ptr () -> Ptr Word64 -> Int64 -> Arr -> Arr -> Int64 -> Word64 -> Arr -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_seg_fold1"
  c_seg_fold :: Ptr Int64 -> Ptr () -> Ptr Word64 -> Int64 -> Arr -> Arr -> Arr -> Int64 -> Word64 -> Arr -> Int64 -> Arr -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_seg_scan_add"
  c_seg_scan_add :: Int64 -> Arr -> Arr -> Arr -> Int64 -> Word64 -> IO ()

foreign import ccall unsafe "unison_numeric_loop_scan_plan"
  c_scan_plan :: Ptr Int64 -> Ptr () -> Ptr Word64 -> Int64 -> Arr -> Int64 -> Arr -> Int64 -> Int64 -> Ptr Word64 -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_reduce_tuple"
  c_reduce_tuple :: Ptr (Ptr Int64) -> Ptr (Ptr ()) -> Ptr Int64 -> Int64 -> Ptr Word64 -> Int64 -> Ptr Word64 -> Arrs -> Ptr Int64 -> Int64 -> Ptr Word64 -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_scan_tuple"
  c_scan_tuple :: Ptr (Ptr Int64) -> Ptr (Ptr ()) -> Ptr Int64 -> Int64 -> Ptr Word64 -> Int64 -> Ptr Word64 -> Arrs -> Ptr Int64 -> Arrs -> Ptr Int64 -> Int64 -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_seg_scan_tuple"
  c_seg_scan_tuple :: Ptr (Ptr Int64) -> Ptr (Ptr ()) -> Ptr Int64 -> Int64 -> Ptr Word64 -> Int64 -> Ptr Word64 -> Arrs -> Ptr Int64 -> Arrs -> Arr -> Int64 -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_seg_fold_tuple"
  c_seg_fold_tuple :: Ptr (Ptr Int64) -> Ptr (Ptr ()) -> Ptr Int64 -> Int64 -> Ptr Word64 -> Int64 -> Ptr Word64 -> Arrs -> Ptr Int64 -> Int64 -> Arr -> Arr -> Int64 -> Arrs -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_fold_tuple"
  c_fold_tuple :: Ptr (Ptr Int64) -> Ptr (Ptr ()) -> Ptr Int64 -> Int64 -> Ptr Word64 -> Int64 -> Ptr Word64 -> Arrs -> Ptr Int64 -> Int64 -> Arr -> Int64 -> Int64 -> Arrs -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_fold_n"
  c_fold_n :: Ptr Int64 -> Ptr () -> Ptr Word64 -> Int64 -> Ptr Word64 -> Arr -> Int64 -> Arr -> Int64 -> Int64 -> Arr -> Int64 -> Int64 -> Arr -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_seg_fold_n"
  c_seg_fold_n :: Ptr Int64 -> Ptr () -> Ptr Word64 -> Int64 -> Arr -> Arr -> Int64 -> Arr -> Arr -> Int64 -> Word64 -> Arr -> Int64 -> Arr -> IO Int64
