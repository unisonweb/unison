-- | A run's results by the one IR (docs/design/numerics/loop-ir.md): the
-- graph under them is surveyed (its shape and its values), the program
-- for its shape is found, or lowered, rewritten and compiled, and kept,
-- and the program is run on the values. What it gives is handed back as
-- the results the run's driver ("Unison.Runtime.Loop") records.
--
-- Nothing a program does is seen until it has finished: its writes are
-- to buffers, which the results carry. A program that is abandoned (a
-- 'Check' failed) leaves no trace, and the slow path computes the
-- results, raising what the program should. (A store into an array
-- itself is in a program that nothing can abandon once its first loop has
-- started; it runs when the run's writes do.)
module Unison.Runtime.Loop.IR.Walk
  ( Mode (..),
    mode,
    walk,
    walkWhole,
  )
where

import Control.Exception (try)
import Control.Monad (forM, forM_, unless, when)
import Data.IORef
import Data.IntMap.Strict qualified as IM
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Primitive.ByteArray (ByteArray, indexByteArray, sizeofByteArray)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import Unison.Runtime.Loop.Blocks (Refused (..), Result (..), boxV, boxable, copyWords, refuse)
import Unison.Runtime.PrimArray.Kernels (kernelScatterWith)
import Unison.Runtime.PrimArray.Lambda (lambdaScatterWith)
import Unison.Runtime.PrimArray.Ops qualified as Ops
import Unison.Runtime.Loop.Graph
import Unison.Runtime.Loop.IR (Atom (..), InputTy (..), Program (..), V, pretty)
import Unison.Runtime.Loop.IR.C qualified as C
import Unison.Runtime.Loop.IR.Eval qualified as Eval
import Unison.Runtime.Loop.IR.Lower
import Unison.Runtime.Loop.IR.Rewrite (abandons, directStore, rewrite)
import Unison.Runtime.Loop.IR.Survey (Key, NodeInfo (..), Survey (..), keyHash, paramList, survey)
import Unison.Runtime.PrimArray (Kind (..), MPrimArr)
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.PrimArray.Lambda (VShape (..), WTy (..))
import Unison.Runtime.Stack (Val)

-- | How programs are run (@UNISON_LOOP_IR@): @eval@, by the evaluator;
-- @c@, by the interpreter in C; @check@, by both, which must agree.
data Mode = Off | ByEval | ByC | Checked
  deriving (Eq)

mode :: Mode
mode = unsafePerformIO do
  lookupEnv "UNISON_LOOP_IR" >>= \case
    Just "eval" -> pure ByEval
    Just "c" -> pure ByC
    Just "check" -> pure Checked
    _ -> pure Off
{-# NOINLINE mode #-}

-- | Whether programs are rewritten before they run
-- (@UNISON_LOOP_IR_REWRITE=off@: as lowered).
rewriting :: Bool
rewriting = unsafePerformIO ((/= Just "off") <$> lookupEnv "UNISON_LOOP_IR_REWRITE")
{-# NOINLINE rewriting #-}

-- | With UNISON_LOOP_IR_TRACE set, each program is printed when it is
-- made, and each graph that didn't lower is noted.
trace :: Bool
trace = unsafePerformIO (maybe False (const True) <$> lookupEnv "UNISON_LOOP_IR_TRACE")
{-# NOINLINE trace #-}

-- | What is kept for a shape: that it doesn't lower, or its program (and
-- the one with its store into the array itself, if it has one: with the
-- loop's length), and where each result is.
data Entry
  = Refuses
  | Entry C.Compiled Program (Maybe (C.Compiled, Atom V)) [SinkOut]

kept :: IORef (IM.IntMap [(Key, Entry)])
kept = unsafePerformIO (newIORef IM.empty)
{-# NOINLINE kept #-}

-- | The results (nodes of the scalar space), given the scalars the run
-- has; Nothing if the graph under them doesn't lower or the program was
-- abandoned.
walk :: (Node Val -> Maybe (Maybe Val)) -> [Node Val] -> IO (Maybe [Result])
walk = walkWith False

-- | A run's result when the run is nothing else: the graph under it has
-- no scalar to work out first but the ones it was built with. Nothing if
-- it has (the run's driver works them out and comes back with 'walk'),
-- or as 'walk'.
walkWhole :: Node Val -> IO (Maybe Result)
walkWhole root =
  walkWith True given [root] >>= \case
    Just [r] -> pure (Just r)
    _ -> pure Nothing
  where
    given nd = case nodeOp nd of
      Scalar v -> Just (Just v)
      _ -> Nothing

walkWith :: Bool -> (Node Val -> Maybe (Maybe Val)) -> [Node Val] -> IO (Maybe [Result])
walkWith whole scalarOf sinks =
  try go >>= \case
    Right rs -> pure (Just rs)
    Left Refused -> do
      when trace (hPutStrLn stderr ("loop ir: refused " ++ unwords (map (opName . nodeOp) sinks)))
      pure Nothing
  where
    go = do
      sv <- survey scalarOf sinks
      when (whole && not (sWhole sv && all (isResult sv) sinks)) refuse
      entry <-
        (lookup (sKey sv) . IM.findWithDefault [] (keyHash (sKey sv)) <$> readIORef kept) >>= \case
          Just e -> pure e
          Nothing -> do
            e <- either (\Refused -> Refuses) id <$> try (build sv)
            when (sKeep sv) (atomicModifyIORef' kept \m -> (IM.insertWith (++) (keyHash (sKey sv)) [(sKey sv, e)] m, ()))
            pure e
      case entry of
        Refuses -> refuse
        Entry staged prog direct outs' -> do
          let params = sParams sv
              arrays = sArrays sv
              stagedRun = do
                out <- runBy staged prog arrays params
                forM (zip sinks outs') (uncurry (result out))
          case direct of
            -- one store, which nothing can abandon once its loop has
            -- started, into the array itself: begun now (what could
            -- abandon it comes before the loop), finished when the run's
            -- writes are (every read of the run before it)
            Just (c, len) | mode == ByC ->
              C.begin c arrays params >>= \case
                Just rest -> do
                  let n = case len of
                        Lit w -> w
                        Var v -> fromMaybe 0 (lookup v (zip (wordVars prog) (paramList sv)))
                        LitB _ -> 0
                  pure [RWrite n (() <$ rest arrays)]
                Nothing -> stagedRun
            _ -> stagedRun
    -- (a result the one IR takes: "Unison.Runtime.Loop"'s rule)
    isResult sv nd =
      let depth x = maybe 0 niDepth (IM.lookup (fromIntegral (nodeId x)) (sNodes sv))
       in case nodeOp nd of
            Reduce _ _ x -> depth x == 1
            Fold _ _ x -> depth x == 1
            Write _ _ x -> depth x >= 1
            Collect _ x -> depth x >= 1
            CollectBoxed x -> depth x >= 1
            Scatter _ _ i x -> depth i >= 1 && depth x == depth i
            _ -> False
    build sv = do
      Lowered prog0 _ _ outs' sts <- lower sv scalarOf sinks
      blk1 <- if rewriting then maybe refuse pure =<< rewrite (top prog0) else pure (top prog0)
      let prog1 = prog0 {top = blk1}
      when trace (hPutStrLn stderr (pretty prog1))
      staged <- C.compile prog1
      direct <- case (sinks, outs', sts) of
        ([Node _ (Write {})], [OutStore buf _], [(buf', off, arr)])
          | rewriting,
            buf == buf',
            not (abandons blk1),
            Just (InArray kind) <- lookup arr (inputs' prog1),
            kind /= Bits ->
              directStore buf arr off blk1 >>= \case
                Just (blk, len) -> do
                  let prog' = Program [i | i@(u, _) <- inputs' prog1, u /= buf] blk
                  when trace (hPutStrLn stderr ("direct:\n" ++ pretty prog'))
                  c <- C.compile prog'
                  pure (Just (c, len))
                Nothing -> pure Nothing
        _ -> pure Nothing
      pure (Entry staged prog1 direct outs')
    wordVars prog = [v | (v, InWord) <- inputs' prog]
    arrayVars prog = [v | (v, InArray _) <- inputs' prog]
    runBy :: C.Compiled -> Program -> [MPrimArr] -> ByteArray -> IO Eval.Output
    runBy c prog arrays params =
      let n = sizeofByteArray params `div` 8
          byEval = Eval.run prog (zip (arrayVars prog) arrays) (zip (wordVars prog) [indexByteArray params i | i <- [0 .. n - 1]])
       in case mode of
            ByC -> C.exec c arrays params
            Checked -> do
              a <- try byEval
              b <- try (C.exec c arrays params)
              case (a, b) of
                (Right x, Right y) -> do
                  same <- sameOutput x y
                  unless same (fail ("Loop.IR: the evaluator and the C backend disagree on\n" ++ pretty prog))
                  pure y
                (Left Refused, Left Refused) -> refuse
                (Left Refused, Right _) -> fail ("Loop.IR: only the evaluator abandoned\n" ++ pretty prog)
                (Right _, Left Refused) -> fail ("Loop.IR: only the C backend abandoned\n" ++ pretty prog)
            _ -> byEval

-- | Whether two runs gave the same words.
sameOutput :: Eval.Output -> Eval.Output -> IO Bool
sameOutput x y
  | Eval.results x /= Eval.results y = pure False
  | Map.keys (Eval.buffers x) /= Map.keys (Eval.buffers y) = pure False
  | otherwise =
      and <$> forM (zip (Map.elems (Eval.buffers x)) (Map.elems (Eval.buffers y))) \(a, b) ->
        if Eval.count a /= Eval.count b
          then pure False
          else do
            let n = Eval.count a
                col c = forM [0 .. n - 1] (P.readWord c)
            -- (a buffer with every slot present may not say so slot by slot)
            let flagsOf o = if Eval.full o then pure (replicate n 1) else col (Eval.flags o)
            fa <- flagsOf a
            fb <- flagsOf b
            ca <- mapM col (Eval.columns a)
            cb <- mapM col (Eval.columns b)
            -- (a slot that isn't present holds anything)
            let live cs fl = [[w | (w, f) <- zip c fl, f /= 0] | c <- cs]
            pure (fa == fb && live ca fa == live cb fb)

-- | A sink's result from what the program gave.
result :: Eval.Output -> Node Val -> SinkOut -> IO Result
result out sk = \case
  OutValue sh at k -> do
    let ws = take k (drop at (Eval.results out))
        here = take 1 (drop (at + k) (Eval.results out)) == [1]
    if not here
      then pure (RScalar Nothing)
      else case boxV sh ws of
        Just (v, _) -> pure (RScalar (Just v))
        Nothing -> refuse
  OutStore b _ -> case nodeOp sk of
    Write dst off _ -> do
      let Eval.BufOut cols fl n whole = buffer b
      col <- one cols
      size <- P.size dst
      -- (out of bounds: the slow path's, which raises as it should)
      when (fromIntegral off > size || n > size - fromIntegral off) refuse
      kind <- P.kind dst
      let o = fromIntegral off
          write
            | whole && kind /= Bits = copyWords dst o col 0 n
            | otherwise = forM_ [0 .. n - 1] \j -> do
                here <- if whole then pure 1 else P.readWord fl j
                when (here /= 0) do
                  w <- P.readWord col j
                  case kind of
                    Bits -> P.writeBit dst (o + j) (w /= 0)
                    _ -> P.writeWord dst (o + j) w
      pure (RWrite (fromIntegral n) write)
    _ -> refuse
  OutAppend b sh -> case nodeOp sk of
    Collect _ _ -> do
      let Eval.BufOut cols _ n _ = buffer b
      col <- one cols
      pure case sh of
        VWord (Just WBool) -> RCollectBits col n
        _ -> RCollect col n
    CollectBoxed _ -> do
      let Eval.BufOut cols _ n _ = buffer b
      unless (boxable sh) refuse
      vals <- forM [0 .. n - 1] \j -> do
        ws <- mapM (\c -> P.readWord c j) cols
        maybe refuse (pure . fst) (boxV sh ws)
      pure (RBoxed vals)
    -- the pairs of index and value, applied in order when the run's
    -- writes are
    Scatter f dst _ _ -> do
      let Eval.BufOut cols _ n _ = buffer b
      case cols of
        -- (the builtin scatterWith's check and kernel, on the buffer's own
        -- columns)
        [is, xs] -> do
          dk <- P.kind dst
          when (dk == Bits) refuse
          size <- P.size dst
          P.retag dk xs
          none <- P.new dk 0
          noIx <- P.new Nats 0
          let kernel src idx k =
                kernelScatterWith f dst 0 src 0 idx 0 k >>= \case
                  True -> pure True
                  False -> lambdaScatterWith f dst 0 src 0 idx 0 k
          ready <- kernel none noIx 0
          unless ready refuse
          inside <- Ops.runCheck (Ops.indicesBelow "Loop.Sink.scatterWith" is 0 (fromIntegral n) (fromIntegral size))
          either (const refuse) pure inside
          pure (RWrite 0 (() <$ kernel xs is n))
        _ -> refuse
    _ -> refuse
  where
    buffer b = fromMaybe (error "Loop.IR.Walk: no such buffer") (Map.lookup b (Eval.buffers out))
    one = \case
      [c] -> pure c
      _ -> refuse
