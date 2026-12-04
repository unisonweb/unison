-- | A run's results by the one IR (docs/design/numerics/loop-ir.md): the
-- graph under them is lowered to a program, the program is run, and what
-- it gives is handed back as the results the run's driver
-- ("Unison.Runtime.Loop") records.
--
-- Nothing the program does is seen until it has finished: its writes are
-- to buffers, which the results carry. A program that is abandoned (a
-- 'Check' failed, a function didn't plan) leaves no trace, and the slow
-- path computes the results, raising what the program should.
module Unison.Runtime.Loop.IR.Walk
  ( Mode (..),
    mode,
    walk,
  )
where

import Control.Exception (try)
import Control.Monad (forM, forM_, unless, when)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import Unison.Runtime.Loop.Blocks (Refused (..), Result (..), boxV, boxable, copyWords, refuse, scatterOver)
import Unison.Runtime.Loop.Graph
import Unison.Runtime.Loop.IR (InputTy (..), Program (..), pretty)
import Unison.Runtime.Loop.IR.C qualified as C
import Unison.Runtime.Loop.IR.Eval qualified as Eval
import Unison.Runtime.Loop.IR.Lower
import Unison.Runtime.Loop.IR.Rewrite (abandons, directStore, rewrite)
import Unison.Runtime.PrimArray (Kind (..))
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.PrimArray.Lambda (VShape (..), WTy (..))
import Unison.Runtime.Stack (Val)
import Unison.Symbol (Symbol (..))
import Unison.Var qualified as Var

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

-- | With UNISON_LOOP_IR_TRACE set, each program is printed, and each
-- graph that didn't lower is noted.
trace :: Bool
trace = unsafePerformIO (maybe False (const True) <$> lookupEnv "UNISON_LOOP_IR_TRACE")
{-# NOINLINE trace #-}

-- | The results (nodes of the scalar space), given each node's depth and
-- the scalars the run has; Nothing if the graph under them doesn't lower
-- or the program was abandoned.
walk :: (Node Val -> Int) -> (Node Val -> Maybe (Maybe Val)) -> [Node Val] -> IO (Maybe [Result])
walk depthOf scalarOf sinks =
  try go >>= \case
    Right rs -> pure (Just rs)
    Left Refused -> do
      when trace (hPutStrLn stderr ("loop ir: refused " ++ unwords (map (opName . nodeOp) sinks)))
      pure Nothing
  where
    go = do
      Lowered prog0 arrs0 outs' <- lower depthOf scalarOf sinks
      sizes <- forM arrs0 \(v, a) -> (v,) . fromIntegral <$> P.size a
      prog1 <-
        if rewriting
          then maybe refuse (\b -> pure prog0 {top = b}) =<< rewrite (`lookup` sizes) (top prog0)
          else pure prog0
      when trace (hPutStrLn stderr (pretty prog1))
      -- (a store into the array itself can't be run twice, so not when
      -- two backends are checked against each other)
      direct <- if rewriting && mode /= Checked then directly prog1 arrs0 outs' else pure Nothing
      case direct of
        Just rs -> pure rs
        Nothing -> staged prog1 arrs0 outs'
    -- one store, which nothing can abandon, into the array itself: run
    -- when the run's writes are (every read of the run before it)
    directly prog arrs outs' = case (sinks, outs') of
      ([Node _ (Write dst off _)], [OutStore buf _]) | not (abandons (top prog)) -> do
        kind <- P.kind dst
        size <- fromIntegral <$> P.size dst
        v <- case [u | (u, a) <- arrs, P.sameMPrimArr a dst] of
          u : _ -> pure u
          [] -> pure (Symbol 0x200000000 (Var.User "dst"))
        case directStore buf v off size (top prog) of
          Just (blk, n) | kind /= Bits -> do
            let arrs' = if any ((== v) . fst) arrs then arrs else arrs ++ [(v, dst)]
                ins = [i | i@(u, _) <- inputs' prog, u /= buf] ++ [(v, InArray kind) | not (any ((== v) . fst) arrs)]
                prog' = Program ins blk
            when trace (hPutStrLn stderr ("direct:\n" ++ pretty prog'))
            pure (Just [RWrite n (() <$ runBy prog' arrs')])
          _ -> pure Nothing
      _ -> pure Nothing
    staged prog arrs outs' = do
      out <- runBy prog arrs
      forM (zip sinks outs') (uncurry (result out))
    runBy prog arrs = case mode of
        ByC -> C.run prog arrs
        Checked -> do
          a <- try (Eval.run prog arrs)
          b <- try (C.run prog arrs)
          case (a, b) of
            (Right x, Right y) -> do
              same <- sameOutput x y
              unless same (fail ("Loop.IR: the evaluator and the C backend disagree on\n" ++ pretty prog))
              pure y
            (Left Refused, Left Refused) -> refuse
            (Left Refused, Right _) -> fail ("Loop.IR: only the evaluator abandoned\n" ++ pretty prog)
            (Right _, Left Refused) -> fail ("Loop.IR: only the C backend abandoned\n" ++ pretty prog)
        _ -> Eval.run prog arrs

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
            fa <- col (Eval.flags a)
            fb <- col (Eval.flags b)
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
                here <- P.readWord fl j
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
        [is, xs] -> do
          (step, end) <- maybe refuse pure =<< scatterOver f dst (max 1 n) (max 1 n)
          ok <- step (is, Nothing) (xs, Nothing) n
          unless ok refuse
          pure (RWrite 0 end)
        _ -> refuse
    _ -> refuse
  where
    buffer b = fromMaybe (error "Loop.IR.Walk: no such buffer") (Map.lookup b (Eval.buffers out))
    one = \case
      [c] -> pure c
      _ -> refuse
