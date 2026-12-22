-- | A run's results by the one IR ("Unison.Runtime.Loop.IR"): the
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

import Control.Exception (ErrorCall (..), try)
import Control.Monad (foldM, forM, forM_, unless, when)
import Data.IORef
import Data.IntMap.Strict qualified as IM
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Primitive.ByteArray (indexByteArray)
import Data.Sequence qualified as Seq
import Data.Word (Word64)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import Unison.Runtime.Loop.Graph
import Unison.Runtime.Loop.IR (Atom (..), Block, Ending (..), Exp (..), InputTy (..), Program (..), Stmt (..), Total (..), V, endless, pretty, storesInto, wordsInput, pattern End', pattern Then')
import Unison.Runtime.Loop.IR qualified as IR
import Unison.Runtime.Loop.IR.C qualified as C
import Unison.Runtime.Loop.IR.Eval qualified as Eval
import Unison.Runtime.Loop.IR.Inline (inline)
import Unison.Runtime.Loop.IR.Pieces (pieces)
import Unison.Runtime.Loop.IR.Producer (Lowered (..), SinkOut (..), lowerProducers)
import Unison.Runtime.Loop.IR.Rewrite (abandons, directStore, readsArrays, rewriteWith, slices, storeLoops)
import Unison.Runtime.Loop.IR.Survey (Key, NodeInfo (..), Survey (..), Words (..), keyIs, keyOf, survey)
import Unison.Runtime.Loop.IR.Values (Refused (..), Result (..), boxV, boxable, copyWords, enabled, partitionWords, refuse, refuseTrace, storeWords)
import Unison.Runtime.PrimitiveArray (Kind (..), MPrimArr)
import Unison.Runtime.PrimitiveArray qualified as P
import Unison.Runtime.PrimitiveArray.Fused (fusedAvailable)
import Unison.Runtime.PrimitiveArray.Kernels (kernelScatterWith)
import Unison.Runtime.PrimitiveArray.Lambda (Lam (..), VShape (..), WTy (..), lambdaScatterWith, planScatterWith, planUsesFloat)
import Unison.Runtime.PrimitiveArray.Ops qualified as Ops
import Unison.Runtime.Stack (Val (..))

-- | How programs are run (@UNISON_LOOP_IR@): @eval@, by the evaluator;
-- @c@, by the interpreter in C; @check@, by both, which must agree.
data Mode = Off | ByEval | ByC | Checked
  deriving (Eq)

mode :: Mode
mode = unsafePerformIO do
  lookupEnv "UNISON_LOOP_IR" >>= \case
    _ | not enabled -> pure Off
    Just "off" -> pure Off
    Just "eval" -> pure ByEval
    Just "check" -> pure Checked
    _ -> pure ByC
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
-- loop's length), and where each result is; and whether it has a guarded
-- run ('rewriteWith'), so that, abandoned, it is lowered again without
-- (and whether it has been: the next run goes there at once).
data Entry
  = Refuses
  | Entry C.Compiled Program (Maybe (C.Compiled, [Len])) [SinkOut] [(V, [(Int, Int)], Int)] (Maybe (IORef Bool))

-- | A program's own block's variables that are one 'Let' each.
topDefs :: Block -> Map.Map V (Exp V)
topDefs = \case
  Then' (Let _ e) [v] rest -> Map.insert v e (topDefs rest)
  Then' _ _ rest -> topDefs rest
  End' _ -> Map.empty

-- | A word of a program's own block (a loop's length) as a function of
-- the run's parameters: one of them, a number, or the shorter or longer
-- of two lengths as lowering works them out. Worked out once for a
-- program, so a run only reads its parameters.
data Len
  = LParam !Int
  | LWord !Word64
  | LLt Len Len
  | LEq Len Len
  | LAnd Len Len
  | LOr Len Len
  | LNot Len
  | LSelect Len Len Len
  | LAdd Len Len

-- | Nothing for a word that is anything else.
lenOf :: Map.Map V (Exp V) -> [V] -> Atom V -> Maybe Len
lenOf defs params = go
  where
    places = Map.fromList (zip params [0 ..])
    go = \case
      Lit w -> Just (LWord w)
      LitB b -> Just (LWord (if b then 1 else 0))
      Var v -> case Map.lookup v places of
        Just i -> Just (LParam i)
        Nothing -> Map.lookup v defs >>= ex
    ex = \case
      Lt a b -> LLt <$> go a <*> go b
      Eq a b -> LEq <$> go a <*> go b
      And a b -> LAnd <$> go a <*> go b
      Or a b -> LOr <$> go a <*> go b
      Not a -> LNot <$> go a
      Select c t f -> LSelect <$> go c <*> go t <*> go f
      ToWord a -> go a
      Add a b -> LAdd <$> go a <*> go b
      _ -> Nothing

lenIn :: Words -> Len -> Word64
lenIn (Words pa at _) = go
  where
    bool b = if b then 1 else 0
    go = \case
      LParam i -> indexByteArray pa (at + i)
      LWord w -> w
      LLt a b -> bool (go a < go b)
      LEq a b -> bool (go a == go b)
      LAnd a b -> bool (go a /= 0 && go b /= 0)
      LOr a b -> bool (go a /= 0 || go b /= 0)
      LNot a -> bool (go a == 0)
      LSelect c t f -> if go c /= 0 then go t else go f
      LAdd a b -> go a + go b

kept, keptAligned, keptUnguarded, keptAlignedUnguarded :: IORef (IM.IntMap [(Key, Entry)])
kept = unsafePerformIO (newIORef IM.empty)
{-# NOINLINE kept #-}
-- (the programs whose alignWiths take loops of different shapes: 'lower')
keptAligned = unsafePerformIO (newIORef IM.empty)
{-# NOINLINE keptAligned #-}
-- (the programs lowered again without guarded runs: 'rewriteWith')
keptUnguarded = unsafePerformIO (newIORef IM.empty)
{-# NOINLINE keptUnguarded #-}
keptAlignedUnguarded = unsafePerformIO (newIORef IM.empty)
{-# NOINLINE keptAlignedUnguarded #-}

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
walkWith whole scalarOf sinks0 =
  -- (the graph as it is, surveyed: when it has no flatMap, inlining
  -- would give the same nodes, so the survey is the one the run uses)
  try (survey scalarOf sinks0) >>= \case
    Left Refused -> refusedOf sinks0
    Right sv0
      | not (sFlatMaps sv0) -> walkInlined whole scalarOf sinks0 sv0
      | otherwise ->
          -- (each flatMap's function's loop, under its loop: "IR.Inline")
          try (inline (\nd -> case scalarOf nd of Just _ -> True; Nothing -> False) sinks0 >>= \sinks -> (sinks,) <$> survey scalarOf sinks) >>= \case
            Left Refused -> refusedOf sinks0
            Right (sinks, sv) -> walkInlined whole scalarOf sinks sv
  where
    refusedOf sinks = do
      when trace (hPutStrLn stderr ("loop ir: refused " ++ unwords (map (opName . nodeOp) sinks)))
      pure Nothing

-- | The run of the given results, of graphs with no flatMap, and the survey
-- of those graphs.
walkInlined :: Bool -> (Node Val -> Maybe (Maybe Val)) -> [Node Val] -> Survey -> IO (Maybe [Result])
walkInlined whole scalarOf sinks sv0 =
  try (go False True) >>= \case
    Right rs -> pure (Just rs)
    -- an alignWith of loops of different shapes: the program that takes
    -- them (the first, abandoned, has left no trace)
    Left Refused | aligns -> either (\Refused -> refused) (pure . Just) =<< try (go True True)
    Left Refused -> refused
  where
    refused = do
      when trace (hPutStrLn stderr ("loop ir: refused " ++ unwords (map (opName . nodeOp) sinks)))
      pure Nothing
    -- (what lines two loops' levels up as far as the longer: an alignWith,
    -- a broadcast, an append's levels above its deepest)
    aligns = any (\nd -> case nodeOp nd of AlignWith {} -> True; Broadcast {} -> True; Concat {} -> True; _ -> False) (reach IM.empty sinks)
    reach seen = \case
      [] -> IM.elems seen
      nd : rest
        | IM.member (fromIntegral (nodeId nd)) seen -> reach seen rest
        | otherwise -> reach (IM.insert (fromIntegral (nodeId nd)) nd seen) (children (nodeOp nd) ++ rest)
    -- (a survey doesn't depend on how the program is lowered)
    go aligned guarded = goIn sv0 aligned guarded
    goIn sv aligned guarded = do
      let keptHere = case (aligned, guarded) of
            (False, True) -> kept
            (True, True) -> keptAligned
            (False, False) -> keptUnguarded
            (True, False) -> keptAlignedUnguarded
      when (whole && not (sWhole sv && all (isResult sv) sinks)) refuse
      entry <-
        (filter (keyIs sv . fst) . IM.findWithDefault [] (sHash sv) <$> readIORef keptHere) >>= \case
          (_, e) : _ -> pure e
          [] -> do
            -- (a check of the lowering's own that fails, an 'error': a
            -- case it doesn't take, as a refusal is, so the generic path
            -- gives the result)
            e <-
              try (try (build aligned guarded sv)) >>= \case
                Right (Right e) -> pure e
                Right (Left Refused) -> pure Refuses
                Left (ErrorCallWithLocation msg loc) -> Refuses <$ when refuseTrace (hPutStrLn stderr ("loop: refused at an internal check: " ++ msg ++ "\n" ++ loc))
            when (sKeep sv) (atomicModifyIORef' keptHere \m -> (IM.insertWith (++) (sHash sv) [(keyOf sv, e)] m, ()))
            pure e
      case entry of
        Refuses -> refuse
        -- (abandoned for a guard of a run, likely: lowered again without
        -- guarded runs, each read of a slot checked on its own)
        Entry staged prog direct outs' sliced g -> guardedBy sv aligned guarded g do
          let params = sParams sv
              arrays = sArrays sv
              stagedRun = do
                out <- runBy staged prog arrays params
                -- a buffer that is arrays' slices: each array, its base;
                -- the length
                let results = Seq.fromList (Eval.results out)
                    arraysQ = Seq.fromList arrays
                    word at = fromIntegral <$> Seq.lookup at results :: Maybe Int
                    slicesOf b = case [(cols, len) | (b', cols, len) <- sliced, b' == b] of
                      (cols, len) : _ -> (,) <$> traverse (\(ai, bp) -> (,) <$> Seq.lookup ai arraysQ <*> word bp) cols <*> word len
                      [] -> Nothing
                forM (zip sinks outs') \(sk, so) -> case so of
                  OutAppend b _ | Just sl <- slicesOf b -> fromSlices out sk so b sl
                  OutStore b _ | Just sl <- slicesOf b -> fromSlices out sk so b sl
                  _ -> result out sk so
          case direct of
            -- one store, which nothing can abandon once its loop has
            -- started, into the array itself: begun now (what could
            -- abandon it comes before the loop), finished when the run's
            -- writes are (every read of the run before it)
            Just (c, lens)
              | mode == ByC ->
                  C.begin c arrays params >>= \case
                    Just rest ->
                      -- (the first write is the program's loop, with the others' stores)
                      pure [RWrite (lenIn params len) (if i == (0 :: Int) then () <$ rest arrays else pure ()) | (i, len) <- zip [0 ..] lens]
                    Nothing -> stagedRun
            _ -> stagedRun
    -- (a result the one IR takes: "Unison.Runtime.Loop"'s rule)
    isResult sv nd =
      let depth x = maybe 0 niDepth (IM.lookup (fromIntegral (nodeId x)) (sNodes sv))
       in case nodeOp nd of
            Reduce _ _ x -> depth x == 1
            Fold _ _ x -> depth x == 1
            FoldLeft _ _ x -> depth x == 1
            Write _ _ x -> depth x >= 1
            Collect _ x -> depth x >= 1
            CollectBoxed x -> depth x >= 1
            Partition _ _ x -> depth x >= 1
            Scatter _ _ i x -> depth i >= 1 && depth x == depth i
            _ -> False
    -- (a program with a guarded run: abandoned, lowered again without, and
    -- once it has been, that one from then on)
    guardedBy sv aligned guarded g act = case g of
      Just failed
        | guarded ->
            readIORef failed >>= \case
              True -> goIn sv aligned False
              False -> try act >>= either (\Refused -> writeIORef failed True >> goIn sv aligned False) pure
      _ -> act
    build aligned guarded sv = do
      Lowered prog0 _ _ outs' sts <- lowerProducers aligned sv scalarOf sinks
      (blk1, madeGuarded) <- if rewriting then maybe refuse pure =<< rewriteWith guarded (top prog0) else pure (top prog0, False)
      let prog1 = prog0 {top = blk1}
      when trace (hPutStrLn stderr (pretty prog1))
      -- every result a write, into arrays of numbers (of any width): each
      -- store into its array itself. More than one: all in one loop (so that every check
      -- comes before anything is written), of arrays the program doesn't
      -- read
      let allWrites = not (null sinks) && and [case (nodeOp sk, so) of { (Write {}, OutStore _ _) -> True; _ -> False } | (sk, so) <- zip sinks outs'] && length sts == length sinks
          words1 = and [storesInto t | (_, _, arr) <- sts, Just t <- [lookup arr (inputs' prog1)]]
          storeAll =
            foldM
              ( \acc (nth, (buf, off, arr)) -> case acc of
                  Nothing -> pure Nothing
                  Just (blk, lens) -> fmap (\(blk', len) -> (blk', lens ++ [len])) <$> directStore nth buf arr off blk
              )
              (Just (blk1, []))
              (zip [0 ..] sts)
      direct <-
        -- (a loop with no last slot has no length to check the array's
        -- against before it starts: its store is into a buffer)
        if rewriting && allWrites && words1 && not (abandons blk1) && not (hasEndless blk1)
          then
            storeAll >>= \case
              Just (blk, lens)
                | length sts == 1 || (storeLoops blk == 1 && not (readsArrays [arr | (_, _, arr) <- sts] blk)) -> do
                    let prog' = Program [i | i@(u, _) <- inputs' prog1, u `notElem` [b | (b, _, _) <- sts]] blk
                    when trace (hPutStrLn stderr ("direct:\n" ++ pretty prog'))
                    c <- C.compile =<< final "direct" prog'
                    -- (each loop's length, which the result gives: no
                    -- store into the array itself where it isn't known)
                    pure ((c,) <$> mapM (lenOf (topDefs blk) [v | (v, InWord) <- inputs' prog']) lens)
              _ -> pure Nothing
          else pure Nothing
      -- (a store's own program has the array itself written)
      let (blk2, found) = case direct of
            Nothing | rewriting -> slices blk1
            _ -> (blk1, [])
          arrayAt a = lookup a (zip (arrayVars prog1) [0 :: Int ..])
          words' = and [wordsInput t | (_, cols, _) <- found, (a, _) <- cols, Just t <- [lookup a (inputs' prog1)]]
          placed = [(\cs -> (b, cs, len)) <$> traverse (\(a, at) -> (,at) <$> arrayAt a) cols | (b, cols, len) <- found]
      (prog2, sliced) <- case sequence placed of
        Just ps
          | words',
            not (null ps) -> do
              let prog' = Program [i | i@(u, _) <- inputs' prog1, u `notElem` [b | (b, _, _) <- ps]] blk2
              when trace (hPutStrLn stderr ("slices:\n" ++ pretty prog'))
              pure (prog', ps)
        _ -> pure (prog1, [])
      staged <- C.compile =<< final "staged" prog2
      failed <- if madeGuarded then Just <$> newIORef False else pure Nothing
      pure (Entry staged prog2 direct outs' sliced failed)
    -- the last rewrite, of the program a backend is given: (where there
    -- is compiled code) which statements it takes together
    final what prog = do
      compiled <- fusedAvailable
      let left = prog
          prog' = if compiled then pieces left else left
      -- (a loop with no last slot that nothing lets end: the generic
      -- path's, which says so)
      unless (bounded (top left)) refuse
      when (trace && compiled) (hPutStrLn stderr (what ++ ", in pieces:\n" ++ pretty prog'))
      pure prog'
    -- whether every loop of no last slot can leave
    bounded = \case
      Then' (Nested len _ body) _ rest -> (len /= Lit endless || ends 0 body) && bounded body && bounded rest
      Then' _ _ rest -> bounded rest
      End' _ -> True
    -- (it leaves, or a loop in it leaves and ends its segment too)
    ends :: Int -> Block -> Bool
    ends d body = or ([o >= d | Leave _ _ o <- stmts body] ++ [ends (d + 1) inner | Nested _ _ inner <- stmts body])
    stmts = \case
      Then' s _ rest -> s : stmts rest
      End' _ -> []
    hasEndless = \case
      Then' (Nested len _ body) _ rest -> len == Lit endless || hasEndless body || hasEndless rest
      Then' _ _ rest -> hasEndless rest
      End' _ -> False
    wordVars prog = [v | (v, InWord) <- inputs' prog]
    arrayVars prog = [v | (v, InArray _ _) <- inputs' prog]
    runBy :: C.Compiled -> Program -> [MPrimArr] -> Words -> IO Eval.Output
    runBy c prog arrays params@(Words pa at n) =
      let byEval = Eval.run prog (zip (arrayVars prog) arrays) (zip (wordVars prog) [indexByteArray pa (at + i) | i <- [0 .. n - 1]])
       in case mode of
            ByC -> C.exec c arrays params
            Checked -> do
              a <- try byEval
              b <- try (C.exec c arrays params)
              case (a, b) of
                (Right x, Right y) -> do
                  -- (a total by a function on Floats may be grouped differently
                  -- by each, and its result differ in its last bits: not compared)
                  same <- if floatTotals (top prog) then pure True else sameOutput x y
                  unless same (fail ("Loop.IR: the evaluator and the C backend disagree on\n" ++ pretty prog))
                  pure y
                (Left Refused, Left Refused) -> refuse
                (Left Refused, Right _) -> fail ("Loop.IR: only the evaluator abandoned\n" ++ pretty prog)
                (Right _, Left Refused) -> fail ("Loop.IR: only the C backend abandoned\n" ++ pretty prog)
            _ -> byEval

-- | Whether a block has a total that may be grouped in any order (a
-- 'Scan', a 'Reduce', a 'Fold') by a function on Floats.
floatTotals :: Block -> Bool
floatTotals = \case
  Then' s _ rest -> stmt s || floatTotals rest
  End' (Finish cs) -> any (\case IR.Reduce t -> floats t; IR.Fold t -> floats t; IR.Exited _ -> False) cs
  End' (Results _) -> False
  where
    stmt = \case
      IR.Scan t -> floats t
      Nested _ _ body -> floatTotals body
      _ -> False
    floats t = any (planUsesFloat . lamPlan) (combine t)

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

-- | A scatter of so many pairs, the indices from a place in an array of
-- Nats and each word of the values from a place in an array of its own:
-- by a kernel ('scatterFrom') where the function, the destination and
-- the values have one; else by the function's plan, a pair at a time
-- ('planScatterWith'), whatever the arrays' elements are stored in.
-- Refuses a function that doesn't plan, or an index out of bounds (the
-- slow path's, which raises as it should).
scatterAny :: Val -> MPrimArr -> VShape -> (MPrimArr, Int) -> [(MPrimArr, Int)] -> Int -> IO Result
scatterAny f dst sh (is, io) xcols n = do
  byKernel <- case xcols of
    [(xs, xo)] -> do
      dk <- P.kind dst
      xk <- P.kind xs
      -- (the kernels' arrays are of words)
      plain <- and <$> mapM P.wide [dst, xs, is]
      if plain && dk /= Bits && xk == dk
        then either (\Refused -> Nothing) Just <$> try (scatterFrom f dst (is, io) (xs, xo) n)
        else pure Nothing
    _ -> pure Nothing
  case byKernel of
    Just r -> pure r
    Nothing ->
      planScatterWith f dst (is, io) sh xcols n >>= \case
        Just (True, write) -> pure (RWrite 0 write)
        _ -> refuse

-- | A scatter of so many pairs, the indices and the values from places
-- in arrays: the builtin scatterWith's check and kernel, when the run's
-- writes are.
scatterFrom :: Val -> MPrimArr -> (MPrimArr, Int) -> (MPrimArr, Int) -> Int -> IO Result
scatterFrom f dst (is, io) (xs, xo) n = do
  size <- P.size dst
  none <- P.new Nats 0
  let kernel src so idx at k =
        kernelScatterWith f dst 0 src so idx at k >>= \case
          True -> pure True
          False -> lambdaScatterWith f dst 0 src so idx at k
  ready <- kernel xs 0 none 0 0
  unless ready refuse
  inside <- Ops.runCheck (Ops.indicesBelow "Loop.Sink.scatterWith" is (fromIntegral io) (fromIntegral n) (fromIntegral size))
  either (const refuse) pure inside
  pure (RWrite 0 (() <$ kernel xs xo is io n))

-- | A sink's result when its buffer is arrays' slices: a scatter reads
-- them where they are (unless it writes one of them); another sink has
-- them copied.
fromSlices :: Eval.Output -> Node Val -> SinkOut -> V -> ([(MPrimArr, Int)], Int) -> IO Result
fromSlices out sk so b (cols, n) = case (nodeOp sk, cols) of
  (Scatter f dst _ _, (is, io) : xcols@(_ : _))
    | OutAppend _ sh <- so,
      not (any (P.sameMPrimArr dst . fst) ((is, io) : xcols)) -> do
        ik <- P.kind is
        if ik == Nats then scatterAny f dst sh (is, io) xcols n else copied
  _ -> copied
  where
    copied = do
      cs <- forM cols \(a, at) -> do
        c <- P.newUninit Nats (max 1 n)
        c <$ copyWords c 0 a at n
      fl <- P.newUninit Nats 1
      result out {Eval.buffers = Map.insert b (Eval.BufOut cs fl n True (True <$)) (Eval.buffers out)} sk so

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
      let Eval.BufOut cols fl n whole _ = buffer b
      col <- one cols
      size <- P.size dst
      -- (out of bounds: the slow path's, which raises as it should)
      when (fromIntegral off > size || n > size - fromIntegral off) refuse
      let o = fromIntegral off
          write
            | whole = storeWords dst o col 0 n
            | otherwise = forM_ [0 .. n - 1] \j -> do
                here <- P.readWord fl j
                when (here /= 0) $ P.readWord col j >>= P.putElem dst (o + j)
      pure (RWrite (fromIntegral n) write)
    _ -> refuse
  OutAppend b sh -> case nodeOp sk of
    Collect _ _ -> do
      let Eval.BufOut cols _ n _ done = buffer b
      col <- one cols
      pure case sh of
        VWord (Just WBool) -> RCollectBits col n done
        _ -> RCollect col n done
    -- the pairs of key and value, grouped by key after the run (a value
    -- of one word)
    Partition kv dst _ -> do
      let Eval.BufOut cols _ n _ _ = buffer b
      let k = case kv of Val u _ -> fromIntegral u
      case (cols, sh) of
        ([keys, vals], VTuple [_, VWord _]) ->
          partitionWords k dst keys vals n >>= \case
            Just (counts, write) -> pure (RPartition counts write)
            Nothing -> refuse
        _ -> refuse
    CollectBoxed _ -> do
      let Eval.BufOut cols _ n _ _ = buffer b
      unless (boxable sh) refuse
      vals <- forM [0 .. n - 1] \j -> do
        ws <- mapM (\c -> P.readWord c j) cols
        maybe refuse (pure . fst) (boxV sh ws)
      pure (RBoxed vals)
    -- the pairs of index and value, applied in order when the run's
    -- writes are
    Scatter f dst _ _ -> do
      let Eval.BufOut cols _ n _ _ = buffer b
      case cols of
        is : xs@(_ : _) -> do
          -- (a value that is one word of the destination's kind: the
          -- kernels take it as an array of that kind)
          dk <- P.kind dst
          case (xs, sh) of
            ([x], VWord _) | dk /= Bits -> P.retag dk x
            _ -> pure ()
          scatterAny f dst sh (is, 0) [(x, 0) | x <- xs] n
        _ -> refuse
    _ -> refuse
  where
    buffer b = fromMaybe (error "Loop.IR.Walk: no such buffer") (Map.lookup b (Eval.buffers out))
    one = \case
      [c] -> pure c
      _ -> refuse
