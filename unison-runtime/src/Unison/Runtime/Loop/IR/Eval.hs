{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | What a program of the one IR means
-- ("Unison.Runtime.Loop.IR"): an evaluator written to be
-- plainly right, not fast. A block is run over one segment at a time, each
-- variable an array of the segment's slots; a 'Nested' statement runs its
-- body once for each slot's segment; the totals are the C routines that
-- define the orders of reduce and scan (plan.c), given a whole segment.
--
-- Backends and rewrites are tested against this.
module Unison.Runtime.Loop.IR.Eval
  ( Output (..),
    BufOut (..),
    run,
  )
where

import Data.List (transpose)
import Control.Monad (forM, forM_, unless, when)
import Data.IORef
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Primitive.ByteArray (MutableByteArray (..))
import Data.Set qualified as Set
import Data.Vector qualified as V
import Data.Word (Word64)
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray, withArray)
import Foreign.Ptr (Ptr)
import GHC.Exts (MutableArray#, MutableByteArray#, RealWorld)
import Unison.ABT.Normalized qualified as ABTN
import Unison.Runtime.Loop.IR
import Unison.Runtime.Loop.IR.Values (refuse)
import Unison.Runtime.PrimitiveArray (Kind (..), MPrimArr (..))
import Unison.Runtime.PrimitiveArray qualified as P
import Unison.Runtime.PrimitiveArray.Lambda
  ( Arg (..),
    Encoded (..),
    Lam (..),
    encodeLam,
    freeEncoded,
    lamPassthrough,
    planBits,
    runEncoded,
  )
import Unison.Runtime.PrimitiveArray.Ops qualified as Ops

-- | What a run gives: the words of the program's 'Results', and each
-- buffer.
data Output = Output
  { results :: [Word64],
    buffers :: Map.Map V BufOut
  }

-- | A buffer after the run: its slots' words (an array for each word of a
-- slot), how many slots it holds, and for a buffer of 'Store's, whether
-- each slot is present (a word, 0 or 1).
data BufOut = BufOut
  { columns :: [MPrimArr],
    flags :: MPrimArr,
    count :: Int,
    -- | whether every slot is present
    full :: Bool,
    -- | what whoever reads the columns for the last time reads them in:
    -- their memory can be another run's afterwards, so it runs what it is
    -- given once, and gives False, having run nothing, if asked again
    reading :: IO () -> IO Bool
  }

-- | A variable's values over a segment: an array of words, a Bits array,
-- or one value for every slot (a constant, or a variable of an enclosing
-- block).
data Col = CW MPrimArr | CB MPrimArr | KW !Word64 | KB !Bool

data Buf = Buf
  { bWidth :: Int,
    bCols :: IORef [MPrimArr],
    bFlags :: IORef MPrimArr,
    bCount :: IORef Int,
    bCap :: IORef Int
  }

data Ev = Ev
  { evArrays :: Map.Map V MPrimArr,
    evBufs :: Map.Map V Buf,
    -- | where each total that carries on from a segment to the next (a
    -- 'reach' of 1) has got to: by the first variable it defines, or, a
    -- close, by its place in its 'Finish' and what it reads
    evCarried :: IORef (Map.Map String [Word64]),
    -- | for the first variable a carried reduction defines in the
    -- enclosing block: its name there. (A reduction carried from segment
    -- to segment keeps its elements so far, and the close that ends it
    -- reduces them: reduce's order is by an element's place in the whole.)
    evCloseOf :: IORef (Map.Map V String),
    -- | for the variable of a close that passes a carried reduction on
    -- (a reach of -2): the variable it reads
    evPassed :: IORef (Map.Map V V),
    -- | in a block that is run a slot at a time ('sequential'): the
    -- slot's number, which the statements are run for as a segment of one
    -- slot
    evBase :: IORef Int,
    -- | set for a statement of such a block: a loop that is one, run
    -- again for each slot, doesn't start its body's carried totals again
    evNoReset :: IORef Bool,
    -- | set for a statement of a block that is run a slot at a time
    -- though it has no carried variable (a loop with no last slot): its
    -- running totals go on from slot to slot
    evBySlot :: IORef Bool,
    -- | set when a loop run a slot at a time has left at a 'Leave' that
    -- ends enclosing loops' segments too: how many of them
    evOut :: IORef Int,
    -- | for a block run a slot at a time: how long its segment is
    evSlots :: IORef Int
  }

-- | Runs a program on its arrays. Throws 'Blocks.Refused' where a 'Check'
-- fails or a plan's step does.
run :: Program -> [(V, MPrimArr)] -> [(V, Word64)] -> IO Output
run (Program ins blk) arrays params = do
  bufs <- forM [(v, k) | (v, InBuffer k) <- ins] \(v, k) -> do
    cols <- mapM (const (P.newUninit Nats 16)) [1 .. k]
    fl <- P.newUninit Nats 16
    (v,) <$> (Buf k <$> newIORef cols <*> newIORef fl <*> newIORef 0 <*> newIORef 16)
  ev <- Ev (Map.fromList arrays) (Map.fromList bufs) <$> newIORef Map.empty <*> newIORef Map.empty <*> newIORef Map.empty <*> newIORef 0 <*> newIORef False <*> newIORef False <*> newIORef 0 <*> newIORef 0
  rs <- block ev (Map.fromList [(v, KW w) | (v, w) <- params]) 1 blk
  outs <- forM bufs \(v, b) -> do
    cols <- readIORef (bCols b)
    fl <- readIORef (bFlags b)
    n <- readIORef (bCount b)
    fs <- forM [0 .. n - 1] (P.readWord fl)
    pure (v, BufOut cols fl n (all (/= 0) fs) (True <$))
  pure (Output rs (Map.fromList outs))

-- | Runs a block over a segment of n slots: what its ending gives (a
-- loop's body: each close's words; the program: its results).
block :: Ev -> Map.Map V Col -> Int -> Block -> IO [Word64]
block ev env n = \case
  Then' s vs rest -> do
    cols <- stmt ev env n vs s
    block ev (foldr (uncurry Map.insert) env (zip vs cols)) n rest
  End' (Finish cs) -> concat <$> mapM (\(i, c) -> close ev env n i c) (zip [0 :: Int ..] cs)
  End' (Results as) -> forM as \a -> case atom env a of
    CW arr -> P.readWord arr 0
    CB arr -> (\b -> if b then 1 else 0) <$> P.readBit arr 0
    KW w -> pure w
    KB b -> pure (if b then 1 else 0)

-- | Runs a block that is run a slot at a time ('sequential') over a
-- segment of up to n slots: each slot's statements as a segment of one
-- slot, with what the slot before gave for the carried variables; it ends
-- after the slot where a 'Leave''s Boolean is true. Then its ending, over
-- every variable's values at the slots run.
slots :: Ev -> Map.Map V Col -> Int -> Block -> IO [Word64]
slots ev env0 n blk = do
  -- (the segment starts: what the loops in it carry from a segment to the
  -- next starts again, and so do its own running totals)
  let inner = \case
        Then' (Nested _ _ body) _ rest -> carriedIn body ++ inner rest
        Then' (Scan t) vs rest | reach t == 0 -> carriedStmt vs : inner rest
        Then' (ScanLeft t) vs rest | reach t == 0 -> carriedStmt vs : inner rest
        Then' _ _ rest -> inner rest
        End' _ -> []
      bySlot = True
  modifyIORef' (evCarried ev) (\m -> foldr Map.delete m (inner blk))
  columns <- newIORef (Map.empty :: Map.Map V [Either Word64 Bool])
  outward <- newIORef (0 :: Int)
  -- (each Until's: whether a slot before had its Boolean true)
  passed <- newIORef (Map.empty :: Map.Map V Bool)
  -- (the variables carried over enclosing loops)
  over <- newIORef (Set.empty :: Set.Set V)
  let one c = case c of
        CB _ -> Right <$> boolAt c 0
        KB b -> pure (Right b)
        _ -> Left <$> wordAt c 0
      colOf = either KW KB
      -- a slot: what the carried variables are at the next, whether the
      -- segment ends with it, and whether it ended before it
      slot i carried = do
        writeIORef (evBase ev) i
        nexts <- newIORef Map.empty
        left <- newIORef False
        gone <- newIORef False
        mine <- newIORef []
        let record vs vals = modifyIORef' mine (zip vs vals ++)
            go env = \case
              Then' (Carried r as) vs rest -> do
                vals <- forM (zip vs as) \(v, (t, a)) -> case Map.lookup v carried of
                  Just x | i > 0 -> pure x
                  -- (carried over enclosing loops: what the segment
                  -- before left, if one under this segment of theirs did)
                  _ ->
                    (if r > 0 then Map.lookup (carriedVar v) <$> readIORef (evCarried ev) else pure Nothing) >>= \case
                      Just [w] -> pure (if t == TBool then Right (w /= 0) else Left w)
                      _ -> one (atom env a)
                when (r > 0) $ forM_ (zip vs vals) \(v, x) -> do
                  modifyIORef' over (Set.insert v)
                  modifyIORef' (evCarried ev) (Map.insert (carriedVar v) [either id (\b' -> if b' then 1 else 0) x])
                record vs vals
                go (foldr (\(v, x) -> Map.insert v (colOf x)) env (zip vs vals)) rest
              Then' (Next ps) _ rest -> do
                forM_ ps \(v, a) -> case v of
                  Var u -> do
                    x <- one (atom env a)
                    modifyIORef' nexts (Map.insert u x)
                    kept <- Set.member u <$> readIORef over
                    when kept (modifyIORef' (evCarried ev) (Map.insert (carriedVar u) [either id (\b' -> if b' then 1 else 0) x]))
                  _ -> error "Loop.IR.Eval: a Next of no variable"
                go env rest
              Then' (Until a) [v] rest -> do
                before <- Map.findWithDefault False v <$> readIORef passed
                hit <- boolAt (atom env a) 0
                when hit (modifyIORef' passed (Map.insert v True))
                record [v] [Right (not before)]
                go (Map.insert v (KB (not before)) env) rest
              Then' (Leave u h o) _ rest -> do
                live <- boolAt (atom env u) 0
                done <- boolAt (atom env h) 0
                when (not live || done) (modifyIORef' outward (max o))
                if not live
                  then writeIORef gone True
                  else when done (writeIORef left True) >> go env rest
              Then' s vs rest -> do
                writeIORef (evNoReset ev) True
                writeIORef (evBySlot ev) bySlot
                writeIORef (evSlots ev) n
                cols <- stmt ev env 1 vs s
                writeIORef (evNoReset ev) False
                writeIORef (evBySlot ev) False
                writeIORef (evBase ev) i
                vals <- mapM one cols
                record vs vals
                go (foldr (uncurry Map.insert) env (zip vs cols)) rest
              End' _ -> pure ()
        go env0 blk
        wasGone <- readIORef gone
        unless wasGone do
          rs <- readIORef mine
          modifyIORef' columns (\m -> foldr (\(v, x) -> Map.insertWith (++) v [x]) m rs)
        -- (a loop in the slot left for good, and this loop's segment ends
        -- with the slot)
        fromInside <- readIORef (evOut ev)
        writeIORef (evOut ev) 0
        when (fromInside > 0) (modifyIORef' outward (max (fromInside - 1)) >> writeIORef left True)
        (,,) <$> readIORef nexts <*> readIORef left <*> pure wasGone
      loop i carried
        | i >= n = pure i
        | otherwise = do
            (next, left, gone) <- slot i carried
            if gone then pure i else if left then pure (i + 1) else loop (i + 1) (Map.union next carried)
  ran <- loop 0 Map.empty
  writeIORef (evBase ev) 0
  cols <- readIORef columns
  -- (a slot's values were put before the earlier slots')
  full <- forM (Map.toList cols) \(v, xs) -> do
    let ys = reverse xs
    c <- case ys of
      Right _ : _ -> do
        arr <- P.new Bits (max 1 ran)
        forM_ (zip [0 ..] ys) \(i, y) -> P.writeBit arr i (either (/= 0) id y)
        pure (CB arr)
      _ -> do
        arr <- P.newUninit Nats (max 1 ran)
        forM_ (zip [0 ..] ys) \(i, y) -> P.writeWord arr i (either id (\b -> if b then 1 else 0) y)
        pure (CW arr)
    pure (v, c)
  -- (no slot ran: every variable of the block is of no slots)
  none <- P.newUninit Nats 1
  let defined = \case
        Then' _ vs rest -> vs ++ defined rest
        End' _ -> []
      env = foldr (uncurry Map.insert) (foldr (\v -> Map.insert v (CW none)) env0 (if ran == 0 then defined blk else [])) full
      ending = \case
        Then' _ _ rest -> ending rest
        End' e -> e
  rs <- case ending blk of
    Finish cs -> concat <$> mapM (\(i, c) -> close ev env ran i c) (zip [0 :: Int ..] cs)
    Results _ -> error "Loop.IR.Eval: the program's block, run a slot at a time"
  rs <$ (readIORef outward >>= writeIORef (evOut ev))

atom :: Map.Map V Col -> Atom V -> Col
atom env = \case
  Var v -> fromMaybe (error ("Loop.IR.Eval: unbound " ++ show v)) (Map.lookup v env)
  Lit w -> KW w
  LitB b -> KB b

wordAt :: Col -> Int -> IO Word64
wordAt c i = case c of
  CW arr -> P.readWord arr i
  KW w -> pure w
  CB arr -> (\b -> if b then 1 else 0) <$> P.readBit arr i
  KB b -> pure (if b then 1 else 0)

boolAt :: Col -> Int -> IO Bool
boolAt c i = case c of
  CB arr -> P.readBit arr i
  KB b -> pure b
  CW arr -> (/= 0) <$> P.readWord arr i
  KW w -> pure (w /= 0)

-- | The column as an array of n words.
wordsOf :: Int -> Col -> IO MPrimArr
wordsOf n = \case
  CW arr -> pure arr
  c -> do
    arr <- P.newUninit Nats (max 1 n)
    forM_ [0 .. n - 1] \i -> P.writeWord arr i =<< wordAt c i
    pure arr

-- | The column as a Bits array of n bits.
bitsOf :: Int -> Col -> IO MPrimArr
bitsOf n = \case
  CB arr -> pure arr
  c -> do
    arr <- P.new Bits (max 1 n)
    forM_ [0 .. n - 1] \i -> P.writeBit arr i =<< boolAt c i
    pure arr

words' :: Int -> (Int -> IO Word64) -> IO Col
words' n f = do
  arr <- P.newUninit Nats (max 1 n)
  forM_ [0 .. n - 1] \i -> P.writeWord arr i =<< f i
  pure (CW arr)

bools :: Int -> (Int -> IO Bool) -> IO Col
bools n f = do
  arr <- P.new Bits (max 1 n)
  forM_ [0 .. n - 1] \i -> P.writeBit arr i =<< f i
  pure (CB arr)

-- | Runs a statement over a segment: the columns of what it defines.
-- | A carried total's name ('evCarried').
carriedStmt :: [V] -> String
carriedStmt vs = "s" ++ concatMap show (take 1 vs)

-- | A carried variable's name there: one carried over enclosing loops.
carriedVar :: V -> String
carriedVar v = "k" ++ show v

carriedClose :: Int -> Total V -> String
carriedClose i t = "c" ++ show i ++ concat [case a of Var v -> show v; Lit w -> show w; LitB b -> show b | a <- inputs t ++ [present t]]

-- | The carried totals that start again when the loop a body is of starts
-- a segment: the body's own with a reach of 1, those of the loops in it
-- with a reach of 2, and so on.
carriedIn :: Block -> [String]
carriedIn = go 1
  where
    go :: Int -> Block -> [String]
    go d = \case
      Then' (Carried r _) vs rest | r == d -> map carriedVar vs ++ go d rest
      Then' (Scan t) vs rest | reach t == d -> carriedStmt vs : go d rest
      Then' (ScanLeft t) vs rest | reach t == d -> carriedStmt vs : go d rest
      Then' (Nested _ _ body) _ rest -> go (d + 1) body ++ go d rest
      Then' _ _ rest -> go d rest
      End' (Finish cs) -> [carriedClose i t | (i, c) <- zip [0 ..] cs, let t = case c of Fold t' -> t'; Reduce t' -> t', reach t == d]
      End' (Results _) -> []

closesIn :: Block -> [(Int, Total V)]
closesIn = \case
  Then' _ _ rest -> closesIn rest
  End' (Finish cs) -> [(i, case c of Fold t -> t; Reduce t -> t) | (i, c) <- zip [0 ..] cs]
  End' (Results _) -> []

-- | Where a total starts from: its starting value, or, carried, where it
-- had got to.
startOf :: Ev -> String -> Total V -> [Word64] -> IO [Word64]
startOf ev name t zs = do
  bySlot <- readIORef (evBySlot ev)
  if reach t == 0 && not bySlot
    then pure zs
    else fromMaybe zs . Map.lookup name <$> readIORef (evCarried ev)

-- | A carried total that is told to start again at this segment does.
renew :: Ev -> Map.Map V Col -> String -> Total V -> IO ()
renew ev env name t = case anew t of
  Just a | reach t > 0 -> do
    again <- boolAt (atom env a) 0
    -- (at the segment's start: a loop run a slot at a time is at its
    -- first slot)
    first <- (== 0) <$> readIORef (evBase ev)
    when (again && first) (modifyIORef' (evCarried ev) (Map.delete name))
  _ -> pure ()

keep :: Ev -> String -> Total V -> [Word64] -> IO ()
keep ev name t ws = do
  bySlot <- readIORef (evBySlot ev)
  when (reach t > 0 || bySlot) (modifyIORef' (evCarried ev) (Map.insert name ws))

stmt :: Ev -> Map.Map V Col -> Int -> [V] -> Stmt V Block -> IO [Col]
stmt ev env n defined s0 = do
  bySlotNow <- readIORef (evBySlot ev)
  stmtIn bySlotNow ev env n defined s0

stmtIn :: Bool -> Ev -> Map.Map V Col -> Int -> [V] -> Stmt V Block -> IO [Col]
stmtIn bySlotNow ev env n defined = \case
  Let _ e -> (: []) <$> expr e
  Check p ok -> do
    forM_ [0 .. n - 1] \i -> do
      here <- boolAt (at p) i
      good <- boolAt (at ok) i
      when (here && not good) refuse
    pure []
  Nested len open body -> do
    let k = defines (Nested len open body)
        free = ABTN.freeVars body
    outs <- mapM (const (P.newUninit Nats (max 1 n))) [1 .. k]
    -- (this block's segment starts: what its loop's body carries from a
    -- segment to the next starts again. Not where the statement is run
    -- again for each slot of a block run a slot at a time)
    skip <- readIORef (evNoReset ev)
    writeIORef (evNoReset ev) False
    unless skip (modifyIORef' (evCarried ev) (\m -> foldr Map.delete m (carriedIn body)))
    base <- readIORef (evBase ev)
    writeIORef (evBase ev) 0
    writeIORef (evBySlot ev) False
    -- (which close each variable is of)
    let closes = closesIn body
        heads cs ws = case cs of
          (i, t) : more -> (take 1 ws, carriedClose i t) : heads more (drop (length (initial t)) ws)
          [] -> []
    modifyIORef' (evCloseOf ev) (\m -> foldr (\(ws, name) mm -> foldr (\w -> Map.insert w name) mm ws) m (heads closes defined))
    -- (a close that passes a carried reduction on: what it reads)
    let passes cs ws = case cs of
          (_, t) : more -> [(w, v) | reach t == -2, w <- take 1 ws, Var v <- take 1 (inputs t)] ++ passes more (drop (length (initial t)) ws)
          [] -> []
    modifyIORef' (evPassed ev) (\m -> foldr (uncurry Map.insert) m (passes closes defined))
    forM_ [0 .. n - 1] \j -> do
      o <- boolAt (at open) j
      -- (no segment: what the loop defines is of no use there, and is 0)
      unless o (forM_ outs \arr -> P.writeWord arr j 0)
      when o do
        l <- fromIntegral <$> wordAt (at len) j
        -- the enclosing slot's values, for the variables the body reads
        env' <-
          Map.fromList <$> forM (Set.toList free) \v -> case Map.lookup v env of
            Just c@(CW _) -> (v,) . KW <$> wordAt c j
            Just c@(CB _) -> (v,) . KB <$> boolAt c j
            Just c -> pure (v, c)
            -- (an array or a buffer: an input, not a column)
            Nothing -> pure (v, KW 0)
        -- (a slot at a time: a block with carried variables, and a loop
        -- with no last slot, which a Leave ends)
        -- (and a loop that leaves: what follows its Leave is written
        -- for the slots before it leaves)
        let leaving = \case
              Then' (Leave {}) _ _ -> True
              Then' _ _ rest -> leaving rest
              End' _ -> False
        rs <- if sequential body || l >= 2 ^ (62 :: Int) || leaving body then slots ev env' l body else block ev env' l body
        forM_ (zip outs rs) \(arr, w) -> P.writeWord arr j w
    writeIORef (evBase ev) base
    writeIORef (evBySlot ev) bySlotNow
    -- (a loop with a length runs on: its other segments leave as they
    -- start)
    unless skip (writeIORef (evOut ev) 0)
    pure (map CW outs)
  -- a scan carried from one of its segment's loops to the next: each
  -- slot's value by its place in the segment. What is kept from one of the segment's loops to the next:
  -- the place of the block of 8 being filled, the running value before
  -- it, and the block's elements so far.
  Scan t | reach t > 0 || bySlotNow -> do
    let k = length (initial t)
        name = carriedStmt defined
    zs <- mapM (\a -> wordAt (at a) 0) (initial t)
    srcs <- inputsWithZ zs t
    new <- forM [0 .. n - 1] \i -> mapM (\src -> P.readWord src i) srcs
    renew ev env name t
    st0 <- if reach t > 0 || bySlotNow then Map.lookup name <$> readIORef (evCarried ev) else pure Nothing
    let chunks = \case
          [] -> []
          ws -> take k ws : chunks (drop k ws)
        (pos0, c0, pending) = case st0 of
          Just (p : rest) -> (fromIntegral p :: Int, take k rest, chunks (drop k rest))
          _ -> (0, zs, [])
        allE = pending ++ new
        full = (length allE `div` 8) * 8
        rest = drop full allE
        -- some elements scanned from a running value: each one's output,
        -- and the last (the scan's own order: blocks of 8, and a last
        -- block of fewer the tree as far as it goes)
        scanRun c es
          | null es = pure ([], c)
          | otherwise = do
              let m = length es
              -- (each word of the elements, a column)
              ss' <- forM (take k (transpose es ++ repeat [])) \col -> do
                arr <- P.newUninit Nats m
                arr <$ forM_ (zip [0 ..] col) \(i, w) -> P.writeWord arr i w
              ds' <- mapM (const (P.newUninit Nats m)) [1 .. k]
              withFn env (combine t) (captured t) \plans scs pass kk caps ncaps ->
                withArray c \carry ->
                  withArray (replicate k 0) \soffs ->
                    withArray (replicate k 0) \doffs -> do
                      P.ArrList ss <- P.arrList (head' ss') ss'
                      P.ArrList ds <- P.arrList (head' ds') ds'
                      ok <- c_scan_tuple plans scs pass kk caps ncaps carry ss soffs ds doffs (fromIntegral m)
                      when (ok == 0) refuse
              os <- forM [0 .. m - 1] \i -> mapM (\d -> P.readWord d i) ds'
              pure (os, last os)
    (o1, c1) <- scanRun c0 (take full allE)
    (o2, _) <- scanRun c1 rest
    let outs = drop (length pending) (o1 ++ o2)
        (pos', c', pending') = (pos0 + full, c1, rest)
    dsts <- mapM (const (P.newUninit Nats (max 1 n))) [1 .. k]
    forM_ (zip [0 ..] outs) \(i, o) -> forM_ (zip dsts o) \(d, w) -> P.writeWord d i w
    when (n > 0) (keep ev name t (fromIntegral pos' : c' ++ concat pending'))
    pure (map CW dsts)
  Scan t -> do
    let k = length (initial t)
        name = carriedStmt defined
    zs <- mapM (\a -> wordAt (at a) 0) (initial t)
    renew ev env name t
    from <- startOf ev name t zs
    srcs <- inputsWithZ zs t
    dsts <- mapM (const (P.newUninit Nats (max 1 n))) [1 .. k]
    when (n > 0) $
      withFn env (combine t) (captured t) \plans scs pass kk caps ncaps ->
        withArray from \carry ->
          withArray (replicate k 0) \soffs ->
            withArray (replicate k 0) \doffs -> do
              P.ArrList ss <- P.arrList (head' srcs) srcs
              P.ArrList ds <- P.arrList (head' dsts) dsts
              ok <- c_scan_tuple plans scs pass kk caps ncaps carry ss soffs ds doffs (fromIntegral n)
              when (ok == 0) refuse
              -- (the running value at the last slot)
              keep ev name t =<< mapM (\d -> P.readWord d (n - 1)) dsts
    pure (map CW dsts)
  ScanLeft t -> do
    let k = length (initial t)
        name = carriedStmt defined
    zs <- mapM (\a -> wordAt (at a) 0) (initial t)
    renew ev env name t
    from <- startOf ev name t zs
    xs <- mapM (wordsOf n . at) (inputs t)
    mask <- bitsOf n (at (present t))
    dsts <- mapM (const (P.newUninit Nats (max 1 n))) [1 .. k]
    when (n > 0) $ foldTuple env t from xs mask n (Just dsts) >>= keep ev name t
    pure (map CW dsts)
  Until a -> do
    seen <- newIORef False
    c <- bools n \i -> do
      before <- readIORef seen
      hit <- boolAt (at a) i
      when hit (writeIORef seen True)
      pure (not before)
    pure [c]
  -- (of a block run a slot at a time: 'slots')
  Carried {} -> error "Loop.IR.Eval: a Carried of a block not run a slot at a time"
  Next _ -> pure []
  -- (a hint for a loop: nothing to work out)
  Leave {} -> pure []
  Piece _ _ -> pure []
  Note _ -> pure []
  Emit sink ws p -> do
    cols <- mapM (wordsOf n . at) ws
    case sink of
      Store v -> do
        let b = buf v
        forM_ [0 .. n - 1] \i -> do
          here <- boolAt (at p) i
          row <- mapM (\c -> P.readWord c i) cols
          push b row here
      Append v -> do
        let b = buf v
        forM_ [0 .. n - 1] \i -> do
          here <- boolAt (at p) i
          when here do
            row <- mapM (\c -> P.readWord c i) cols
            push b row True
      StoreAt v off -> do
        let arr = arrayOf v
        o <- (+) <$> (fromIntegral <$> wordAt (at off) 0) <*> readIORef (evBase ev)
        forM_ [0 .. n - 1] \i -> do
          here <- boolAt (at p) i
          when here $ case cols of
            [c] -> P.putElem arr (o + i) =<< P.readWord c i
            _ -> error "Loop.IR.Eval: a store of one word"
    pure []
  where
    at = atom env
    buf v = fromMaybe (error "Loop.IR.Eval: not a buffer") (Map.lookup v (evBufs ev))
    arrayOf v = fromMaybe (error "Loop.IR.Eval: not an array") (Map.lookup v (evArrays ev))
    -- each word of the inputs, with the starting value where a slot isn't
    -- present
    inputsWithZ zs t =
      forM (zip zs (inputs t)) \(z, x) -> do
        arr <- P.newUninit Nats (max 1 n)
        forM_ [0 .. n - 1] \i -> do
          here <- boolAt (at (present t)) i
          P.writeWord arr i =<< if here then wordAt (at x) i else pure z
        pure arr
    expr = \case
      Apply lam as -> do
        e <- encodeLam lam
        let bits = planBits (lamPlan lam)
        out <- if bits then P.new Bits (max 1 n) else P.newUninit Nats (max 1 n)
        args <- forM as \a -> case at a of
          CW arr -> pure (AVec arr 0)
          KW w -> pure (AScalar w)
          -- (a plan's arguments are words)
          c -> AScalar <$> wordAt c 0
        r <- if n == 0 then pure 0 else runEncoded (encProg e) (encScratch e) args out 0 n
        freeEncoded e
        when (r < n) refuse
        pure (if bits then CB out else CW out)
      And a b -> bools n \i -> (&&) <$> boolAt (at a) i <*> boolAt (at b) i
      Or a b -> bools n \i -> (||) <$> boolAt (at a) i <*> boolAt (at b) i
      Not a -> bools n \i -> not <$> boolAt (at a) i
      Select c a b -> words' n \i -> do
        t <- boolAt (at c) i
        if t then wordAt (at a) i else wordAt (at b) i
      Eq a b -> bools n \i -> (==) <$> wordAt (at a) i <*> wordAt (at b) i
      Lt a b -> bools n \i -> (<) <$> wordAt (at a) i <*> wordAt (at b) i
      ToWord a -> words' n \i -> (\b -> if b then 1 else 0) <$> boolAt (at a) i
      Truthy a -> bools n \i -> (/= 0) <$> wordAt (at a) i
      Index -> readIORef (evBase ev) >>= \base -> words' n (pure . fromIntegral . (+ base))
      Size v -> KW . fromIntegral <$> P.size (arrayOf v)
      Add a b -> words' n \i -> (+) <$> wordAt (at a) i <*> wordAt (at b) i
      LoadRun v base -> do
        let arr = arrayOf v
        size <- P.size arr
        from <- readIORef (evBase ev)
        words' n \i -> do
          j <- (+ (i + from)) . fromIntegral <$> wordAt (at base) i
          if j < 0 || j >= size
            then pure 0
            else P.getElem arr j
      LoadStep v base step -> do
        let arr = arrayOf v
        size <- P.size arr
        words' n \i -> do
          b <- wordAt (at base) i
          s <- wordAt (at step) i
          -- (as words: a run that 'Fits' doesn't wrap)
          from <- readIORef (evBase ev)
          let j = fromIntegral (b + fromIntegral (i + from) * s :: Word64) :: Int
          if j < 0 || j >= size
            then pure 0
            else P.getElem arr j
      Within base step len bound ->
        bools n \i -> do
          b <- wordAt (at base) i
          s <- wordAt (at step) i
          l <- wordAt (at len) i
          m <- wordAt (at bound) i
          let end = toInteger b + (toInteger l - 1) * toInteger (fromIntegral s :: Int64)
          pure (l == 0 || (b < m && l < 2 ^ (62 :: Int) && 0 <= end && end < toInteger m))
      Search v q -> do
        let arr = arrayOf v
        k <- P.kind arr
        size <- P.size arr
        let key = Ops.sortKey k
        words' n \i -> do
          x <- key <$> wordAt (at q) i
          let go lo m
                | m == 0 = pure (fromIntegral lo)
                | otherwise = do
                    let h = m `div` 2
                    e <- P.getElem arr (lo + h)
                    if key e < x then go (lo + h + 1) (m - h - 1) else go lo h
          go 0 size
      -- (a slot that isn't present can hold any index: out of bounds, 0)
      Load v ix -> do
        let arr = arrayOf v
        size <- P.size arr
        words' n \i -> do
          j <- fromIntegral <$> wordAt (at ix) i
          if j < 0 || j >= size
            then pure 0
            else P.getElem arr j

-- | A segment's value.
close :: Ev -> Map.Map V Col -> Int -> Int -> Close V -> IO [Word64]
close ev env n place = \case
  -- the end of a reduction a loop of this block carried from segment to
  -- segment: every element it has kept, reduced
  -- (it passes a carried reduction on: nothing of its own)
  Reduce t | reach t == -2 -> pure (map (const 0) (initial t))
  Reduce t | reach t < 0 -> do
    passed <- readIORef (evPassed ev)
    let source v = maybe v source (Map.lookup v passed)
    -- (no loop between ran: a reduction of no elements)
    name <- case inputs t of
      Var v : _ -> Map.lookup (source v) <$> readIORef (evCloseOf ev)
      _ -> refuse
    xs <- maybe [] (fromMaybe []) . (\m -> (`Map.lookup` m) <$> name) <$> readIORef (evCarried ev)
    zs <- mapM (\a -> wordAt (atom env a) 0) (initial t)
    -- (the elements kept, each of as many words as the value)
    let k = length zs
        m = length xs `div` max 1 k
        xv = V.fromList xs
    srcs <- forM [0 .. k - 1] \g -> do
      src <- P.newUninit Nats (max 1 m)
      src <$ forM_ [0 .. m - 1] \i -> P.writeWord src i (xv V.! (i * k + g))
    withFn env (combine t) (captured t) \plans scs pass kk caps ncaps ->
      withArray zs \zp ->
        withArray (replicate k 0) \offs ->
          allocaArray k \res -> do
            P.ArrList ss <- P.arrList (head' srcs) srcs
            ok <- c_reduce_tuple plans scs pass kk caps ncaps zp ss offs (fromIntegral m) res
            when (ok == 0) refuse
            peekArray k res
  -- a reduction carried from segment to segment (one word): its elements,
  -- kept for the close that ends it
  Reduce t | reach t > 0 -> do
    let name = carriedClose place t
    zs <- mapM (\a -> wordAt (atom env a) 0) (initial t)
    ws <- forM [0 .. n - 1] \i -> do
      here <- boolAt (atom env (present t)) i
      if here then mapM (\a -> wordAt (atom env a) i) (inputs t) else pure zs
    modifyIORef' (evCarried ev) (Map.insertWith (flip (++)) name (concat ws))
    pure (map (const 0) zs)
  Reduce t -> do
    let k = length (initial t)
    zs <- mapM (\a -> wordAt (atom env a) 0) (initial t)
    srcs <- forM (zip zs (inputs t)) \(z, x) -> do
      arr <- P.newUninit Nats (max 1 n)
      forM_ [0 .. n - 1] \i -> do
        here <- boolAt (atom env (present t)) i
        P.writeWord arr i =<< if here then wordAt (atom env x) i else pure z
      pure arr
    withFn env (combine t) (captured t) \plans scs pass kk caps ncaps ->
      withArray zs \zp ->
        withArray (replicate k 0) \offs ->
          allocaArray k \res -> do
            P.ArrList ss <- P.arrList (head' srcs) srcs
            ok <- c_reduce_tuple plans scs pass kk caps ncaps zp ss offs (fromIntegral n) res
            when (ok == 0) refuse
            peekArray k res
  Fold t -> do
    let name = carriedClose place t
    zs <- mapM (\a -> wordAt (atom env a) 0) (initial t)
    renew ev env name t
    from <- startOf ev name t zs
    xs <- mapM (wordsOf n . atom env) (inputs t)
    mask <- bitsOf n (atom env (present t))
    r <- foldTuple env t from xs mask n Nothing
    r <$ keep ev name t r

-- | A left fold over n slots from an accumulator, skipping slots not in
-- the mask; with outs, each slot's accumulator. The last accumulator.
foldTuple :: Map.Map V Col -> Total V -> [Word64] -> [MPrimArr] -> MPrimArr -> Int -> Maybe [MPrimArr] -> IO [Word64]
foldTuple env t zs xs mask n outs =
  withFn env (combine t) (captured t) \plans scs pass k caps ncaps ->
    allocaArray (length zs) \acc -> do
      pokeArray acc zs
      ok <- withArray (map (const 0) xs) \offs -> do
        P.ArrList ss <- P.arrList mask xs
        P.ArrList os <- P.arrList mask (fromMaybe [] outs)
        c_fold_tuple plans scs pass k caps ncaps acc ss offs (fromIntegral (length xs)) (arrOf mask) (fromIntegral n) (maybe 0 (const 1) outs) os
      when (ok == 0) refuse
      peekArray (length zs) acc

-- | The plans of a combining function as plan.c takes them.
withFn :: Map.Map V Col -> [Lam] -> [Atom V] -> (Ptr (Ptr Int64) -> Ptr (Ptr ()) -> Ptr Int64 -> Int64 -> Ptr Word64 -> Int64 -> IO a) -> IO a
withFn env ls capAtoms act = do
  es <- mapM encodeLam ls
  -- (the numbers the function captured: the program's, not the Lam's)
  caps <- mapM (\a -> wordAt (atom env a) 0) capAtoms
  r <- withArray (map encProg es) \plans ->
    withArray (map encScratch es) \scs ->
      withArray [maybe (-1) fromIntegral (lamPassthrough l) | l <- ls] \pass ->
        withArray caps \cp ->
          if null es then refuse else act plans scs pass (fromIntegral (length ls)) cp (fromIntegral (length caps))
  mapM_ freeEncoded es
  pure r

-- | Adds a slot to a buffer.
push :: Buf -> [Word64] -> Bool -> IO ()
push b row here = do
  n <- readIORef (bCount b)
  cap <- readIORef (bCap b)
  unless (n < cap) do
    let cap' = cap * 2
        grow arr = do
          arr' <- P.newUninit Nats cap'
          forM_ [0 .. n - 1] \i -> P.writeWord arr' i =<< P.readWord arr i
          pure arr'
    writeIORef (bCols b) =<< mapM grow =<< readIORef (bCols b)
    writeIORef (bFlags b) =<< grow =<< readIORef (bFlags b)
    writeIORef (bCap b) cap'
  cols <- readIORef (bCols b)
  fl <- readIORef (bFlags b)
  forM_ (zip cols row) \(c, w) -> P.writeWord c n w
  P.writeWord fl n (if here then 1 else 0)
  when (length row /= bWidth b) (error "Loop.IR.Eval: a slot of the wrong width")
  writeIORef (bCount b) (n + 1)

head' :: [MPrimArr] -> MPrimArr
head' = \case
  a : _ -> a
  [] -> error "Loop.IR.Eval: no arrays"

arrOf :: MPrimArr -> MutableByteArray# RealWorld
arrOf (MPrimArr (MutableByteArray a)) = a

type Arr = MutableByteArray# RealWorld

type Arrs = MutableArray# RealWorld (MutableByteArray# RealWorld)

foreign import ccall unsafe "unison_numeric_loop_reduce_tuple"
  c_reduce_tuple :: Ptr (Ptr Int64) -> Ptr (Ptr ()) -> Ptr Int64 -> Int64 -> Ptr Word64 -> Int64 -> Ptr Word64 -> Arrs -> Ptr Int64 -> Int64 -> Ptr Word64 -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_scan_tuple"
  c_scan_tuple :: Ptr (Ptr Int64) -> Ptr (Ptr ()) -> Ptr Int64 -> Int64 -> Ptr Word64 -> Int64 -> Ptr Word64 -> Arrs -> Ptr Int64 -> Arrs -> Ptr Int64 -> Int64 -> IO Int64

foreign import ccall unsafe "unison_numeric_loop_fold_tuple"
  c_fold_tuple :: Ptr (Ptr Int64) -> Ptr (Ptr ()) -> Ptr Int64 -> Int64 -> Ptr Word64 -> Int64 -> Ptr Word64 -> Arrs -> Ptr Int64 -> Int64 -> Arr -> Int64 -> Int64 -> Arrs -> IO Int64
