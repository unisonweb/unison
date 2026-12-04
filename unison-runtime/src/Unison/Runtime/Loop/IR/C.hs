{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | The C backend of the one IR (docs/design/numerics/loop-ir.md, section
-- 7): a program as the words that the interpreter in cbits/numeric/plan.c
-- reads, and runs of it.
--
-- A variable becomes a slot of its block, an atom two words, a statement
-- its kind, its length and its parts in order. One thing is decided here:
-- where compiled code is available, which statements of a block it takes
-- ("Unison.Runtime.Loop.IR.Kernel": runs of 'Let's as kernels, a total and
-- the statements only it reads as a stage); the interpreter then calls
-- the code in their place.
--
-- A program is compiled once and run many times: a run gives it its
-- parameters (the run's words) and its arrays.
module Unison.Runtime.Loop.IR.C
  ( Compiled,
    compile,
    exec,
    begin,
  )
where

import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import Control.Monad (forM, when)
import Data.IORef
import Data.Int (Int64)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Primitive.ByteArray (ByteArray (..), MutableByteArray (..))
import Unison.Runtime.Loop.IR.Survey (Words (..))
import Data.Set qualified as Set
import Data.Word (Word64)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrArray, withForeignPtr)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Unison.Runtime.Loop.IR.Kernel (Item (..), Kernel (..), TotalKind (..), kernel, kernelable, stage)
import Unison.Runtime.PrimArray.Fused (fusedAvailable, fusedLoop, fusedPending)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Ptr (Ptr, castFunPtrToPtr, ptrToIntPtr)
import GHC.Exts (ByteArray#, MutableArray#, MutableByteArray#, RealWorld)
import Unison.ABT.Normalized qualified as ABTN
import Unison.Runtime.Loop.IR.Values (refuse)
import Unison.Runtime.Loop.IR
import Unison.Runtime.Loop.IR.Eval (BufOut (..), Output (..))
import Unison.Runtime.PrimArray (Kind (..), MPrimArr (..))
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.PrimArray.Lambda
  ( Encoded (..),
    Lam (..),
    encodeLam,
    lamPassthrough,
    planBits,
  )

expAtoms :: Exp V -> [Atom V]
expAtoms e = stmtAtoms (Let TWord e :: Stmt V ())

-- | A program ready to run: what to make an instance of it from, and the
-- instances not in use. An instance is the interpreter's state for one
-- run at a time, with plans (and their scratch) of its own.
data Compiled = Compiled
  { cProgram :: Program,
    cBufs :: [(V, Int)],
    cIdle :: IORef [Instance]
  }

data Instance = Instance
  { iHandle :: Ptr (),
    -- | (kept while the instance is)
    _iWords :: ForeignPtr Int64,
    _iPlans :: [Encoded],
    _iConsts :: [ForeignPtr Word64],
    -- | the kernels that were being compiled when it was made (it runs
    -- their statements one by one): when one is ready, the instance is
    -- dropped for one that calls it
    iWaiting :: [[Int64]]
  }

-- | With UNISON_LOOP_IR_TRACE set, each kernel asked for is noted.
traceKernels :: Bool
traceKernels = unsafePerformIO (maybe False (const True) <$> lookupEnv "UNISON_LOOP_IR_TRACE")
{-# NOINLINE traceKernels #-}

compile :: Program -> IO Compiled
compile prog = Compiled prog [(v, k) | (v, InBuffer k) <- inputs' prog] <$> newIORef []

-- | An instance to run: one not in use, or a new one.
take' :: Compiled -> IO Instance
take' c =
  atomicModifyIORef' (cIdle c) (\case i : rest -> (rest, Just i); [] -> ([], Nothing)) >>= \case
    Just i -> pure i
    Nothing -> instantiate (cProgram c)

give :: Compiled -> Instance -> IO ()
give c i = do
  still <- and <$> mapM fusedPending (iWaiting i)
  if still
    then atomicModifyIORef' (cIdle c) \is -> (i : is, ())
    else c_free (iHandle i)

-- | Runs the program on a run's arrays (in the order of its array
-- inputs) and words (in the order of its word inputs). Throws
-- 'Blocks.Refused' if the run is abandoned.
exec :: Compiled -> [MPrimArr] -> Words -> IO Output
exec c arrays params@(Words (ByteArray words) at np)
  -- (no buffer to place: the run's start and its first batches at once)
  | null (cBufs c) = do
      i <- take' c
      let h = iHandle i
      dummy <- case arrays of
        a : _ -> pure a
        [] -> P.newUninit Nats 1
      P.ArrList list <- P.arrList dummy arrays
      let more r
            | r == 0 = c_run h list 64 >>= more
            | otherwise = pure r
      r <- more =<< c_exec h words (fromIntegral at) (fromIntegral np) list 64
      if r < 0
        then give c i >> refuse
        else do
          n <- c_nresults h
          rs <- forM [0 .. n - 1] (c_result h)
          give c i
          pure (Output rs Map.empty)
  | otherwise =
      begin c arrays params >>= \case
        Just rest -> rest arrays
        Nothing -> refuse

-- | Starts a run: the program up to its first loop. Nothing if that
-- abandons it (nothing has been done); else what runs the rest, given
-- the arrays again (they may have moved).
begin :: Compiled -> [MPrimArr] -> Words -> IO (Maybe ([MPrimArr] -> IO Output))
begin c arrays (Words (ByteArray words) at np) = do
  i <- take' c
  let h = iHandle i
  c_start h words (fromIntegral at) (fromIntegral np)
  dummy <- case arrays of
    a : _ -> pure a
    [] -> P.newUninit Nats 1
  let step as budget = do
        P.ArrList list <- P.arrList dummy as
        c_run h list budget
      loop as = step as 64 >>= \r -> if r == 0 then loop as else pure r
  r0 <- step arrays 0
  if r0 < 0
    then Nothing <$ give c i
    else do
      -- a buffer that the loop the run has reached fills, and no more than
      -- a slot for each of the loop's: arrays of the run's that long are
      -- its memory (nothing to copy afterwards)
      let narrays = length arrays
          place at = \case
            [] -> pure []
            (j, (_, k)) : rest -> do
              bound <- c_buf_bound h j
              if bound < 0 || bound > 0x40000000
                then (Nothing :) <$> place at rest
                else do
                  let n = fromIntegral bound
                  cols <- forM [1 .. k] \_ -> P.newUninit Nats (max 1 n)
                  fl <- P.newUninit Nats (max 1 n)
                  c_buf_ext h j (fromIntegral at) bound
                  (Just (cols, fl) :) <$> place (at + k + 1) rest
      own <- place narrays (zip [0 ..] (cBufs c))
      let extra = concat [cols ++ [fl] | Just (cols, fl) <- own]
      pure . Just $ \as -> do
        r <- loop (as ++ extra)
        if r < 0
          then give c i >> refuse
          else do
            n <- c_nresults h
            rs <- forM [0 .. n - 1] (c_result h)
            bufs <- forM (zip3 [0 ..] (cBufs c) own) \(j, (v, k), mine) -> do
              count <- fromIntegral <$> c_buf_count h j
              gaps <- c_buf_gaps h j
              case mine of
                Just (cols, fl) -> pure (v, BufOut cols fl count (gaps == 0))
                Nothing -> do
                  cols <- forM [0 .. k - 1] \col -> do
                    arr <- P.newUninit Nats (max 1 count)
                    arr <$ c_buf_copy h j (fromIntegral col) (arrOf arr)
                  fl <- P.newUninit Nats (max 1 count)
                  c_buf_copy h j (-1) (arrOf fl)
                  pure (v, BufOut cols fl count (gaps == 0))
            give c i
            pure (Output rs (Map.fromList bufs))

-- | What encoding gathers.
data Enc = Enc
  { -- | the blocks' words, by number
    eBlocks :: IORef (Map.Map Int [Int64]),
    eNextBlock :: IORef Int,
    -- | the functions' words, last first
    eFns :: IORef [[Int64]],
    -- | the plans (three words each), last first
    ePlans :: IORef [[Int64]],
    eEncoded :: IORef [Encoded],
    eConsts :: IORef [ForeignPtr Word64],
    eWaiting :: IORef [[Int64]],
    -- | whether 'Let's are compiled (the JIT is there)
    eKernels :: Bool,
    eParams :: [V],
    eArrays :: Map.Map V Int,
    -- | the arrays of words
    eWordArrays :: Set.Set V,
    eBufs :: Map.Map V Int
  }

-- | The interpreter's state for the program, with the program's words.
instantiate :: Program -> IO Instance
instantiate (Program ins blk) = do
  let bufVars = [(v, k) | (v, InBuffer k) <- ins]
  enc <-
    Enc
      <$> newIORef Map.empty
      <*> newIORef 1
      <*> newIORef []
      <*> newIORef []
      <*> newIORef []
      <*> newIORef []
      <*> newIORef []
      <*> fusedAvailable
      <*> pure [v | (v, InWord) <- ins]
      <*> pure (Map.fromList (zip [v | (v, InArray _) <- ins] [0 ..]))
      <*> pure (Set.fromList [v | (v, InArray kd) <- ins, kd /= Bits])
      <*> pure (Map.fromList (zip (map fst bufVars) [0 ..]))
  block enc 0 Map.empty Map.empty blk
  blocks <- Map.elems <$> readIORef (eBlocks enc)
  fns <- reverse <$> readIORef (eFns enc)
  plans <- reverse <$> readIORef (ePlans enc)
  -- the header, the tables, then the blocks and the functions
  let nb = length blocks
      nf = length fns
      blockTable = 6
      fnTable = blockTable + nb
      bufTable = fnTable + nf
      planTable = bufTable + length bufVars
      firstBlock = planTable + 3 * length plans
      blockOffs = scanl (+) firstBlock (map length blocks)
      fnOffs = scanl (+) (last blockOffs) (map length fns)
      ws =
        map fromIntegral [nb, blockTable, length bufVars, fnTable, bufTable, planTable]
          ++ map fromIntegral (take nb blockOffs)
          ++ map fromIntegral (take nf fnOffs)
          ++ map (fromIntegral . snd) bufVars
          ++ concat plans
          ++ concat blocks
          ++ concat fns
  prog <- mallocForeignPtrArray (length ws)
  h <- withForeignPtr prog \p -> pokeArray p ws >> c_new p (fromIntegral (length ws))
  Instance h prog <$> readIORef (eEncoded enc) <*> readIORef (eConsts enc) <*> readIORef (eWaiting enc)

-- | A block's words, at its number: its slots (the program's own block:
-- the run's words first; a loop's body: the enclosing block's variables
-- that it or a block inside it reads; then the variables it defines),
-- then its statements.
block :: Enc -> Int -> Map.Map V Int -> Map.Map V Ty -> Block -> IO ()
block enc num outer outerTys blk = do
  let inputs = Set.fromList (Map.keys (eArrays enc) ++ Map.keys (eBufs enc))
      imported
        | num == 0 = eParams enc
        | otherwise = [v | v <- Set.toList (ABTN.freeVars blk), Set.notMember v inputs]
  slots <- newIORef (Map.fromList (zip imported [0 ..]))
  tys <- newIORef (Map.fromList [(v, Map.findWithDefault TWord v outerTys) | v <- imported])
  states <- newIORef (0 :: Int)
  -- the variables this block's statements define (what varies from slot
  -- to slot)
  here <- newIORef Set.empty
  let slot v = do
        m <- readIORef slots
        case Map.lookup v m of
          Just s -> pure (fromIntegral s)
          Nothing -> error ("Loop.IR.C: unbound " ++ show v)
      define t v = do
        modifyIORef' slots \m -> Map.insert v (Map.size m) m
        modifyIORef' tys (Map.insert v t)
      state = atomicModifyIORef' states \n -> (n + 1, fromIntegral n)
      atom = \case
        Var v -> (\s -> [0, s]) <$> slot v
        Lit w -> pure [1, fromIntegral w]
        LitB b -> pure [2, if b then 1 else 0]
      atoms as = concat <$> mapM atom as
      sized op rest = op : fromIntegral (2 + length rest) : rest
      -- a combining function's number
      fn ls = do
        es <- mapM encodeLam ls
        modifyIORef' (eEncoded enc) (es ++)
        let ws =
              fromIntegral (length ls)
                : concat [[ptr (encProg e), ptr (encScratch e), maybe (-1) fromIntegral (lamPassthrough l)] | (l, e) <- zip ls es]
        atomicModifyIORef' (eFns enc) \fs -> (ws : fs, fromIntegral (length fs))
      -- [fn, k, zs, nx, xs, present, ncaps, caps]
      total (Total ls zs xs p cs) = do
        f <- fn ls
        zs' <- atoms zs
        xs' <- atoms xs
        p' <- atom p
        cs' <- atoms cs
        pure ([f, fromIntegral (length zs)] ++ zs' ++ [fromIntegral (length xs)] ++ xs' ++ p' ++ [fromIntegral (length cs)] ++ cs')
      stmt s vs = case s of
        Let t e -> do
          v <- case vs of
            [v] -> pure v
            _ -> error "Loop.IR.C: a Let defines one variable"
          body <- case e of
            Apply lam as -> do
              en <- encodeLam lam
              modifyIORef' (eEncoded enc) (en :)
              pl <- atomicModifyIORef' (ePlans enc) \ps ->
                ([ptr (encProg en), ptr (encScratch en), if planBits (lamPlan lam) then 1 else 0] : ps, fromIntegral (length ps))
              as' <- atoms as
              pure (\d -> sized 1 ([d, pl, fromIntegral (length as)] ++ as'))
            And a b -> two 2 a b
            Or a b -> two 3 a b
            Not a -> one 4 a
            Select c a b -> (\ws d -> sized 5 (d : ws)) <$> atoms [c, a, b]
            Eq a b -> two 6 a b
            Lt a b -> two 7 a b
            ToWord a -> one 8 a
            Truthy a -> one 9 a
            Index -> pure (\d -> sized 10 [d])
            Size a -> pure (\d -> sized 11 [d, array a])
            Load a i -> (\ws d -> sized 12 ([d, array a] ++ ws)) <$> atom i
            LoadRun a i -> (\ws d -> sized 20 ([d, array a] ++ ws)) <$> atom i
            LoadStep a b s -> (\ws d -> sized 25 ([d, array a] ++ ws)) <$> atoms [b, s]
            Within b s n m -> (\ws d -> sized 26 (d : ws)) <$> atoms [b, s, n, m]
            Add a b -> two 21 a b
          define t v
          body <$> slot v
        Check p ok -> sized 13 <$> atoms [p, ok]
        Nested len open body -> do
          st <- state
          lo <- atoms [len, open]
          child <- atomicModifyIORef' (eNextBlock enc) \n -> (n + 1, n)
          m <- readIORef slots
          ts <- readIORef tys
          block enc child m ts body
          mapM_ (define TWord) vs
          outs <- mapM slot vs
          pure (sized 14 ([st] ++ lo ++ [fromIntegral child, fromIntegral (length vs)] ++ outs))
        Scan t -> running 15 t vs
        ScanLeft t -> running 16 t vs
        -- [op, len, the count, whether the loop can leave the rest of a
        -- segment where the count isn't 0]
        Cut c k -> (\ws -> sized 27 (ws ++ [if leaves k then 1 else 0])) <$> atom c
        Emit sink ws p -> do
          ws' <- atoms ws
          p' <- atom p
          case sink of
            Store v -> pure (sized 17 ([0, buffer v, fromIntegral (length ws)] ++ ws' ++ p'))
            Append v -> pure (sized 17 ([1, buffer v, fromIntegral (length ws)] ++ ws' ++ p'))
            StoreAt v off -> (\o -> sized 22 ([array v] ++ o ++ ws' ++ p')) <$> atom off
      running op t vs = do
        st <- state
        -- [state, fn, k, outs, zs, nx, xs, present, ncaps, caps]
        body <- total t
        mapM_ (define TWord) vs
        outs <- mapM slot vs
        case body of
          f : k : rest -> pure (sized op ([st, f, k] ++ outs ++ rest))
          _ -> error "Loop.IR.C: a total"
      -- whether everything the block does is only of slots where the atom
      -- (or something that is true only where it is) is true: its stores,
      -- its inner loops, its totals (folds, which pass over the others;
      -- a reduce has its starting value there, which isn't nothing)
      leaves k =
        let within t = \case
              Var v -> Set.member v t
              _ -> False
            walk t = \case
              Then' s vs rest ->
                let t' = case (s, vs) of
                      (Let _ (And a b), [v]) | within t a || within t b -> Set.insert v t
                      _ -> t
                    fine = case s of
                      Emit _ _ p -> within t p
                      Nested _ o _ -> within t o
                      _ -> True
                 in fine && walk t' rest
              End' (Finish cs) -> all (\case Fold tt -> within t (present tt); Reduce _ -> False) cs
              End' (Results _) -> False
         in case k of
              Var kv -> walk (Set.singleton kv) blk
              _ -> False
      one op a = (\ws d -> sized op (d : ws)) <$> atom a
      two op a b = (\ws d -> sized op (d : ws)) <$> atoms [a, b]
      array v = maybe (error "Loop.IR.C: not an array") fromIntegral (Map.lookup v (eArrays enc))
      buffer v = maybe (error "Loop.IR.C: not a buffer") fromIntegral (Map.lookup v (eBufs enc))
      fptr f = fromIntegral (ptrToIntPtr (castFunPtrToPtr f)) :: Int64
      -- compiled code for a key, if it is ready (else the instance is
      -- dropped once it is)
      request what kk = do
        r <- fusedLoop (kKey kk) (kText kk)
        when traceKernels (hPutStrLn stderr ("loop ir: " ++ what ++ ", " ++ maybe "not compiled" (const "compiled") r))
        case r of
          Just f -> pure (Just f)
          Nothing -> do
            waiting <- fusedPending (kKey kk)
            when waiting (modifyIORef' (eWaiting enc) (kKey kk :))
            pure Nothing
      numbers kk = do
        consts <- mallocForeignPtrArray (max 1 (length (kConsts kk)))
        withForeignPtr consts \q -> pokeArray q (kConsts kk)
        modifyIORef' (eConsts enc) (consts :)
        pure (ptr (unsafeForeignPtrToPtr consts))
      readsOf (Total _ zs xs p cs) = [v | Var v <- zs ++ xs ++ [p] ++ cs]
      itemReads = \case
        ILet _ e _ -> [u | Var u <- expAtoms e]
        ICheck p ok -> [u | Var u <- [p, ok]]
        IEmit sink ws p -> [u | Var u <- ws ++ [p] ++ [o | StoreAt _ o <- [sink]]]
      itemVars its = [v | ILet _ _ v <- its]
      plain = \case
        ILet t e v -> stmt (Let t e) [v]
        ICheck p ok -> stmt (Check p ok) []
        IEmit sink ws p -> stmt (Emit sink ws p) []
      -- the delayed statements (each with its place among them) that only
      -- a total reads (itself, or through others of them), given what is
      -- read elsewhere: they are worked out in the total's own loop. A
      -- check is, if the total is the only one they could go to
      inlined pend reads elsewhere checks =
        let pick (out, acc) it = case snd it of
              ILet _ _ v | Set.member v out -> (foldr Set.insert out (itemReads (snd it)), acc)
              ICheck {} | not checks -> (foldr Set.insert out (itemReads (snd it)), acc)
              IEmit {} -> (foldr Set.insert out (itemReads (snd it)), acc)
              _ -> (out, it : acc)
            candidates = snd (foldl pick (elsewhere, []) (reverse (zip [0 :: Int ..] pend)))
            need (wanted, acc) it = case snd it of
              ILet _ _ v | Set.notMember v wanted -> (wanted, acc)
              _ -> (foldr Set.insert wanted (itemReads (snd it)), it : acc)
         in snd (foldl need (Set.fromList reads, []) (reverse candidates))
      without pend inl = [it | (i, it) <- zip [0 :: Int ..] pend, i `notElem` map fst inl]
      -- [op, len, the function, its numbers, its state, the state's words,
      -- where its results go (0: this block's slots, listed after their
      -- number; 1: the enclosing block's, from the given place among the
      -- loop's, as many as given), n, then n inputs (a slot, whether it is
      -- of Booleans, how it is read: 'kModes'), the results, then the
      -- arrays it reads itself (their number, and each one's)]
      native kk f st stWords okind off outs = do
        consts <- numbers kk
        insW <- forM (zip (kIns kk) (kModes kk)) \((v, t), m) -> (\sl -> [sl, if t == TBool then 1 else 0, fromIntegral m]) <$> slot v
        pure (sized 24 ([fptr f, consts, st, stWords, okind, off, fromIntegral (length insW)] ++ concat insW ++ outs ++ (fromIntegral (length (kArrays kk)) : map array (kArrays kk))))
      staged what pend inl kind ts0 = do
        ts <- readIORef tys
        -- (the delayed Lets have no slots yet)
        let ts' = foldr (\it m -> case it of ILet ty _ v -> Map.insert v ty m; _ -> m) ts pend
        case stage (\v -> Map.findWithDefault TWord v ts') imported (`Set.member` eWordArrays enc) (map snd inl) kind ts0 of
          Nothing -> pure Nothing
          Just kk -> fmap (kk,) <$> request (what ++ " with " ++ show (length inl) ++ " statements") kk
      -- Statements that only compute, of something that varies in the
      -- block, wait (in order) for the first statement that reads one of
      -- them. If that is a total, those that only it reads are worked out
      -- in its loop, as compiled code ('stage'); of the others, each run of
      -- Lets that a kernel can take is one: compiled code over the batch.
      -- Until the code is ready, the statements they are
      go pend = \case
        blk'@(Then' s vs rest) -> do
          defined <- readIORef here
          let reads = [v | Var v <- stmtAtoms s] ++ (case s of Nested _ _ body -> Set.toList (ABTN.freeVars body); _ -> [])
              waits = any (`elem` itemVars pend) reads
              running = case s of
                Scan t -> Just (KScan, t)
                ScanLeft t -> Just (KScanLeft, t)
                _ -> Nothing
              delays = \case
                Index -> True
                Load a _ -> Set.member a (eWordArrays enc)
                LoadRun a _ -> Set.member a (eWordArrays enc)
                LoadStep a _ _ -> Set.member a (eWordArrays enc)
                e -> kernelable e && any (`Set.member` defined) [u | Var u <- expAtoms e]
          case (s, vs) of
            (Let t e, [v])
              | eKernels enc,
                num /= 0,
                delays e -> do
                  modifyIORef' here (Set.insert v)
                  go (pend ++ [ILet t e v]) rest
            (Check p ok, [])
              | waits -> go (pend ++ [ICheck p ok]) rest
            -- (a store waits too: what comes after it may be worked out
            -- with what it stores)
            (Emit sink ws p, [])
              | waits -> go (pend ++ [IEmit sink ws p]) rest
            _
              | Just (kind, t) <- running,
                eKernels enc,
                num /= 0 -> do
                  let inl = inlined pend (readsOf t) (ABTN.freeVars rest) True
                  ready <- staged (show kind) pend inl kind [t]
                  ws <- case ready of
                    Just (kk, f) -> do
                      pre <- flush (without pend inl) blk' (concatMap (itemReads . snd) inl)
                      st <- state
                      mapM_ (define TWord) vs
                      outs <- mapM slot vs
                      (pre ++) <$> native kk f st (fromIntegral (length vs)) 0 0 (fromIntegral (length outs) : outs)
                    Nothing -> (++) <$> flush pend blk' [] <*> stmt s vs
                  modifyIORef' here (\d -> foldr Set.insert d vs)
                  (ws ++) <$> go [] rest
              | waits -> (++) <$> flush pend blk' [] <*> go [] blk'
              | otherwise -> do
                  ws <- stmt s vs
                  modifyIORef' here (\d -> foldr Set.insert d vs)
                  (ws ++) <$> go pend rest
        blk'@(End' (Finish cs))
          | eKernels enc,
            num /= 0 -> do
              let totals = [case c of Reduce t -> (KReduce, 0 :: Int64, t); Fold t -> (KFold, 1, t) | c <- cs]
                  others i = Set.fromList (concat [readsOf t | (j, (_, _, t)) <- zip [0 :: Int ..] totals, j /= i])
              -- (totals of one kind are one stage, if that compiles)
              let kinds = nub [kind | (kind, _, _) <- totals]
                  ts1 = [t | (_, _, t) <- totals]
                  inlAll = inlined pend (concatMap readsOf ts1) Set.empty True
              merged <- case kinds of
                [kind] | length cs > 1 -> fmap (inlAll,) <$> staged (show kind ++ " of " ++ show (length cs)) pend inlAll kind ts1
                _ -> pure Nothing
              readies <- forM (zip [0 ..] totals) \(i, (kind, _, t)) -> case merged of
                Just _ -> pure Nothing
                Nothing -> do
                  let inl = inlined pend (readsOf t) (others i) (length cs == 1)
                  fmap (inl,) <$> staged (show kind) pend inl kind [t]
              let inl = concat [l | Just (l, _) <- readies] ++ maybe [] fst merged
              pre <- flush (without pend inl) blk' (concatMap (itemReads . snd) inl)
              -- (the one stage of them all: its words in the totals' order)
              one <- case (merged, totals) of
                (Just (_, (kk, f)), (kind, _, _) : _) -> do
                  st <- state
                  let kAll = fromIntegral (sum [length (initial t) | t <- ts1])
                  native kk f st (if kind == KReduce then 8 * kAll else kAll) 1 0 [kAll]
                _ -> pure []
              let offs = scanl (+) 0 [length (initial t) | (_, _, t) <- totals]
              parts <- forM (zip3 totals readies offs) \((kind, code, t), ready, off) -> do
                st <- state
                let k = fromIntegral (length (initial t))
                case ready of
                  _ | Just _ <- merged -> pure ([], [2, st, 0, k] ++ concat (replicate (length (initial t)) [1, 0]) ++ [0, 2, 1, 0])
                  -- (the close is done: the Finish only passes over its
                  -- words, which say nothing but how many it gives)
                  Just (_, (kk, f)) ->
                    (,[2, st, 0, k] ++ concat (replicate (length (initial t)) [1, 0]) ++ [0, 2, 1, 0])
                      <$> native kk f st (if kind == KReduce then 8 * k else k) 1 (fromIntegral off) [k]
                  Nothing ->
                    total t >>= \case
                      f : k' : more -> pure ([], [code, st, f, k'] ++ more)
                      _ -> error "Loop.IR.C: a total"
              pure (pre ++ one ++ concatMap fst parts ++ sized 18 (fromIntegral (length cs) : concatMap snd parts))
        blk' -> (++) <$> flush pend blk' [] <*> ending blk'
      -- the delayed statements in order: each run of Lets that a kernel
      -- can take as one, the others as they are (what is read after them:
      -- the rest of the block's, and the given variables)
      flush pend rest extra
        | null pend = pure []
        | otherwise = do
            -- first those a kernel can't take whose values are ready (they
            -- read nothing still delayed), in order
            -- (a store after one that waits: waits, so stores stay in order)
            let ready (out, left, blocked, held) it
                  | not (kernels it), not (any (`Set.member` blocked) (itemReads it)), not (held && effect it) = (out ++ [it], left, blocked, held)
                  | otherwise = (out, left ++ [it], foldr Set.insert blocked (itemVars [it]), held || effect it)
                (now, left, _, _) = foldl ready ([], [], Set.empty, False) pend
                effect = \case
                  IEmit {} -> True
                  _ -> False
                -- then, as one kernel, the Lets that read nothing delayed
                -- but each other
                join (ks, later, blocked) it
                  | kernels it, not (any (`Set.member` blocked) (itemReads it)) = (ks ++ [it], later, blocked)
                  | otherwise = (ks, later ++ [it], foldr Set.insert blocked (itemVars [it]))
                (ks, later, _) = foldl join ([], [], Set.empty) left
            ws <- concat <$> mapM plain now
            case (now, ks, later) of
              -- (not expected: as they are)
              ([], [], it : more) -> (\a b -> ws ++ a ++ b) <$> plain it <*> flush more rest extra
              _ -> do
                kw <- if null ks then pure [] else kernelOf [(t, e, v) | ILet t e v <- ks] (foldr Set.insert (ABTN.freeVars rest) (extra ++ concatMap itemReads later))
                (\more -> ws ++ kw ++ more) <$> flush later rest extra
      kernels = \case
        ILet _ e _ -> kernelable e
        ICheck {} -> False
        IEmit {} -> False
      kernelOf lets used = do
        ts <- readIORef tys
        let outs = [v | (_, _, v) <- lets, Set.member v used]
            -- two of them: the enclosing block's variables one value
            -- each (a batch that is one piece of one segment), or
            -- anything a column
            make single = kernel (\v -> Map.findWithDefault TWord v ts) lets outs single
            kn = make []
            kn1 = make imported
            asLets = concat <$> mapM (\(t, e, v) -> stmt (Let t e) [v]) lets
        f1 <- request ("a kernel of " ++ show (length lets) ++ " statements") kn1
        f0 <- request ("a kernel of " ++ show (length lets) ++ " statements") kn
        case (,) <$> f1 <*> f0 of
          Just (g1, g0) -> do
            consts <- numbers kn
            insW <- forM (kIns kn) \(v, t) -> (\sl -> [sl, if t == TBool then 1 else 0, if v `elem` imported then 1 else 0]) <$> slot v
            outsW <- forM (kOuts kn) \(v, t) -> do
              define t v
              (\sl -> [sl, if t == TBool then 1 else 0]) <$> slot v
            pure (sized 23 ([fptr g1, fptr g0, consts, fromIntegral (length insW)] ++ concat insW ++ [fromIntegral (length outsW)] ++ concat outsW))
          Nothing -> asLets
      ending = \case
        Then' {} -> error "Loop.IR.C: not an ending"
        End' (Finish cs) -> do
          closes <- forM cs \c -> do
            st <- state
            let (kind, t) = case c of
                  Reduce t' -> (0, t')
                  Fold t' -> (1, t')
            body <- total t
            case body of
              f : k : rest -> pure ([kind, st, f, k] ++ rest)
              _ -> error "Loop.IR.C: a total"
          pure (sized 18 (fromIntegral (length cs) : concat closes))
        End' (Results as) -> sized 19 . (fromIntegral (length as) :) <$> atoms as
  body <- go [] blk
  m <- readIORef slots
  ts <- readIORef tys
  n <- readIORef states
  let types = [if Map.findWithDefault TWord v ts == TBool then 1 else 0 | (v, _) <- bySlot (Map.toList m)]
      imports
        | num == 0 = []
        | otherwise = concat [[fromIntegral (Map.findWithDefault 0 v outer), fromIntegral s] | (v, s) <- zip imported [0 :: Int ..]]
  when (num /= 0 && any (\v -> Map.notMember v outer) imported) (error "Loop.IR.C: a variable of no enclosing block")
  modifyIORef' (eBlocks enc) (Map.insert num ([fromIntegral (Map.size m), fromIntegral (length imports `div` 2), fromIntegral n] ++ types ++ imports ++ body))
  where
    ptr :: Ptr a -> Int64
    ptr = fromIntegral . ptrToIntPtr
    bySlot = map snd . Map.toList . Map.fromList . map (\(v, s) -> (s, (v, s)))

arrOf :: MPrimArr -> MutableByteArray# RealWorld
arrOf (MPrimArr (MutableByteArray a)) = a

type Arr = MutableByteArray# RealWorld

type Arrs = MutableArray# RealWorld (MutableByteArray# RealWorld)

foreign import ccall unsafe "unison_loop_ir_free"
  c_free :: Ptr () -> IO ()

foreign import ccall unsafe "unison_loop_ir_new"
  c_new :: Ptr Int64 -> Int64 -> IO (Ptr ())

foreign import ccall unsafe "unison_loop_ir_start"
  c_start :: Ptr () -> ByteArray# -> Int64 -> Int64 -> IO ()

foreign import ccall unsafe "unison_loop_ir_exec"
  c_exec :: Ptr () -> ByteArray# -> Int64 -> Int64 -> Arrs -> Int64 -> IO Int64

foreign import ccall unsafe "unison_loop_ir_run"
  c_run :: Ptr () -> Arrs -> Int64 -> IO Int64

foreign import ccall unsafe "unison_loop_ir_buf_bound"
  c_buf_bound :: Ptr () -> Int64 -> IO Int64

foreign import ccall unsafe "unison_loop_ir_buf_ext"
  c_buf_ext :: Ptr () -> Int64 -> Int64 -> Int64 -> IO ()

foreign import ccall unsafe "unison_loop_ir_nresults"
  c_nresults :: Ptr () -> IO Int64

foreign import ccall unsafe "unison_loop_ir_result"
  c_result :: Ptr () -> Int64 -> IO Word64

foreign import ccall unsafe "unison_loop_ir_buf_count"
  c_buf_count :: Ptr () -> Int64 -> IO Int64

foreign import ccall unsafe "unison_loop_ir_buf_gaps"
  c_buf_gaps :: Ptr () -> Int64 -> IO Int64

foreign import ccall unsafe "unison_loop_ir_buf_copy"
  c_buf_copy :: Ptr () -> Int64 -> Int64 -> Arr -> IO ()
