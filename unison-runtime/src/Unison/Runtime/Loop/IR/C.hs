{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | The C backend of the one IR (docs/design/numerics/loop-ir.md, section
-- 7): a program as the words that the interpreter in cbits/numeric/plan.c
-- reads, and runs of it.
--
-- The translation is one case for each construct and decides nothing: a
-- variable becomes a slot of its block, an atom two words, a statement
-- its kind, its length and its parts in order.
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
import Control.Monad (forM, forM_, when)
import Data.IORef
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Primitive.ByteArray (ByteArray (..), MutableByteArray (..))
import Unison.Runtime.Loop.IR.Survey (Words (..))
import Data.Set qualified as Set
import Data.Word (Word64)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrArray, withForeignPtr)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Unison.Runtime.Loop.IR.Kernel (Kernel (..), kernel, kernelable)
import Unison.Runtime.PrimArray.Fused (fusedAvailable, fusedLoop, fusedPending)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Ptr (Ptr, castFunPtrToPtr, ptrToIntPtr)
import GHC.Exts (ByteArray#, MutableArray#, MutableByteArray#, RealWorld)
import Unison.ABT.Normalized qualified as ABTN
import Unison.Runtime.Loop.Blocks (refuse)
import Unison.Runtime.Loop.IR
import Unison.Runtime.Loop.IR.Eval (BufOut (..), Output (..))
import Unison.Runtime.PrimArray (Kind (..), MPrimArr (..))
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.PrimArray.Lambda
  ( Encoded (..),
    Lam (..),
    PlanInfo (..),
    encodeLam,
    lamPassthrough,
    planBits,
  )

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
  reserved <- newIORef Nothing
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
      one op a = (\ws d -> sized op (d : ws)) <$> atom a
      two op a b = (\ws d -> sized op (d : ws)) <$> atoms [a, b]
      array v = maybe (error "Loop.IR.C: not an array") fromIntegral (Map.lookup v (eArrays enc))
      buffer v = maybe (error "Loop.IR.C: not a buffer") fromIntegral (Map.lookup v (eBufs enc))
      -- Lets that only compute, of something that varies in the block,
      -- wait (in order) for the first statement that reads one of them,
      -- and then are one kernel: compiled code over the batch, if it is
      -- ready, or the statements they are
      go pend = \case
        blk'@(Then' s vs rest) -> do
          defined <- readIORef here
          let reads = [v | Var v <- stmtAtoms s] ++ (case s of Nested _ _ body -> Set.toList (ABTN.freeVars body); _ -> [])
              waits = any (`elem` [v | (_, _, v) <- pend]) reads
          case (s, vs) of
            (Let t e, [v])
              | eKernels enc,
                num /= 0,
                kernelable e,
                any (`Set.member` defined) [u | Var u <- stmtAtoms s] -> do
                  modifyIORef' here (Set.insert v)
                  go (pend ++ [(t, e, v)]) rest
            _
              | waits -> (++) <$> flush pend blk' <*> go [] blk'
              | otherwise -> do
                  ws <- stmt s vs
                  modifyIORef' here (\d -> foldr Set.insert d vs)
                  (ws ++) <$> go pend rest
        blk' -> (++) <$> flush pend blk' <*> ending blk'
      flush pend rest
        | null pend = pure []
        | otherwise = do
            ts <- readIORef tys
            let used = ABTN.freeVars rest
                outs = [v | (_, _, v) <- pend, Set.member v used]
                -- two of them: the enclosing block's variables one value
                -- each (a batch that is one piece of one segment), or
                -- anything a column
                make = kernel (\v -> Map.findWithDefault TWord v ts) pend outs
                -- a reduce of one word that the block ends in, of a
                -- variable nothing else reads: its rounds are the kernel's
                red = case rest of
                  End' (Finish [Reduce (Total [lam] [z] [Var x] (LitB True) caps)])
                    | Nothing <- lamPassthrough lam,
                      piFusable (lamInfo lam),
                      not (planBits (lamPlan lam)),
                      outs == [x],
                      all (\case Var v -> v `elem` imported; Lit _ -> True; LitB _ -> False) caps ->
                        Just ((x, lam, caps), z)
                  _ -> Nothing
                kn = make [] Nothing
                kn1 = make imported Nothing
                knR = make imported (fst <$> red)
                asLets = concat <$> mapM (\(t, e, v) -> stmt (Let t e) [v]) pend
            ready <- (\a b -> (,) <$> a <*> b) <$> fusedLoop (kKey kn1) (kText kn1) <*> fusedLoop (kKey kn) (kText kn)
            when traceKernels (hPutStrLn stderr ("loop ir: a kernel of " ++ show (length pend) ++ " statements, " ++ maybe "not compiled" (const "compiled") ready))
            case ready of
              Just (f1, f) -> do
                -- (the reduce's numbers follow the others)
                consts <- mallocForeignPtrArray (max 1 (length (kConsts knR)))
                withForeignPtr consts \q -> pokeArray q (kConsts knR)
                reduces <- case red of
                  Nothing -> pure [0, 0, 0, 0]
                  Just (_, z) ->
                    fusedLoop (kKey knR) (kText knR) >>= \case
                      Just fr -> do
                        st <- state
                        writeIORef reserved (Just st)
                        za <- atom z
                        pure ([fromIntegral (ptrToIntPtr (castFunPtrToPtr fr)), st] ++ za)
                      Nothing -> do
                        waiting <- fusedPending (kKey knR)
                        when waiting (modifyIORef' (eWaiting enc) (kKey knR :))
                        pure [0, 0, 0, 0]
                modifyIORef' (eConsts enc) (consts :)
                -- (the reduce's captured numbers are its kernel's last inputs)
                insW <- forM (kIns knR) \(v, t) -> (\sl -> [sl, if t == TBool then 1 else 0, if v `elem` imported then 1 else 0]) <$> slot v
                outsW <- forM (kOuts kn) \(v, t) -> do
                  define t v
                  (\sl -> [sl, if t == TBool then 1 else 0]) <$> slot v
                pure
                  ( sized
                      23
                      ( [fromIntegral (ptrToIntPtr (castFunPtrToPtr f1)), fromIntegral (ptrToIntPtr (castFunPtrToPtr f)), ptr (unsafeForeignPtrToPtr consts), fromIntegral (length insW)]
                          ++ concat insW
                          ++ [fromIntegral (length outsW)]
                          ++ concat outsW
                          ++ reduces
                      )
                  )
              Nothing -> do
                forM_ [kn, kn1] \kk -> do
                  waiting <- fusedPending (kKey kk)
                  when waiting (modifyIORef' (eWaiting enc) (kKey kk :))
                asLets
      ending = \case
        Then' {} -> error "Loop.IR.C: not an ending"
        End' (Finish cs) -> do
          closes <- forM cs \c -> do
            -- (a kernel that does the reduce's rounds has its state)
            st <- readIORef reserved >>= \case
              Just r -> r <$ writeIORef reserved Nothing
              Nothing -> state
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
