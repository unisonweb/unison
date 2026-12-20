{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | The C backend of the one IR ("Unison.Runtime.Loop.IR"): a program as the words that the interpreter in cbits/numeric/plan.c
-- reads, and runs of it.
--
-- A variable becomes a slot of its block, an atom two words, a statement
-- its kind, its length and its parts in order. Nothing is decided here.
-- An instance of a program is made in three steps: each 'Piece'
-- ("Unison.Runtime.Loop.IR.Pieces") whose compiled code
-- ("Unison.Runtime.Loop.IR.Kernel") isn't ready is dropped, leaving its
-- statements as they are ('resolve'); what the interpreter can skip is
-- noted ("Unison.Runtime.Loop.IR.Notes"); and the program is written out
-- as words, a piece as a call of its code, a note as a flag.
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

import Control.Monad (forM, forM_, when)
import Data.Bits (shiftL, (.|.))
import Data.Foldable qualified as Foldable
import Data.Functor ((<&>))
import Data.IORef
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Primitive.ByteArray (ByteArray (..), MutableByteArray (..))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Word (Word64)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrArray, withForeignPtr)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Ptr (Ptr, castFunPtrToPtr, ptrToIntPtr)
import GHC.Exts (ByteArray#, MutableArray#, MutableByteArray#, RealWorld)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import Unison.ABT.Normalized qualified as ABTN
import Unison.Runtime.Loop.IR
import Unison.Runtime.Loop.IR.Eval (BufOut (..), Output (..))
import Unison.Runtime.Loop.IR.Kernel (Item (..), Kernel (..), TotalKind (..), kernel, stage, stepper)
import Unison.Runtime.Loop.IR.Notes (notes)
import Unison.Runtime.Loop.IR.Survey (Words (..))
import Unison.Runtime.Loop.IR.Values (refuse)
import Unison.Runtime.PrimitiveArray (Kind (..), MPrimArr (..))
import Unison.Runtime.PrimitiveArray qualified as P
import Unison.Runtime.PrimitiveArray.Fused (fusedLoop, fusedPending)
import Unison.Runtime.PrimitiveArray.Lambda
  ( Encoded (..),
    Lam (..),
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
          -- the buffers that a statement stores into
          stored = Set.fromList (storedIn (top (cProgram c)))
          storedIn = \case
            Then' s _ rest -> (case s of Emit (Store v) _ _ -> [v]; Nested _ _ body -> storedIn body; _ -> []) ++ storedIn rest
            End' _ -> []
          place at = \case
            [] -> pure []
            (j, (v, k)) : rest -> do
              bound <- c_buf_bound h j
              if bound < 0 || bound > 0x40000000
                then (Nothing :) <$> place at rest
                else do
                  let n = fromIntegral bound
                  cols <- forM [1 .. k] \_ -> borrow n
                  -- (only a store says which slots are present: a buffer
                  -- that is appended to has no use for the array)
                  fl <- P.newUninit Nats (if Set.member v stored then max 1 n else 1)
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
                Just (cols, fl) -> BufOut cols fl count (gaps == 0) <$> lend cols <&> (v,)
                Nothing -> do
                  cols <- forM [0 .. k - 1] \col -> do
                    arr <- borrow count
                    arr <$ c_buf_copy h j (fromIntegral col) (arrOf arr)
                  fl <- P.newUninit Nats (if Set.member v stored then max 1 count else 1)
                  when (Set.member v stored) (c_buf_copy h j (-1) (arrOf fl))
                  BufOut cols fl count (gaps == 0) <$> lend cols <&> (v,)
            give c i
            pure (Output rs (Map.fromList bufs))

-- | The fewest words of a buffer's column that is kept for another run.
-- A megabyte: a run that leaves arrays that long to the collector each
-- time has the whole heap collected every few runs (a map and a collect
-- of a million words took 1239 ps a word, and with the array kept 345),
-- and one of shorter arrays doesn't, and is faster with a new array each
-- time (of 100,000 words: 352 ps a word, against 420).
spareMin :: Int
spareMin = 131072

-- | The most words of one: 32 megabytes, which is all the memory that is
-- ever kept this way. (Of four million words, a kept array was 370 ps a
-- word against 679: less of a difference than at a million.)
spareMax :: Int
spareMax = 4194304

-- | The one array of words, for every program, that a run's buffer was
-- and that has been read for the last time ('reading'): the next run's
-- buffer, if it is long enough. One at a time: of runs at once on several
-- threads, or a buffer of several columns, one array is kept and the
-- others are new each time. It is never given up: a weak reference to it
-- was tried, and the collector then took it between most runs.
spare :: IORef (Maybe MPrimArr)
spare = unsafePerformIO (newIORef Nothing)
{-# NOINLINE spare #-}

-- | An array of at least so many words for a buffer's column: the spare
-- one, if it is long enough.
borrow :: Int -> IO MPrimArr
borrow n
  | n < spareMin || n > spareMax = P.newUninit Nats (max 1 n)
  | otherwise =
      atomicModifyIORef' spare (Nothing,) >>= \case
        Nothing -> P.newUninit Nats n
        Just a -> do
          size <- P.size a
          if size >= n
            then pure a
            else do
              -- (too short: it stays, unless a longer one has come back)
              atomicModifyIORef' spare \now -> (Just (fromMaybe a now), ())
              P.newUninit Nats n

-- | What a buffer's columns are read in for the last time ('reading'):
-- it runs the read, and then a column is a later run's to borrow (the
-- longest of it and the spare one). Only the first read runs: one asked
-- for after it, when the columns may hold another run's words, is not
-- run, and False says so. (A run's steps are taken one at a time, so
-- there is no second read unless two threads step one run at once.)
lend :: [MPrimArr] -> IO (IO () -> IO Bool)
lend cols = do
  given <- newIORef False
  pure \act -> do
    already <- atomicModifyIORef' given (True,)
    if already
      then pure False
      else do
        act
        forM_ cols \col -> do
          size <- P.size col
          when (size >= spareMin && size <= spareMax) do
            -- (the one already there, if it is as long: its length is
            -- read outside, so it is taken out and one of the two put back)
            atomicModifyIORef' spare (Nothing,) >>= \case
              Nothing -> atomicModifyIORef' spare \now -> (Just (fromMaybe col now), ())
              Just old -> do
                oldSize <- P.size old
                atomicModifyIORef' spare \now -> (Just (fromMaybe (if oldSize >= size then old else col) now), ())
        pure True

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
    -- | the compiled code of the program's pieces, in the order they are
    -- written out
    eCodes :: IORef [Code],
    eParams :: [V],
    eArrays :: Map.Map V Int,
    -- | the arrays of words
    eWordArrays :: Set.Set V,
    -- | the arrays a stage can load from itself, with what their elements
    -- are ('loadTag')
    eLoadable :: Map.Map V Int,
    eBufs :: Map.Map V Int,
    -- | each block's closes' states, in order
    eCloseStates :: IORef (Map.Map Int [Int64]),
    -- | for the first variable a close defines in the enclosing block:
    -- the close's block and its state (what the end of a reduction
    -- carried from segment to segment is told: 'reach')
    eCloseOf :: IORef (Map.Map V (Int, Int64)),
    -- | for a close that passes a carried reduction on to the block that
    -- ends it (a reach of -2), by its block and its place in the Finish:
    -- the reduction's close's block and state
    ePassed :: IORef (Map.Map (Int, Int) (Int, Int64)),
    -- | how many enclosing loops each block is told the segments of: the
    -- most that a total of it, or of a block in it, is carried over
    eEras :: IORef (Map.Map Int Int),
    -- | the closes (by block and state) of reductions carried from segment
    -- to segment that compiled code keeps (laid out as the interpreter's:
    -- 'Unison.Runtime.Loop.IR.Kernel.irjWords')
    eCompiledEnds :: IORef (Set.Set (Int, Int64))
  }

-- | A piece's compiled code (each function as a word).
data Code
  = -- | a kernel, for a batch that is one piece of a segment (the
    -- enclosing block's variables one value each) and for any batch
    CKernel Kernel Int64 Int64
  | CStage Kernel Int64
  | -- | a block's steps ('OfSteps')
    CSteps Kernel Int64

-- | The interpreter's state for the program, with the program's words.
instantiate :: Program -> IO Instance
instantiate (Program ins blk0) = do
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
      <*> newIORef []
      <*> pure [v | (v, InWord) <- ins]
      <*> pure (Map.fromList (zip [v | (v, InArray _ _) <- ins] [0 ..]))
      <*> pure (Set.fromList [v | (v, t) <- ins, wordsInput t])
      <*> pure (Map.fromList [(v, t) | (v, it) <- ins, Just t <- [loadTag it]])
      <*> pure (Map.fromList (zip (map fst bufVars) [0 ..]))
      <*> newIORef Map.empty
      <*> newIORef Map.empty
      <*> newIORef Map.empty
      <*> newIORef Map.empty
      <*> newIORef Set.empty
  ready <- resolve enc (Program ins blk0)
  let Program _ blk = notes ready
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

-- | The compiled code of a kernel or a stage, if it is ready; else it is
-- noted as waited for (the instance is dropped once it is ready).
request :: Enc -> String -> Kernel -> IO (Maybe Int64)
request enc what kk = do
  r <- fusedLoop (kKey kk) (kText kk)
  when traceKernels (hPutStrLn stderr ("loop ir: " ++ what ++ ", " ++ maybe "not compiled" (const "compiled") r))
  case r of
    Just f -> pure (Just (fromIntegral (ptrToIntPtr (castFunPtrToPtr f))))
    Nothing -> do
      waiting <- fusedPending (kKey kk)
      when waiting (modifyIORef' (eWaiting enc) (kKey kk :))
      pure Nothing

-- | So many statements of a block, and the rest of it.
split :: Int -> Block -> ([(Stmt V Block, [V])], Block)
split n b = case b of
  _ | n <= 0 -> ([], b)
  Then' s vs rest -> let (ss, r) = split (n - 1) rest in ((s, vs) : ss, r)
  End' _ -> error "Loop.IR.C: a piece past the end of its block"

-- | The program with only the pieces whose compiled code is ready (the
-- code kept, in order): the statements of the others are as they were,
-- with no 'Piece' before them.
resolve :: Enc -> Program -> IO Program
resolve enc (Program ins blk0) = Program ins <$> outer Map.empty blk0
  where
    inputs = Set.fromList (Map.keys (eArrays enc) ++ Map.keys (eBufs enc))
    typed tys s vs = case (s, vs) of
      (Let t _, [v]) -> Map.insert v t tys
      (Until _, [v]) -> Map.insert v TBool tys
      (Carried _ as, _) -> foldr (\(v, (t, _)) -> Map.insert v t) tys (zip vs as)
      _ -> foldr (\v -> Map.insert v TWord) tys vs
    tyIn tys v = Map.findWithDefault TWord v tys
    outer tys = \case
      Then' s vs rest -> do
        s' <- within tys s
        Then' s' vs <$> outer (typed tys s vs) rest
      End' e -> pure (End' e)
    within tys = \case
      Nested l o body -> Nested l o <$> inner tys body
      s -> pure s
    item = \case
      (Let t e, [v]) -> ILet t e v
      (Check p ok, _) -> ICheck p ok
      (Emit sink ws p, _) -> IEmit sink ws p
      (Until a, [v]) -> IUntil a v
      _ -> error "Loop.IR.C: not a statement of a piece"
    closesOf = \case
      Then' _ _ rest -> closesOf rest
      End' (Finish cs) -> cs
      End' (Results _) -> []
    statementsOf = \case
      Then' s vs rest -> (s, vs) : statementsOf rest
      End' _ -> []
    -- (the codes a block's pieces have, in order, as many as it has)
    piecesIn blk = length [() | (s, _) <- statementsOf blk, isPiece s] + sum [piecesIn body | (Nested _ _ body, _) <- statementsOf blk]
    isPiece = \case
      Piece {} -> True
      _ -> False
    -- The stage of each loop of a block (given the codes of its pieces,
    -- in order), where the loop's body is that one stage, of all its
    -- closes, none carried over an enclosing loop, or one reduce carried
    -- over the block's segments that the stage keeps itself (whose end
    -- the block's Finish has); Nothing for a loop of no closes (which the
    -- stepper may run itself); else none at all.
    innerStages codes blk = maybe [] id (walk codes (statementsOf blk))
      where
        walk cs = \case
          [] -> Just []
          (Piece {}, _) : more -> walk (drop 1 cs) more
          (Nested _ _ body, _) : more -> do
            let n = piecesIn body
                closes = closesOf body
                carried = case closes of
                  [Reduce t] -> reach t == 1
                  _ -> False
                whole = case statementsOf body of
                  (Piece (OfCloses is) m, _) : ss ->
                    m == length ss && is == [0 .. length closes - 1] && (carried || all (maybe False ((== 0) . reach) . totalOf) closes)
                  _ -> False
            kk <- case take n cs of
              [CStage kk _] | n == 1 && whole && (not carried || isJust (kStateWords kk)) -> Just (Just kk)
              _ | null closes -> Just Nothing
              _ -> Nothing
            (kk :) <$> walk (drop n cs) more
          _ : more -> walk cs more
    totalOf = \case
      Reduce t -> Just t
      Fold t -> Just t
      Exited _ -> Nothing
    inner outerTys blk = go tys0 blk
      where
        imported = [v | v <- Set.toList (ABTN.freeVars blk), Set.notMember v inputs]
        tys0 = Map.fromList [(v, Map.findWithDefault TWord v outerTys) | v <- imported]
        staged what tys items kind ts0 =
          case stage (tyIn tys) imported (`Map.lookup` eLoadable enc) items kind ts0 of
            Nothing -> pure Nothing
            Just kk -> fmap (CStage kk) <$> request enc (what ++ " with " ++ show (length items) ++ " statements") kk
        go tys = \case
          -- (the block's statements first, with their pieces; then the
          -- steps' function, whose code goes before theirs)
          Then' (Piece OfSteps _) _ more -> do
            before <- length <$> readIORef (eCodes enc)
            rest <- go tys more
            codes <- drop before <$> readIORef (eCodes enc)
            made <- case stepper (tyIn tys) imported (`Map.lookup` eLoadable enc) (innerStages codes rest) rest of
              Nothing -> pure Nothing
              Just kk -> fmap (CSteps kk) <$> request enc ("the steps of " ++ show (length (statementsOf rest)) ++ " statements") kk
            case made of
              Just c -> do
                modifyIORef' (eCodes enc) (\cs -> take before cs ++ [c] ++ drop before cs)
                pure (Then' (Piece OfSteps (length (statementsOf rest))) [] rest)
              Nothing -> pure rest
          Then' (Piece kind n) _ more -> do
            let (ss, rest) = split n more
                -- (with the piece's own Lets)
                tys' = foldl (\m (s, vs) -> typed m s vs) tys ss
            code <- case kind of
              -- (with the slot's number among them: a stage of Lets, which
              -- gives the variables that are read after it)
              OfLets
                | or [True | (Let _ Index, _) <- ss] ->
                    let used = ABTN.freeVars rest
                     in staged "lets" tys' (map item ss) (KLets [v | (Let _ _, [v]) <- ss, Set.member v used]) []
              OfLets -> do
                -- (a kernel gives the variables that are read after it)
                let lets = [(t, e, v) | (Let t e, [v]) <- ss]
                    used = ABTN.freeVars rest
                    make = kernel (tyIn tys) lets [v | (_, _, v) <- lets, Set.member v used]
                    what = "a kernel of " ++ show (length lets) ++ " statements"
                f1 <- request enc what (make imported)
                f0 <- request enc what (make [])
                pure (CKernel (make []) <$> f1 <*> f0)
              OfRunning -> case reverse ss of
                (Scan t, _) : before -> staged (show KScan) tys' (map item (reverse before)) KScan [t]
                (ScanLeft t, _) : before -> staged (show KScanLeft) tys' (map item (reverse before)) KScanLeft [t]
                _ -> error "Loop.IR.C: a running total's piece with no total"
              OfCloses is ->
                let totals = Seq.fromList [case c of Reduce t -> Just (KReduce, t); Fold t -> Just (KFold, t); Exited _ -> Nothing | c <- closesOf rest]
                 in case [t | i <- is, Just (Just t) <- [Seq.lookup i totals]] of
                      mine@((k, _) : _) ->
                        staged (if length is == 1 then show k else show k ++ " of " ++ show (length is)) tys' (map item ss) k (map snd mine)
                      [] -> error "Loop.IR.C: a piece of no close"
              OfStore -> staged (show KStore) tys' (map item ss) KStore []
            case code of
              Just c -> do
                modifyIORef' (eCodes enc) (++ [c])
                Then' (Piece kind n) [] . flip (foldr (\(s, vs) r -> Then' s vs r)) ss <$> go tys' rest
              Nothing -> flip (foldr (\(s, vs) r -> Then' s vs r)) ss <$> go tys' rest
          Then' s vs rest -> do
            s' <- within tys s
            Then' s' vs <$> go (typed tys s vs) rest
          End' e -> pure (End' e)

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
  -- the closes of the block's Finish that a stage works out, each with
  -- the stage's state if it is the stage's only one
  closed <- newIORef (Map.empty :: Map.Map Int (Maybe Int64))
  -- the block's notes: 1 for no columns, 2 for any order; the variables
  -- written straight to their arrays
  flags <- newIORef (0 :: Int64)
  straight <- newIORef Set.empty
  -- each carried variable: its statement's state, and its place there
  carriedAt <- newIORef (Map.empty :: Map.Map V (Int64, Int64))
  -- each Leave's state, by its first atom
  leaves <- newIORef (Map.empty :: Map.Map String (Int64, Atom V))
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
      total (Total ls zs xs p cs r w an _) = do
        w' <- case w of
          Just a -> (1 :) <$> atom a
          Nothing -> pure [0, 0, 0]
        an' <- case an of
          Just a -> (1 :) <$> atom a
          Nothing -> pure [0, 0, 0]
        f <- fn ls
        zs' <- atoms zs
        xs' <- atoms xs
        p' <- atom p
        cs' <- atoms cs
        -- (the last word: how many loops out it starts again)
        -- (as many as the interpreter keeps the segments' numbers of:
        -- IRERAS in plan.c)
        when (r > 16) refuse
        when (r > 0) (modifyIORef' flags (.|. 4) >> modifyIORef' (eEras enc) (Map.insertWith max num r))
        pure ([f, fromIntegral (length zs)] ++ zs' ++ [fromIntegral (length xs)] ++ xs' ++ p' ++ [fromIntegral (length cs)] ++ cs' ++ [fromIntegral r] ++ w' ++ an')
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
            Search a q -> (\ws d -> sized 28 ([d, array a] ++ ws)) <$> atom q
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
          -- (a total in it carried over this block's loop too: this block
          -- is told its enclosing segments, one fewer)
          inner <- Map.findWithDefault 0 child <$> readIORef (eEras enc)
          when (inner > 1) (modifyIORef' (eEras enc) (Map.insertWith max num (inner - 1)))
          mapM_ (define TWord) vs
          outs <- mapM slot vs
          -- (which close each variable is of)
          states <- Map.findWithDefault [] child <$> readIORef (eCloseStates enc)
          let sizes = map closeWords (closesOf body)
              heads ns ws = case ns of
                n : more -> take 1 ws ++ heads more (drop n ws)
                [] -> []
              firsts = heads sizes vs
          passed <- readIORef (ePassed enc)
          modifyIORef' (eCloseOf enc) (\mm -> foldr (\(i, v, st') -> Map.insert v (Map.findWithDefault (child, st') (child, i) passed)) mm (zip3 [0 ..] firsts states))
          pure (sized 14 ([st] ++ lo ++ [fromIntegral child, fromIntegral (length vs)] ++ outs))
        Scan t -> running 15 t vs
        ScanLeft t -> running 16 t vs
        -- [op, len, the Boolean it defines, state, the Boolean]
        Until a -> do
          v <- case vs of
            [v] -> pure v
            _ -> error "Loop.IR.C: an Until defines one variable"
          st <- state
          ws <- atom a
          define TBool v
          d <- slot v
          pure (sized 29 ([d, st] ++ ws))
        -- [op, len, state, k, how many loops it is carried over, then for
        -- each: its slot, whether it is a Boolean, its starting value]: the
        -- block is run a slot at a time
        Carried r as -> do
          st <- state
          modifyIORef' flags (.|. 8)
          when (r > 16) refuse
          when (r > 0) (modifyIORef' flags (.|. 4) >> modifyIORef' (eEras enc) (Map.insertWith max num r))
          parts <- forM (zip3 [0 ..] vs as) \(i, v, (t, a)) -> do
            define t v
            modifyIORef' carriedAt (Map.insert v (st, i))
            d <- slot v
            a' <- atom a
            pure ([d, if t == TBool then 1 else 0] ++ a')
          pure (sized 30 ([st, fromIntegral (length as), fromIntegral r] ++ concat parts))
        -- [op, len, n, then for each: the Carried's state, the variable's
        -- place there, whether it is a Boolean, its next value]
        Next ps -> do
          m <- readIORef carriedAt
          ts <- readIORef tys
          parts <- forM ps \(v, a) -> case v of
            Var u | Just (st, i) <- Map.lookup u m -> do
              a' <- atom a
              pure ([st, i, if Map.lookup u ts == Just TBool then 1 else 0] ++ a')
            _ -> error "Loop.IR.C: a Next of no Carried of its block"
          pure (sized 31 (fromIntegral (length ps) : concat parts))
        -- [op, len, the Until's value, its Boolean, 1]: the segment ends
        -- with the first slot where the Boolean is true
        -- (and so do as many enclosing loops' segments as the number,
        -- less 1, says)
        -- (and its state: whether it ended each segment of the batch, for
        -- an Exited of the Finish)
        Leave u h o -> do
          st <- state
          -- (of two Leaves alike, the first ends the segment)
          modifyIORef' leaves (Map.insertWith (\_ old -> old) (show u) (st, h))
          (\ws -> sized 27 (ws ++ [1 + fromIntegral o, st])) <$> atoms [u, h]
        Piece {} -> error "Loop.IR.C: a piece inside a piece"
        Note NoColumns -> [] <$ modifyIORef' flags (.|. 1)
        Note AnyOrder -> [] <$ modifyIORef' flags (.|. 2)
        Note (Straight v) -> [] <$ modifyIORef' straight (Set.insert v)
        Emit sink ws p -> do
          ws' <- atoms ws
          p' <- atom p
          case sink of
            Store v -> pure (sized 17 ([0, buffer v, fromIntegral (length ws)] ++ ws' ++ p'))
            Append v -> pure (sized 17 ([1, buffer v, fromIntegral (length ws)] ++ ws' ++ p'))
            -- (the last word: whether what defines the value writes
            -- the array itself)
            StoreAt v off -> do
              o <- atom off
              direct <- readIORef straight
              let flag = case ws of
                    [Var w] | Set.member w direct, Set.member v (eWordArrays enc) -> 1
                    _ -> 0
              pure (sized 22 ([array v] ++ o ++ ws' ++ p' ++ [flag]))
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
      -- the next piece's code
      code =
        atomicModifyIORef' (eCodes enc) \case
          c : rest -> (rest, c)
          [] -> error "Loop.IR.C: a piece with no code"
      numbers kk = do
        consts <- mallocForeignPtrArray (max 1 (length (kConsts kk)))
        withForeignPtr consts \q -> pokeArray q (kConsts kk)
        modifyIORef' (eConsts enc) (consts :)
        pure (ptr (unsafeForeignPtrToPtr consts))
      -- [op, len, the function, its numbers, its state, the state's words,
      -- where its results go (0: this block's slots, listed after their
      -- number; 1: the enclosing block's, from the given place among the
      -- loop's, as many as given), n, then n inputs (a slot, whether it is
      -- of Booleans, how it is read: 'kModes'), the results, then the
      -- arrays it reads itself (their number, and each one's)]
      native kk f st stWords okind off outs = do
        consts <- numbers kk
        insW <- forM (zip (kIns kk) (kModes kk)) \((v, t), m) -> (\sl -> [sl, if t == TBool then 1 else 0, fromIntegral m]) <$> slot v
        pure (sized 24 ([f, consts, st, stWords, okind, off, fromIntegral (length insW)] ++ concat insW ++ outs ++ (fromIntegral (length (kArrays kk)) : map array (kArrays kk))))
      closesOf = \case
        Then' _ _ rest -> closesOf rest
        End' (Finish cs) -> cs
        End' (Results _) -> []
      -- The block's statements in order: a piece ("IR.Pieces"; here its
      -- code is ready) is a call of its code.
      go = \case
        -- [op, len, the function, its numbers, its state, the state's
        -- words, where the folds' words start there and how many there
        -- are, how many variables the block imports, then the arrays it
        -- reads itself (their number, and each one's), the buffers it
        -- appends to itself (likewise), and for each of its loops whether
        -- it runs the loop itself (their number, then 1 or 0 each)]: the
        -- block's steps,
        -- each segment's in one call. The statements after it are the
        -- block's, as they are (what the interpreter runs without it).
        Then' (Piece OfSteps _) _ more ->
          code >>= \case
            CSteps kk f -> do
              consts <- numbers kk
              st <- state
              let flat = \case
                    Then' s' vs' rest' -> (s', vs') : flat rest'
                    End' _ -> []
                  ss = flat more
                  nc = sum [length as | (Carried _ as, _) <- ss]
                  nu = length [() | (Until _, _) <- ss]
                  nacc = sum [length (initial t) | Fold t <- closesOf more]
                  -- (and after the folds', the running values of the loops
                  -- it runs itself)
                  nscan = sum [length (initial t) | ((Nested _ _ body, _), True) <- zip [x | x@(Nested {}, _) <- ss] (kInline kk), (ScanLeft t, _) <- flat body]
                  ws =
                    sized 32 $
                      [f, consts, st, fromIntegral (nc + nu + nacc + nscan), fromIntegral (nc + nu), fromIntegral nacc, fromIntegral (length imported)]
                        ++ (fromIntegral (length (kArrays kk)) : map array (kArrays kk))
                        ++ (fromIntegral (length (kBufs kk)) : map buffer (kBufs kk))
                        ++ (fromIntegral (length (kInline kk)) : map (\b -> if b then 1 else 0) (kInline kk))
              (ws ++) <$> go more
            _ -> error "Loop.IR.C: the steps' piece and its code don't match"
        Then' (Piece kind n) _ more -> do
          let (ss, rest) = split n more
              -- (each Until of a stage: a word of its state, after the
              -- total's own)
              untils = fromIntegral (length [() | (Until _, _) <- ss])
              -- (a stage's total carried from segment to segment: the
              -- block's segments are numbered as for the interpreter's,
              -- and the state has a word for the number it last saw)
              carriedBy r = do
                when (r > 16) refuse
                when (r > 0) (modifyIORef' flags (.|. 4) >> modifyIORef' (eEras enc) (Map.insertWith max num r))
                pure (if r > 0 then 1 else 0 :: Int64)
          ws <-
            code >>= \c -> case (kind, c, reverse ss) of
              (OfLets, CKernel kn g1 g0, _) -> do
                consts <- numbers kn
                insW <- forM (kIns kn) \(v, t) -> (\sl -> [sl, if t == TBool then 1 else 0, if v `elem` imported then 1 else 0]) <$> slot v
                outsW <- forM (kOuts kn) \(v, t) -> do
                  define t v
                  (\sl -> [sl, if t == TBool then 1 else 0]) <$> slot v
                pure (sized 23 ([g1, g0, consts, fromIntegral (length insW)] ++ concat insW ++ [fromIntegral (length outsW)] ++ concat outsW))
              (OfLets, CStage kk f, _) -> do
                st <- state
                outs <- forM (kOuts kk) \(v, t) -> define t v >> slot v
                native kk f st 1 0 0 (fromIntegral (length outs) : outs)
              (OfRunning, CStage kk f, (s0, vs) : _) -> do
                st <- state
                mapM_ (define TWord) vs
                outs <- mapM slot vs
                seen <- carriedBy (case s0 of ScanLeft t -> reach t; Scan t -> reach t; _ -> 0)
                native kk f st (fromIntegral (length vs) + untils + seen) 0 0 (fromIntegral (length outs) : outs)
              (OfCloses is@(first : _), CStage kk f, _) -> do
                let cs = Seq.fromList (closesOf rest)
                    totalOf' = \case
                      Reduce t -> [t]
                      Fold t -> [t]
                      Exited _ -> []
                    mine = [c' | i <- is, Just c' <- [Seq.lookup i cs]]
                    sizes = map closeWords (Foldable.toList cs)
                    words' = fromIntegral (sum (map closeWords mine))
                    reduces = case Seq.lookup first cs of
                      Just (Reduce _) -> True
                      _ -> False
                st <- state
                -- (one close: its state is the stage's)
                modifyIORef' closed \m -> foldr (\i -> Map.insert i (if length is == 1 then Just st else Nothing)) m is
                seen <- carriedBy (maximum (0 : [reach t | c' <- mine, t <- totalOf' c']))
                -- (a reduce carried from segment to segment lays its state
                -- out itself, as the interpreter does)
                forM_ (kStateWords kk) \_ -> modifyIORef' (eCompiledEnds enc) (Set.insert (num, st))
                native kk f st (maybe ((if reduces then 8 * words' else words') + untils + seen) fromIntegral (kStateWords kk)) 1 (fromIntegral (sum (take first sizes))) [words']
              -- (it gives nothing: its store is its own)
              (OfStore, CStage kk f, _) -> do
                st <- state
                native kk f st (1 + untils) 0 0 [0]
              _ -> error "Loop.IR.C: a piece and its code don't match"
          (ws ++) <$> go rest
        Then' s vs rest -> (++) <$> stmt s vs <*> go rest
        blk' -> ending blk'
      ending = \case
        Then' {} -> error "Loop.IR.C: not an ending"
        End' (Finish cs) -> do
          done <- readIORef closed
          closes <- forM (zip [0 :: Int ..] cs) \(i, c) -> case c of
            -- [6, the Leave's state, 0, 1, its value, 1, its Boolean, then as
            -- a close that reads nothing]: 1 where the segment ended at
            -- that Leave
            Exited u -> do
              at <- Map.lookup (show u) <$> readIORef leaves
              case at of
                Just (st, h) -> do
                  ws <- atoms [u]
                  hs <- atoms [h]
                  pure (st, [6, st, 0, 1] ++ ws ++ [1] ++ hs ++ [2, 1, 0, 0, 0, 0, 0, 0, 0, 0])
                Nothing -> error "Loop.IR.C: an Exited of no Leave of its block"
            _ -> do
              let (kind, t) = case c of
                    Reduce t' -> (0, t')
                    Fold t' -> (1, t')
                  k = length (initial t)
              case Map.lookup i done of
                -- (the close is done by a stage: the Finish only passes over
                -- its words, which say nothing but how many it gives)
                Just st' -> do
                  st <- maybe state pure st'
                  pure (st, [2, st, 0, fromIntegral k] ++ concat (replicate k [1, 0]) ++ [0, 2, 1, 0, 0, 0, 0, 0, 0, 0, 0])
                -- the end of a reduction a loop of this block carried from
                -- segment to segment (a reach of -1): in place of what it
                -- reads, that close's block and state
                Nothing | reach t < 0 -> do
                  st <- state
                  -- (a reach of -2: it only passes the reduction on, to the
                  -- close of an enclosing block that ends it)
                  let passes = reach t < -1
                  let Total fs zs xs0 p0 cs0 r0 w0 a0 g0 = t
                  (inner, ist) <- case xs0 of
                    -- (the close's variables: the first names it)
                    Var v : _ -> maybe (error "Loop.IR.C: the end of no carried reduction") pure . Map.lookup v =<< readIORef (eCloseOf enc)
                    _ -> error "Loop.IR.C: the end of a carried reduction reads its close's variables"
                  total (Total fs zs [Lit (fromIntegral inner), Lit (fromIntegral ist)] p0 cs0 r0 w0 a0 g0) >>= \case
                    f : k' : rest -> do
                      when passes (modifyIORef' (ePassed enc) (Map.insert (num, i) (inner, ist)))
                      -- (5: compiled code keeps its state)
                      compiledEnd <- Set.member (inner, ist) <$> readIORef (eCompiledEnds enc)
                      pure (st, [if passes then 4 else if compiledEnd then 5 else 3, st, f, k'] ++ rest)
                    _ -> error "Loop.IR.C: a total"
                Nothing -> do
                  st <- state
                  total t >>= \case
                    f : k' : rest -> pure (st, [kind, st, f, k'] ++ rest)
                    _ -> error "Loop.IR.C: a total"
          modifyIORef' (eCloseStates enc) (Map.insert num (map fst closes))
          pure (sized 18 (fromIntegral (length cs) : concat (map snd closes)))
        End' (Results as) -> sized 19 . (fromIntegral (length as) :) <$> atoms as
  body <- go blk
  m <- readIORef slots
  ts <- readIORef tys
  n <- readIORef states
  let types = [if Map.findWithDefault TWord v ts == TBool then 1 else 0 | (v, _) <- bySlot (Map.toList m)]
      imports
        | num == 0 = []
        | otherwise = concat [[fromIntegral (Map.findWithDefault 0 v outer), fromIntegral s] | (v, s) <- zip imported [0 :: Int ..]]
  when (num /= 0 && any (\v -> Map.notMember v outer) imported) (error ("Loop.IR.C: a variable of no enclosing block: " ++ show [v | v <- imported, Map.notMember v outer]))
  fl0 <- readIORef flags
  eras <- Map.findWithDefault 0 num <$> readIORef (eEras enc)
  -- (the flags' second byte: how many enclosing loops' segments the block
  -- is told)
  let fl = fl0 .|. (fromIntegral eras `shiftL` 8)
  modifyIORef' (eBlocks enc) (Map.insert num ([fromIntegral (Map.size m), fromIntegral (length imports `div` 2), fromIntegral n, fl] ++ types ++ imports ++ body))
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
