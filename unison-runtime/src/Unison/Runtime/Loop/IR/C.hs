{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | The C backend of the one IR (docs/design/numerics/loop-ir.md, section
-- 7): a program as the words that the interpreter in cbits/numeric/plan.c
-- reads, and a run of it.
--
-- The translation is one case for each construct and decides nothing: a
-- variable becomes a slot of its block, an atom two words, a statement
-- its kind, its length and its parts in order.
module Unison.Runtime.Loop.IR.C
  ( run,
  )
where

import Control.Monad (forM, when)
import Data.IORef
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Primitive.ByteArray (MutableByteArray (..))
import Data.Set qualified as Set
import Data.Word (Word64)
import Foreign.ForeignPtr (mallocForeignPtrArray, withForeignPtr)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Ptr (Ptr, ptrToIntPtr)
import GHC.Exts (MutableArray#, MutableByteArray#, RealWorld)
import Unison.ABT.Normalized qualified as ABTN
import Unison.Runtime.Loop.Blocks (refuse)
import Unison.Runtime.Loop.IR
import Unison.Runtime.Loop.IR.Eval (BufOut (..), Output (..))
import Unison.Runtime.PrimArray (Kind (..), MPrimArr (..))
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.PrimArray.Lambda
  ( Encoded (..),
    Lam (..),
    encodeLam,
    freeEncoded,
    lamPassthrough,
    planBits,
  )

-- | What encoding gathers.
data Enc = Enc
  { -- | the blocks' words, by number
    eBlocks :: IORef (Map.Map Int [Int64]),
    eNextBlock :: IORef Int,
    -- | the functions' words, last first
    eFns :: IORef [[Int64]],
    -- | the plans (three words each), last first
    ePlans :: IORef [[Int64]],
    -- | what to give back when the run is over
    eEncoded :: IORef [Encoded],
    eArrays :: Map.Map V Int,
    eBufs :: Map.Map V Int
  }

-- | Runs a program on its arrays. Throws 'Blocks.Refused' if the run is
-- abandoned.
run :: Program -> [(V, MPrimArr)] -> IO Output
run (Program ins blk) arrays = do
  let bufVars = [(v, k) | (v, InBuffer k) <- ins]
  enc <-
    Enc
      <$> newIORef Map.empty
      <*> newIORef 1
      <*> newIORef []
      <*> newIORef []
      <*> newIORef []
      <*> pure (Map.fromList (zip (map fst arrays) [0 ..]))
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
  dummy <- P.newUninit Nats 1
  let step = do
        P.ArrList as <- P.arrList dummy (map snd arrays)
        r <- c_run h as 64
        if r == 0 then step else pure r
  r <- step
  done <- readIORef (eEncoded enc)
  if r < 0
    then do
      c_free h
      mapM_ freeEncoded done
      refuse
    else do
      n <- c_nresults h
      rs <- forM [0 .. n - 1] (c_result h)
      bufs <- forM (zip [0 ..] bufVars) \(i, (v, k)) -> do
        count <- fromIntegral <$> c_buf_count h i
        cols <- forM [0 .. k - 1] \j -> do
          col <- P.newUninit Nats (max 1 count)
          col <$ c_buf_copy h i (fromIntegral j) (arrOf col)
        fl <- P.newUninit Nats (max 1 count)
        c_buf_copy h i (-1) (arrOf fl)
        gaps <- c_buf_gaps h i
        pure (v, BufOut cols fl count (gaps == 0))
      c_free h
      mapM_ freeEncoded done
      pure (Output rs (Map.fromList bufs))

-- | A block's words, at its number: its slots (the variables it defines
-- and the enclosing block's that it or a block inside it reads), then its
-- statements.
block :: Enc -> Int -> Map.Map V Int -> Map.Map V Ty -> Block -> IO ()
block enc num outer outerTys blk = do
  let inputs = Set.fromList (Map.keys (eArrays enc) ++ Map.keys (eBufs enc))
      imported = [v | v <- Set.toList (ABTN.freeVars blk), Set.notMember v inputs]
  slots <- newIORef (Map.fromList (zip imported [0 ..]))
  tys <- newIORef (Map.fromList [(v, Map.findWithDefault TWord v outerTys) | v <- imported])
  states <- newIORef (0 :: Int)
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
        let caps = case ls of
              l : _ -> lamCaps l
              [] -> []
            ws =
              [fromIntegral (length ls), fromIntegral (length caps)]
                ++ map fromIntegral caps
                ++ concat [[ptr (encProg e), ptr (encScratch e), maybe (-1) fromIntegral (lamPassthrough l)] | (l, e) <- zip ls es]
        atomicModifyIORef' (eFns enc) \fs -> (ws : fs, fromIntegral (length fs))
      total (Total ls zs xs p) = do
        f <- fn ls
        zs' <- atoms zs
        xs' <- atoms xs
        p' <- atom p
        pure ([f, fromIntegral (length zs)] ++ zs' ++ [fromIntegral (length xs)] ++ xs' ++ p')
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
              -- (its captured numbers are its first arguments)
              as' <- atoms (map Lit (lamCaps lam) ++ as)
              pure (\d -> sized 1 ([d, pl, fromIntegral (length (lamCaps lam) + length as)] ++ as'))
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
        -- [state, fn, k, outs, zs, nx, xs, present]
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
      go = \case
        Then' s vs rest -> (++) <$> stmt s vs <*> go rest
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
  body <- go blk
  m <- readIORef slots
  ts <- readIORef tys
  n <- readIORef states
  let types = [if Map.findWithDefault TWord v ts == TBool then 1 else 0 | (v, _) <- sortOnSnd (Map.toList m)]
      imports = concat [[fromIntegral (Map.findWithDefault 0 v outer), fromIntegral s] | (v, s) <- zip imported [0 :: Int ..]]
  when (num /= 0 && any (\v -> Map.notMember v outer) imported) (error "Loop.IR.C: a variable of no enclosing block")
  modifyIORef' (eBlocks enc) (Map.insert num ([fromIntegral (Map.size m), fromIntegral (length imported), fromIntegral n] ++ types ++ imports ++ body))
  where
    ptr :: Ptr a -> Int64
    ptr = fromIntegral . ptrToIntPtr
    sortOnSnd = map snd . Map.toList . Map.fromList . map (\(v, s) -> (s, (v, s)))

arrOf :: MPrimArr -> MutableByteArray# RealWorld
arrOf (MPrimArr (MutableByteArray a)) = a

type Arr = MutableByteArray# RealWorld

type Arrs = MutableArray# RealWorld (MutableByteArray# RealWorld)

foreign import ccall unsafe "unison_loop_ir_new"
  c_new :: Ptr Int64 -> Int64 -> IO (Ptr ())

foreign import ccall unsafe "unison_loop_ir_run"
  c_run :: Ptr () -> Arrs -> Int64 -> IO Int64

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

foreign import ccall unsafe "unison_loop_ir_free"
  c_free :: Ptr () -> IO ()
