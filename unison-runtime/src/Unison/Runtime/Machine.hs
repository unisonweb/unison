{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UnboxedTuples #-}

module Unison.Runtime.Machine
  ( ActiveThreads,
    CCache (..),
    Combs,
    IRPrinter (..),
    Specializations,
    plainIR,
    Tracer (..),
    apply0,
    boxSlot,
    baseCCache,
    formLoopFunctionsBy,
    loopFunction,
    initialNativeCells,
    cacheAdd,
    cacheAdd0,
    LoadedBatch (..),
    loadBatch,
    eval0,
    expandSandbox,
    mCombVal,
    preEvalTopLevelConstants,
    rCombSection,
    refLookup,
    refNumTm,
    refNumsTm,
    refNumsTy,
    reifyValue,
    runKnown,
    stateBuiltin,
    KnownLimits (..),
    defaultKnownLimits,
    resolveSection,
  )
where

import Control.Concurrent (ThreadId)
import Control.Concurrent qualified as Conc
import Control.Concurrent.STM as STM
import Control.Exception
import Control.Lens
import Control.Monad.State.Strict
import Crypto.Hash (Blake2b_256, Digest, hashlazy)
import Data.Atomics qualified as Atomic
import Data.Bits (shiftR, (.&.))
import Data.ByteArray (convert)
import Data.ByteString.Builder qualified as BB
import Data.HashMap.Lazy qualified as HM
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.IntSet qualified as IS
import Data.Map.Strict qualified as M
import Data.Map.Strict.Internal qualified as M
import Data.Sequence qualified as Seq
import Data.Set qualified as S
import Data.Set qualified as Set
import Data.Text qualified as DTx
import Data.Text.IO qualified as Tx
import Data.Traversable
import Foreign.Concurrent qualified as CFPtr
import Foreign.LibFFI.Internal
import Foreign.Marshal (alloca)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr
import Foreign.Storable qualified as Store
import GHC.Conc as STM (unsafeIOToSTM)
import GHC.Float (double2Float, float2Double)
import GHC.Stack
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import Unison.ABT.Normalized qualified as ABTN
import Unison.Hash qualified as Hash
import Unison.Hash32 qualified as Hash32
import Unison.Prelude hiding (Text)
import Unison.Reference
  ( Reference,
    Reference' (Builtin),
    showShort,
    pattern Derived,
  )
import Unison.Referent (Referent, pattern Ref)
import Unison.ReferentPrime (Referent' (..))
import Unison.Runtime.ANF as ANF
  ( Cacheability (..),
    Code (..),
    PackedTag (..),
    SuperGroup,
    codeGroup,
    collectValueLinks,
    foldGroup,
    foldGroupLinks,
    maskTags,
    packTags,
  )
import Unison.Runtime.ANF qualified as ANF
import Unison.Runtime.ANF.Optimize qualified as ANF
import Unison.Runtime.ANF.POp (OpKind (..), opKind)
import Unison.Runtime.ANF.Rehash (rehashGroups)
import Unison.Runtime.ANF.Serialize (serializeValueForHash)
import Unison.Runtime.ANF.Specialize qualified as SP
import Unison.Runtime.Builtin.Decls (exceptionRef)
import Unison.Runtime.Builtin.Decls qualified as Rf
import Unison.Runtime.Foreign.Function.Type (ForeignFunc, foreignFuncBuiltinName)
import Unison.Runtime.InternalError (internalBug)
import Unison.Runtime.JIT (describeExit, initialNativeCount, jitCompileGroup, jitConfig, jitExits, jitFrames, jitPool, jitRequestCell, jitRequestGroup, jitStats, jitTracing, noteAdHocExit, noteOutput, printJITStats, stackSlots)
import Unison.Runtime.JIT.Config qualified as JIT
import Unison.Runtime.JIT.Exits
import Unison.Runtime.JIT.Frames
import Unison.Runtime.JIT.Native
import Unison.Runtime.JIT.Pool (currentPool)
import Unison.Runtime.Wide (wideOn, widePad, wideWidth)
import Unison.Util.Deque qualified as Sq
import Unison.Var qualified as Var
import Unsafe.Coerce (unsafeCoerce)
#ifdef CODE_SERIAL_CHECK
import Unison.Runtime.ANF.Serialize (serializeCode, deserializeCode)
#endif
import Data.Text qualified as Text
import Data.Vector qualified as V
import Foreign.ForeignPtr (withForeignPtr)
import Unison.Runtime.Array as PA
import Unison.Runtime.Borrowed (Borrowed (..))
import Unison.Runtime.Builtin hiding (unitValue)
import Unison.Runtime.Exception (RuntimeExn (BU, PE), die, exn)
import Unison.Runtime.Foreign.Callback qualified as Callback
import Unison.Runtime.Foreign.Dynamic qualified as DLL
import Unison.Runtime.Foreign.Function
  ( decodeVal,
    encodeVal,
    foreignCall,
    functionReplacements,
    functionUnreplacements,
    pseudoConstructors,
    writeBack,
  )
import Unison.Runtime.JIT qualified as RJIT (JIT)
import Unison.Runtime.MCode
import Unison.Runtime.MCode.Explode (Batch (..), explosions, returns)
import Unison.Runtime.MCode.Live qualified as Live
import Unison.Runtime.Machine.Primops
import Unison.Runtime.Machine.Types hiding (baseCCache)
import Unison.Runtime.Machine.Types qualified as Types
import Unison.Runtime.Optimizations (Optimization (LoopFunctions), optimizationSetting)
import Unison.Runtime.PrimitiveArray qualified as NumArr
import Unison.Runtime.PrimitiveArray.Lambda qualified as Lambda
import Unison.Runtime.Profiling
import Unison.Runtime.Referenced
import Unison.Runtime.Stack
import Unison.Runtime.TypeNumbers qualified as TN
import Unison.Runtime.TypeTags qualified as TT
import Unison.Symbol (Symbol)
import Unison.Type qualified as Rf
import Unison.Util.BiMap qualified as BM
import Unison.Util.Bytes qualified as Bytes
import Unison.Util.EnumContainers as EC
import Unison.Util.Text qualified as Util.Text
import UnliftIO qualified
import UnliftIO.Concurrent qualified as UnliftIO

#ifdef STACK_CHECK
import Unison.Debug qualified as Debug
#endif

#ifdef OPT_CHECK
import Test.Inspection qualified as TI
#endif

info :: (Show a) => String -> a -> IO ()
info ctx x = infos ctx (show x)

infos :: String -> String -> IO ()
infos ctx s = putStrLn $ ctx ++ ": " ++ s

-- Entry point for evaluating a section
eval0 ::
  (RuntimeProfiler p) => CCache p -> ActiveThreads -> MSection -> IO ()
eval0 env !activeThreads !co = do
  stk <- alloc (stackSlots (jit env))
  cmbs <- readTVarIO $ combs env
  (henv, k) <- do
    rfTy <- TN.typeNumberMap
    rfTm <- readTVarIO (refTm env)
    topHEnv cmbs rfTy rfTm
  (tick, cancelTicks) <- startTicker $ profiler env
  eval tick env henv activeThreads stk (k KE) (CIx dummyRef 0 0) co
    `finally` cancelTicks
{-# SPECIALIZE eval0 ::
  CCache () -> ActiveThreads -> MSection -> IO ()
  #-}
{-# SPECIALIZE eval0 ::
  CCache ProfileComm -> ActiveThreads -> MSection -> IO ()
  #-}

mCombVal :: CombIx -> MComb -> Val
mCombVal cix (RComb (Comb comb _)) =
  BoxedVal (PAp cix comb nullSeg)
mCombVal _ (RComb (CachedVal _ clo)) = clo

topAEnv ::
  EnumMap Word64 MCombs ->
  M.Map Reference Word64 ->
  M.Map Reference Word64 ->
  IO (AEnv, K -> K)
topAEnv combs rfTy rfTm
  | Just n <- M.lookup exceptionRef rfTy,
    rcrf <- Builtin (DTx.pack "raise"),
    Just j <- M.lookup rcrf rfTm,
    cix <- CIx rcrf j 0,
    clo <- mCombVal cix $ rCombSection combs cix = do
      r <- newIORef BlackHole
      let ar = ARef r
      ahv <- extendPAp clo . BoxedVal $ Affine (setSingleton n) mempty ar
      writeIORef r ahv
      pure (EC.mapSingleton n ar, AMark 0 mempty ar)
topAEnv _ _ _ = pure (emptyAEnv, id)

topHEnv ::
  EnumMap Word64 MCombs ->
  M.Map Reference Word64 ->
  M.Map Reference Word64 ->
  IO (HEnv, K -> K)
topHEnv combs rfTy rfTm =
  first (flip HEnv emptyDEnv) <$> topAEnv combs rfTy rfTm

-- Entry point for evaluating a numbered combinator.
-- An optional callback for the base of the stack may be supplied.
--
-- This is the entry point actually used in the interactive
-- environment currently.
apply0 ::
  (RuntimeProfiler p) =>
  Maybe (XStack -> IO ()) ->
  CCache p ->
  ActiveThreads ->
  Word64 ->
  IO ()
apply0 !callback env !threadTracker !i = do
  stk <- alloc (stackSlots (jit env))
  cmbrs <- readTVarIO $ combRefs env
  cmbs <- readTVarIO $ combs env
  (henv, kf) <- do
    rfTy <- TN.typeNumberMap
    rfTm <- readTVarIO (refTm env)
    topHEnv cmbs rfTy rfTm
  r <- case EC.lookup i cmbrs of
    Just r -> pure r
    Nothing -> die [] "apply0: missing reference to entry point"
  let entryCix = (CIx r i 0)
  case unRComb $ rCombSection cmbs entryCix of
    Comb entryComb _ -> do
      (tick, cancelTicks) <- startTicker $ profiler env
      apply
        tick
        env
        henv
        threadTracker
        stk
        (kf k0)
        True
        ZArgs
        (BoxedVal $ PAp entryCix entryComb nullSeg)
        `finally` cancelTicks
    -- if it's cached, we can just finish
    CachedVal _ val -> bump stk >>= \stk -> poke stk val
  where
    k0 = fromMaybe KE (callback <&> \cb -> CB . Hook $ \stk -> cb stk)
{-# SPECIALIZE apply0 ::
  Maybe (XStack -> IO ()) ->
  CCache () ->
  ActiveThreads ->
  Word64 ->
  IO ()
  #-}
{-# SPECIALIZE apply0 ::
  Maybe (XStack -> IO ()) ->
  CCache ProfileComm ->
  ActiveThreads ->
  Word64 ->
  IO ()
  #-}

-- Apply helper currently used for forking. Creates the new stacks
-- necessary to evaluate a closure with the provided information.
apply1 ::
  (RuntimeProfiler p) =>
  (Stack -> IO ()) ->
  CCache p ->
  ActiveThreads ->
  Val ->
  IO ()
apply1 callback env threadTracker clo = do
  stk <- alloc (stackSlots (jit env))
  (tick, cancelTicks) <- startTicker $ profiler env
  apply tick env (HEnv emptyAEnv emptyDEnv) threadTracker stk k0 True ZArgs clo
    `finally` cancelTicks
  where
    k0 = CB $ Hook (\stk -> callback $ packXStack stk)
{-# INLINE apply1 #-}

unitValue :: Val
unitValue = BoxedVal $ unitClosure
{-# NOINLINE unitValue #-}

litToVal :: MLit -> Val
litToVal = \case
  MT t -> BoxedVal $ TextC t
  MM r -> BoxedVal $ Foreign (WrapReferent r)
  MY r -> BoxedVal $ Foreign (WrapReference r)
  MI i -> IntVal i
  MN n -> NatVal n
  MC c -> CharVal c
  MD d -> DoubleVal d
{-# INLINE litToVal #-}

#ifdef STACK_CHECK
debugger :: (Show a) => Stack -> String -> a -> Bool
debugger stk msg a = unsafePerformIO $ do
  dumpStack stk
  Debug.debugLogM Debug.Interpreter (msg ++ ": " ++ show a)
  pure False

dumpStack :: Stack -> IO ()
dumpStack stk@(Stack ap fp sp _ustk _bstk)
  | sp - fp < 0 = Debug.debugLogM Debug.Interpreter "Stack before 👇: Empty"
  | otherwise = do
      stkLocals <- for [0 .. ((sp - fp) - 1)] $ \i -> do
        peekOff stk i
      Debug.debugM Debug.Interpreter "Stack frame locals 👇:" stkLocals
      stkArgs <- for [0 .. ((fp - ap) - 1)] $ \i -> do
        peekOff stk (i + (sp - fp))
      Debug.debugM Debug.Interpreter "Stack args 👇:" stkArgs
#endif

-- | Execute an instruction
--
-- Note: both `env` and `henv` are intentionally not strict arguments.
-- It seems to be slower to unpack them into many arguments. `env` is
-- never modified, so this is no worry. `henv` is modified, but it is
-- immediately evaluated when created to avoid thunks building up, so
-- that it doesn't need to be a strict argument.
exec ::
  (RuntimeProfiler prof) =>
  CCache prof ->
  HEnv ->
  ActiveThreads ->
  Stack ->
  K ->
  CombIx ->
  MInstr ->
  IO (Bool, HEnv, Stack, K)
-- | `Meta.hashText`: a `meta.Hash` value (a `Data1`-wrapped
-- `Bytes` payload) rendered as its `#<base32>` source form, so
-- pure formatters can emit reparseable derived references.
-- Non-hash inputs render as empty text.
metaHashText :: Val -> Val
metaHashText = \case
  BoxedVal (Data1 _ (BoxedVal (BytesC b))) ->
    BoxedVal
      ( TextC
          ( Util.Text.fromText
              ("#" <> Hash32.toText (Hash32.fromHash (Hash.fromByteString (Bytes.toByteString b))))
          )
      )
  _ -> BoxedVal (TextC Util.Text.empty)

#ifdef STACK_CHECK
exec _ _ !_ !stk !_ !_ instr
  | debugger stk "exec" instr = undefined
#endif
exec _ henv !_activeThreads !stk !k _ (Info tx) = do
  info tx stk
  info tx k
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Name r args) = do
  v <- resolve env henv stk r
  stk <- name stk args v
  pure (False, henv, stk, k)
exec _ henv !_activeThreads !stk !k _ (SetAff u i j) =
  bpeekOff stk i >>= \case
    Affine ps _ ar@(ARef r) -> do
      bpeekOff stk j >>= writeIORef r
      henv <-
        if u
          then do
            aenv <-
              evaluate $ EC.unionWith const (mapFromSet ps ar) (aenv henv)
            evaluate $ henv {aenv = aenv}
          else pure henv
      pure (False, henv, stk, k)
    _ -> die [] "SetAff called with bad handler reference"
exec _ henv !_activeThreads !stk !k _ (Capture p) = do
  (cap, denv, stk, k) <- splitCont (denv henv) stk k p
  stk <- bump stk
  poke stk cap
  henv <- evaluate $ henv {denv = denv}
  pure (False, henv, stk, k)
exec _ _henv !_activeThreads !stk !k _ (Discard i) = do
  bpeekOff stk i >>= \case
    Affine _ _ r -> do
      (aenv, stk, k) <- abortCont stk k r
      henv <- evaluate $ HEnv aenv emptyDEnv
      pure (False, henv, stk, k)
    _ -> die [] "Discard called with bad handler reference"
exec _env henv0 !_activeThreads !stk !k _ (InLocal i) = do
  bpeekOff stk i >>= \case
    Affine _ aenv _ -> do
      (stk, a) <- saveArgs stk
      henv <- evaluate $ HEnv aenv emptyDEnv
      pure (False, henv, stk, Local henv0 a k)
    v -> die [] $ "InLocal called with bad handler reference\n" ++ show v
exec env henv !_activeThreads !stk !k _ (Prim1 CACH i)
  | sandboxed env = die [] "attempted to use sandboxed operation: cache"
  | otherwise = do
      arg <- peekOffS stk i
      news <- decodeCacheArgument arg
      unknown <- cacheAdd news env
      stk <- bump stk
      pokeS
        stk
        (Sq.fromList $ encodeVal . Ref <$> unknown)
      pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim1 LOAD i)
  | sandboxed env = die [] "attempted to use sandboxed operation: load"
  | otherwise = do
      v <- peekOffBi stk i
      stk <- bumpn stk 2
      reifyValue env v >>= \case
        Left miss -> do
          pokeOffS stk 1 $
            Sq.fromList $
              encodeVal . Ref <$> miss
          pokeTag stk 0
        Right x -> do
          pokeOff stk 1 x
          pokeTag stk 1
      pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim1 VALU i) = do
  c <- peekOff stk i
  stk <- bump stk
  pokeBi stk =<< reflectValue env c
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim1 SPEC i) = do
  v <- peekOff stk i
  v <- specializeClosure env v
  stk <- bump stk
  poke stk v
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim1 RTIR i) = do
  v <- peekOff stk i
  ir <- runtimeIR env v
  stk <- bump stk
  pokeBi stk ir
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim1 MDCM i) = do
  v <- peekOff stk i
  stk <- bump stk
  -- Dispatch to the metaDecompile function installed on the
  -- 'CCache'. At evaluation time, 'Unison.Runtime.Interface'
  -- overrides this with an EvalCtx-aware version that re-reads
  -- combRefs + decompTm on each call (so closures freshly compiled
  -- by the watched expression itself also expand correctly);
  -- 'baseCCache' supplies a stub that errors if no installer ran.
  poke stk =<< metaDecompile (metaCallbacks env) v
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim1 MNOR i) = do
  v <- peekOff stk i
  stk <- bump stk
  poke stk (metaNormalize (metaCallbacks env) v)
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim1 MTYC i) = do
  v <- peekOff stk i
  stk <- bump stk
  poke stk =<< metaTypecheck (metaCallbacks env) v
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim1 MLOD i) = do
  v <- peekOff stk i
  stk <- bump stk
  -- Dispatch to the metaLoad function installed on the CCache.
  -- 'Unison.Runtime.Interface' installs an implementation that
  -- looks up the referenced term in the runtime's CodeLookup and
  -- packages the source-level Term as a meta.Term meta.TermF Val
  -- via 'MetaDecompile.convertTerm'.
  poke stk =<< metaLoad (metaCallbacks env) v
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim1 MSTR i) = do
  v <- peekOff stk i
  stk <- bump stk
  -- Dispatch to the metaStore function installed on the CCache.
  -- 'Unison.Runtime.Interface' installs an implementation that
  -- decodes the meta.Term, typechecks it, hashes it, and persists
  -- it via the MetaPutTerm callback the caller wired up; baseCCache
  -- supplies a stub that errors.
  poke stk =<< metaStore (metaCallbacks env) v
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim1 MDDS i) = do
  v <- peekOff stk i
  stk <- bump stk
  -- Dispatch to metaDataDeclShape installed on the CCache.
  poke stk =<< metaDataDeclShape (metaCallbacks env) v
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim1 MLNR i) = do
  v <- peekOff stk i
  stk <- bump stk
  poke stk =<< metaLinkRef (metaCallbacks env) v
  pure (False, henv, stk, k)
exec _env henv !_activeThreads !stk !k _ (Prim1 MHTX i) = do
  v <- peekOff stk i
  stk <- bump stk
  poke stk (metaHashText v)
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim1 MDTM i) = do
  v <- peekOff stk i
  stk <- bump stk
  poke stk =<< metaDeleteTerm (metaCallbacks env) v
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim1 MLKP i) = do
  v <- peekOff stk i
  stk <- bump stk
  poke stk =<< metaLookup (metaCallbacks env) v
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim1 MDPS i) = do
  v <- peekOff stk i
  stk <- bump stk
  poke stk =<< metaDependents (metaCallbacks env) v
  pure (False, henv, stk, k)
exec env henv !activeThreads !stk !k _ (Prim1 op i) | op == MEVL || op == MRUN = do
  target <- case op of
    MRUN -> peekOff stk i >>= metaPrepare (metaCallbacks env)
    _ ->
      peekOffBi @Referent stk i >>= \case
        Con' {} -> pure (Left "Meta.eval: expected a term link, got a constructor")
        Ref' ref -> pure (Right ref)
  result <- case target of
    Left err -> pure (Left err)
    Right ref -> do
      rtm <- readTVarIO (refTm env)
      case M.lookup ref rtm of
        Nothing -> pure (Left "Meta.eval: term is not in the runtime cache")
        Just w -> do
          cmbs <- readTVarIO (combs env)
          let entryCix = CIx ref w 0
          case unRComb $ rCombSection cmbs entryCix of
            CachedVal _ val -> pure (Right val)
            Comb (LamI 0 _ _ _) _ -> do
              captured <- newIORef (Left "Meta.eval: no result")
              let hook xstk = boxSlot (packXStack xstk) 0 >>= writeIORef captured . Right
              apply0 (Just hook) env activeThreads w
              readIORef captured
            -- Reify a function without calling it with missing arguments.
            Comb entryComb _ ->
              pure (Right (BoxedVal $ PAp entryCix entryComb nullSeg))
  stk <- bump stk
  poke stk =<< metaEval (metaCallbacks env) result
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim1 op i) = do
  stk <- prim1 env stk op i
  pure (False, henv, stk, k)
exec _ _ !_activeThreads !stk !k cix (Prim2 THRO i j) = do
  name <- peekOffBi @Util.Text.Text stk i
  x <- peekOff stk j
  () <- throwIO $ BU (traceK r k) (Util.Text.toText name) x
  error "throwIO should never return"
  where
    r = combRef cix
exec env henv !_activeThreads !stk !k _ (Prim2 TRCE i j)
  | sandboxed env = pure (False, henv, stk, k)
  | otherwise = do
      tx <- peekOffBi stk i
      clo <- peekOff stk j
      specs <- readTVarIO (specializations env)
      case tracer env specs True clo of
        NoTrace -> pure ()
        SimpleTrace str -> do
          putStrLn $ "trace: " ++ Util.Text.unpack tx
          putStrLn str
        MsgTrace msg ugl pre -> do
          putStrLn $ "trace: " ++ Util.Text.unpack tx
          putStrLn ""
          putStrLn msg
          putStrLn "\nraw structure:\n"
          putStrLn ugl
          putStrLn "partial decompilation:\n"
          putStrLn pre
      pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim2 MATM i j) = do
  v1 <- peekOff stk i
  v2 <- peekOff stk j
  stk <- bump stk
  -- Dispatch to metaAliasTerm installed on the CCache.
  poke stk =<< metaAliasTerm (metaCallbacks env) v1 v2
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim2 MATY i j) = do
  v1 <- peekOff stk i
  v2 <- peekOff stk j
  stk <- bump stk
  poke stk =<< metaAliasType (metaCallbacks env) v1 v2
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (Prim2 MMTM i j) = do
  v1 <- peekOff stk i
  v2 <- peekOff stk j
  stk <- bump stk
  poke stk =<< metaMoveTerm (metaCallbacks env) v1 v2
  pure (False, henv, stk, k)
exec env henv !_trackThreads !stk !k _ (Prim2 op i j) = do
  stk <- primxx env stk op i j
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (RefCAS refI ticketI valI)
  | sandboxed env = die [] "attempted to use sandboxed operation: Ref.cas"
  | otherwise = do
      (ref :: IORef Val) <- peekOffBi stk refI
      -- Note that the CAS machinery is extremely fussy w/r to whether things are forced because it
      -- uses unsafe pointer equality. The only way we've gotten it to work as expected is with liberal
      -- forcing of the values and tickets.
      !(ticket :: Atomic.Ticket Val) <- peekOffBi stk ticketI
      v <- peekOff stk valI
      (r, _) <- Atomic.casIORef ref ticket v
      stk <- bump stk
      pokeBool stk r
      pure (False, henv, stk, k)
exec _ henv !_activeThreads !stk !k _ (Pack t args) = do
  clo <- buildData stk t args
  stk <- bump stk
  bpoke stk clo
  pure (False, henv, stk, k)
exec _ henv !_activeThreads !stk !k _ (PackWide (PackedTag t) base args) = do
  -- one case per field count, like dataBranch's, so that nothing is
  -- allocated on the way; the fields are read before the slots are
  -- written, since at the base the new slots overlap the frame
  stk <- case args of
    ZArgs -> do
      stk <- group stk
      stk <$ upokeT stk (fromIntegral t) (witnessTag 0)
    VArg1 i -> do
      a <- peekOff stk i
      stk <- group stk
      pokeOff stk 1 a
      stk <$ upokeT stk (fromIntegral t) (witnessTag 1)
    VArg2 i j -> do
      a <- peekOff stk i
      b <- peekOff stk j
      stk <- group stk
      pokeOff stk 1 a
      pokeOff stk 2 b
      stk <$ upokeT stk (fromIntegral t) (witnessTag 2)
    VArgN as -> do
      -- more fields than wideK allows today: pushed on top, then moved
      -- to the base by the yield like any other group
      let n = PA.sizeofPrimArray as
          copy stk j
            | j > n = pure ()
            | otherwise = do
                v <- peekOff stk (PA.indexPrimArray as (j - 1) + wideWidth)
                pokeOff stk j v
                copy stk (j + 1)
      stk <- bumpn stk wideWidth
      copy stk 1
      stk <$ upokeT stk (fromIntegral t) (witnessTag n)
    _ -> die [] "PackWide: unexpected argument form"
  pure (False, henv, stk, k)
  where
    -- the group's slots: on top of the frame, or as the whole frame
    group stk
      | base = discardFrame stk >>= \stk -> bumpn stk wideWidth
      | otherwise = bumpn stk wideWidth
exec _ henv !_activeThreads !stk !k _ (Box i) = do
  peekOff stk i >>= \case
    Val t (UnboxedTypeTag (WitnessTag n)) -> do
      let pt = PackedTag (fromIntegral t)
      clo <- buildDataAt stk pt n (i + 1 +)
      pokeOff stk i (BoxedVal clo)
    _ -> pure ()
  pure (False, henv, stk, k)
exec _ henv !_activeThreads !stk !k _ (RecPack shape args) = do
  clo <- buildRec stk shape args
  stk <- bump stk
  bpoke stk clo
  pure (False, henv, stk, k)
exec _ henv !_activeThreads !stk !k _ (RecUnpack desiredFields recIndex) = do
  bpeekOff stk recIndex >>= \case
    RecordG shape vals -> do
      -- The slot a field sits in depends on the *value's* shape, not the
      -- pattern's: one pattern matches records of several shapes, in which a
      -- given field may sit at a different slot.
      let seg =
            V.toList desiredFields
              <&> (\f -> vals V.! shapeSlot shape f)
              & segFromList
      stk' <- dumpSeg stk seg S
      pure (False, henv, stk', k)
    _ -> die [] "RecUnpack called on non-record value"
exec _ henv !_activeThreads !stk !k _ (RecSet field args) = do
  case args of
    VArg2 recI valI -> do
      rv <- bpeekOff stk recI
      nv <- peekOff stk valI
      case rv of
        RecordG shape vals -> do
          -- The value's own shape says which slot the field sits in.
          let pos = shapeSlot shape field
          stk <- bump stk
          bpoke stk . RecordG shape $ vals V.// [(pos, nv)]
          pure (False, henv, stk, k)
        _ -> die [] "RecSet called on non-record value"
    _ -> die [] "RecSet called with unexpected arguments"
exec _ henv !_activeThreads !stk !k _ (Print i) = do
  t <- peekOffBi stk i
  Tx.putStrLn (Util.Text.toText t)
  pure (False, henv, stk, k)
exec _ henv !_activeThreads !stk !k _ (Lit ml) = do
  stk <- bump stk
  poke stk $ litToVal ml
  pure (False, henv, stk, k)
exec _ henv !_activeThreads !stk !k _ (Reset ps nhi mah)
  -- if denv is null, and there's an affine handler, use it
  | HEnv aenv0 denv0 <- henv,
    null denv0,
    Just ahi <- mah = do
      (stk, a) <- saveArgs stk
      ahv0 <- peekOff stk ahi
      r <- newIORef BlackHole
      let ar = ARef r
          -- evaluated: the JIT's handler code reads it from the stack
          !aff = Affine ps aenv0 ar
      ahv <- extendPAp ahv0 (BoxedVal aff)
      writeIORef r ahv
      aenv <- evaluate $ EC.unionWith const (mapFromSet ps ar) aenv0
      henv <- evaluate $ henv {aenv = aenv}
      pure (False, henv, stk, AMark a aenv0 ar k)
  | HEnv aenv0 denv0 <- henv = do
      (stk, a) <- saveArgs stk
      nh <- peekOff stk nhi
      denv <- evaluate $ EC.unionWith const (mapFromSet ps nh) denv0
      henv <- evaluate $ HEnv aenv0 denv
      clos <- evaluate $ EC.restrictKeys denv0 ps
      pure (False, henv, stk, Mark a ps clos k)
exec _ henv !_activeThreads !stk !k _ (Seq as) = do
  l <- closureArgs stk as
  stk <- bump stk
  pokeS stk $ Sq.fromList l
  pure (False, henv, stk, k)
exec env henv !_activeThreads !stk !k _ (ForeignCall _ func args) = do
  (b, stk) <- exStackIOToIO $ foreignCall func args (unpackXStack stk)
  -- for the JIT's per-output statistics; nothing unless they are on
  noteOutput (jit env) func
  pure (b, henv, stk, k)
exec env henv !activeThreads !stk !k _ (Fork i)
  | sandboxed env = die [] "attempted to use sandboxed operation: fork"
  | otherwise = do
      tid <- forkEval env activeThreads =<< peekOff stk i
      stk <- bump stk
      bpoke stk . Foreign . WrapThreadId $ tid
      pure (False, henv, stk, k)
exec env henv !activeThreads !stk !k _ (Atomically i)
  | sandboxed env = die [] $ "attempted to use sandboxed operation: atomically"
  | otherwise = do
      v <- peekOff stk i
      stk <- bump stk
      atomicEval env activeThreads (poke stk) v
      pure (False, henv, stk, k)
exec env henv !activeThreads !stk !k _ (TryForce i)
  | sandboxed env = die [] $ "attempted to use sandboxed operation: tryForce"
  | otherwise = do
      v <- peekOff stk i
      stk <- bump stk -- Bump the boxed stack to make a slot for the result, which will be written in the callback if we succeed.
      ev <- Control.Exception.try $ nestEval env activeThreads (poke stk) v
      stk <- encodeExn stk ev
      pure (False, henv, stk, k)
exec env henv !activeThreads !stk !k _ (NewForeignPtr i j)
  | sandboxed env =
      die [] "attempted to use sandboxed operation: ForeignPtr.new"
  | otherwise = do
      fin <- peekOff stk i
      p <- peekOffBi stk j
      let thunk = nestEval env activeThreads (const $ pure ()) fin
      fp <- CFPtr.newForeignPtr p thunk
      stk <- bump stk
      pokeBi stk fp
      pure (False, henv, stk, k)
exec env henv !activeThreads !stk !k _ (AddFinalizer i j)
  | sandboxed env =
      die [] "attempted to use sandboxed operation: ForeignPtr.addFinalizer"
  | otherwise = do
      fp <- peekOffBi stk i
      fin <- peekOff stk j
      CFPtr.addForeignPtrFinalizer fp $
        nestEval env activeThreads (const $ pure ()) fin
      pure (False, henv, stk, k)
exec env henv !activeThreads !stk !k _ (MkCallback i j)
  | sandboxed env =
      die [] "attempted to use sandboxed operation: FFI.newCallback"
  | otherwise = do
      spec <- peekOffBi stk i
      fn <- peekOff stk j
      -- The C side calls this later with its own arguments (decoded directly
      -- onto a stack); running the Unison function needs the live code
      -- environment, which only exists here.
      let run = applyToStackArgs env activeThreads fn
      cb <- Callback.mkCallback spec run
      stk <- bump stk
      pokeBi stk cb
      pure (False, henv, stk, k)
exec _ henv !_activeThreads !stk !k _ DLLCall = do
  cf <- peekBi stk
  let n = DLL.numArgs $ DLL.cSpec cf
  -- Note: pre-bump, because you can't pass stk out of these blocks
  -- without boxing (or customizing allocaArray).
  stk <- bump stk
  allocaArray n \storage ->
    allocaArray n \cArgs ->
      alloca \(cRet :: Ptr Int) -> do
        copyArgs stk (DLL.cffArgs cf) storage cArgs do
          DLL.callForeign cf cArgs cRet
          case DLL.cffResult cf of
            DLL.I8 -> Store.peek (castPtr cRet) >>= pokeI stk . fi8
            DLL.I16 -> Store.peek (castPtr cRet) >>= pokeI stk . fi16
            DLL.I32 -> Store.peek (castPtr cRet) >>= pokeI stk . fi32
            DLL.I64 -> Store.peek cRet >>= pokeI stk
            DLL.U8 -> Store.peek (castPtr cRet) >>= pokeN stk . fu8
            DLL.U16 -> Store.peek (castPtr cRet) >>= pokeN stk . fu16
            DLL.U32 -> Store.peek (castPtr cRet) >>= pokeN stk . fu32
            DLL.U64 -> Store.peek (castPtr cRet) >>= pokeN stk
            DLL.F32 -> Store.peek (castPtr cRet) >>= pokeD stk . ff32
            DLL.D64 -> Store.peek (castPtr cRet) >>= pokeD stk
            DLL.Void -> poke stk unitValue
            DLL.Ptr ->
              Store.peek (castPtr cRet) >>= writeBack @(Ptr ()) stk
            DLL.MBArr ->
              die [] $ "unexpected array result from DLL function"
            DLL.Fun ->
              die [] $ "unexpected function-pointer result from DLL function"
  pure (False, henv, stk, k)
exec _ henv !_activeThreads !stk !k _ (KeepAlive i) = do
  x <- bpeekOff stk i
  (stk, a) <- saveArgs stk
  pure (False, henv, stk, Keep x a k)
exec _ _ !_ !_ !_ _ (SandboxingFailure t) = do
  die [] $ "Attempted to use disallowed builtin in sandboxed environment: " <> DTx.unpack t
{-# INLINE exec #-}

fi8 :: Int8 -> Int
fi8 = fromIntegral

ti8 :: Int -> Int8
ti8 = fromIntegral

fu8 :: Word8 -> Word64
fu8 = fromIntegral

tu8 :: Word64 -> Word8
tu8 = fromIntegral

fi16 :: Int16 -> Int
fi16 = fromIntegral

ti16 :: Int -> Int16
ti16 = fromIntegral

fi32 :: Int32 -> Int
fi32 = fromIntegral

ti32 :: Int -> Int32
ti32 = fromIntegral

fu32 :: Word32 -> Word64
fu32 = fromIntegral

tu32 :: Word64 -> Word32
tu32 = fromIntegral

fu16 :: Word16 -> Word64
fu16 = fromIntegral

tu16 :: Word64 -> Word16
tu16 = fromIntegral

tf32 :: Double -> Float
tf32 = double2Float

ff32 :: Float -> Double
ff32 = float2Double

-- Copies unison stack values into temporary space appropriate for
-- calling libffi. The latter takes all arguments as pointers, so we
-- need to copy the arguments to pinned memory to have a stable
-- location. All our FFI arguments are 64-bit or smaller, though, so
-- we can just use a contiguous array with as many 8 byte slots as
-- there are arguments, possibly using only portions of some slots.
copyArgs ::
  Stack -> [DLL.FFType] -> Ptr Int -> Ptr (Ptr CValue) -> IO () -> IO ()
copyArgs !stk tys p0 h0 next = go 2 tys p0 h0
  where
    go !i (a : as) !p !h = store a i p do
      Store.poke h (castPtr p)
      go (i + 1) as (plusPtr p szp) (plusPtr h szh)
    go _ _ _ _ = next

    -- special case non-64-bit values for conversions, otherwise just
    -- copy bytes.
    store DLL.I32 i p nx =
      upeekOff stk i >>= Store.poke (castPtr p) . ti32 >> nx
    store DLL.U32 i p nx =
      peekOffN stk i >>= Store.poke (castPtr p) . tu32 >> nx
    store DLL.I16 i p nx =
      upeekOff stk i >>= Store.poke (castPtr p) . ti16 >> nx
    store DLL.U16 i p nx =
      peekOffN stk i >>= Store.poke (castPtr p) . tu16 >> nx
    store DLL.I8 i p nx =
      upeekOff stk i >>= Store.poke (castPtr p) . ti8 >> nx
    store DLL.U8 i p nx =
      peekOffN stk i >>= Store.poke (castPtr p) . tu8 >> nx
    store DLL.F32 i p nx =
      peekOffD stk i >>= Store.poke (castPtr p) . tf32 >> nx
    store DLL.MBArr i p nx =
      -- (a PinnedByteArray: on the heap, or outside it, Unison.Runtime.Borrowed)
      bpeekOff stk i >>= \case
        Foreign (WrapBorrowed b) ->
          withForeignPtr (bKeep b) \_ -> Store.poke (castPtr p) (bAddr b) >> nx
        _ -> do
          mb <- peekOffBi stk i
          withMutableByteArrayContents mb \ptr ->
            Store.poke (castPtr p) ptr >> nx
    store DLL.Ptr i p nx = do
      peekOffBi @(Ptr ()) stk i >>= Store.poke (castPtr p) >> nx
    store DLL.Fun i p nx = do
      cf <- peekOffBi @DLL.CDynFunc stk i
      case cf of
        DLL.CDynFunc _ _ f _ ->
          Store.poke (castPtr p) (castFunPtr f :: FunPtr ()) >> nx
    store _ i p nx =
      upeekOff stk i >>= Store.poke p >> nx
    {-# INLINE store #-}

    szp = Store.sizeOf (0 :: Int)
    szh = Store.sizeOf (undefined :: Ptr CValue)
{-# INLINE copyArgs #-}

encodeExn ::
  Stack ->
  Either SomeException () ->
  IO Stack
encodeExn stk exc = do
  case exc of
    Right () -> do
      stk <- bump stk
      stk <$ pokeTag stk 1
    Left exn -> do
      -- If we hit an exception, we have one unused slot on the stack
      -- from where the result _would_ have been placed.
      -- So here we bump one less than it looks like we should, and re-use
      -- that slot.
      stk <- bumpn stk 3
      pokeTag stk 0
      bpokeOff stk 1 $ Foreign (WrapReference link)
      pokeOffBi stk 2 msg
      stk <$ pokeOff stk 3 extra
      where
        disp :: (Exception e) => e -> Util.Text.Text
        disp = Util.Text.pack . show
        (link, msg, extra)
          | Just (ioe :: IOException) <- fromException exn =
              (Rf.ioFailureRef, disp ioe, unitValue)
          | Just re <- fromException exn = case re of
              PE _stk _issues msg ->
                (Rf.runtimeFailureRef, Util.Text.fromText msg, unitValue)
              BU _ tx val -> (Rf.runtimeFailureRef, Util.Text.fromText tx, val)
          | Just (ae :: ArithException) <- fromException exn =
              (Rf.arithmeticFailureRef, disp ae, unitValue)
          | Just (nae :: NestedAtomically) <- fromException exn =
              (Rf.stmFailureRef, disp nae, unitValue)
          | Just (be :: BlockedIndefinitelyOnSTM) <- fromException exn =
              (Rf.stmFailureRef, disp be, unitValue)
          | Just (be :: BlockedIndefinitelyOnMVar) <- fromException exn =
              (Rf.ioFailureRef, disp be, unitValue)
          | Just (ie :: AsyncException) <- fromException exn =
              (Rf.threadKilledFailureRef, disp ie, unitValue)
          | Just (ie :: UnliftIO.AsyncCancelled) <- fromException exn =
              (Rf.asyncCancelledFailureRef, disp ie, unitValue)
          | Just (Panic msg v) <- fromException exn,
            msg <- Util.Text.pack $ "panic: " ++ msg =
              (Rf.miscFailureRef, msg, fromMaybe unitValue v)
          | otherwise = (Rf.miscFailureRef, disp exn, unitValue)

-- | Evaluate a section
--
-- Note: both `env` and `henv` are intentionally not strict arguments.
-- It seems to be slower to unpack them into many arguments. `env` is
-- never modified, so this is no worry. `henv` is modified, but it is
-- immediately evaluated when created to avoid thunks building up, so
-- that it doesn't need to be a strict argument.
eval' ::
  (RuntimeProfiler prof) =>
  Ticker prof ->
  CCache prof ->
  HEnv ->
  ActiveThreads ->
  Stack ->
  K ->
  CombIx ->
  MSection ->
  IO ()
#ifdef STACK_CHECK
eval' !_ _ _ !_ !stk !_ !_ section
  | debugger stk "eval" section = undefined
#endif
eval' !yld env henv !activeThreads !stk !k r (Match i (TestT df cs)) = do
  t <- peekOffBi stk i
  eval yld env henv activeThreads stk k r $ selectTextBranch t df cs
eval' !yld env henv !activeThreads !stk !k r (Match i (TestY df cs)) = do
  b <- peekOffBi stk i
  eval yld env henv activeThreads stk k r $ selectBytesBranch b df cs
eval' !yld env henv !activeThreads !stk !k r (Match i br) = do
  n <- peekOffN stk i
  eval yld env henv activeThreads stk k r $ selectBranch n br
eval' !yld env henv !activeThreads !stk !k r (DMatch mr i br) = do
  (nx, stk) <- dataBranch mr stk i br =<< bpeekOff stk i
  eval yld env henv activeThreads stk k r nx
eval' !yld env henv !activeThreads !stk !k r (NMatch _mr i br) = do
  n <- peekOffN stk i
  eval yld env henv activeThreads stk k r $ selectBranch n br
eval' !yld env henv !activeThreads !stk !k r (RMatch i pu br) = do
  (t, stk) <- dumpDataValNoTag stk =<< peekOff stk i
  if t == TT.pureEffectTag
    then eval yld env henv activeThreads stk k r pu
    else case ANF.unpackTags t of
      (ANF.rawTag -> e, ANF.rawTag -> t)
        | Just ebs <- EC.lookup e br ->
            eval yld env henv activeThreads stk k r $ selectBranch t ebs
        | otherwise -> unhandledAbilityRequest
eval' !yld env henv !activeThreads !stk !k here (Yield args)
  | asize stk > 0,
    Just i <- yieldedFunction args = do
      checkTicker yld here k
      peekOff stk i >>= apply yld env henv activeThreads stk k False ZArgs
  | otherwise = do
      checkTicker yld here k
      let n = yieldedCount stk args
      stk <- moveArgs stk args
      stk <- padYield n stk
      stk <- frameArgs stk
      yield yld env henv activeThreads stk k
eval' !yld env henv !activeThreads !stk !k here (App ck r args) = do
  checkTicker yld here k
  resolve env henv stk r
    >>= apply yld env henv activeThreads stk k ck args
eval' !yld env henv !activeThreads !stk !k here (Call ck combIx rcomb args) = do
  checkTicker yld here k
  enter yld env henv activeThreads stk k combIx ck args rcomb
eval' !yld env henv !activeThreads !stk !k _ (Jump i args) =
  bpeekOff stk i >>= jump yld env henv activeThreads stk k args
eval' !yld env henv !activeThreads !stk !k r (Let nw cix f sect cell) = do
  (stk, fsz, asz) <- saveFrame stk
  eval
    yld
    env
    henv
    activeThreads
    stk
    (Push fsz asz cix f sect cell k)
    r
    nw
eval' !yld env henv !activeThreads !stk !k r (Ins i nx) = do
  exec env henv activeThreads stk k r i >>= \case
    (exception, henv, !stk, !k)
      -- In this case, the instruction indicated an exception to
      -- be handled by the current {Exception} handler. The stack
      -- currently points to an appropriate `Failure` value, and
      -- we must handle the rest.
      | exception -> do
          eh <- resolveExceptionHandler henv
          fv <- peek stk
          bpoke stk $ Data1 TT.exceptionRaiseTag fv
          (stk, fsz, asz) <- saveFrame stk
          let kk = Push fsz asz fakeCix 10 nx noNativeCell k
          apply yld env henv activeThreads stk kk False (VArg1 0) eh
      | otherwise -> eval yld env henv activeThreads stk k r nx
eval' !_ _ _ !_ !_activeThreads !_ _ Exit = pure ()
eval' !_ _ _ !_ !_activeThreads !_ _ (Die s) = die [] s
{-# INLINE eval' #-}

eval ::
  (RuntimeProfiler prof) =>
  Ticker prof ->
  CCache prof ->
  HEnv ->
  ActiveThreads ->
  Stack ->
  K ->
  CombIx ->
  MSection ->
  IO ()
eval !yld env henv !activeThreads !stk !k here sect = do
  checkTicker yld here k
  eval' yld env henv activeThreads stk k here sect
{-# SPECIALIZE eval ::
  Ticker () ->
  CCache () ->
  HEnv ->
  ActiveThreads ->
  Stack ->
  K ->
  CombIx ->
  MSection ->
  IO ()
  #-}
{-# SPECIALIZE eval ::
  Ticker ProfileComm ->
  CCache ProfileComm ->
  HEnv ->
  ActiveThreads ->
  Stack ->
  K ->
  CombIx ->
  MSection ->
  IO ()
  #-}

-- Note: denv shadows aenv always
resolveExceptionHandler :: HEnv -> IO Val
resolveExceptionHandler (HEnv aenv denv)
  | Just eh <- EC.lookup TT.exceptionTag denv = pure eh
  | Just (ARef r) <- EC.lookup TT.exceptionTag aenv =
      BoxedVal <$> readIORef r
  -- should be impossible
  | otherwise = unhandledAbilityRequest
{-# INLINE resolveExceptionHandler #-}

fakeCix :: CombIx
fakeCix = CIx exceptionRef maxBound maxBound

unhandledAbilityRequest :: (HasCallStack) => IO a
unhandledAbilityRequest = exn [2922, 5400] "eval: unhandled ability request"

forkEval ::
  (RuntimeProfiler prof) =>
  CCache prof ->
  ActiveThreads ->
  Val ->
  IO ThreadId
forkEval env activeThreads clo =
  do
    threadId <-
      UnliftIO.forkFinally
        (apply1 err env activeThreads clo)
        (const cleanupThread)
    trackThread threadId
    pure threadId
  where
    err :: Stack -> IO ()
    err _ = pure ()
    trackThread :: ThreadId -> IO ()
    trackThread threadID = do
      case activeThreads of
        Nothing -> pure ()
        Just activeThreads -> UnliftIO.atomicModifyIORef' activeThreads (\ids -> (Set.insert threadID ids, ()))
    cleanupThread :: IO ()
    cleanupThread = do
      case activeThreads of
        Nothing -> pure ()
        Just activeThreads -> do
          myThreadId <- UnliftIO.myThreadId
          UnliftIO.atomicModifyIORef' activeThreads (\ids -> (Set.delete myThreadId ids, ()))
{-# INLINE forkEval #-}

nestEval ::
  (RuntimeProfiler prof) =>
  CCache prof ->
  ActiveThreads ->
  (Val -> IO ()) ->
  Val ->
  IO ()
nestEval env activeThreads write val = apply1 readBack env activeThreads val
  where
    readBack stk = peek stk >>= write
{-# INLINE nestEval #-}

-- | Apply a function value to the arguments already pushed on the given stack
-- (the count taken from the stack's frame size), running to a result that is
-- handed, on the stack, to the continuation (result on top).
--
-- This is the re-entrant entry point used to run a Unison function from a C
-- callback, which decodes its arguments directly onto the stack rather than
-- through an intermediate list.
applyToStackArgs ::
  (RuntimeProfiler prof) =>
  CCache prof ->
  ActiveThreads ->
  Val ->
  Stack ->
  (Stack -> IO ()) ->
  IO ()
applyToStackArgs env activeThreads clo stk k = do
  (tick, cancelTicks) <- startTicker $ profiler env
  apply tick env mempty activeThreads stk k0 True args clo
    `finally` cancelTicks
  where
    k0 = CB $ Hook (\res -> k (packXStack res))
    -- The callback pushed arguments left-to-right, so the k-th argument sits
    -- at offset @n - 1 - k@ from the top. Name those offsets in parameter
    -- order, mirroring 'demuxArgs'.
    args = case reverse [0 .. fsize stk - 1] of
      [] -> ZArgs
      [i] -> VArg1 i
      [i, j] -> VArg2 i j
      is -> VArgN $ PA.primArrayFromList is
{-# INLINE applyToStackArgs #-}

atomicEval ::
  (RuntimeProfiler prof) =>
  CCache prof ->
  ActiveThreads ->
  (Val -> IO ()) ->
  Val ->
  IO ()
atomicEval env activeThreads write val =
  atomically . unsafeIOToSTM $ nestEval env activeThreads write val
{-# INLINE atomicEval #-}

-- fast path application
enter ::
  (RuntimeProfiler prof) =>
  Ticker prof ->
  CCache prof ->
  HEnv ->
  ActiveThreads ->
  Stack ->
  K ->
  CombIx ->
  Bool ->
  Args ->
  MComb ->
  IO ()
enter !yld env henv !activeThreads !stk !k !cref !sck !args = \case
  (RComb (Comb (LamI a f entry cell) _)) -> do
    native <- readNativeEntry cell
    if native == nullPtr
      then do
        countInterpreted env cref cell
        -- check for stack check _skip_
        stk <- if sck then pure stk else ensure stk f
        stk <- moveArgs stk args
        stk <- acceptArgs stk a
        eval yld env henv activeThreads stk k cref entry
      else do
        when (jitTracing (jit env)) $
          JIT.jitDump ("enter native " ++ show cref ++ " arity " ++ show a ++ " args " ++ show args ++ " cell " ++ show cell ++ " code " ++ show native ++ " stack before " ++ show stk)
        stk <- if sck then pure stk else ensure stk f
        stk <- moveArgs stk args
        stk <- acceptArgs stk a
        when (jitTracing (jit env)) $ JIT.jitDump ("  stack after " ++ show stk)
        runNative yld env henv activeThreads stk k (castPtrToFunPtr native)
  (RComb (CachedVal _ val)) -> do
    stk <- discardFrame stk
    stk <- bump stk
    poke stk val
    stk <- padYield 1 stk
    yield yld env henv activeThreads stk k
{-# INLINE enter #-}

-- Counts a call the interpreter is about to run itself because the
-- combinator has no native code, and asks for the combinator's definition
-- to be compiled when the count says it is hot (in the JIT's `on` mode).
countInterpreted :: CCache prof -> CombIx -> Ptr NativeCell -> IO ()
countInterpreted env cix cell = do
  hot <- bumpNativeCount cell
  when hot (jitRequestGroup (jit env) (sandboxed env) (combs env) (combRefs env) cix cell)
{-# INLINE countInterpreted #-}

-- Likewise for a re-entry point: counts a time the interpreter continued
-- at a place where native code would have, had it been generated, and asks
-- for it to be once that has happened often enough.
countReentry :: CCache prof -> Ptr NativeCell -> IO ()
countReentry env cell = do
  hot <- bumpNativeCount cell
  when hot (jitRequestCell (jit env) cell)
{-# INLINE countReentry #-}

-- The trampoline: runs compiled code for a combinator whose frame has
-- been set up as `enter` sets it up, then acts on the status it returns.
-- See unison-runtime/src/Unison/Runtime/JIT/design.md, "The trampoline".
runNative ::
  (RuntimeProfiler prof) =>
  Ticker prof ->
  CCache prof ->
  HEnv ->
  ActiveThreads ->
  Stack ->
  K ->
  FunPtr NativeFn ->
  IO ()
runNative !yld env henv0 !activeThreads !stk0 !k0 fn0 = do
  -- the last Retry exit of this run and the stack it left: the same one
  -- again, with the stack where it was, is interpreted instead
  retried <- newIORef Nothing
  runNativeFrom retried yld env henv0 activeThreads stk0 k0 fn0

runNativeFrom ::
  (RuntimeProfiler prof) =>
  IORef (Maybe (Ptr NativeCell, Int, Int, Int)) ->
  Ticker prof ->
  CCache prof ->
  HEnv ->
  ActiveThreads ->
  Stack ->
  K ->
  FunPtr NativeFn ->
  IO ()
runNativeFrom retried !yld env henv0 !activeThreads !stk0 !k0 fn0 = go fn0 henv0 stk0 k0
  where
    -- read once: these are consulted several times per round trip, and
    -- the tables on every one
    !tracing = jitTracing (jit env)
    !counting = jitStats (jit env)
    !exits = jitExits (jit env)
    !frames = jitFrames (jit env)
    !pool = jitPool (jit env)
    go fn henv (Stack ap fp sp ustk bstk) k = do
      poolArr <- currentPool pool
      let !size = bstkSlots bstk
      when counting $ countEntry exits (castFunPtrToPtr fn)
      -- the handler environment goes in the boxed stack's out-area, where
      -- the collector sees it; forced here, since native code can read a
      -- constructor but not a thunk
      let !henvC = unsafeCoerce henv :: Closure
      writeArray bstk size henvC
      status <- enterNative fn ustk bstk poolArr size ap fp sp
      ap' <- outAp ustk size
      fp' <- outFp ustk size
      sp' <- outSp ustk size
      let !stk = Stack ap' fp' sp' ustk bstk
      if status == statusOK
        then do
          when tracing $ JIT.jitDump ("native returned OK with ap/fp/sp " ++ show (ap', fp', sp') ++ " (entered with " ++ show (ap, fp, sp) ++ ")")
          stressGCTick
          yield yld env henv activeThreads stk k
        else
          if status == statusError
            then die [] "native code reported an error"
            else do
              -- the frame records of the native callers above the exit;
              -- they can be read once
              n <- outFrameCount ustk size
              records <- if n == 0 then pure [] else outFrames ustk size
              when tracing $
                JIT.jitDump ("native returned " ++ show status ++ " with ap/fp/sp " ++ show (ap', fp', sp') ++ " (entered with " ++ show (ap, fp, sp) ++ ")" ++ concatMap (("\n  frame record " ++) . show) records)
              when counting $ do
                total <- countExit exits status
                let every = JIT.statsEvery (jitConfig (jit env))
                when (every > 0 && total `mod` every == 0) (printJITStats (jit env))
              exit <- lookupExit exits status
              when tracing $ JIT.jitDump ("  exit " ++ show status ++ ": " ++ describeExit exit)
              stressGCTick
              -- Records are written innermost caller first; K has the
              -- innermost frame on top, so build from the last record.
              k <- if n == 0 then pure k else foldM (pushRecord bstk size (isAdHoc exit)) k (reverse records)
              -- the environment native code was running with: switched,
              -- when it exited from inside a handler case
              henv' <- unsafeCoerce <$> readArray bstk size
              act henv' stk k exit
    pushRecord bstk size adHoc k (FrameRecord i fsz asz)
      | i < 0 = do
          -- an affine handler case's environment switch, in force at the
          -- exit: the frame that switches back (see exec's InLocal)
          henv0 <- unsafeCoerce <$> readArray bstk (size + 1 + (-1 - i))
          pure (Local henv0 asz k)
      | otherwise = do
          Frame cix@(CIx _ grp _) f sect cell <- lookupFrame frames i
          -- an exit the code didn't cause, through a Let whose body has
          -- no code: the frame carries no cell, so that popping it doesn't
          -- count the miss (leap), and the JIT's budget for such re-entry
          -- functions decides whether to count it (JIT.noteAdHocExit)
          cell' <-
            if adHoc && cell /= noNativeCell
              then do
                code <- readNativeCode cell
                if code == nullPtr then noNativeCell <$ noteAdHocExit (jit env) grp cell else pure cell
              else pure cell
          pure (Push fsz asz cix f sect cell' k)
    act henv stk k = \case
      Named _ e -> act henv stk k e
      Resume cix sect -> do
        when tracing $ JIT.jitDump ("resume " ++ show cix ++ " at\n" ++ prettySection 4 sect "")
        eval yld env henv activeThreads stk k cix sect
      -- Grow by at least the stack's current size, ensuring push is amortized O(1)
      GrowStack n cell -> do
        when tracing $ JIT.jitDump ("grow stack by " ++ show n)
        stk <- ensureGenerously stk n
        again cell henv stk k
      Reenter cell -> do
        when tracing $ JIT.jitDump "reenter"
        Conc.yield
        again cell henv stk k
      Retry cell cix sect -> do
        let here = case stk of Stack a f p _ _ -> (cell, a, f, p)
        same <- (== Just here) <$> readIORef retried
        if same
          then do
            when tracing $ JIT.jitDump ("retry got nowhere: interpreting " ++ show cix)
            eval yld env henv activeThreads stk k cix sect
          else do
            when tracing $ JIT.jitDump "retry"
            writeIORef retried (Just here)
            Conc.yield
            again cell henv stk k
      -- The interpreter runs one instruction, then native code continues
      -- after it, with whatever the instruction did to the handler
      -- environment and K. The exception case is eval's, except that the
      -- handler's continuation can be native too.
      CallOut cix instr rest n cell -> do
        when tracing $ JIT.jitDump ("call out " ++ show cix ++ " for " ++ show instr)
        code <- readNativeEntry cell
        exec env henv activeThreads stk k cix instr >>= \case
          (exception, henv, !stk', !k')
            | exception -> do
                eh <- resolveExceptionHandler henv
                fv <- peek stk'
                bpoke stk' $ Data1 TT.exceptionRaiseTag fv
                (stk', fsz, asz) <- saveFrame stk'
                let cell' = if n == 1 then cell else noNativeCell
                    kk = Push fsz asz fakeCix 10 rest cell' k'
                apply yld env henv activeThreads stk' kk False (VArg1 0) eh
            | code /= nullPtr,
              sp stk' == sp stk + n,
              fp stk' == fp stk ->
                go (castPtrToFunPtr code) henv stk' k'
            | otherwise -> do
                -- a miss counts toward the deferred re-entry function;
                -- eager mode serves the request on the spot, so look again
                code' <- if code == nullPtr then countReentry env cell >> readNativeEntry cell else pure code
                if code' /= nullPtr && sp stk' == sp stk + n && fp stk' == fp stk
                  then go (castPtrToFunPtr code') henv stk' k'
                  else do
                    when tracing $ JIT.jitDump ("  no re-entry: pushed " ++ show (sp stk' - sp stk) ++ ", expected " ++ show n ++ "; fp " ++ show (fp stk, fp stk') ++ ", code " ++ show code')
                    eval yld env henv activeThreads stk' k' cix rest
    -- The exit says which function to call again. It is the one that took
    -- the exit, which after tail calls need not be the one entered here.
    --
    -- Its cell can still be empty: the functions of a module call each
    -- other directly, and one can be running before the compile thread
    -- has written the cell of another that it called. The cell is about
    -- to be filled, so wait for it.
    again cell henv stk k = wait (10000 :: Int)
      where
        wait n = do
          code <- readNativeCode cell
          if code /= nullPtr
            then do
              when tracing $ case stk of
                Stack a f p _ _ -> JIT.jitDump ("again: cell " ++ show cell ++ " code " ++ show code ++ " stack " ++ show (a, f, p))
              go (castPtrToFunPtr code) henv stk k
            else
              if n == 0
                then die [] "native code disappeared from its cell"
                else Conc.threadDelay 1000 >> wait (n - 1)

-- fast path by-name delaying
name :: Stack -> Args -> Val -> IO Stack
name !stk !args = \case
  BoxedVal (PAp cix comb seg) -> do
    seg <- closeArgs I stk seg args
    stk <- bump stk
    bpoke stk $ PAp cix comb seg
    pure stk
  v -> die [] $ "naming non-function: " ++ show v
{-# INLINE name #-}

extendPAp :: Val -> Val -> IO Closure
extendPAp (BoxedVal (PAp cix comb (useg0, bseg0))) new = do
  ucop <- newByteArray $ ussz + 8
  copyByteArray ucop 8 useg0 0 ussz
  writeByteArray ucop 0 $ getUnboxedVal new
  !useg <- unsafeFreezeByteArray ucop

  bcop <- newArray (bssz + 1) BlackHole
  copyArray bcop 1 bseg0 0 bssz
  writeArray bcop 0 $! getBoxedVal new
  !bseg <- unsafeFreezeArray bcop

  -- evaluated: the JIT's request code reads the ref this goes into
  pure $! PAp cix comb (useg, bseg)
  where
    ussz = sizeofByteArray useg0
    bssz = sizeofArray bseg0
extendPAp v _ =
  die [] $ "extendPAp: non partial application" ++ show v
{-# INLINE extendPAp #-}

-- slow path application
apply ::
  (RuntimeProfiler prof) =>
  Ticker prof ->
  CCache prof ->
  HEnv ->
  ActiveThreads ->
  Stack ->
  K ->
  Bool ->
  Args ->
  Val ->
  IO ()
#ifdef STACK_CHECK
apply !yld _env _henv !_activeThreads !stk !_k !_ck !args !val
  | debugger stk "apply" (args, val) = undefined
#endif
apply !yld env henv !activeThreads !stk !k !ck !args !val =
  case val of
    BoxedVal (PAp cix comb seg) ->
      case comb of
        LamI a f entry cell
          | ck || a <= ac -> do
              stk <- ensure stk f
              stk <- moveArgs stk args
              stk <- dumpSeg stk seg A
              stk <- acceptArgs stk a
              native <- readNativeEntry cell
              if native == nullPtr || "apply" `elem` JIT.disabled (jitConfig (jit env))
                then do
                  countInterpreted env cix cell
                  eval yld env henv activeThreads stk k cix entry
                else do
                  when (jitTracing (jit env)) $
                    JIT.jitDump ("apply native " ++ show cix ++ " arity " ++ show a ++ " stack " ++ show stk)
                  runNative yld env henv activeThreads stk k (castPtrToFunPtr native)
          | otherwise -> do
              seg <- closeArgs C stk seg args
              stk <- discardFrame =<< frameArgs stk
              stk <- bump stk
              bpoke stk $ PAp cix comb seg
              stk <- padYield 1 stk
              yield yld env henv activeThreads stk k
      where
        ac = asize stk + countArgs args + scount seg
    v -> zeroArgClosure v
  where
    zeroArgClosure :: Val -> IO ()
    zeroArgClosure v
      | ZArgs <- args,
        asize stk == 0 = do
          stk <- discardFrame stk
          stk <- bump stk
          poke stk v
          stk <- padYield 1 stk
          yield yld env henv activeThreads stk k
      | otherwise = die [] $ "applying non-function: " ++ show v
{-# INLINE apply #-}

jump ::
  (RuntimeProfiler prof) =>
  Ticker prof ->
  CCache prof ->
  HEnv ->
  ActiveThreads ->
  Stack ->
  K ->
  Args ->
  Closure ->
  IO ()
jump !yld env henv !activeThreads !stk !k !args clo = case clo of
  Captured sk0 a seg -> do
    let (p, sk) = adjust sk0
    seg <- closeArgs K stk seg args
    stk <- discardFrame stk
    stk <- dumpSeg stk seg $ F (countArgs args) a
    stk <- adjustArgs stk p
    repush yld env activeThreads stk henv sk k
  _ -> die [] "jump: non-cont"
  where
    -- Adjusts a repushed continuation to account for pending arguments. If
    -- there are any frames in the pushed continuation, the nearest one needs to
    -- record the additional pending arguments.
    --
    -- If the repushed continuation has no frames, then the arguments are still
    -- pending, and the result stacks need to be adjusted.
    adjust :: K -> (SZ, K)
    adjust (Mark a rs denv k) =
      (0, Mark (a + asize stk) rs denv k)
    adjust (Push n a cix f rsect c k) =
      (0, Push n (a + asize stk) cix f rsect c k)
    adjust k = (asize stk, k)
{-# INLINE jump #-}

repush ::
  (RuntimeProfiler prof) =>
  Ticker prof ->
  CCache prof ->
  ActiveThreads ->
  Stack ->
  HEnv ->
  K ->
  K ->
  IO ()
repush !yld env !activeThreads !stk (HEnv aenv denv0) = go denv0
  where
    go !denv KE !k
      -- Pending arguments. The continuation argument must be a function
      -- to be applied to them.
      | asize stk > 0 =
          peek stk
            >>= apply yld env henv activeThreads stk k False ZArgs
      | otherwise = padYield (fsize stk) stk >>= \stk -> yield yld env henv activeThreads stk k
      where
        henv = HEnv aenv denv
    go !denv (Mark a ps cs sk) !k = go denv' sk $ Mark a ps cs' k
      where
        denv' = cs <> EC.withoutKeys denv ps
        cs' = EC.restrictKeys denv ps
    go !denv (Push n a cix f rsect c sk) !k =
      go denv sk $ Push n a cix f rsect c k
    go !_ (Local {}) !_ = die [] "repush: captured Local frame"
    go !_ (AMark {}) !_ = die [] "repush: captured AMark frame"
    go !_ (Keep {}) !_ = die [] "repush: captured Keep frame"
    go !_ (CB _) !_ = die [] "repush: impossible"
{-# INLINE repush #-}

moveArgs ::
  Stack ->
  Args ->
  IO Stack
moveArgs !stk ZArgs = do
  stk <- discardFrame stk
  pure stk
moveArgs !stk (VArg1 i) = do
  stk <- prepareArgs stk (Arg1 i)
  pure stk
moveArgs !stk (VArg2 i j) = do
  stk <- prepareArgs stk (Arg2 i j)
  pure stk
moveArgs !stk (VArgR i l) = do
  stk <- prepareArgs stk (ArgR i l)
  pure stk
moveArgs !stk (VArgN as) = do
  stk <- prepareArgs stk (ArgN as)
  pure stk
moveArgs !stk (VArgV i) = do
  stk <-
    if l > 0
      then prepareArgs stk (ArgR 0 l)
      else discardFrame stk
  pure stk
  where
    l = fsize stk - i
{-# INLINE moveArgs #-}

closureArgs :: Stack -> Args -> IO [Val]
closureArgs !_ ZArgs = pure []
closureArgs !stk (VArg1 i) = do
  x <- peekOff stk i
  pure [x]
closureArgs !stk (VArg2 i j) = do
  x <- peekOff stk i
  y <- peekOff stk j
  pure [x, y]
closureArgs !stk (VArgR i l) =
  for (take l [i ..]) (peekOff stk)
closureArgs !stk (VArgN bs) =
  for (PA.primArrayToList bs) (peekOff stk)
closureArgs !_ _ =
  error "closure arguments can only be boxed."
{-# INLINE closureArgs #-}

-- | Pack some number of args into a data type of the provided tag.
buildData ::
  Stack -> PackedTag -> Args -> IO Closure
buildData !_ !t ZArgs = pure $ Enum t
buildData !stk !t (VArg1 i) = do
  v <- peekOff stk i
  pure $ Data1 t v
buildData !stk !t (VArg2 i j) = do
  v1 <- peekOff stk i
  v2 <- peekOff stk j
  pure $ Data2 t v1 v2
buildData !stk !t (VArgR i l)
  | l <= 6 = buildDataAt stk t l (i +)
  | otherwise = do
      seg <- augSeg I stk nullSeg (Just $ ArgR i l)
      pure $ DataG t seg
buildData !stk !t (VArgN as)
  | n <= 6 = buildDataAt stk t n (PA.indexPrimArray as)
  | otherwise = do
      seg <- augSeg I stk nullSeg (Just $ ArgN as)
      pure $ DataG t seg
  where
    n = PA.sizeofPrimArray as
buildData !stk !t (VArgV i)
  | l <= 6 = buildDataAt stk t l id
  | otherwise = do
      seg <- augSeg I stk nullSeg (Just $ ArgR 0 l)
      pure $ DataG t seg
  where
    l = fsize stk - i
{-# INLINE buildData #-}

-- | A constructor of @n@ (up to six) fields, field @k@ read from slot
-- @slot k@.
buildDataAt :: Stack -> PackedTag -> Int -> (Int -> Int) -> IO Closure
buildDataAt !stk !t !n slot = case n of
  0 -> pure $ Enum t
  1 -> Data1 t <$> at 0
  2 -> Data2 t <$> at 0 <*> at 1
  3 -> Data3 t <$> at 0 <*> at 1 <*> at 2
  4 -> Data4 t <$> at 0 <*> at 1 <*> at 2 <*> at 3
  5 -> Data5 t <$> at 0 <*> at 1 <*> at 2 <*> at 3 <*> at 4
  6 -> Data6 t <$> at 0 <*> at 1 <*> at 2 <*> at 3 <*> at 4 <*> at 5
  _ -> die [] "buildDataAt: more than six fields"
  where
    at k = peekOff stk (slot k)
{-# INLINE buildDataAt #-}

-- | Pack some number of args into a record value of the given shape. The args
-- are emitted in ascending field-name order, which is the shape's slot order,
-- so this is a straight copy.
buildRec :: Stack -> RecordShape -> Args -> IO Closure
buildRec !stk shape args = do
  seg <- augSeg I stk nullSeg (Just $ argsToArgs' args)
  pure . RecordG shape $ recordVals seg
{-# INLINE buildRec #-}

dumpDataValNoTag ::
  Stack ->
  Val ->
  IO (PackedTag, Stack)
dumpDataValNoTag stk (BoxedVal c) =
  (closureTag c,) <$> dumpDataNoTag Nothing stk c
dumpDataValNoTag _ v =
  die [] $ "dumpDataValNoTag: unboxed val: " ++ show v
{-# INLINE dumpDataValNoTag #-}

-- Dumps a data type closure to the stack without writing its tag.
-- Instead, the tag is returned for direct case analysis.
dumpDataNoTag ::
  Maybe Reference ->
  Stack ->
  Closure ->
  IO Stack
dumpDataNoTag !mr !stk = \case
  -- Normally we want to avoid dumping unboxed values since it's unnecessary, but sometimes we don't know the type of
  -- the incoming value and end up dumping unboxed values, so we just push them back to the stack as-is. e.g. in type-casts/coercions
  Enum _ -> pure stk
  Data1 _ a -> do
    stk <- bump stk
    stk <$ poke stk a
  Data2 _ a b -> do
    stk <- bumpn stk 2
    pokeOff stk 1 b
    stk <$ poke stk a
  clo@(Data3 {}) -> dumpDataWide stk clo
  clo@(Data4 {}) -> dumpDataWide stk clo
  clo@(Data5 {}) -> dumpDataWide stk clo
  clo@(Data6 {}) -> dumpDataWide stk clo
  DataG _ seg -> dumpSeg stk seg S
  clo ->
    die [3320] $
      "dumpDataNoTag: bad closure: "
        ++ show clo
        ++ maybe "" (\r -> "\nexpected type: " ++ show r) mr
{-# INLINE dumpDataNoTag #-}

-- | The fields of a constructor with three to six fields, out of line so
-- that the interpreter's loop only inlines the common shapes.
dumpDataWide :: Stack -> Closure -> IO Stack
dumpDataWide !stk = \case
  Data3 _ a b c -> do
    stk <- bumpn stk 3
    pokeOff stk 2 c
    pokeOff stk 1 b
    stk <$ poke stk a
  Data4 _ a b c d -> do
    stk <- bumpn stk 4
    pokeOff stk 3 d
    pokeOff stk 2 c
    pokeOff stk 1 b
    stk <$ poke stk a
  Data5 _ a b c d e -> do
    stk <- bumpn stk 5
    pokeOff stk 4 e
    pokeOff stk 3 d
    pokeOff stk 2 c
    pokeOff stk 1 b
    stk <$ poke stk a
  Data6 _ a b c d e f -> do
    stk <- bumpn stk 6
    pokeOff stk 5 f
    pokeOff stk 4 e
    pokeOff stk 3 d
    pokeOff stk 2 c
    pokeOff stk 1 b
    stk <$ poke stk a
  clo -> die [3321] $ "dumpDataWide: bad closure: " ++ show clo
{-# NOINLINE dumpDataWide #-}

-- Note: although the representation allows it, it is impossible
-- to under-apply one sort of argument while over-applying the
-- other. Thus, it is unnecessary to worry about doing tricks to
-- only grab a certain number of arguments.
closeArgs ::
  Augment ->
  Stack ->
  Seg ->
  Args ->
  IO Seg
closeArgs mode !stk !seg args = augSeg mode stk seg as
  where
    as = case args of
      ZArgs -> Nothing
      VArg1 i -> Just $ Arg1 i
      VArg2 i j -> Just $ Arg2 i j
      VArgR i l -> Just $ ArgR i l
      VArgN as -> Just $ ArgN as
      VArgV i -> a
        where
          a
            | l > 0 = Just $ ArgR 0 l
            | otherwise = Nothing
          l = fsize stk - i

-- | Pads a yield of one ordinary value to the width of a wide variable
-- (Unison.Runtime.Wide): the value, on top of the stack, moves up and the
-- field slots below it are left as they are. Given the number of values
-- yielded: one is the case to pad; a wide variable yielded as its own
-- slots, or several values, pass through.
padYield :: Int -> Stack -> IO Stack
padYield !n !stk
  | wideOn,
    n == 1 = do
      v <- peek stk
      stk <- ensure stk widePad
      stk <- bumpn stk widePad
      stk <$ poke stk v
  | otherwise = pure stk
{-# INLINE padYield #-}

-- | The slot of the one value a yield delivers, when there are pending
-- arguments to apply it to: a single slot, or the value slot of a wide
-- variable yielded as its slots (which holds a function then, never a
-- witness).
yieldedFunction :: Args -> Maybe Int
yieldedFunction = \case
  VArg1 i -> Just i
  VArgR i l | l == wideWidth -> Just i
  _ -> Nothing
{-# INLINE yieldedFunction #-}

-- | How many values a yield delivers, before they are moved.
yieldedCount :: Stack -> Args -> Int
yieldedCount stk = \case
  ZArgs -> 0
  VArg1 _ -> 1
  VArg2 _ _ -> 2
  VArgR _ l -> l
  VArgN as -> PA.sizeofPrimArray as
  VArgV i -> fsize stk - i
{-# INLINE yieldedCount #-}

yield ::
  (RuntimeProfiler prof) =>
  Ticker prof ->
  CCache prof ->
  HEnv ->
  ActiveThreads ->
  Stack ->
  K ->
  IO ()
yield !yld env henv0 !activeThreads !stk = leap
  where
    leap (Mark a ps cs k) | HEnv aenv0 denv0 <- henv0 = do
      denv <- evaluate $ cs <> EC.withoutKeys denv0 ps
      let h = denv0 EC.! EC.findMin ps
      v <- boxSlot stk 0
      stk <- bump stk
      bpoke stk $ Data1 (PackedTag 0) v
      stk <- adjustArgs stk a
      henv <- evaluate $ HEnv aenv0 denv
      apply yld env henv activeThreads stk k False (VArg1 0) h
    leap (AMark a aenv (ARef r) k) = do
      v <- boxSlot stk 0
      h <- BoxedVal <$> readIORef r
      stk <- bump stk
      bpoke stk $ Data1 (PackedTag 0) v
      stk <- adjustArgs stk a
      henv <- evaluate $ HEnv aenv emptyDEnv
      apply yld env henv activeThreads stk k False (VArg1 0) h
    leap (Push fsz asz cix f nx cell k) = do
      stk <- restoreFrame stk fsz asz
      stk <- ensure stk f
      -- The Let body may have native code (the re-entry point).
      native <- readNativeEntry cell
      if native == nullPtr
        then do
          countReentry env cell
          -- eager mode serves the request on the spot: enter the body now
          -- rather than interpret it (with it, every later Let of the body
          -- would miss too and get a suffix of its own, none of them run)
          native <- readNativeEntry cell
          if native == nullPtr
            then eval yld env henv0 activeThreads stk k cix nx
            else runNative yld env henv0 activeThreads stk k (castPtrToFunPtr native)
        else runNative yld env henv0 activeThreads stk k (castPtrToFunPtr native)
    leap (Local henv asz k) = do
      stk <- restoreFrame stk 0 asz
      yield yld env henv activeThreads stk k
    -- the hook reads the one value slot, so a wide value (a small
    -- constructor a handler's pure case or a callee returned unboxed) is
    -- boxed first, as a handler frame boxes it above; this is how a nested
    -- evaluation (tryEval, a finalizer, a C callback) and the top-level run
    -- get their result
    leap (CB (Hook f)) = do
      v <- boxSlot stk 0
      poke stk v
      f (unpackXStack stk)
    leap (Keep _ asz k) = do
      stk <- restoreFrame stk 0 asz
      yield yld env henv0 activeThreads stk k
    leap KE = pure ()
{-# INLINE yield #-}

selectTextBranch ::
  Util.Text.Text -> MSection -> M.Map Util.Text.Text MSection -> MSection
selectTextBranch t df cs = M.findWithDefault df t cs
{-# INLINE selectTextBranch #-}

selectBytesBranch ::
  Bytes.Bytes -> MSection -> M.Map Bytes.Bytes MSection -> MSection
selectBytesBranch b df cs = M.findWithDefault df b cs
{-# INLINE selectBytesBranch #-}

selectBranch :: Tag -> MBranch -> MSection
selectBranch t (Test1 u y n)
  | t == u = armSection y
  | otherwise = n
selectBranch t (Test2 u cu v cv e)
  | t == u = armSection cu
  | t == v = armSection cv
  | otherwise = e
selectBranch t (TestW df cs) = case EC.lookup t cs of
  Just a -> armSection a
  Nothing -> df
selectBranch _ (TestT {}) = error "impossible"
selectBranch _ (TestY {}) = error "impossible"
{-# INLINE selectBranch #-}

-- Combined branch selection and field dumping function for data types.
-- Fields should only be dumped on _matches_, not default cases, because
-- default cases potentially cover many constructors which could result
-- in a variable number of values being put on the stack. Default cases
-- uniformly expect _no_ values to be added to the stack.
dataBranch ::
  Maybe Reference -> Stack -> Int -> MBranch -> Closure -> IO (MSection, Stack)
dataBranch mrf stk i br = \case
  -- an unboxed constructor in a wide variable's value slot (slot i): the
  -- tag is the slot's word and the fields are copied up from the slots
  -- below it, in the order a heap object's fields are pushed
  UnboxedTypeTag (WitnessTag n) -> do
    t <- upeekOff stk i
    pick (PackedTag (fromIntegral t)) n case n of
      0 -> pure stk
      1 -> do
        a <- peekOff stk (i + 1)
        stk <- bump stk
        stk <$ poke stk a
      2 -> do
        a <- peekOff stk (i + 1)
        b <- peekOff stk (i + 2)
        stk <- bumpn stk 2
        pokeOff stk 1 b
        stk <$ poke stk a
      _ -> do
        fields <- for [1 .. n] \j -> peekOff stk (i + j)
        stk <- bumpn stk n
        stk <$ zipWithM_ (pokeOff stk) [0 ..] fields
  -- one case on the closure: each shape looks its arm up and pushes its
  -- fields in the same alternative (a second dispatch to push them cost a
  -- few nanoseconds per match, 2026-10-15)
  Enum t -> pick t 0 (pure stk)
  Data1 t a -> pick t 1 do
    stk <- bump stk
    stk <$ poke stk a
  Data2 t a b -> pick t 2 do
    stk <- bumpn stk 2
    pokeOff stk 1 b
    stk <$ poke stk a
  clo@(Data3 t _ _ _) -> pick t 3 (dumpDataWide stk clo)
  clo@(Data4 t _ _ _ _) -> pick t 4 (dumpDataWide stk clo)
  clo@(Data5 t _ _ _ _ _) -> pick t 5 (dumpDataWide stk clo)
  clo@(Data6 t _ _ _ _ _ _) -> pick t 6 (dumpDataWide stk clo)
  DataG t seg@(_, bseg) -> pick t (sizeofArray bseg) (dumpSeg stk seg S)
  Foreign (WrapMap m) -> case m of
    M.Bin sz k e l r
      | Just (Arm _ ca) <- branchArm br Rf.mapBin -> (ca,) <$> dumpBin sz k e l r stk
    M.Tip
      | Just (Arm _ ca) <- branchArm br Rf.mapTip -> pure (ca, stk)
    _ -> pure (branchDefault br, stk)
  clo -> (branchDefault br, stk) <$ dataBranchClosureError mrf clo
  where
    -- The arm runs only when the object has the field count the arm was
    -- laid out for: the arm's code and the frame it was given room for
    -- assume that count, and an object with more fields would push past
    -- both. Only ill-typed code arranges a mismatch (Any.unsafeExtract, a
    -- value built elsewhere); native code exits to here on the same
    -- mismatch, so both modes end in this error.
    pick :: PackedTag -> Int -> IO Stack -> IO (MSection, Stack)
    pick t n push = case branchArm br (maskTags t) of
      Just (Arm m ca)
        | m == n -> (ca,) <$> push
        | otherwise -> dataBranchArityError mrf t m n
      Nothing -> pure (branchDefault br, stk)
    {-# INLINE pick #-}
{-# INLINE dataBranch #-}

-- | The section of a data branch for a constructor number, if it has one.
-- Inlined into a case, so the Maybe costs nothing.
branchArm :: MBranch -> Word64 -> Maybe (Arm (RComb Val))
branchArm br ct = case br of
  Test1 u cu _ -> if ct == u then Just cu else Nothing
  Test2 u cu v cv _ -> if ct == u then Just cu else if ct == v then Just cv else Nothing
  TestW _ bs -> EC.lookup ct bs
  _ -> Nothing
{-# INLINE branchArm #-}

-- | The default section of a data branch.
branchDefault :: MBranch -> MSection
branchDefault = \case
  Test1 _ _ d -> d
  Test2 _ _ _ _ d -> d
  TestW d _ -> d
  br -> throw (Panic ("dataBranch: unexpected branch: " ++ show br) Nothing)
{-# INLINE branchDefault #-}

dumpBin :: Int -> Val -> Val -> Map Val Val -> Map Val Val -> Stack -> IO Stack
dumpBin sz k e l r stk = do
  stk <- bumpn stk 5
  unsafePokeIasN stk sz
  pokeOff stk 1 k
  pokeOff stk 2 e
  pokeOffBi stk 3 l
  pokeOffBi stk 4 r
  pure stk
{-# INLINE dumpBin #-}

prettyRef :: Reference -> String
prettyRef = Text.unpack . showShort 10

-- | A data match on a value whose constructor has a different number of
-- fields than the arm binds: ill-typed code, which the arm cannot run on
-- (its slot layout is for its own count).
dataBranchArityError :: Maybe Reference -> PackedTag -> Int -> Int -> IO a
dataBranchArityError mrf t m n =
  die [] $
    "dataBranch: a value with the wrong number of fields\n"
      <> "    type: "
      <> maybe "unknown" prettyRef mrf
      <> "\n    data tag: "
      <> show (maskTags t)
      <> "\n    the arm binds "
      <> show m
      <> " fields, the value has "
      <> show n

dataBranchClosureError ::
  Maybe Reference -> Closure -> IO ()
dataBranchClosureError (Just rftgt) (DataC t _)
  | rf <- TN.typeReference (TT.typeTag t),
    rftgt /= rf =
      die [] $
        "dataBranch: type mismatch detected\n"
          <> "    expected: "
          <> prettyRef rftgt
          <> "\n"
          <> "    received: "
          <> prettyRef rf
dataBranchClosureError _ (DataC t _) =
  die [] $
    "dataBranch: unexpected tag for data type\n"
      <> "    type: "
      <> prettyRef (TN.typeReference (TT.typeTag t))
      <> "\n"
      <> "    data tag: "
      <> show (maskTags t)
dataBranchClosureError mrf clo =
  die [] $
    "dataBranch: unexpected closure type\n"
      <> expected
      <> "but instead I received "
      <> description
  where
    expected = case mrf of
      Just rftgt ->
        "    expected type: " <> prettyRef rftgt <> "\n  "
      Nothing -> "I expected a data type, "
    description = case clo of
      PAp {} -> "a partially applied function"
      Captured {} -> "a continuation"
      Affine {} -> "an affine handler info"
      BlackHole -> "a black hole"
      UnboxedTypeTag CharTag -> "a character"
      UnboxedTypeTag FloatTag -> "a floating point number"
      UnboxedTypeTag IntTag -> "an integer"
      UnboxedTypeTag NatTag -> "a natural number"
      UnboxedTypeTag (WitnessTag _) -> "an unboxed constructor"
      TextC {} -> "a builtin value of type `" <> prettyRef Rf.textRef <> "`"
      ListC {} -> "a builtin value of type `" <> prettyRef Rf.listRef <> "`"
      BytesC {} -> "a builtin value of type `" <> prettyRef Rf.bytesRef <> "`"
      Foreign (foreignRef -> rf) ->
        "a builtin value of type `" <> prettyRef rf <> "`"
      RecordC {} -> "a record"

-- Splits off a portion of the continuation up to a given prompt.
--
-- The main procedure walks along the 'code' stack `k`, keeping track of how
-- many cells of the data stacks need to be captured. Then the `finish` function
-- performs the actual splitting of the data stacks together with some tweaking.
--
-- Some special attention is required for pending arguments for over-applied
-- functions. They are part of the continuation, so how many there are at the
-- time of capture is recorded in the `Captured` closure, so that information
-- can be restored later. Also, the `Mark` frame that is popped off as part of
-- this operation potentially exposes pending arguments beyond the delimited
-- region, so those are restored in the `finish` function.
splitCont ::
  DEnv ->
  Stack ->
  K ->
  Word64 ->
  IO (Val, DEnv, Stack, K)
splitCont !denv !stk !k !p =
  walk denv asz KE k
  where
    asz = asize stk
    walk :: DEnv -> SZ -> K -> K -> IO (Val, DEnv, Stack, K)
    walk !denv !sz !ck KE =
      die [] "fell off stack" >> finish denv sz 0 ck KE
    walk !denv !sz !ck (CB _) =
      die [] "fell off stack" >> finish denv sz 0 ck KE
    walk !denv !sz !ck (Local {}) =
      die [] "splitCont: Local frame" >> finish denv sz 0 ck KE
    walk !denv !sz !ck (AMark {}) =
      die [] "splitCont: AMark frame" >> finish denv sz 0 ck KE
    walk !denv !sz !ck (Keep {}) =
      die [] "splitCont: Keep frame" >> finish denv sz 0 ck KE
    walk !denv !sz !ck (Mark a ps cs k)
      | EC.member p ps = finish denv' sz a ck k
      | otherwise = walk denv' (sz + a) (Mark a ps cs' ck) k
      where
        denv' = cs <> EC.withoutKeys denv ps
        cs' = EC.restrictKeys denv ps
    walk !denv !sz !ck (Push n a br p brSect c k) =
      walk
        denv
        (sz + n + a)
        (Push n a br p brSect c ck)
        k

    finish :: DEnv -> SZ -> SZ -> K -> K -> IO (Val, DEnv, Stack, K)
    finish !denv !sz !a !ck !k = do
      (seg, stk) <- grabSeg stk sz
      stk <- adjustArgs stk a
      return (BoxedVal $ Captured ck asz seg, denv, stk, k)
{-# INLINE splitCont #-}

abortCont ::
  Stack ->
  K ->
  AffineRef ->
  IO (AEnv, Stack, K)
abortCont !stk !k !r = walk (asize stk) k
  where
    walk :: SZ -> K -> IO (AEnv, Stack, K)
    walk !sz = \case
      KE -> die [] "abortCont: fell off stack"
      (CB _) -> die [] "abortCont: fell off stack"
      (Local _ a k) -> walk (sz + a) k
      (Push n a _ _ _ _ k) -> walk (sz + n + a) k
      (Keep _ a k) -> walk (sz + a) k
      -- dynamic mark cannot match
      (Mark a _ _ k) -> walk (sz + a) k
      (AMark a aenv s k)
        | r == s -> finish aenv sz a k
        | otherwise -> walk (sz + a) k

    finish :: AEnv -> SZ -> SZ -> K -> IO (AEnv, Stack, K)
    finish !aenv !sz !a !k = do
      stk <- truncateSeg stk sz
      stk <- adjustArgs stk a
      pure (aenv, stk, k)
{-# INLINE abortCont #-}

resolve :: CCache p -> HEnv -> Stack -> MRef -> IO Val
resolve _ _ _ (Env cix mcomb) = pure (mCombVal cix mcomb)
resolve _ _ stk (Stk i) = peekOff stk i
resolve _ (HEnv aenv denv) _ (Dyn i)
  | Just v <- EC.lookup i denv = pure v
  | Just (ARef r) <- EC.lookup i aenv = BoxedVal <$> readIORef r
  | otherwise = unhandledErr "resolve" i
{-# INLINE resolve #-}

unhandledErr :: String -> Word64 -> IO a
unhandledErr fname i =
  TN.typeReferences >>= \rs -> case EC.lookup i rs of
    Just r -> bomb (show r)
    Nothing -> bomb (show i)
  where
    bomb sh = die [] $ fname ++ ": unhandled ability request: " ++ sh

rCombSection :: EnumMap Word64 MCombs -> CombIx -> MComb
rCombSection combs (CIx r n i) =
  case EC.lookup n combs of
    Just cmbs -> case EC.lookup i cmbs of
      Just cmb -> RComb cmb
      Nothing -> error $ "unknown section `" ++ show i ++ "` of combinator `" ++ show n ++ "`. Reference: " ++ show r
    Nothing -> error $ "unknown combinator `" ++ show n ++ "`. Reference: " ++ show r

resolveSection :: CCache p -> Section -> IO MSection
resolveSection cc section = do
  rcombs <- readTVarIO (combs cc)
  pure $ rCombSection rcombs <$> section

dummyRef :: Reference
dummyRef = Builtin (DTx.pack "dummy")

updateMap :: (Semigroup s) => s -> TVar s -> STM s
updateMap new0 r = do
  new <- evaluateSTM new0
  stateTVar r $ \old ->
    let total = new <> old in (total, total)

decodeCacheArgument :: USeq -> IO [(Reference, Code Reference)]
decodeCacheArgument s = traverse (f <=< decodeVal) $ toList s
  where
    f (Ref r, rco) = pure (r, dereference rco)
    f _ = die [] "decodeCacheArgument: Con reference"

-- Just evaluating to force exceptions. Shouldn't actually be that
-- unsafe.
evaluateSTM :: a -> STM a
evaluateSTM x = unsafeIOToSTM (evaluate x)

-- If this flag is set, all code is run through serialization before
-- loading. This renames variables, and it's possible a problem would
-- only be visible with the renamed variables. This allows testing
-- these cases just by rebuilding ucm, rather than actually concocting
-- a test that involves remote code loading.
#if defined(CODE_SERIAL_CHECK)

normalizeCode :: Code Reference -> Code Reference
normalizeCode co = case deserializeCode (serializeCode False co) of
  Left _ -> error "normalizeCode: impossible"
  Right co -> co

normalizeCodes ::
  [(Reference, Code Reference)] -> [(Reference, Code Reference)]
normalizeCodes = fmap $ second normalizeCode

#else

normalizeCodes ::
  [(Reference, Code Reference)] -> [(Reference, Code Reference)]
normalizeCodes = id

#endif

cacheAdd0 ::
  (RuntimeProfiler p) =>
  S.Set Reference ->
  [(Reference, Code Reference)] ->
  [(Reference, Set Reference)] ->
  CCache p ->
  IO ()
cacheAdd0 ntys0 (normalizeCodes -> termSuperGroups) sands cc = go
  where
    toAdd = M.fromList (termSuperGroups <&> second codeGroup)
    -- Which record schemas this code needs is a property of the code, so read it
    -- off the groups rather than making every caller work it out.
    recSchemas = foldMap (ANF.groupRecordSchemas . codeGroup . snd) termSuperGroups

    -- Every new combinator gets a native code cell (see unison-runtime/src/Unison/Runtime/JIT/design.md).
    -- Cells come from the cache's pool, so the transaction never allocates
    -- memory, which a retried transaction would leak. If the pool is too
    -- small, the transaction makes no changes to the code and reports how
    -- many cells it needs; the pool is grown outside the transaction and
    -- the whole thing is tried again.
    go = do
      -- the new types are numbered before the transaction, by the
      -- process-wide registry (Unison.Runtime.TypeNumbers): a number is
      -- harmless to hand out whether or not the rest commits. The emitter
      -- needs the numbers of every type the code mentions.
      _ <- TN.typeNumbers ntys0
      rty <- TN.typeNumberMap
      result <- atomically (transaction rty)
      case result of
        Left needed -> do
          pool <- readTVarIO (nativeCells cc)
          pool' <- growNativeCellPool (initialNativeCount (jit cc)) needed pool
          atomically $ writeTVar (nativeCells cc) pool'
          go
        Right (gaps, (unresolvedCacheableCombs, unresolvedNonCacheableCombs, newCombs, newCombRefs)) -> do
          unless (null gaps) $
            hPutStrLn stderr . unlines $
              "Warning: the runtime loaded some code unoptimized, because its optimizer"
                : "made a change it could not undo (a bug; please report it at"
                : "https://github.com/unisonweb/unison/issues). The code runs correctly,"
                : "only more slowly. What it could not undo:"
                : map ("  " ++) gaps
          when (JIT.dumpMCode (jitConfig (jit cc))) $
            for_ (EC.mapToList (unresolvedCacheableCombs <> unresolvedNonCacheableCombs)) \(w, cmbs) ->
              for_ (EC.mapToList cmbs) \(i, c) -> JIT.jitDump (prettyComb w i c "")
          for_ (EC.mapToList newCombs) \(w, cmbs) ->
            for_ (EC.lookup w newCombRefs) \r -> jitCompileGroup (jit cc) (sandboxed cc) r w cmbs
          preEvalTopLevelConstants unresolvedCacheableCombs unresolvedNonCacheableCombs cc

    transaction rty = do
      have <- readTVar (intermed cc)
      haveRecSchemas <- readTVar (recordRefs cc)
      let new = M.difference toAdd have
      let sz = fromIntegral $ M.size new
      let rs = M.keys new
      LoadedBatch opt optInfos' batch <- (\opts -> loadBatch opts have new) <$> readTVar (optInfos cc)
      -- The terms and schemas are numbered here. Numbering is harmless to
      -- commit even if the pool turns out to be too small: the numbers are
      -- simply used or skipped.
      -- two numbers per group: the second for the unoptimized copy of a
      -- group the explosion rewrote (MCode.emitCombs), unused otherwise
      ntm <- stateTVar (freshTm cc) $ \i -> (i, i + 2 * sz)
      let newRefTm = M.fromList $ zip rs [ntm ..]
      rtm <- (newRefTm <>) <$> readTVar (refTm cc)
      let newRecSchemas = recSchemas `Set.difference` (BM.keysSetL haveRecSchemas)
      let numNewRecSchemas = fromIntegral $ Set.size newRecSchemas
      nrs <- stateTVar (freshRecSchema cc) $ \i -> (i, i + numNewRecSchemas)
      let newRecSchemaMap = BM.fromList $ zip (Set.toList newRecSchemas) (ANF.RecordRef <$> [nrs ..])
          rrLookup = newRecSchemaMap <> haveRecSchemas
      -- Field names no longer need pre-registering here: building a record's
      -- shape during emit interns any name it hasn't seen.
      oldRfms <- readTVar (recordFieldMappings cc)
      -- check for missing references
      -- the batch with the emitter's rewrites, or, to load it unoptimized,
      -- without
      let rnsFor rw =
            RN
              (refLookup "ty" rty)
              (refLookup "tm" rtm)
              (batchArity batch)
              (if rw then batchSpecs batch else const Nothing)
              (if rw then batchRets batch else const Nothing)
              (recordRefLookup rrLookup)
              rw
          combinate :: RefNums -> Word64 -> Word64 -> (Reference, SuperGroup Reference Symbol) -> State RecordFieldMappings (Either [DeoptGap] ((Word64, EnumMap Word64 Comb), Maybe (Word64, EnumMap Word64 Comb)))
          combinate rns n nb (r, g) = fmap (\(o, mb) -> ((n, o), (nb,) <$> mb)) <$> emitCombs rns r n nb g
          emitBatch rw = traverse (\(n, nb, rg) -> combinate (rnsFor rw) n nb rg) (zip3 [ntm ..] [ntm + sz ..] (M.toList opt))
      let combRefUpdates = (mapFromList $ zip [ntm ..] rs)
      let combIdFromRefMap = (M.fromList $ zip rs [ntm ..])
      let newCacheableCombs =
            termSuperGroups
              & mapMaybe
                ( \case
                    (ref, CodeRep _ Cacheable) ->
                      M.lookup ref combIdFromRefMap
                    _ -> Nothing
                )
              & EC.setFromList
      -- A deoptimization table of the rewritten code that cannot be built
      -- (MCode.emitCombs) is a bug in the rewrites; the batch is then
      -- loaded with them off, which needs no tables, and the caller
      -- warns. The whole batch, since a group calls the workers the
      -- rewrites made for another of the batch's groups. Under
      -- UNISON_STRICT_DEOPT, as in the tests, the bug stops the load.
      let (optimized, rfms1) = runState (emitBatch True) oldRfms
          (emittedCombs, newRFMs, gaps) = case partitionEithers optimized of
            ([], ok) -> (ok, rfms1, [])
            (gss, _)
              | strictDeopt -> internalBug [] $ "cacheAdd: a deoptimization table that cannot be built:\n" ++ unlines (concat gss)
              | otherwise ->
                  let (plain, rfms2) = runState (emitBatch False) rfms1
                      noGap = either (\gs -> internalBug [] $ "cacheAdd: a deoptimization table with the rewrites off:\n" ++ unlines gs) id
                   in (map noGap plain, rfms2, concat gss)
          -- the unoptimized copies, loaded like any group but under no
          -- reference (not in combRefs), so nothing calls or compiles them:
          -- a continuation from another process resumes in them
          -- (reifyValue, JIT/design.md "Continuations across processes")
          newBaseNums = EC.mapFromList [(n, nb) | ((n, _), Just (nb, _)) <- emittedCombs]
          uncelled =
            sanitizeCombsOfForeignFuncs (sandboxed cc) sandboxedForeignFuncs $
              mapFromList (map fst emittedCombs ++ [bc | (_, Just bc) <- emittedCombs])
          (cellCount, _) = attachNativeCells nullPtr uncelled
      pool <- readTVar (nativeCells cc)
      case takeNativeCells cellCount pool of
        Nothing -> pure (Left cellCount)
        Just (cells, pool') -> do
          -- Everything is in hand. From here on the transaction only writes.
          writeTVar (nativeCells cc) pool'
          int' <- updateMap new (intermed cc)
          writeTVar (optInfos cc) optInfos'
          rtm' <- updateMap newRefTm (refTm cc)
          rrs <- updateMap newRecSchemaMap (recordRefs cc)
          newCombRefs <- updateMap combRefUpdates (combRefs cc)
          nbn <- updateMap newBaseNums (baseNums cc)
          (unresolvedNewCombs, unresolvedCacheableCombs, unresolvedNonCacheableCombs, newCombs, updatedCombs) <- stateTVar (combs cc) \oldCombs ->
            let unresolvedNewCombs :: EnumMap Word64 (GCombs any CombIx)
                unresolvedNewCombs = absurdCombs (snd (attachNativeCells cells uncelled))
                (unresolvedCacheableCombs, unresolvedNonCacheableCombs) =
                  EC.mapToList unresolvedNewCombs & foldMap \(w, gcombs) ->
                    if EC.member w newCacheableCombs
                      then (EC.mapSingleton w gcombs, mempty)
                      else (mempty, EC.mapSingleton w gcombs)
                newCombs :: EnumMap Word64 MCombs
                newCombs = resolveCombs (Just oldCombs) $ unresolvedNewCombs
                updatedCombs = newCombs <> oldCombs
             in ((unresolvedNewCombs, unresolvedCacheableCombs, unresolvedNonCacheableCombs, newCombs, updatedCombs), updatedCombs)
          nsc <- updateMap unresolvedNewCombs (srcCombs cc)
          nsn <- updateMap (M.fromList sands) (sandbox cc)
          ncc <- updateMap newCacheableCombs (cacheableCombs cc)
          writeTVar (recordFieldMappings cc) newRFMs
          -- Now that the code cache is primed with everything we need,
          -- we can pre-evaluate the top-level constants.
          pure $ int' `seq` rtm' `seq` rrs `seq` newCombRefs `seq` nbn `seq` updatedCombs `seq` nsn `seq` ncc `seq` nsc `seq` Right (gaps, (unresolvedCacheableCombs, unresolvedNonCacheableCombs, newCombs, newCombRefs))

-- | A batch of code as loading makes it, before it is emitted ('loadBatch').
data LoadedBatch = LoadedBatch
  { -- | the batch's groups, optimized
    loadedGroups :: M.Map Reference (SuperGroup Reference Symbol),
    -- | what is known about the code loaded so far, this batch included
    loadedOptInfos :: ANF.OptInfos Reference Symbol,
    -- | what the emitter's rewrites (Unison.Runtime.MCode.Explode) know
    -- about the batch
    loadedBatch :: Batch
  }

-- | What loading does to a batch of code before emitting it, given what is
-- known about the code loaded before it and that code: the replacements,
-- the optimizations (Unison.Runtime.ANF.Optimize), and what the
-- emitter's rewrites decide over the batch (the loop state its functions
-- take as fields, and the products they return: decided over the batch,
-- since that is where a function's callers are). 'cacheAdd0' loads code
-- this way, and `ir.optimized` in ucm shows code made this way.
loadBatch ::
  ANF.OptInfos Reference Symbol ->
  M.Map Reference (SuperGroup Reference Symbol) ->
  M.Map Reference (SuperGroup Reference Symbol) ->
  LoadedBatch
loadBatch opts0 have new =
  LoadedBatch opt opts $
    Batch (flip M.lookup exploded) (flip M.lookup rets) (flip M.lookup arities) True
  where
    (opt, opts) = haff $ ANF.optimize (fmap replace new) opts0
    replace =
      ANF.replaceConstructors pseudoConstructors
        . ANF.replaceFunctions functionReplacements
    haff (cmbs, os) =
      (M.mapWithKey (ANF.optimizeHandler Builtin os) cmbs, os)
    arities = fmap ANF.entryArity (new <> have) <> builtinArities
    rets = returns opt
    exploded = explosions rets opt

preEvalTopLevelConstants ::
  (RuntimeProfiler p) =>
  (EnumMap Word64 (GCombs Val CombIx)) ->
  (EnumMap Word64 (GCombs Val CombIx)) ->
  CCache p ->
  IO ()
preEvalTopLevelConstants cacheableCombs newCombs cc = do
  activeThreads <- Just <$> UnliftIO.newIORef mempty
  evaluatedCacheableCombsVar <- newTVarIO mempty
  for_ (EC.mapToList cacheableCombs) \(w, _) -> do
    let hook xstk = do
          val <- peek (packXStack xstk)
          atomically $ do
            modifyTVar evaluatedCacheableCombsVar $ EC.mapInsert w (EC.mapSingleton 0 $ CachedVal w val)
    apply0 (Just hook) cc activeThreads w
      `catch` \e ->
        -- ignore sandboxing exceptions during pre-eval, in case they
        -- don't matter for the final result.
        if isSandboxingException e
          then pure ()
          else throwIO e

  evaluatedCacheableCombs <- readTVarIO evaluatedCacheableCombsVar
  let allNew = evaluatedCacheableCombs <> newCombs
  -- Rewrite all the inlined combinator references to point to the
  -- new cached versions.
  atomically $ modifyTVar (combs cc) (\existingCombs -> (resolveCombs (Just $ EC.mapDifference existingCombs allNew) allNew) <> existingCombs)

-- Checks if a runtime exception is due to sandboxing.
--
-- This is used above during pre-evaluation, to ignore sandboxing
-- exceptions for top-level constant dependencies of docs and such, in
-- case the docs don't actually evaluate them.
isSandboxingException :: RuntimeExn -> Bool
isSandboxingException (PE _ _ msg) =
  Text.isPrefixOf sdbx1 msg || Text.isPrefixOf sdbx2 msg
  where
    sdbx1 = "attempted to use sandboxed operation"
    sdbx2 = "Attempted to use disallowed builtin in sandboxed"
isSandboxingException _ = False

expandSandbox ::
  Map Reference (Set Reference) ->
  [(Reference, SuperGroup Reference Symbol)] ->
  [(Reference, Set Reference)]
expandSandbox sand0 groups = fixed mempty
  where
    f sand False r = fromMaybe mempty $ M.lookup r sand
    f _ True _ = mempty

    h sand (r, foldGroupLinks (f sand) -> s)
      | S.null s = Nothing
      | otherwise = Just (r, s)

    fixed extra
      | extra == extra' = new
      | otherwise = fixed extra'
      where
        new = mapMaybe (h $ extra <> sand0) groups
        extra' = M.fromList new

cacheAdd ::
  (RuntimeProfiler p) =>
  [(Reference, Code Reference)] ->
  CCache p ->
  IO [Reference]
cacheAdd l cc = do
  rtm <- readTVarIO (refTm cc)
  rty <- TN.typeNumberMap
  sand <- readTVarIO (sandbox cc)
  let known = M.keysSet rtm <> S.fromList (view _1 <$> l)
      f b r
        | not b, S.notMember r known = Const (S.singleton r, mempty)
        | b, M.notMember r rty = Const (mempty, S.singleton r)
        | otherwise = Const (mempty, mempty)
      (missing, tys) =
        getConst $ (foldMap . foldMap . foldGroup) (foldGroupLinks f) l
      l'' = filter (\(r, _) -> M.notMember r rtm) l
      l' = map (second codeGroup) l''
  if S.null missing
    then [] <$ cacheAdd0 tys l'' (expandSandbox sand l') cc
    else pure $ S.toList missing

data ReflectionState = RS
  { _tyNums :: HM.HashMap Word64 RefNum,
    _tmNums :: HM.HashMap Word64 RefNum,
    _canonST :: {-# UNPACK #-} !CanonST
  }

type Reflect = StateT ReflectionState IO

emptyRS :: ReflectionState
emptyRS = RS HM.empty HM.empty emptyCST

mediate :: Canonize a -> Reflect a
mediate act = StateT \(RS sty stm cst) ->
  second (RS sty stm) <$> runStateT act cst
{-# INLINE mediate #-}

canonicalizeReference :: Bool -> Reference -> Reflect RefNum
canonicalizeReference isTy = mediate . resolveRef isTy

canonicalizeReferent :: Referent -> Reflect (Referent' RefNum)
canonicalizeReferent = mediate . canonicalizeRefs

canonicalizeReferenced ::
  (Referential t) => Referenced t -> Reflect (t RefNum)
canonicalizeReferenced x = mediate $ recanonicalizeRefs x
{-# INLINE canonicalizeReferenced #-}

-- | The second half of @specialize@ (ANF/Specialize/design.md): a closure
-- that has captured something, specialized on all of it. Anything else (a
-- closure that has captured nothing, a builtin, a value that isn't a
-- closure) is returned as it is, which is always correct, since a
-- specialized closure means the same as the closure it was made from. The
-- closure is also returned as it is when the partial evaluator gives up.
--
-- The specialized closure is an ordinary closure over a generated group,
-- so equality, ordering, hashing and serialization are the existing ones.
-- It holds the arguments of the closure it was made from, in the same
-- order, then any constants the generated code needs: ANF has no node for
-- an arbitrary value, so a known value that isn't a literal is a parameter
-- (ANF.Specialize.threadConsts).
--
-- The group's reference is a hash of the generated code, as
-- @Code.validateLinks@ computes it ('hashedGroup'), and @Code.lookup@
-- finds the group like any other loaded code, so another process gets it
-- by the usual code sync.
--
-- 'specialized' remembers what was made of each closure, by a hash of the
-- closure ('closureKey'), so specializing the same closure twice in this
-- process does the work once and gives equal closures.
--
-- 'specializations' remembers, per generated group, the original
-- combinator and how many arguments its closure had, only for showing a
-- specialized closure as @specialize f x@ (the decompiler, @runtime.ir@).
-- Neither table leaves the process.
specializeClosure :: CCache p -> Val -> IO Val
specializeClosure cc val =
  specializedCode cc Nothing val >>= \case
    Nothing -> pure val
    Just (generated, extras, new) -> do
      result <- mkClosure cc generated 0 (capturedBy val ++ extras)
      -- whoever specializes expects the result to be hot: ask the
      -- JIT for it now rather than after the call threshold (only
      -- in the on mode: eager compiles it as it is loaded, and off
      -- never)
      case result of
        Just (BoxedVal (PAp scix (LamI _ _ _ cell) _))
          | new,
            JIT.On <- JIT.mode (jitConfig (jit cc)) ->
              jitRequestGroup (jit cc) (sandboxed cc) (combs cc) (combRefs cc) scix cell
        _ -> pure ()
      pure (fromMaybe val result)
  where
    capturedBy = \case
      BoxedVal (PAp _ _ args) -> segToList args
      _ -> []

-- | A new cache of code with the builtins' ('Types.baseCCache'), whose
-- partial evaluator is the one that puts the functions given to loops in
-- the planner's form ('loopFunction') from here on.
baseCCache :: RJIT.JIT -> Bool -> IO (CCache ())
baseCCache jit sandboxed = do
  cc <- Types.baseCCache jit sandboxed
  cc <$ formLoopFunctionsBy cc

-- | Makes the cache's partial evaluator the one that puts the functions
-- given to loops in the planner's form ('loopFunction'). Every cache code
-- runs from needs it, a compiled program's too (Unison.Runtime.Standalone):
-- without it, a loop's function that captured a function (@Loop.map@'s)
-- doesn't plan, and every run of the loop takes the generic path.
formLoopFunctionsBy :: CCache p -> IO ()
formLoopFunctionsBy cc =
  -- (a process may have several caches, the sandboxed runtime's beside
  -- the other: a function is put in form by the one that has its code)
  atomicModifyIORef' Lambda.normalizer \others -> (\f -> loopFunction cc f >>= maybe (others f) pure, ())

-- | A function given to a loop (@Loop.map@ and the rest), in the form the
-- loops' planner reads (Unison.Runtime.PrimitiveArray.Lambda): a closure of the
-- numbers the function captured, wherever they were (in a function it
-- captured, in a tuple or a record: the leaves, 'Lambda.capLeaves'), over
-- code the partial evaluator made for the rest, which is the function's
-- code and the codes and constructors of what it captured. In that code
-- the calls of known functions are unfolded, matches on known values are
-- gone and the program's constants are their values. One code so serves
-- every closure of the function that differs only in its numbers.
--
-- The closure is returned as it is when the partial evaluator gives up
-- (within much less work than @specialize@ allows, and code of a size
-- that doesn't depend on the function's own, which may be a few calls
-- that unfold to all a loop's program takes) or the code made needs a constant that isn't in the code.
-- The planner then refuses it unless everything it captured is a number.
--
-- 'specialized' remembers the code by a hash of the function's code and
-- the shapes of what it captured, so the work is done once for those.
--
-- Nothing when this cache hasn't the closure's code; Just Nothing for the
-- closure as it is.
loopFunction :: CCache p -> Val -> IO (Maybe (Maybe Val))
loopFunction cc val = case val of
  _ | optimizationSetting LoopFunctions == Just False -> pure (Just Nothing)
  BoxedVal (PAp (CIx r _ _) _ args) -> do
    known <- M.member r <$> readTVarIO (refTm cc)
    if not known
      then pure Nothing
      else do
        types <- TN.typeNumberMap
        let byNumber = M.fromList [(n, t) | (t, n) <- M.toList types]
            caps = map Lambda.capOf (segToList args)
            shape = \case
              Lambda.CapFn (CIx r' _ i') cs -> SP.FnArg r' i' <$> traverse shape cs
              Lambda.CapData t cs
                | (TT.RTag n, ct) <- TT.unpackTags t -> do
                    ty <- M.lookup n byNumber
                    SP.DataArg ty ct <$> traverse shape cs
              _ -> Just SP.AnyArg
        case traverse shape caps of
          Nothing -> pure (Just Nothing)
          Just shapes ->
            specializedCode cc (Just shapes) val >>= \case
              -- (no constants beyond the code's)
              Just (generated, [], _) -> Just <$> mkClosure cc generated 0 (Lambda.capLeaves caps)
              _ -> pure (Just Nothing)
  _ -> pure Nothing

-- | The code the partial evaluator makes of a closure, loaded: its
-- reference, the constants it takes after the closure's own arguments,
-- and whether it was loaded now. On everything the closure captured
-- ('specializeClosure'), or on the shapes given for what it captured (a
-- loop's function, 'loopFunction': then within less work, and for a
-- closure that may have captured nothing). Nothing when there is no code
-- for the closure or the partial evaluator gives up.
specializedCode :: CCache p -> Maybe [SP.ArgShape] -> Val -> IO (Maybe (Reference, [Val], Bool))
specializedCode cc forLoop val = case val of
  BoxedVal (PAp cix@(CIx r _ i) _ args)
    | captured <- segToList args,
      isJust forLoop || not (null captured),
      -- only a lambda's entry, never a section after a let in it
      i .&. 0xffff == 0 -> do
        groups <- readTVarIO (intermed cc)
        names <- readTVarIO (combNames cc)
        case M.lookup r groups >>= lambdaGroup (fromIntegral (i `shiftR` 16)) of
          Nothing -> pure Nothing
          Just _ -> do
            key <- case forLoop of
              Nothing -> closureKey cc val
              Just shapes ->
                let digest :: Digest Blake2b_256
                    digest = hashlazy (BB.toLazyByteString (BB.string7 "unison loop function\0" <> BB.stringUtf8 (show (r, i, shapes))))
                 in pure (Derived (Hash.fromByteString (convert digest)) 0)
            remembered <- M.lookup key <$> readTVarIO (specialized cc)
            let remember made = atomically . modifyTVar' (specialized cc) $ M.insert key made
            made <- case remembered of
              Just known -> pure (fmap (\(generated, extras) -> (generated, extras, False)) known)
              Nothing -> do
                walked <- case forLoop of
                  Nothing -> SP.specializeLambda (specEnv cc groups names) (specLimits (M.lookup r groups) captured) r i captured
                  Just shapes -> SP.specializeShaped (specEnv cc groups names) (specLimits (M.lookup r groups) []) {SP.slSteps = 20000, SP.slFunctions = 16, SP.slOutput = 8000} r i shapes
                when specializeDebug $ do
                  (runs, cut, failed, loads) <- readIORef knownCounts
                  ngroups <- M.size <$> readTVarIO (intermed cc)
                  hPutStrLn stderr ("[specialize] known code so far: " ++ show runs ++ " runs, " ++ show cut ++ " cut off by time, " ++ show failed ++ " failed, " ++ show loads ++ " terms loaded; " ++ show ngroups ++ " groups in the cache")
                case walked of
                  Left why -> do
                    when specializeDebug $
                      hPutStrLn stderr ("[specialize] " ++ show r ++ ": gave up (" ++ why ++ "), keeping the original closure")
                    Nothing <$ remember Nothing
                  Right (walkedGroup, extras) -> do
                    let (generated, grp) = hashedGroup key walkedGroup
                    when specializeDebug $ do
                      hPutStrLn stderr ("[specialize] " ++ show r ++ ": " ++ show (length (ANF.group grp)) ++ " residual functions")
                      forM_ extras \c -> hPutStrLn stderr ("[specialize] constant: " ++ take 160 (drop 60 (show c)))
                      hPutStrLn stderr (ANF.prettyGroup @Symbol (show generated) grp "")
                    -- read again: the walk may have specialized, and so
                    -- loaded, other closures
                    new <- M.notMember generated <$> readTVarIO (intermed cc)
                    when new $ do
                      sands <- readTVarIO (sandbox cc)
                      let sand = M.findWithDefault mempty r sands
                      -- no profiler: the group is not a cached value, so
                      -- loading it runs nothing
                      cacheAdd0 S.empty [(generated, CodeRep grp Uncacheable)] [(generated, sand)] cc {profiler = ()}
                    -- only for a group loaded here: generated code that is
                    -- the same as code already loaded (the function's own,
                    -- when specializing changed nothing) has that code's
                    -- reference, and is shown as that code. Two closures
                    -- may generate the same code; the first is the one shown.
                    -- (and only for @specialize@'s: a loop's function is
                    -- never a value of the program)
                    when (new && isNothing forLoop) . atomically . modifyTVar' (specializations cc) $
                      M.insert generated (cix, length captured, length extras)
                    -- constants taken out of a mutable value are this
                    -- closure's own, though the key and the code are shared
                    -- with closures holding other mutable values: not
                    -- remembered, so each such closure is walked
                    unless (any containsMutable extras) $ remember (Just (generated, extras))
                    pure (Just (generated, extras, new))
            pure made
  _ -> pure Nothing
  where
    -- the group with the lambda at index k (0 for the entry, k for the
    -- k-th local function) as its entry; the local functions stay, since
    -- the lambda may call them
    lambdaGroup k (ANF.Rec grp ent)
      | k == 0 = Just (ANF.Rec grp ent)
      | k <= length grp = Just (ANF.Rec grp (snd (grp !! (k - 1))))
      | otherwise = Nothing

-- | What the partial evaluator gets from the runtime
-- (Unison.Runtime.ANF.Specialize): the groups as they are, and the
-- interpreter for anything known.
specEnv :: CCache p -> M.Map Reference (SuperGroup Reference Symbol) -> M.Map Reference DTx.Text -> SP.SpecEnv
specEnv cc groups names =
  SP.SpecEnv
    { SP.seGroup = (`M.lookup` groups),
      SP.seRun = runKnown cc defaultKnownLimits,
      SP.sePrim = runPrim cc,
      SP.seData = mkData,
      SP.seClosure = mkClosure cc,
      SP.seBoundary = Builtin "specialize.boundary",
      SP.seRunTerm = runTerm cc,
      SP.seCallsBack = (`S.member` callingBack),
      SP.seName = (`M.lookup` names),
      SP.seNote = \note -> when specializeDebug (hPutStrLn stderr ("[specialize] " ++ note))
    }

-- | The builtins that can call back into Unison code, from their code:
-- those that apply or force one of their arguments, resume a continuation
-- or fork, run a transaction or catch.
callingBack :: S.Set Reference
callingBack =
  S.fromList [r | (r, (_, ANF.Lambda _ (ABTN.TAbss vs body))) <- M.toList builtinLookup, callsBack (S.fromList vs) body]
  where
    callsBack vs = any (calling vs) . anfNodes
    calling vs = \case
      ANF.AApp fn _ -> case fn of
        ANF.FVar f -> S.member f vs
        ANF.FCont _ -> True
        ANF.FPrim (Left op) -> opKind op == CallingOp
        ANF.FPrim (Right _) -> False
        ANF.FComb _ -> False
        ANF.FCon _ _ -> False
        ANF.FReq _ _ -> False
        ANF.FRec _ -> False
        ANF.FRecSet _ -> False
        ANF.FWorker _ _ -> False
        ANF.FYield -> False
      ANF.AFrc f -> S.member f vs
      ANF.ALet {} -> False
      ANF.AName {} -> False
      ANF.ALit _ -> False
      ANF.ABLit _ -> False
      ANF.AMatch {} -> False
      ANF.AShift {} -> False
      ANF.AHnd {} -> False
      ANF.AVar _ -> False
      ANF.ADiscard _ -> False
      ANF.ALocal {} -> False
      ANF.AUpdate {} -> False
      ANF.ABox _ -> False

-- | A term run on the interpreter with values for its free variables,
-- through a group of its own whose parameters they are, loaded the first
-- time (its reference comes from the code). Nothing when the term can't run
-- safely ('runKnown') or its code can't be loaded.
runTerm :: CCache p -> [(Symbol, ANF.Mem)] -> ANF.ANormal Reference Symbol -> [Val] -> IO (Maybe Val)
runTerm cc fvs t vs =
  fmap (either (const Nothing) id) . UnliftIO.tryAny $ do
    groups <- readTVarIO (intermed cc)
    unless (M.member ref groups) $ do
      when specializeDebug $ UnliftIO.modifyIORef' knownCounts (\(r, t, f, l) -> (r, t, f, l + 1))
      cacheAdd0 S.empty [(ref, CodeRep grp Uncacheable)] [] cc {profiler = ()}
    mkClosure cc ref 0 [] >>= \case
      Nothing -> pure Nothing
      Just f -> runKnown cc defaultKnownLimits f vs
  where
    grp = ANF.Rec [] (ANF.Lambda (map snd fvs) (ABTN.TAbss (map fst fvs) t))
    ref =
      let digest :: Digest Blake2b_256
          digest = hashlazy . BB.toLazyByteString $ BB.string7 ("unison specialize term\0" ++ show grp)
       in Derived (Hash.fromByteString (convert digest)) 0

-- | A data value from its constructor and fields.
mkData :: Reference -> TT.CTag -> [Val] -> IO (Maybe Val)
mkData r t vs = do
  rty <- TN.typeNumberMap
  case M.lookup r rty of
    Nothing -> pure Nothing
    Just n -> Just . boxedVal . formDataReplaced (packTags (TT.RTag n) t) <$> traverseListToSeg pure vs

-- | A closure of a group's lambda, by index, over the given arguments.
mkClosure :: CCache p -> Reference -> Word64 -> [Val] -> IO (Maybe Val)
mkClosure cc r i vs = do
  rtm <- readTVarIO (refTm cc)
  cmbs <- readTVarIO (combs cc)
  case M.lookup r rtm of
    Nothing -> pure Nothing
    Just n ->
      let cix = CIx r n i
       in case rCombSection cmbs cix of
            RComb (Comb rcomb@LamI {} _) ->
              Just . boxedVal . PAp cix rcomb <$> traverseListToSeg pure vs
            _ -> pure Nothing

-- | A primitive or foreign function applied to known arguments, run on the
-- interpreter through a group of its own that applies it to its
-- parameters, loaded the first time. Primitives with effects, ones on
-- mutable state and ones yielding a sum don't run.
runPrim :: CCache p -> Either ANF.POp ForeignFunc -> [Val] -> IO (Maybe Val)
runPrim cc p vs
  | not allowed = pure Nothing
  | otherwise = do
      groups <- readTVarIO (intermed cc)
      unless (M.member ref groups) $
        cacheAdd0 S.empty [(ref, CodeRep grp Uncacheable)] [] cc {profiler = ()}
      mkClosure cc ref 0 [] >>= \case
        Nothing -> pure Nothing
        Just f -> runKnown cc defaultKnownLimits f vs
  where
    n = length vs
    xs = [Var.freshenId (fromIntegral k) (Var.named "x") | k <- [1 .. n]] :: [Symbol]
    grp = ANF.Rec [] (ANF.Lambda (replicate n ANF.BX) (ABTN.TAbss xs (ANF.TApp (ANF.FPrim p) xs)))
    ref =
      let digest :: Digest Blake2b_256
          digest = hashlazy . BB.toLazyByteString $ BB.string7 ("unison specialize primitive\0" ++ show p ++ "\0" ++ show n)
       in Derived (Hash.fromByteString (convert digest)) 0
    allowed = case p of
      Left op -> opKind op == PureOp
      Right ff ->
        not (S.member ff sandboxedForeignFuncs)
          && not (stateBuiltin (Builtin (foreignFuncBuiltinName ff)))

-- | The key 'specialized' remembers a closure by: a hash of the
-- closure, as the value hash serializes it, under a prefix that keeps it
-- apart from any codebase hash. A value that can't be serialized (a mutable
-- reference, a handle) is hashed as a placeholder: the code doesn't depend
-- on which it is, since such values never enter known computation
-- ('runKnown'), and the closures still differ, each holding its own.
-- A closure that can't be reflected for another reason gets a fresh
-- reference.
closureKey :: CCache p -> Val -> IO Reference
closureKey cc val = do
  bytes <-
    -- (tryAny passes asynchronous exceptions on)
    UnliftIO.tryAny (reflectValueWith True cc val >>= evaluate . serializeValueForHash . dereference) >>= \case
      Right bs -> pure bs
      Left _ -> do
        u <- atomicModifyIORef' freshSpecializations \n -> (n + 1, n)
        pure . BB.toLazyByteString $ BB.string7 "fresh" <> BB.word64BE u
  let digest :: Digest Blake2b_256
      digest = hashlazy (BB.toLazyByteString (BB.string7 "unison specialize\0") <> bytes)
  pure $ Derived (Hash.fromByteString (convert digest)) 0

-- | A generated group under the reference @Code.validateLinks@ computes
-- for it: a hash of its code. The reference given is only a placeholder
-- for the hashing, which wants one.
hashedGroup :: Reference -> SuperGroup Reference Symbol -> (Reference, SuperGroup Reference Symbol)
hashedGroup placeholder grp = case rehashGroups (M.singleton placeholder grp) of
  Right (renamed, grps)
    | Just generated <- M.lookup placeholder renamed,
      Just hashed <- M.lookup generated grps ->
        (generated, hashed)
  _ -> (placeholder, grp)

-- * Running known code

--
-- What the specializer computes from known values it computes on the
-- interpreter (ANF/Specialize/design.md, "What runs at specialization time").

-- | A profiler whose ticker counts calls down and aborts at zero: the
-- fuel for running known code. Native code never calls the ticker, which
-- is why 'runKnown' has a time limit too.
newtype Fuel = Fuel (IORef Int)

data OutOfFuel = OutOfFuel
  deriving (Show)

instance Exception OutOfFuel

instance RuntimeProfiler Fuel where
  newtype Ticker Fuel = FuelTicker (IORef Int)
  startTicker (Fuel r) = pure (FuelTicker r, pure ())
  checkTicker (FuelTicker r) _ _ = do
    n <- readIORef r
    if n <= 0 then throwIO OutOfFuel else writeIORef r $! n - 1
  {-# INLINE checkTicker #-}

-- | How much known code may run: calls (the fuel) and microseconds.
data KnownLimits = KnownLimits
  { knownFuel :: !Int,
    knownMicros :: !Int
  }

-- | The stack a run of known code starts with, in slots besides its
-- arguments.
knownStackSlots :: Int
knownStackSlots = 32

defaultKnownLimits :: KnownLimits
defaultKnownLimits = KnownLimits {knownFuel = 1000000, knownMicros = 200000}

-- | A known function applied to known arguments, run now on the
-- interpreter, or Nothing when that can't be done safely: the code could
-- have an effect or read mutable state ('knownRunnable'), or it performs a
-- request nothing in it handles, fails, or runs out of fuel or time (a
-- builtin that runs no Unison code has no time limit). A
-- Nothing is never an error: the specializer then works through the call
-- itself. Fewer arguments than the function takes give a closure, more
-- apply the result to the rest.
runKnown :: CCache p -> KnownLimits -> Val -> [Val] -> IO (Maybe Val)
runKnown cc lim f args
  -- which mutable value it is mustn't shape the code (closureKey)
  | any containsMutable (f : args) = pure Nothing
  | otherwise =
      knownRunnable cc (f : args) >>= \case
        False -> pure Nothing
        True -> do
          fuel <- newIORef (knownFuel lim)
          result <- newIORef Nothing
          -- a small stack: nearly every run is one builtin, and a stack
          -- grows when it has to
          stk0 <- alloc (min (stackSlots (jit cc)) (knownStackSlots + length args))
          stk <- foldM (\stk v -> bump stk >>= \stk -> stk <$ poke stk v) stk0 args
          let env = cc {profiler = Fuel fuel}
              k0 = CB . Hook $ \xstk -> peek (packXStack xstk) >>= writeIORef result . Just
              -- the k-th argument sits at offset n - 1 - k from the top
              as = case reverse [0 .. length args - 1] of
                [] -> ZArgs
                [i] -> VArg1 i
                [i, j] -> VArg2 i j
                is -> VArgN $ PA.primArrayFromList is
              -- A builtin that runs no Unison code needs no time limit,
              -- and setting one up costs more than running it: nearly
              -- every run is one of these (an equality, an arithmetic
              -- operation on known numbers).
              limited
                | plainBuiltin = fmap Just
                | otherwise = timeout (knownMicros lim)
              plainBuiltin = case f of
                BoxedVal (PAp (CIx r@(Builtin _) _ 0) _ captured)
                  | S.notMember r callingBack,
                    Just arity <- M.lookup r builtinArities ->
                      length (segToList captured) + length args <= arity
                _ -> False
          outcome <-
            limited . UnliftIO.tryAny $ do
              (tick, cancel) <- startTicker (profiler env)
              apply tick env mempty Nothing stk k0 False as f `finally` cancel
          when specializeDebug $ case outcome of
            Nothing -> UnliftIO.modifyIORef' knownCounts (\(r, t, f, l) -> (r + 1, t + 1, f, l))
            Just (Left _) -> UnliftIO.modifyIORef' knownCounts (\(r, t, f, l) -> (r + 1, t, f + 1, l))
            _ -> UnliftIO.modifyIORef' knownCounts (\(r, t, f, l) -> (r + 1, t, f, l))
          case outcome of
            Just (Right ()) -> readIORef result
            _ -> pure Nothing

-- | Whether known code may run now: the values, the code of every closure
-- in them, and all the code that reaches, use no tracked builtin (the ones
-- that can do IO, which the sandbox map lists) and no operation on mutable
-- state ('stateBuiltin'). Conservative: a branch never taken counts. A
-- verdict is remembered per reference ('runnableRefs').
knownRunnable :: CCache p -> [Val] -> IO Bool
knownRunnable cc vals = do
  let roots = S.toList (foldMap valueCodeRefs vals)
  known <- readTVarIO (runnableRefs cc)
  case traverse (`M.lookup` known) roots of
    Just verdicts -> pure (and verdicts)
    Nothing -> do
      groups <- readTVarIO (intermed cc)
      sands <- readTVarIO (sandbox cc)
      let unsafe r = case r of
            Builtin _ -> M.member r sands || stateBuiltin r
            _ -> M.notMember r groups
          reach seen [] = seen
          reach seen (r : rs)
            | S.member r seen = reach seen rs
            | Just True <- M.lookup r known = reach seen rs
            | otherwise =
                reach (S.insert r seen) $
                  maybe [] ANF.groupTermLinks (M.lookup r groups) ++ rs
          reached = reach S.empty roots
          ok = not (any unsafe reached)
      -- everything reached reaches only what is reached, so a good verdict
      -- holds for all of it; a bad one only for the roots
      atomically . modifyTVar' (runnableRefs cc) $ \m ->
        if ok
          then M.union m (M.fromSet (const True) reached)
          else M.union m (M.fromList [(r, False) | r <- roots])
      pure ok

-- | The specializer's limits for a closure. The code it may generate is a
-- multiple of the size of its input: the code of the function's group
-- and the known values, since code specialized on a value (an interpreter
-- on a program) grows with it.
specLimits :: Maybe (SuperGroup Reference Symbol) -> [Val] -> SP.SpecLimits
specLimits grp captured =
  SP.defaultSpecLimits
    { SP.slOutput = outputFactor * (maybe 0 groupSize grp + foldl' (valueSize 10000) 0 captured),
      SP.slJoin = specializeJoin,
      SP.slBridge = specializeBridge
    }
  where
    outputFactor = 20
    groupSize (ANF.Rec fs ent) = sum (lamSize <$> ent : map snd fs)
    lamSize (ANF.Lambda _ body) = length (anfNodes body)

-- | Every node of a term.
anfNodes :: ANF.ANormal Reference Symbol -> [ANF.ANormalF Reference Symbol (ANF.ANormal Reference Symbol)]
anfNodes = \case
  ABTN.TAbs _ b -> anfNodes b
  ABTN.TTm x -> x : foldMap anfNodes x

-- | How many values a value is made of, added to a count, and no further
-- than the cap: a constructor and each of its fields, a closure and what
-- it captured, a list and its elements.
valueSize :: Int -> Int -> Val -> Int
valueSize cap n0 v0 = val n0 v0
  where
    val n v
      | n >= cap = n
      | otherwise = case v of
          BoxedVal c -> clo (n + 1) c
          UnboxedVal {} -> n + 1
    clo n = \case
      PAp _ _ (_, bseg) -> foldl' (\m c -> if m >= cap then m else clo (m + 1) c) n bseg
      DataC _ vs -> foldl' val n vs
      RecordC _ vs -> foldl' val n vs
      ListC vs -> foldl' val n vs
      -- counted as one value each, whatever they hold
      Captured {} -> n
      TextC _ -> n
      BytesC _ -> n
      Foreign _ -> n
      BlackHole -> n
      UnboxedTypeTag _ -> n
      Affine {} -> n

-- | Whether a value holds anything that can't be serialized: a mutable
-- reference, a mutable array, a handle.
containsMutable :: Val -> Bool
containsMutable = \case
  BoxedVal c -> go c
  UnboxedVal {} -> False
  where
    go = \case
      PAp _ _ (_, bseg) -> any go bseg
      DataC _ vs -> any containsMutable vs
      RecordC _ vs -> any containsMutable vs
      Captured _ _ (_, bseg) -> any go bseg
      ListC vs -> any containsMutable vs
      Foreign f -> case f of
        WrapArray a -> any containsMutable a
        WrapMap m -> any (\(x, y) -> containsMutable x || containsMutable y) (M.toList m)
        WrapReferent _ -> False
        WrapReference _ -> False
        WrapValue _ -> False
        WrapCode _ -> False
        WrapByteArray _ -> False
        WrapPrimArray _ -> False
        WrapInteger _ -> False
        WrapNatural _ -> False
        -- any other foreign value counts as mutable
        _ -> True
      TextC _ -> False
      BytesC _ -> False
      UnboxedTypeTag _ -> False
      -- not values a program holds; counted as mutable to be safe
      BlackHole -> True
      Affine {} -> True

-- | The builtins that operate on mutable state, which known code may not
-- use: its result could change between now and run time. The builtins
-- that do IO are in the sandbox's list instead ('knownRunnable').
--
-- This library can't see the types of the builtins, which say which ones
-- these are, so the list is by name; a test compares it with the types
-- (Unison.Test.Runtime.Specialize.refusedTest) and fails when a builtin
-- with an ability in its type is in neither list.
stateBuiltin :: Reference -> Bool
stateBuiltin = \case
  Builtin t -> any (`DTx.isPrefixOf` t) statePrefixes
  Derived {} -> False
  where
    statePrefixes =
      [ "Ref.",
        "Scope.",
        "MutableArray.",
        "MutableByteArray.",
        "MutablePrimitiveArray.",
        -- runs a sink's writes into mutable arrays
        "Loop.Sink.run",
        "ImmutableArray.copyTo!",
        "ImmutableByteArray.copyTo!",
        "FFI.",
        "TVar.",
        "MVar.",
        "Promise.",
        "IO.ref",
        "STM."
      ]

-- | The code a value refers to: the combinators of its closures and
-- continuations, through data, lists, immutable arrays and maps (which
-- pure code can read). Other foreign values (refs, mutable arrays) are
-- leaves: reading them takes an operation 'stateBuiltin' rules out.
valueCodeRefs :: Val -> S.Set Reference
valueCodeRefs = \case
  BoxedVal c -> go c
  UnboxedVal {} -> mempty
  where
    go = \case
      PAp (CIx r _ _) _ (_, bseg) -> S.insert r (foldMap go bseg)
      DataC _ vs -> foldMap valueCodeRefs vs
      RecordC _ vs -> foldMap valueCodeRefs vs
      Captured k _ (_, bseg) -> contTermRefs S.singleton k <> foldMap go bseg
      ListC vs -> foldMap valueCodeRefs vs
      Foreign (WrapArray a) -> foldMap valueCodeRefs a
      Foreign (WrapMap m) -> foldMap (\(x, y) -> valueCodeRefs x <> valueCodeRefs y) (M.toList m)
      Foreign _ -> mempty
      TextC _ -> mempty
      BytesC _ -> mempty
      BlackHole -> mempty
      UnboxedTypeTag _ -> mempty
      Affine {} -> mempty

-- | Whether a deoptimization table of rewritten code that cannot be built
-- stops the load ('cacheAdd0') instead of loading the batch unoptimized
-- with a warning: set @UNISON_STRICT_DEOPT@ (to anything), as the test
-- runners do, so that such a bug fails a test instead of passing slowly.
strictDeopt :: Bool
strictDeopt = unsafePerformIO (maybe False (not . null) <$> lookupEnv "UNISON_STRICT_DEOPT")
{-# NOINLINE strictDeopt #-}

-- | @UNISON_SPECIALIZE_DEBUG@: say on stderr what each specialization
-- made, or why it gave up.
specializeDebug :: Bool
specializeDebug = unsafePerformIO (maybe False (not . null) <$> lookupEnv "UNISON_SPECIALIZE_DEBUG")
{-# NOINLINE specializeDebug #-}

-- | @UNISON_SPECIALIZE_BRIDGE=off@: a call of an unknown function under a
-- fused handler keeps the handler, to compare.
specializeBridge :: Bool
specializeBridge = unsafePerformIO ((/= Just "off") <$> lookupEnv "UNISON_SPECIALIZE_BRIDGE")
{-# NOINLINE specializeBridge #-}

-- | @UNISON_SPECIALIZE_JOIN=off@: no join points, the code after an
-- unknown match under a fused handler copied into each arm, to compare.
specializeJoin :: Bool
specializeJoin = unsafePerformIO ((/= Just "off") <$> lookupEnv "UNISON_SPECIALIZE_JOIN")
{-# NOINLINE specializeJoin #-}

-- | For @UNISON_SPECIALIZE_DEBUG@: known code run, of those the runs cut
-- off by the time limit and the ones that failed or ran out of fuel, and
-- known terms loaded as code to run them.
knownCounts :: IORef (Int, Int, Int, Int)
knownCounts = unsafePerformIO (newIORef (0, 0, 0, 0))
{-# NOINLINE knownCounts #-}

freshSpecializations :: IORef Word64
freshSpecializations = unsafePerformIO (newIORef 0)
{-# NOINLINE freshSpecializations #-}

-- | What @runtime.ir@ shows for a value: for a closure, the code the
-- runtime runs for it, which is its group's ANF after the replacements,
-- the optimizations and the emitter's rewrites ('loadBatch',
-- 'rewrittenLambdas', as `ir.optimized` in ucm shows it, without names),
-- and the values it has captured; for anything else, its reflection.
runtimeIR :: CCache p -> Val -> IO Util.Text.Text
runtimeIR cc val = fmap (Util.Text.pack . ($ "")) $ case val of
  BoxedVal (PAp (CIx r _ i) _ args) -> do
    groups <- readTVarIO (intermed cc)
    opts <- readTVarIO (optInfos cc)
    specs <- readTVarIO (specializations cc)
    captured <- traverse reflectOrSay (segToList args)
    let comment = foldr (\l rest -> showString "-- " . showString l . showString "\n" . rest) id . lines
        origin = case M.lookup r specs of
          Just (CIx o _ oi, _, _)
            | Nothing <- irValue (irPrinter cc) specs val ->
                showString "-- specialization of " . shows o . showString " " . shows oi . showString "\n"
          _ -> id
        closure = case irValue (irPrinter cc) specs val of
          Just s -> comment s
          Nothing ->
            showString "-- closure of "
              . shows r
              . showString " "
              . shows i
              . showString ", captured:\n"
              . foldr (\v rest -> showString "--   " . showString v . showString "\n" . rest) id captured
    pure . (origin .) . (closure .) $ case M.lookup r groups of
      Nothing -> showString "-- no intermediate code (a builtin)\n"
      Just g ->
        let (arities, inls) = opts
            LoadedBatch opt _ b = loadBatch (M.delete r arities, M.delete r inls) groups (M.singleton r g)
         in case M.findWithDefault g r opt of
              og@(ANF.Rec ogrp _) ->
                -- the optimized group's local functions: optimization adds
                -- some (an affine handler's matcher)
                showString (irCombs (irPrinter cc) specs r (fst <$> ogrp) (rewrittenLambdas b r og))
  _ -> do
    specs <- readTVarIO (specializations cc)
    case irValue (irPrinter cc) specs val of
      Just s -> pure $ showString s . showString "\n"
      Nothing -> do
        v <- reflectOrSay val
        pure $ showString v . showString "\n"
  where
    -- a value that can't be reflected (a mutable reference, say) is named,
    -- not shown
    reflectOrSay v =
      UnliftIO.tryAny (reflectValue cc v >>= \rv -> let s = show (dereference rv) in s <$ evaluate (length s)) <&> \case
        Right s -> s
        Left _ -> "<a value that can't be reflected>"

reflectValue :: CCache p -> Val -> IO (Referenced ANF.Value)
reflectValue = reflectValueWith False

-- | Reflection, with each foreign value that can't be serialized (a mutable
-- reference, a handle) written as one placeholder when the flag is set,
-- rather than failing: for the reference of a specialization, whose code
-- doesn't depend on such values ('closureKey').
reflectValueWith :: Bool -> CCache p -> Val -> IO (Referenced ANF.Value)
reflectValueWith placeholders env val = do
  cmbs <- readTVarIO (combs env)
  tyr <- TN.typeReferences
  tmr <- readTVarIO (combRefs env)
  -- a continuation loaded from another process resumes in a group's
  -- unoptimized copy (reifyValue's goPushIx), whose number is not a
  -- combinator reference of its own, so a frame naming one reflects as
  -- the group's reference (found 2026-11-01: random-deserial, which
  -- loads and serializes every stored continuation, could not name them)
  bns <- readTVarIO (baseNums env)
  let tmr' = tmr <> EC.mapFromList [(nb, r) | (n, nb) <- EC.mapToList bns, Just r <- [EC.lookup n tmr]]
  reflectValue0 placeholders cmbs bns tyr tmr' val
    `catch` \(ReflectExn problem) -> do
      specs <- readTVarIO (specializations env)
      die [] $ err problem (rendered specs)
  where
    err s v =
      "reflectValue: cannot prepare value for serialization: "
        ++ s
        ++ "\n\nSerialized value:\n\n"
        ++ v

    rendered specs = case tracer env specs False val of
      NoTrace -> show val
      MsgTrace _ _ pre -> pre
      SimpleTrace ugl -> ugl

reflExn :: String -> Reflect a
reflExn msg = lift . throwIO $ ReflectExn msg

-- Converts the numbered reference map to a renumbering operation for
-- reflection.
resolveTy :: EnumMap Word64 Reference -> Word64 -> Reflect RefNum
resolveTy rty w =
  StateT \st@(RS seenty seentm cst) ->
    case HM.lookup w seenty of
      Just r -> pure (r, st)
      -- if we haven't seen the number before, we need to consult the
      -- reference map and canonicalizers.
      Nothing
        | Just r <- EC.lookup w rty -> do
            (rn, cst) <- runStateT (resolveRef True r) cst
            seenty <- pure $ HM.insert w rn seenty
            st <- pure $ RS seenty seentm cst
            pure (rn, st)
        | otherwise -> throwIO $ ReflectExn "unknown type reference"

-- Converts the numbered refence map to a renumbering operation for
-- reflection, with function unreplacements considered.
resolveTm :: EnumMap Word64 Reference -> Word64 -> Reflect RefNum
resolveTm rtm w =
  StateT \st@(RS seenty seentm cst) ->
    case HM.lookup w seentm of
      Just r -> pure (r, st)
      -- if we haven't seen the number before, we need to consult the
      -- reference map and canonicalizers.
      Nothing
        | Just r <- EC.lookup w rtm,
          r <- M.findWithDefault r r functionUnreplacements -> do
            (rn, cst) <- runStateT (resolveRef False r) cst
            seentm <- pure $ HM.insert w rn seentm
            st <- pure $ RS seenty seentm cst
            pure (rn, st)
        | otherwise -> throwIO $ ReflectExn "unknown term reference"

-- | A map deserialized from the interchange form, in the form the
-- program's own maps have: the Haskell 'WrapMap' when base's @Map@ type is
-- replaced, the Unison tree otherwise (see `mapReplaced`).
mapVal :: M.Map Val Val -> Val
mapVal m
  | mapReplaced = encodeVal m
  | otherwise = boxedVal (inflateMap m)

-- | The key/value pairs of base's @Map@ tree in key order, when the type
-- isn't replaced and the tree has the shape `inflateMap` builds; the tree
-- is serialized as the interchange `Map` node, as the Haskell map is, so
-- that the bytes (and the typed hash) don't depend on the setting or on
-- the tree's shape.
nativeMapPairs :: Closure -> Maybe [(Val, Val)]
nativeMapPairs = go []
  where
    go acc (Enum t) | t == TT.mapTipTag = Just acc
    go acc (Data5 t _sz k v (BoxedVal l) (BoxedVal r))
      | t == TT.mapBinTag = go acc r >>= \acc' -> go ((k, v) : acc') l
    go _ _ = Nothing

-- Reflects a runtime value into an interchange value, given a mapping
-- from numberings to references.
--
-- Note
-- ----
--
-- There is some difficulty with reflecting a value that has already
-- had its references resolved. It is possible to reflect a value that
-- contains a reflected value, and the latter _might_ not have been
-- produced with the same in-memory references as the numbering. This
-- would be the case if the value has been produced by
-- deserialization.
--
-- So, there is an extra canonicalization step that takes place to
-- choose unique `Reference` values over the entire value. Cost for
-- numberings is avoided because we locally remember (in a hash map)
-- the canonical value the first time we see each number. Making the
-- value overall canonical might require some substitution in the
-- embedded values (or code), which could be costly. To avoid that
-- cost, avoid having lots of nested reflected values.
reflectValue0 ::
  Bool ->
  EnumMap Word64 MCombs ->
  EnumMap Word64 Word64 ->
  EnumMap Word64 Reference ->
  EnumMap Word64 Reference ->
  Val ->
  IO (Referenced ANF.Value)
reflectValue0 placeholders cmbs bns rty rtm = goV0
  where
    goIx (CIx _ top i) = flip ANF.GR i <$> resolveTm rtm top
    layout = frameLayout cmbs

    finish (val, RS _ _ (CST _ _ _ tys tms)) =
      WithRefs (toList tys) (toList tms) val

    goV0 :: Val -> IO (Referenced ANF.Value)
    goV0 v = finish <$> runStateT (goV v) emptyRS

    goVs :: Seg -> Reflect [ANF.Value RefNum]
    goVs sg = traverseAccumSegToList goV sg

    goV :: Val -> Reflect (ANF.Value RefNum)
    goV = \case
      -- For back-compatibility we reflect all Unboxed values into boxed literals, we could change this in the future,
      -- but there's not much of a big reason to.

      NatVal n -> pure . ANF.BLit $ ANF.Pos n
      IntVal n
        | n >= 0 -> pure . ANF.BLit $ ANF.Pos (fromIntegral n)
        | otherwise -> pure . ANF.BLit $ ANF.Neg (fromIntegral (abs n))
      DoubleVal f -> pure . ANF.BLit $ ANF.Float f
      CharVal c -> pure . ANF.BLit $ ANF.Char c
      Val _ clos ->
        case clos of
          PAp cix _rComb args ->
            ANF.Partial <$> goIx cix <*> goVs args
          Enum t
            | not mapReplaced, t == TT.mapTipTag -> pure $ ANF.BLit (ANF.Map [])
          DataC t vs
            | not mapReplaced,
              t == TT.mapBinTag,
              Just kvs <- nativeMapPairs clos ->
                ANF.BLit . ANF.Map <$> traverse (\(k, v) -> (,) <$> goV k <*> goV v) kvs
            | otherwise -> do
                r <- resolveTy rty $ TT.typeTag t
                ANF.Data r (maskTags t) <$> traverse goV vs
          RecordC shape vals ->
            -- The shape carries the field names, in the same ascending order
            -- as the slots, which is also the order `reifyValue` expects.
            ANF.Record (ANF.RecordSchema (S.fromList (V.toList (shapeFields shape))))
              <$> traverse goV (V.toList vals)
          -- one value per variable: the wide variables' field slots are
          -- dropped before anything looks at them (they hold whatever was
          -- there), which is what a process without wide frames writes
          Captured k a segs -> do
            slots <- traverseAccumSegToList pure segs
            for_ (badFrame k) reflExn
            -- one value per variable ('narrowCont'), then every frame of
            -- a section the explosion rewrote as the unoptimized code's
            -- frames ('deoptCont'): what any process can resume
            -- a frame's dead slots are written out as unit: an exit from
            -- native code writes back only the slots the resumed code reads
            -- (JIT/design.md, "Only the live slots are written"), so a dead
            -- slot holds whatever an earlier frame left there, the stack's
            -- initial black hole, a foreign value, a handler's record, none
            -- of which serialize (found 2026-11-01: a continuation captured
            -- after native code had exited could not be serialized)
            -- the frames a table rebuilt go through the unoptimized code's
            -- liveness too (the group's unoptimized copy, 'baseNums', has
            -- every base section): a slot the table packs that the
            -- unoptimized code never reads is written as unit, which is
            -- what a process that loaded the continuation writes for it,
            -- so a round trip is stable (random-deserial.md compares the
            -- hashes; found 2026-11-03 on serial-test-06, whose capture
            -- frame holds a pair the rewrite had taken apart)
            let narrowed = narrowCont layout boxVal k a (deadToUnit cmbs k a slots)
                (slots', frames) = deoptCont layout k a narrowed
                baseIx (CIx r g i) = CIx r (fromMaybe g (EC.lookup g bns)) i
                described = [case fr of ContPush f n cix -> (f, n, Just (baseIx cix)); ContMark n _ _ -> (0, n, Nothing) | fr <- frames]
                slots'' = deadToUnitFrames cmbs True described a slots'
            ANF.Cont <$> traverse goV slots'' <*> goFrames (reverse frames)
          TextC t -> pure (ANF.BLit (ANF.Text t))
          ListC s -> ANF.BLit . ANF.List . Seq.fromList <$> traverse goV (toList s)
          BytesC b -> pure (ANF.BLit (ANF.Bytes b))
          Foreign f -> ANF.BLit <$> goF f
          BlackHole -> reflExn "black hole"
          UnboxedTypeTag {} ->
            reflExn "unknown unboxed value"
          Affine {} -> reflExn "affine info"

    badFrame = \case
      CB _ -> Just "callback continuation"
      Local {} -> Just "captured Local frame"
      AMark {} -> Just "captured AMark frame"
      Keep {} -> Just "captured Keep frame"
      KE -> Nothing
      Mark _ _ _ k -> badFrame k
      Push _ _ _ _ _ _ k -> badFrame k

    -- the frames outermost first, the order a K lists them
    goFrames [] = pure ANF.KE
    goFrames (ContMark a ps de : fs) = do
      ps <- traverse (resolveTy rty) (EC.setToList ps)
      de <- traverse (\(k, v) -> (,) <$> resolveTy rty k <*> goV v) (mapToList de)
      ANF.Mark (fromIntegral a) ps de <$> goFrames fs
    goFrames (ContPush f a cix : fs) =
      ANF.Push (fromIntegral f) (fromIntegral a) <$> goIx cix <*> goFrames fs

    goF = \case
      WrapReferent l -> ANF.TmLink <$> canonicalizeReferent l
      WrapReference l -> ANF.TyLink <$> canonicalizeReference True l
      WrapValue v -> ANF.Quote <$> canonicalizeReferenced v
      WrapCode g -> ANF.Code <$> canonicalizeReferenced g
      WrapByteArray a -> pure (ANF.BArr a)
      WrapPrimArray a -> ANF.PArr <$> UnliftIO.liftIO (NumArr.stored a)
      WrapArray a -> ANF.Arr <$> traverse goV a
      WrapMap m ->
        ANF.Map
          <$> traverse (\(k, v) -> (,) <$> goV k <*> goV v) (M.toList m)
      WrapInteger i -> pure (ANF.BigInt i)
      WrapNatural n -> pure (ANF.BigNat n)
      _
        | placeholders -> pure (ANF.Text (Util.Text.pack "\0unison specialize: a value that can't be serialized\0"))
        | otherwise -> reflExn "foreign value"

data ReflectExn = ReflectExn String deriving (Show)

instance Exception ReflectExn

ixArr :: String -> Array a -> RefNum -> IO a
ixArr pfx arr (RefNum i)
  | 0 <= i, i < sizeofArray arr = indexArrayM arr i
  | otherwise = die [] . (pfx ++) $ " index out of bounds: " ++ show i
{-# INLINE ixArr #-}

reifyValue ::
  CCache p -> Referenced ANF.Value -> IO (Either [Reference] Val)
reifyValue cc val = do
  (tyLinks, tmLinks) <- case val of
    Plain v -> pure $ collectValueLinks v
    WithRefs tys tms v -> do
      let tya = arrayFromList tys
          tma = arrayFromList tms
          (tyns, tmns) = collectValueLinks v
          travSet f = fmap S.fromList . traverse f . S.toList
      (,)
        <$> travSet (ixArr "reifyValue: type" tya) tyns
        <*> travSet (ixArr "reifyValue: term" tma) tmns
  -- the types the value links are numbered whether or not its terms are
  -- all loaded: a number is just a number
  newTy <- TN.typeNumbers tyLinks
  erc <-
    atomically $ do
      combs <- readTVar (combs cc)
      rtm <- readTVar (refTm cc)
      recRefLookup <- readTVar (recordRefs cc)
      rfms <- readTVar (recordFieldMappings cc)
      bns <- readTVar (baseNums cc)
      case S.toList $ S.filter (`M.notMember` rtm) tmLinks of
        [] -> pure . Right $ (combs, newTy, rtm, recRefLookup, rfms, bns)
        l -> pure (Left l)
  case erc of
    Left l -> pure (Left l)
    Right rfs -> Right <$> reifyValue1 rfs val

reifyValue1 ::
  (EnumMap Word64 MCombs, M.Map Reference Word64, M.Map Reference Word64, BM.BiMap ANF.RecordSchema ANF.RecordRef, RecordFieldMappings, EnumMap Word64 Word64) ->
  Referenced ANF.Value ->
  IO Val
reifyValue1 tup (Plain v) = reifyValue0 tup v
reifyValue1 (combs, rty0, rtm0, rrLookup, rfms, bns) (WithRefs tys tms v) = do
  let rty = HM.fromList . mapMaybe procTypeRefs $ zip [0 ..] tys
      rtm = HM.fromList . mapMaybe procTermRefs $ zip [0 ..] tms
  reifyValue0Canon combs tys tms rty rtm rrLookup rfms bns v
  where
    procTypeRefs (i, r) = (RefNum i,) <$> M.lookup r rty0
    procTermRefs (i, r) =
      (RefNum i,)
        <$> M.lookup (M.findWithDefault r r functionReplacements) rtm0

reifyValue0Canon ::
  EnumMap Word64 MCombs ->
  [Reference] ->
  [Reference] ->
  HM.HashMap RefNum Word64 ->
  HM.HashMap RefNum Word64 ->
  BM.BiMap ANF.RecordSchema ANF.RecordRef ->
  RecordFieldMappings ->
  EnumMap Word64 Word64 ->
  ANF.Value RefNum ->
  IO Val
reifyValue0Canon combs tys tms rty rtm rrLookup rfms bns = goV
  where
    err s = "reifyValue: cannot restore value: " ++ s

    !tya = arrayFromList tys
    !tma = arrayFromList tms

    ixTy (RefNum i)
      | 0 <= i, i < sizeofArray tya = pure $ indexArray tya i
      | otherwise = die [] . err $ "type ref index out of bounds: " ++ show i

    ixTm (RefNum i)
      | 0 <= i, i < sizeofArray tma = pure $ indexArray tma i
      | otherwise = die [] . err $ "term ref index out of bounds: " ++ show i

    numToRef :: Bool -> RefNum -> IO Reference
    numToRef True = ixTy
    numToRef False = ixTm

    refTy r = case HM.lookup r rty of
      Just w -> pure w
      _ -> die [] . err $ "unknown type reference: " ++ show r

    refTm r = case HM.lookup r rtm of
      Just w -> pure w
      _ -> die [] . err $ "unknown term reference: " ++ show r

    goIx :: ANF.GroupRef RefNum -> IO (CombIx, MComb)
    goIx (ANF.GR rn i) = do
      n <- refTm rn
      rf <- ixTm rn
      let cix = (CIx rf n i)
      pure (cix, rCombSection combs cix)

    -- a continuation's frame is the unoptimized code's (deoptCont), so it
    -- resumes in the group's unoptimized copy where there is one
    goPushIx :: ANF.GroupRef RefNum -> IO (CombIx, MComb)
    goPushIx (ANF.GR rn i) = do
      n <- refTm rn
      rf <- ixTm rn
      let cix = (CIx rf (fromMaybe n (EC.lookup n bns)) i)
      pure (cix, rCombSection combs cix)

    goVs :: [ANF.Value RefNum] -> IO Seg
    goVs vs = traverseListToSeg goV vs

    goVArr :: Array (ANF.Value RefNum) -> IO (Array Val)
    goVArr vs = traverseArrayIO goV vs

    goVSeq :: Seq (ANF.Value RefNum) -> IO USeq
    goVSeq vs = Sq.fromList <$> traverse goV (toList vs)

    goV :: ANF.Value RefNum -> IO Val
    goV (ANF.Partial gr vs) =
      goIx gr >>= \case
        -- A partial application holds at most as many arguments as its
        -- function takes: 'apply' enters one holding exactly that many (a
        -- delayed computation named with its unit, or a handled block with
        -- its handler, is one) and closes over fewer, and never builds one
        -- holding more, which it has no case for. (Until 2026-11-01 this
        -- refused the equal case too, so a continuation captured under a
        -- handler installed inside the computation did not load back.)
        (cix, RComb (Comb rcomb@(LamI arity _ _ _) _))
          | length vs <= arity -> boxedVal . PAp cix rcomb <$> goVs vs
          | otherwise -> die [] . err $ "a partial application of " ++ show (length vs) ++ " arguments to a function of " ++ show arity ++ ": " ++ show cix
        (_, RComb (CachedVal _ val))
          | [] <- vs -> pure val
          | otherwise -> die [] . err $ msg
          where
            msg = "reifyValue0: non-trivial partial application to cached value"
    goV (ANF.Data rn t0 vs) = do
      t <- flip packTags (fromIntegral t0) . fromIntegral <$> refTy rn
      boxedVal . formDataReplaced t <$> goVs vs
    goV (ANF.Record rs vals) = do
      rref <- case BM.lookupL rs rrLookup of
        Just r -> pure r
        Nothing -> die [] . err $ "unknown record schema reference: " ++ show rs
      shape <- case recordShapeFrom rfms rref rs of
        Just shape -> pure shape
        Nothing -> die [] . err $ "record schema with un-interned fields: " ++ show rs
      -- `putValue` writes the values in ascending field-name order, which is
      -- the shape's slot order, so no reordering is needed. There has to be
      -- one per field: a record's values are read by slot, with the slot
      -- taken from the shape and no bound taken from the array (native
      -- code's record read), so a short array would be read past its end.
      when (length vals /= V.length (shapeFields shape)) $
        die [] . err $
          "a record of " ++ show (length vals) ++ " values for a schema of " ++ show (V.length (shapeFields shape)) ++ " fields"
      vals' <- goVs vals
      pure . boxedVal . RecordG shape $ recordVals vals'
    goV (ANF.Cont vs k) = do
      k' <- goK k
      vs' <- goVs (widenCont (frameLayout combs) k' vs)
      pure . boxedVal $ cv k' vs'
      where
        -- the pending arguments: the slots beyond what the frames hold
        -- (a segment is a pair of arrays, so 'length' of one is 1, which
        -- until 2026-11-01 gave every loaded continuation 1 - ksz pending
        -- arguments: right only when its frames held a single slot)
        cv k s = Captured k a s
          where
            ksz = frameDataSize k
            a = scount s - ksz
    goV (ANF.BLit l) = goL l

    goK ANF.KE = pure KE
    goK (ANF.Mark a ps de k) =
      mrk
        <$> traverse refTy ps
        <*> traverse (\(k, v) -> (,) <$> refTy k <*> (goV v)) de
        <*> goK k
      where
        mrk ps de k =
          Mark (fromIntegral a) (setFromList ps) (mapFromList de) k
    goK (ANF.Push f a gr k) =
      goPushIx gr >>= \case
        (cix, RComb (Comb (LamI _ fr sect cell) lay)) ->
          Push
            (fromIntegral f + layoutPadding (fromIntegral f) lay)
            (fromIntegral a)
            cix
            fr
            sect
            cell
            <$> goK k
        (CIx r _ _, _) ->
          die [] . err $
            "tried to reify a continuation with a cached value resumption"
              ++ show r

    goL :: ANF.BLit RefNum -> IO Val
    goL (ANF.Text t) = pure $ encodeVal t
    goL (ANF.List l) = encodeVal <$> goVSeq l
    goL (ANF.TmLink r) = encodeVal <$> traverseRefs numToRef r
    goL (ANF.TyLink r) = encodeVal <$> ixTy r
    goL (ANF.Bytes b) = pure $ encodeVal b
    goL (ANF.Quote v) = pure $ encodeVal (WithRefs tys tms v)
    goL (ANF.Code g) = pure $ encodeVal (WithRefs tys tms g)
    goL (ANF.BArr a) = pure $ encodeVal a
    goL (ANF.PArr a) = encodeVal <$> NumArr.fromStored a
    goL (ANF.Char c) = pure $ CharVal c
    goL (ANF.Pos w) =
      -- TODO: Should this be a Nat or an Int?
      pure $ NatVal w
    goL (ANF.Neg w) = pure $ IntVal (negate (fromIntegral w :: Int))
    goL (ANF.Float d) = pure $ DoubleVal d
    goL (ANF.Arr a) = encodeVal <$> goVArr a
    goL (ANF.Map l) = mapVal . M.fromList <$> traverse goP l
      where
        goP (x, y) = (,) <$> goV x <*> goV y
    goL (ANF.BigInt i) = pure $ encodeVal i
    goL (ANF.BigNat n) = pure $ encodeVal n

reifyValue0 ::
  (EnumMap Word64 MCombs, M.Map Reference Word64, M.Map Reference Word64, BM.BiMap ANF.RecordSchema ANF.RecordRef, RecordFieldMappings, EnumMap Word64 Word64) ->
  ANF.Value Reference ->
  IO Val
reifyValue0 (combs, rty, rtm, rrLookup, rfms, bns) = goV
  where
    err s = "reifyValue: cannot restore value: " ++ s
    refTy r
      | Just w <- M.lookup r rty = pure w
      | otherwise = die [] . err $ "unknown type reference: " ++ show r
    refTm r
      | Just w <- M.lookup r rtm = pure w
      | otherwise = die [] . err $ "unknown term reference: " ++ show r
    goIx :: ANF.GroupRef Reference -> IO (CombIx, MComb)
    goIx (ANF.GR r0 i) =
      refTm r <&> \n ->
        let cix = (CIx r n i)
         in (cix, rCombSection combs cix)
      where
        r = M.findWithDefault r0 r0 functionReplacements

    goPushIx :: ANF.GroupRef Reference -> IO (CombIx, MComb)
    goPushIx (ANF.GR r0 i) =
      refTm r <&> \n ->
        let cix = (CIx r (fromMaybe n (EC.lookup n bns)) i)
         in (cix, rCombSection combs cix)
      where
        r = M.findWithDefault r0 r0 functionReplacements

    goVs :: [ANF.Value Reference] -> IO Seg
    goVs vs = traverseListToSeg goV vs

    goVArr :: Array (ANF.Value Reference) -> IO (Array Val)
    goVArr vs = traverseArrayIO goV vs

    goV :: ANF.Value Reference -> IO Val
    goV (ANF.Partial gr vs) =
      goIx gr >>= \case
        -- A partial application holds at most as many arguments as its
        -- function takes: 'apply' enters one holding exactly that many (a
        -- delayed computation named with its unit, or a handled block with
        -- its handler, is one) and closes over fewer, and never builds one
        -- holding more, which it has no case for. (Until 2026-11-01 this
        -- refused the equal case too, so a continuation captured under a
        -- handler installed inside the computation did not load back.)
        (cix, RComb (Comb rcomb@(LamI arity _ _ _) _))
          | length vs <= arity -> boxedVal . PAp cix rcomb <$> goVs vs
          | otherwise -> die [] . err $ "a partial application of " ++ show (length vs) ++ " arguments to a function of " ++ show arity ++ ": " ++ show cix
        (_, RComb (CachedVal _ val))
          | [] <- vs -> pure val
          | otherwise -> die [] . err $ msg
          where
            msg = "reifyValue0: non-trivial partial application to cached value"
    goV (ANF.Data r t0 vs) = do
      t <- flip packTags (fromIntegral t0) . fromIntegral <$> refTy r
      boxedVal . formDataReplaced t <$> goVs vs
    goV (ANF.Record rs vals) = do
      rref <- case BM.lookupL rs rrLookup of
        Just r -> pure r
        Nothing -> die [] . err $ "unknown record schema reference: " ++ show rs
      shape <- case recordShapeFrom rfms rref rs of
        Just shape -> pure shape
        Nothing -> die [] . err $ "record schema with un-interned fields: " ++ show rs
      -- `putValue` writes the values in ascending field-name order, which is
      -- the shape's slot order, so no reordering is needed. There has to be
      -- one per field: a record's values are read by slot, with the slot
      -- taken from the shape and no bound taken from the array (native
      -- code's record read), so a short array would be read past its end.
      when (length vals /= V.length (shapeFields shape)) $
        die [] . err $
          "a record of " ++ show (length vals) ++ " values for a schema of " ++ show (V.length (shapeFields shape)) ++ " fields"
      vals' <- goVs vals
      pure . boxedVal . RecordG shape $ recordVals vals'
    goV (ANF.Cont vs k) = do
      k' <- goK k
      vs' <- goVs (widenCont (frameLayout combs) k' vs)
      pure . boxedVal $ cv k' vs'
      where
        -- the pending arguments: the slots beyond what the frames hold
        -- (a segment is a pair of arrays, so 'length' of one is 1, which
        -- until 2026-11-01 gave every loaded continuation 1 - ksz pending
        -- arguments: right only when its frames held a single slot)
        cv k s = Captured k a s
          where
            ksz = frameDataSize k
            a = scount s - ksz
    goV (ANF.BLit l) = goL l

    goK ANF.KE = pure KE
    goK (ANF.Mark a ps de k) =
      mrk
        <$> traverse refTy ps
        <*> traverse (\(k, v) -> (,) <$> refTy k <*> (goV v)) de
        <*> goK k
      where
        mrk ps de k =
          Mark (fromIntegral a) (setFromList ps) (mapFromList de) k
    goK (ANF.Push f a gr k) =
      goPushIx gr >>= \case
        (cix, RComb (Comb (LamI _ fr sect cell) lay)) ->
          Push
            (fromIntegral f + layoutPadding (fromIntegral f) lay)
            (fromIntegral a)
            cix
            fr
            sect
            cell
            <$> goK k
        (CIx r _ _, _) ->
          die [] . err $
            "tried to reify a continuation with a cached value resumption"
              ++ show r

    goL :: ANF.BLit Reference -> IO Val
    goL (ANF.Text t) = pure $ encodeVal t
    goL (ANF.List l) = boxedVal . ListC . Sq.fromList <$> traverse goV (toList l)
    goL (ANF.TmLink r) = pure $ encodeVal r
    goL (ANF.TyLink r) = pure $ encodeVal r
    goL (ANF.Bytes b) = pure $ encodeVal b
    goL (ANF.Quote v) = pure $ encodeVal (Plain v)
    goL (ANF.Code g) = pure $ encodeVal (Plain g)
    goL (ANF.BArr a) = pure $ encodeVal a
    goL (ANF.PArr a) = encodeVal <$> NumArr.fromStored a
    goL (ANF.Char c) = pure $ CharVal c
    goL (ANF.Pos w) =
      -- TODO: Should this be a Nat or an Int?
      pure $ NatVal w
    goL (ANF.Neg w) = pure $ IntVal (negate (fromIntegral w :: Int))
    goL (ANF.Float d) = pure $ DoubleVal d
    goL (ANF.Arr a) = encodeVal <$> goVArr a
    goL (ANF.Map l) = mapVal . M.fromList <$> traverse goP l
      where
        goP (x, y) = (,) <$> goV x <*> goV y
    goL (ANF.BigInt i) = pure $ encodeVal i
    goL (ANF.BigNat n) = pure $ encodeVal n

-- | The boxed form of a wide variable's value slot, given its field
-- slots: the heap object of an unboxed constructor, or the value itself.
boxVal :: Val -> [Val] -> Val
boxVal v fields = case v of
  Val t (UnboxedTypeTag (WitnessTag n)) ->
    let pt = PackedTag (fromIntegral t)
     in BoxedVal (DataC pt (take n fields))
  _ -> v

-- | The boxed form of the wide variable whose value slot is slot i
-- ('boxVal' on the stack).
boxSlot :: Stack -> Int -> IO Val
boxSlot stk i =
  peekOff stk i >>= \case
    Val t (UnboxedTypeTag (WitnessTag n)) -> do
      let pt = PackedTag (fromIntegral t)
      BoxedVal <$> buildDataAt stk pt n (i + 1 +)
    v -> pure v

-- | The frame layout of a let body's combinator: the value slot of each
-- wide variable of the frame, counting from the top ('wideSlots' in
-- MCode.hs); empty for anything else.
frameLayout :: EnumMap Word64 MCombs -> CombIx -> FrameLayout
frameLayout cmbs (CIx _ n i)
  | Just group <- EC.lookup n cmbs,
    Just (Comb _ lay) <- EC.lookup i group =
      lay
  | otherwise = emptyLayout

-- | The frames of a captured continuation, innermost first, each as its
-- frame size, its pending argument count and, for a let body, its
-- combinator. This is the order of their slots from the top of the
-- captured segment; a 'Captured' holds its frames outermost first (the
-- order 'splitCont' builds walking outward), so it is the reverse of the K.
contFrames :: K -> [(Int, Int, Maybe CombIx)]
contFrames = go []
  where
    go acc (Push f a cix _ _ _ k) = go ((f, a, Just cix) : acc) k
    go acc (Mark a _ _ k) = go ((0, a, Nothing) : acc) k
    go acc _ = acc

-- | The captured slots of a continuation, top first, with the field slots
-- of every wide variable dropped, so that there is one value per
-- variable: the layout a serialized continuation has, whether or not the
-- writer had wide frames. The slots are the pending arguments at the
-- capture, then each frame's slots and its own pending arguments,
-- innermost frame first.
narrowCont :: (CombIx -> FrameLayout) -> (a -> [a] -> a) -> K -> Int -> [a] -> [a]
narrowCont layout box k a0 vs0 = top ++ go (contFrames k) rest
  where
    (top, rest) = splitAt a0 vs0
    go [] vs = vs
    go ((f, a, mcix) : fs) vs =
      let (frame, vs') = splitAt f vs
          (args, vs'') = splitAt a vs'
       in dropFields (maybe [] (wideVars . layout) mcix) frame ++ args ++ go fs vs''
    dropFields = walk 0
      where
        walk _ [] xs = xs
        walk i ws@((w, width) : ws') xs
          | i < w, (pre, post) <- splitAt (w - i) xs = pre ++ walk w ws post
          | x : xs' <- xs = box x (take (width - 1) xs') : walk (w + width) ws' (drop (width - 1) xs')
          | otherwise = []

-- | The captured slots with every slot the resumed code never reads
-- replaced by unit ('Live.liveAt' on each let body section, which the
-- frame's Push holds: the body runs at its combinator's arity over the
-- yielded values, the frame and, inside a binding, the enclosing frames,
-- so frame slot @j@ from the top is offset @frameDepth - j@, with the
-- frame's base just below its @f@ slots). A section inside a binding
-- reads into the frames of its enclosing lets, the next 'enclosingLets'
-- Push frames outward, so each frame's live set is its own section's
-- joined with those of the sections nested in it. A frame whose
-- liveness cannot be told, or that a nested section with no liveness
-- reads into, keeps every slot. The slots are the wide ones, before
-- 'narrowCont'.
deadToUnit :: EnumMap Word64 MCombs -> K -> Int -> [Val] -> [Val]
deadToUnit cmbs k = deadToUnitFrames cmbs False (contFrames k)

-- | 'deadToUnit' over frames given as 'contFrames' gives them: the
-- frames a deoptimization table rebuilt ('deoptCont') go through it
-- with the unoptimized copy's sections, and narrowed (one slot per
-- variable, 'narrowCont'), so a slot's offset in the section's layout
-- is its narrow index plus the padding of the wide variables above it
-- ('layoutPadding'), and the frame's wide size the same for its count.
deadToUnitFrames :: EnumMap Word64 MCombs -> Bool -> [(Int, Int, Maybe CombIx)] -> Int -> [Val] -> [Val]
deadToUnitFrames cmbs narrow frames a0 vs0 = top ++ go [] frames rest
  where
    (top, rest) = splitAt a0 vs0
    -- the contributions of nested sections to the frames outward: each as
    -- (how many more Push frames it reaches, its live offsets)
    go _ [] vs = vs
    go nested ((f, a, mcix) : fs) vs =
      let (frame, vs') = splitAt f vs
          (args, vs'') = splitAt a vs'
          (frame', nested') = case mcix of
            Nothing -> (frame, nested)
            Just cix -> clean f cix frame nested
       in frame' ++ args ++ go nested' fs vs''
    clean f cix@(CIx _ n _) frame nested
      | RComb (Comb (LamI na _ sect _) lay) <- rCombSection cmbs cix =
          let depth = frameDepth lay
              wide j = if narrow then j + layoutPadding j lay else j
              own = Live.liveAt (arityOf n) (depth - wide f) na sect
              live = foldr (\(_, l) acc -> l <+> acc) own nested
              reaching = [(r - 1, l) | (r, l) <- nested, r > 1] ++ [(enclosingLets lay, own) | enclosingLets lay > 0]
              frame' = case live of
                Just l -> [if IS.member (depth - wide j) l then v else unitValue | (j, v) <- zip [0 ..] frame]
                Nothing -> frame
           in (frame', reaching)
      | otherwise = (frame, nested)
    arityOf n w = case EC.lookup n cmbs >>= EC.lookup w of
      Just (Comb (LamI a _ _ _) _) -> Just a
      _ -> Nothing
    a <+> b = IS.union <$> a <*> b

-- | A frame of a continuation as it is written out: a let's, with the
-- counts of its slots and its pending arguments and the section it
-- resumes, or a handler's.
data ContFrame = ContPush Int Int CombIx | ContMark Int (EnumSet Word64) DEnv

-- | A captured continuation's narrowed slots ('narrowCont') and frames,
-- innermost first, with every frame of a section the explosion rewrote
-- replaced by the frames the unoptimized code has there
-- ('Unison.Runtime.MCode.Deopt', JIT/design.md "Continuations across
-- processes"), so that the continuation resumes in the unoptimized code
-- wherever it is read: a slot is copied from the frame it names, or is
-- a product packed from such slots; the frame's pending arguments go
-- with the last frame it becomes.
deoptCont :: (CombIx -> FrameLayout) -> K -> Int -> [Val] -> ([Val], [ContFrame])
deoptCont layout k a0 vs0 = (top ++ concatMap fst out, concatMap snd out)
  where
    (top, rest) = splitAt a0 vs0
    frames = go [] k
    go acc (Push f a cix _ _ _ k') = go ((f - widePadding f (layout cix), a, Right cix) : acc) k'
    go acc (Mark a ps de k') = go ((0, a, Left (ps, de)) : acc) k'
    go acc _ = acc
    split [] _ = []
    split ((n, a, what) : fs) vs =
      let (frame, vs') = splitAt n vs
          (args, vs'') = splitAt a vs'
       in (frame, args, what) : split fs vs''
    described = split frames rest
    -- the Push frames, innermost first, which a slot is copied from
    pushes = [frame | (frame, _, Right _) <- described]
    numbered = snd (mapAccumL (\j e@(_, _, what) -> (either (const j) (const (j + 1)) what, (j, e))) (0 :: Int) described)
    out = map render numbered
    render (_, (_, args, Left (ps, de))) = (args, [ContMark (length args) ps de])
    render (j, (frame, args, Right cix@(CIx r g _))) = case baseFrames (layout cix) of
      Nothing -> (frame ++ args, [ContPush (length frame) (length args) cix])
      Just (Deopt bfs) ->
        let n = length bfs
            one (i, BaseFrame ix sl) =
              let slots = map (resolve j) sl
                  as = if i == n - 1 then args else []
               in (slots ++ as, ContPush (length slots) (length as) (CIx r g ix))
            rendered = map one (zip [0 ..] bfs)
         in (concatMap fst rendered, map snd rendered)
    resolve j = \case
      Copy d i
        | Just fr <- index pushes (j + d), Just v <- index fr i -> v
        | otherwise -> error $ "deoptCont: no slot " ++ show i ++ " in frame " ++ show (j + d)
      PackSlot t sl -> BoxedVal (packData t (map (resolve j) sl))
      RecSlot shape sl -> BoxedVal (RecordG shape (recordVals (segFromList (map (resolve j) sl))))
      SetSlot field b x -> case resolve j b of
        BoxedVal (RecordG shape vals) -> BoxedVal (RecordG shape (vals V.// [(shapeSlot shape field, resolve j x)]))
        _ -> error "deoptCont: a field set on a slot that holds no record"
      Dead -> unitValue
    index xs i = listToMaybe (drop i xs)
    packData t = \case
      [] -> Enum t
      [v] -> Data1 t v
      [v, w] -> Data2 t v w
      vs -> DataG t (segFromList vs)

-- | The inverse of 'narrowCont' for this process's frames: each wide
-- variable's value is followed by copies of itself in its field slots,
-- which are never read but have to hold a value. The frame sizes in the
-- continuation are already in slots.
widenCont :: (CombIx -> FrameLayout) -> K -> [a] -> [a]
widenCont layout k vs0 = top ++ go frames rest
  where
    frames = contFrames k
    (top, rest) = splitAt (length vs0 - sum [varsOf f mcix + a | (f, a, mcix) <- frames]) vs0
    varsOf f mcix = f - maybe 0 (widePadding f . layout) mcix
    go [] vs = vs
    go ((f, a, mcix) : fs) vs =
      let lay = maybe [] (wideVars . layout) mcix
          (frame, vs') = splitAt (varsOf f mcix) vs
          (args, vs'') = splitAt a vs'
       in addFields lay frame ++ args ++ go fs vs''
    addFields = walk 0
      where
        walk _ _ [] = []
        walk _ [] xs = xs
        walk i ws@((w, width) : ws') (x : xs)
          | i < w = x : walk (i + 1) ws xs
          | otherwise = replicate width x ++ walk (w + width) ws' xs

#ifdef OPT_CHECK
-- Assert that we don't allocate any 'Stack' objects in 'eval', since we expect GHC to always
-- trigger the worker/wrapper optimization and unbox it fully, and if it fails to do so, we want to
-- know about it.
--
-- Note: this must remain in this module, it can't be moved to a testing module, this is a requirement of the inspection
-- testing library.
--
-- Note: We _must_ check 'eval0' instead of 'eval' here because if you simply check 'eval', you'll be
-- testing the 'wrapper' part of the worker/wrapper, which will always mention the 'Stack' object as part of its
-- unwrapping, and since there's  no way to refer to the generated wrapper directly, we instead refer to 'eval0'
-- which allocates its own stack to pass in, meaning it's one level above the wrapper, and GHC should always detect that
-- it can call the worker directly without using the wrapper.
-- See: https://github.com/nomeata/inspection-testing/issues/50 for more information.
--
-- If this test starts failing, here are some things you can check.
--
-- 1. Are 'Stack's being passed to dynamic functions? If so, try changing those functions to take an 'XStack' instead,
--    and manually unpack/pack the 'Stack' where necessary.
-- 2. Are there calls to 'die' or 'throwIO' or something similar in which a fully polymorphic type variable is being
--    specialized to 'Stack'? Sometimes this trips up the optimization, you can try using an 'error' instead, or even
--    following the 'throwIO' with a useless call to @error "unreachable"@, this seems to help for some reason.
--    See this page for more info on precise exceptions: https://gitlab.haskell.org/ghc/ghc/-/wikis/exceptions/precise-exceptions
--
-- Best of luck!
TI.inspect $ 'eval0 `TI.hasNoType` ''Stack
#endif
