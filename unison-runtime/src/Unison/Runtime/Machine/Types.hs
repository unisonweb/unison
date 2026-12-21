{-# LANGUAGE CPP #-}

-- The code synonyms (MCombs, MSection, ...) are defined in Stack.hs and
-- re-exported here, so that the JIT modules can use them without
-- importing this module, which carries the JIT handle in the code cache.
module Unison.Runtime.Machine.Types
  ( module Unison.Runtime.Machine.Types,
    MCombs,
    MSection,
    MBranch,
    MInstr,
    MComb,
    MRef,
  )
where

import Control.Concurrent (ThreadId)
import Control.Concurrent.STM as STM
import Control.Exception hiding (Handler)
#if !defined(mingw32_HOST_OS)
import Data.IORef
  (IORef, newIORef, readIORef, writeIORef, atomicModifyIORef)
#else
import Data.IORef
  (IORef, newIORef, readIORef, writeIORef)
#endif
import Data.Kind (Type)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Word
import Foreign.Ptr (nullPtr)
#if !defined(mingw32_HOST_OS)
import GHC.Event (getSystemTimerManager, registerTimeout)
#else
import System.CPUTime
#endif
import Control.Monad.State.Strict
import Data.Text qualified
import Unison.Prelude
import Unison.Reference (Reference, isBuiltin)
import Unison.Referent (Referent, pattern Ref)
import Unison.Runtime.ANF
  ( Cacheability (..),
    Code (..),
    SuperGroup (..),
    Value,
    foldGroupLinks,
    valueLinks,
  )
import Unison.Runtime.ANF qualified as ANF
import Unison.Runtime.ANF.Optimize (OptInfos)
import Unison.Runtime.Builtin
import Unison.Runtime.Builtin.Decls (ioFailureRef)
import Unison.Runtime.Exception qualified as Exception
import Unison.Runtime.InternalError (CompileExn (CE), internalBug)
import Unison.Runtime.JIT (JIT, initialNativeCount)
import Unison.Runtime.MCode
import Unison.Runtime.Profiling
import Unison.Runtime.Referenced
import Unison.Runtime.Stack
import Unison.Runtime.TypeNumbers qualified as TN
import Unison.Symbol
import Unison.Util.BiMap (BiMap)
import Unison.Util.BiMap qualified as BM
import Unison.Util.EnumContainers as EC
import Unison.Util.Text as UText

-- | A ref storing every currently active thread.
-- This is helpful for cleaning up orphaned threads when the main process
-- completes.
--
-- We track threads when running in a host process like UCM,
-- otherwise, in one-off environments 'Nothing' is used and we don't bother tracking forked threads since they'll be
-- cleaned up automatically on process termination.
type ActiveThreads = Maybe (IORef (Set ThreadId))

type Tag = Word64

type Combs = GCombs Void CombIx

data Tracer
  = NoTrace
  | MsgTrace String String String
  | SimpleTrace String

refLookup :: String -> M.Map Reference Word64 -> Reference -> Word64
refLookup s m r
  | Just w <- M.lookup r m = w
  | otherwise =
      error $ "refLookup:" ++ s ++ ": unknown reference: " ++ show r

recordRefLookup :: BM.BiMap ANF.RecordSchema ANF.RecordRef -> ANF.RecordSchema -> ANF.RecordRef
recordRefLookup m r
  | Just rr <- BM.lookupL r m = rr
  | otherwise =
      internalBug [] $ "recordRefLookup: unknown record schema: " ++ show r

-- A class parameterizing profiling. The interpreter loop can be
-- specialized to a class, which allows the same code to be used for both
-- normal and profiling execution without sacrificing performance. If
-- desired, other aspects of the runtime could be configured this way.
class RuntimeProfiler prof where
  data Ticker prof :: Type

  -- starts a ticker for a profiler
  startTicker :: prof -> IO (Ticker prof, IO ())
  checkTicker :: Ticker prof -> CombIx -> K -> IO ()

instance RuntimeProfiler () where
  data Ticker () = NilTick
  startTicker () = pure (NilTick, pure ())
  checkTicker _ _ _ = pure ()
  {-# INLINE checkTicker #-}

type Tick = CombIx -> K -> IO ()
#if !defined(mingw32_HOST_OS)
-- GHC.Event, time-baed profiler
instance RuntimeProfiler ProfileComm where
  newtype Ticker ProfileComm = ProfTicker (IORef (Maybe Tick))

  startTicker (PC pf _ _) = do
    ticker <- newIORef Nothing
    cancel <- newIORef False
    tm <- getSystemTimerManager
    void . registerTimeout tm 100 $
      tickCallback 100 pf ticker cancel
    pure (ProfTicker ticker, writeIORef cancel True)

  checkTicker (ProfTicker ticker) cix k =
    atomicModifyIORef ticker (Nothing,) >>= \case
      Nothing -> pure ()
      Just pf -> pf cix k
  {-# INLINE checkTicker #-}

-- Callback for producing ticks via event manager timeouts. These happen
-- promptly, but probably should have short callbacks, since they're
-- running in the scheduler. here, we just write a tick to the MVar that
-- is checked periodically by runtime threads, then set a new timeout
-- unless we've been cancelled.
--
-- The callback doesn't block trying to write to the MVar, so if something
-- is already there, a second tick just won't happen.
tickCallback ::
  Int ->
  (Bool -> Tick) ->
  IORef (Maybe Tick) ->
  IORef Bool ->
  IO ()
tickCallback interval ptick ticker cancel = body
  where
    body = do
      _full <- atomicModifyIORef ticker \(isJust -> b) ->
        (Just $ ptick b, b)
      b <- readIORef cancel
      when (not b) do
        tm <- getSystemTimerManager
        () <$ registerTimeout tm interval body

#else

-- CPUTime based profiler for Windows
instance RuntimeProfiler ProfileComm where
  data Ticker ProfileComm = TPC !Tick !(IORef Word8)
  startTicker (PC pf _ _) = (, pure ()) . TPC (pf False)  <$> newIORef 1

  checkTicker (TPC tick r) cix k = do
    n <- readIORef r
    when (n `mod` 128 == 0) do
      n <- getCPUTime
      when (n `mod` 100000 == 0) $ tick cix k
    writeIORef r (n+1)

#endif

-- | Each group @specialize@ generated, by reference: the combinator of
-- the closure it was made from, how many arguments that closure had,
-- which are the first arguments of the specialized closure, and how
-- many constants follow them. Only for showing a specialized closure
-- as @specialize f x@. An entry, once there, never changes or goes away.
type Specializations = M.Map Reference (CombIx, Int, Int)

-- | How @runtime.ir@ shows code and values, given the specializations
-- made so far.
data IRPrinter = IRPrinter
  { -- | the combinators of a group by index (the entry at 0), given the
    -- group's reference and the variables naming its local functions
    irCombs :: Specializations -> Reference -> [Symbol] -> [(Word64, ANF.SuperNormal Reference Symbol)] -> String,
    -- | a value as a term, or Nothing to show its reflection
    irValue :: Specializations -> Val -> Maybe String
  }

-- | The printer without names: references as hashes, values reflected.
plainIR :: IRPrinter
plainIR = IRPrinter combs (\_ _ -> Nothing)
  where
    combs _ _ _ cmbs =
      foldr
        (\(ix, lam) rest -> showString "lambda " . shows ix . ANF.prettySuperNormal 1 lam . showString "\n" . rest)
        id
        cmbs
        ""

-- code caching environment
data CCache prof = CCache
  { sandboxed :: Bool,
    -- | how @Debug.trace@ and @Debug.toText@ show a value, given the
    -- specializations made so far
    tracer :: Specializations -> Bool -> Val -> Tracer,
    -- | how @runtime.ir@ shows a group's combinators as the emitter gets
    -- them; ucm installs the printer of `ir.optimized`, with the
    -- codebase's names, in place of this plain one ('plainIR')
    irPrinter :: IRPrinter,
    metaCallbacks :: MetaCallbacksRT,
    profiler :: !prof,
    -- Combinators in their original form, where they're easier to serialize into SCache
    srcCombs :: TVar (EnumMap Word64 Combs),
    combs :: TVar (EnumMap Word64 MCombs),
    combRefs :: TVar (EnumMap Word64 Reference),
    -- the number of the unoptimized copy of each group the explosion
    -- rewrote (MCode.emitCombs): what a continuation from another process
    -- resumes (reifyValue), never compiled, so not in combRefs
    baseNums :: TVar (EnumMap Word64 Word64),
    -- what @specialize@ made of each closure, by a hash of the closure
    -- (Machine.closureKey): the generated group's reference and the
    -- constants its code takes after the closure's own arguments, or
    -- Nothing when the specializer gave up (Machine.specializeClosure)
    specialized :: TVar (M.Map Reference (Maybe (Reference, [Val]))),
    specializations :: TVar Specializations,
    -- whether the code of a reference may run while specializing: it reaches
    -- no builtin that can do IO or touch mutable state (Machine.knownRunnable)
    runnableRefs :: TVar (M.Map Reference Bool),
    -- the codebase's name for a loaded group, when the loader knew one
    -- (ucm's loadDeps); code loaded at run time has none. Only for showing
    -- code: the specializer names residual functions after them.
    combNames :: TVar (M.Map Reference Data.Text.Text),
    -- Combs which we're allowed to cache after evaluating
    cacheableCombs :: TVar (EnumSet Word64),
    optInfos :: TVar (OptInfos Reference Symbol),
    -- types are numbered by the process, not the cache
    -- (Unison.Runtime.TypeNumbers)
    freshTm :: TVar Word64,
    freshRecSchema :: TVar Word64,
    intermed :: TVar (M.Map Reference (SuperGroup Reference Symbol)),
    refTm :: TVar (M.Map Reference Word64),
    recordRefs :: TVar (BiMap ANF.RecordSchema ANF.RecordRef),
    sandbox :: TVar (M.Map Reference (Set Reference)),
    recordFieldMappings :: TVar RecordFieldMappings,
    -- native code cells for combinators loaded through this cache (see unison-runtime/src/Unison/Runtime/JIT/design.md)
    nativeCells :: TVar NativeCellPool,
    -- the JIT, one for the whole process and shared by every cache in it
    -- (see JIT.hs); this is how the interpreter reaches it. Not unpacked,
    -- so that handing it on doesn't rebuild it.
    jit :: {-# NOUNPACK #-} !JIT
  }

refNumsTm :: CCache prof -> IO (M.Map Reference Word64)
refNumsTm cc = readTVarIO (refTm cc)

-- | The process-wide type numbering (Unison.Runtime.TypeNumbers).
refNumsTy :: CCache prof -> IO (M.Map Reference Word64)
refNumsTy _ = TN.typeNumberMap

refNumTm :: CCache prof -> Reference -> IO Word64
refNumTm cc r =
  refNumsTm cc >>= \case
    (M.lookup r -> Just w) -> pure w
    _ -> Exception.die [] $ "refNumTm: unknown reference: " ++ show r

-- | The CLI installs these callbacks only for a live UCM evaluation.
data MetaCallbacksRT = MetaCallbacksRT
  { -- | How Meta.decompile (MDCM) renders a runtime value into a
    -- meta.Term meta.TermF closure. Overridden at evaluation start
    -- in "Unison.Runtime.Interface" with an EvalCtx-aware version
    -- that re-reads combRefs/decompTm so freshly-compiled lambdas
    -- in the watched expression also expand correctly. Lives in IO
    -- specifically so the lookup tables can be re-read on each call;
    -- baseCCache supplies a stub that errors if no installer ran.
    metaDecompile :: Val -> IO Val,
    -- | Return the inferred type as syntax, without preparing code.
    metaTypecheck :: Val -> IO Val,
    -- | Rebuild the syntax tree's free-variable caches without typechecking.
    metaNormalize :: Val -> Val,
    -- | The prepared reference never escapes to Unison as a Link.Term.
    metaPrepare :: Val -> IO (Either Data.Text.Text Reference),
    -- | Reify the result of MEVL as Either Text (meta.Term meta.TermF).
    metaEval :: Either Data.Text.Text Val -> IO Val,
    -- | How Meta.load (MLOD) resolves a Link.Term closure into
    -- Optional (meta.Term meta.TermF) by looking up the term's
    -- source in the codebase via the runtime's CodeLookup. The
    -- installer in "Unison.Runtime.Interface" closes over the live
    -- CodeLookup at evaluation start; baseCCache supplies a stub.
    metaLoad :: Val -> IO Val,
    -- | How Meta.store (MSTR) decodes a meta.Term meta.TermF
    -- closure into a source-level Term, typechecks it, hashes it,
    -- and persists the resulting (Reference.Id, Term, Type) triple
    -- to the codebase via a 'MetaPutTerm' callback closed over by
    -- the installer. Returns Either Text Link.Term: Left if decode/
    -- typecheck fails or no codebase is wired up, Right with the
    -- hash-addressed Link.Term on success.
    metaStore :: Val -> IO Val,
    -- | How Meta.dataDeclShape (MDDS) decodes a meta.Reference Val
    -- (the type reference), looks up the type declaration via the
    -- runtime's CodeLookup, and returns Optional (List (meta.
    -- ConstructorReference, Nat)) — one entry per constructor with
    -- its field arity. baseCCache supplies a stub.
    metaDataDeclShape :: Val -> IO Val,
    -- | How Meta.linkRef (MLNR) extracts the underlying Reference
    -- from a Link.Term and encodes it as a meta.Reference value.
    -- This is a pure decode + re-encode; no codebase access.
    metaLinkRef :: Val -> IO Val,
    -- | How Meta.alias.term (MATM) hands its (Link.Term, Text) pair
    -- back to the driving CLI. The installer in "Interface.hs"
    -- closes over an IORef-based action queue at evaluation start;
    -- baseCCache supplies a stub.
    metaAliasTerm :: Val -> Val -> IO Val,
    -- | How Meta.alias.type (MATY) hands its (Link.Type, Text) pair
    -- back to the driving CLI. Same queue-driven semantics as
    -- metaAliasTerm.
    metaAliasType :: Val -> Val -> IO Val,
    -- | How Meta.delete.term (MDTM) hands its name Text back to the
    -- driving CLI.
    metaDeleteTerm :: Val -> IO Val,
    -- | How Meta.move.term (MMTM) hands its (old, new) name pair
    -- back to the driving CLI.
    metaMoveTerm :: Val -> Val -> IO Val,
    -- | How Meta.lookup (MLKP) resolves a Text name to an
    -- @Optional Link.Term@.
    metaLookup :: Val -> IO Val,
    -- | How Meta.dependents (MDPS) returns the references that
    -- directly depend on the given Link.Term.
    metaDependents :: Val -> IO Val
  }

noMetaCallbacks :: MetaCallbacksRT
noMetaCallbacks =
  MetaCallbacksRT
    { metaDecompile = unary "Meta.decompile",
      metaTypecheck = unary "Meta.typecheck",
      metaNormalize = error "Meta.normalize requires a live UCM evaluation",
      metaPrepare = unary "Meta.run",
      metaEval = unary "Meta.eval",
      metaLoad = unary "Meta.load",
      metaStore = unary "Meta.store",
      metaDataDeclShape = unary "Meta.dataDeclShape",
      metaLinkRef = unary "Meta.linkRef",
      metaAliasTerm = _binary "Meta.aliasTerm",
      metaAliasType = _binary "Meta.aliasType",
      metaDeleteTerm = unary "Meta.deleteTerm",
      metaMoveTerm = _binary "Meta.moveTerm",
      metaLookup = unary "Meta.lookup",
      metaDependents = unary "Meta.dependents"
    }
  where
    unary name _ = fail (name <> " requires a live UCM evaluation")
    _binary name _ _ = fail (name <> " requires a live UCM evaluation")

-- | How many native code cells a fresh cache starts with. Each is 16 bytes.
initialNativeCells :: Int
initialNativeCells = 16384

baseCCache :: JIT -> Bool -> IO (CCache ())
baseCCache jit sandboxed = do
  -- The builtin combinators get native code cells like any loaded code, so
  -- that the JIT can compile the ones that are worth it and native code
  -- can call them (docs/jit/m6.md, step 4).
  let uncelled =
        srcCombs
          & sanitizeCombsOfForeignFuncs sandboxed sandboxedForeignFuncs
      (cellCount, _) = attachNativeCells nullPtr uncelled
  NativeCellPool cells _ _ <- newNativeCellPool (initialNativeCount jit) cellCount
  let combs :: EnumMap Word64 MCombs
      combs =
        snd (attachNativeCells cells uncelled)
          & absurdCombs
          & resolveCombs Nothing
  CCache sandboxed noTrace plainIR noMetaCallbacks ()
    <$> newTVarIO srcCombs
    <*> newTVarIO combs
    <*> newTVarIO builtinTermBackref
    <*> newTVarIO mempty
    <*> newTVarIO mempty
    <*> newTVarIO mempty
    <*> newTVarIO mempty
    <*> newTVarIO mempty
    <*> newTVarIO cacheableCombs
    <*> newTVarIO builtinOptInfo
    <*> newTVarIO ftm
    <*> newTVarIO frs
    <*> newTVarIO mempty
    <*> newTVarIO builtinTermNumbering
    <*> newTVarIO builtinFieldNumbering
    <*> newTVarIO baseSandboxInfo
    <*> newTVarIO rfm
    <*> (newTVarIO =<< newNativeCellPool (initialNativeCount jit) initialNativeCells)
    <*> pure jit
  where
    builtinFieldNumbering = mempty
    cacheableCombs = mempty
    noTrace _ _ _ = NoTrace
    ftm = 1 + maximum builtinTermNumbering
    -- No builtin record schemas yet
    frs = 1

    -- builtins may call builtins: the generic loops of the numeric
    -- array operations are builtins that call themselves
    rns =
      emptyRNs
        { dnum = refLookup "ty" builtinTypeNumbering,
          cnum = refLookup "tm" builtinTermNumbering,
          anum = flip M.lookup builtinArities
        }

    srcCombs :: EnumMap Word64 Combs
    rfm :: RecordFieldMappings
    (srcCombs, rfm) =
      flip runState emptyRecordFieldMappings $
        ( numberedTermLookup
            & traverseWithKey
              ( \k v -> do
                  let r = builtinTermBackref ! k
                  emittedCombs <$> emitComb @Symbol rns r k emptyRCtx (0, v)
              )
        )

lookupCode :: CCache prof -> Referent -> IO (Maybe (Referenced Code))
lookupCode env (Ref link) =
  resolveCode link
    <$> readTVarIO (intermed env)
    <*> readTVarIO (refTm env)
    <*> readTVarIO (cacheableCombs env)
    >>= traverse canonicalizeCodeRefs
lookupCode _ _ = Exception.die [] "lookupCode: Expected Ref"

-- Traverses a `Code`, calculating the used references within, and
-- canonicalizing them in memory.
canonicalizeCodeRefs ::
  Code Reference -> IO (Referenced Code)
canonicalizeCodeRefs = toReferenced . canonicalizeRefs

resolveCode ::
  Reference ->
  Map Reference (SuperGroup Reference Symbol) ->
  Map Reference Word64 ->
  EnumSet Word64 ->
  Maybe (Code Reference)
resolveCode link m rfn cach
  | Just sg <- M.lookup link m,
    ch <- cacheability rfn cach link =
      Just $ CodeRep sg ch
  | Just w <- M.lookup link builtinTermNumbering,
    Just sn <- EC.lookup w numberedTermLookup =
      Just $ CodeRep (Rec [] sn) Uncacheable
  | otherwise = Nothing

cacheability ::
  Map Reference Word64 ->
  EnumSet Word64 ->
  Reference ->
  Cacheability
cacheability rfn cach link
  | Just n <- M.lookup link rfn,
    EC.member n cach =
      Cacheable
  | otherwise = Uncacheable

checkSandboxing ::
  CCache prof ->
  [Reference] ->
  Closure ->
  IO Bool
checkSandboxing cc allowed0 c = do
  sands <- readTVarIO $ sandbox cc
  let f r
        | Just rs <- M.lookup r sands =
            rs `S.difference` allowed
        | otherwise = mempty
  pure $ S.null (closureTermRefs f c)
  where
    allowed = S.fromList allowed0

-- Checks a Value for sandboxing. A Left result indicates that some
-- dependencies of the Value are unknown. A Right result indicates
-- builtins transitively referenced by the Value that are disallowed.
checkValueSandboxing ::
  CCache prof ->
  [Reference] ->
  Value Reference ->
  IO (Either [Referent] [Referent])
checkValueSandboxing cc allowed0 v = do
  sands <- readTVarIO $ sandbox cc
  have <- readTVarIO $ intermed cc
  let f False r
        | Nothing <- M.lookup r have,
          not (isBuiltin r) =
            (S.singleton r, mempty)
        | Just rs <- M.lookup r sands =
            (mempty, rs `S.difference` allowed)
      f _ _ = (mempty, mempty)
  case valueLinks f v of
    (miss, sbx)
      | S.null miss -> pure . Right . map Ref $ S.toList sbx
      | otherwise -> pure . Left . map Ref $ S.toList miss
  where
    allowed = S.fromList allowed0

codeValidate ::
  CCache prof ->
  [(Reference, SuperGroup Reference Symbol)] ->
  IO (Maybe (Failure UText.Text))
codeValidate cc tml = do
  recRefs <- readTVarIO (recordRefs cc)
  frs <- readTVarIO (freshRecSchema cc)
  rfms <- readTVarIO (recordFieldMappings cc)
  let f b r
        | b = S.singleton r
        | otherwise = mempty
      ntys0 = (foldMap . foldMap) (foldGroupLinks f) tml
  -- Validation must not mutate the cache. The types are numbered by the
  -- process-wide registry, which is no mutation of the cache: a number
  -- is just a number, assigned once whoever asks first.
  rty <- TN.typeNumbers ntys0
  let -- any schema this code
      -- introduces gets a provisional reference above the fresh counter, and
      -- the field mappings it interns are discarded along with the result.
      newSchemas = (foldMap . foldMap) ANF.groupRecordSchemas tml `S.difference` BM.keysSetL recRefs
      recRefs' =
        BM.fromList (zip (S.toList newSchemas) (ANF.RecordRef <$> [frs ..])) <> recRefs
  ftm <- readTVarIO (freshTm cc)
  rtm0 <- readTVarIO (refTm cc)
  let rs = fst <$> tml
      rtm = rtm0 `M.union` M.fromList (zip rs [ftm ..])
      rns = RN (refLookup "ty" rty) (refLookup "tm" rtm) (const Nothing) (const Nothing) (const Nothing) (recordRefLookup recRefs') True
      combinate (n, (r, g)) = evaluate . fst $ runState (emitCombs rns r n n g) rfms
  (Nothing <$ traverse_ combinate (zip [ftm ..] tml))
    `catch` \(CE cs _issues perr) ->
      let msg = UText.pack perr
          extra = UText.pack $ show cs
       in pure . Just $ Failure ioFailureRef msg extra
