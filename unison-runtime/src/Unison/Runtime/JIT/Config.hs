-- | Settings for the JIT, read from the environment by 'readConfig' when ucm
-- starts, and carried in the JIT handle from then on (see JIT.hs). The mode
-- also has a command-line option, @--jit@, which overrides the variable.
-- How to use these is in development.md next to this module.
module Unison.Runtime.JIT.Config
  ( Mode (..),
    Replacements (..),
    ReplacementUse (..),
    Config (..),
    replacements,
    setReplacements,
    replacementActive,
    readConfig,
    jitLog,
    jitDump,
  )
where

import Control.Exception (throwIO)
import Data.Char (toLower)
import Data.IORef
import Data.List (stripPrefix)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import System.Environment (lookupEnv)
import System.IO (hFlush, hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)
import Unison.Runtime.Optimizations (Optimization (..), optimizationSetting)

data Mode
  = -- | never compile
    Off
  | -- | compile what gets hot, in the background (LLVM is loaded at startup)
    On
  | -- | compile each definition as it is loaded, before it runs, and a
    -- re-entry function at its first miss (for testing)
    Eager
  deriving (Show, Eq)

-- | Which of the Haskell replacements of base library definitions
-- (@Unison.Runtime.Foreign.Function.functionReplacementList@) the runtime
-- applies when it loads code.
data Replacements
  = -- | every entry of the list
    AllReplacements
  | -- | the entries tagged 'Always'; the ones tagged 'InterpreterOnly' are
    -- left as the Unison code they would replace, for the JIT to compile
    TaggedReplacements
  | -- | none (for measuring an 'Always' entry against native code)
    NoReplacements
  deriving (Show, Eq)

-- | The tag on an entry of the replacement list: whether it is applied
-- under 'TaggedReplacements', the JIT's default.
data ReplacementUse = Always | InterpreterOnly
  deriving (Show, Eq)

-- | Which replacements apply, decided once. This is the one setting that
-- is not carried in the JIT handle: it decides how a @Map@ value is
-- represented, which the value decoder (Stack.hs) and the foreign function
-- table (Foreign.Function) have to agree on, and neither has a handle in
-- reach. It is a property of the process, so a single decision is right.
-- A compiled program chooses it before any code loads, from the mode it
-- was compiled under ('setReplacements'; the file carries it, since its
-- MCode has the replacements of that mode baked in); otherwise the
-- environment decides: @UNISON_OPTIMIZATIONS=replacements@ (all of them)
-- or @-replacements@ (none) if set (Unison.Runtime.Optimizations), else
-- it follows @UNISON_JIT@.
replacements :: Replacements
replacements = unsafePerformIO $ do
  chosen <- readIORef replacementsRef
  r <- maybe replacementsFromEnvironment pure chosen
  writeIORef replacementsRef (Just r)
  writeIORef replacementsUsed True
  pure r
{-# NOINLINE replacements #-}

replacementsFromEnvironment :: IO Replacements
replacementsFromEnvironment = do
  mode <- lookupEnv "UNISON_JIT"
  pure $ case (optimizationSetting Replacements, map toLower (fromMaybe "off" mode)) of
    (Just True, _) -> AllReplacements
    (Just False, _) -> NoReplacements
    (_, "on") -> TaggedReplacements
    (_, "eager") -> TaggedReplacements
    _ -> AllReplacements

replacementsRef :: IORef (Maybe Replacements)
replacementsRef = unsafePerformIO (newIORef Nothing)
{-# NOINLINE replacementsRef #-}

replacementsUsed :: IORef Bool
replacementsUsed = unsafePerformIO (newIORef False)
{-# NOINLINE replacementsUsed #-}

-- | Chooses the setting, for a compiled program from the mode stored in
-- its file. It has to happen before any code has used the setting (before
-- the cache is restored): code already loaded under another mode can't be
-- redone, so a late choice that differs is an error.
setReplacements :: Replacements -> IO ()
setReplacements r = do
  used <- readIORef replacementsUsed
  chosen <- readIORef replacementsRef
  case chosen of
    Just r' | used && r' /= r -> throwIO (userError ("the replacement setting is " ++ show r' ++ " and already in use; it cannot be changed to " ++ show r))
    _ -> writeIORef replacementsRef (Just r)

-- | Whether an entry with this tag is applied under the current settings.
replacementActive :: ReplacementUse -> Bool
replacementActive use = case replacements of
  AllReplacements -> True
  NoReplacements -> False
  TaggedReplacements -> use == Always

data Config = Config
  { mode :: Mode,
    -- | with 'On': interpreted calls before a definition is compiled, and
    -- in both modes the misses before a re-entry function left for later
    -- is asked for (@UNISON_JIT_THRESHOLD@; 1 with 'Eager')
    threshold :: Int,
    -- | with 'On': the most definitions compiled together as one module
    -- (@UNISON_JIT_BATCH@)
    batch :: Int,
    -- | with 'On': the estimated calls between a definition and the batch
    -- being formed that make it join the batch (@UNISON_JIT_BATCH_GATE@;
    -- a quarter of the threshold by default). See JIT.formBatch.
    batchGate :: Int,
    -- | with 'On': the size of a typical definition, in units of its frame
    -- size times its call sites (the generated code grows with both). A
    -- candidate's estimated calls are divided by its size in these units,
    -- so that a large definition needs proportionally more calls across its
    -- edges to join a batch (@UNISON_JIT_SIZE_UNIT@). See JIT.formBatch.
    sizeUnit :: Int,
    -- | the LLVM pass pipeline a module is optimized with
    -- (@UNISON_JIT_PASSES@; the empty string runs none). The default is
    -- 'defaultPasses', the parts of @default<O2>@ that matter for our
    -- code; @default<O2>@ itself and @UNISON_JIT_CODEGEN_LEVEL@ (which
    -- jit_llvm.c reads itself) are there for comparison.
    passes :: String,
    -- | exits and unwinds write the frame back through one call to the C
    -- routine @unison_jit_exit_frame@ per site, the live slots as its
    -- arguments, rather than through generated write-back blocks
    -- (@UNISON_JIT_EXITS=chain@, the default, or @call@; not under
    -- @blocks@). See Codegen.joinShared.
    exitCall :: Bool,
    -- | with 'exitCall': the stores into the routine's argument block are
    -- shared between a function's sites (@UNISON_JIT_EXITS=chain@, the
    -- default) rather than each site having its own (@call@). See
    -- Codegen.joinChain.
    exitChain :: Bool,
    -- | with 'On': a compiled callee of a definition being compiled is
    -- compiled again as a private copy in the new module, so that calls to
    -- it are direct and LLVM can inline it, when the callee's estimated
    -- work per call (JIT.Estimate's saving) is at most this
    -- (@UNISON_JIT_COPY@; 0 turns copies off)
    copyBound :: Double,
    -- | with 'On': milliseconds the compile thread waits for more re-entry
    -- function requests before compiling the ones it holds as one module
    -- (@UNISON_JIT_REENTRY_WAIT@; 0 compiles each at once)
    reentryWait :: Int,
    -- | with 'On': how many re-entry functions a group may get because of
    -- exits the code didn't cause, the poll and stack growth
    -- (@UNISON_JIT_REENTRY_ADHOC@; see JIT.noteAdHocExit)
    reentryAdHoc :: Int,
    -- | what leaving native code and coming back costs, in units of the
    -- interpreter's overhead for one simple instruction: a function is
    -- left interpreted when its certain exits times this exceed what
    -- compiling it saves (@UNISON_JIT_EXIT_COST@; 0 compiles everything).
    -- See JIT.Estimate.
    exitCost :: Double,
    -- | what entering native code from the interpreter costs, in the same
    -- units: a compiled function that saves less than this per call is
    -- still interpreted when the interpreter calls it
    -- (@UNISON_JIT_ENTRY_COST@; 0 always enters)
    entryCost :: Double,
    -- | log each compiled module to stderr
    logging :: Bool,
    -- | directory to write each module's IR into, with the MCode of each
    -- function as a comment; @-@ prints it to stderr instead
    dumpIR :: Maybe FilePath,
    -- | print the MCode of every loaded definition to stderr
    dumpMCode :: Bool,
    -- | log every transition between native code and the interpreter
    trace :: Bool,
    -- | print exit counts after each evaluation (@UNISON_JIT_STATS@)
    stats :: Bool,
    -- | with stats: print the exits taken since the last time whenever
    -- the program writes output, and start counting again
    -- (@UNISON_JIT_STATS=each@), so that a program that prints a line per
    -- phase gets its exits listed per phase
    statsEach :: Bool,
    -- | with stats: also print the counts every this many exits (for
    -- evaluations that never finish)
    statsEvery :: Int,
    -- | fire the entry poll every N entries (stress mode @poll=N@)
    stressPoll :: Int,
    -- | initial Unison stack size in slots (stress mode @ustack=N@)
    stressStack :: Maybe Int,
    -- | treat every Nth callee as not compiled (stress mode @callee=N@)
    stressCallee :: Int,
    -- | C stack budget for native calls, in bytes (stress mode @cstack=N@)
    stressCStack :: Int,
    -- | allocation budget between polls, in words (stress mode @alloc=N@)
    stressAlloc :: Int,
    -- | a minor GC after every this-many-th return from native code (stress
    -- mode @gc=N@): a pointer native code stored into a card the write
    -- barrier did not mark dies at the next return, which the debug RTS
    -- then reports at once instead of one run in several
    stressGC :: Int,
    -- | returns from native code before @gc=N@ starts (@gcskip=M@), to reach
    -- a late fault sooner
    stressGCSkip :: Int,
    -- | milliseconds to sleep between installing each function of a
    -- module (stress mode @install=N@)
    stressInstall :: Int,
    -- | size of the constant pool before it has to grow (stress mode @pool=N@)
    stressPool :: Maybe Int,
    -- | random operations to run through the list helpers at startup,
    -- each checked against the interpreter's (stress mode @lists=N@)
    stressLists :: Int,
    -- | the same for the text helpers (stress mode @texts=N@)
    stressTexts :: Int,
    -- | and for the bytes helpers (stress mode @bytes=N@)
    stressBytes :: Int,
    -- | features turned off for debugging, from @UNISON_JIT_DISABLE@
    -- (comma separated): @app@ (closure calls), @apply@ (the interpreter
    -- entering native code for a closure), @ref@, @array@, @cmp@
    -- (universal comparison), @list@, @text@, @bytes@ (the C helpers for
    -- those), @callout@ (call-outs become resumes), @direct@ (calls within a
    -- module go through cells), @worker@ (no workers with register arguments),
    -- @copy@ (no private copies of compiled callees), @hash@ (the murmur hash),
    -- @irhelpers@ (the helpers compiled from IR: generated code calls the C
    -- copies instead), @requests@ (ability requests and the affine handler
    -- instructions: every request exits), @ptr@ (the FFI pointer reads and
    -- writes), @records@ (the record instructions: every one exits),
    -- @numeric@ (the numeric array kernels stay the runtime's own copies,
    -- not the JIT's compilation of cbits/numeric/jit.ll for the host),
    -- @fused@ (compiled lambdas run in blocks, without fused loops),
    -- @ctxargs@ (a worker's arguments past the registers go on the C stack
    -- on every target, where arm64 passes them through the context)
    disabled :: [String]
  }
  deriving (Show)

-- | Reads the settings from the environment. Called once, by ucm at
-- startup, after the @--jit@ options have been put in the environment.
readConfig :: IO Config
readConfig = do
  -- The settings that change what code is generated or make the runtime
  -- weaker (the stress modes, the disabled features, the pass pipeline, the
  -- dumps and traces) are read only when UNISON_JIT_DEBUG is also set, so
  -- that a stray variable in the environment of a program's user does
  -- nothing. jit_llvm.c and jit_rt.c read the
  -- same gate for theirs; --jit-dump-ir sets it.
  debug <- isJust <$> lookupEnv "UNISON_JIT_DEBUG"
  let gated name = if debug then lookupEnv name else pure Nothing
  mode <- lookupEnv "UNISON_JIT"
  logging <- lookupEnv "UNISON_JIT_LOG"
  dump <- gated "UNISON_JIT_DUMP_IR"
  stats <- lookupEnv "UNISON_JIT_STATS"
  every <- lookupEnv "UNISON_JIT_STATS_EVERY"
  thresh <- lookupEnv "UNISON_JIT_THRESHOLD"
  batchSize <- lookupEnv "UNISON_JIT_BATCH"
  gate <- lookupEnv "UNISON_JIT_BATCH_GATE"
  sizeU <- lookupEnv "UNISON_JIT_SIZE_UNIT"
  pipeline <- gated "UNISON_JIT_PASSES"
  exits <- gated "UNISON_JIT_EXITS"
  copyB <- lookupEnv "UNISON_JIT_COPY"
  reWait <- lookupEnv "UNISON_JIT_REENTRY_WAIT"
  reAdHoc <- lookupEnv "UNISON_JIT_REENTRY_ADHOC"
  cost <- lookupEnv "UNISON_JIT_EXIT_COST"
  entry <- lookupEnv "UNISON_JIT_ENTRY_COST"
  mcode <- gated "UNISON_JIT_DUMP_MCODE"
  tr <- gated "UNISON_JIT_TRACE"
  stress <- maybe [] (splitOn ',') <$> gated "UNISON_JIT_STRESS"
  disabledFeatures <- maybe [] (splitOn ',') <$> gated "UNISON_JIT_DISABLE"
  let setting key = listToMaybe' (mapMaybe (stripPrefix (key ++ "=")) stress) >>= readMaybe
      jitMode = case map toLower (fromMaybe "off" mode) of
        "eager" -> Eager
        "on" -> On
        _ -> Off
  pure
    Config
      { mode = jitMode,
        -- eager mode asks for a re-entry function at its first miss
        threshold = max 1 (fromMaybe (if jitMode == Eager then 1 else 100) (thresh >>= readMaybe)),
        batch = max 1 (fromMaybe 32 (batchSize >>= readMaybe)),
        batchGate = max 1 (fromMaybe (max 1 (fromMaybe 100 (thresh >>= readMaybe)) `div` 4) (gate >>= readMaybe)),
        sizeUnit = max 1 (fromMaybe 500 (sizeU >>= readMaybe)),
        passes = fromMaybe defaultPasses pipeline,
        exitCall = fmap (map toLower) exits /= Just "blocks",
        exitChain = fmap (map toLower) exits `notElem` [Just "blocks", Just "call"],
        copyBound = max 0 (fromMaybe 40 (copyB >>= readMaybe)),
        reentryWait = max 0 (fromMaybe 20 (reWait >>= readMaybe)),
        reentryAdHoc = max 0 (fromMaybe 3 (reAdHoc >>= readMaybe)),
        exitCost = max 0 (fromMaybe 7 (cost >>= readMaybe)),
        entryCost = max 0 (fromMaybe 3 (entry >>= readMaybe)),
        logging = maybe False (not . null) logging,
        dumpIR = dump,
        dumpMCode = maybe False (not . null) mcode,
        trace = maybe False (not . null) tr,
        stats = maybe False (not . null) stats,
        statsEach = stats == Just "each",
        stressPoll = fromMaybe 0 (setting "poll"),
        stressStack = max 1 <$> setting "ustack",
        stressCallee = fromMaybe 0 (setting "callee"),
        stressCStack = fromMaybe 0 (setting "cstack"),
        stressAlloc = fromMaybe 0 (setting "alloc"),
        stressGC = fromMaybe 0 (setting "gc"),
        stressGCSkip = fromMaybe 0 (setting "gcskip"),
        stressInstall = fromMaybe 0 (setting "install"),
        stressPool = setting "pool",
        stressLists = fromMaybe 0 (setting "lists"),
        stressTexts = fromMaybe 0 (setting "texts"),
        stressBytes = fromMaybe 0 (setting "bytes"),
        statsEvery = fromMaybe 0 (every >>= readMaybe),
        disabled = disabledFeatures
      }
  where
    splitOn c s = case break (== c) s of
      (a, []) -> [a]
      (a, _ : rest) -> a : splitOn c rest
    listToMaybe' [] = Nothing
    listToMaybe' (x : _) = Just x

jitLog :: Config -> String -> IO ()
jitLog config msg
  | logging config = hPutStrLn stderr ("[jit] " ++ msg)
  | otherwise = pure ()

-- | Writes diagnostic text to stderr, unconditionally.
jitDump :: String -> IO ()
jitDump msg = hPutStrLn stderr msg >> hFlush stderr

-- | The pass pipeline, in LLVM's syntax. @default<O2>@ with the parts our
-- code can't use left out: it is the same shape (function simplification,
-- then the inliner over the call graph with the simplification again
-- inside it, then a clean-up), and on the suite the code it produces runs
-- the same, at 60% of @O2@'s pass time (2026-10-09, see
-- benchmarks/2026-10-09-pipeline.md for what the lighter pipelines on the
-- way lost: without @ipsccp@ and @function-attrs@ the inlined callees'
-- attributes, without @jump-threading@ and @loop-rotate@ the status
-- switch after an inlined call and the loop shape, without @loop-unroll@
-- the peeled first iteration of a loop that calls a closure).
--
-- Each @instcombine@ is @instcombine<no-verify-fixpoint>@. Written in a
-- pipeline's text, the pass turns on a self-check meant for LLVM's own
-- tests, which aborts the process when one round of combining leaves
-- something a second round would simplify. @default<O2>@ builds the pass
-- with the check off, and valid code sets it off: a match on a number with
-- an arm that computes from that number again did. The code generated is
-- the same either way.
defaultPasses :: String
defaultPasses =
  "function(mem2reg,sroa,early-cse,simplifycfg,instcombine<no-verify-fixpoint>),ipsccp,"
    ++ "cgscc(inline,function-attrs,function(sroa,early-cse<memssa>,simplifycfg,instcombine<no-verify-fixpoint>,"
    ++ "jump-threading,correlated-propagation,loop-mssa(loop-rotate,licm,simple-loop-unswitch),"
    ++ "simplifycfg,instcombine<no-verify-fixpoint>,gvn,sccp,dse,loop-unroll,instcombine<no-verify-fixpoint>,adce,simplifycfg)),"
    ++ "function(simplifycfg),globaldce"
