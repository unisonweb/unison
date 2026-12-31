{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ParallelListComp #-}
{-# LANGUAGE PatternGuards #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnboxedTuples #-}

module Unison.Runtime.Interface
  ( startRuntime,
    withRuntime,
    runStandalone,
    decodeStandalone,
    Compiled (..),
    RuntimeHost (..),
    Runtime,
    terminate,

    -- * error serialization (these should live in unison-cli, but they still have some call sites here)
    prettyError,
    prettyRuntimeExn,
    renderDecompError,
    tabulateErrors,
  )
where

import Control.Concurrent.MVar (modifyMVar, newMVar, readMVar)
import Control.Concurrent.STM as STM
import Control.Exception (fromException, tryJust)
import Control.Monad
import Control.Monad.State.Strict
import Data.Bitraversable (bitraverse)
import Data.ByteString.Builder qualified as BU
import Data.Foldable
import Data.IORef
import Data.List qualified as L
import Data.Map.Strict qualified as Map
import Data.Set as Set (filter, fromList, map, notMember, singleton, (\\))
import Data.Set qualified as Set
import Data.Text (isPrefixOf)
import Data.Text as Text (unpack)
import System.FilePath
import Unison.ABT qualified as ABT
import Unison.Builtin.Decls qualified as RF
import Unison.Codebase.CodeLookup (CodeLookup (..))
import Unison.Codebase.MainTerm (builtinIOTestTypes, builtinMain)
import Unison.Codebase.Runtime
  ( CompileOpts (..),
    Response (..),
  )
import Unison.Codebase.Runtime qualified as CR
import Unison.Codebase.Runtime.Profile (Profile (..), ProfileSpec (..), foldedProfile, fullProfile, miniProfile)
import Unison.ConstructorReference (ConstructorReference, GConstructorReference (..))
import Unison.ConstructorReference qualified as RF
import Unison.ConstructorType qualified as CT
import Unison.DataDeclaration (Decl, declFields, declTypeDependencies)
import Unison.DataDeclaration qualified as DD
import Unison.Hash qualified as UHash
import Unison.HashQualified qualified as HQ'
import Unison.Hashing.V2.Convert qualified as Hashing
import Unison.LabeledDependency qualified as RF
import Unison.Name qualified as Name
import Unison.Parser.Ann (Ann (External))
import Unison.Prelude
import Unison.PrettyPrintEnv
import Unison.PrettyPrintEnv qualified as PPE
import Unison.Reference (Reference)
import Unison.Reference qualified as RF
import Unison.Referent qualified as RF (pattern Con, pattern Ref)
import Unison.Runtime
import Unison.Runtime.ANF as ANF
import Unison.Runtime.ANF.Convert as ANF
import Unison.Runtime.ANF.PrettyANF (IRNames (..), prettyIRCombs, prettyIRGroup)
import Unison.Runtime.ANF.Rehash as ANF (rehashGroups)
import Unison.Runtime.Builtin
import Unison.Runtime.Decompile (DecompError, DecompResult, decompile)
import Unison.Runtime.Decompile qualified as Decomp
import Unison.Runtime.Exception (RuntimeExn (BU, PE), die)
import Unison.Runtime.Foreign.Function (functionUnreplacements)
import Unison.Runtime.InternalError (CompileExn (CE))
import Unison.Runtime.JIT (JIT, jitCompileGroup, printJITStats, startJIT)
import Unison.Runtime.MCode (CombIx (..), rewrittenLambdas)
import Unison.Runtime.Machine
  ( ActiveThreads,
    CCache (..),
    IRPrinter (..),
    LoadedBatch (..),
    Specializations,
    Tracer (..),
    apply0,
    baseCCache,
    boxSlot,
    cacheAdd,
    cacheAdd0,
    expandSandbox,
    loadBatch,
    refNumTm,
    refNumsTm,
    refNumsTy,
  )
import Unison.Runtime.Machine.Types (MetaCallbacksRT (..), noMetaCallbacks)
import Unison.Runtime.MetaCompile qualified as MetaC
import Unison.Runtime.MetaDecompile qualified as MetaDecomp
import Unison.Runtime.MetaTags qualified as TT
import Unison.Runtime.Pattern
import Unison.Runtime.Profiling
import Unison.Runtime.Stack
import Unison.Runtime.Standalone
import Unison.Runtime.TypeTags qualified as TT
import Unison.Runtime.Version (runtimeVersion)
import Unison.Symbol (Symbol)
import Unison.Syntax.HashQualified qualified as HQ (toText)
import Unison.Syntax.Name qualified as Name (toText)
import Unison.Syntax.NamePrinter (prettyHashQualified, prettyReference)
import Unison.Syntax.TermPrinter
import Unison.Term qualified as Tm
import Unison.Type qualified as Type
import Unison.Typechecker.TypeLookup qualified as TL
import Unison.Util.Bytes qualified as UBytes
import Unison.Util.Deque qualified as USeq
import Unison.Util.EnumContainers as EC
import Unison.Util.Monoid (foldMapM)
import Unison.Util.Pretty as P
import Unison.Util.Recursion qualified as Rec
import Unison.Util.Text qualified as Util.Text
import Unison.Var qualified as Var
import UnliftIO qualified
import UnliftIO.Concurrent qualified as UnliftIO

type Term v = Tm.Term v ()

type Type v = Type.Type v ()

-- Note that these annotations are suggestions at best, since in many places codebase refs, intermediate refs, and
-- floated refs are all intermingled.
type CodebaseReference = Reference

-- Note that these annotations are suggestions at best, since in many places codebase refs, intermediate refs, and
-- floated refs are all intermingled.
type IntermediateReference = Reference

-- Note that these annotations are suggestions at best, since in many places codebase refs, intermediate refs, and
-- floated refs are all intermingled.
type FloatedReference = Reference

data Remapping from to = Remap
  { remap :: Map.Map from to,
    backmap :: Map.Map to from
  }

instance (Ord from, Ord to) => Semigroup (Remapping from to) where
  Remap r1 b1 <> Remap r2 b2 = Remap (r1 <> r2) (b1 <> b2)

instance (Ord from, Ord to) => Monoid (Remapping from to) where
  mempty = Remap mempty mempty

data EvalCtx = ECtx
  { dspec :: DataSpec,
    floatRemap :: Remapping CodebaseReference FloatedReference,
    intermedRemap :: Remapping FloatedReference IntermediateReference,
    floatNames :: Map.Map FloatedReference (FloatName Symbol),
    decompTm :: Map.Map Reference (Map.Map Word64 (Term Symbol)),
    ccache :: CCache ()
  }

uncurryDspec :: DataSpec -> Map.Map ConstructorReference Int
uncurryDspec = Map.fromList . concatMap f . Map.toList
  where
    f (r, l) = zipWith (\n c -> (ConstructorReference r n, c)) [0 ..] $ either id id l

cacheContext :: CCache () -> EvalCtx
cacheContext =
  ECtx builtinDataSpec mempty mempty mempty
    . Map.fromList
    $ Map.keys builtinTermNumbering
      <&> \r -> (r, Map.singleton 0 (Tm.ref () r))

baseContext :: JIT -> Bool -> IO EvalCtx
baseContext jit sandboxed = cacheContext <$> baseCCache jit sandboxed

resolveTermRef ::
  CodeLookup Symbol IO () ->
  RF.Reference ->
  IO (Term Symbol)
resolveTermRef _ b@(RF.Builtin _) =
  die [] $ "Unknown builtin term reference: " ++ show b
resolveTermRef cl r@(RF.DerivedId i) =
  getTerm cl i >>= \case
    Nothing -> die [] $ "Unknown term reference: " ++ show r
    Just tm -> pure tm

allocType ::
  EvalCtx ->
  RF.Reference ->
  Either [Int] [Int] ->
  IO EvalCtx
allocType _ b@(RF.Builtin _) _ =
  die [] $ "Unknown builtin type reference: " ++ show b
allocType ctx r cons =
  pure $ ctx {dspec = Map.insert r cons $ dspec ctx}

recursiveDeclDeps ::
  CodeLookup Symbol IO () ->
  Decl Symbol () ->
  -- (type deps, term deps)
  StateT (Set RF.LabeledDependency) IO (Set Reference, Set Reference)
recursiveDeclDeps cl d = do
  seen0 <- get
  let seen = seen0 <> Set.map RF.typeRef deps
  put seen
  let newDeps = Set.filter (\r -> notMember (RF.typeRef r) seen0) deps
  rec <-
    (toList newDeps) & foldMapM \r -> do
      case r of
        RF.DerivedId i ->
          lift (getTypeDeclaration cl i) >>= \case
            Just d -> recursiveDeclDeps cl d
            Nothing -> pure mempty
        _ -> pure mempty
  pure $ (deps, mempty) <> rec
  where
    deps = declTypeDependencies d

categorize :: RF.LabeledDependency -> (Set Reference, Set Reference)
categorize =
  \case
    RF.TypeReference ref -> (Set.singleton ref, mempty)
    RF.ConReference (RF.ConstructorReference ref _conId) _conType -> (Set.singleton ref, mempty)
    RF.TermReference ref -> (mempty, Set.singleton ref)

recursiveTermDeps ::
  CodeLookup Symbol IO () ->
  Term Symbol ->
  -- (type deps, term deps)
  StateT (Set RF.LabeledDependency) IO (Set Reference, Set Reference)
recursiveTermDeps cl tm = do
  seen0 <- get
  let seen = seen0 <> deps
  put seen
  rec <-
    (toList (deps \\ seen0)) & foldMapM \r ->
      case r of
        RF.ConReference (RF.ConstructorReference (RF.DerivedId refId) _conId) _conType -> handleTypeReferenceId refId
        RF.TypeReference (RF.DerivedId refId) -> handleTypeReferenceId refId
        RF.TermReference r -> recursiveRefDeps cl r
        _ -> pure mempty
  pure $ foldMap categorize deps <> rec
  where
    handleTypeReferenceId :: RF.Id -> StateT (Set RF.LabeledDependency) IO (Set Reference, Set Reference)
    handleTypeReferenceId refId =
      lift (getTypeDeclaration cl refId) >>= \case
        Just d -> recursiveDeclDeps cl d
        Nothing -> pure mempty
    deps = Tm.labeledDependencies tm

recursiveRefDeps ::
  CodeLookup Symbol IO () ->
  Reference ->
  StateT (Set RF.LabeledDependency) IO (Set Reference, Set Reference)
recursiveRefDeps cl (RF.DerivedId i) =
  lift (getTerm cl i) >>= \case
    Just tm -> recursiveTermDeps cl tm
    Nothing -> pure mempty
recursiveRefDeps _ _ = pure mempty

recursiveIRefDeps ::
  Map.Map Reference (SuperGroup Reference Symbol) ->
  Set Reference ->
  [Reference] ->
  Set Reference
recursiveIRefDeps cl seen0 rfs = srfs <> foldMap f rfs
  where
    seen = seen0 <> srfs
    srfs = Set.fromList rfs
    f = foldMap (recursiveGroupDeps cl seen) . flip Map.lookup cl

recursiveGroupDeps ::
  Map.Map Reference (SuperGroup Reference Symbol) ->
  Set Reference ->
  SuperGroup Reference Symbol ->
  Set Reference
recursiveGroupDeps cl seen0 grp = deps <> recursiveIRefDeps cl seen depl
  where
    depl = Prelude.filter (`Set.notMember` seen0) $ groupTermLinks grp
    deps = Set.fromList depl
    seen = seen0 <> deps

recursiveIntermedDeps ::
  Map.Map Reference (SuperGroup Reference Symbol) ->
  [Reference] ->
  [(Reference, SuperGroup Reference Symbol)]
recursiveIntermedDeps cl rfs = mapMaybe f $ Set.toList ds
  where
    ds = recursiveIRefDeps cl mempty rfs
    f rf = fmap (rf,) (Map.lookup rf cl)

collectDeps ::
  CodeLookup Symbol IO () ->
  Term Symbol ->
  IO ([(Reference, Either [Int] [Int])], [Reference])
collectDeps cl tm = do
  (tys, tms) <- evalStateT (recursiveTermDeps cl tm) mempty
  (,toList tms) <$> (traverse getDecl (toList tys))
  where
    getDecl ty@(RF.DerivedId i) =
      (ty,) . maybe (Right []) declFields
        <$> getTypeDeclaration cl i
    getDecl r = pure (r, Right [])

collectRefDeps ::
  CodeLookup Symbol IO () ->
  Reference ->
  IO ([(Reference, Either [Int] [Int])], [Reference])
collectRefDeps cl r = do
  tm <- resolveTermRef cl r
  (tyrs, tmrs) <- collectDeps cl tm
  pure (tyrs, r : tmrs)

-- | Walk the transitive type/decl dependencies of a meta-decoded
-- 'Term' using a 'CodeLookup' and produce a 'TypeLookup' that
-- 'Meta.typecheck' can hand to 'MetaC.typecheckTerm'. Mirrors
-- 'Unison.Codebase.typeLookupForDependencies' but reads from the
-- runtime's 'CodeLookup' instead of an SQLite-bound 'Codebase'.
--
-- The walk starts from the labeled dependencies of @tm@, then
-- transitively pulls in: (a) the type of every term reference
-- encountered, (b) the decl of every type/constructor reference
-- encountered, and (c) the type-dependencies of each retrieved
-- type and decl. Builtins are skipped — 'MetaC.typecheckTerm'
-- merges 'Builtin.typeLookup' in separately.
typeLookupForMetaTerm ::
  CodeLookup Symbol IO () ->
  Term Symbol ->
  IO (TL.TypeLookup Symbol ())
typeLookupForMetaTerm cl tm =
  let (initTys, initTms) = foldMap categorize (toList (Tm.labeledDependencies tm))
   in depthFirstAccum initTms initTys mempty
  where
    depthFirstAccum ::
      Set Reference ->
      Set Reference ->
      TL.TypeLookup Symbol () ->
      IO (TL.TypeLookup Symbol ())
    depthFirstAccum tmRefs tyRefs tl0 = do
      tl1 <- foldM goType tl0 (Set.filter (unseenType tl0) tyRefs)
      foldM goTerm tl1 (Set.filter (unseenTerm tl1) tmRefs)

    goTerm tl ref = case ref of
      RF.Builtin _ -> pure tl
      RF.DerivedId i ->
        getTypeOfTerm cl i >>= \case
          Nothing -> pure tl
          Just typ ->
            let z = tl <> TL.TypeLookup (Map.singleton ref typ) mempty mempty
             in depthFirstAccum mempty (Type.dependencies typ) z

    goType tl ref = case ref of
      RF.Builtin _ -> pure tl
      RF.DerivedId i ->
        getTypeDeclaration cl i >>= \case
          Nothing -> pure tl
          Just (Left ed) ->
            let z = tl <> TL.TypeLookup mempty mempty (Map.singleton ref ed)
             in depthFirstAccum mempty (DD.typeDependencies (DD.toDataDecl ed)) z
          Just (Right dd) ->
            let z = tl <> TL.TypeLookup mempty (Map.singleton ref dd) mempty
             in depthFirstAccum mempty (DD.typeDependencies dd) z

    unseenTerm tl r = isNothing (Map.lookup r (TL.typeOfTerms tl))
    unseenType tl r =
      isNothing (Map.lookup r (TL.dataDecls tl))
        && isNothing (Map.lookup r (TL.effectDecls tl))

backrefAdd ::
  Map.Map Reference (Map.Map Word64 (Term Symbol)) ->
  EvalCtx ->
  EvalCtx
backrefAdd m ctx@ECtx {decompTm} =
  ctx {decompTm = m <> decompTm}

remapAdd :: (Ord from, Ord to) => Map.Map from to -> Remapping from to -> Remapping from to
remapAdd m Remap {remap, backmap} =
  Remap {remap = m <> remap, backmap = tm <> backmap}
  where
    tm = Map.fromList . fmap (\(x, y) -> (y, x)) $ Map.toList m

floatRemapAdd :: Map.Map Reference Reference -> EvalCtx -> EvalCtx
floatRemapAdd m ctx@ECtx {floatRemap} =
  ctx {floatRemap = remapAdd m floatRemap}

floatNamesAdd ::
  Map.Map Reference (FloatName Symbol) -> EvalCtx -> EvalCtx
floatNamesAdd m ctx@ECtx {floatNames} =
  ctx {floatNames = Map.union m floatNames}

intermedRemapAdd :: Map.Map Reference Reference -> EvalCtx -> EvalCtx
intermedRemapAdd m ctx@ECtx {intermedRemap} =
  ctx {intermedRemap = remapAdd m intermedRemap}

baseToIntermed :: EvalCtx -> CodebaseReference -> Maybe IntermediateReference
baseToIntermed ctx r = do
  r <- Map.lookup r . remap $ floatRemap ctx
  Map.lookup r . remap $ intermedRemap ctx

-- Runs references through the forward maps to get intermediate
-- references. Works on both base and floated references.
toIntermed :: EvalCtx -> Reference -> IntermediateReference
toIntermed ctx r
  | r <- Map.findWithDefault r r . remap $ floatRemap ctx,
    Just r <- Map.lookup r . remap $ intermedRemap ctx =
      r
toIntermed _ r = r

floatToIntermed :: EvalCtx -> FloatedReference -> Maybe IntermediateReference
floatToIntermed ctx r =
  Map.lookup r . remap $ intermedRemap ctx

intermedToBase :: EvalCtx -> IntermediateReference -> Maybe CodebaseReference
intermedToBase ctx r = do
  r <- Map.lookup r . backmap $ intermedRemap ctx
  Map.lookup r . backmap $ floatRemap ctx

-- Runs references through the backmaps with defaults at all steps.
backmapRef :: EvalCtx -> Reference -> CodebaseReference
backmapRef ctx r0 = r2
  where
    r1 = Map.findWithDefault r0 r0 . backmap $ intermedRemap ctx
    r2 = Map.findWithDefault r1 r1 . backmap $ floatRemap ctx

-- Runs references through the backmaps with defaults at all steps.
maybeBackmapRef :: EvalCtx -> Reference -> Maybe CodebaseReference
maybeBackmapRef ctx r0 = do
  r1 <- Map.lookup r0 . backmap $ intermedRemap ctx
  Map.lookup r1 . backmap $ floatRemap ctx

performRehash ::
  Map.Map Reference (SuperGroup Reference Symbol) ->
  EvalCtx ->
  (EvalCtx, Map Reference Reference, [(Reference, SuperGroup Reference Symbol)])
performRehash rgrp0 ctx =
  (intermedRemapAdd rrefs ctx, rrefs, Map.toList rrgrp)
  where
    frs = remap $ floatRemap ctx
    irs = remap $ intermedRemap ctx
    f b r
      | not b,
        r `Map.notMember` rgrp0,
        r <- Map.findWithDefault r r frs,
        Just r <- Map.lookup r irs =
          r
      | otherwise = r

    (rrefs, rrgrp) =
      case rehashGroups $ fmap (overGroupLinks f) rgrp0 of
        Left (msg, refs) -> error $ unpack msg ++ ": " ++ show refs
        Right p -> p

loadCode ::
  CodeLookup Symbol IO () ->
  PrettyPrintEnv ->
  EvalCtx ->
  [Reference] ->
  IO (EvalCtx, [(Reference, SuperGroup Reference Symbol)])
loadCode cl ppe ctx tmrs = do
  igs <- readTVarIO (intermed $ ccache ctx)
  q <-
    refNumsTm (ccache ctx) <&> \m r -> case r of
      RF.DerivedId {}
        | Just r <- baseToIntermed ctx r -> r `Map.notMember` m
        | Just r <- floatToIntermed ctx r -> r `Map.notMember` m
        | otherwise -> True
      _ -> False
  let (new, old) = L.partition q tmrs
      odeps = recursiveIntermedDeps igs $ toIntermed ctx <$> old
  itms <-
    traverse (\r -> (RF.unsafeId r,) <$> resolveTermRef cl r) new
  let im = Tm.unhashComponent (Map.fromList itms)
      (subvs, fnames, rgrp0, rbkr) = intermediateTerms ppe ctx im
      lubvs r = case Map.lookup r subvs of
        Just r -> r
        Nothing -> error "loadCode: variable missing for float refs"
      vm = Map.mapKeys RF.DerivedId . Map.map (lubvs . fst) $ im
      int b r = if b then r else toIntermed ctx r
      (ctx', _, rgrp) =
        performRehash
          (fmap (overGroupLinks int) rgrp0)
          (floatNamesAdd fnames $ floatRemapAdd vm ctx)
  return (backrefAdd rbkr ctx', rgrp ++ odeps)

loadDeps ::
  CodeLookup Symbol IO () ->
  PrettyPrintEnv ->
  EvalCtx ->
  [(Reference, Either [Int] [Int])] ->
  [Reference] ->
  IO (EvalCtx, [(Reference, Code Reference)])
loadDeps cl ppe ctx tyrs tmrs = do
  let cc = ccache ctx
  sand <- readTVarIO (sandbox cc)
  p <-
    refNumsTy cc <&> \m (r, _) -> case r of
      RF.DerivedId {} ->
        r `Map.notMember` dspec ctx
          || r `Map.notMember` m
      _ -> False
  ctx <- foldM (uncurry . allocType) ctx $ Prelude.filter p tyrs
  let tyAdd = Set.fromList $ fst <$> tyrs
  (ctx', rgrp) <- loadCode cl ppe ctx tmrs
  crgrp <- traverse (checkCacheability cl ctx') rgrp
  recordNames ctx' ppe (fst <$> rgrp)
  (ctx', crgrp) <$ cacheAdd0 tyAdd crgrp (expandSandbox sand rgrp) cc

-- | The codebase's names for loaded groups, kept in the cache
-- ('combNames'): the last segment of a term's name, or a lifted lambda's
-- name, as `ir.optimized` shows them. A group with no name is left out.
recordNames :: EvalCtx -> PrettyPrintEnv -> [Reference] -> IO ()
recordNames ctx ppe rs = do
  specs <- readTVarIO (specializations (ccache ctx))
  let nameOf r = case combName (irNames specs ctx ppe) r of
        Right hq -> Name.toText . Name.unqualified <$> HQ'.toName hq
        Left float -> Just . P.toPlain 80 $ syntaxToColor float
  atomically . modifyTVar' (combNames (ccache ctx)) $ \m ->
    foldl' (\m' (r, n) -> Map.insert r n m') m [(r, n) | r <- rs, Just n <- [nameOf r]]

checkCacheability ::
  CodeLookup Symbol IO () ->
  EvalCtx ->
  (IntermediateReference, SuperGroup Reference Symbol) ->
  IO (IntermediateReference, Code Reference)
checkCacheability cl ctx (r, sg) =
  getTermType mayCodebaseRef >>= \case
    -- A term's result is cacheable iff it has no arrows in its type,
    -- this is sufficient since top-level definitions can't have effects without a delay.
    Just typ
      | not (Rec.cata hasArrows typ) ->
          pure (r, CodeRep sg Cacheable)
    _ -> pure (r, CodeRep sg Uncacheable)
  where
    mayCodebaseRef :: Maybe CodebaseReference
    mayCodebaseRef = maybeBackmapRef ctx r
    getTermType :: Maybe CodebaseReference -> IO (Maybe (Type Symbol))
    getTermType = \case
      Just (RF.DerivedId i) ->
        getTypeOfTerm cl i >>= \case
          Just t -> pure $ Just t
          Nothing -> pure Nothing
      Just (RF.Builtin {}) -> pure $ Nothing
      Nothing -> pure Nothing
    hasArrows :: Type.TypeF v a Bool -> Bool
    hasArrows abt = case ABT.out' abt of
      (ABT.Tm f) -> case f of
        Type.Arrow _ _ -> True
        Type.ImplicitArrow _ _ -> True
        other -> or other
      t -> or t

-- | The decompiler, given the specializations made so far: read them
-- after the evaluation that produced the value, which is what adds to
-- them.
decompileCtx ::
  Specializations -> EnumMap Word64 Reference -> EvalCtx -> Val -> DecompResult Symbol
decompileCtx specs crs ctx val =
  decompile (`Map.lookup` specs) ib (backReferenceTm crs fr ir dt) val
  where
    ib = intermedToBase ctx
    fr = floatRemap ctx
    ir = intermedRemap ctx
    dt = decompTm ctx

interpEvalDirect ::
  ActiveThreads ->
  IO () ->
  IORef EvalCtx ->
  Maybe ProfileComm ->
  CodeLookup Symbol IO () ->
  Maybe (CR.MetaCallbacks Symbol) ->
  PrettyPrintEnv ->
  Term Symbol ->
  IO (Either Error (Response DecompError, Term Symbol))
interpEvalDirect activeThreads cleanupThreads ctxVar prof cl metaPut ppe tm =
  catchErrors $ do
    ctx0 <- readIORef ctxVar
    -- Loading the batch pre-evaluates top-level constants
    -- through the cache (preEvalTopLevelConstants) before
    -- evalInContext installs the EvalCtx-aware callbacks, so
    -- install the pure static callbacks first: pure primops
    -- called from constants (Meta.linkRef and Meta.normalize
    -- in literal provider helpers) must already work there,
    -- in sandboxed evaluations as well as ordinary ones.
    let ctx = ctx0 {ccache = (ccache ctx0) {metaCallbacks = staticMetaCallbacks}}
    (tyrs, tmrs) <- collectDeps cl tm
    (ctx, _) <- loadDeps cl ppe ctx tyrs tmrs
    (ctx, _, init) <- prepareEvaluation ppe tm ctx
    initw <- refNumTm (ccache ctx) init
    writeIORef ctxVar ctx
    evalInContext ppe cl metaPut ctx prof activeThreads initw
      `UnliftIO.finally` cleanupThreads

profileEval ::
  ActiveThreads ->
  IO () ->
  IORef EvalCtx ->
  CodeLookup Symbol IO () ->
  Maybe (CR.MetaCallbacks Symbol) ->
  PrettyPrintEnv ->
  Maybe String ->
  Term Symbol ->
  IO (Either Error (Response DecompError, Term Symbol))
profileEval actThr cleanThr ctxVar cl metaPut ppe mout tm = do
  prof <- spawnProfiler
  result <-
    interpEvalDirect actThr cleanThr ctxVar (Just prof) cl metaPut ppe tm
  case result of
    Left err -> pure $ Left err
    Right (errs, tmr) -> case prof of
      PC _ finish getProf -> do
        finish
        ectx <- readIORef ctxVar
        let fnames = Map.map (prettyFloatName ppe) (floatNames ectx)
        pout <- backReferenceProfile ectx <$> getProf
        case mout of
          Just loc
            | ticky $ takeExtension loc -> do
                let (comp, wake) = foldedProfile ppe fnames pout
                writeUtf8 loc comp
                writeUtf8 (loc <.> "wakeup") wake
                pure $ Right (errs, tmr)
            | otherwise -> do
                let (comp, wake) = fullProfile ppe fnames pout
                writeUtf8 loc $ toPlain 0 comp
                writeUtf8 (loc <.> "wakeup") $ toPlain 0 wake
                pure $ Right (errs, tmr)
          Nothing ->
            pure $ Right (errs <> Profile (miniProfile ppe fnames pout), tmr)
  where
    ticky ".ticks" = True
    ticky ".folded" = True
    ticky _ = False

    backReferenceProfile (ECtx {..}) (Prof tot tr refs) =
      Prof tot tr (f <$> refs)
      where
        f r = fromMaybe r $ backReference floatRemap intermedRemap r

interpEval ::
  ActiveThreads ->
  IO () ->
  IORef EvalCtx ->
  CodeLookup Symbol IO () ->
  Maybe (CR.MetaCallbacks Symbol) ->
  PrettyPrintEnv ->
  ProfileSpec ->
  Term Symbol ->
  IO (Either Error (Response DecompError, Term Symbol))
interpEval actThr cleanThr ctxVar cl metaPut ppe spec tm = do
  r <- case spec of
    NoProf ->
      interpEvalDirect actThr cleanThr ctxVar Nothing cl metaPut ppe tm
    MiniProf -> profileEval actThr cleanThr ctxVar cl metaPut ppe Nothing tm
    FullProf file -> profileEval actThr cleanThr ctxVar cl metaPut ppe (Just file) tm
  -- nothing calls the runtime's `terminate`, so JIT statistics are printed here
  ctx <- readIORef ctxVar
  printJITStats (jit (ccache ctx))
  pure r

interpCompile ::
  IORef EvalCtx ->
  CompileOpts ->
  CodeLookup Symbol IO () ->
  PrettyPrintEnv ->
  Reference ->
  FilePath ->
  IO (Maybe Error)
interpCompile ctxVar _copts cl ppe rf path = tryM $ do
  ctx <- readIORef ctxVar
  (tyrs, tmrs) <- collectRefDeps cl rf
  (ctx, _) <- loadDeps cl ppe ctx tyrs tmrs
  let cc = ccache ctx
      lk m = flip Map.lookup m =<< baseToIntermed ctx rf
  Just w <- lk <$> readTVarIO (refTm cc)
  let combIx = CIx rf w 0
  sto@(SCache _ _ _ _ _ trs _ _ _ _ _ _ _ _ _) <- standalone cc w
  BU.writeFile path . putCompiled $
    Compiled
      { compiledVersion = runtimeVersion,
        compiledMain = RF.showShort 8 rf,
        compiledEntry = combIx,
        compiledCode = sto,
        compiledConstructorNames = constructorNames ppe (dspec ctx) (toList trs)
      }

-- | The intermediate code of a term, shown (`ir` and `ir.optimized` in ucm).
--
-- A term becomes several groups of intermediate code: one for each term of
-- its cycle, and one for each lambda lifted out of them. The term is loaded
-- as for evaluation, and those groups are read back from the cache: each
-- group of the cycle, then the lifted lambdas it refers to, transitively.
-- A lifted lambda is a group whose reference maps back to no codebase term.
--
-- The cache holds code as it was before optimization, and what loading
-- does to it depends on the batch loaded with it: the inlining uses what
-- is known of the code loaded before, and the rewrites of
-- Unison.Runtime.MCode.Explode take their call patterns and returned
-- products from the batch. `ir.optimized` shows the code as loading the
-- term and all its dependencies together makes it, as a fresh ucm does:
-- the batch is these groups and their dependencies, made by `loadBatch`,
-- which 'cacheAdd0' loads with, from the cache's optimization information
-- less the batch's own entries, and each group shown as the emitter gets
-- it ('rewrittenLambdas', which 'emitCombs' emits). Code loaded in some
-- other batch, after its dependencies, can come out differently.
interpIntermediate ::
  IORef EvalCtx ->
  CodeLookup Symbol IO () ->
  PrettyPrintEnv ->
  Bool ->
  Reference ->
  IO (Either Error (Pretty ColorText))
interpIntermediate ctxVar cl ppe optimized rf = catchErrors $ case rf of
  RF.Builtin _
    | Just w <- Map.lookup rf builtinTermNumbering,
      Just sn <- EC.lookup w numberedTermLookup ->
        pure . Right . syntaxToColor $
          prettyIRGroup names0 rf (Rec [] sn)
    | otherwise -> die [] $ "Unknown builtin term reference: " ++ show rf
  RF.DerivedId rid -> do
    ctx0 <- readIORef ctxVar
    (tyrs, tmrs) <- collectRefDeps cl rf
    (ctx, _) <- loadDeps cl ppe ctx0 tyrs tmrs
    writeIORef ctxVar ctx
    let cc = ccache ctx
    igs <- readTVarIO (intermed cc)
    (arities, inls) <- readTVarIO (optInfos cc)
    specs <- readTVarIO (specializations cc)
    let cycleRefs =
          Set.toList . Set.fromList $
            [r | r@(RF.DerivedId i) <- tmrs, RF.idToHash i == RF.idToHash rid]
        entries = toIntermed ctx <$> cycleRefs
        isLifted r = case r of
          RF.DerivedId _ -> isNothing (intermedToBase ctx r) && Map.member r igs
          _ -> False
        -- each entry, then the lifted lambdas reachable from it not yet shown
        order = reverse . snd $ foldl' visit (Set.empty, []) entries
        visit acc@(seen, out) r
          | Set.member r seen = acc
          | Just g <- Map.lookup r igs =
              foldl' visit (Set.insert r seen, r : out) $
                Prelude.filter isLifted (groupTermLinks g)
          | otherwise = acc
        shown = Map.fromList [(r, g) | r <- order, Just g <- [Map.lookup r igs]]
        -- the batch a fresh load of the term makes: it and its dependencies
        batch = Map.fromList (recursiveIntermedDeps igs (Map.keys shown))
        keys = Map.keysSet batch
        LoadedBatch opt _ rewrites =
          loadBatch (arities `Map.withoutKeys` keys, inls `Map.withoutKeys` keys) igs batch
        pretty r g
          | optimized,
            og@(Rec ogrp _) <- Map.findWithDefault g r opt =
              -- the optimized group's local functions: optimization adds
              -- some (an affine handler's matcher)
              prettyIRCombs names r (fst <$> ogrp) (rewrittenLambdas rewrites r og)
          | otherwise = prettyIRGroup names r g
        names = irNames specs ctx ppe
    pure . Right . syntaxToColor . P.linesSpaced $
      [pretty r g | r <- order, Just g <- [Map.lookup r shown]]
  where
    names0 = IRNames {combName = Right . termName ppe . RF.Ref, ppe, localName = \_ _ -> Nothing}

-- | The names `ir.optimized` and @runtime.ir@ give the code: a group by
-- the codebase term it came from, a lifted lambda by the name of its
-- float, a group @specialize@ generated by the name of the function it is
-- a specialization of (@f.specialized#hash@, the hash being the generated
-- group's), and anything else by its hash.
irNames :: Specializations -> EvalCtx -> PrettyPrintEnv -> IRNames
irNames specs ctx ppe = IRNames {combName = refName, ppe, localName = \_ _ -> Nothing}
  where
    refName r
      | Just (CIx o _ _, _, _) <- Map.lookup r specs =
          Left $
            either id prettyHashQualified (refName o)
              <> ".specialized"
              <> prettyHashQualified (termName ppe (RF.Ref r))
      | Just b <- intermedToBase ctx r = Right . termName ppe $ RF.Ref b
      | Just f <- Map.lookup r . backmap $ intermedRemap ctx,
        Just fn <- Map.lookup f (floatNames ctx) =
          Left $ prettyFloatNameSyntax ppe fn
      | otherwise = Right . termName ppe $ RF.Ref r

-- | @runtime.ir@'s printer: `ir.optimized`'s, with the codebase's names,
-- and values decompiled.
--
-- A closure of a recursive definition is shown by the definition's name
-- (@specialize fac 3@), not as a lambda with its body.
irPrinterFor :: EvalCtx -> PrettyPrintEnv -> EnumMap Word64 Reference -> IRPrinter
irPrinterFor ctx ppe crs = IRPrinter combs value
  where
    combs specs r locals cmbs =
      Text.unpack . P.toPlain 80 . syntaxToColor $ prettyIRCombs (irNames specs ctx ppe) r locals cmbs
    top = backReferenceTm crs (floatRemap ctx) (intermedRemap ctx) (decompTm ctx)
    -- the codebase's reference of a combinator, if its definition refers
    -- to itself
    recursive c = do
      r <- EC.lookup c crs >>= backReference (floatRemap ctx) (intermedRemap ctx)
      t <- top c 0
      r <$ guard (not (null (ABT.find (refersTo r) t)))
    refersTo r = \case
      Tm.Ref' r' | r' == r -> ABT.Found ()
      _ -> ABT.Continue
    byName c i
      | i == 0, Just r <- recursive c = Just (Tm.ref () r)
      | otherwise = top c i
    value specs v = case decompile (`Map.lookup` specs) (intermedToBase ctx) byName v of
      (errs, t) | null errs -> Just . Text.unpack . P.toPlain 80 $ pretty ppe t
      _ -> Nothing

-- | The names the codebase gives the constructors of these types, for a
-- compiled program to print its values with (unisonrt).
constructorNames :: PrettyPrintEnv -> DataSpec -> [Reference] -> Map Reference [Text]
constructorNames ppe spec rs =
  Map.fromList
    [ (r, [name ct r i | i <- [0 .. length cons - 1]])
    | r <- rs,
      Just e <- [Map.lookup r spec],
      let (ct, cons) = either (CT.Effect,) (CT.Data,) e
    ]
  where
    name ct r i = HQ.toText . termName ppe $ RF.Con (ConstructorReference r (fromIntegral i)) ct

backrefLifted ::
  Reference ->
  Term Symbol ->
  [(Reference, Term Symbol)] ->
  Map.Map Reference (Map.Map Word64 (Term Symbol))
backrefLifted ref (Tm.Ann' tm _) dcmp = backrefLifted ref tm dcmp
backrefLifted ref tm dcmp =
  Map.fromList . (fmap . fmap) (Map.singleton 0) $ (ref, tm) : dcmp

intermediateTerms ::
  (HasCallStack) =>
  PrettyPrintEnv ->
  EvalCtx ->
  Map RF.Id (Symbol, Term Symbol) ->
  ( Map.Map Symbol Reference,
    Map.Map Reference (FloatName Symbol),
    Map.Map Reference (SuperGroup Reference Symbol),
    Map.Map Reference (Map.Map Word64 (Term Symbol))
  )
intermediateTerms ppe ctx rtms =
  case normalizeGroup ctx orig (Map.elems rtms) of
    (subvs, fnames, cmbs, dcmp) ->
      (subvs, fnames, Map.mapWithKey f cmbs, Map.map (Map.singleton 0) dcmp)
      where
        f ref =
          superNormalize
            . splitPatterns ctx.dspec
            . addDefaultCases tmName
          where
            tmName = HQ.toText . termName ppe $ RF.Ref ref
  where
    orig =
      Map.fromList
        . fmap (\(x, y) -> (y, RF.DerivedId x))
        . Map.toList
        $ Map.map fst rtms

normalizeTerm ::
  EvalCtx ->
  Term Symbol ->
  ( Reference,
    Map Reference Reference,
    Map Reference (FloatName Symbol),
    Map Reference (Term Symbol),
    Map Reference (Map.Map Word64 (Term Symbol))
  )
normalizeTerm ctx tm =
  absorb
    . lamLift orig
    . saturate (uncurryDspec $ dspec ctx)
    . inlineAlias
    $ tm
  where
    orig
      | Tm.LetRecNamed' bs _ <- tm =
          fmap (RF.DerivedId . fst)
            . snd {- We can ignore the hashing warnings in the runtime, they're not relevant. -}
            . Hashing.hashTermComponentsWithoutTypes
            $ Map.fromList bs
      | otherwise = mempty
    absorb (ll, frem, fnames, bs, dcmp) =
      let ref = RF.DerivedId $ Hashing.hashClosedTerm ll
       in (ref, frem, fnames, Map.fromList $ (ref, ll) : bs, backrefLifted ref tm dcmp)

normalizeGroup ::
  EvalCtx ->
  Map Symbol Reference ->
  [(Symbol, Term Symbol)] ->
  ( Map Symbol Reference,
    Map Reference (FloatName Symbol),
    Map Reference (Term Symbol),
    Map Reference (Term Symbol)
  )
normalizeGroup ctx orig gr0 = case lamLiftGroup orig gr of
  (subvis, fnames, cmbs, dcmp) ->
    let subvs = (fmap . fmap) RF.DerivedId subvis
        subrs = Map.fromList $ mapMaybe f subvs
     in ( Map.fromList subvs,
          Map.fromList fnames,
          Map.fromList $
            (fmap . fmap) (Tm.updateDependencies subrs mempty) cmbs,
          Map.fromList dcmp
        )
  where
    gr = fmap (saturate (uncurryDspec $ dspec ctx) . inlineAlias) <$> gr0
    f (v, r) = (,RF.Ref r) . RF.Ref <$> Map.lookup v orig

intermediateTerm ::
  (HasCallStack) =>
  PrettyPrintEnv ->
  EvalCtx ->
  Term Symbol ->
  ( Reference,
    Map.Map Reference Reference,
    Map.Map Reference (FloatName Symbol),
    Map.Map Reference (SuperGroup Reference Symbol),
    Map.Map Reference (Map.Map Word64 (Term Symbol))
  )
intermediateTerm ppe ctx tm =
  case normalizeTerm ctx tm of
    (ref, frem, fnames, cmbs, dcmp) ->
      (ref, frem, fnames, fmap f cmbs, dcmp)
      where
        tmName = HQ.toText . termName ppe $ RF.Ref ref
        f =
          superNormalize
            . splitPatterns ctx.dspec
            . addDefaultCases tmName

prepareEvaluation ::
  (HasCallStack) =>
  PrettyPrintEnv ->
  Term Symbol ->
  EvalCtx ->
  IO (EvalCtx, [(Reference, Code Reference)], Reference)
prepareEvaluation ppe tm ctx = do
  missing <- cacheAdd rcode (ccache ctx')
  when (not . null $ missing) . fail $
    reportBug "E029347" $
      "Error in prepareEvaluation, cache is missing: " <> show missing
  pure (backrefAdd rbkr ctx', rcode, rmn)
  where
    uncacheable g = CodeRep g Uncacheable
    (rmn0, frem, fnames, rgrp0, rbkr) = intermediateTerm ppe ctx tm
    int b r
      | b || Map.member r rgrp0 = r
      | otherwise = toIntermed ctx r
    (ctx', rrefs, rgrp) =
      performRehash
        ((fmap . overGroupLinks) int $ rgrp0)
        (floatNamesAdd fnames $ floatRemapAdd frem ctx)
    rcode = second uncacheable <$> rgrp
    rmn = case Map.lookup rmn0 rrefs of
      Just r -> r
      Nothing -> error "prepareEvaluation: could not remap main ref"

watchHook :: IORef Val -> XStack -> IO ()
watchHook r xstk = boxSlot (packXStack xstk) 0 >>= writeIORef r

backReferenceTm ::
  EnumMap Word64 Reference ->
  Remapping CodebaseReference FloatedReference ->
  Remapping FloatedReference IntermediateReference ->
  Map.Map CodebaseReference (Map.Map Word64 (Term Symbol)) ->
  Word64 ->
  Word64 ->
  Maybe (Term Symbol)
backReferenceTm ws frs irs dcm c i = do
  r <- EC.lookup c ws
  r <- backReference frs irs r
  -- look up original ref in decompile info
  bs <- Map.lookup r dcm
  Map.lookup i bs

backReference ::
  Remapping CodebaseReference FloatedReference ->
  Remapping FloatedReference IntermediateReference ->
  Reference ->
  Maybe Reference
backReference frs irs r = do
  -- backmap from function replacements
  r <- pure $ Map.findWithDefault r r functionUnreplacements
  -- backmap intermediate ref to floated ref
  r <- Map.lookup r (backmap irs)
  -- backmap floated ref to original ref
  pure $ Map.findWithDefault r r (backmap frs)

evalInContext ::
  PrettyPrintEnv ->
  CodeLookup Symbol IO () ->
  Maybe (CR.MetaCallbacks Symbol) ->
  EvalCtx ->
  Maybe ProfileComm ->
  ActiveThreads ->
  Word64 ->
  IO (Either Error (Response DecompError, Term Symbol))
evalInContext ppe cl metaPut ctx prof activeThreads w = do
  r <- newIORef (boxedVal BlackHole)
  crs <- readTVarIO (combRefs $ ccache ctx)
  metaCtx <- newMVar ctx
  let hook = watchHook r
      irPrinter = irPrinterFor ctx ppe crs
      mkResponse errs =
        if Set.null errs
          then EmptyResponse
          else DecompErrs $ toList errs

      -- a runtime error, and what it is turned into once the
      -- specializations the evaluation made can be read
      caught e =
        (\re decom -> RuntimeExn (pure (ppe, backmapRef ctx, decom)) re) <$> fromException e
          <|> (\panic decom -> RuntimePanic ppe decom panic) <$> fromException e

      debugText specs fancy val = case decompileCtx specs crs ctx val of
        (errs, dv)
          | null errs ->
              SimpleTrace . debugTextFormat fancy $ pretty ppe dv
          | otherwise ->
              MsgTrace
                (debugTextFormat fancy $ tabulateErrors errs)
                (show val)
                (debugTextFormat fancy $ pretty ppe dv)

      -- Use the same EvalCtx-aware decompile machinery as the
      -- display path (debugText / exception reporting / Debug.toText)
      -- and then re-shape the result into a runtime closure of
      -- meta.Term meta.TermF for our user code to pattern-match on.
      metaDecom :: Val -> IO Val
      metaDecom val = do
        specs <- readTVarIO (specializations (ccache ctx))
        pure . MetaDecomp.convertTerm . snd $ decompileCtx specs crs ctx val
      -- Preparing a quote adds both executable code and the backreferences
      -- needed to decompile its closures. Keep them together across concurrent
      -- Meta.run and Meta.store calls within this evaluation.
      prepareMeta tm = do
        (tyrs, tmrs) <- collectDeps cl tm
        modifyMVar metaCtx $ \current -> do
          (loaded, _) <- loadDeps cl ppe current tyrs tmrs
          (prepared, _, mainRef) <- prepareEvaluation ppe tm loaded
          pure (prepared, mainRef)

      metaEvalF (Left err) = pure (metaLeftText err)
      metaEvalF (Right val) = do
        current <- readMVar metaCtx
        refs <- readTVarIO (combRefs (ccache current))
        specs <- readTVarIO (specializations (ccache current))
        pure $ case decompileCtx specs refs current val of
          (errs, tm)
            | null errs -> metaRight (MetaDecomp.convertTerm tm)
            | otherwise -> metaLeftText "Meta.eval: cannot decompile result"

      checkMeta :: Val -> IO (Either Text (Term Symbol, Type Symbol))
      checkMeta val = case MetaC.compileTerm val of
        Left err -> pure (Left err)
        Right tm -> do
          extraTL <- typeLookupForMetaTerm cl tm
          pure ((tm,) <$> MetaC.typecheckTerm extraTL tm)
      metaTC val = either metaLeftText (metaRight . MetaDecomp.typeTermVal . snd) <$> checkMeta val
      metaRun val = checkMeta val >>= traverse (prepareMeta . fst)
      -- Decode a Link.Term Val into a Referent, look up the term's
      -- source via the runtime's CodeLookup, and return
      -- Optional (meta.Term meta.TermF). Builtin references and
      -- constructor referents return None — neither has a source
      -- term to hand back.
      metaLoadF :: Val -> IO Val
      metaLoadF = \case
        BoxedVal (Foreign (WrapReferent (RF.Ref r))) ->
          -- The Referent embedded in a Link.Term at runtime may be an
          -- intermediate (rehashed) reference produced by
          -- prepareEvaluation. Backmap through the EvalCtx's float +
          -- intermediate remaps to recover the codebase Reference.Id
          -- before consulting the CodeLookup.
          case backmapRef ctx r of
            RF.DerivedId i ->
              getTerm cl i >>= \case
                Nothing -> pure metaNone
                Just tm -> pure (metaSome (MetaDecomp.convertTerm tm))
            RF.Builtin _ -> pure metaNone
        _ -> pure metaNone
      -- Decode a meta.Term meta.TermF Val, typecheck it against the
      -- codebase via 'typeLookupForMetaTerm', hash the source term,
      -- and persist (Reference.Id, Term, Type) through the
      -- 'MetaPutTerm' callback wired up by the caller. Return
      -- Either Text Link.Term: Left if decode or typecheck fail or
      -- no codebase callback is installed (e.g. headless runtime),
      -- Right with the new hash's Link.Term on success.
      metaStoreF :: Val -> IO Val
      metaStoreF val = case CR.metaPutTerm <$> metaPut of
        Nothing ->
          pure (metaLeftText "Meta.store: no codebase write callback available")
        Just put ->
          checkMeta val >>= \case
            Left err -> pure (metaLeftText err)
            Right (tm, ty) -> do
              -- Use the same typed component and annotated source as ordinary definitions.
              let single = Map.singleton (Var.named "generated") (tm, ty, ())
              case Hashing.hashTermComponents single of
                ([], (Map.elems -> [(rid, source, checkedTy, ())])) -> do
                  put rid source checkedTy
                  mainRef <- prepareMeta tm
                  w <- refNumTm (ccache ctx) mainRef
                  let codebaseRef = RF.DerivedId rid
                  atomically $
                    modifyTVar' (refTm (ccache ctx)) (Map.insert codebaseRef w)
                  pure (metaRight (BoxedVal (Foreign (WrapReferent (RF.Ref codebaseRef)))))
                _ -> pure (metaLeftText "Meta.store: unable to hash the checked definition")
      -- Decode a meta.Reference Val, look up the type declaration in
      -- the codebase via CodeLookup, and return Optional (List
      -- (meta.ConstructorReference, Nat)). The Nat is the field
      -- arity of the corresponding constructor.
      metaDataDeclShapeF :: Val -> IO Val
      metaDataDeclShapeF val = case MetaC.decodeReference val of
        Left _ -> pure metaNone
        Right (RF.Builtin _) -> pure metaNone
        Right r@(RF.DerivedId i) ->
          getTypeDeclaration cl i >>= \case
            Nothing -> pure metaNone
            Just decl ->
              let dataDecl = DD.asDataDecl decl
                  ctorTypes = DD.constructorTypes dataDecl
                  ctorVals =
                    zipWith
                      (\cid ty -> ctorRefShape r (fromIntegral cid) ty)
                      [0 :: Int ..]
                      ctorTypes
                  listVal =
                    BoxedVal (ListC (USeq.fromList ctorVals))
               in pure (metaSome listVal)
      -- Extract the underlying Reference from a Link.Term Val and
      -- encode it as a meta.Reference. Pure: no codebase access.
      metaLinkRefF :: Val -> IO Val
      metaLinkRefF = \case
        BoxedVal (Foreign (WrapReferent (RF.Ref r))) ->
          -- Backmap through the EvalCtx's float/intermediate remaps —
          -- the Referent embedded in a runtime Link.Term may carry the
          -- intermediate (post-ANF) hash, but downstream Meta.typecheck
          -- / Meta.eval consumers need the codebase hash.
          pure (encodeMetaReference (backmapRef ctx r))
        _ -> pure (encodeMetaReference (RF.Builtin "Meta.linkRef: bad input"))
      -- Queue a Meta.alias.term action by handing the Reference (after
      -- backmap-through-intermediate-hash) and the destination name
      -- Text to the metaAliasTerm callback wired up by the caller.
      -- Returns Unit. If no callback is installed (headless runtime),
      -- silently no-ops.
      metaUnitV :: Val
      metaUnitV = BoxedVal (Enum TT.unitTag)
      metaAliasTermF :: Val -> Val -> IO Val
      metaAliasTermF refVal nameVal = case (refVal, nameVal) of
        ( BoxedVal (Foreign (WrapReferent (RF.Ref r))),
          BoxedVal (TextC name)
          ) -> do
            case metaPut of
              Nothing -> pure ()
              Just cb -> CR.metaAliasTerm cb (backmapRef ctx r) (Util.Text.toText name)
            pure metaUnitV
        _ -> pure metaUnitV
      -- Like metaAliasTermF but for Link.Type. The runtime
      -- representation of a Link.Type is WrapReference (a TypeReference
      -- isn't necessarily backed by a Referent).
      metaAliasTypeF :: Val -> Val -> IO Val
      metaAliasTypeF refVal nameVal = case (refVal, nameVal) of
        ( BoxedVal (Foreign (WrapReference r)),
          BoxedVal (TextC name)
          ) -> do
            case metaPut of
              Nothing -> pure ()
              Just cb -> CR.metaAliasType cb (backmapRef ctx r) (Util.Text.toText name)
            pure metaUnitV
        _ -> pure metaUnitV
      metaDeleteTermF :: Val -> IO Val
      metaDeleteTermF nameVal = case nameVal of
        BoxedVal (TextC name) -> do
          case metaPut of
            Nothing -> pure ()
            Just cb -> CR.metaDeleteTerm cb (Util.Text.toText name)
          pure metaUnitV
        _ -> pure metaUnitV
      metaMoveTermF :: Val -> Val -> IO Val
      metaMoveTermF oldVal newVal = case (oldVal, newVal) of
        ( BoxedVal (TextC oldName),
          BoxedVal (TextC newName)
          ) -> do
            case metaPut of
              Nothing -> pure ()
              Just cb -> CR.metaMoveTerm cb (Util.Text.toText oldName) (Util.Text.toText newName)
            pure metaUnitV
        _ -> pure metaUnitV
      -- Read-only: resolve a Text name in the current namespace to a
      -- single term reference. Returns @Optional Link.Term@.
      metaLookupF :: Val -> IO Val
      metaLookupF = \case
        BoxedVal (TextC name) -> case metaPut of
          Nothing -> pure metaNone
          Just cb -> do
            mRef <- CR.metaLookupTerm cb (Util.Text.toText name)
            case mRef of
              Nothing -> pure metaNone
              Just r -> pure (metaSome (BoxedVal (Foreign (WrapReferent (RF.Ref r)))))
        _ -> pure metaNone
      -- Read-only: list direct dependents of the given Link.Term as
      -- a list of Link.Terms.
      metaDependentsF :: Val -> IO Val
      metaDependentsF = \case
        BoxedVal (Foreign (WrapReferent (RF.Ref r))) -> case metaPut of
          Nothing -> pure (BoxedVal (ListC mempty))
          Just cb -> do
            deps <- CR.metaDependents cb (backmapRef ctx r)
            let toLink ref =
                  BoxedVal (Foreign (WrapReferent (RF.Ref ref)))
            pure (BoxedVal (ListC (USeq.fromList (toLink <$> deps))))
        _ -> pure (BoxedVal (ListC mempty))

      callbacks =
        MetaCallbacksRT
          { metaDecompile = metaDecom,
            metaTypecheck = metaTC,
            metaNormalize = either metaLeftText (metaRight . MetaDecomp.convertTerm) . MetaC.compileTerm,
            metaPrepare = metaRun,
            metaEval = metaEvalF,
            metaLoad = metaLoadF,
            metaStore = metaStoreF,
            metaDataDeclShape = metaDataDeclShapeF,
            metaLinkRef = metaLinkRefF,
            metaAliasTerm = metaAliasTermF,
            metaAliasType = metaAliasTypeF,
            metaDeleteTerm = metaDeleteTermF,
            metaMoveTerm = metaMoveTermF,
            metaLookup = metaLookupF,
            metaDependents = metaDependentsF
          }
  outcome <-
    tryJust caught $
      maybe
        (apply0 (Just hook) (ccache ctx) {tracer = debugText, irPrinter, metaCallbacks = callbacks} activeThreads w)
        (\pc -> apply0 (Just hook) (ccache ctx) {tracer = debugText, irPrinter, metaCallbacks = callbacks, profiler = pc} activeThreads w)
        prof
  specs <- readTVarIO (specializations (ccache ctx))
  let decom = decompileCtx specs crs ctx
  case outcome of
    Left failed -> pure (Left (failed decom))
    Right () -> Right . first mkResponse . decom <$> readIORef r

-- | Pure 'Meta.linkRef' without EvalCtx backmapping, for
-- pre-evaluation of top-level constants (see
-- 'staticMetaCallbacks'). The identity backmap is exact for
-- references that are already codebase references, but a
-- termLink of a user term inside a constant carries its
-- intermediate hash here rather than the canonical hash
-- produced during evaluation proper, so consumers must not
-- assume the two references compare equal.
metaLinkRefPure :: Val -> IO Val
metaLinkRefPure = \case
  BoxedVal (Foreign (WrapReferent (RF.Ref r))) -> pure (encodeMetaReference r)
  _ -> pure (encodeMetaReference (RF.Builtin "Meta.linkRef: bad input"))

-- | The pure Meta callbacks, installed on the cache before
-- evaluation proper (see 'interpEvalDirect'): batch loading
-- pre-evaluates top-level constants through the cache before
-- 'evalInContext' installs its EvalCtx-aware callbacks, and
-- pure primops called from those constants must work there.
-- All other callbacks keep the stub behaviour until
-- 'evalInContext' replaces the whole record.
staticMetaCallbacks :: MetaCallbacksRT
staticMetaCallbacks =
  noMetaCallbacks
    { metaNormalize = either metaLeftText (metaRight . MetaDecomp.convertTerm) . MetaC.compileTerm,
      metaLinkRef = metaLinkRefPure
    }

-- | @Left t@ as a runtime @Either Text x@ closure.
metaLeftText :: Text -> Val
metaLeftText t =
  BoxedVal (Data1 TT.leftTag (BoxedVal (TextC (Util.Text.fromText t))))

-- | @None@ as a runtime @Optional x@ closure.
metaNone :: Val
metaNone = BoxedVal (Enum TT.noneTag)

-- | @Some x@ as a runtime @Optional x@ closure.
metaSome :: Val -> Val
metaSome v = BoxedVal (Data1 TT.someTag v)

-- | @Right x@ as a runtime @Either Text x@ closure (single payload).
metaRight :: Val -> Val
metaRight v = BoxedVal (Data1 TT.rightTag v)

-- | Build a runtime @(meta.ConstructorReference, [meta.Term meta.TypeF])@
-- tuple Val. The first component is the constructor ref; the second
-- is the list of its field types (encoded as meta.Term meta.TypeF
-- via MetaDecomp.typeTermVal). Tuples in Unison are encoded as
-- nested pairs terminated by Unit.
ctorRefShape :: Reference -> Word64 -> Type.Type Symbol () -> Val
ctorRefShape tyRef cid ctorTy =
  let unitVal = BoxedVal (Enum TT.unitTag)
      tyRefVal = encodeMetaReference tyRef
      ctorRefVal =
        BoxedVal
          ( Data2
              TT.metaConstructorReferenceTag
              tyRefVal
              (NatVal cid)
          )
      fieldTypes = constructorFieldTypes ctorTy
      fieldTypeVals = MetaDecomp.typeTermVal <$> fieldTypes
      fieldListVal =
        BoxedVal (ListC (USeq.fromList fieldTypeVals))
      inner = BoxedVal (Data2 TT.pairTag fieldListVal unitVal)
   in BoxedVal (Data2 TT.pairTag ctorRefVal inner)

-- | Strip outer foralls from a constructor type and return its field
-- types (everything to the left of the final arrow).
constructorFieldTypes :: Type.Type Symbol () -> [Type.Type Symbol ()]
constructorFieldTypes = init' . extractArrows . stripForalls
  where
    stripForalls = \case
      Type.ForallsNamed' _ ty -> stripForalls ty
      ty -> ty
    extractArrows = \case
      Type.Arrows' spine -> spine
      ty -> [ty]
    init' [] = []
    init' [_] = []
    init' xs = init xs

-- | Build a runtime @meta.Reference@ Val.
encodeMetaReference :: Reference -> Val
encodeMetaReference = \case
  RF.Builtin t ->
    BoxedVal
      ( Data1
          TT.metaReferenceBuiltinTag
          (BoxedVal (TextC (Util.Text.fromText t)))
      )
  RF.DerivedId (RF.Id h i) ->
    let hashVal =
          BoxedVal
            ( Data1
                TT.metaHashHashTag
                ( BoxedVal
                    (BytesC (UBytes.fromByteString (UHash.toByteString h)))
                )
            )
     in BoxedVal
          ( Data2
              TT.metaReferenceDerivedTag
              hashVal
              (NatVal (fromIntegral i))
          )

executeMainComb ::
  CombIx ->
  CCache () ->
  IO (Either Error ())
executeMainComb init cc = do
  result <- runMainComb init cc
  bitraverse contextualizeErr pure result
  where
    contextualizeErr re = do
      crs <- readTVarIO (combRefs cc)
      let ctx = cacheContext cc
      specs <- readTVarIO (specializations cc)
      let decom =
            decompile (`Map.lookup` specs) (intermedToBase ctx) . backReferenceTm crs (floatRemap ctx) (intermedRemap ctx) $
              decompTm ctx
      pure $ RuntimeExn (pure (mempty, id, decom)) re

catchErrors :: IO (Either Error a) -> IO (Either Error a)
catchErrors sub =
  sub `UnliftIO.catch` (pure . Left . CompileExn) `UnliftIO.catch` (pure . Left . RuntimeExn Nothing)

-- | Whether the runtime is hosted within a persistent session or as a one-off process.
-- This affects the amount of clean-up and book-keeping the runtime does.
data RuntimeHost
  = OneOff
  | Persistent

-- The JIT is ucm's, one for every runtime it starts (see JIT.hs).
startRuntime :: JIT -> Bool -> RuntimeHost -> IO (Runtime Symbol)
startRuntime jit sandboxed runtimeHost = do
  startJIT jit
  ctx <- baseContext jit sandboxed
  -- in the JIT's eager mode the builtin combinators are compiled now, like
  -- everything else is when it is loaded
  builtinCombs <- readTVarIO (combs (ccache ctx))
  for_ (EC.mapToList builtinCombs) \(w, cmbs) ->
    for_ (EC.lookup w builtinTermBackref) \r -> jitCompileGroup jit sandboxed r w cmbs
  ctxVar <- newIORef ctx
  (activeThreads, cleanupThreads) <- case runtimeHost of
    -- Don't bother tracking open threads when running standalone, they'll all be cleaned up
    -- when the process itself exits.
    OneOff -> pure (Nothing, pure ())
    -- Track all forked threads so that they can be killed when the main process returns,
    -- otherwise they'll be orphaned and left running.
    Persistent -> do
      activeThreads <- newIORef Set.empty
      let cleanupThreads = do
            threads <- readIORef activeThreads
            foldMap UnliftIO.killThread threads
      pure (Just activeThreads, cleanupThreads)
  pure $
    Runtime
      { terminate = pure (),
        evaluate = interpEval activeThreads cleanupThreads ctxVar,
        compileTo = interpCompile ctxVar,
        intermediateCode = interpIntermediate ctxVar,
        mainType = builtinMain External,
        ioTestTypes = builtinIOTestTypes External
      }

withRuntime :: (MonadUnliftIO m) => JIT -> Bool -> RuntimeHost -> (Runtime Symbol -> m a) -> m a
withRuntime jit sandboxed runtimeHost action =
  UnliftIO.bracket (liftIO $ startRuntime jit sandboxed runtimeHost) (liftIO . terminate) action

tryM :: IO () -> IO (Maybe Error)
tryM =
  flip UnliftIO.catch (pure . pure . RuntimeExn Nothing)
    . flip UnliftIO.catch (pure . pure . CompileExn)
    . fmap (const Nothing)

runStandalone :: JIT -> Bool -> StoredCache -> CombIx -> IO (Either Error ())
runStandalone jit sandboxed sc@(SCache _ crs _ _ _ _ _ _ _ _ _ _ _ _ _) init = do
  cc <- loadStandalone debugText jit sandboxed sc
  r <- executeMainComb init cc
  printJITStats jit
  pure r
  where
    decom =
      -- a standalone program's traces show a specialized closure as the
      -- generated group's reference: the table is in the cache, which
      -- this printer is made before
      decompile
        (const Nothing)
        (const Nothing)
        (backReferenceTm crs mempty mempty mempty)
    debugText fancy c = case decom c of
      (errs, dv)
        | null errs ->
            SimpleTrace . debugTextFormat fancy $ pretty PPE.empty dv
        | otherwise ->
            MsgTrace
              (debugTextFormat fancy $ tabulateErrors errs)
              (show c)
              (debugTextFormat fancy $ pretty PPE.empty dv)

debugTextFormat :: Bool -> Pretty ColorText -> String
debugTextFormat fancy =
  Text.unpack . render 50
  where
    render = if fancy then toANSI else toPlain

renderDecompError :: DecompError -> Pretty P.ColorText
renderDecompError = \case
  Decomp.BadBool n ->
    P.lines
      [ P.wrap "A boolean value had an unexpected constructor tag:",
        P.indentN 2 . P.lit . fromString $ show n
      ]
  Decomp.BadUnboxed tt ->
    P.lines
      [ P.wrap "An apparent numeric type had an unrecognized packed tag:",
        P.indentN 2 $ printUnboxedTypeTag tt
      ]
  Decomp.BadForeign rf ->
    P.lines
      [ P.wrap "A foreign value with no decompiled representation was encountered:",
        P.indentN 2 $ prf rf
      ]
  Decomp.BadData rf ->
    P.lines
      [ P.wrap "A data type with no decompiled representation was encountered:",
        P.indentN 2 $ prf rf
      ]
  Decomp.BadPAp rf ->
    P.lines
      [ P.wrap "A partial function application could not be decompiled: ",
        P.indentN 2 $ prf rf
      ]
  Decomp.UnkComb rf ->
    P.lines
      [ P.wrap "A reference to an unknown function was encountered: ",
        P.indentN 2 $ prf rf
      ]
  Decomp.UnkLocal rf n ->
    P.lines
      [ "A reference to an unknown portion to a function was encountered: ",
        P.indentN 2 $ "function: " <> prf rf,
        P.indentN 2 $ "section: " <> P.lit (fromString $ show n)
      ]
  Decomp.Cont -> "A continuation value was encountered"
  Decomp.Exn -> "An exception value was encountered"
  Decomp.Aff -> "An affine info value was encountered"
  where
    prf = P.syntaxToColor . prettyReference 10
    printUnboxedTypeTag = P.shown

tabulateErrors :: Set DecompError -> Pretty P.ColorText
tabulateErrors errs | null errs = mempty
tabulateErrors errs =
  P.indentN 2 . P.lines $
    ""
      : P.wrap "The following errors occured while decompiling:"
      : (P.indentN 2 . renderDecompError <$> toList errs)

formatIssues :: (Applicative f) => (Word -> f (Pretty P.ColorText)) -> [Word] -> f (Pretty P.ColorText)
formatIssues issueFn issues = do
  issueMessages <- traverse issueFn issues
  pure $
    P.lines $
      if null issues
        then [P.wrap "Please report it at https://github.com/unisonweb/unison/issues/new/choose."]
        else
          [ P.wrap "Please check if one of these known issues matches your situation:",
            "",
            P.bulleted issueMessages,
            "",
            P.wrap "If not, please open a new one: https://github.com/unisonweb/unison/issues/new/choose"
          ]

prettyRuntimeExn' ::
  (Applicative f) =>
  PrettyPrintEnv ->
  (Reference -> Reference) ->
  (Val -> DecompResult Symbol) ->
  (Word -> f (Pretty P.ColorText)) ->
  RuntimeExn ->
  f (Pretty P.ColorText)
prettyRuntimeExn' ppe backmap decom issueFn = \case
  PE _ issues err -> do
    issueMessage <- formatIssues issueFn issues
    pure $
      P.fatalCallout . P.lines $
        [ P.wrap "Sorry – I’ve encountered a Unison runtime error.",
          "",
          P.indentN 2 (P.text err),
          "",
          issueMessage
        ]
  BU tr0 nm c -> pure . P.callout "💔💥" . P.linesNonEmpty . bugMsg ppe tr nm $ decom c
    where
      tr = first backmap <$> tr0
  where
    bugMsg ppe tr name (errs, tm)
      | name == "blank expression" =
          [ P.wrap $ "I encountered a" <> P.red (P.text name) <> "with the following name/message:",
            "",
            P.indentN 2 $ pretty ppe tm,
            tabulateErrors errs,
            stackTrace ppe tr
          ]
      | "pattern match failure" `isPrefixOf` name =
          [ P.wrap $ "I've encountered a" <> P.red (P.text name) <> "while scrutinizing:",
            "",
            P.indentN 2 $ pretty ppe tm,
            "",
            P.wrap "This happens when calling a function that doesn't handle all possible inputs",
            tabulateErrors errs,
            stackTrace ppe tr
          ]
      | name == "builtin.raise" =
          [ P.wrap "The program halted with an unhandled exception:",
            "",
            P.indentN 2 $ pretty ppe tm,
            tabulateErrors errs,
            stackTrace ppe tr
          ]
      | name == "builtin.bug",
        RF.TupleTerm' [Tm.Text' msg, x] <- tm,
        "pattern match failure" `isPrefixOf` msg =
          [ P.wrap $ "I've encountered a" <> P.red (P.text msg) <> "while scrutinizing:",
            "",
            P.indentN 2 $ pretty ppe x,
            "",
            P.wrap "This happens when calling a function that doesn't handle all possible inputs",
            tabulateErrors errs,
            stackTrace ppe tr
          ]
      | otherwise =
          [ P.wrap $ "I've encountered a call to" <> P.red (P.text name) <> "with the following value:",
            "",
            P.indentN 2 $ pretty ppe tm,
            tabulateErrors errs,
            stackTrace ppe tr
          ]
      where
        stackTrace _ [] = mempty
        stackTrace ppe tr = "\nStack trace:\n" <> P.indentN 2 (P.lines $ f <$> tr)
          where
            f (rf, n) = name <> count
              where
                count
                  | n > 1 = " (" <> P.shown n <> " copies)"
                  | otherwise = ""
                name = P.syntaxToColor . prettyHashQualified . PPE.termName ppe $ RF.Ref rf

prettyRuntimeExn :: (Applicative f) => (Word -> f (Pretty P.ColorText)) -> RuntimeExn -> f (Pretty P.ColorText)
prettyRuntimeExn = prettyRuntimeExn' mempty id (decompile (const Nothing) pure \_ _ -> Nothing)

-- |
--
--  __NB__: The only reason this is in the unison-runtime package is because it’s used in the tests. Otherwise it should move to unison-cli.
prettyError ::
  (Applicative f) =>
  -- | A function for displaying unisonweb/unison issue numbers (for example,
  --   `Unison.CommandLine.OutputMessages.showIssueUrl`).
  (Word -> f (Pretty P.ColorText)) ->
  Error ->
  f (Pretty P.ColorText)
prettyError issueFn = \case
  UnstructuredError text -> pure $ P.text text
  CompileExn (CE _ issues err) -> do
    issueMessage <- formatIssues issueFn issues
    pure $
      P.fatalCallout . P.lines $
        [ P.wrap "Sorry – I've encountered a bug in the Unison runtime.",
          "",
          P.indentN 2 $ P.string err,
          "",
          issueMessage
        ]
  RuntimeExn ctx re ->
    maybe prettyRuntimeExn (\(ppe, backmapRef, decom) -> prettyRuntimeExn' ppe backmapRef decom) ctx issueFn re
  RuntimePanic ppe decom (Panic msg mval) ->
    pure . P.callout panicIcon . P.linesNonEmpty $
      [ P.wrap "The program halted with a runtime panic:",
        "",
        P.string msg
      ]
        ++ maybe [] (render . decom) mval
    where
      panicIcon = "💥🤯💥"
      render (errs, tm) = ["", P.indentN 2 $ pretty ppe tm, tabulateErrors errs]
