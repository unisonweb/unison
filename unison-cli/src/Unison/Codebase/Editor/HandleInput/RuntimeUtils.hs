module Unison.Codebase.Editor.HandleInput.RuntimeUtils
  ( evalUnisonTerm,
    evalUnisonTermE,
    evalUnisonTermWithLatestFile,
    latestFileCodeLookup,
    evalPureUnison,
    displayDecompileErrors,
    displayResponse,
    selectRuntime,
    applyMetaAction,
    lookupTermInBranch,
    dependentsOfRef,
    EvalMode (..),
    modeProfSpec,
  )
where

import Control.Lens
import Control.Monad.Reader (ask)
import Data.IORef
import Data.List qualified as List
import Data.Set qualified as Set
import Data.Text qualified as Text
import U.Codebase.Sqlite.Queries qualified as Queries
import Unison.ABT qualified as ABT
import Unison.Cli.Monad (Cli)
import Unison.Cli.Monad qualified as Cli
import Unison.Cli.MonadUtils qualified as Cli
import Unison.Codebase qualified as Codebase
import Unison.Codebase.Branch qualified as Branch
import Unison.Codebase.BranchUtil qualified as BranchUtil
import Unison.Codebase.CodeLookup (CodeLookup)
import Unison.Codebase.CodeLookup.Util qualified as CL
import Unison.Codebase.Editor.HandleInput.AliasType (handleAliasType)
import Unison.Codebase.Editor.HandleInput.Delete (deleteTermNoninteractive)
import Unison.Codebase.Editor.HandleInput.MoveTerm (doMoveTerm)
import Unison.Codebase.Editor.Output
import Unison.Codebase.Execute qualified as Codebase
import Unison.Codebase.Path qualified as Path
import Unison.Codebase.Path.Parse qualified as Path.Parse
import Unison.Codebase.ProjectPath qualified as PP
import Unison.Codebase.Runtime qualified as Runtime
import Unison.Codebase.Runtime.Profile (ProfileSpec (..))
import Unison.HashQualifiedPrime qualified as HQ'
import Unison.Hashing.V2.Convert qualified as Hashing
import Unison.Name qualified as Name
import Unison.Parser.Ann (Ann (..))
import Unison.Parser.Ann qualified as Ann
import Unison.Prelude
import Unison.PrettyPrintEnv qualified as PPE
import Unison.Reference (Reference)
import Unison.Reference qualified as Reference
import Unison.Referent qualified as Referent
import Unison.Runtime (Error)
import Unison.Runtime.Decompile (DecompError)
import Unison.Runtime.Interface (Runtime, renderDecompError)
import Unison.Symbol (Symbol)
import Unison.Term (Term)
import Unison.Term qualified as Term
import Unison.Util.Pretty qualified as P
import Unison.Util.Relation qualified as Relation
import Unison.WatchKind qualified as WK

data EvalMode = Sandboxed | Permissive ProfileSpec

selectRuntime :: EvalMode -> Cli (Runtime Symbol)
selectRuntime mode =
  ask <&> \Cli.Env {runtime, sandboxedRuntime} -> case mode of
    Permissive _ -> runtime
    Sandboxed -> sandboxedRuntime

modeProfSpec :: EvalMode -> ProfileSpec
modeProfSpec Sandboxed = NoProf
modeProfSpec (Permissive prof) = prof

displayDecompileErrors :: [DecompError] -> Cli ()
displayDecompileErrors =
  Cli.respond . Literal . msg . fmap (P.indentN 2 . P.indentN 2 . renderDecompError)
  where
    msg em = do
      P.lines $
        [ P.warnCallout "I had trouble decompiling some results.",
          "",
          "The following errors were encountered:"
        ]
          ++ em

-- | Evaluate a single closed definition.
evalUnisonTermE ::
  EvalMode ->
  PPE.PrettyPrintEnv ->
  Bool ->
  Term Symbol Ann ->
  Cli (Either Error (Term Symbol Ann))
evalUnisonTermE mode ppe useCache tm = do
  Cli.Env {codebase} <- ask
  evalUnisonTermWithCodeLookupE (Codebase.codebaseToCodeLookup codebase) mode ppe useCache tm

-- | The code of the latest typechecked file, not added yet, then the
-- codebase's: as for `run`, the file's definitions come first.
latestFileCodeLookup :: Cli (CodeLookup Symbol IO Ann)
latestFileCodeLookup = do
  Cli.Env {codebase} <- ask
  file <- Cli.getLatestTypecheckedFile
  pure (foldMap CL.fromTypecheckedUnisonFile file <> Codebase.codebaseToCodeLookup codebase)

-- | Evaluate a single closed definition that can refer to the latest
-- typechecked file's definitions, not added yet. Never cached.
evalUnisonTermWithLatestFile ::
  EvalMode ->
  PPE.PrettyPrintEnv ->
  Term Symbol Ann ->
  Cli (Term Symbol Ann)
evalUnisonTermWithLatestFile mode ppe tm = do
  codeLookup <- latestFileCodeLookup
  evalUnisonTermWithCodeLookupE codeLookup mode ppe False tm
    & onLeftM (Cli.returnEarly . EvaluationFailure id)

evalUnisonTermWithCodeLookupE ::
  CodeLookup Symbol IO Ann ->
  EvalMode ->
  PPE.PrettyPrintEnv ->
  Bool ->
  Term Symbol Ann ->
  Cli (Either Error (Term Symbol Ann))
evalUnisonTermWithCodeLookupE codeLookup mode ppe useCache tm = do
  Cli.Env {codebase} <- ask
  theRuntime <- selectRuntime mode
  let prof = modeProfSpec mode

  let watchCache :: Reference.Id -> IO (Maybe (Term Symbol ()))
      watchCache ref = do
        maybeTerm <- Codebase.runTransaction codebase (Codebase.lookupWatchCache codebase ref)
        pure (Term.amap (\(_ :: Ann) -> ()) <$> maybeTerm)

  let cache = if useCache then watchCache else Runtime.noCache
      -- Wire Meta.store through to the SQLite codebase. The runtime
      -- decodes + typechecks + hashes the meta term and hands us the
      -- (Reference.Id, Term, Type) triple; we lift annotations from
      -- () to External and commit via Codebase.putTerm.
      metaPut :: Runtime.MetaPutTerm Symbol
      metaPut rid tmU tyU =
        Codebase.runTransaction codebase $
          Codebase.putTerm
            codebase
            rid
            (Term.amap (const Ann.External) tmU)
            (Ann.External <$ tyU)
  -- Mutating Meta.* builtins queue actions into this IORef during
  -- evaluation; the queue is drained and applied via Cli.stepAt
  -- after evaluation completes.
  pendingActions <- liftIO $ newIORef ([] :: [Runtime.MetaAction])
  -- Capture a snapshot of the current namespace's terms so the
  -- read-only @Meta.lookup@ callback can resolve names without
  -- needing a Cli context. Queued aliases from the same evaluation
  -- aren't visible here (the snapshot is frozen at eval start).
  pp <- Cli.getCurrentProjectPath
  branch0 <- Cli.getBranch0FromProjectPath pp
  let enqueue action = atomicModifyIORef' pendingActions (\xs -> (action : xs, ()))
      metaCb :: Runtime.MetaCallbacks Symbol
      metaCb =
        Runtime.MetaCallbacks
          { Runtime.metaPutTerm = metaPut,
            Runtime.metaAliasTerm = \ref name ->
              enqueue (Runtime.MAliasTerm ref name),
            Runtime.metaAliasType = \ref name ->
              enqueue (Runtime.MAliasType ref name),
            Runtime.metaDeleteTerm = \name ->
              enqueue (Runtime.MDeleteTerm name),
            Runtime.metaMoveTerm = \old new ->
              enqueue (Runtime.MMoveTerm old new),
            Runtime.metaLookupTerm = lookupTermInBranch branch0,
            Runtime.metaDependents = dependentsOfRef codebase
          }
  r <- liftIO (Runtime.evaluateTerm' codeLookup (Just metaCb) cache ppe prof theRuntime tm)
  -- Drain queued UCM-style actions in FIFO order before returning to
  -- the caller, so that e.g. @run (Meta.store … >>= alias "foo")@
  -- shows the new name visible afterwards.
  queued <- liftIO $ readIORef pendingActions
  when (isRight r) $ for_ (reverse queued) applyMetaAction
  when useCache do
    case r of
      Right (Runtime.DecompErrs errs, _)
        -- don't cache when there were errors
        | not $ null errs -> displayDecompileErrors errs
      Right (resp, tmr) -> do
        Cli.runTransaction do
          Codebase.putWatch
            WK.RegularWatch
            (Hashing.hashClosedTerm tm)
            (Term.amap (const Ann.External) tmr)
        displayResponse resp
      Left _ -> pure ()
  pure $ r <&> Term.amap (\() -> Ann.External) . snd

displayResponse :: Runtime.Response DecompError -> Cli ()
displayResponse (Runtime.DecompErrs errs)
  | not $ null errs = displayDecompileErrors errs
displayResponse (Runtime.Profile prof) = Cli.respond (Literal msg)
  where
    msg = P.lines ["Profile Results:", ""] <> prof
displayResponse _ = pure ()

-- | Evaluate a single closed definition.
evalUnisonTerm ::
  EvalMode ->
  PPE.PrettyPrintEnv ->
  Bool ->
  Term Symbol Ann ->
  Cli (Term Symbol Ann)
evalUnisonTerm mode ppe useCache tm =
  evalUnisonTermE mode ppe useCache tm & onLeftM (Cli.returnEarly . EvaluationFailure id)

evalPureUnison ::
  PPE.PrettyPrintEnv ->
  Bool ->
  Term Symbol Ann ->
  Cli (Either Error (Term Symbol Ann))
evalPureUnison ppe useCache tm =
  evalUnisonTermE mode ppe useCache tm'
  where
    mode = Permissive NoProf
    tm' =
      Term.iff
        a
        (Term.apps' (Term.builtin a "validateSandboxed") [allow, Term.delay a tm])
        tm
        (Term.app a (Term.builtin a "bug") (Term.text a msg))
    a = ABT.annotation tm
    allow =
      Term.list
        a
        [ Term.termLink a (Referent.Ref (Reference.Builtin "Debug.toText")),
          Term.termLink a (Referent.Ref (Reference.Builtin "Value.value"))
        ]
    msg = "pure code can't perform I/O"

-- | Resolve a path-style 'Text' name against a frozen branch
-- snapshot to a single 'Reference'. Returns 'Nothing' if the name
-- doesn't parse, isn't bound, is bound to a constructor (not a
-- regular term), or is ambiguous.
lookupTermInBranch ::
  Branch.Branch0 IO ->
  Text ->
  IO (Maybe Reference)
lookupTermInBranch branch nameText =
  case Path.Parse.parseSplit' (Text.unpack nameText) of
    Left _ -> pure Nothing
    Right dest' ->
      -- For lookup we don't care whether the user wrote a relative or
      -- absolute path — both collapse into a Path that BranchUtil.getTerm
      -- can search from the supplied branch root.
      let (path', seg) = dest'
          path = case path' of
            Path.AbsolutePath' (Path.Absolute p) -> p
            Path.RelativePath' p -> p
          referents = BranchUtil.getTerm (HQ'.NameOnly (path, seg)) branch
       in case Set.toList referents of
            [Referent.Ref r] -> pure (Just r)
            _ -> pure Nothing

-- | List of references that directly depend on the given term
-- reference.
dependentsOfRef :: Codebase.Codebase IO Symbol Ann -> Reference -> IO [Reference]
dependentsOfRef codebase ref = do
  deps <-
    Codebase.runTransaction codebase $
      Codebase.dependents Queries.ExcludeOwnComponent ref
  pure (Set.toList deps)

-- Apply commands in order, stopping at the first failure. The runtime
-- may also receive links from a scratch file, so check persistence before
-- binding a name. A runtime cache entry alone cannot back an alias.
applyMetaAction :: Runtime.MetaAction -> Cli ()
applyMetaAction = \case
  Runtime.MAliasTerm ref nameText -> do
    Cli.Env {codebase} <- ask
    exists <- Cli.runTransaction (Codebase.isTerm codebase ref)
    unless exists $ Cli.returnEarly (TermNotFound' (Reference.toShortHash ref))
    dest' <- parseName nameText
    dest <- Cli.resolveSplit' dest'
    terms <- Cli.getTermsAt (HQ'.NameOnly dest)
    unless (Set.null terms) $ Cli.returnEarly (TermAlreadyExists dest' terms)
    Cli.stepAt "Meta.aliasTerm" (BranchUtil.makeAddTermName dest (Referent.Ref ref))
  Runtime.MAliasType ref nameText -> do
    Cli.Env {codebase} <- ask
    exists <- Cli.runTransaction (Codebase.isType codebase ref)
    unless exists $ Cli.returnEarly (TypeNotFound' (Reference.toShortHash ref))
    dest <- parseName nameText
    -- Prefer a named source so alias.type can also alias its constructors.
    root <- Cli.getCurrentProjectRoot0
    let names = List.sortOn Name.countSegments . Set.toList $ Relation.lookupDom ref (Branch.deepTypes root)
        source = case names of
          name : _ -> Right (HQ'.NameOnly (first (Path.AbsolutePath' . Path.Absolute) (Path.splitFromName name)))
          [] -> Left (Reference.toShortHash ref)
    handleAliasType False source dest
  Runtime.MDeleteTerm nameText -> do
    dest <- Cli.resolveSplit' =<< parseName nameText
    deleteTermNoninteractive (Path.nameFromSplit (first (view PP.absPath_) dest))
  Runtime.MMoveTerm oldText newText -> do
    src <- parseName oldText
    dest <- parseName newText
    doMoveTerm (HQ'.NameOnly src) dest "Meta.moveTerm"
  where
    parseName nameText = case Path.Parse.parseSplit' (Text.unpack nameText) of
      Left _ -> Cli.returnEarly (BadName nameText)
      Right dest -> pure dest
