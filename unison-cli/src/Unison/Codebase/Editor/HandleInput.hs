{-# HLINT ignore "Use tuple-section" #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module Unison.Codebase.Editor.HandleInput (loop) where

-- TODO: Don't import backend

import Control.Arrow ((&&&))
import Control.Error.Util qualified as ErrorUtil
import Control.Lens
import Control.Monad.Extra (findM)
import Control.Monad.Reader (ask)
import Control.Monad.State (StateT)
import Control.Monad.State qualified as State
import Data.Foldable qualified as Foldable
import Data.List qualified as List
import Data.List.Extra (nubOrd)
import Data.List.NonEmpty qualified as Nel
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Tuple.Extra (uncurry3)
import System.Directory (makeAbsolute)
import Text.Megaparsec qualified as Megaparsec
import U.Codebase.Branch.Diff qualified as V2Branch.Diff
import U.Codebase.Causal qualified as V2Causal
import U.Codebase.HashTags (CausalHash (..))
import U.Codebase.Reflog qualified as Reflog
import U.Codebase.Sqlite.DbId qualified as Db
import U.Codebase.Sqlite.ProjectReflog qualified as ProjectReflog
import U.Codebase.Sqlite.Queries qualified as Queries
import Unison.ABT qualified as ABT
import Unison.Builtin qualified as Builtin
import Unison.Builtin.Terms qualified as Builtin
import Unison.Cli.Monad (Cli)
import Unison.Cli.Monad qualified as Cli
import Unison.Cli.MonadUtils (getCurrentProjectBranch)
import Unison.Cli.MonadUtils qualified as Cli
import Unison.Cli.NamesUtils qualified as Cli
import Unison.Cli.ProjectUtils qualified as ProjectUtils
import Unison.Codebase qualified as Codebase
import Unison.Codebase.Branch (Branch (..), Branch0)
import Unison.Codebase.Branch qualified as Branch
import Unison.Codebase.Branch.Merge qualified as Branch
import Unison.Codebase.Branch.Names qualified as Branch
import Unison.Codebase.BranchUtil qualified as BranchUtil
import Unison.Codebase.Causal qualified as Causal
import Unison.Codebase.Editor.AuthorInfo (AuthorInfo (..))
import Unison.Codebase.Editor.AuthorInfo qualified as AuthorInfo
import Unison.Codebase.Editor.HandleInput.AddRun (handleAddRun)
import Unison.Codebase.Editor.HandleInput.AliasType (handleAliasType)
import Unison.Codebase.Editor.HandleInput.AuthLogin (authLogin)
import Unison.Codebase.Editor.HandleInput.Branch (handleBranch)
import Unison.Codebase.Editor.HandleInput.BranchRename (handleBranchRename)
import Unison.Codebase.Editor.HandleInput.BranchSquash (handleBranchSquash)
import Unison.Codebase.Editor.HandleInput.Branches (handleBranches)
import Unison.Codebase.Editor.HandleInput.Bundle (handleBundle)
import Unison.Codebase.Editor.HandleInput.Cancel (handleCancel)
import Unison.Codebase.Editor.HandleInput.Config (handleConfigGet, handleConfigSet)
import Unison.Codebase.Editor.HandleInput.DebugDefinition qualified as DebugDefinition
import Unison.Codebase.Editor.HandleInput.DebugDependentsGraph (handleDebugDependentsGraph)
import Unison.Codebase.Editor.HandleInput.DebugFoldRanges qualified as DebugFoldRanges
import Unison.Codebase.Editor.HandleInput.DebugSynhashTerm (handleDebugSynhashTerm)
import Unison.Codebase.Editor.HandleInput.Delete (handleDelete)
import Unison.Codebase.Editor.HandleInput.DeleteBranch (handleDeleteBranch)
import Unison.Codebase.Editor.HandleInput.DeleteNamespace (handleDeleteNamespace)
import Unison.Codebase.Editor.HandleInput.DeleteProject (handleDeleteProject)
import Unison.Codebase.Editor.HandleInput.Dependencies (handleDependencies)
import Unison.Codebase.Editor.HandleInput.Dependents (handleDependents)
import Unison.Codebase.Editor.HandleInput.DiffBranch (handleDiffBranch)
import Unison.Codebase.Editor.HandleInput.DiffUpdate qualified as DiffUpdate
import Unison.Codebase.Editor.HandleInput.EditDependents (handleEditDependents)
import Unison.Codebase.Editor.HandleInput.EditNamespace (handleEditNamespace)
import Unison.Codebase.Editor.HandleInput.FindAndReplace (handleStructuredFindI, handleStructuredFindReplaceI, handleTextFindI)
import Unison.Codebase.Editor.HandleInput.FormatFile qualified as Format
import Unison.Codebase.Editor.HandleInput.Givens (handleGivens, handleMarkGiven, handleUnmarkGiven)
import Unison.Codebase.Editor.HandleInput.Global qualified as Global
import Unison.Codebase.Editor.HandleInput.History (handleHistory)
import Unison.Codebase.Editor.HandleInput.HistoryComment (handleHistoryComment)
import Unison.Codebase.Editor.HandleInput.InstallLib (handleInstallLib, handleInstallLocalLib)
import Unison.Codebase.Editor.HandleInput.LSPDebug qualified as LSPDebug
import Unison.Codebase.Editor.HandleInput.Load (EvalMode (Sandboxed), evalUnisonFile, handleLoad, loadUnisonFile)
import Unison.Codebase.Editor.HandleInput.Ls (handleLs)
import Unison.Codebase.Editor.HandleInput.Merge2 (handleMerge)
import Unison.Codebase.Editor.HandleInput.MoveAll (handleMoveAll)
import Unison.Codebase.Editor.HandleInput.MoveBranch (doMoveBranch)
import Unison.Codebase.Editor.HandleInput.MoveTerm (doMoveTerm)
import Unison.Codebase.Editor.HandleInput.MoveTo (handleMoveTo)
import Unison.Codebase.Editor.HandleInput.MoveType (doMoveType)
import Unison.Codebase.Editor.HandleInput.Names (handleNames)
import Unison.Codebase.Editor.HandleInput.NamespaceDiffUtils (diffHelper)
import Unison.Codebase.Editor.HandleInput.ProjectClone (handleClone)
import Unison.Codebase.Editor.HandleInput.ProjectCreate (projectCreate)
import Unison.Codebase.Editor.HandleInput.ProjectRename (handleProjectRename)
import Unison.Codebase.Editor.HandleInput.ProjectSwitch (projectSwitch)
import Unison.Codebase.Editor.HandleInput.Projects (handleProjects)
import Unison.Codebase.Editor.HandleInput.Pull (handlePull)
import Unison.Codebase.Editor.HandleInput.Push (handlePushRemoteBranch)
import Unison.Codebase.Editor.HandleInput.Reflogs qualified as Reflogs
import Unison.Codebase.Editor.HandleInput.ReleaseDraft (handleReleaseDraft)
import Unison.Codebase.Editor.HandleInput.Rename (handleRename)
import Unison.Codebase.Editor.HandleInput.Run (handleRun)
import Unison.Codebase.Editor.HandleInput.RuntimeUtils qualified as RuntimeUtils
import Unison.Codebase.Editor.HandleInput.Share (handleShareDocs, handleShareProjectSearch, handleShareReleaseDetail, handleShareReleases, handleShareRender, handleShareSearch, handleShareSource)
import Unison.Codebase.Editor.HandleInput.ShowDefinition (handleShowDefinition)
import Unison.Codebase.Editor.HandleInput.Signature (handleSignature)
import Unison.Codebase.Editor.HandleInput.SyncV2 qualified as SyncV2
import Unison.Codebase.Editor.HandleInput.TermResolution (resolveMainRef)
import Unison.Codebase.Editor.HandleInput.Tests qualified as Tests
import Unison.Codebase.Editor.HandleInput.Todo (handleTodo)
import Unison.Codebase.Editor.HandleInput.UI (openUI)
import Unison.Codebase.Editor.HandleInput.Update2 (handleUpdate2)
import Unison.Codebase.Editor.HandleInput.Upgrade (handleUpgrade)
import Unison.Codebase.Editor.Input
import Unison.Codebase.Editor.Output
import Unison.Codebase.Editor.Output qualified as Output
import Unison.Codebase.Editor.Output.DumpNamespace qualified as Output.DN
import Unison.Codebase.Editor.RemoteRepo qualified as RemoteRepo
import Unison.Codebase.Editor.StructuredArgument qualified as SA
import Unison.Codebase.Execute qualified as Codebase
import Unison.Codebase.Givens qualified as Givens
import Unison.Codebase.IntegrityCheck qualified as IntegrityCheck (integrityCheckFullCodebase)
import Unison.Codebase.Metadata qualified as Metadata
import Unison.Codebase.Path (Path, Path' (..))
import Unison.Codebase.Path qualified as Path
import Unison.Codebase.ProjectPath qualified as PP
import Unison.Codebase.Runtime qualified as Runtime
import Unison.Codebase.ShortCausalHash qualified as SCH
import Unison.Codebase.Watch qualified as Watch
import Unison.CommandLine.BranchRelativePath (BranchRelativePath (..))
import Unison.CommandLine.Completion qualified as Completion
import Unison.CommandLine.DisplayValues qualified as DisplayValues
import Unison.CommandLine.InputPattern qualified as IP
import Unison.CommandLine.InputPatterns qualified as IP
import Unison.CommandLine.InputPatterns qualified as InputPatterns
import Unison.DataDeclaration qualified as DD
import Unison.HashQualified qualified as HQ
import Unison.HashQualifiedPrime qualified as HQ'
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.NameSegment qualified as NameSegment
import Unison.Names (Names)
import Unison.Names qualified as Names
import Unison.NamesWithHistory qualified as Names
import Unison.Parser.Ann (Ann (..))
import Unison.Parser.Ann qualified as Ann
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.PrettyPrintEnv qualified as PPE
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.PrettyPrintEnvDecl qualified as PPE hiding (biasTo, empty)
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Reference (Reference)
import Unison.Reference qualified as Reference
import Unison.Referent (Referent)
import Unison.Referent qualified as Referent
import Unison.Runtime.IOSource qualified as IOSource
import Unison.Server.Backend qualified as Backend
import Unison.Server.CodebaseServer qualified as Server
import Unison.Server.Doc.Markdown.Render qualified as Md
import Unison.Server.Doc.Markdown.Types qualified as Md
import Unison.Server.NameSearch.FromNames qualified as NameSearch
import Unison.Server.SearchResult (SearchResult)
import Unison.Server.SearchResult qualified as SR
import Unison.Share.Codeserver qualified as Codeserver
import Unison.ShortHash qualified as SH
import Unison.Sqlite qualified as Sqlite
import Unison.Symbol (Symbol)
import Unison.Syntax.DeclPrinter qualified as DeclPrinter
import Unison.Syntax.HashQualified qualified as HQ (parseTextWith, toText)
import Unison.Syntax.Lexer.Unison qualified as L
import Unison.Syntax.Name qualified as Name (toText, toVar, unsafeParseVar)
import Unison.Syntax.NameSegment qualified as NameSegment
import Unison.Syntax.Parser qualified as Parser
import Unison.Syntax.TypePrinter qualified as TypePrinter
import Unison.Term (Term)
import Unison.Term qualified as Term
import Unison.Type (Type)
import Unison.Type qualified as Type
import Unison.Type.Names qualified as Type
import Unison.UnisonFile (TypecheckedUnisonFile)
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UF
import Unison.Util.Find qualified as Find
import Unison.Util.List (uniqueBy)
import Unison.Util.Monoid qualified as Monoid
import Unison.Util.Pretty qualified as P
import Unison.Util.Pretty qualified as Pretty
import Unison.Util.Relation qualified as R
import Unison.Util.Relation qualified as Relation
import Unison.Util.Set qualified as Set
import Unison.Util.Star2 qualified as Star2
import Unison.Var (Var)
import Unison.Var qualified as Var
import Unison.WatchKind qualified as WK
import UnliftIO.Directory qualified as Directory
import Prelude hiding (unzip)

------------------------------------------------------------------------------------------------------------------------
-- Undo and redo

-- | Move the current project branch to the newest state in its reflog, back to the last @reset@, that the given test
-- accepts (it gets the current state and an entry's), or else respond with the given output. Returns the branch before
-- and after the move. The move gets a reflog entry of its own, with the given reason, like any other change: repeating
-- an undo or a redo depends on that.
moveAlongReflog ::
  (Db.CausalHashId -> Db.CausalHashId -> Sqlite.Transaction Bool) ->
  Output ->
  Text ->
  Cli (Branch0 IO, Branch0 IO)
moveAlongReflog isTarget nothingToDo description = do
  env <- ask
  pb <- getCurrentProjectBranch
  targetHash <-
    Cli.runTransaction do
      headId <- Queries.expectProjectBranchHead pb.projectId pb.branchId
      entries <- Queries.reflogSinceReset pb.branchId
      findM (isTarget headId) (filter (/= headId) entries) >>= traverse Queries.expectCausalHash
  targetHash <- targetHash & onNothing (Cli.returnEarly nothingToDo)
  current <- Cli.getCurrentProjectRoot
  target <- liftIO (Codebase.expectBranchForHash env.codebase targetHash)
  Cli.updateProjectBranchRoot_ pb description (const target)
  pure (Branch.head current, Branch.head target)

------------------------------------------------------------------------------------------------------------------------
-- Main loop

loop :: Either Event Input -> Cli ()
loop e = do
  env <- ask
  case e of
    Left (UnisonFileChanged sourceName text) -> Cli.time "UnisonFileChanged" do
      -- We skip this update if it was programmatically generated (UCM wrote the file itself, and the file watcher is about to
      -- report that write as a change). Without a file watcher, as in a transcript, there is no such report, so the next
      -- file change is always the user's own, and it must not be skipped.
      Cli.getLatestFile >>= \case
        Just (_, True) | isJust env.watchState -> (#latestFile . _Just . _2) .= False
        _ -> loadUnisonFile sourceName text
    Right input ->
      Cli.time "InputPattern" case input of
        -- this implementation will happily produce name conflicts,
        -- but will surface them in a normal diff at the end of the operation.
        AliasManyI srcs dest' -> do
          root0 <- Cli.getCurrentProjectRoot0
          currentBranch0 <- Cli.getCurrentBranch0
          destPP <- Cli.resolvePath' dest'
          old <- Cli.getBranch0FromProjectPath destPP
          description <- inputDescription input
          let (unknown, actions) = foldl' (go root0 currentBranch0 (PP.absPath destPP)) mempty srcs
          Cli.stepManyAt destPP.branch description actions
          new <- Cli.getBranch0FromProjectPath destPP
          (ppe, diff) <- diffHelper old new
          Cli.respondNumbered (ShowDiffAfterModifyBranch dest' (destPP.absPath) ppe diff)
          when (not (null unknown)) do
            Cli.respond . SearchTermsNotFound . fmap fixupOutput $ unknown
          where
            -- a list of missing sources (if any) and the actions that do the work
            go ::
              Branch0 IO ->
              Branch0 IO ->
              Path.Absolute ->
              ([HQ'.HashQualified (Path.Split Path)], [(Path.Absolute, Branch0 m -> Branch0 m)]) ->
              HQ'.HashQualified (Path.Split Path) ->
              ([HQ'.HashQualified (Path.Split Path)], [(Path.Absolute, Branch0 m -> Branch0 m)])
            go root0 currentBranch0 dest (missingSrcs, actions) hqsrc =
              let proposedDest :: Path.Split Path.Absolute
                  proposedDest = HQ'.toName hqProposedDest
                  hqProposedDest :: HQ'.HashQualified (Path.Split Path.Absolute)
                  hqProposedDest = Path.resolve dest <$> hqsrc
                  -- `Nothing` if src doesn't exist
                  doType :: Maybe [(Path.Absolute, Branch0 m -> Branch0 m)]
                  doType = case ( BranchUtil.getType hqsrc currentBranch0,
                                  BranchUtil.getType (first Path.unabsolute <$> hqProposedDest) root0
                                ) of
                    (null -> True, _) -> Nothing -- missing src
                    (rsrcs, existing) ->
                      -- happy path
                      Just . map addAlias . toList $ Set.difference rsrcs existing
                      where
                        addAlias :: Reference -> (Path.Absolute, Branch0 m -> Branch0 m)
                        addAlias r = BranchUtil.makeAddTypeName proposedDest r
                  doTerm :: Maybe [(Path.Absolute, Branch0 m -> Branch0 m)]
                  doTerm = case BranchUtil.getTerm hqsrc currentBranch0 of
                    (null -> True) -> Nothing -- missing src
                    rsrcs ->
                      Just . map addAlias . toList . Set.difference rsrcs $
                        BranchUtil.getTerm (first Path.unabsolute <$> hqProposedDest) root0
                      where
                        addAlias r = BranchUtil.makeAddTermName proposedDest r
               in case (doType, doTerm) of
                    (Nothing, Nothing) -> (missingSrcs :> hqsrc, actions)
                    (Just as, Nothing) -> (missingSrcs, actions ++ as)
                    (Nothing, Just as) -> (missingSrcs, actions ++ as)
                    (Just as1, Just as2) -> (missingSrcs, actions ++ as1 ++ as2)

            fixupOutput :: HQ'.HashQualified (Path.Split Path) -> HQ.HashQualified Name
            fixupOutput = HQ'.toHQ . fmap Path.nameFromSplit
        AliasTermI force src' dest' -> do
          src <- traverse (traverse Cli.resolveSplit') src'
          srcTerms <-
            either
              (Cli.runTransaction . Backend.termReferentsByShortHash env.codebase)
              Cli.getTermsAt
              src
          srcTerm <-
            Set.asSingleton srcTerms & onNothing do
              Cli.returnEarly =<< case (Set.null srcTerms, src') of
                (True, Left hash) -> pure (TermNotFound' hash)
                (True, Right name) -> pure (TermNotFound name)
                (False, Left hash) -> pure (HashAmbiguous hash srcTerms)
                (False, Right name) -> do
                  hqLength <- Cli.runTransaction Codebase.hashLength
                  pure (DeleteNameAmbiguous hqLength name srcTerms Set.empty)
          dest <- Cli.resolveSplit' dest'
          destTerms <- Cli.getTermsAt $ HQ'.NameOnly dest
          when (not force && not (Set.null destTerms)) do
            Cli.returnEarly (TermAlreadyExists dest' destTerms)
          description <- inputDescription input
          Cli.stepAt description (BranchUtil.makeAddTermName dest srcTerm)
          Cli.respond Success
        AliasTypeI force src dest -> handleAliasType force src dest
        ApiI -> do
          pp <- Cli.getCurrentProjectPath
          whenJust env.serverBaseUrl \baseUrl ->
            Cli.respond $
              Literal $
                P.lines
                  [ "The API information is as follows:",
                    P.newline,
                    P.indentN 2 (P.hiBlue ("UI: " <> Pretty.text (Server.urlFor (Server.ProjectBranchUI (PP.toProjectAndBranch . PP.toNames $ pp) Path.Root Nothing) baseUrl))),
                    P.newline,
                    P.indentN 2 (P.hiBlue ("API: " <> Pretty.text (Server.urlFor Server.Api baseUrl)))
                  ]
        AuthLoginI -> void $ authLogin (Codeserver.resolveCodeserver RemoteRepo.DefaultCodeserver)
        BranchI source name -> handleBranch source name
        BranchRenameI name -> handleBranchRename name
        BranchSquashI branchToSquash destBranch -> handleBranchSquash branchToSquash destBranch
        BranchesI name -> handleBranches name
        CancelI -> handleCancel
        ClearI -> Cli.respond ClearScreen
        CloneI remoteNames localNames -> handleClone remoteNames localNames
        ConfigGetI key -> handleConfigGet key
        ConfigSetI key value -> handleConfigSet key value
        CreateAuthorI authorNameSegment authorFullName -> do
          initialBranch <- Cli.getCurrentBranch
          AuthorInfo
            guid@(guidRef, _, _)
            author@(authorRef, _, _)
            copyrightHolder@(copyrightHolderRef, _, _) <-
            AuthorInfo.createAuthorInfo Ann.External authorFullName
          description <- inputDescription input
          -- add the new definitions to the codebase and to the namespace
          Cli.runTransaction (traverse_ (uncurry3 (Codebase.putTerm env.codebase)) [guid, author, copyrightHolder])
          authorPath <- Cli.resolveSplit' authorPath'
          copyrightHolderPath <-
            Cli.resolveSplit' (Path.descend base NameSegment.copyrightHoldersSegment, authorNameSegment)
          guidPath <- Cli.resolveSplit' (Path.unsplit authorPath', NameSegment.guidSegment)
          pb <- Cli.getCurrentProjectBranch
          Cli.stepManyAt
            pb
            description
            [ BranchUtil.makeAddTermName (first PP.absPath authorPath) (d authorRef),
              BranchUtil.makeAddTermName (first PP.absPath copyrightHolderPath) (d copyrightHolderRef),
              BranchUtil.makeAddTermName (first PP.absPath guidPath) (d guidRef)
            ]
          currentPath <- Cli.getCurrentPath
          finalBranch <- Cli.getCurrentBranch0
          (ppe, diff) <- diffHelper (Branch.head initialBranch) finalBranch
          Cli.respondNumbered $ ShowDiffAfterCreateAuthor authorNameSegment base currentPath ppe diff
          where
            d :: Reference.Id -> Referent
            d = Referent.Ref . Reference.DerivedId
            base = Path.descend Path.Current' NameSegment.metadataSegment
            authorPath' = (Path.descend base NameSegment.authorsSegment, authorNameSegment)
        CreateMessage pretty -> Cli.respond $ Literal pretty
        DebugClearWatchI -> Cli.runTransaction Codebase.clearWatches
        DebugDependentsGraph -> handleDebugDependentsGraph
        DebugDoctorI -> do
          r <- Cli.runTransaction IntegrityCheck.integrityCheckFullCodebase
          Cli.respond (IntegrityCheck r)
        DebugDumpNamespaceSimpleI -> do
          projectRootBranch0 <- Cli.getCurrentProjectRoot0
          for_ (Relation.toList . Branch.deepTypes $ projectRootBranch0) \(r, name) ->
            traceM $ show name ++ ",Type," ++ Text.unpack (Reference.toText r)
          for_ (Relation.toList . Branch.deepTerms $ projectRootBranch0) \(r, name) ->
            traceM $ show name ++ ",Term," ++ Text.unpack (Referent.toText r)
        DebugDumpNamespacesI -> do
          let seen h = State.gets (Set.member h)
              set h = State.modify (Set.insert h)
              getCausal b = (Branch.headHash b, pure $ Branch._history b)
              goCausal :: forall m. (Monad m) => [(CausalHash, m (Branch.UnwrappedBranch m))] -> StateT (Set CausalHash) m ()
              goCausal [] = pure ()
              goCausal ((h, mc) : queue) = do
                ifM (seen h) (goCausal queue) do
                  lift mc >>= \case
                    Causal.One h _bh b -> goBranch h b mempty queue
                    Causal.Cons h _bh b tail -> goBranch h b [fst tail] (tail : queue)
                    Causal.Merge h _bh b (Map.toList -> tails) -> goBranch h b (map fst tails) (tails ++ queue)
              goBranch :: forall m. (Monad m) => CausalHash -> Branch0 m -> [CausalHash] -> [(CausalHash, m (Branch.UnwrappedBranch m))] -> StateT (Set CausalHash) m ()
              goBranch h b (Set.fromList -> causalParents) queue =
                let ignoreMetadata :: (Ord r, Ord n) => Metadata.Star r n -> r -> (r, Set n)
                    ignoreMetadata s r =
                      (r, R.lookupDom r $ Star2.d1 s)
                    terms = Map.fromList . map (ignoreMetadata (b ^. Branch.terms_)) . Foldable.toList $ Star2.fact (b ^. Branch.terms_)
                    types = Map.fromList . map (ignoreMetadata (b ^. Branch.types_)) . Foldable.toList $ Star2.fact (b ^. Branch.types_)
                    patches = fmap fst (b ^. Branch.edits_)
                    children = fmap Branch.headHash (b ^. Branch.children_)
                 in do
                      let d = Output.DN.DumpNamespace terms types patches children causalParents
                      -- the alternate implementation that doesn't rely on `traceM` blows up
                      traceM . Text.unpack $ P.toPlain 200 (prettyDump (h, d))
                      set h
                      goCausal (map getCausal (Foldable.toList (b ^. Branch.children_)) ++ queue)
              prettyDump (h, Output.DN.DumpNamespace terms types patches children causalParents) =
                P.lit "Namespace "
                  <> P.shown h
                  <> P.newline
                  <> ( P.indentN 2 $
                         P.linesNonEmpty
                           [ Monoid.unlessM (null causalParents) $ P.lit "Causal Parents:" <> P.newline <> P.indentN 2 (P.lines (map P.shown $ Set.toList causalParents)),
                             Monoid.unlessM (null terms) $ P.lit "Terms:" <> P.newline <> P.indentN 2 (P.lines (map (prettyDefn Referent.toText) $ Map.toList terms)),
                             Monoid.unlessM (null types) $ P.lit "Types:" <> P.newline <> P.indentN 2 (P.lines (map (prettyDefn Reference.toText) $ Map.toList types)),
                             Monoid.unlessM (null patches) $ P.lit "Patches:" <> P.newline <> P.indentN 2 (P.column2 (map (bimap (P.text . NameSegment.toEscapedText) P.shown) $ Map.toList patches)),
                             Monoid.unlessM (null children) $ P.lit "Children:" <> P.newline <> P.indentN 2 (P.column2 (map (bimap (P.text . NameSegment.toEscapedText) P.shown) $ Map.toList children))
                           ]
                     )
                where
                  prettyRef renderR r = P.indentN 2 $ P.text (renderR r)
                  prettyDefn renderR (r, Foldable.toList -> names) =
                    P.lines (P.text <$> if null names then ["<unnamed>"] else NameSegment.toEscapedText <$> names) <> P.newline <> prettyRef renderR r
          projectRoot <- Cli.getCurrentProjectRoot
          void . liftIO . flip State.execStateT mempty $ goCausal [getCausal projectRoot]
        DebugFormatI -> do
          void $ runMaybeT do
            (filePath, _) <- MaybeT Cli.getLatestFile
            pf <- lift Cli.getLatestParsedFile
            tf <- lift Cli.getLatestTypecheckedFile
            names <- lift Cli.currentNames
            let buildPPED uf tf =
                  let names' = (fromMaybe mempty $ (UF.typecheckedToNames <$> tf) <|> (UF.toNames <$> uf)) `Names.shadowing` names
                   in pure (PPED.makePPED (PPE.hqNamer 10 names') (PPE.suffixifyByHashName names'))
            let formatWidth = 80
            currentPath <- lift $ Cli.getCurrentPath
            updates <- MaybeT $ Format.formatFile buildPPED formatWidth currentPath pf tf Nothing
            source <-
              liftIO (env.loadSource (Text.pack filePath)) >>= \case
                Cli.InvalidSourceNameError -> lift $ Cli.returnEarly $ Output.InvalidSourceName filePath
                Cli.LoadError -> lift $ Cli.returnEarly $ Output.SourceLoadFailed filePath
                Cli.LoadSuccess contents -> pure contents
            let updatedSource = Format.applyTextReplacements updates source
            liftIO $ env.writeSource (Text.pack filePath) updatedSource True
        DebugFuzzyOptionsI command args -> do
          currentBranch <- Branch.withoutTransitiveLibs <$> Cli.getCurrentBranch0
          case Map.lookup command InputPatterns.patternMap of
            Just IP.InputPattern {params} ->
              either (Cli.respond . DebugFuzzyOptionsIncorrectArgs) (pure . fst)
                =<< IP.foldParamsWithM
                  ( \_ (paramName, IP.ParameterType {fzfResolver}) arg ->
                      if arg == "_"
                        then case fzfResolver of
                          Just IP.DefaultFZFFileSearch -> do
                            (,[]) <$> Cli.respond (DebugDisplayFuzzyOptions paramName ["<files>"])
                          Just (IP.FetchOptions getOptions) -> do
                            pp <- Cli.getCurrentProjectPath
                            results <- liftIO $ getOptions env.codebase pp currentBranch
                            (,[]) <$> Cli.respond (DebugDisplayFuzzyOptions paramName (Text.unpack <$> results))
                          Nothing -> (,[]) <$> Cli.respond DebugFuzzyOptionsNoResolver
                        else pure ((), [])
                  )
                  ()
                  params
                  args
            Nothing -> Cli.respond $ DebugFuzzyOptionsNoCommand command
        DebugLSPFoldRangesI -> DebugFoldRanges.debugFoldRanges
        DebugLSPNameCompletionI prefix -> LSPDebug.debugLspNameCompletion prefix
        DebugNameDiffI fromSCH toSCH -> do
          (fromCH, toCH) <-
            Cli.runTransactionWithRollback \abort -> do
              fromCH <- Cli.resolveShortCausalHashToCausalHash abort fromSCH
              toCH <- Cli.resolveShortCausalHashToCausalHash abort toSCH
              pure (fromCH, toCH)
          output <-
            Cli.runTransaction do
              fromBranch <- Codebase.expectCausalBranchByCausalHash fromCH >>= V2Causal.value
              toBranch <- Codebase.expectCausalBranchByCausalHash toCH >>= V2Causal.value
              treeDiff <- V2Branch.Diff.diffBranches fromBranch toBranch
              nameChanges <- V2Branch.Diff.allNameChanges Nothing treeDiff
              pure (DisplayDebugNameDiff nameChanges)
          Cli.respond output
        DebugNumberedArgsI -> do
          schLength <- Cli.runTransaction Codebase.branchHashLength
          numArgs <- use #numberedArgs
          Cli.respond (DumpNumberedArgs schLength numArgs)
        DebugSynhashTermI name -> handleDebugSynhashTerm name
        DebugTabCompletionI inputs -> do
          pp <- Cli.getCurrentProjectPath
          let completionFunc = Completion.haskelineTabComplete IP.patternMap env.codebase env.authHTTPClient pp
          (_, completions) <- liftIO $ completionFunc (reverse (unwords inputs), "")
          Cli.respond (DisplayDebugCompletions completions)
        DebugTermI isVerbose hqName -> DebugDefinition.debugTerm isVerbose hqName
        DebugTypeI hqName -> DebugDefinition.debugDecl hqName
        IntermediateCodeI optimized hqName -> DebugDefinition.intermediateCode optimized hqName
        DebugTypecheckedUnisonFileI -> do
          hqLength <- Cli.runTransaction Codebase.hashLength
          uf <- Cli.expectLatestTypecheckedFile
          let datas, effects, terms :: [(Name, Reference.Id)]
              datas = [(Name.unsafeParseVar v, r) | (v, (r, _d)) <- Map.toList $ UF.dataDeclarationsId' uf]
              effects = [(Name.unsafeParseVar v, r) | (v, (r, _e)) <- Map.toList $ UF.effectDeclarationsId' uf]
              terms = [(Name.unsafeParseVar v, r) | (v, (_, r, _wk, _tm, _tp)) <- Map.toList $ UF.hashTermsId uf]
          Cli.respond $ DumpUnisonFileHashes hqLength datas effects terms
        DeleteBranchI name -> handleDeleteBranch name
        DeleteI force which target -> handleDelete force which target
        DeleteNamespaceI insistence path -> handleDeleteNamespace input insistence path
        DeleteProjectI name -> handleDeleteProject name
        DiffBranchI alice bob -> handleDiffBranch alice bob
        DiffNamespaceI before after -> do
          beforeLoc <- traverse ProjectUtils.resolveBranchRelativePath before
          beforeBranch0 <- Branch.head <$> resolveBranchId2 before
          afterLoc <- traverse ProjectUtils.resolveBranchRelativePath after
          afterBranch0 <- Branch.head <$> resolveBranchId2 after
          case (Branch.isEmpty0 beforeBranch0, Branch.isEmpty0 afterBranch0) of
            (True, True) -> Cli.returnEarly . NamespaceEmpty $ (beforeLoc Nel.:| [afterLoc])
            (True, False) -> Cli.returnEarly . NamespaceEmpty $ (beforeLoc Nel.:| [])
            (False, True) -> Cli.returnEarly . NamespaceEmpty $ (afterLoc Nel.:| [])
            (False, False) -> pure ()
          (ppe, diff) <- diffHelper beforeBranch0 afterBranch0
          Cli.respondNumbered (ShowDiffNamespace beforeLoc afterLoc ppe diff)
        DisplayI outputLoc namesToDisplay -> traverse_ (displayI outputLoc) namesToDisplay
        DocsI srcs -> for_ srcs docsI
        DocsToHtmlI namespacePath' sourceDirectory -> do
          projPath <- ProjectUtils.resolveBranchRelativePath namespacePath'
          branch <- Cli.getBranchFromProjectPath projPath
          _evalErrs <- liftIO $ (Backend.docsInBranchToHtmlFiles env.sandboxedRuntime env.codebase branch sourceDirectory)
          pure ()
        DocToMarkdownI docName -> do
          names <- Cli.currentNames
          let pped = PPED.makePPED (PPE.hqNamer 10 names) (PPE.suffixifyByHash names)
          docRefs <- Cli.runTransaction do
            hqLength <- Codebase.hashLength
            let nameSearch = NameSearch.makeNameSearch hqLength names
            Backend.docsForDefinitionName env.codebase nameSearch Names.IncludeSuffixes docName
          mdText <- liftIO do
            for docRefs \docRef -> do
              Identity (_, _, doc, _evalErrs) <- Backend.renderDocRefs pped (Pretty.Width 80) env.codebase env.runtime (Identity docRef)
              pure . Md.toText $ Md.toMarkdown doc
          Cli.respond $ Output.MarkdownOut (Text.intercalate "\n---\n" mdText)
        EditDependentsI outputLoc name -> handleEditDependents outputLoc name
        EditNamespaceI outputLoc paths -> handleEditNamespace outputLoc paths
        ExecuteI prof main args -> handleRun prof main args
        FindShallowI pathArg -> handleLs pathArg
        FindI isVerbose fscope ws -> handleFindI isVerbose fscope ws input
        ForkLocalBranchI src0 dest0 -> do
          (srcb, branchEmpty) <-
            case src0 of
              Left hash -> (,WhichBranchEmptyHash hash) <$> Cli.resolveShortCausalHash hash
              Right path' -> do
                srcPP <- ProjectUtils.resolveBranchRelativePath path'
                srcb <- Cli.getBranchFromProjectPath srcPP
                pure (srcb, WhichBranchEmptyPath srcPP)
          description <- inputDescription input
          dest <- ProjectUtils.resolveBranchRelativePath dest0
          ok <- Cli.updateAtM description dest (const $ pure srcb)
          Cli.respond
            if ok
              then Success
              else BranchEmpty branchEmpty
        HistoryI resultsCap diffCap from -> do
          handleHistory resultsCap diffCap from
        HistoryCommentI toAnnotate message -> do
          handleHistoryComment toAnnotate message
        IOTestAllI -> Tests.handleAllIOTests
        IOTestI main -> Tests.handleIOTest main
        LibInstallI remind libdep -> handleInstallLib remind libdep
        LibInstallLocalI src destLibName -> handleInstallLocalLib src destLibName
        ListDependenciesI hq -> handleDependencies hq
        ListDependentsI hq -> handleDependents hq
        LoadI maybePath -> handleLoad maybePath
        MakeStandaloneI output main -> doCompile False output main
        BundleI output main -> handleBundle (doCompile False) output main
        MergeBuiltinsI opath -> do
          description <- inputDescription input
          -- these were added once, but maybe they've changed and need to be
          -- added again.
          let uf =
                UF.typecheckedUnisonFile
                  (Map.fromList Builtin.builtinDataDecls)
                  (Map.fromList Builtin.builtinEffectDecls)
                  [Builtin.builtinTermsSrc Intrinsic]
                  mempty
                  mempty
                  mempty
          Cli.runTransaction (Codebase.addDefsToCodebase env.codebase uf)
          -- add the names; note, there are more names than definitions
          -- due to builtin terms; so we don't just reuse `uf` above.
          let srcb = BranchUtil.fromNames Builtin.names
          currentPath <- Cli.getCurrentPath
          let destPath = case opath of
                Just path -> Path.resolve currentPath path
                Nothing -> Path.descend currentPath NameSegment.builtinSegment
          pp <- set PP.absPath_ destPath <$> Cli.getCurrentProjectPath
          _ <- Cli.updateAtM description pp \destb ->
            liftIO (Branch.merge'' (Codebase.lca env.codebase) Branch.RegularMerge srcb destb)
          Cli.respond Success
        MergeCommitI ->
          Cli.returnEarly (Output.Literal "The `merge.commit` command has been removed in favor of `update`.")
        MergeI branch -> handleMerge branch
        MergeIOBuiltinsI opath -> do
          description <- inputDescription input
          -- these were added once, but maybe they've changed and need to be
          -- added again.
          let uf =
                UF.typecheckedUnisonFile
                  (Map.fromList Builtin.builtinDataDecls)
                  (Map.fromList Builtin.builtinEffectDecls)
                  [Builtin.builtinTermsSrc Intrinsic]
                  mempty
                  mempty
                  mempty
          Cli.runTransaction do
            Codebase.addDefsToCodebase env.codebase uf
            -- these have not necessarily been added yet
            Codebase.addDefsToCodebase env.codebase IOSource.typecheckedFile'
          -- add the names; note, there are more names than definitions
          -- due to builtin terms; so we don't just reuse `uf` above.
          let names0 = Builtin.names <> UF.typecheckedToNames IOSource.typecheckedFile'
          let srcb = BranchUtil.fromNames names0
          currentPath <- Cli.getCurrentPath
          let destPath = case opath of
                Just path -> Path.resolve currentPath path
                Nothing -> Path.descend currentPath NameSegment.builtinSegment
          pp <- set PP.absPath_ destPath <$> Cli.getCurrentProjectPath
          _ <- Cli.updateAtM description pp \destb ->
            liftIO (Branch.merge'' (Codebase.lca env.codebase) Branch.RegularMerge srcb destb)
          Cli.respond Success
        MoveAllI src' dest' -> do
          hasConfirmed <- confirmedCommand input
          desc <- inputDescription input
          handleMoveAll hasConfirmed src' dest' desc
        MoveBranchI src' dest' -> do
          hasConfirmed <- confirmedCommand input
          description <- inputDescription input
          doMoveBranch description hasConfirmed src' dest'
        MoveTermI src' dest' -> doMoveTerm src' dest' =<< inputDescription input
        MoveToI sources dest -> handleMoveTo sources dest =<< inputDescription input
        MoveTypeI src' dest' -> doMoveType src' dest' =<< inputDescription input
        MarkGivenI hq -> handleMarkGiven hq
        UnmarkGivenI hq -> handleUnmarkGiven hq
        GivensI -> handleGivens
        NamesI global queries -> mapM_ (handleNames global) queries
        RenameI src newNameSeg -> handleRename src newNameSeg =<< inputDescription input
        NamespaceDependenciesI _ ->
          Cli.respond $
            Output.Literal $
              P.wrap $
                "The `namespace.dependencies` command has been replaced by `todo`. Run `todo` instead."
        PopBranchI -> do
          success <- Cli.popd
          when (not success) (Cli.respond StartOfCurrentPathHistory)
        ProjectCreateI tryDownloadingBase name -> void $ projectCreate tryDownloadingBase name
        ProjectRenameI name -> handleProjectRename name
        ProjectSwitchI name -> projectSwitch name
        ProjectsI -> handleProjects
        ShareProjectSearchI query -> handleShareProjectSearch query
        ShareSearchI query filter_ -> handleShareSearch query filter_
        ShareSourceI ref -> handleShareSource ref
        ShareRenderI ref -> handleShareRender ref
        ShareDocsI ref -> handleShareDocs ref
        ShareReleasesI handle slug -> handleShareReleases handle slug
        ShareReleaseDetailI ref -> handleShareReleaseDetail ref
        PullI sourceTarget pullMode -> handlePull sourceTarget pullMode
        PushRemoteBranchI pushRemoteBranchInput -> handlePushRemoteBranch pushRemoteBranchInput
        QuitI -> Cli.haltRepl
        ReleaseDraftI semver -> handleReleaseDraft semver
        ResetI newRoot mtarget -> do
          newRoot <- resolveBranchId2 newRoot
          target <-
            case mtarget of
              Nothing -> Cli.getCurrentProjectPath
              Just unresolvedProjectAndBranch -> do
                targetProjectAndBranch <- ProjectUtils.resolveProjectBranch (second Just unresolvedProjectAndBranch)
                pure $ PP.projectBranchRoot targetProjectAndBranch
          description <- inputDescription input
          _ <- Cli.updateAt description target (const newRoot)
          Cli.respond Success
        SaveExecuteResultI resultName -> handleAddRun input resultName
        SignatureI query -> handleSignature query
        ShowDefinitionI outputLoc showDefinitionScope query -> handleShowDefinition outputLoc showDefinitionScope query
        ShowGlobalReflogI -> Reflogs.showGlobalReflog
        ShowProjectBranchReflogI mayProjBranch -> Reflogs.showProjectBranchReflog mayProjBranch
        ShowProjectReflogI mayProj -> Reflogs.showProjectReflog mayProj
        ShowRootReflogI -> do
          let numEntriesToShow = 500
          (schLength, entries) <-
            Cli.runTransaction $
              (,) <$> Codebase.branchHashLength <*> Codebase.getDeprecatedRootReflog numEntriesToShow
          let moreEntriesToLoad = length entries == numEntriesToShow
          let expandedEntries = List.unfoldr expandEntries (entries, Nothing, moreEntriesToLoad)
          let (shortEntries, numberedEntries) =
                unzip $
                  expandedEntries <&> \(time, hash, reason) ->
                    let (exp, sa) = (SCH.fromHash schLength &&& SA.Namespace) hash
                     in ((time, exp, reason), sa)
          Cli.setNumberedArgs numberedEntries
          Cli.respond $ ShowReflog shortEntries
          where
            expandEntries ::
              ([Reflog.Entry CausalHash Text], Maybe CausalHash, Bool) ->
              Maybe ((Maybe UTCTime, CausalHash, Text), ([Reflog.Entry CausalHash Text], Maybe CausalHash, Bool))
            expandEntries ([], Just expectedHash, moreEntriesToLoad) =
              if moreEntriesToLoad
                then Nothing
                else Just ((Nothing, expectedHash, "history starts here"), ([], Nothing, moreEntriesToLoad))
            expandEntries ([], Nothing, _moreEntriesToLoad) = Nothing
            expandEntries (entries@(Reflog.Entry {time, fromRootCausalHash, toRootCausalHash, reason} : rest), mayExpectedHash, moreEntriesToLoad) =
              Just $
                case mayExpectedHash of
                  Just expectedHash
                    | expectedHash == toRootCausalHash -> ((Just time, toRootCausalHash, reason), (rest, Just fromRootCausalHash, moreEntriesToLoad))
                    -- Historical discontinuity, insert a synthetic entry
                    | otherwise -> ((Nothing, toRootCausalHash, "(external change)"), (entries, Nothing, moreEntriesToLoad))
                  -- No expectation, either because this is the most recent entry or
                  -- because we're recovering from a discontinuity
                  Nothing -> ((Just time, toRootCausalHash, reason), (rest, Just fromRootCausalHash, moreEntriesToLoad))
        StructuredFindI spec -> handleStructuredFindI spec
        StructuredFindReplaceI spec target -> handleStructuredFindReplaceI spec target
        SwitchBranchI path' -> do
          path <- Cli.resolvePath' path'
          branchExists <- Cli.branchExistsAtPath' path'
          when (not branchExists) (Cli.respond $ CreatedNewBranch (path ^. PP.absPath_))
          Cli.cd (path ^. PP.absPath_)
        SyncFromCodebaseI srcCodebasePath srcBranch destBranch -> do
          description <- inputDescription input
          SyncV2.handleSyncFromCodebase description srcCodebasePath srcBranch destBranch
        SyncFromFileI syncFileSrc projectBranchName -> do
          description <- inputDescription input
          SyncV2.handleSyncFromFile description syncFileSrc projectBranchName
        SyncToFileI syncFileDest projectBranchName -> SyncV2.handleSyncToFile syncFileDest projectBranchName
        TestI testInput -> Tests.handleTest testInput
        TextFindI allowLib ws -> handleTextFindI allowLib ws
        TodoI -> handleTodo
        UiI path' -> openUI path'
        UndoI -> do
          description <- inputDescription input
          (current, target) <- moveAlongReflog (\headId entry -> Queries.before entry headId) NothingToUndo description
          (ppe, diff) <- diffHelper target current
          Cli.respondNumbered (Output.ShowDiffAfterUndo ppe diff)
        RedoI -> do
          description <- inputDescription input
          (current, target) <- moveAlongReflog Queries.before NothingToRedo description
          (ppe, diff) <- diffHelper current target
          Cli.respondNumbered (Output.ShowDiffAfterRedo ppe diff)
        UpI -> do
          path0 <- Cli.getCurrentPath
          whenJust (Path.ascend path0) Cli.cd
        Update2I maybePath -> do
          for_ maybePath (handleLoad . Just)
          handleUpdate2
        DiffUpdateI -> DiffUpdate.handleDiffUpdate
        UpdateBuiltinsI -> Cli.respond NotImplemented
        UpgradeCommitI -> Cli.returnEarly (Output.Literal "The `upgrade.commit` command has been removed in favor of `update`.")
        UpgradeI libs -> handleUpgrade libs
        VersionI -> Cli.respond $ PrintVersion env.ucmVersion
        WatchI path -> case env.watchState of
          Nothing -> Cli.respond Output.WatchDisabled
          Just ws -> do
            result <- liftIO $ Watch.watchPath ws path
            Cli.respond $ Output.WatchAddResult result path
        UnwatchI paths -> case env.watchState of
          Nothing -> Cli.respond Output.WatchDisabled
          Just ws -> do
            -- Process each path and collect results
            results <- for paths \path -> do
              canonPath <- liftIO $ makeAbsolute path
              success <- liftIO $ Watch.unwatchPath ws canonPath
              pure (path, canonPath, success)
            let (removed, failed) = List.partition (\(_, _, success) -> success) results
            let removedPaths = [canonPath | (_, canonPath, _) <- removed]
            let failedPaths = [path | (path, _, _) <- failed]
            remainingPaths <- liftIO $ Set.toList <$> Watch.getWatchedPaths ws
            Cli.respondNumbered $ Output.WatchRemoved removedPaths failedPaths remainingPaths
        WatchListI -> case env.watchState of
          Nothing -> Cli.respond Output.WatchDisabled
          Just ws -> do
            watchedPaths <- liftIO $ Set.toList <$> Watch.getWatchedPaths ws
            Cli.respondNumbered $ Output.WatchList watchedPaths

inputDescription :: Input -> Cli Text
inputDescription input =
  case input of
    AliasTermI force src0 dest0 -> do
      src <- hhqs' src0
      dest <- ps' dest0
      pure ((if force then "debug.alias.term.force " else "alias.term ") <> src <> " " <> dest)
    AliasManyI srcs0 dest0 -> do
      srcs <- traverse hqs srcs0
      dest <- p' dest0
      pure ("alias.many " <> Text.intercalate " " srcs <> " " <> dest)
    CreateAuthorI id name -> pure ("create.author " <> NameSegment.toEscapedText id <> " " <> name)
    BranchSquashI {} -> wat
    DebugFormatI -> wat
    DebugFuzzyOptionsI {} -> wat
    DebugLSPFoldRangesI -> wat
    DebugTermI {} -> wat
    DebugTypeI {} -> wat
    IntermediateCodeI optimized hq -> pure ((if optimized then "ir.optimized " else "ir ") <> HQ.toText hq)
    DocToMarkdownI {} -> wat
    EditNamespaceI {} -> wat
    ExecuteI {} -> wat
    ForkLocalBranchI src0 dest0 -> do
      src <- either (pure . Text.pack . show) brp src0
      dest <- brp dest0
      pure ("fork " <> src <> " " <> dest)
    MergeBuiltinsI Nothing -> pure "builtins.merge"
    MergeBuiltinsI (Just path) -> fmap ("builtins.merge " <>) . p' $ Path.RelativePath' path
    MergeIOBuiltinsI Nothing -> pure "builtins.mergeio"
    MergeIOBuiltinsI (Just path) -> fmap ("builtins.mergeio " <>) . p' $ Path.RelativePath' path
    MoveAllI src0 dest0 -> do
      src <- p' src0
      dest <- p' dest0
      pure ("move " <> src <> " " <> dest)
    MoveBranchI src0 dest0 -> do
      src <- p' src0
      dest <- p' dest0
      pure ("move.namespace " <> src <> " " <> dest)
    MoveTermI src0 dest0 -> do
      src <- hqs' src0
      dest <- ps' dest0
      pure ("move.term " <> src <> " " <> dest)
    MoveToI srcs0 dest0 -> do
      srcs <- traverse p' (toList srcs0)
      dest <- p' dest0
      pure ("moveTo " <> Text.intercalate " " srcs <> " " <> dest)
    MoveTypeI src0 dest0 -> do
      src <- hqs' src0
      dest <- ps' dest0
      pure ("move.type " <> src <> " " <> dest)
    RenameI src0 newSeg -> do
      src <- p' src0
      pure ("rename " <> src <> " " <> NameSegment.toEscapedText newSeg)
    ResetI newRoot tgt -> do
      hashTxt <- bid2 newRoot
      tgt <- case tgt of
        Nothing -> pure ""
        Just tgt -> do
          let tgtText = into @Text tgt
          pure (" " <> tgtText)
      pure (ProjectReflog.resetReasonPrefix <> hashTxt <> tgt)
    SyncFromCodebaseI fp srcBranch destBranch -> do
      pure $ "sync.from-file " <> into @Text fp <> " " <> into @Text srcBranch <> " " <> into @Text destBranch
    SyncFromFileI fp pab ->
      pure $ "sync.from-file " <> into @Text fp <> " " <> into @Text pab
    UndoI {} -> pure "undo"
    RedoI {} -> pure "redo"
    -- wat land
    AliasTypeI {} -> wat
    ApiI -> wat
    AuthLoginI {} -> wat
    BranchI {} -> wat
    BranchRenameI {} -> wat
    BranchesI {} -> wat
    ClearI {} -> wat
    CloneI {} -> wat
    ConfigSetI {} -> wat
    ConfigGetI {} -> wat
    CreateMessage {} -> wat
    DebugClearWatchI {} -> wat
    DebugDependentsGraph -> wat
    DebugDoctorI {} -> wat
    DebugDumpNamespaceSimpleI {} -> wat
    DebugDumpNamespacesI {} -> wat
    DebugLSPNameCompletionI {} -> wat
    DebugNameDiffI {} -> wat
    DebugNumberedArgsI {} -> wat
    DebugSynhashTermI {} -> wat
    DebugTabCompletionI {} -> wat
    DebugTypecheckedUnisonFileI {} -> wat
    DeleteBranchI {} -> wat
    DeleteI {} -> wat
    DeleteNamespaceI {} -> wat
    DeleteProjectI {} -> wat
    DiffBranchI {} -> wat
    DiffNamespaceI {} -> wat
    DisplayI {} -> wat
    DocsI {} -> wat
    DocsToHtmlI {} -> wat
    EditDependentsI {} -> wat
    FindI {} -> wat
    FindShallowI {} -> wat
    GivensI {} -> wat
    HistoryI {} -> wat
    IOTestAllI -> wat
    IOTestI {} -> wat
    HistoryCommentI {} -> wat
    LibInstallI {} -> wat
    LibInstallLocalI {} -> wat
    ListDependenciesI {} -> wat
    ListDependentsI {} -> wat
    LoadI {} -> wat
    MakeStandaloneI {} -> wat
    MarkGivenI {} -> wat
    UnmarkGivenI {} -> wat
    BundleI {} -> wat
    MergeCommitI {} -> wat
    MergeI {} -> wat
    NamesI {} -> wat
    NamespaceDependenciesI {} -> wat
    PopBranchI {} -> wat
    ProjectCreateI {} -> wat
    ProjectRenameI {} -> wat
    ProjectSwitchI {} -> wat
    ProjectsI -> wat
    ShareProjectSearchI {} -> wat
    ShareSearchI {} -> wat
    ShareSourceI {} -> wat
    ShareRenderI {} -> wat
    ShareDocsI {} -> wat
    ShareReleasesI {} -> wat
    ShareReleaseDetailI {} -> wat
    PullI {} -> wat
    PushRemoteBranchI {} -> wat
    QuitI {} -> wat
    ReleaseDraftI {} -> wat
    SaveExecuteResultI {} -> wat
    SignatureI {} -> wat
    ShowDefinitionI {} -> wat
    ShowGlobalReflogI {} -> wat
    ShowProjectBranchReflogI {} -> wat
    ShowProjectReflogI {} -> wat
    ShowRootReflogI {} -> wat
    StructuredFindI {} -> wat
    StructuredFindReplaceI {} -> wat
    SwitchBranchI {} -> wat
    SyncToFileI {} -> wat
    TestI {} -> wat
    TextFindI {} -> wat
    TodoI {} -> wat
    UiI {} -> wat
    UpI {} -> wat
    Update2I {} -> wat
    DiffUpdateI -> wat
    UpdateBuiltinsI -> wat
    UpgradeCommitI {} -> wat
    UpgradeI {} -> wat
    VersionI -> wat
    WatchI {} -> wat
    UnwatchI {} -> wat
    WatchListI -> wat
    CancelI -> wat
  where
    p' :: Path' -> Cli Text
    p' = fmap (into @Text) . Cli.resolvePath'
    brp :: BranchRelativePath -> Cli Text
    brp = fmap (into @Text) . ProjectUtils.resolveBranchRelativePath
    wat = error $ show input ++ " is not expected to alter the branch"
    hhqs' :: HQ'.HashOrHQ (Path.Split Path') -> Cli Text
    hhqs' = either (pure . SH.toText) hqs'
    hqs' :: HQ'.HashQualified (Path.Split Path') -> Cli Text
    hqs' = pure . HQ'.toTextWith (Path.toText . Path.unsplit)
    hqs = hqs' . fmap (first Path.RelativePath')
    ps' = p' . Path.unsplit
    bid2 :: BranchId2 -> Cli Text
    bid2 = \case
      Left sch -> pure $ into @Text sch
      Right p -> brp p

handleFindI ::
  Bool ->
  FindScope ->
  [String] ->
  Input ->
  Cli ()
handleFindI isVerbose fscope ws input = do
  Cli.Env {codebase} <- ask
  case fscope of
    FindLocal p -> do
      searchRoot <- Cli.resolvePath' p
      branch0 <- Cli.getBranch0FromProjectPath searchRoot
      let filteredBranch = Branch.withoutLib branch0
      let names = Branch.toNames filteredBranch
      -- Don't exclude anything from the pretty printer, since the type signatures we print for
      -- results may contain things in lib.
      currentNames <- Cli.currentNames
      let pped = PPED.makePPED (PPE.hqNamer 10 currentNames) (PPE.suffixifyByHash currentNames)
      let suffixifiedPPE = PPED.suffixifiedPPE pped
      results <- searchBranch0 codebase filteredBranch names
      if (null results)
        then do
          Cli.respond FindNoLocalMatches
          -- We've already searched everything else, so now we search JUST the
          -- names in lib.
          let mayOnlyLibBranch = branch0 & Branch.children_ %%~ \cs -> Map.singleton NameSegment.libSegment <$> Map.lookup NameSegment.libSegment cs
          case mayOnlyLibBranch of
            Nothing -> respondResults codebase suffixifiedPPE (Just p) []
            Just onlyLibBranch -> do
              -- Apply withoutTransitiveLibs to filter out transitive dependencies
              -- (lib.*.lib.*) while keeping direct dependencies (lib.*)
              let filteredLibBranch = Branch.withoutTransitiveLibs onlyLibBranch
              let onlyLibNames = Branch.toNames filteredLibBranch
              results <- searchBranch0 codebase filteredLibBranch onlyLibNames
              respondResults codebase suffixifiedPPE (Just p) results
        else respondResults codebase suffixifiedPPE (Just p) results
    FindLocalAndDeps p -> do
      searchRoot <- Cli.resolvePath' p
      branch0 <- Cli.getBranch0FromProjectPath searchRoot
      let filteredBranch = Branch.withoutTransitiveLibs branch0
      let names = Branch.toNames filteredBranch
      -- Don't exclude anything from the pretty printer, since the type signatures we print for
      -- results may contain things in lib.
      currentNames <- Cli.currentNames
      let pped = PPED.makePPED (PPE.hqNamer 10 currentNames) (PPE.suffixifyByHash currentNames)
      let suffixifiedPPE = PPED.suffixifiedPPE pped
      results <- searchBranch0 codebase filteredBranch names
      respondResults codebase suffixifiedPPE (Just p) results
    FindGlobal -> do
      Global.forAllProjectBranches \(projAndBranchNames, _ids) branch -> do
        let branch0 = Branch.head branch
        let projectRootNames = Names.makeAbsolute . Branch.toNames $ branch0
        let pped = PPED.makePPED (PPE.hqNamer 10 projectRootNames) (PPE.suffixifyByHash projectRootNames)
        results <- searchBranch0 codebase branch0 projectRootNames
        when (not $ null results) do
          Cli.setNumberedArgs $ fmap (SA.SearchResult Nothing) results
          results' <- Cli.runTransaction (Backend.loadSearchResults codebase results)
          Cli.respond $ GlobalFindBranchResults projAndBranchNames (PPED.suffixifiedPPE pped) isVerbose results'
  where
    searchBranch0 :: Codebase.Codebase m Symbol Ann -> Branch0 IO -> Names -> Cli [SearchResult]
    searchBranch0 codebase searchBranch names =
      case ws of
        [] -> pure (List.sortBy SR.compareByName (SR.fromNames names))
        -- given-set filter: list every term in the search branch whose
        -- metadata carries the @##Builtin.Given@ sentinel. Consumes
        -- 'Unison.Codebase.Givens.metadataValuesFor' through 'isGiven'.
        -- The metadata for a referent at @ns.foo@ lives in @ns@'s
        -- 'Star2', not in the parent's, so we must walk children and
        -- consult 'isGiven' at each level rather than checking the
        -- top-level branch alone.
        [":given"] -> do
          let givenReferents :: Set Referent
              givenReferents = collectGivenReferents searchBranch
          pure $
            (if isVerbose then uniqueBy SR.toReferent else id) $
              searchResultsFor names (Set.toList givenReferents) []
        -- type query
        ":" : ws -> do
          typ <- parseSearchType (show input) (unwords ws)
          let keepNamed = Set.intersection (Branch.deepReferents searchBranch)
          (noExactTypeMatches, matches) <- do
            Cli.runTransaction do
              matches <- keepNamed <$> Codebase.termsOfType codebase typ
              if null matches
                then (True,) . keepNamed <$> Codebase.termsMentioningType codebase typ
                else pure (False, matches)
          when noExactTypeMatches (Cli.respond NoExactTypeMatches)
          pure $
            -- in verbose mode, aliases are shown, so we collapse all
            -- aliases to a single search result; in non-verbose mode,
            -- a separate result may be shown for each alias
            (if isVerbose then uniqueBy SR.toReferent else id) $
              searchResultsFor names (Set.toList matches) []

        -- name query
        qs -> do
          let anythingBeforeHash :: Megaparsec.Parsec (L.Token Text) [Char] Text
              anythingBeforeHash = Text.pack <$> Megaparsec.takeWhileP Nothing (/= '#')
          let srs =
                searchBranchScored
                  names
                  Find.simpleFuzzyScore
                  (mapMaybe (HQ.parseTextWith anythingBeforeHash . Text.pack) qs)
          pure $ uniqueBy SR.toReferent srs
    respondResults :: Codebase.Codebase m Symbol Ann -> PPE.PrettyPrintEnv -> Maybe Path' -> [SearchResult] -> Cli ()
    respondResults codebase ppe searchRoot results = do
      Cli.setNumberedArgs $ fmap (SA.SearchResult searchRoot) results
      results' <- Cli.runTransaction (Backend.loadSearchResults codebase results)
      Cli.respond $ ListOfDefinitions fscope ppe isVerbose results'

-- | All referents under the supplied branch (recursive) whose
-- metadata at their containing namespace carries the given sentinel.
-- The metadata for a referent at @ns.foo@ lives in @ns@'s 'Star2',
-- so we walk children and consult 'Givens.isGiven' at each level
-- rather than checking the top-level branch alone.
collectGivenReferents :: Branch0 m -> Set Referent
collectGivenReferents = go
  where
    go b0 =
      let here :: Set Referent
          here =
            Set.fromList
              [ r
              | r <- Set.toList (R.dom (Star2.d1 (view Branch.terms_ b0))),
                Givens.isGiven r b0
              ]
          there :: Set Referent
          there =
            Set.unions
              [ go (Branch.head child)
              | child <- Map.elems (view Branch.children_ b0)
              ]
       in Set.union here there

doDisplay :: OutputLocation -> Names -> Term Symbol () -> Cli ()
doDisplay outputLoc names tm = do
  Cli.Env {codebase} <- ask
  loopState <- State.get
  let pped = PPED.makePPED (PPE.hqNamer 10 names) (suffixify names)
  let suffixifiedPPE = PPED.suffixifiedPPE pped
  (tms, typs) <- maybe mempty UF.indexByReference <$> Cli.getLatestTypecheckedFile
  let useCache = True
      evalTerm tm =
        fmap ErrorUtil.hush . fmap (fmap Term.unannotate) $
          RuntimeUtils.evalUnisonTermE Sandboxed suffixifiedPPE useCache (Term.amap (const External) tm)
      loadTerm (Reference.DerivedId r) = case Map.lookup r tms of
        Nothing -> fmap (fmap Term.unannotate) $ Cli.runTransaction (Codebase.getTerm codebase r)
        Just (_, tm, _) -> pure (Just $ Term.unannotate tm)
      loadTerm _ = pure Nothing
      loadDecl (Reference.DerivedId r) = case Map.lookup r typs of
        Nothing -> fmap (fmap $ DD.amap (const ())) $ Cli.runTransaction $ Codebase.getTypeDeclaration codebase r
        Just decl -> pure (Just $ DD.amap (const ()) decl)
      loadDecl _ = pure Nothing
      loadTypeOfTerm' (Referent.Ref (Reference.DerivedId r))
        | Just (_, _, ty) <- Map.lookup r tms = pure $ Just (void ty)
      loadTypeOfTerm' r = fmap (fmap void) . Cli.runTransaction . Codebase.getTypeOfReferent codebase $ r
  rendered <- DisplayValues.displayTerm pped loadTerm loadTypeOfTerm' evalTerm loadDecl tm
  mayFP <- case outputLoc of
    ConsoleLocation -> pure Nothing
    FileLocation path _ -> Just <$> Directory.canonicalizePath path
    LatestFileLocation _ -> traverse Directory.canonicalizePath $ fmap fst (loopState ^. #latestFile) <|> Just "scratch.u"
  whenJust mayFP \fp -> do
    liftIO $ prependFile fp (P.toPlain 80 $ rendered)
  Cli.respond $ DisplayRendered mayFP rendered
  where
    suffixify =
      case outputLoc of
        ConsoleLocation -> PPE.suffixifyByHash
        FileLocation _ _ -> PPE.suffixifyByHashName
        LatestFileLocation _ -> PPE.suffixifyByHashName

    prependFile :: FilePath -> Text -> IO ()
    prependFile filePath txt = do
      exists <- Directory.doesFileExist filePath
      if exists
        then do
          existing <- readUtf8 filePath
          writeUtf8 filePath (txt <> "\n\n" <> existing)
        else do
          writeUtf8 filePath txt

confirmedCommand :: Input -> Cli Bool
confirmedCommand i = do
  loopState <- State.get
  pure $ Just i == (loopState ^. #lastInput)

-- return `name` and `name.<everything>...`
_searchBranchPrefix :: Branch m -> Name -> [SearchResult]
_searchBranchPrefix b n = case Path.split (Path.fromName n) of
  Nothing -> []
  Just (init, last) -> case Branch.getAt init b of
    Nothing -> []
    Just b -> SR.fromNames . Names.prefix0 n $ names0
      where
        lastName = Name.fromSegment last
        subnames =
          Branch.toNames . Branch.head $
            Branch.getAt' (Path.singleton last) b
        rootnames =
          Names.filter (== lastName)
            . Branch.toNames
            . set Branch.children_ mempty
            $ Branch.head b
        names0 = rootnames <> Names.prefix0 lastName subnames

searchResultsFor :: Names -> [Referent] -> [Reference] -> [SearchResult]
searchResultsFor ns terms types =
  [ SR.termSearchResult ns name ref
  | ref <- terms,
    name <- toList (Names.namesForReferent ns ref)
  ]
    <> [ SR.typeSearchResult ns name ref
       | ref <- types,
         name <- toList (Names.namesForReference ns ref)
       ]

searchBranchScored ::
  forall score.
  (Ord score) =>
  Names ->
  (Text -> Text -> Maybe score) ->
  [HQ.HashQualified Text] ->
  [SearchResult]
searchBranchScored names0 score queries =
  nubOrd
    . fmap snd
    . List.sortBy (\(s0, r0) (s1, r1) -> compare s0 s1 <> SR.compareByName r0 r1)
    $ searchTermNamespace <> searchTypeNamespace
  where
    searchTermNamespace = queries >>= do1query
      where
        do1query :: HQ.HashQualified Text -> [(Maybe score, SearchResult)]
        do1query q = mapMaybe (score1hq q) (R.toList . Names.terms $ names0)
        score1hq :: HQ.HashQualified Text -> (Name, Referent) -> Maybe (Maybe score, SearchResult)
        score1hq query (name, ref) = case query of
          HQ.NameOnly qn ->
            pair qn
          HQ.HashQualified qn h
            | h `SH.isPrefixOf` Referent.toShortHash ref ->
                pair qn
          HQ.HashOnly h
            | h `SH.isPrefixOf` Referent.toShortHash ref ->
                Just (Nothing, result)
          _ -> Nothing
          where
            result = SR.termSearchResult names0 name ref
            pair qn =
              (\score -> (Just score, result)) <$> score qn (Name.toText name)
    searchTypeNamespace = queries >>= do1query
      where
        do1query :: HQ.HashQualified Text -> [(Maybe score, SearchResult)]
        do1query q = mapMaybe (score1hq q) (R.toList . Names.types $ names0)
        score1hq :: HQ.HashQualified Text -> (Name, Reference) -> Maybe (Maybe score, SearchResult)
        score1hq query (name, ref) = case query of
          HQ.NameOnly qn ->
            pair qn
          HQ.HashQualified qn h
            | h `SH.isPrefixOf` Reference.toShortHash ref ->
                pair qn
          HQ.HashOnly h
            | h `SH.isPrefixOf` Reference.toShortHash ref ->
                Just (Nothing, result)
          _ -> Nothing
          where
            result = SR.typeSearchResult names0 name ref
            pair qn =
              (\score -> (Just score, result)) <$> score qn (Name.toText name)

doCompile :: Bool -> String -> HQ.HashQualified Name -> Cli ()
doCompile profile output main = do
  Cli.Env {codebase, runtime} <- ask
  (_, ref, _, _) <- resolveMainRef "compile" main
  names <- Cli.currentNames
  let pped = PPED.makePPED (PPE.hqNamer 10 names) (PPE.suffixifyByHash names)
  let ppe = pped.suffixifiedPPE
  let codeLookup = () <$ Codebase.codebaseToCodeLookup codebase
      outf = output <> ".uc"
      copts = Runtime.defaultCompileOpts {Runtime.profile = profile}
  whenJustM
    ( liftIO $
        Runtime.compileTo runtime copts codeLookup ppe ref outf
    )
    (Cli.returnEarly . EvaluationFailure id)

displayI ::
  OutputLocation ->
  HQ.HashQualified Name ->
  Cli ()
displayI outputLoc hq = do
  let useRoot = any Name.isAbsolute hq
  (names, pped) <-
    if useRoot
      then do
        root <- Cli.getCurrentProjectRoot
        let root0 = Branch.head root
        let names = Names.makeAbsolute $ Branch.toNames root0
        let pped = PPED.makePPED (PPE.hqNamer 10 names) (suffixify names)
        pure (names, pped)
      else do
        names <- Cli.currentNames
        let pped = PPED.makePPED (PPE.hqNamer 10 names) (suffixify names)
        pure (names, pped)
  let suffixifiedPPE = PPE.suffixifiedPPE pped
  let bias = maybeToList $ HQ.toName hq
  latestTypecheckedFile <- Cli.getLatestTypecheckedFile
  case addWatch (Text.unpack (HQ.toText hq)) latestTypecheckedFile of
    Nothing -> do
      let results = Names.lookupHQTerm Names.IncludeSuffixes hq names
      ref <-
        Set.asSingleton results & onNothing do
          Cli.returnEarly
            if Set.null results
              then SearchTermsNotFound [hq]
              else TermAmbiguous suffixifiedPPE hq results
      let tm = Term.fromReferent External ref
      tm <- RuntimeUtils.evalUnisonTerm Sandboxed (PPE.biasTo bias $ suffixifiedPPE) True tm
      doDisplay outputLoc names (Term.unannotate tm)
    Just (toDisplay, unisonFile) -> do
      let namesWithDefinitionsFromFile = UF.addNamesFromTypeCheckedUnisonFile unisonFile names
      let filePPED = PPED.makePPED (PPE.hqNamer 10 namesWithDefinitionsFromFile) (suffixify namesWithDefinitionsFromFile)

      let suffixifiedFilePPE = PPE.biasTo bias $ PPE.suffixifiedPPE filePPED
      (_, watches) <-
        evalUnisonFile Sandboxed suffixifiedFilePPE unisonFile [] & onLeftM \err ->
          Cli.returnEarly (Output.EvaluationFailure id err)
      (_, _, _, _, tm, _) <-
        Map.lookup toDisplay watches & onNothing (error $ "Evaluation dropped a watch expression: " <> Text.unpack (HQ.toText hq))
      let ns = UF.addNamesFromTypeCheckedUnisonFile unisonFile names
      doDisplay outputLoc ns tm
  where
    suffixify =
      case outputLoc of
        ConsoleLocation -> PPE.suffixifyByHash
        FileLocation _ _ -> PPE.suffixifyByHashName
        LatestFileLocation _ -> PPE.suffixifyByHashName

docsI :: Name -> Cli ()
docsI src = do
  isDefined <- printWhatIsDocumented src
  findInScratchfileByName isDefined
  where
    {- Given `docs foo`, we look for docs in 3 places, in this order:
       (fileByName) First check the file for `foo.doc`, and if found do `display foo.doc`
       (codebaseByName) Lastly check for `foo.doc` in the codebase and if found do `display foo.doc`
    -}
    dotDoc :: HQ.HashQualified Name
    dotDoc = HQ.NameOnly . Name.joinDot src $ Name.fromSegment NameSegment.docSegment

    findInScratchfileByName :: Bool -> Cli ()
    findInScratchfileByName isDefined = do
      env <- ask
      names <- Cli.currentNames
      namesInFile <- Cli.getNamesFromLatestFile
      case Names.lookupHQTerm Names.IncludeSuffixes dotDoc namesInFile of
        s | Set.size s == 1 -> do
          -- the displayI command expects full term names, so we resolve
          -- the hash back to its full name in the file
          displayI ConsoleLocation (Names.longestTermName 10 (Set.findMin s) namesInFile)
        s
          -- A program can't know ahead of time what's documented, so this isn't an error for it, unlike a name that
          -- doesn't exist.
          | env.unattended,
            isDefined,
            Set.null s,
            Set.null (Names.lookupHQTerm Names.IncludeSuffixes dotDoc names) ->
              Cli.respond (NoDocumentation src)
        _ -> displayI ConsoleLocation dotDoc

-- | Print what `docs foo` is about before its documentation: the heading of the type named `foo` if there is one, and
-- otherwise the type signature of each term named `foo`. This looks in the latest typechecked file as well as the
-- codebase, so it works for definitions that are only in the scratch file. Returns whether there was anything to print.
printWhatIsDocumented :: Name -> Cli Bool
printWhatIsDocumented src = do
  Cli.Env {codebase} <- ask
  names <- Cli.currentNames
  namesInFile <- Cli.getNamesFromLatestFile
  typecheckedFile <- Cli.getLatestTypecheckedFile
  let allNames = namesInFile <> names
  let hq = HQ.NameOnly src
  let ppe = PPED.suffixifiedPPE (PPED.makePPED (PPE.hqNamer 10 allNames) (PPE.suffixifyByHash allNames))
  let typesInFile =
        case typecheckedFile of
          Nothing -> Map.empty
          Just tf -> Map.fromList [(ref, typ) | (_, ref, _, _, typ) <- Map.elems (UF.hashTerms tf)]
  let declsInFile =
        case typecheckedFile of
          Nothing -> Map.empty
          Just tf ->
            Map.fromList $
              [(ref, Right decl) | (ref, decl) <- Map.elems (UF.dataDeclarations' tf)]
                ++ [(ref, Left decl) | (ref, decl) <- Map.elems (UF.effectDeclarations' tf)]
  termSignatures <-
    for (Set.toList (Names.lookupHQTerm Names.IncludeSuffixes hq allNames)) \ref -> do
      mtyp <- case ref of
        Referent.Ref r | Just typ <- Map.lookup r typesInFile -> pure (Just typ)
        _ -> Cli.runTransaction (Codebase.getTypeOfReferent codebase ref)
      pure case mtyp of
        Just typ -> TypePrinter.prettySignaturesCT ppe [(ref, hq, typ)]
        Nothing -> []
  typeHeadings <-
    for (Set.toList (Names.lookupHQType Names.IncludeSuffixes hq allNames)) \case
      ref
        | Just decl <- Map.lookup ref declsInFile ->
            pure [P.syntaxToColor (DeclPrinter.prettyDeclHeader DeclPrinter.RenderUniqueTypeGuids'No hq decl)]
      Reference.DerivedId refId ->
        Cli.runTransaction (Codebase.getTypeDeclaration codebase refId) <&> \case
          Just decl -> [P.syntaxToColor (DeclPrinter.prettyDeclHeader DeclPrinter.RenderUniqueTypeGuids'No hq decl)]
          Nothing -> []
      Reference.Builtin _ -> pure []
  -- A type's constructors have its name too (`Thing.Thing`), so when there is a type, just show the type.
  case (concat typeHeadings, concat termSignatures) of
    ([], []) -> pure False
    ([], signatures) -> True <$ Cli.respond (DisplayDefinitions (P.lines signatures))
    (headings, _) -> True <$ Cli.respond (DisplayDefinitions (P.lines headings))

lexedSource :: Text -> Text -> Cli (Text, [L.Token L.Lexeme])
lexedSource name src = do
  let tokens = L.lexer (Text.unpack name) (Text.unpack src)
  pure (src, tokens)

parseSearchType :: SrcLoc -> String -> Cli (Type Symbol Ann)
parseSearchType srcLoc typ = Type.removeAllEffectVars <$> parseType srcLoc typ

-- | A description of where the given parse was triggered from, for error messaging purposes.
type SrcLoc = String

parseType :: SrcLoc -> String -> Cli (Type Symbol Ann)
parseType input src = do
  -- `show Input` is the name of the "file" being lexed
  lexed <- lexedSource (Text.pack input) (Text.pack src)
  names <- Cli.currentNames
  let parsingEnv =
        Parser.ParsingEnv
          { uniqueNames = mempty,
            uniqueTypeGuid = \_ -> pure Nothing,
            names,
            maybeNamespace = Nothing,
            localNamespacePrefixedTypesAndConstructors = mempty
          }
  typ <-
    Parsers.parseType (Text.unpack (fst lexed)) parsingEnv & onLeftM \err ->
      Cli.returnEarly (TypeParseError src err)

  Type.bindNames Name.unsafeParseVar Name.toVar Set.empty names (Type.generalizeLowercase mempty typ) & onLeft \errs ->
    Cli.returnEarly (ParseResolutionFailures src (toList errs))

-- Adds a watch expression of the given name to the file, if
-- it would resolve to a TLD in the file. Returns the freshened
-- variable name and the new typechecked file.
--
-- Otherwise, returns `Nothing`.
addWatch ::
  (Var v) =>
  String ->
  Maybe (TypecheckedUnisonFile v Ann) ->
  Maybe (v, TypecheckedUnisonFile v Ann)
addWatch _watchName Nothing = Nothing
addWatch watchName (Just uf) = do
  let components = join $ UF.topLevelComponents uf
  let mainComponent = filter ((\v -> Var.nameStr v == watchName) . view _1) components
  case mainComponent of
    [(v, ann, tm, ty)] ->
      Just $
        let v2 = Var.freshIn (Set.fromList [v]) v
            a = ABT.annotation tm
         in ( v2,
              UF.typecheckedUnisonFile
                (UF.dataDeclarationsId' uf)
                (UF.effectDeclarationsId' uf)
                (UF.topLevelComponents' uf)
                (UF.watchComponents uf <> [(WK.RegularWatch, [(v2, ann, Term.var a v, ty)])])
                (UF.givenBindings' uf)
                (UF.classBindings' uf)
            )
    _ -> addWatch watchName Nothing

resolveBranchId2 :: BranchId2 -> Cli (Branch IO)
resolveBranchId2 = \case
  Left sch -> Cli.resolveShortCausalHash sch
  Right brp -> do
    pp <- ProjectUtils.resolveBranchRelativePath brp
    Cli.Env {codebase} <- ask
    fromMaybe Branch.empty <$> liftIO (Codebase.getBranchAtProjectPath codebase pp)
