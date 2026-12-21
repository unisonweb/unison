{-# LANGUAGE RecordWildCards #-}

module Unison.LSP.FileAnalysis
  ( checkFileByUri,
    checkFileContents,
    getFileAnalysis,
    ppedForFile,
    getFileSummary,
    ppedForFileHelper,
    fileAnalysisWorker,
    getFileDefLocations,
    getFileNames,
    analyseNotes,
  )
where

import Control.Lens
import Control.Monad.Reader
import Crypto.Random qualified as Random
import Data.Align (alignWith)
import Data.Align qualified as Align
import Data.Foldable
import Data.Foldable qualified as Foldable
import Data.IntervalMap.Lazy (IntervalMap)
import Data.IntervalMap.Lazy qualified as IM
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.These
import Data.Zip qualified as Zip
import Language.LSP.Protocol.Lens (HasCodeAction (codeAction), HasEdit (edit), HasIsPreferred (isPreferred), HasRange (range), HasUri (uri))
import Language.LSP.Protocol.Lens qualified as LSPTypes
import Language.LSP.Protocol.Types
  ( Diagnostic,
    Position (Position),
    Range (Range),
    TextDocumentIdentifier (TextDocumentIdentifier),
    TextEdit (TextEdit),
    Uri (getUri),
    WorkspaceEdit (..),
  )
import Unison.ABT qualified as ABT
import Unison.Cli.TypeCheck (computeTypecheckingEnvironment)
import Unison.Cli.TypeCheck qualified as Cli.TypeCheck
import Unison.Cli.UniqueTypeGuidLookup qualified as Cli
import Unison.Codebase qualified as Codebase
import Unison.Codebase.Branch qualified as Branch
import Unison.Codebase.Editor.HandleInput.Load (insertAboveFold, pulledInDefinitions, pulledInHeader, pulledInStarts)
import Unison.DataDeclaration qualified as DD
import Unison.Debug qualified as Debug
import Unison.FileParsers (ShouldUseTndr (..))
import Unison.FileParsers qualified as FileParsers
import Unison.KindInference.Error qualified as KindInference
import Unison.LSP.Conversions
import Unison.LSP.Conversions qualified as Cv
import Unison.LSP.Diagnostics (DiagnosticSeverity (..), mkDiagnostic, reportDiagnostics, setDiagnosticCode)
import Unison.LSP.FileAnalysis.UnusedBindings qualified as UnusedBindings
import Unison.LSP.Orphans ()
import Unison.LSP.Types
import Unison.LSP.VFS qualified as VFS
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.Names (Names)
import Unison.Names qualified as Names
import Unison.Parser.Ann (Ann, isFileAnn)
import Unison.Parsers qualified as Parsers
import Unison.Pattern qualified as Pattern
import Unison.Prelude
import Unison.PrettyPrintEnv (PrettyPrintEnv)
import Unison.PrettyPrintEnv qualified as PPE
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.PrintError qualified as PrintError
import Unison.Reference (Reference)
import Unison.Referent qualified as Referent
import Unison.Result (Note)
import Unison.Result qualified as Result
import Unison.Symbol (Symbol)
import Unison.Syntax.HashQualifiedPrime qualified as HQ' (toText)
import Unison.Syntax.Lexer.Unison qualified as L
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.NameSegment qualified as NameSegment
import Unison.Syntax.Parser qualified as Parser
import Unison.Syntax.TypePrinter qualified as TypePrinter
import Unison.Term qualified as Term
import Unison.Type qualified as Type
import Unison.Typechecker qualified as Typechecker
import Unison.Typechecker.Context qualified as Context
import Unison.Typechecker.GivenResolver qualified as GR
import Unison.Typechecker.TypeError qualified as TypeError
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UF
import Unison.UnisonFile.Summary (FileSummary (..), fileDefLocations)
import Unison.UnisonFile.Summary qualified as FileSummary
import Unison.Util.Monoid (foldMapM)
import Unison.Util.Pretty qualified as Pretty
import Unison.Util.Relation qualified as R1
import Unison.Var qualified as Var
import UnliftIO.STM
import Witherable

-- | Lex, parse, and typecheck a file using a VFS URI
checkFileByUri :: (HasUri d Uri, Lspish m) => d -> m (Maybe FileAnalysis)
checkFileByUri doc = runMaybeT do
  let fileUri = doc ^. uri
  (fileVersion, contents) <- VFS.getFileContents fileUri
  let sourceName = getUri $ fileUri
  checkFileContents fileUri sourceName fileVersion contents

-- | Lex, parse, and typecheck a file.
-- This is split off for easier testing without needing to mock the VFS.
checkFileContents :: (Lspish m) => Uri -> Text -> FileVersion -> Text -> MaybeT m FileAnalysis
checkFileContents fileUri sourceName fileVersion contents = do
  pp <- lift getCurrentProjectPath
  parseNames <- lift getCurrentNames
  let lexedSource@(srcText, tokens) = (contents, L.lexer (Text.unpack sourceName) (Text.unpack contents))
  let ambientAbilities = []
  cb <- asks codebase
  let generateUniqueName = Parser.uniqueBase32Namegen <$> Random.getSystemDRG
  uniqueName <- liftIO generateUniqueName
  let parsingEnv =
        Parser.ParsingEnv
          { uniqueNames = uniqueName,
            uniqueTypeGuid = Cli.loadUniqueTypeGuid pp,
            names = parseNames,
            maybeNamespace = Nothing,
            localNamespacePrefixedTypesAndConstructors = mempty
          }
  -- Harvest the namespace's ambient given pool. The branch
  -- read happens in IO above the transaction; the pool itself is built
  -- inside the transaction so we can use the codebase's type lookup.
  branch0 <- liftIO (Branch.head . fromMaybe Branch.empty <$> Codebase.getBranchAtProjectPath cb pp)
  (localBindingInfo, implicitArgInfo, notes, parsedFile, typecheckedFile, pulledIn) <- do
    liftIO do
      parseResult <- Codebase.runTransaction cb (Parsers.parseFile (Text.unpack sourceName) (Text.unpack srcText) parsingEnv)
      -- As at `load`: a definition of the codebase that the file uses, and that uses what the file redefines, is
      -- typechecked as part of the file, so that the editor reports what UCM would.
      (parseResult, pulledIn) <- case Result.fromParsing parseResult of
        Result.Result _ (Just parsedFile0) ->
          pulledInDefinitions branch0 cb parseNames parsedFile0 >>= \case
            Nothing -> pure (parseResult, Nothing)
            Just (names, redefined, source) -> do
              let (srcText', firstLine, lastLine) = insertAboveFold srcText (pulledInHeader redefined <> source)
              Codebase.runTransaction cb (Parsers.parseFile (Text.unpack sourceName) (Text.unpack srcText') parsingEnv) <&> \case
                Left _ -> (parseResult, Nothing)
                withPulled -> (withPulled, Just (names, firstLine, lastLine))
        _ -> pure (parseResult, Nothing)
      fmap (\(a, b, c, d, e) -> (a, b, c, d, e, pulledIn)) $ Codebase.runTransaction cb do
        case Result.fromParsing parseResult of
          Result.Result parsingNotes Nothing -> pure (mempty, mempty, parsingNotes, Nothing, Nothing)
          Result.Result _ (Just parsedFile) -> do
            ambientGivens <- Cli.TypeCheck.ambientGivensFromBranch cb branch0
            typecheckingEnv <- computeTypecheckingEnvironment (ShouldUseTndr'Yes parsingEnv) cb ambientAbilities ambientGivens parsedFile
            let Result.Result typecheckingNotes maybeTypecheckedFile = FileParsers.synthesizeFile typecheckingEnv parsedFile

            symbolInfo <-
              typecheckingNotes
                & Foldable.toList
                & reverse -- Type notes that come later in typechecking have more information filled in.
                & foldMap \case
                  Result.TypeInfo (Context.VarBinding v loc typ) ->
                    annToRange loc
                      & foldMap \definitionSite -> Map.singleton v (typ, definitionSite)
                  _ -> mempty
                & pure

            let -- The parser-injected @\_implicit_*@ lambdas wrap the
                -- entire body of a binding whose declared type
                -- contains one or more @=>@ arrows (see
                -- 'wrapImplicitParams' in
                -- @Unison.Syntax.TermParser@). Their 'VarBinding'
                -- notes therefore intersect every cursor position
                -- inside the body and would shadow the real
                -- in-scope variable on hover. Skip them.
                isSyntheticImplicit v =
                  "_implicit_" `Text.isPrefixOf` Var.name (Var.reset v)
            let localBindingInfo :: (IntervalMap Position (Context.Type Symbol Ann, Range)) =
                  typecheckingNotes
                    & Foldable.toList
                    & reverse -- Type notes that come later in typechecking have more information filled in.
                    & foldMap \case
                      Result.TypeInfo (Context.VarBinding v loc typ)
                        | not (isSyntheticImplicit v) -> do
                            ( (liftA2 (,) (annToInterval loc) (annToRange loc))
                                & foldMap \(interval, definitionSite) -> (IM.singleton interval (typ, definitionSite))
                              )
                      Result.TypeInfo (Context.VarMention v loc)
                        | not (isSyntheticImplicit v) -> do
                            case Map.lookup v symbolInfo of
                              Just (typ, definitionSite) ->
                                ((annToInterval loc) & foldMap \interval -> (IM.singleton interval (typ, definitionSite)))
                              _ -> mempty
                      _ -> mempty
            -- Collect the 'ImplicitArgRef' notes emitted by
            -- 'applyGivenDecisions', indexed by call-site interval so the
            -- hover/goto-def handlers can detect cursors on a function
            -- whose call has synthesized implicit args. Multiple implicit
            -- slots at one call site each contribute a note with the same
            -- loc, so we must *combine* their reference lists — plain
            -- 'foldMap' over 'IM.singleton' would drop all but one, since
            -- the 'IntervalMap' 'Semigroup' is a left-biased union.
            -- 'fromListWith (flip (<>))' keeps them in left-to-right
            -- emission order.
            let implicitArgInfo :: IntervalMap Position [Reference] =
                  IM.fromListWith
                    (flip (<>))
                    [ (interval, [ref])
                    | Result.TypeInfo (Context.ImplicitArgRef loc ref) <- Foldable.toList typecheckingNotes,
                      interval <- Foldable.toList (annToInterval loc)
                    ]
            pure (localBindingInfo, implicitArgInfo, typecheckingNotes, Just parsedFile, maybeTypecheckedFile)

  filePPED <- ppedForFileHelper parsedFile typecheckedFile
  (errDiagnostics0, codeActions) <- analyseFile fileUri srcText filePPED notes
  -- A diagnostic in a pulled-in definition points at lines the document doesn't have. Put it on the line above the
  -- pulled-in region (the last line of the user's own text there), and say which definition it is in.
  let pulledStarts = case (pulledIn, parsedFile) of
        (Just (names, _, _), Just file) -> pulledInStarts names file
        _ -> []
      relocate d = case pulledIn of
        Just (_, firstLine, lastLine)
          | line >= firstLine,
            line <= lastLine,
            Just name <- snd <$> lastMay (takeWhile ((<= line) . fst) pulledStarts) ->
              let anchor = Position (fromIntegral (max 0 (firstLine - 3))) 0
               in d
                    & range .~ Range anchor anchor
                    & LSPTypes.message %~ (("In " <> Name.toText name <> ", pulled in from the codebase because it uses what this file redefines: ") <>)
        _ -> d
        where
          line = fromIntegral (d ^. range . LSPTypes.start . LSPTypes.line) + 1
      errDiagnostics = relocate <$> errDiagnostics0
  let codeActionRanges =
        codeActions
          & foldMap (\(RangedCodeAction {_codeActionRanges, _codeAction}) -> (,_codeAction) <$> _codeActionRanges)
          & toRangeMap
  let typeSignatureHints = fromMaybe mempty (mkTypeSignatureHints <$> parsedFile <*> typecheckedFile)
  let documentSymbols = fromMaybe mempty (mkDocumentSymbols <$> parsedFile <*> pure typecheckedFile)
  let fileSummary = FileSummary.mkFileSummary parsedFile typecheckedFile
  let unusedBindingDiagnostics = fileSummary ^.. _Just . to termsBySymbol . folded . folding (\(_topLevelAnn, _refId, trm, _type) -> UnusedBindings.analyseTerm fileUri trm)
  let tokenMap = getTokenMap tokens
  conflictWarningDiagnostics <-
    fold <$> for fileSummary \fs ->
      computeConflictWarningDiagnostics fileUri fs
  let diagnosticRanges =
        (errDiagnostics <> conflictWarningDiagnostics <> unusedBindingDiagnostics)
          & fmap (\d -> (d ^. range, d))
          & toRangeMap
  let fileAnalysis =
        FileAnalysis
          { diagnostics = diagnosticRanges,
            codeActions = codeActionRanges,
            fileSummary,
            typeSignatureHints,
            fileUri,
            fileVersion,
            lexedSource,
            tokenMap,
            parsedFile,
            typecheckedFile,
            notes,
            localBindingInfo,
            implicitArgInfo,
            documentSymbols
          }
  pure fileAnalysis

-- | Get the location of user defined definitions within the file
getFileDefLocations :: Uri -> MaybeT Lsp (Map Symbol (Set Ann))
getFileDefLocations uri = do
  fileDefLocations <$> getFileSummary uri

fileAnalysisWorker :: Lsp ()
fileAnalysisWorker = forever do
  dirtyFilesV <- asks dirtyFilesVar
  checkedFilesV <- asks checkedFilesVar
  -- We may want to debounce this if it typechecks too eagerly,
  -- but typechecking is pretty fast right now when scratch files are small
  dirtyFileIDs <- atomically $ do
    dirty <- readTVar dirtyFilesV
    writeTVar dirtyFilesV mempty
    guard $ not $ null dirty
    pure dirty
  freshlyCheckedFiles <-
    Map.fromList <$> forMaybe (toList dirtyFileIDs) \docUri -> runMaybeT do
      fileInfo <- MaybeT (checkFileByUri $ TextDocumentIdentifier docUri)
      pure (docUri, fileInfo)
  Debug.debugM Debug.LSP "Freshly Typechecked " (Map.toList freshlyCheckedFiles)
  -- Overwrite any files we successfully checked
  atomically $ do
    checkedFiles <- readTVar checkedFilesV
    let zipper = \case
          These mvar new -> tryTakeTMVar mvar *> putTMVar mvar new *> pure mvar
          This mvar -> pure mvar
          That new -> newTMVar new
    newCheckedFiles <- sequenceA $ alignWith zipper checkedFiles freshlyCheckedFiles
    writeTVar checkedFilesV newCheckedFiles
  for freshlyCheckedFiles \(FileAnalysis {fileUri, fileVersion, diagnostics}) -> do
    reportDiagnostics fileUri (Just fileVersion) $ fold diagnostics

analyseFile :: (Lspish m) => (Foldable f) => Uri -> Text -> PPED.PrettyPrintEnvDecl -> f (Note Symbol Ann) -> m ([Diagnostic], [RangedCodeAction])
analyseFile fileUri srcText pped notes = do
  let ppe = PPED.suffixifiedPPE pped
  Env {codebase} <- ask
  (noteDiags, noteActions) <- analyseNotes codebase fileUri ppe (Text.unpack srcText) notes
  pure (noteDiags, noteActions)

-- | Returns diagnostics which show a warning diagnostic when editing a term that's conflicted in the
-- codebase.
computeConflictWarningDiagnostics :: (Lspish m) => Uri -> FileSummary -> m [Diagnostic]
computeConflictWarningDiagnostics fileUri fileSummary@FileSummary {fileNames} = do
  let defLocations = fileDefLocations fileSummary
  conflictedNames <- Names.conflicts <$> getCurrentNames
  let locationForName :: Name -> Set Ann
      locationForName name = fold $ Map.lookup (Name.toVar name) defLocations
  let conflictedTermLocations =
        let fileTerms = R1.toMultimap (Names.terms fileNames)
            conflictedTerms = R1.toMultimap (Names.terms conflictedNames)
         in Map.intersectionWithKey (\name _ _ -> locationForName name) fileTerms conflictedTerms
  let conflictedTypeLocations =
        let fileTypes = R1.toMultimap (Names.types fileNames)
            conflictedTypes = R1.toMultimap (Names.types conflictedNames)
         in Map.intersectionWithKey (\name _ _ -> locationForName name) fileTypes conflictedTypes
  let toDiagnostics annMap =
        annMap
          & Map.toList
          & foldMap \(name, locs) ->
            (mapMaybe Cv.annToRange . Set.toList $ locs)
              <&> \range ->
                let msg = "There are multiple definitions of `" <> Name.toText name <> "` in your namespace; updating this definition will replace them."
                    newRangeEnd =
                      range ^. LSPTypes.start
                        & LSPTypes.character +~ fromIntegral (Text.length (Name.toText name))
                    newRange = range & LSPTypes.end .~ newRangeEnd
                 in mkDiagnostic
                      fileUri
                      newRange
                      DiagnosticSeverity_Information
                      []
                      msg
                      mempty
  pure $ toDiagnostics conflictedTermLocations <> toDiagnostics conflictedTypeLocations

getTokenMap :: [L.Token L.Lexeme] -> IM.IntervalMap Position L.Lexeme
getTokenMap tokens =
  tokens
    & mapMaybe
      ( \token ->
          IM.singleton <$> (annToInterval $ Parser.ann token) <*> pure (L.payload token)
      )
    & fold

analyseNotes ::
  forall f m.
  (Foldable f, MonadIO m) =>
  (Codebase.Codebase IO Symbol Ann) ->
  Uri ->
  PrettyPrintEnv ->
  String ->
  f (Note Symbol Ann) ->
  m ([Diagnostic], [RangedCodeAction])
analyseNotes codebase fileUri ppe src notes = do
  foldMapM go notes
  where
    go :: Note Symbol Ann -> m ([Diagnostic], [RangedCodeAction])
    go note = case note of
      Result.TypeError errNote@(Context.ErrorNote {cause}) -> do
        let typeErr = TypeError.typeErrorFromNote errNote
            ranges = case typeErr of
              TypeError.Mismatch {mismatchSite, foundType, expectedType}
                | -- If it's a delay mismatch, the error is likely with the block definition (e.g. missing 'do') so we highlight the whole block.
                  Just _ <- Typechecker.isMismatchMissingDelay foundType expectedType ->
                    singleRange $ ABT.annotation mismatchSite
                -- Otherwise we highlight the leafe nodes of the block
                | otherwise -> leafNodeRanges "mismatch" mismatchSite
              TypeError.BooleanMismatch {mismatchSite} -> leafNodeRanges "mismatch" mismatchSite
              TypeError.ExistentialMismatch {mismatchSite} -> leafNodeRanges "mismatch" mismatchSite
              TypeError.FunctionUnderApplied {mismatchSite} -> singleRange $ ABT.annotation mismatchSite
              TypeError.FunctionApplication {f} -> singleRange $ ABT.annotation f
              TypeError.NotFunctionApplication {f} -> singleRange $ ABT.annotation f
              TypeError.AbilityCheckFailure {abilityCheckFailureSite} -> singleRange abilityCheckFailureSite
              TypeError.AbilitySubtypeFailure {abilityCheckFailureSite} -> singleRange abilityCheckFailureSite
              TypeError.AbilityEqFailure {abilityCheckFailureSite} -> singleRange abilityCheckFailureSite
              TypeError.ActionRestrictionFailure {mismatchSite} ->
                singleRange $ ABT.annotation mismatchSite
              TypeError.AbilityEqFailureFromAp {expectedSite, mismatchSite} -> do
                let locs = [ABT.annotation expectedSite, ABT.annotation mismatchSite]
                (r, rs) <- withNeighbours (locs >>= aToR)
                pure (r, ("mismatch",) <$> rs)
              TypeError.AbilityInstantiationFailure _ _ site _ ->
                singleRange $ ABT.annotation site
              TypeError.UnguardedLetRecCycle {cycleLocs} -> do
                let ranges :: [Range]
                    ranges = cycleLocs >>= aToR
                (range, cycleRanges) <- withNeighbours ranges
                pure (range, ("cycle",) <$> cycleRanges)
              TypeError.UnknownType {typeSite} -> singleRange typeSite
              TypeError.UnknownTerm {termSite} -> singleRange termSite
              TypeError.DuplicateDefinitions {defns} -> do
                (_v, locs) <- toList defns
                (r, rs) <- withNeighbours (locs >>= aToR)
                pure (r, ("duplicate definition",) <$> rs)
              TypeError.RedundantPattern loc -> singleRange loc
              TypeError.UncoveredPatterns loc _pats -> singleRange loc
              TypeError.KindInferenceFailure ke -> singleRange (KindInference.lspLoc ke)
              TypeError.RunWatchTypeMismatch _ watchSite _ -> singleRange watchSite
              TypeError.MissingRecordField {fieldType, recordWithoutField, recordWithField} ->
                do
                  r1 <- aToR (ABT.annotation recordWithoutField)
                  r2 <- aToR (ABT.annotation fieldType)
                  r3 <- aToR (ABT.annotation recordWithField)
                  pure
                    ( r1,
                      [ ("expected field type", r2),
                        ("expected record type", r3)
                      ]
                    )
              TypeError.UnexpectedRecordField {recordWithoutField, recordWithField} ->
                do
                  r1 <- aToR (ABT.annotation recordWithField)
                  r2 <- aToR (ABT.annotation recordWithoutField)
                  pure
                    ( r1,
                      [ ("expected record type", r2)
                      ]
                    )
              TypeError.PatternMatchedMissingField {recordPatternLoc, scrutineeRecordType} ->
                do
                  r1 <- aToR recordPatternLoc
                  r2 <- aToR (ABT.annotation scrutineeRecordType)
                  pure (r1, [("record type", r2)])
              TypeError.RecordPatternMatchOnNonRecordType {recordPatternLoc, scrutineeNonRecordType} ->
                do
                  r1 <- aToR recordPatternLoc
                  r2 <- aToR (ABT.annotation scrutineeNonRecordType)
                  pure (r1, [("not a record type", r2)])
              -- These type errors don't have custom type error conversions, but some
              -- still have valid diagnostics.
              TypeError.Other e@(Context.ErrorNote {cause}) -> case cause of
                Context.PatternArityMismatch loc _typ _numArgs -> singleRange loc
                Context.HandlerOfUnexpectedType loc _typ -> singleRange loc
                Context.TypeMismatch {} -> shouldHaveBeenHandled e
                Context.IllFormedType {} -> shouldHaveBeenHandled e
                Context.UnknownSymbol loc _ -> singleRange loc
                Context.UnknownTerm loc _ _ _ -> singleRange loc
                Context.AbilityCheckFailure {} -> shouldHaveBeenHandled e
                Context.AbilityEqFailure {} -> shouldHaveBeenHandled e
                Context.EffectConstructorWrongArgCount {} -> shouldHaveBeenHandled e
                Context.MalformedEffectBind {} -> shouldHaveBeenHandled e
                Context.DuplicateDefinitions {} -> shouldHaveBeenHandled e
                Context.UnguardedLetRecCycle {} -> shouldHaveBeenHandled e
                Context.ConcatPatternWithoutConstantLength loc _ -> singleRange loc
                Context.DataEffectMismatch _ _ decl -> singleRange $ DD.annotation decl
                Context.UncoveredPatterns loc _ -> singleRange loc
                Context.RedundantPattern loc -> singleRange loc
                Context.InaccessiblePattern loc -> singleRange loc
                Context.KindInferenceFailure {} -> shouldHaveBeenHandled e
                Context.RunWatchTypeMismatch loc _typ -> singleRange loc
                Context.MissingRecordField _fieldName fieldType recordWithoutField recordWithField -> do
                  r1 <- aToR (ABT.annotation recordWithoutField)
                  r2 <- aToR (ABT.annotation fieldType)
                  r3 <- aToR (ABT.annotation recordWithField)
                  pure
                    ( r1,
                      [ ("expected field type", r2),
                        ("expected record type", r3)
                      ]
                    )
                Context.UnexpectedRecordField _fieldName fieldType actualRecordType expectedRecordType -> do
                  r1 <- aToR (ABT.annotation actualRecordType)
                  r2 <- aToR (ABT.annotation fieldType)
                  r3 <- aToR (ABT.annotation expectedRecordType)
                  pure
                    ( r1,
                      [ ("expected field type", r2),
                        ("expected record type", r3)
                      ]
                    )
                Context.PatternMatchedMissingField {} -> shouldHaveBeenHandled e
                Context.RecordPatternMatchOnNonRecordType {} -> shouldHaveBeenHandled e

            shouldHaveBeenHandled e = do
              Debug.debugM Debug.LSP "This diagnostic should have been handled by a previous case but was not" e
              empty
            diags = noteDiagnostic note ranges
        -- Sort on match accuracy first, then name.
        codeActions <- case cause of
          Context.UnknownTerm _ v suggestions typ -> do
            typeHoleActions <- typeHoleReplacementCodeActions diags v typ
            pure $
              nameResolutionCodeActions diags suggestions
                <> typeHoleActions
          _ -> pure []
        pure (diags, codeActions)
      Result.NameResolutionFailures {} -> do
        -- TODO: diagnostics/code actions for resolution failures
        pure (noteDiagnostic note todoAnnotation, [])
      Result.Parsing err -> do
        let diags = do
              (errMsg, ranges) <- PrintError.renderParseErrors src err
              let txtMsg = Pretty.toPlain 80 errMsg
              range <- ranges
              pure $ mkDiagnostic fileUri (uToLspRange range) DiagnosticSeverity_Error [] txtMsg []
        -- TODO: Some parsing errors likely have reasonable code actions
        pure (diags, [])
      Result.UnknownSymbol _ loc ->
        pure (noteDiagnostic note (singleRange loc), [])
      Result.UnresolvedImplicit loc goal err -> do
        -- Surface implicit-resolution failures as categorized
        -- diagnostics, plus per-category code actions.
        --
        -- The diagnostic message is rendered by
        -- 'renderImplicitResolutionError' (via 'printNoteWithSource')
        -- so we share text with the CLI. We additionally tag each
        -- diagnostic with a short string code so editors can dispatch
        -- on the category, and (for the actionable categories) emit
        -- code actions that provide a starting point for the user.
        let baseDiags = noteDiagnostic note (singleRange loc)
            codeStr = resolveErrorCode err
            diags = setDiagnosticCode codeStr <$> baseDiags
            actions = resolveErrorCodeActions fileUri ppe diags goal err
        pure (diags, actions)
      Result.TypeInfo {} -> pure ([], [])
      Result.CompilerBug cbug -> do
        let ranges = case cbug of
              Result.TopLevelComponentNotFound _ trm -> singleRange $ ABT.annotation trm
              Result.ResolvedNameNotFound _ loc _ -> singleRange loc
              Result.TypecheckerBug tcbug -> case tcbug of
                Context.UnknownDecl _un _ref decls -> decls & foldMap \decl -> singleRange $ DD.annotation decl
                Context.UnknownConstructor _un _gcr decl -> singleRange $ DD.annotation decl
                Context.UndeclaredTermVariable _sym _con -> todoAnnotation
                Context.RetractFailure _el _con -> todoAnnotation
                Context.EmptyLetRec trm -> singleRange $ ABT.annotation trm
                Context.PatternMatchFailure -> todoAnnotation
                Context.EffectConstructorHadMultipleEffects typ -> singleRange $ ABT.annotation typ
                Context.FreeVarsInTypeAnnotation _set -> todoAnnotation
                Context.UnannotatedReference _ref -> todoAnnotation
                Context.MalformedPattern pat -> singleRange $ Pattern.loc pat
                Context.UnknownTermReference _ref -> todoAnnotation
                Context.UnknownExistentialVariable _sym _con -> todoAnnotation
                Context.IllegalContextExtension _con _el _s -> todoAnnotation
                Context.OtherBug _s -> todoAnnotation
        pure (noteDiagnostic note ranges, [])

    leafNodeRanges label mismatchSite = do
      let locs = ABT.annotation <$> expressionLeafNodes mismatchSite
      (r, rs) <- withNeighbours (locs >>= aToR)
      pure (r, (label,) <$> rs)
    -- Diagnostics with this return value haven't been properly configured yet.
    todoAnnotation = []
    singleRange :: Ann -> [(Range, [a])]
    singleRange ann = do
      r <- aToR ann
      pure (r, [])

    aToR :: Ann -> [Range]
    aToR = maybeToList . annToRange
    -- >>> withNeighbours [1, 2, 3, 4]
    -- [(1,[2,3,4]),(2,[1,3,4]),(3,[1,2,4]),(4,[1,2,3])]
    withNeighbours :: [a] -> [(a, [a])]
    withNeighbours [] = []
    withNeighbours (a : as) = (a, as) : (second (a :) <$> withNeighbours as)
    -- Builds diagnostics for a note, one diagnostic per range.
    noteDiagnostic ::
      Note Symbol Ann ->
      -- All ranges affected by this note, each range may have references to 'related'
      -- ranges.
      -- E.g. a name conflict note might mark each conflicted name, and contain references to the
      -- other conflicted name locations.
      [(Range, [(Text, Range)])] ->
      [Diagnostic]
    noteDiagnostic note ranges =
      let msg = Pretty.toPlain 80 $ PrintError.printNoteWithSource ppe src note
       in do
            (range, references) <- ranges
            pure $ mkDiagnostic fileUri range DiagnosticSeverity_Error [] msg references
    -- Suggest name replacements or qualifications when there's ambiguity
    nameResolutionCodeActions :: [Diagnostic] -> [Context.Suggestion Symbol Ann] -> [RangedCodeAction]
    nameResolutionCodeActions diags suggestions = do
      Context.Suggestion {suggestionName, suggestionType, suggestionMatch} <- sortOn nameResolutionSuggestionPriority suggestions
      let prettyType = TypePrinter.prettyStr 0 ppe suggestionType
      let ranges = (diags ^.. folded . range)
      let rca = rangedCodeAction ("Use " <> Name.toText suggestionName <> " : " <> prettyType) diags ranges
      pure $
        rca
          & includeEdits fileUri (Name.toText suggestionName) ranges
          & codeAction . isPreferred ?~ (suggestionMatch == Context.Exact)

    nameResolutionSuggestionPriority (Context.Suggestion {suggestionMatch, suggestionName}) = case suggestionMatch of
      Context.Exact -> (0 :: Int, suggestionName)
      Context.RightNameWrongType -> (1, suggestionName)
      Context.SimilarNameRightType -> (2, suggestionName)
      Context.SimilarNameWrongType -> (3, suggestionName)
      Context.WrongNameRightType -> (4, suggestionName)

    -- typeHoleReplacementCodeActions :: Symbol -> _ -> Lsp [a]
    typeHoleReplacementCodeActions diags v typ
      | not (isUserBlank v) = pure []
      | otherwise = do
          let cleanedTyp = Context.generalizeAndUnTypeVar typ -- TODO: is this right?
          refs <- liftIO . Codebase.runTransaction codebase $ Codebase.termsOfType codebase cleanedTyp
          forMaybe (toList refs) $ \ref -> runMaybeT $ do
            hqNameSuggestion <- MaybeT . pure $ PPE.terms ppe ref
            typ <- MaybeT . liftIO . Codebase.runTransaction codebase $ Codebase.getTypeOfReferent codebase ref
            let prettyType = TypePrinter.prettyStr 0 ppe typ
            let txtName = HQ'.toText hqNameSuggestion
            let ranges = (diags ^.. folded . range)
            let rca = rangedCodeAction ("Use " <> txtName <> " : " <> prettyType) diags ranges
            pure $ includeEdits fileUri txtName ranges rca
    isUserBlank :: Symbol -> Bool
    isUserBlank v = case Var.typeOf v of
      Var.User name -> Text.isPrefixOf "_" name
      _ -> False

toRangeMap :: (Foldable f) => f (Range, a) -> IntervalMap Position [a]
toRangeMap vs =
  IM.fromListWith (<>) (toList vs <&> \(r, a) -> (rangeToInterval r, [a]))

-- | Short, stable string code per implicit-resolution failure
-- category. Editors and tests dispatch on these.
resolveErrorCode :: GR.ResolveError v loc -> Text
resolveErrorCode = \case
  GR.NoGiven {} -> "implicit-no-given"
  GR.Ambiguous {} -> "implicit-ambiguous"
  GR.DepthExceeded {} -> "implicit-depth-exceeded"
  GR.Cycle {} -> "implicit-cycle"
  GR.UnresolvedMetavarInGoal {} -> "implicit-unresolved-metavar"

-- | Per-category code actions for implicit-resolution failures. Both
-- 'NoGiven' and 'Ambiguous' insert a top-level @given _ : <T> = todo …@
-- skeleton the user is expected to move and fill in — for 'NoGiven' it
-- supplies the missing instance; for 'Ambiguous' a strictly-more-specific
-- given resolves the tie by specificity. The remaining categories get no
-- action: 'DepthExceeded' has no automatic remedy, 'Cycle' requires
-- breaking the cycle by hand, and 'UnresolvedMetavarInGoal' requires a
-- type annotation at a site only the user knows.
resolveErrorCodeActions ::
  Uri ->
  PrettyPrintEnv ->
  [Diagnostic] ->
  Type.Type Symbol Ann ->
  GR.ResolveError Symbol Ann ->
  [RangedCodeAction]
resolveErrorCodeActions fileUri ppe diags goal err = case err of
  GR.NoGiven {} ->
    let prettyGoal = TypePrinter.prettyStr 80 ppe goal
        title = "Define given for " <> prettyGoal
        snippet =
          Text.unlines
            [ "",
              "given _ : " <> prettyGoal <> " =",
              "  todo \"implement given for " <> prettyGoal <> "\"",
              ""
            ]
        ranges = diags ^.. folded . range
        rca = rangedCodeAction title diags ranges
     in [insertAtFileTop fileUri snippet rca]
  GR.Ambiguous {} ->
    -- A strictly-more-specific given wins by specificity and breaks the
    -- tie, so offer the same (parseable) top-level skeleton as 'NoGiven'.
    let prettyGoal = TypePrinter.prettyStr 80 ppe goal
        title = "Define a more specific given for " <> prettyGoal
        snippet =
          Text.unlines
            [ "",
              "given _ : " <> prettyGoal <> " =",
              "  todo \"implement given for " <> prettyGoal <> "\"",
              ""
            ]
        ranges = diags ^.. folded . range
        rca = rangedCodeAction title diags ranges
     in [insertAtFileTop fileUri snippet rca]
  -- No automatic remedy: a bare no-edit code action would be noise.
  GR.DepthExceeded {} -> []
  GR.Cycle {} -> []
  GR.UnresolvedMetavarInGoal {} -> []

-- | Build a code action that inserts the given text at the very top
-- of the file (line 0, column 0). Used for the 'NoGiven' /
-- 'Ambiguous' code actions, which are coarse skeletons the user is
-- expected to move and edit.
insertAtFileTop :: Uri -> Text -> RangedCodeAction -> RangedCodeAction
insertAtFileTop fileUri txt rca =
  let topRange = Range (Position 0 0) (Position 0 0)
      edits = [TextEdit topRange txt]
      workspaceEdit =
        WorkspaceEdit
          { _changes = Just $ Map.singleton fileUri edits,
            _documentChanges = Nothing,
            _changeAnnotations = Nothing
          }
   in rca & codeAction . edit ?~ workspaceEdit

getFileAnalysis :: (Lspish m) => Uri -> MaybeT m FileAnalysis
getFileAnalysis uri = do
  checkedFilesV <- asks checkedFilesVar
  -- Try to get the file analysis, if there's a var, then read it, waiting if necessary
  -- If there's no var, add one and wait for it to be filled (all Uris should be analyzed
  -- eventually unless theres some bug in the VFS).
  tmvar <- atomically do
    checkedFiles <- readTVar checkedFilesV
    case Map.lookup uri checkedFiles of
      Nothing -> do
        mvar <- newEmptyTMVar
        Debug.debugM Debug.LSP "File analysis requested but none available, waiting for analysis for" uri
        writeTVar checkedFilesV $ Map.insert uri mvar checkedFiles
        pure mvar
      Just mvar -> pure mvar
  Debug.debugM Debug.LSP "Waiting on file analysis" uri
  r <- atomically (readTMVar tmvar)
  Debug.debugM Debug.LSP "Got file analysis" uri
  pure r

-- | Build a Names from a file if it's parseable.
--
-- If the file typechecks, generate names from that,
-- otherwise, generate names from the 'parsed' file. Note that the
-- names for a parsed file contains only names for parts of decls, since
-- we don't know references within terms before typechecking due to TDNR.
-- This should be fine though, since those references will all be kept in the
-- ABT as symbols anyways.
--
-- See UF.toNames and UF.typecheckedToNames for more info.
getFileNames :: Uri -> MaybeT Lsp Names
getFileNames fileUri = do
  FileAnalysis {typecheckedFile = tf, parsedFile = pf} <- getFileAnalysis fileUri
  hoistMaybe (fmap UF.typecheckedToNames tf <|> fmap UF.toNames pf)

getFileSummary :: (Lspish m) => Uri -> MaybeT m FileSummary
getFileSummary uri = do
  FileAnalysis {fileSummary} <- getFileAnalysis uri
  MaybeT . pure $ fileSummary

-- TODO memoize per file
ppedForFile :: (Lspish m) => Uri -> m PPED.PrettyPrintEnvDecl
ppedForFile fileUri = do
  runMaybeT (getFileAnalysis fileUri) >>= \case
    Just (FileAnalysis {typecheckedFile = tf, parsedFile = uf}) ->
      ppedForFileHelper uf tf
    _ -> ppedForFileHelper Nothing Nothing

ppedForFileHelper :: (Lspish m) => Maybe (UF.UnisonFile Symbol a) -> Maybe (UF.TypecheckedUnisonFile Symbol a) -> m PPED.PrettyPrintEnvDecl
ppedForFileHelper uf tf = do
  codebasePPED <- currentPPED
  hashLen <- asks codebase >>= \codebase -> liftIO (Codebase.runTransaction codebase Codebase.hashLength)
  pure $ case (uf, tf) of
    (Nothing, Nothing) -> codebasePPED
    (_, Just tf) -> withFileNames hashLen codebasePPED (UF.typecheckedToNames tf)
    (Just uf, _) -> withFileNames hashLen codebasePPED (UF.toNames uf)
  where
    withFileNames :: Int -> PPED.PrettyPrintEnvDecl -> Names -> PPED.PrettyPrintEnvDecl
    withFileNames hashLen codebasePPED fileNames =
      let filePPED = PPED.makePPED (PPE.hqNamer hashLen fileNames) (PPE.suffixifyByHash fileNames)
          -- A definition can still mention something the file shadowed. The hash tells it apart from the file's
          -- definition of that name.
          hashQualifyShadowed = PPE.hashQualifyShadowed hashLen fileNames
       in filePPED
            `PPED.addFallback` PPED.PrettyPrintEnvDecl
              (hashQualifyShadowed codebasePPED.unsuffixifiedPPE)
              (hashQualifyShadowed codebasePPED.suffixifiedPPE)

mkTypeSignatureHints :: UF.UnisonFile Symbol Ann -> UF.TypecheckedUnisonFile Symbol Ann -> Map Symbol TypeSignatureHint
mkTypeSignatureHints parsedFile typecheckedFile = do
  let unprefixName name = case UF.fileNamespace' typecheckedFile <|> UF.fileNamespace parsedFile of
        Nothing -> name
        Just (_, prefix) -> fromMaybe name $ Name.stripNamePrefix prefix name
  let symbolsWithoutTypeSigs :: Map Symbol Ann
      symbolsWithoutTypeSigs =
        Map.toList (UF.terms parsedFile)
          & mapMaybe
            ( \(v, (ann, trm)) -> do
                -- We only want hints for terms without a user signature
                guard (isNothing (Term.getTypeAnnotation trm))
                -- And we don't want hints for generated methods
                guard (isFileAnn ann)
                pure (v, ann)
            )
          & Map.fromList
      typeHints =
        typecheckedFile
          & UF.hashTermsId
          & Zip.zip symbolsWithoutTypeSigs
          & imapMaybe
            ( \v (ann, (_ann, ref, _wk, _trm, typ)) -> do
                name <- unprefixName <$> Name.parseText (Var.name v)
                -- Don't bother with hints for docs
                guard (Name.lastSegment name /= NameSegment.unsafeParseText "doc")
                range <- annToRange ann
                let newRangeEnd =
                      range ^. LSPTypes.start
                        & LSPTypes.character +~ fromIntegral (Text.length (Name.toText name))
                let newRange = range & LSPTypes.end .~ newRangeEnd
                pure $ TypeSignatureHint name (Referent.fromTermReferenceId ref) newRange typ
            )
   in typeHints

-- | Get info on the top-level symbols in the file.
mkDocumentSymbols :: UF.UnisonFile Symbol Ann -> Maybe (UF.TypecheckedUnisonFile Symbol Ann) -> [UDocumentSymbol]
mkDocumentSymbols parsedFile typecheckedFile =
  let alignTerms = \case
        This (ann, _trm) -> (ann, Nothing)
        That (ann, _ref, _wk, _trm, typ) -> (ann, Just typ)
        These _ (ann, _ref, _wk, _trm, typ) -> (ann, Just typ)
      termSymbols :: [UDocumentSymbol]
      termSymbols =
        Align.alignWith alignTerms parsedFile.terms (maybe mempty UF.hashTermsId typecheckedFile)
          & Map.toList
          & mapMaybe \(v, (ann, mayTyp)) -> do
            name <- Name.parseText (Var.name v)
            range <- annToRange ann
            let children = []
            pure $ UDocumentSymbol name mayTyp TermSymbol range children
      declSymbols :: [UDocumentSymbol]
      declSymbols =
        parsedFile.dataDeclarationsId
          & Map.toList
          & mapMaybe \(v, (_ref, decl)) -> do
            name <- Name.parseText (Var.name v)
            range <- annToRange (DD.annotation decl)
            let children = declChildren decl
            pure $ UDocumentSymbol name Nothing DataDeclSymbol range children
      effectSymbols :: [UDocumentSymbol]
      effectSymbols =
        parsedFile.effectDeclarationsId
          & Map.toList
          & mapMaybe \(v, (_ref, eff)) -> do
            let decl = DD.toDataDecl eff
            name <- Name.parseText (Var.name v)
            range <- annToRange (DD.annotation decl)
            let children = declChildren decl
            pure $ UDocumentSymbol name Nothing EffectDeclSymbol range children
   in termSymbols <> declSymbols <> effectSymbols
  where
    declChildren :: DD.DataDeclaration Symbol Ann -> [UDocumentSymbol]
    declChildren decl = do
      (ann, sym, typ) <- DD.constructors' decl
      name <- maybeToList $ Name.parseText (Var.name sym)
      range <- maybeToList $ annToRange ann
      pure $ UDocumentSymbol name (Just typ) TermSymbol range []

-- | Crawl a term and find the nodes which actually influence its return type. This is useful for narrowing down a giant
-- "This let/do block has the wrong type" into "This specific line returns the wrong type"
-- This is just a heuristic.
expressionLeafNodes :: Term.Term2 vt at ap v a -> [Term.Term2 vt at ap v a]
expressionLeafNodes abt =
  case ABT.out abt of
    ABT.Var {} -> [abt]
    ABT.Cycle r -> expressionLeafNodes r
    ABT.Abs _ r -> expressionLeafNodes r
    ABT.Tm f -> case f of
      Term.Int {} -> [abt]
      Term.Nat {} -> [abt]
      Term.Float {} -> [abt]
      Term.Boolean {} -> [abt]
      Term.Text {} -> [abt]
      Term.Char {} -> [abt]
      Term.Blank {} -> [abt]
      Term.Ref {} -> [abt]
      Term.Constructor {} -> [abt]
      Term.Request {} -> [abt]
      -- Not 100% sure whether the error should appear on the handler or action, maybe both?
      Term.Handle handler _action -> expressionLeafNodes handler
      Term.App _a _b -> [abt]
      Term.Ann a _ -> expressionLeafNodes a
      Term.List {} -> [abt]
      Term.If _cond a b -> expressionLeafNodes a <> expressionLeafNodes b
      Term.And {} -> [abt]
      Term.Or {} -> [abt]
      Term.Lam a -> expressionLeafNodes a
      Term.LetRec _isTop _bindings body -> expressionLeafNodes body
      Term.Let _isTop _bindings body -> expressionLeafNodes body
      Term.Match _a cases -> cases & foldMap \(Term.MatchCase {matchBody}) -> expressionLeafNodes matchBody
      Term.TermLink {} -> [abt]
      Term.TypeLink {} -> [abt]
      Term.Record fields -> fields & foldMap expressionLeafNodes
      Term.RecordSet _field r v -> expressionLeafNodes r <> expressionLeafNodes v
      Term.RecordSetBlock _path fields target ->
        expressionLeafNodes target <> (fields & foldMap (expressionLeafNodes . snd))
