-- LSP wrappers for common Unison functionality
module Unison.LSP.Util.Wrappers (editDefinitionByFQN) where

import Control.Concurrent.STM
import Control.Monad.Except
import Control.Monad.Reader
import Data.Map qualified as Map
import Data.Set qualified as Set
import Language.LSP.Protocol.Message qualified as Msg
import Language.LSP.Protocol.Types
import Language.LSP.Protocol.Types qualified as LSP
import Language.LSP.Server (sendRequest)
import U.Codebase.Sqlite.Queries qualified as Queries
import Unison.Codebase qualified as Codebase
import Unison.Codebase.Branch qualified as Branch
import Unison.Codebase.Editor.HandleInput.ShowDefinition (guardedPrinters, implicitPrinters, mapPrinters, renderToFileWith)
import Unison.Codebase.Editor.Input (RelativeToFold (..))
import Unison.Codebase.ProjectPath qualified as ProjectPath
import Unison.Codebase.SourceMarks qualified as SourceMarks
import Unison.Debug qualified as Debug
import Unison.HashQualified qualified as HQ
import Unison.LSP.FileAnalysis qualified as FA
import Unison.LSP.Types
import Unison.Name qualified as Name
import Unison.NamesWithHistory qualified as Names
import Unison.Prelude
import Unison.Server.Backend qualified as Backend
import Unison.Syntax.Name qualified as Names
import Unison.Syntax.SourceFilePrinter qualified as SourceFilePrinter

editDefinitionByFQN ::
  LSP.Uri ->
  -- | Fully qualified name of the definition to edit
  Text ->
  -- Returns 'True' if the definition was added to the file, False if it was already present
  ExceptT Text Lsp Bool
editDefinitionByFQN fileURI fqn = do
  Env {codebase} <- ask
  nameSearch <- getNameSearch
  lastTouchedFileV <- asks lastTouchedFileVar
  mayLastTouchedFile <- liftIO $ atomically $ readTVar lastTouchedFileV
  let fileUri = fromMaybe fileURI mayLastTouchedFile
      fp = fromMaybe "scratch.u" (uriToFilePath fileUri)
  (mayUnisonFile, allowImplicitSyntax) <- case mayLastTouchedFile of
    Nothing -> (Nothing,) <$> liftIO (Codebase.runTransaction codebase Queries.getImplicitSyntaxEnabled)
    Just uri -> do
      analysis <- runMaybeT (FA.getFileAnalysis uri)
      case analysis of
        Nothing -> throwError "The file changed. Retry the edit after it has been checked."
        Just FileAnalysis {parsedFile, typecheckedFile, implicitMode} ->
          pure (Right <$> typecheckedFile <|> Left <$> parsedFile, implicitMode)
  parsedFQN <- case Names.parseTextEither fqn of
    Left err -> throwError err
    Right parsedFQN -> do
      pure parsedFQN
  Backend.DefinitionResults {termResults, typeResults, typeAliasResults} <- liftIO $ do
    Codebase.runTransaction codebase $ Backend.definitionsByName codebase nameSearch Backend.IncludeCycles Names.ExactName (Set.singleton (HQ.NameOnly parsedFQN))
  pped <- currentPPED
  toIO <- lift $ askRunInIO
  let appendText _fp rendered _aboveFold = toIO $ do
        let range = Range (Position 0 0) (Position 0 0)
        let description = "Edit definition: " <> fqn
        let params =
              ApplyWorkspaceEditParams
                (Just description)
                (WorkspaceEdit (Just ((Map.singleton fileUri [TextEdit range (rendered <> "\n\n")]))) Nothing Nothing)
        Debug.debugM Debug.LSP "Applying workspace edit for editDefinitionByFQN" params
        void $ sendRequest Msg.SMethod_WorkspaceApplyEdit params $ \case
          Left err -> Debug.debugM Debug.LSP "Error applying workspace edit" err
          Right _ -> pure ()
  printers <-
    if allowImplicitSyntax
      then do
        pp <- getCurrentProjectPath
        current <- liftIO (maybe Branch.empty0 Branch.head <$> Codebase.getBranchAtProjectPath codebase pp)
        let ids = ProjectPath.toIds pp
        root <- liftIO (Branch.head <$> Codebase.expectProjectBranchRoot codebase ids.project ids.branch)
        let absolute = bimap (Set.map (first Name.makeAbsolute)) (Set.map (first Name.makeAbsolute)) (SourceMarks.fromBranch root)
            marks = SourceMarks.fromBranch current <> absolute
        pure (mapPrinters (either (throwError . SourceFilePrinter.describeError) pure) . implicitPrinters marks pped True)
      else pure (guardedPrinters codebase (throwError . SourceFilePrinter.describeError) pped True)
  numRendered <- renderToFileWith printers codebase (const True) appendText mayUnisonFile fp WithinFold pped termResults typeResults typeAliasResults
  pure (numRendered > 0)
