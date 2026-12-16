{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

{- This module kicks off the Transcript Tests.
   It doesn't do the transcript parsing itself.
-}
module Main (main) where

import Data.ByteString qualified as BS
import Data.List
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import EasyTest
import System.Directory
import System.Environment (getArgs, setEnv)
import System.FilePath
  ( replaceExtension,
    splitFileName,
    takeDirectory,
    takeExtensions,
    (</>),
  )
import System.IO.CodePage (withCP65001)
import System.IO.Silently (silence)
import Text.Megaparsec qualified as MP
import Unison.Codebase.Init (withNewUcmCodebaseOrExit)
import Unison.Codebase.SqliteCodebase qualified as SC
import Unison.Codebase.Transcript.Parser qualified as Transcript
import Unison.Codebase.Transcript.Runner qualified as Transcript
import Unison.Codebase.Verbosity qualified as Verbosity
import Unison.Prelude
import Unison.Runtime.JIT qualified as JIT
import Unison.Util.Timing
import UnliftIO qualified
import UnliftIO.STM qualified as STM

data TestConfig = TestConfig
  { matchPrefix :: Maybe String
  }
  deriving (Show)

type TestBuilder =
  -- | directory containing prelude & transcript `FilePath`s
  FilePath ->
  -- | directory to write output files to (often the same as the previous argument)
  FilePath ->
  -- | prelude files (relative to previous directory `FilePath`)
  [FilePath] ->
  -- | transcript file (relative to earlier directory `FilePath`)
  FilePath ->
  Test ()

testBuilder ::
  Bool ->
  Bool ->
  ((FilePath, Text) -> IO ()) ->
  FilePath ->
  FilePath ->
  [FilePath] ->
  FilePath ->
  Test ()
testBuilder expectFailure replaceOriginal recordFailure inputDir outputDir prelude transcript = time (Text.pack transcript) $ do
  scope transcript do
    let debugName = "transcript"
    outputs <-
      io $ UnliftIO.withSystemTempDirectory debugName \tempDir ->
        withNewUcmCodebaseOrExit SC.init Verbosity.Silent debugName tempDir SC.DoLock \codebase -> do
          jit <- JIT.newJIT =<< JIT.readConfig
          flip UnliftIO.finally (JIT.jitShutdown jit) $ Transcript.withRunner jit (Transcript.testConfig (tempDir </> "credentials.json")) Verbosity.Silent "TODO: pass version here" \runTranscript ->
            for files \filePath -> do
              transcriptSrc <- BS.readFile $ inputDir </> filePath
              out <- silence $ runTranscript filePath transcriptSrc codebase
              pure (filePath, out)
    for_ outputs \case
      (filePath, Left err) -> do
        let outputFile = outputDir </> outputFileForTranscript filePath
        case err of
          Transcript.PortBindingFailure -> do
            let errMsg = "Failed to bind codebase server to the default port when running transcripts in " <> filePath
            io . writeUtf8 outputFile $ Text.pack errMsg
            when (not expectFailure) $ do
              io $ recordFailure (inputDir </> filePath, Text.pack errMsg)
              crash errMsg
          Transcript.ParseError errors -> do
            let bundle = MP.errorBundlePretty errors
                errMsg = "Error parsing " <> filePath <> ": " <> bundle
            -- Drop the file name, to avoid POSIX/Windows conflicts
            io . writeUtf8 outputFile . Text.dropWhile (/= ':') $ Text.pack bundle
            when (not expectFailure) $ do
              io $ recordFailure (inputDir </> filePath, Text.pack errMsg)
              crash errMsg
          Transcript.RunFailure errOutput -> do
            let errText = Transcript.format errOutput
            io $ writeUtf8 outputFile errText
            when (not expectFailure) $ do
              io $ Text.putStrLn errText
              io $ recordFailure (inputDir </> filePath, errText)
              crash $ "Failure in " <> filePath
          Transcript.Exception someException -> do
            let errMsg = Text.pack $ "Exception when running " <> filePath <> ": " <> (show someException)
            io . writeUtf8 outputFile $ errMsg
            when (not expectFailure) $ do
              io $ recordFailure (inputDir </> filePath, errMsg)
              crash (Text.unpack errMsg)
      (filePath, Right out) -> do
        let outputFile = outputDir </> if replaceOriginal then filePath else outputFileForTranscript filePath
        io . createDirectoryIfMissing True $ takeDirectory outputFile
        io . writeUtf8 outputFile $ Transcript.format out
        when expectFailure $ do
          let errMsg = "Expected a failure, but transcript was successful."
          io $ recordFailure (filePath, Text.pack errMsg)
          crash errMsg
    ok
  where
    files = prelude ++ [transcript]

outputFileForTranscript :: FilePath -> FilePath
outputFileForTranscript filePath =
  replaceExtension filePath ".output.md"

enumerateTests :: TestConfig -> TestBuilder -> [FilePath] -> Test ()
enumerateTests TestConfig {..} testBuilder files = do
  io . putStrLn . unlines $
    [ "",
      "Running explicitly-named transcripts"
    ]
  -- Any files that start with _ are treated as prelude
  let (prelude, transcripts) =
        files
          & sort
          & partition (isPrefixOf "_" . snd . splitFileName)
          -- if there is a matchPrefix set, filter non-prelude files by that prefix - or return True
          & second (filter (\f -> maybe True (`isPrefixOf` f) matchPrefix))

  case length transcripts of
    0 -> pure ()
    -- EasyTest exits early with "no test results recorded" if you don't give it any tests, this keeps it going till the
    -- end so we can search all transcripts for prefix matches.
    _ ->
      tests (testBuilder "." ("unison-src" </> "transcripts" </> "project-outputs") prelude <$> transcripts)

buildTests :: TestConfig -> TestBuilder -> FilePath -> Maybe FilePath -> Test ()
buildTests TestConfig {..} testBuilder inputDir outputDir = do
  io . putStrLn . unlines $
    [ "",
      "Searching for transcripts to run in: " ++ inputDir
    ]
  files <- io $ listDirectory inputDir
  -- Any files that start with _ are treated as prelude
  let (prelude, transcripts) =
        files
          & sort
          & filter (\f -> let ext = takeExtensions f in ext == ".md" || ext == ".markdown")
          & partition (isPrefixOf "_" . snd . splitFileName)
          -- if there is a matchPrefix set, filter non-prelude files by that prefix - or return True
          & second (filter (\f -> maybe True (`isPrefixOf` f) matchPrefix))

  case length transcripts of
    0 -> pure ()
    -- EasyTest exits early with "no test results recorded"
    -- if you don't give it any tests, this keeps it going
    -- till the end so we can search all transcripts for
    -- prefix matches.
    _ -> tests (testBuilder inputDir (fromMaybe inputDir outputDir) prelude <$> transcripts)

-- | Documentation that is a transcript: its directory, the transcripts run before it in the same codebase, and the
-- document. Each is run in place, as the idempotent transcripts are, so its examples' output stays what the document
-- shows. The prefix given on the command line is matched against the document's file name.
documentationTranscripts :: [(FilePath, [FilePath], FilePath)]
documentationTranscripts =
  [ ("unison-runtime" </> "src" </> "Unison" </> "Runtime" </> "Loop", ["README" </> "prelude.md"], "README.md"),
    ("unison-runtime" </> "src" </> "Unison" </> "Runtime" </> "Loop", ["README" </> "prelude.md"], "API.md"),
    ("unison-runtime" </> "src" </> "Unison" </> "Runtime" </> "PrimitiveArray", ["README" </> "prelude.md"], "README.md"),
    ("unison-runtime" </> "src" </> "Unison" </> "Runtime" </> "PrimitiveArray", ["README" </> "prelude.md"], "API.md")
  ]

buildDocumentationTests :: TestConfig -> TestBuilder -> [(FilePath, [FilePath], FilePath)] -> Test ()
buildDocumentationTests TestConfig {..} testBuilder documents = do
  io . putStrLn . unlines $
    [ "",
      "Running the documentation that is a transcript"
    ]
  case filter (\(_, _, f) -> maybe True (`isPrefixOf` f) matchPrefix) documents of
    [] -> pure ()
    transcripts -> tests [testBuilder dir dir prelude f | (dir, prelude, f) <- transcripts]

-- Transcripts that exit successfully get cleaned-up by the transcript parser.
-- Any remaining folders matching "transcript-.*" are output directories
-- of failed transcripts and should be moved under the "test-output" folder
cleanup :: Test ()
cleanup = do
  files' <- io $ listDirectory "."
  let dirs = filter ("transcript-" `isPrefixOf`) files'

  -- if any such codebases remain they are moved under test-output
  unless (null dirs) $ do
    io $ createDirectoryIfMissing True "test-output"
    io $ for_ dirs (\d -> renameDirectory d ("test-output" </> d))
    io . putStrLn . unlines $
      [ "",
        "NOTE: All transcript codebases have been moved into",
        "the `test-output` directory. Feel free to delete it."
      ]

test :: TestConfig -> Test ()
test config = do
  -- We manually aggregate and display failures at the end to it much easier to see
  -- what went wrong in CI
  failuresVar <- io $ STM.newTVarIO []
  let recordFailure failure = STM.atomically $ STM.modifyTVar' failuresVar (failure :)
  buildTests config (testBuilder False False recordFailure) ("unison-src" </> "transcripts") Nothing
  buildTests config (testBuilder False True recordFailure) ("unison-src" </> "transcripts" </> "idempotent") Nothing
  buildTests config (testBuilder False False recordFailure) ("unison-src" </> "transcripts-using-base") Nothing
  buildTests config (testBuilder True False recordFailure) ("unison-src" </> "transcripts" </> "errors") Nothing
  enumerateTests config (testBuilder False False recordFailure) $ [] -- add any explicitly named transcript files here
  buildDocumentationTests config (testBuilder False True recordFailure) documentationTranscripts
  failures <- io $ STM.readTVarIO failuresVar
  -- Print all aggregated failures
  when (not $ null failures) . io $ Text.putStrLn $ "Failures:"
  for_ failures $ \(filepath, msg) -> io $ do
    Text.putStrLn $ Text.replicate 80 "="
    Text.putStrLn $ "🚨 " <> Text.pack filepath <> ": "
    Text.putStrLn msg
  cleanup

handleArgs :: TestConfig -> [String] -> TestConfig
handleArgs acc [prefix] = acc {matchPrefix = Just prefix}
handleArgs acc _ = acc

defaultConfig :: TestConfig
defaultConfig = TestConfig Nothing

main :: IO ()
main = withCP65001 $ do
  -- a deoptimization table the optimizer cannot build fails the transcript
  -- instead of loading the code unoptimized with a warning
  -- (Unison.Runtime.Machine.strictDeopt)
  setEnv "UNISON_STRICT_DEOPT" "1"
  run . test =<< handleArgs defaultConfig <$> getArgs
