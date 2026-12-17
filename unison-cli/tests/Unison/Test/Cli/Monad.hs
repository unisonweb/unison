module Unison.Test.Cli.Monad
  ( test,
  )
where

import Control.Lens
import Crypto.Random qualified as Random
import EasyTest
import Unison.Cli.Monad qualified as Cli
import Unison.Codebase.Editor.HandleInput.ShowDefinition (cliDefinitionPrinters)
import Unison.Codebase.Editor.StructuredArgument qualified as SA
import Unison.Lexer.Pos qualified as L
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser

test :: Test ()
test =
  (scope "Unison.Cli.Monad" . tests)
    [ scope "selecting ordinary printers preserves the next generated name" do
        (result, state) <- io $ Cli.runCli dummyEnv dummyLoopState do
          _ <- cliDefinitionPrinters PPED.empty False
          _ <- cliDefinitionPrinters PPED.empty True
          pure ()
        expectEqual' (Cli.Success ()) result
        expect case state ^. #uniqueNameSeed of
          Cli.DeterministicUniqueNameSeed 0 -> True
          _ -> False,
      scope "label" do
        (r, state) <-
          io do
            Cli.runCli dummyEnv dummyLoopState do
              Cli.label \goto -> do
                Cli.label @() \_ -> do
                  Cli.setNumberedArgs [SA.Name $ Name.unsafeParseText "foo"]
                  goto (1 :: Int)
                pure 2
        -- test that 'goto' short-circuits, as expected
        expectEqual' (Cli.Success 1) r
        -- test that calling 'goto' doesn't lose state changes made along the way
        expectEqual'
          [SA.Name $ Name.unsafeParseText "foo"]
          (state ^. #numberedArgs)
        ok,
      scope "a random unique-name seed is reused until the codebase fingerprint changes" do
        u <- io (Parser.uniqueBase32Namegen <$> Random.getSystemDRG)
        let nameAt (Parser.UniqueName f) = f (L.Pos 1 1) 52
        (same, _) <- io (Cli.uniqueNameForFingerprint (Just "a") (Cli.RandomUniqueNameSeed u (Just "a")))
        expectEqual (nameAt u) (nameAt same)
        (different, _) <- io (Cli.uniqueNameForFingerprint (Just "b") (Cli.RandomUniqueNameSeed u (Just "a")))
        expect (nameAt different /= nameAt u)
        ok
    ]

dummyEnv :: Cli.Env
dummyEnv = undefined

dummyLoopState :: Cli.LoopState
dummyLoopState =
  Cli.LoopState
    { projectPathStack = undefined,
      latestFile = Nothing,
      latestTypecheckedFile = Nothing,
      lastInput = Nothing,
      numberedArgs = [],
      lastRunResult = Nothing,
      uniqueNameSeed = Cli.DeterministicUniqueNameSeed 0,
      implicitMode = False
    }
