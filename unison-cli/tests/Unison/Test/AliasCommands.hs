module Unison.Test.AliasCommands (test) where

import Control.Exception (bracket)
import Data.List (isInfixOf)
import Data.String.Here (i)
import EasyTest (Test, expect, expectEqual, io, scope, tests)
import Unison.Codebase qualified as Codebase
import Unison.Test.Ucm qualified as Ucm
import Unison.WatchKind qualified as WatchKind

test :: Test ()
test =
  scope "alias-commands" $
    tests
      [ scope "edit-stored-aliases" do
          output <- io $ bracket (Ucm.initCodebase Ucm.CodebaseFormat2) Ucm.deleteCodebase \c ->
            Ucm.runTranscript
              c
              [i|
              ```ucm:hide
              scratch/main> builtins.merge
              ```
              ```unison:hide
              type alias Count = Nat
              type alias Outer = Count
              ```
              ```ucm
              scratch/main> add
              scratch/main> edit.new Count Outer
              ```
              ```ucm
              scratch/main> load scratch.u
              ```
              |]
          expect ("type alias Outer = Count" `isInfixOf` output),
        scope "type-directed-name-resolution" do
          output <- io $ bracket (Ucm.initCodebase Ucm.CodebaseFormat2) Ucm.deleteCodebase \c -> do
            _ <-
              Ucm.runTranscript
                c
                [i|
              ```ucm:hide
              scratch/main> builtins.merge
              ```
              ```unison
              type alias Count = Nat
              a.value : Count
              a.value = 41
              b.value = "wrong"
              answer = value Nat.+ 1
              > answer
              ```
              ```ucm
              scratch/main> add
              ```
              |]
            Ucm.runTranscript
              c
              [i|
              ```unison
              > value Nat.+ 1
              ```
              |]
          expect ("42" `isInfixOf` output),
        scope "pure-tests-are-discovered" do
          cached <- io $ bracket (Ucm.initCodebase Ucm.CodebaseFormat2) Ucm.deleteCodebase \c -> do
            _ <-
              Ucm.runTranscript
                c
                [i|
          ```ucm:hide
          scratch/main> builtins.merge
          ```
          ```unison
          type alias Results a = [a]
          type alias Tests = Results Result
          plain = [Ok "plain"]
          aliased : Tests
          aliased = [Ok "aliased"]
          unrelated = 42
          ```
          ```ucm
          scratch/main> add
          scratch/main> test
          ```
          |]
            Ucm.lowLevel c \codebase -> Codebase.runTransaction codebase (Codebase.watches WatchKind.TestWatch)
          -- A successful command alone does not catch silently skipped aliases.
          expectEqual 2 (length cached),
        scope "run-and-io-test-file-and-codebase" do
          (local, stored) <- io $ bracket (Ucm.initCodebase Ucm.CodebaseFormat2) Ucm.deleteCodebase \c -> do
            local <-
              Ucm.runTranscript
                c
                [i|
          ```ucm:hide
          scratch/main> builtins.merge
          ```
          ```unison
          type alias Action a = '{IO} a
          type alias Results = [Result]
          type alias Check = Action Results
          check : Check
          check = do [Ok "aliased-io"]
          main : Action ()
          main = do ()
          run> main
          type alias NotAnAction = Nat
          notAnAction : NotAnAction
          notAnAction = 42
          ```
          ```ucm
          scratch/main> io.test check
          scratch/main> run main
          scratch/main> add
          ```
          ```ucm:error
          scratch/main> run notAnAction
          ```
          ```ucm:error
          scratch/main> io.test notAnAction
          ```
          |]
            -- A separate runner has no latest file: these checks load stored aliases.
            stored <-
              Ucm.runTranscript
                c
                [i|
          ```ucm
          scratch/main> io.test check
          scratch/main> io.test.all
          scratch/main> run main
          ```
          |]
            pure (local, stored)
          expect ("1 test(s) passing" `isInfixOf` local)
          expect ("1 test(s) passing" `isInfixOf` stored)
      ]
