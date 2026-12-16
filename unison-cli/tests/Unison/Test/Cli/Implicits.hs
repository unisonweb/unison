module Unison.Test.Cli.Implicits (test) where

import Control.Exception (bracket)
import Data.List (isInfixOf)
import EasyTest
import U.Codebase.Sqlite.Queries qualified as Q
import Unison.Codebase qualified as Codebase
import Unison.Test.Ucm qualified as Ucm

test :: Test ()
test =
  scope "implicit-commands" $
    tests
      [ scope "persisted-given" do
          output <- io $ withCodebase \c -> do
            _ <-
              Ucm.runTranscript c $
                unlines
                  [ "```ucm",
                    "scratch/main> config.set experimental.implicits true",
                    "scratch/main> builtins.merge",
                    "scratch/main> builtins.merge",
                    "```",
                    "```unison",
                    "given dictionary : Nat = 42",
                    "```",
                    "```ucm",
                    "scratch/main> add",
                    "```"
                  ]
            Ucm.runTranscript c $
              unlines
                [ "```unison",
                  "answer : Nat",
                  "answer = summon",
                  "> answer",
                  "```",
                  "```ucm",
                  "scratch/main> add",
                  "scratch/main> view answer",
                  "scratch/main> find : a => a",
                  "```",
                  "```unison :error",
                  "unconstrained = summon",
                  "```"
                ]
          expect ("42" `isInfixOf` output)
          expect ("summon : a => a" `isInfixOf` output)
          expect ("give dictionary" `isInfixOf` output)
          expect ("I need a type annotation" `isInfixOf` output),
        scope "qualified-alias-edit" do
          output <- io $ withCodebase \c ->
            Ucm.runTranscript c $
              unlines
                [ "```ucm",
                  "scratch/main> config.set experimental.implicits true",
                  "scratch/main> builtins.merge",
                  "```",
                  "```unison",
                  "type alias Choice = Nat => Nat",
                  "type alias Choose = Choice",
                  "given first : Nat = 42",
                  "f : Choose",
                  "f = summon",
                  "```",
                  "```ucm",
                  "scratch/main> add",
                  "```",
                  "```unison",
                  "answer : Nat",
                  "answer = f",
                  "> answer",
                  "```",
                  "```ucm",
                  "scratch/main> add",
                  "scratch/main> edit.new Choice Choose f answer",
                  "```",
                  "```ucm",
                  "scratch/main> load scratch.u",
                  "```",
                  "```ucm",
                  "scratch/main> update",
                  "```",
                  "```ucm",
                  "scratch/main> config.set experimental.implicits false",
                  "```",
                  "```ucm :error",
                  "scratch/main> edit.new Choice",
                  "```",
                  "```ucm :error",
                  "scratch/main> edit.new Choose",
                  "```",
                  "```ucm :error",
                  "scratch/main> edit.new f",
                  "```",
                  "```ucm :error",
                  "scratch/main> edit.new answer",
                  "```"
                ]
          expect ("42" `isInfixOf` output)
          expect ("give first" `isInfixOf` output)
          expect ("explicit dictionary syntax" `isInfixOf` output),
        scope "class-alias-edit" do
          output <- io $ withCodebase \c ->
            Ucm.runTranscript c $
              unlines
                [ "```ucm",
                  "scratch/main> config.set experimental.implicits true",
                  "scratch/main> builtins.merge",
                  "```",
                  "```unison",
                  "type alias Count = Nat",
                  "structural class Box a = { value : a }",
                  "given box : Box Count = Box.Box 37",
                  "```",
                  "```ucm",
                  "scratch/main> add",
                  "```",
                  "```unison",
                  "answer : Nat",
                  "answer = Box.value",
                  "> answer",
                  "```",
                  "```ucm",
                  "scratch/main> add",
                  "scratch/main> edit.new Count Box box answer",
                  "```",
                  "```ucm",
                  "scratch/main> load scratch.u",
                  "```",
                  "```ucm",
                  "scratch/main> update",
                  "```"
                ]
          expect ("37" `isInfixOf` output)
          expect ("class Box" `isInfixOf` output)
          expect ("given box" `isInfixOf` output)
          expect ("give box" `isInfixOf` output),
        scope "aliases-in-dictionary-search" do
          output <- io $ withCodebase \c -> do
            _ <-
              Ucm.runTranscript c $
                unlines
                  [ "```ucm",
                    "scratch/main> config.set experimental.implicits true",
                    "scratch/main> builtins.merge",
                    "```",
                    "```unison",
                    "type alias Count = Nat",
                    "given dictionary : Count = 42",
                    "```",
                    "```ucm",
                    "scratch/main> add",
                    "```"
                  ]
            Ucm.runTranscript c $
              unlines
                [ "```unison",
                  "answer : Nat",
                  "answer = summon",
                  "again : Count",
                  "again = summon",
                  "> answer",
                  "```",
                  "```ucm",
                  "scratch/main> add",
                  "scratch/main> view again",
                  "```",
                  "```unison :error",
                  "unknown = summon",
                  "```"
                ]
          expect ("42" `isInfixOf` output)
          expect ("again : Count" `isInfixOf` output)
          expect ("give dictionary" `isInfixOf` output)
          expect ("I need a type annotation" `isInfixOf` output),
        scope "repeat-install-undoes-in-one-step" do
          (before, installed, repeated, undone) <- io $ withCodebase \c -> do
            _ <-
              Ucm.runTranscript c $
                unlines
                  [ "```unison",
                    "existing = 1",
                    "```",
                    "```ucm",
                    "scratch/main> add",
                    "scratch/main> config.set experimental.implicits true",
                    "```"
                  ]
            before <- currentHead c
            let command cmd = Ucm.runTranscript c (unlines ["```ucm", "scratch/main> " <> cmd, "```"])
            _ <- command "builtins.merge"
            installed <- currentHead c
            _ <- command "builtins.merge"
            repeated <- currentHead c
            _ <- command "undo"
            undone <- currentHead c
            pure (before, installed, repeated, undone)
          expectNotEqual before installed
          expectEqual installed repeated
          expectEqual before undone,
        scope "edit-reload-pins-dictionary" do
          (before, after, output) <- io $ withCodebase \c -> do
            _ <-
              Ucm.runTranscript c $
                unlines
                  [ "```ucm",
                    "scratch/main> config.set experimental.implicits true",
                    "scratch/main> builtins.merge",
                    "```",
                    "```unison",
                    "given first : Nat = 42",
                    "answer : Nat",
                    "answer = summon",
                    "```",
                    "```ucm",
                    "scratch/main> add",
                    "```",
                    "```unison",
                    "given second : Nat = 43",
                    "```",
                    "```ucm",
                    "scratch/main> add",
                    "```"
                  ]
            before <- currentHead c
            output <-
              Ucm.runTranscript c $
                unlines
                  [ "```ucm",
                    "scratch/main> edit.new answer",
                    "scratch/main> load scratch.u",
                    "scratch/main> update",
                    "```",
                    "```unison :error",
                    "ambiguous : Nat",
                    "ambiguous = summon",
                    "```"
                  ]
            after <- currentHead c
            pure (before, after, output)
          expect ("give " `isInfixOf` output)
          expect ("give first" `isInfixOf` output)
          expect ("More than one given" `isInfixOf` output)
          expectEqual before after,
        scope "class-getter-and-explicit-override" do
          output <- io $ withCodebase \c ->
            Ucm.runTranscript c $
              unlines
                [ "```ucm",
                  "scratch/main> config.set experimental.implicits true",
                  "scratch/main> builtins.merge",
                  "```",
                  "```unison",
                  "structural class Box a = { get : a }",
                  "given box : Box Nat = Box.Box 17",
                  "```",
                  "```ucm",
                  "scratch/main> add",
                  "```",
                  "```unison",
                  "picked : Nat",
                  "picked = Box.get",
                  "manual : Nat",
                  "manual = give Box.get (Box.Box 25)",
                  "> picked + manual",
                  "```"
                ]
          expect ("42" `isInfixOf` output),
        scope "explicit-install-preserves-user-summon" do
          output <- io $ withCodebase \c ->
            Ucm.runTranscript c $
              unlines
                [ "```unison",
                  "builtin.summon = 37",
                  "```",
                  "```ucm",
                  "scratch/main> add",
                  "scratch/main> config.set experimental.implicits true",
                  "scratch/main> builtins.merge",
                  "```",
                  "```unison",
                  "> builtin.summon",
                  "```"
                ]
          expect ("37" `isInfixOf` output),
        scope "disabled-mode-refuses-lossy-edits" do
          output <- io $ withCodebase \c -> do
            _ <-
              Ucm.runTranscript c $
                unlines
                  [ "```ucm",
                    "scratch/main> config.set experimental.implicits true",
                    "scratch/main> builtins.merge",
                    "```",
                    "```unison",
                    "given dictionary : Nat = 42",
                    "answer : Nat",
                    "answer = summon",
                    "ordinary = 5",
                    "```",
                    "```ucm",
                    "scratch/main> add",
                    "scratch/main> config.set experimental.implicits false",
                    "```"
                  ]
            Ucm.runTranscript c $
              unlines
                [ "```ucm :error",
                  "scratch/main> edit.new answer",
                  "```",
                  "```ucm :error",
                  "scratch/main> view builtin.summon",
                  "```",
                  "```ucm",
                  "scratch/main> edit.new ordinary",
                  "scratch/main> load scratch.u",
                  "```"
                ]
          expect ("explicit dictionary syntax" `isInfixOf` output)
          expect ("ordinary = 5" `isInfixOf` output),
        scope "mode-change-discards-stale-file" do
          output <- io $ withCodebase \c ->
            Ucm.runTranscript c $
              unlines
                [ "```ucm",
                  "scratch/main> config.set experimental.implicits true",
                  "scratch/main> builtins.merge",
                  "```",
                  "```unison",
                  "given dictionary : Nat = 42",
                  "```",
                  "```ucm",
                  "scratch/main> config.set experimental.implicits false",
                  "```",
                  "```ucm :error",
                  "scratch/main> add",
                  "```",
                  "```ucm :error",
                  "scratch/main> config.set experimental.implicits yes",
                  "```",
                  "```ucm",
                  "scratch/main> config.get experimental.implicits",
                  "```"
                ]
          expect ("nothing for me to add" `isInfixOf` output)
          expect ("accepts only true or false" `isInfixOf` output)
          expect ("experimental.implicits = \"false\"" `isInfixOf` output)
      ]
  where
    currentHead c = Ucm.lowLevel c \cb -> Codebase.runTransaction cb do
      (project, branch, _) <- Q.expectCurrentProjectPath
      Q.expectProjectBranchHeadHash project branch
    withCodebase = bracket (Ucm.initCodebase Ucm.CodebaseFormat2) Ucm.deleteCodebase
