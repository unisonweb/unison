-- | How transcripts behave when the MCP server runs them ('Transcript.mcpConfig'), compared with a transcript test.
module Unison.Test.MCP.Runner (test) where

import Control.Exception (finally)
import Control.Monad.IO.Class (liftIO)
import Data.Either (isLeft)
import Data.Foldable (for_, traverse_)
import Data.List (isPrefixOf, isSuffixOf)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.IO qualified as Text
import Data.Traversable (for)
import EasyTest
import System.Directory (doesFileExist, listDirectory, removeDirectoryRecursive, removeFile)
import System.IO.Temp qualified as Temp
import Unison.Codebase qualified as Codebase
import Unison.Codebase.Editor.HandleInput.Merge2 (lineMergedNames, lineMergedNote)
import Unison.Codebase.Init qualified as Codebase.Init
import Unison.Codebase.SqliteCodebase qualified as SC
import Unison.Codebase.Transcript (Transcript)
import Unison.Codebase.Transcript.Parser qualified as Transcript
import Unison.Codebase.Transcript.Runner qualified as Transcript
import Unison.Codebase.Verbosity qualified as Verbosity
import Unison.Merge.ThreeWay qualified as Merge
import Unison.Runtime.JIT qualified as JIT
import Unison.Syntax.Name qualified as Name

test :: Test ()
test =
  scope "mcp.runner" . tests $
    [ scope "an empty search is not a failure for the MCP server" do
        result <- runTranscriptWith mcp (ucm ["scratch/main> find nothing_is_called_this"])
        expect (not (failed result)),
      scope "an empty search stops a transcript test" do
        result <- runTranscriptWith testConfig (ucm ["scratch/main> find nothing_is_called_this"])
        expect (failed result),
      scope "listing an empty namespace is not a failure for the MCP server" do
        result <- runTranscriptWith mcp (ucm ["scratch/main> ls nothing_is_called_this"])
        expect (not (failed result)),
      scope "docs on a definition with no documentation is not a failure for the MCP server" do
        result <- runTranscriptWith mcp (undocumented <> ucm ["scratch/main> docs foo", "scratch/main> ls"])
        expect (not (failed result))
        either (crash . show) (expectTextContaining ["has no documentation"] . Text.pack . renderOutput) result,
      scope "docs on a definition with no documentation stops a transcript test" do
        result <- runTranscriptWith testConfig (undocumented <> ucm ["scratch/main> docs foo"])
        expect (failed result),
      scope "docs on a name that doesn't exist is still a failure for the MCP server" do
        result <- runTranscriptWith mcp (ucm ["scratch/main> docs nothing_is_called_this"])
        expect (failed result),
      scope "a project that doesn't exist is an error, with the projects that do" do
        result <- runTranscriptWith mcp (ucm ["myproject/main> ls"])
        expectFailureMentioning ["There is no project named `myproject`", "scratch"] result,
      scope "a project that doesn't exist is created for a transcript test" do
        result <- runTranscriptWith testConfig (ucm ["myproject/main> branches"])
        expect (not (failed result)),
      scope "a branch that doesn't exist is an error, with the branches that do" do
        result <- runTranscriptWith mcp (ucm ["scratch/nope> ls"])
        expectFailureMentioning ["has no branch named `nope`", "main"] result,
      scope "a branch created by an earlier command can be named" do
        result <- runTranscriptWith mcp (ucm ["scratch/main> branch alice", "scratch/alice> ls"])
        expect (not (failed result)),
      scope "a unison block right after an update that couldn't finish is checked" do
        result <- runTranscriptWith mcp updateThatCannotFinish
        case result of
          Left err -> crash (show err)
          Right output ->
            -- The block comes after the file that UCM wrote for the update, and it must get UCM's report of what it
            -- typechecked, like any other unison block.
            expectTextContaining ["I couldn't complete the update", "foo : Text"] (Text.pack (renderOutput output)),
      scope "the reply to a merge that stops says how long its file is, and how many conflicts it has" do
        result <- runTranscriptWith mcp conflictingMerge
        liftIO (listDirectory "." >>= traverse_ removeFile . filter (\file -> "merge-" `isPrefixOf` file && ".u" `isSuffixOf` file))
        expectFailureMentioning ["lines", "1 conflict,", "Search the file for"] result,
      scope "a file UCM writes for the MCP server is on disk, added to across transcripts, and loadable" do
        (dir, file) <- workFile
        first <- runTranscriptWith mcp (definition "foo" <> ucm ["scratch/main> edit.to " <> Text.pack file <> " foo"])
        either (crash . show) (const (pure ())) first
        second <- runTranscriptWith mcp (definition "bar" <> ucm ["scratch/main> edit.to " <> Text.pack file <> " bar"])
        expect (not (failed second))
        contents <- io (Text.readFile file)
        expectTextContaining ["bar : Nat", "foo : Nat"] contents
        -- The newer definition goes above the older one, as at the command line.
        expect (Text.length (fst (Text.breakOn "bar" contents)) < Text.length (fst (Text.breakOn "foo" contents)))
        loaded <- runTranscriptWith mcp (ucm ["scratch/main> builtins.merge lib.builtins", "scratch/main> load " <> Text.pack file])
        either (crash . show) (expectTextContaining ["bar : Nat", "foo : Nat"] . Text.pack . renderOutput) loaded
        io (removeDirectoryRecursive dir),
      scope "edit.to leaves out what the file already has, without a load in between" do
        (dir, file) <- workFile
        twice <-
          runTranscriptWith
            mcp
            (definition "foo" <> ucm ["scratch/main> edit.to " <> Text.pack file <> " foo", "scratch/main> edit.to " <> Text.pack file <> " foo"])
        either (crash . show) (expectTextContaining ["I added 1 definitions", "already has every definition"] . Text.pack . renderOutput) twice
        contents <- io (Text.readFile file)
        expect (length (Text.breakOnAll "foo : Nat" contents) == 1)
        io (removeDirectoryRecursive dir),
      scope "a file loaded in one transcript is what update saves in the next, and update takes a file" do
        (dir, file) <- workFile
        io (Text.writeFile file "foo : Nat\nfoo = 1\n")
        -- The runner is one per server, so the two transcripts have to share it.
        results <- runTranscriptsWith mcp [ucm ["scratch/main> builtins.merge lib.builtins", "scratch/main> load " <> Text.pack file], ucm ["scratch/main> update", "scratch/main> view foo"]]
        traverse_ (either (crash . show) (const (pure ()))) results
        either (crash . show) (expectTextContaining ["foo = 1"] . Text.pack . renderOutput) (last results)
        io (Text.writeFile file "foo : Nat\nfoo = 2\n")
        byFile <- runTranscriptsWith mcp [ucm ["scratch/main> builtins.merge lib.builtins", "scratch/main> update " <> Text.pack file, "scratch/main> view foo"]]
        either (crash . show) (expectTextContaining ["foo = 2"] . Text.pack . renderOutput) (last byFile)
        io (removeDirectoryRecursive dir),
      scope "load writes the definitions it pulls in into the file, above the fold" do
        (dir, file) <- workFile
        let setup =
              Text.unlines
                [ "``` ucm",
                  "scratch/main> builtins.merge lib.builtins",
                  "```",
                  "",
                  "``` unison",
                  "type Shape = Square Nat | Circle Nat",
                  "Shape.area : Shape -> Nat",
                  "Shape.area = cases",
                  "  Square s -> s * s",
                  "  Circle r -> 3 * r * r",
                  "Shape.twice : Shape -> Nat",
                  "Shape.twice s = 2 * Shape.area s",
                  "```",
                  "",
                  "``` ucm",
                  "scratch/main> add",
                  "```"
                ]
        io (Text.writeFile file "type Shape = Square Nat | Circle Nat | Dot\n\nShape.area : Shape -> Nat\nShape.area = cases\n  Square s -> s * s\n  Circle r -> 3 * r * r\n  Dot -> 0\n\nShape.check = Shape.twice Dot\n\n---- below the fold\n\nShape.ignored = 1\n")
        results <- runTranscriptsWith mcp [setup <> ucm ["scratch/main> load " <> Text.pack file]]
        either (crash . show) (expectTextContaining ["Added to the file, from the codebase: Shape.twice"] . Text.pack . renderOutput) (last results)
        contents <- io (Text.readFile file)
        expectTextContaining ["-- Added these definitions from the branch, since they depend on", "Shape.twice", "---- below the fold", "Shape.ignored = 1"] contents
        expect (all ((<= 70) . Text.length) (filter (Text.isPrefixOf "-- ") (Text.lines contents)))
        -- Above the fold, after the user's own definitions.
        expect (Text.length (fst (Text.breakOn "Shape.check" contents)) < Text.length (fst (Text.breakOn "Shape.twice : " contents)))
        expect (Text.length (fst (Text.breakOn "Shape.twice : " contents)) < Text.length (fst (Text.breakOn "---- below" contents)))
        io (removeDirectoryRecursive dir),
      scope "namespace and dependent edits retain type aliases" do
        traverse_
          ( \command -> do
              (dir, file) <- workFile
              let target = if command == "edit.namespace.to" then " ." else " Count"
              result <- runTranscriptWith mcp (aliasSetup <> ucm ["scratch/main> " <> command <> " " <> Text.pack file <> target, "scratch/main> load " <> Text.pack file])
              expect (not (failed result))
              contents <- io (Text.readFile file)
              expectTextContaining ["type alias Count", "type alias Outer", "identity : Outer -> Outer"] contents
              io (removeDirectoryRecursive dir)
          )
          ["edit.namespace.to", "edit.dependents.to"],
      scope "load follows and renders dependent type aliases" do
        (dir, file) <- workFile
        io (Text.writeFile file "type alias Count = Int\n\nresult : Outer -> Outer\nresult = identity\n")
        result <- runTranscriptWith mcp (aliasSetup <> ucm ["scratch/main> load " <> Text.pack file])
        expect (not (failed result))
        contents <- io (Text.readFile file)
        expectTextContaining ["type alias Outer", "identity : Outer -> Outer", "-- Added these definitions from the branch"] contents
        io (removeDirectoryRecursive dir),
      scope "deleting an alias preserves its dependent alias in the repair file" do
        before <- io (listDirectory ".")
        result <- runTranscriptWith mcp (aliasSetup <> ucm ["scratch/main> delete Count"])
        expectFailureMentioning ["delete"] result
        after <- io (listDirectory ".")
        let files = filter (\file -> file `notElem` before && "delete-" `isPrefixOf` file && ".u" `isSuffixOf` file) after
        expect (length files == 1)
        contents <- io (Text.concat <$> traverse Text.readFile files)
        expectTextContaining ["type alias Outer", "identity : Outer -> Outer"] contents
        io (traverse_ removeFile files),
      scope "deleting an alias without dependents succeeds" do
        let setup = Text.unlines ["``` ucm", "scratch/main> builtins.merge lib.builtins", "```", "``` unison", "type alias Count = Nat", "```", "``` ucm", "scratch/main> add", "scratch/main> delete Count", "```"]
        result <- runTranscriptWith mcp setup
        expect (not (failed result)),
      scope "aliases can be copied from the branch and from lib" do
        results <-
          runTranscriptsWith
            mcp
            [ ucm ["scratch/main> builtins.merge lib.builtins"] <> source "type alias Count = Nat" <> ucm ["scratch/main> add", "scratch/main> alias.type Count Copy", "scratch/main> move.type Count lib.example.Count", "scratch/main> alias.type lib.example.Count FromLib"],
              ucm ["scratch/main> view Copy"],
              ucm ["scratch/main> view FromLib"]
            ]
        traverse_ (either (crash . show) (const (pure ()))) results
        case results of
          [_, copy, fromLib] -> do
            either (crash . show) (expectTextContaining ["type alias Copy = Nat"] . Text.pack . renderOutput) copy
            either (crash . show) (expectTextContaining ["type alias FromLib = Nat"] . Text.pack . renderOutput) fromLib
          _ -> crash "expected three transcript results",
      scope "a declaration can replace an alias" do
        results <-
          runTranscriptsWith
            mcp
            [ ucm ["scratch/main> builtins.merge lib.builtins"] <> source "type alias Count = Nat" <> ucm ["scratch/main> add"] <> source "structural type Count = Count Nat" <> ucm ["scratch/main> update"],
              ucm ["scratch/main> view Count"] <> source "value : Count\nvalue = Count.Count 42"
            ]
        traverse_ (either (crash . show) (const (pure ()))) results
        either (crash . show) (expectTextContaining ["structural type Count", "value : Count"] . Text.pack . renderOutput) (last results),
      scope "replacing a declaration with an alias removes its constructors" do
        results <-
          runTranscriptsWith
            mcp
            [ ucm ["scratch/main> builtins.merge lib.builtins"] <> source "structural type Count = Count Nat" <> ucm ["scratch/main> add"] <> source "type alias Count = Nat" <> ucm ["scratch/main> update"],
              ucm ["scratch/main> view Count", "scratch/main> find Count"]
            ]
        traverse_ (either (crash . show) (const (pure ()))) results
        case last results of
          Left err -> crash (show err)
          Right output -> do
            let text = Text.pack (renderOutput output)
            expectTextContaining ["type alias Count = Nat"] text
            expect (not ("Count.Count" `Text.isInfixOf` text))
            expect (not ("weren't found" `Text.isInfixOf` text)),
      scope "find and signature display stored aliases" do
        results <-
          runTranscriptsWith
            mcp
            [ ucm ["scratch/main> builtins.merge lib.builtins"] <> source "type alias Count = Nat" <> ucm ["scratch/main> add"],
              ucm ["scratch/main> find Count"],
              ucm ["scratch/main> find.verbose Count"],
              ucm ["scratch/main> signature Count"]
            ]
        case results of
          [setup, found, verbose, signature] -> do
            either (crash . show) (const (pure ())) setup
            for_ [found, verbose] $ either (crash . show) (expectTextContaining ["type alias Count"] . Text.pack . renderOutput)
            either (crash . show) (expectTextContaining ["(type alias)"] . Text.pack . renderOutput) signature
          _ -> crash "expected four transcript results",
      scope "merge preserves alias dependencies and installs aliases" do
        results <-
          runTranscriptsWith
            mcp
            [ aliasSetup <> ucm ["scratch/main> branch alice"] <> source "type alias Count = Int" <> ucm ["scratch/alice> update", "scratch/main> branch bob"] <> source "other = 99" <> ucm ["scratch/bob> add", "scratch/alice> merge /bob"],
              ucm ["scratch/alice> view Count Outer identity other"]
            ]
        traverse_ (either (crash . show) (const (pure ()))) results
        either (crash . show) (expectTextContaining ["type alias Count = Int", "type alias Outer = Count", "identity : Outer -> Outer", "other = 99"] . Text.pack . renderOutput) (last results),
      scope "conflicting alias bodies can be resolved and saved" do
        before <- io (listDirectory ".")
        results <-
          runTranscriptsWith
            mcp
            [ aliasSetup <> ucm ["scratch/main> branch alice"] <> source "type alias Count = Int" <> ucm ["scratch/alice> update", "scratch/main> branch bob"] <> source "type alias Count = Text" <> ucm ["scratch/bob> update", "scratch/alice> merge /bob"],
              source "type alias Count = Int\ntype alias Outer = Count\nidentity : Outer -> Outer\nidentity x = x" <> ucm ["scratch/merge-bob-into-alice> update"],
              ucm ["scratch/alice> view Count Outer identity"]
            ]
        case results of
          [conflict, saved, resolved] -> do
            either (crash . show) (const (pure ())) saved
            expectFailureMentioning ["conflict", "merge-bob-into-alice"] conflict
            either (crash . show) (expectTextContaining ["type alias Count = Int", "type alias Outer = Count", "identity : Outer -> Outer"] . Text.pack . renderOutput) resolved
          _ -> crash "expected three transcript results"
        after <- io (listDirectory ".")
        let files = filter (\file -> file `notElem` before && "merge-" `isPrefixOf` file && ".u" `isSuffixOf` file) after
        contents <- io (Text.concat <$> traverse Text.readFile files)
        expectTextContaining ["type alias Count", "type alias Outer", "identity : Outer -> Outer"] contents
        io (traverse_ removeFile files),
      scope "branch diff renders added changed and deleted aliases" do
        results <-
          runTranscriptsWith
            mcp
            [ aliasSetup <> ucm ["scratch/main> branch changed"] <> source "type alias Count = Int\ntype alias Added = Text" <> ucm ["scratch/changed> update"],
              ucm ["scratch/changed> diff.branch /main /changed"],
              ucm ["scratch/changed> diff.branch /changed /main"]
            ]
        either (crash . show) (const (pure ())) (head results)
        traverse_ (either (crash . show) (expectTextContaining ["type alias Count", "type alias Added"] . Text.pack . renderOutput)) (tail results),
      scope "upgrade propagates through alias dependencies" do
        let setup = source "type alias old.Count = Nat\ntype alias new.Count = Int\ntype alias Outer = old.Count\nidentity : Outer -> Outer\nidentity x = x"
        result <- runTranscriptWith mcp (ucm ["scratch/main> builtins.merge lib.builtins"] <> setup <> ucm ["scratch/main> add", "scratch/main> move.type old.Count lib.old.Count", "scratch/main> move.type new.Count lib.new.Count", "scratch/main> upgrade old new", "scratch/main> view Outer identity"] <> source "result : Int\nresult = identity +42")
        either (crash . show) (expectTextContaining ["I upgraded old to new", "type alias Outer", "identity : Outer -> Outer", "result : Int"] . Text.pack . renderOutput) result,
      scope "a unique type defined after a codebase change doesn't get the GUID of one defined before it" do
        results <-
          runTranscriptsWith
            mcp
            [ Text.unlines
                [ "``` ucm",
                  "scratch/main> builtins.merge lib.builtins",
                  "```",
                  "",
                  "``` unison",
                  "unique type A = A",
                  "```",
                  "",
                  "``` ucm",
                  "scratch/main> update",
                  "```"
                ],
              Text.unlines
                [ "``` unison",
                  "unique type B = B",
                  "",
                  "> typeLink A == typeLink B",
                  "```"
                ]
            ]
        traverse_ (either (crash . show) (const (pure ()))) results
        either (crash . show) (expectTextContaining ["false"] . Text.pack . renderOutput) (last results),
      scope "a transcript test keeps the files UCM writes in memory" do
        (dir, file) <- workFile
        result <- runTranscriptWith testConfig (definition "foo" <> ucm ["scratch/main> edit.to " <> Text.pack file <> " foo"])
        either (crash . show) (const (pure ())) result
        exists <- io (doesFileExist file)
        expect (not exists)
        io (removeDirectoryRecursive dir),
      scope "a definition both branches changed on different lines is named as merged at the line level" do
        let version a c = Text.unlines ["f x =", "  a = " <> a, "  b = 7", "  c = " <> c, "  a + b + c"]
            texts = Map.singleton (Name.unsafeParseText "f") <$> Merge.ThreeWay {Merge.alice = version "x + 10" "x + 2", Merge.bob = version "x + 1" "x + 20", Merge.lca = version "x + 1" "x + 2"}
        expect' (lineMergedNames texts == [Name.unsafeParseText "f"])
        expect'
          ("successfully merged at the line-level: f" `Text.isInfixOf` lineMergedNote (lineMergedNames texts)),
      scope "a definition both branches changed on the same line is left to the conflict markers" do
        let version a = Text.unlines ["f x =", "  " <> a]
            texts = Map.singleton (Name.unsafeParseText "f") <$> Merge.ThreeWay {Merge.alice = version "x + 10", Merge.bob = version "x + 20", Merge.lca = version "x + 1"}
        expect' (null (lineMergedNames texts))
        expect' (Text.null (lineMergedNote (lineMergedNames texts)))
    ]
  where
    mcp = const Transcript.mcpConfig
    testConfig = Transcript.testConfig
    source text = Text.unlines ["``` unison", text, "```"]
    aliasSetup =
      Text.unlines
        [ "``` ucm",
          "scratch/main> builtins.merge lib.builtins",
          "```",
          "``` unison",
          "type alias Count = Nat",
          "type alias Outer = Count",
          "identity : Outer -> Outer",
          "identity x = x",
          "```",
          "``` ucm",
          "scratch/main> add",
          "```"
        ]
    failed = isLeft
    -- A fresh temporary directory and a `.u` file in it, for the files UCM writes.
    workFile = io do
      dir <- Temp.getCanonicalTemporaryDirectory >>= flip Temp.createTempDirectory "ucm-mcp-runner-files"
      pure (dir, dir <> "/work.u")

-- | A transcript that adds a definition of the given name to the codebase.
definition :: Text -> Text
definition name =
  Text.unlines
    [ "``` ucm",
      "scratch/main> builtins.merge lib.builtins",
      "```",
      "",
      "``` unison",
      name <> " : Nat",
      name <> " = 1",
      "```",
      "",
      "``` ucm",
      "scratch/main> add",
      "```",
      ""
    ]

undocumented :: Text
undocumented =
  Text.unlines
    [ "``` unison",
      "foo = 1",
      "```",
      "",
      "``` ucm",
      "scratch/main> add",
      "```",
      ""
    ]

ucm :: [Text] -> Text
ucm commands = "``` ucm\n" <> Text.unlines commands <> "```\n"

-- | Two branches change the same definition in different ways, and one is merged into the other.
conflictingMerge :: Text
conflictingMerge =
  Text.unlines
    [ "``` ucm",
      "scratch/main> builtins.merge lib.builtins",
      "```",
      "",
      "``` unison",
      "foo : Nat",
      "foo = 1",
      "```",
      "",
      "``` ucm",
      "scratch/main> add",
      "scratch/main> branch alice",
      "scratch/main> branch bob",
      "```",
      "",
      "``` unison",
      "foo : Nat",
      "foo = 2",
      "```",
      "",
      "``` ucm",
      "scratch/alice> update",
      "```",
      "",
      "``` unison",
      "foo : Nat",
      "foo = 3",
      "```",
      "",
      "``` ucm",
      "scratch/bob> update",
      "scratch/alice> merge /bob",
      "```"
    ]

-- | A definition is added, then changed to a type that its dependent can't use, so the update stops. The transcript goes on (the
-- failure is expected) with a unison block, which has to be loaded.
updateThatCannotFinish :: Text
updateThatCannotFinish =
  Text.unlines
    [ "``` ucm",
      "scratch/main> builtins.merge lib.builtins",
      "```",
      "",
      "``` unison",
      "foo : Nat",
      "foo = 1",
      "",
      "bar : Nat",
      "bar = foo",
      "```",
      "",
      "``` ucm",
      "scratch/main> add",
      "```",
      "",
      "``` unison",
      "foo : Text",
      "foo = \"x\"",
      "```",
      "",
      "``` ucm :error",
      "scratch/main> update",
      "```",
      "",
      "``` unison",
      "foo : Text",
      "foo = \"x\"",
      "",
      "bar : Text",
      "bar = foo",
      "```"
    ]

runTranscriptWith :: (FilePath -> Transcript.Config) -> Text -> Test (Either Transcript.Error Transcript)
runTranscriptWith config source = head <$> runTranscriptsWith config [source]

-- | Runs the transcripts one after another on one runner and one codebase, as the MCP server does with an agent's calls.
runTranscriptsWith :: (FilePath -> Transcript.Config) -> [Text] -> Test [Either Transcript.Error Transcript]
runTranscriptsWith config sources = io do
  tmp <- Temp.getCanonicalTemporaryDirectory >>= flip Temp.createTempDirectory "ucm-mcp-runner-test"
  ( do
      jit <- JIT.newJIT =<< JIT.readConfig
      Transcript.withRunner jit (config tmp) Verbosity.Silent "Unison.Test.MCP.Runner" \runner -> do
        results <-
          Codebase.Init.withCreatedCodebase SC.init "ucm-mcp-runner-test" tmp SC.DoLock \codebase -> do
            Codebase.runTransaction codebase (Codebase.installUcmDependencies codebase)
            for sources \source -> runner "transcript" (Text.encodeUtf8 source) codebase
        either (fail . show) pure results
    )
    `finally` removeDirectoryRecursive tmp

expectFailureMentioning :: [Text] -> Either Transcript.Error Transcript -> Test ()
expectFailureMentioning needles = \case
  Left (Transcript.RunFailure failure) -> expectTextContaining needles (Text.pack (renderOutput failure))
  Left other -> crash ("expected a run failure, got " <> show other)
  Right _ -> crash "expected the transcript to fail, but it succeeded"

expectTextContaining :: [Text] -> Text -> Test ()
expectTextContaining needles haystack =
  -- Messages wrap at a width, and where they wrap depends on how long a path in them is, so compare words.
  tests [expect (Text.unwords (Text.words needle) `Text.isInfixOf` Text.unwords (Text.words haystack)) | needle <- needles]

renderOutput :: Transcript -> String
renderOutput = Text.unpack . Transcript.format
