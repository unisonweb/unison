{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE RecordWildCards #-}

module Unison.CommandLine.OutputMessages where

import Control.Arrow ((***))
import Control.Lens hiding (at)
import Control.Monad.State.Strict qualified as State
import Data.Algorithm.Diff qualified as Diff
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Foldable qualified as Foldable
import Data.List (intercalate, stripPrefix)
import Data.List qualified as List
import Data.List.Extra (nubOrd, nubOrdOn)
import Data.List.NonEmpty qualified as NEList
import Data.Map qualified as Map
import Data.Ord (comparing)
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Set.NonEmpty (NESet)
import Data.Set.NonEmpty qualified as Set.NonEmpty
import Data.Set.NonEmpty qualified as Set.Nonempty
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Lazy qualified as TL
import Data.Time (UTCTime, getCurrentTime)
import Data.Tuple (swap)
import Data.Tuple.Extra (dupe)
import Data.Void (absurd)
import Debug.RecoverRTTI qualified as RTTI
import GitHub qualified as GH
import Network.HTTP.Types qualified as Http
import Servant.Client qualified as Servant
import System.Console.ANSI qualified as ANSI
import System.Console.Haskeline.Completion qualified as Completion
import System.Directory (canonicalizePath, getHomeDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (makeRelative)
import Text.Pretty.Simple (pShowNoColor, pStringNoColor)
import U.Codebase.Branch (NamespaceStats (..))
import U.Codebase.Branch.Diff (NameChanges (..))
import U.Codebase.Config qualified as Config
import U.Codebase.HashTags (CausalHash (..))
import U.Codebase.Reference (TermReferenceId, TypeReferenceId)
import U.Codebase.Reference qualified as Reference
import U.Codebase.Sqlite.Project (Project (..))
import U.Codebase.Sqlite.ProjectBranch (ProjectBranch (..))
import U.Codebase.Sqlite.ProjectReflog qualified as ProjectReflog
import Unison.ABT qualified as ABT
import Unison.Auth.Types qualified as Auth
import Unison.Builtin.Decls qualified as DD
import Unison.Cli.MergeTypes (MergeSourceAndTarget (..))
import Unison.Cli.Pretty
import Unison.Cli.ServantClientUtils qualified as ServantClientUtils
import Unison.Codebase.Editor.DisplayObject (DisplayObject (..))
import Unison.Codebase.Editor.Input (BranchIdG (..))
import Unison.Codebase.Editor.Input qualified as Input
import Unison.Codebase.Editor.Output
  ( CreatedProjectBranchFrom (..),
    MergeFileSize (..),
    NumberedArgs,
    NumberedOutput (..),
    Output (..),
    ScratchFileHandoff (..),
    ShareError (..),
    TestReportStats (CachedTests, NewlyComputed),
    TodoOutput,
    todoOutputIsEmpty,
  )
import Unison.Codebase.Editor.Output qualified as E
import Unison.Codebase.Editor.Output.BranchDiff qualified as OBD
import Unison.Codebase.Editor.Output.PushPull qualified as PushPull
import Unison.Codebase.Editor.SlurpResult qualified as SlurpResult
import Unison.Codebase.Editor.StructuredArgument (StructuredArgument)
import Unison.Codebase.Editor.StructuredArgument qualified as SA
import Unison.Codebase.Init.OpenCodebaseError qualified as CodebaseInit
import Unison.Codebase.IntegrityCheck (IntegrityResult (..), prettyPrintIntegrityErrors)
import Unison.Codebase.Path qualified as Path
import Unison.Codebase.Runtime qualified as Runtime
import Unison.Codebase.ShortCausalHash (ShortCausalHash)
import Unison.Codebase.ShortCausalHash qualified as SCH
import Unison.Codebase.SqliteCodebase.Conversions qualified as Cv
import Unison.CommandLine.FZFResolvers qualified as FZFResolvers
import Unison.CommandLine.Helpers (bigproblem, note, tip)
import Unison.CommandLine.InputPattern (InputPattern)
import Unison.CommandLine.InputPatterns (makeExample')
import Unison.CommandLine.InputPatterns qualified as IP
import Unison.ConstructorReference (GConstructorReference (..))
import Unison.ConstructorType qualified as CT
import Unison.Core.Project (ProjectBranchName (UnsafeProjectBranchName))
import Unison.DataDeclaration qualified as DD
import Unison.DeclCoherencyCheck (IncoherentDeclReason (..))
import Unison.Hash qualified as Hash
import Unison.Hash32 (Hash32)
import Unison.HashQualified qualified as HQ
import Unison.HashQualifiedPrime qualified as HQ'
import Unison.HistoryComment (HistoryComment (..), HistoryCommentRevision (..), LatestHistoryComment)
import Unison.LabeledDependency (LabeledDependency)
import Unison.LabeledDependency qualified as LD
import Unison.Lexer.Pos (Pos (..))
import Unison.Merge (GUpdated (..), TwoWay (..))
import Unison.Merge qualified as Merge
import Unison.Merge.DiffOp qualified as Merge.DiffOp
import Unison.Merge.TypeDefinition (TypeDefinitionOrBuiltin)
import Unison.Merge.TypeDefinition qualified as TypeDefinition
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.NameSegment (NameSegment)
import Unison.NameSegment qualified as NameSegment
import Unison.Names (Names (..))
import Unison.Names qualified as Names
import Unison.NamesWithHistory qualified as Names
import Unison.Parser.Ann (Ann, startingLine)
import Unison.Prelude
import Unison.PrettyPrintEnv qualified as PPE
import Unison.PrettyPrintEnv.Util qualified as PPE
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.PrettyTerminal (clearCurrentLine, putPretty')
import Unison.PrintError
  ( prettyParseError,
    prettyResolutionFailures,
    prettyVar,
    printNoteWithSource,
    rangeForErrorNote,
    rangeForWarn,
    renderCompilerBug,
    renderParseErrors,
    renderTypeWarnings,
  )
import Unison.Project (ProjectAndBranch (..), defaultBranchName)
import Unison.Reference (Reference, TermReference, TypeReference)
import Unison.Reference qualified as Reference
import Unison.Referent (Referent)
import Unison.Referent qualified as Referent
import Unison.ReferentPrime qualified as Referent
import Unison.Result qualified as Result
import Unison.Runtime.Interface (prettyError)
import Unison.Server.Backend (ShallowListEntry (..), TypeEntry (..))
import Unison.Server.Backend qualified as Backend
import Unison.Server.SearchResultPrime qualified as SR'
import Unison.Share.Sync.Types qualified as Share (CodeserverTransportError (..), GetCausalHashByPathError (..), PullError (..))
import Unison.Share.Sync.Types qualified as Sync
import Unison.ShortHash qualified as SH
import Unison.Symbol (Symbol)
import Unison.Sync.Types qualified as Share
import Unison.SyncV2.Types qualified as SyncV2
import Unison.Syntax.DeclPrinter qualified as DeclPrinter
import Unison.Syntax.HashQualified qualified as HQ (toText, unsafeFromVar)
import Unison.Syntax.Name qualified as Name (toText, unsafeParseVar)
import Unison.Syntax.NamePrinter
  ( prettyHashQualified,
    prettyHashQualified',
    prettyHashQualifiedFull,
    prettyName,
    prettyNameParens,
    prettyNamedReference,
    prettyNamedReferent,
    prettyReference,
    prettyReferent,
    prettyShortHash,
  )
import Unison.Syntax.SourceFilePrinter qualified as SourceFilePrinter
import Unison.Syntax.TermPrinter qualified as TermPrinter
import Unison.Syntax.TypePrinter qualified as TypePrinter
import Unison.Term (Term)
import Unison.Term qualified as Term
import Unison.Type (Type)
import Unison.TypeAlias qualified as TypeAlias
import Unison.Typed (Typed (..))
import Unison.Util.Alphabetical (sortAlphabetically, sortAlphabeticallyOn)
import Unison.Util.Conflicted (Conflicted (..))
import Unison.Util.Defn (Defn (..))
import Unison.Util.Defns (Defns (..), DefnsF, DefnsF2)
import Unison.Util.List qualified as List
import Unison.Util.Monoid (intercalateMap)
import Unison.Util.Monoid qualified as Monoid
import Unison.Util.Pretty qualified as P
import Unison.Util.Range (Range (..))
import Unison.Util.Relation qualified as R
import Unison.Var (Var)
import Unison.Var qualified as Var
import Unison.WatchKind qualified as WK
import Witch (unsafeFrom)
import Prelude hiding (unzip)

reportBugURL :: Pretty
reportBugURL = "https://github.com/unisonweb/unison/issues/new"

type Pretty = P.Pretty P.ColorText

shortenDirectory :: FilePath -> IO FilePath
shortenDirectory dir = do
  home <- getHomeDirectory
  pure $ case stripPrefix home dir of
    Just d -> "~" <> d
    Nothing -> dir

renderFileName :: FilePath -> IO Pretty
renderFileName dir = P.group . P.blue . fromString <$> shortenDirectory dir

-- | A clickable `path:line:col` reference to a location in a source file, with
-- the path made relative to `dir` (the directory UCM was launched in, which is
-- also the terminal's working directory) so that terminals like VSCode's linkify
-- it and jump straight to the error. Returns `Nothing` when there is no watch
-- directory (e.g. in transcripts, whose output must stay stable regardless of
-- the temp directory) or no location to point at.
clickableSourceLocation :: Maybe FilePath -> Text -> Maybe Range -> Maybe Pretty
clickableSourceLocation dir sourceName mayRange = do
  d <- dir
  Range (Pos line col) _ <- mayRange
  let relPath = makeRelative d (Text.unpack sourceName)
  pure . P.hiBlack . fromString $
    relPath <> ":" <> show line <> ":" <> show col

-- | Prepend a clickable `path:line:col` header (see `clickableSourceLocation`)
-- to a rendered error or warning, leaving it untouched when no location is
-- available.
withSourceLocation :: Maybe FilePath -> Text -> Maybe Range -> Pretty -> Pretty
withSourceLocation dir sourceName mayRange body =
  case clickableSourceLocation dir sourceName mayRange of
    Nothing -> body
    Just loc -> P.lines [loc, "", body]

notifyNumbered :: NumberedOutput -> (Pretty, NumberedArgs)
notifyNumbered = \case
  ShowDiffNamespace oldPrefix newPrefix ppe diffOutput ->
    showDiffNamespace ShowNumbers ppe (either BranchAtSCH BranchAtProjectPath oldPrefix) (either BranchAtSCH BranchAtProjectPath newPrefix) diffOutput
  ShowDiffAfterDeleteBranch bAbs ppe diff ->
    first
      ( \p ->
          P.lines
            [ p,
              "",
              undoTip
            ]
      )
      (showDiffNamespace ShowNumbers ppe (absPathToBranchId bAbs) (absPathToBranchId bAbs) diff)
  ShowDiffAfterModifyBranch b' _ _ (OBD.isEmpty -> True) ->
    (P.wrap $ "Nothing changed in" <> prettyPath b' <> ".", mempty)
  ShowDiffAfterModifyBranch b' bAbs ppe diff ->
    first
      ( \p ->
          P.lines
            [ P.wrap $ "Here's what changed in" <> prettyPath b' <> ":",
              "",
              p,
              "",
              undoTip
            ]
      )
      (showDiffNamespace ShowNumbers ppe (absPathToBranchId bAbs) (absPathToBranchId bAbs) diff)
  ShowDiffAfterUndo ppe diffOutput ->
    first
      (\p -> P.lines ["Here are the changes I undid", "", p])
      (showDiffNamespace ShowNumbers ppe (absPathToBranchId Path.Root) (absPathToBranchId Path.Root) diffOutput)
  ShowDiffAfterRedo ppe diffOutput ->
    first
      (\p -> P.lines ["Here are the changes I redid", "", p])
      (showDiffNamespace ShowNumbers ppe (absPathToBranchId Path.Root) (absPathToBranchId Path.Root) diffOutput)
  ShowDiffAfterPull dest' destAbs ppe diff ->
    if OBD.isEmpty diff
      then ("✅  Looks like " <> prettyPath dest' <> " is up to date.", mempty)
      else
        first
          ( \p ->
              P.lines
                [ P.wrap $ "Here's what's changed in " <> prettyPath dest' <> "after the pull:",
                  "",
                  p,
                  "",
                  undoTip
                ]
          )
          (showDiffNamespace ShowNumbers ppe (absPathToBranchId destAbs) (absPathToBranchId destAbs) diff)
  -- todo: these numbers aren't going to work,
  --  since the content isn't necessarily here.
  -- Should we have a mode with no numbers? :P

  ShowDiffAfterCreateAuthor authorNS authorPath' bAbs ppe diff ->
    first
      ( \p ->
          P.lines
            [ p,
              "",
              tip $
                "Add"
                  <> prettyName (Name.fromSegment NameSegment.licenseSegment)
                  <> "values for"
                  <> prettyName (Name.fromSegment authorNS)
                  <> "under"
                  <> P.group (prettyPath authorPath' <> ".")
            ]
      )
      (showDiffNamespace ShowNumbers ppe (absPathToBranchId bAbs) (absPathToBranchId bAbs) diff)
  TestResults stats ppe _showSuccess _showFailures oksUnsorted failsUnsorted ->
    let oks = Name.sortByText (HQ.toText . fst) [(name r, msgs) | (r, msgs) <- Map.toList oksUnsorted]
        fails = Name.sortByText (HQ.toText . fst) [(name r, msgs) | (r, msgs) <- Map.toList failsUnsorted]
        name r = PPE.termName ppe (Referent.fromTermReferenceId r)
     in ( case stats of
            CachedTests 0 _ -> P.callout "😶" $ "No tests to run."
            CachedTests n n' | n == n' -> P.lines [cache, "", displayTestResults True oks fails]
            CachedTests _n m ->
              if m == 0
                then "✅  "
                else
                  P.indentN 2 $
                    P.lines ["", cache, "", displayTestResults False oks fails, "", "✅  "]
            NewlyComputed ->
              P.lines
                [ "  " <> P.bold "New test results:",
                  "",
                  displayTestResults True oks fails
                ],
          fmap (SA.HashQualified . fst) $ oks <> fails
        )
    where
      cache = P.bold "Cached test results " <> "(`help testcache` to learn more)"
  Output'Todo todoOutput -> runNumbered (handleTodoOutput todoOutput)
  CantDeleteNamespace ppeDecl endangerments ->
    ( P.warnCallout $
        P.lines
          [ P.wrap "I didn't delete the namespace because the following definitions are still in use.",
            "",
            endangeredDependentsTable ppeDecl endangerments,
            "",
            P.wrap ("If you want to proceed anyways and leave those definitions without names, use " <> IP.patternName IP.deleteNamespaceForce)
          ],
      numberedArgsForEndangerments ppeDecl endangerments
    )
  History _cap schLength history tail ->
    let (tailMsg, tailHashes) = handleTail (length history + 1)
        msg :: Pretty
        msg =
          P.lines
            [ note $ "The most recent namespace hash is immediately below this message.",
              "",
              P.sep "\n\n" [displayCausal i (toSCH h) mayComment diff | (i, (h, mayComment, diff)) <- zip [1 ..] reversedHistory],
              "",
              tailMsg
            ]
        branchHashes :: [CausalHash]
        branchHashes = (view _1 <$> reversedHistory) <> tailHashes
     in (msg, SA.Namespace <$> branchHashes)
    where
      toSCH :: CausalHash -> ShortCausalHash
      toSCH h = SCH.fromHash schLength h
      reversedHistory = reverse history
      showNum :: Int -> Pretty
      showNum n = P.shown n <> ". "
      displayComment :: Bool -> Maybe (LatestHistoryComment () () () ()) -> [Pretty]
      displayComment prefixSpacer mayComment = case mayComment of
        Nothing -> []
        Just (HistoryCommentRevision {comment = HistoryComment {author}, subject, content}) ->
          Monoid.whenM prefixSpacer [""]
            <> [(P.text "⊙ " <> P.bold (P.text author))]
            <> [ P.indent (P.blue "  ┃ ") (P.text subject)
               ]
            <> Monoid.whenM
              (not (Text.null content))
              [ (P.blue "  ┃ "),
                P.indent (P.blue "  ┃ ") (P.text content)
              ]
            <> [ ""
               ]
      handleTail :: Int -> (Pretty, [CausalHash])
      handleTail n = case tail of
        (mayComment, E.EndOfLog h) ->
          ( P.lines $
              displayComment True mayComment
                <> [ "□ " <> showNum n <> prettySCH (toSCH h) <> " (start of history)"
                   ],
            [h]
          )
        (mayComment, E.MergeTail h hs) ->
          ( P.lines $
              displayComment True mayComment
                <> [ P.wrap $ "This segment of history starts with a merge." <> ex,
                     "",
                     "⊙ " <> showNum n <> prettySCH (toSCH h)
                   ]
                <> [ "⑃",
                     P.lines (hs & imap \i h -> showNum (n + 1 + i) <> prettySCH (toSCH h))
                   ],
            h : hs
          )
        (mayComment, E.PageEnd h _n) ->
          ( P.lines $
              displayComment True mayComment
                <> [ P.wrap $ "There's more history before the versions shown here." <> ex,
                     "",
                     dots,
                     "",
                     "⊙ " <> showNum n <> prettySCH (toSCH h)
                   ],
            [h]
          )
      dots = "⠇"
      displayCausal i sch mayComment diff =
        P.lines $
          displayComment False mayComment
            <> [ "⊙ " <> showNum i <> prettySCH sch,
                 ""
               ]
            <> [ P.indentN 2 $ prettyDiff diff
               ]
      ex =
        "Use"
          <> IP.makeExample IP.history ["#som3n4m3space"]
          <> "to view history starting from a given namespace hash."
  DeletedDespiteDependents ppeDecl endangerments ->
    ( P.warnCallout $
        P.lines
          [ P.wrap "Of the things I deleted, the following are still used in the following definitions. They now contain un-named references.",
            "",
            endangeredDependentsTable ppeDecl endangerments
          ],
      numberedArgsForEndangerments ppeDecl endangerments
    )
  ListProjects projects ->
    ( P.numberedList (map (prettyProjectName . view #name) projects),
      map (SA.Project . view #name) projects
    )
  ListBranches projectName branches ->
    ( P.columnNHeader
        ["", "Branch", "Remote branch"]
        ( do
            (i, (branchName, remoteBranches0)) <- zip [(1 :: Int) ..] branches
            case uncons remoteBranches0 of
              Nothing -> pure [P.hiBlack (P.shown i <> "."), prettyProjectBranchName branchName, ""]
              Just (firstRemoteBranch, remoteBranches) ->
                [ P.hiBlack (P.shown i <> "."),
                  prettyProjectBranchName branchName,
                  prettyRemoteBranchInfo firstRemoteBranch
                ]
                  : map (\branch -> ["", "", prettyRemoteBranchInfo branch]) remoteBranches
        ),
      map
        (SA.ProjectBranch . ProjectAndBranch (pure projectName) . fst)
        branches
    )
  AmbiguousSwitch project (ProjectAndBranch currentProject branch) ->
    ( P.wrap
        ( "I'm not sure if you wanted to switch to the branch"
            <> prettyProjectAndBranchName (ProjectAndBranch currentProject branch)
            <> "or the project"
            <> P.group (prettyProjectName project <> ".")
            <> "Could you be more specific?"
        )
        <> P.newline
        <> P.newline
        <> P.numberedList
          [ prettySlashProjectBranchName branch <> " (the branch " <> prettyProjectBranchName branch <> " in the current project)",
            prettyProjectNameSlash project <> " (the project " <> prettyProjectName project <> ", with the branch left unspecified)"
          ]
        <> P.newline
        <> P.newline
        <> tip
          ( "use "
              <> switch ["1"]
              <> " or "
              <> switch ["2"]
              <> " to pick one of these."
          ),
      [ SA.ProjectBranch $ ProjectAndBranch Nothing branch,
        SA.ProjectBranch . ProjectAndBranch (pure project) $
          defaultBranchName
      ]
    )
    where
      switch = IP.makeExample IP.projectSwitch
  AmbiguousReset sourceOfAmbiguity (ProjectAndBranch _pn0 _bn0, path) (ProjectAndBranch currentProject branch) ->
    ( P.wrap
        ( openingLine
            <> prettyProjectAndBranchName (ProjectAndBranch currentProject branch)
            <> orTheNamespace
            <> relPath0
            <> "in the current branch."
            <> "Could you be more specific?"
        )
        <> P.newline
        <> P.newline
        <> P.numberedList
          [ prettySlashProjectBranchName branch <> " (the branch " <> prettyProjectBranchName branch <> " in the current project)",
            relPath0 <> " (the relative path " <> relPath0 <> " in the current branch)"
          ]
        <> P.newline
        <> P.newline
        <> tip
          ( "use "
              <> reset (resetArgs ["1"])
              <> " or "
              <> reset (resetArgs ["2"])
              <> " to pick one of these."
          ),
      [ SA.ProjectBranch $ ProjectAndBranch Nothing branch,
        SA.AbsolutePath absPath0
      ]
    )
    where
      openingLine = case sourceOfAmbiguity of
        E.AmbiguousReset'Hash -> "I'm not sure if you wanted to reset to the branch"
        E.AmbiguousReset'Target -> "I'm not sure if you wanted to reset the branch"
      orTheNamespace = case sourceOfAmbiguity of
        E.AmbiguousReset'Hash -> "or to the namespace"
        E.AmbiguousReset'Target -> "or the namespace"
      resetArgs = case sourceOfAmbiguity of
        E.AmbiguousReset'Hash -> \xs -> xs
        E.AmbiguousReset'Target -> \xs -> "<some hash>" : xs
      reset = IP.makeExample IP.reset
      relPath0 = prettyPath path
      absPath0 = Path.Absolute path
  ListNamespaceDependencies _ppe _path Empty -> ("This namespace has no external dependencies.", mempty)
  ListNamespaceDependencies ppe path' externalDependencies ->
    ( P.column2Header (P.hiBlack "External dependency") ("Dependents in " <> prettyProjectPath path') $
        List.intersperse spacer (externalDepsTable externalDependencies),
      numberedArgs
    )
    where
      spacer = ("", "")
      (nameNumbers, numberedArgs) = numberedDependents externalDependencies
      getNameNumber name = fromMaybe (error "ListNamespaceDependencies: name is missing number") (Map.lookup name nameNumbers)
      numberedDependents :: Map LabeledDependency (Set Name) -> (Map Name Int, NumberedArgs)
      numberedDependents deps =
        deps
          & Map.elems
          & List.foldl'
            ( \(nextNum, (nameToNum, args)) names ->
                let unnumberedNames = Set.toList $ Set.difference names (Map.keysSet nameToNum)
                    newNextNum = nextNum + length unnumberedNames
                 in ( newNextNum,
                      ( nameToNum <> (Map.fromList (zip unnumberedNames [nextNum ..])),
                        args <> unnumberedNames
                      )
                    )
            )
            (1, (mempty, mempty))
          & snd
          & over (_2 . mapped) SA.Name
      externalDepsTable :: Map LabeledDependency (Set Name) -> [(P.Pretty P.ColorText, P.Pretty P.ColorText)]
      externalDepsTable = ifoldMap $ \ld dependents ->
        [(prettyLD ld, prettyDependents dependents)]
      prettyLD :: LabeledDependency -> P.Pretty P.ColorText
      prettyLD =
        P.syntaxToColor
          . prettyHashQualified
          . LD.fold
            (PPE.typeName ppe)
            (PPE.termName ppe)
      prettyDependents :: Set Name -> P.Pretty P.ColorText
      prettyDependents refs =
        refs
          & Set.toList
          & fmap (\name -> formatNum (getNameNumber name) <> prettyName name)
          & P.lines
  ShowProjectBranchReflog now moreToShow entries -> displayProjectBranchReflogEntries now moreToShow entries
  DeletedDefinitions defns ->
    let typesList = sortAlphabetically (Set.toList defns.types)
        termsList = sortAlphabetically (Set.toList defns.terms)
        deletedTheseTypes =
          P.wrap "I deleted these types:"
            <> P.newline
            <> P.newline
            <> P.indentN 2 (P.numberedList (map prettyName typesList))
        deletedTheseTerms =
          P.wrap "I deleted these terms:"
            <> P.newline
            <> P.newline
            <> P.indentN 2 (P.numberedListFrom (Set.size defns.types) (map prettyName termsList))
     in ( ( case (Set.null defns.types, Set.null defns.terms) of
              (True, _) -> deletedTheseTerms
              (_, True) -> deletedTheseTypes
              _ -> deletedTheseTypes <> P.newline <> P.newline <> deletedTheseTerms
          )
            <> P.newline
            <> P.newline
            <> undoTip,
          map SA.Name (typesList ++ termsList)
        )
  WatchList watchedPaths ->
    ( if null watchedPaths
        then "I'm not watching any paths."
        else
          P.lines
            [ "I'm watching these paths for changes:",
              "",
              P.indentN 2 $ P.numberedList [P.blue (P.string path) | path <- watchedPaths],
              "",
              tip "Use `watch` or `unwatch` to add or remove paths."
            ],
      map SA.FilePath watchedPaths
    )
  WatchRemoved removedPaths failedPaths remainingPaths ->
    ( P.lines $
        ( if null removedPaths
            then []
            else
              [ P.wrap $
                  "I'm no longer watching "
                    <> oxfordOr [P.blue (P.string p) | p <- removedPaths]
                    <> (if null remainingPaths then " (or any other paths)" else "")
                    <> " for changes."
              ]
        )
          <> ( if null failedPaths
                 then []
                 else ["", P.warnCallout $ "I already wasn't watching these paths: " <> oxfordOr [P.blue (P.string p) | p <- failedPaths]]
             )
          <> if null remainingPaths
            then ["", tip "Use `watch <path>` to watch a file or directory."]
            else
              [ "",
                "I'm still watching:",
                "",
                P.indentN 2 $ P.numberedList [P.blue (P.string path) | path <- remainingPaths]
              ],
      map SA.FilePath remainingPaths
    )
  AmbiguousMainFunction what terms ppe ->
    ( P.wrap "I don't know which function you're referring to:"
        <> P.newline
        <> P.newline
        <> P.indentN
          2
          ( P.numberedList
              ( map
                  ( \(name, ty) ->
                      P.syntaxToColor (prettyHashQualified name) <> " : " <> TypePrinter.pretty ppe ty
                  )
                  terms
              )
          )
        <> P.newline
        <> P.newline
        <> tip
          ( "use "
              <> P.backticked (P.text what <> " 1")
              <> " or "
              <> P.backticked (P.text what <> " 2")
              <> " to pick one of these."
          ),
      map (SA.HashQualified . fst) terms
    )
  where
    absPathToBranchId = BranchAtPath
    -- Like oxfordCommas but uses "or" instead of "and", without extra spaces.
    -- Groups each element with its trailing comma to prevent line breaks between them.
    oxfordOr :: [P.Pretty P.ColorText] -> P.Pretty P.ColorText
    oxfordOr = \case
      [] -> ""
      [x] -> x
      [x, y] -> x <> " or " <> y
      xs -> P.spaced (P.group . (<> ",") <$> init xs) <> P.softbreak <> "or " <> last xs

undoTip :: P.Pretty P.ColorText
undoTip =
  tip $
    "You can use"
      <> IP.makeExample' IP.undo
      <> " or use a hash from "
      <> IP.makeExample' IP.branchReflog
      <> "to undo this change."

issueUrl :: Word -> P.Pretty P.ColorText
issueUrl = ("https://github.com/unisonweb/unison/issues/" <>) . P.shown

showIssueUrl :: (Applicative f) => Word -> f (P.Pretty P.ColorText)
showIssueUrl = pure . issueUrl

githubTitleForIssue :: Word -> IO (Either GH.Error Text)
githubTitleForIssue =
  fmap (fmap GH.issueTitle) . GH.github' GH.issueR "unisonweb" "unison" . GH.IssueNumber . fromIntegral

-- | Look up the issue in the unisonweb/unison repo, and include the title in the message.
fetchIssueFromGitHub :: Word -> IO Pretty
fetchIssueFromGitHub i =
  either (const $ issueUrl i) (\title -> P.wrap $ P.text title <> " " <> issueUrl i) <$> githubTitleForIssue i

testsRemainingAfterCurrent :: (Int, Int) -> Int
testsRemainingAfterCurrent (n, total) = total - n

notifyUser ::
  -- | The directory being watched for .u files. If a `FilePath` isn’t provided, it uses a constant string. This is
  --   useful in contexts like transcripts, where we need the output to be consistent, and not vary because of a temp
  --   directory.
  Maybe FilePath ->
  -- | How to present any GitHub issues associated with an error. For example, `showIssueUrl` or `fetchIssueFromGitHub`.
  (Word -> IO (P.Pretty P.ColorText)) ->
  Output ->
  IO Pretty
notifyUser dir issueFn = \case
  SaveTermNameConflict name ->
    pure
      . P.warnCallout
      . P.wrap
      $ "Cannot save the last run result into"
        <> P.backticked (P.text (Name.toText name))
        <> "because that name conflicts with a name in the scratch file."
  NoLastRunResult ->
    pure
      . P.warnCallout
      . P.wrap
      $ "There is no previous evaluation to save."
        <> "Use"
        <> P.backticked "run"
        <> "to evaluate something before attempting"
        <> "to save it."
  Success -> pure $ P.bold "Done."
  NamespaceEmpty p ->
    case p of
      (p0 NEList.:| []) ->
        pure
          . P.warnCallout
          $ "The namespace "
            <> either prettySCH prettyProjectPath p0
            <> " is empty. Was there a typo?"
      ps ->
        pure
          . P.warnCallout
          $ "The namespaces "
            <> P.commas (either prettySCH prettyProjectPath <$> ps)
            <> " are empty. Was there a typo?"
  LoadedDefinitionsToSourceFile fp 0 ->
    pure . P.callout "☝️" . P.wrap $ "Nothing to add: " <> fromString fp <> " already has every definition you asked for."
  LoadedDefinitionsToSourceFile fp numDefinitions ->
    pure $
      P.callout "☝️" $
        P.lines
          [ P.wrap $ "I added " <> P.shown @Int numDefinitions <> " definitions to the top of " <> fromString fp,
            "",
            P.wrap $
              "You can edit them there, then run"
                <> makeExample' IP.update
                <> "to replace the definitions currently in this namespace."
          ]
  DisplayDefinitions code -> pure code
  SourceFileRenderingFailure failure -> pure (P.warnCallout (P.wrap (P.text (SourceFilePrinter.describeError failure))))
  OutputRewrittenFile dest backup vs -> displayOutputRewrittenFile dest backup vs
  DisplayRendered outputLoc pp ->
    displayRendered outputLoc pp
  TestIncrementalOutputStart ppe (n, total) r -> do
    putPretty' $
      P.shown (testsRemainingAfterCurrent (n, total))
        <> "/"
        <> P.shown total
        <> " tests left to run, current test: "
        <> P.syntaxToColor (prettyHashQualified (PPE.termName ppe $ Referent.fromTermReferenceId r))
    pure mempty
  TestIncrementalOutputEnd _ppe (_n, _total) _r isOk -> do
    clearCurrentLine
    if isOk
      then putPretty' "  ✅  "
      else putPretty' "  🚫  "
    pure mempty
  NoDocumentation name ->
    pure . P.wrap $ prettyName name <> "has no documentation."
  TermMissingType ref ->
    pure . P.fatalCallout . P.lines $
      [ P.wrap $
          "The type signature for reference "
            <> P.blue (P.text (Reference.toText ref))
            <> " is missing from the codebase! This means something might be wrong "
            <> " with the codebase, or the term was deleted just now "
            <> " by someone else. Trying your command again might fix it."
      ]
  BundleWritten out -> pure . P.okCallout . P.wrap $ "I wrote the executable" <> P.backticked' (P.string out) "."
  BundleFailed why -> pure . P.warnCallout $ P.lines [P.wrap "I couldn't write the executable:", "", P.indentN 2 (P.text why)]
  EvaluationFailure ctx err -> ctx <$> prettyError issueFn err
  SearchTermsNotFound hqs | null hqs -> pure mempty
  SearchTermsNotFound hqs ->
    pure $
      P.warnCallout "The following names were not found in the codebase. Check your spelling."
        <> P.newline
        <> (P.syntaxToColor $ P.indent "  " (P.lines (prettyHashQualified <$> hqs)))
        <> ( if any ((".u" `Text.isSuffixOf`) . HQ.toText) hqs
               then
                 P.newline
                   <> P.newline
                   <> P.wrap
                     "It looks like you meant a file. These commands take the names of definitions in the codebase; to see a file, read it, or `load` it to typecheck it."
               else mempty
           )
  SearchTermsNotFoundDetailed wasTerm hqMisses otherHits ->
    pure (missMsg <> hitMsg)
    where
      typeOrTermMsg =
        if wasTerm
          then "I was expecting the following names to be terms, though I found types instead."
          else "I was expecting the following names to be types, though I found terms instead."
      missMsg = case null hqMisses of
        True -> mempty
        False ->
          P.warnCallout "The following names were not found in the codebase. Check your spelling."
            <> P.newline
            <> P.syntaxToColor (P.indent "  " (P.lines (prettyHashQualified <$> hqMisses)))
      hitMsg = case null otherHits of
        True -> mempty
        False ->
          P.warnCallout typeOrTermMsg
            <> P.newline
            <> P.syntaxToColor (P.indent "  " (P.lines (prettyHashQualified <$> otherHits)))
  TermAndOrTypeNameNotFound which name ->
    pure $
      P.warnCallout $
        P.wrap $
          "I couldn't find any"
            <> case which of
              Nothing -> "terms or types"
              Just (TermDefn ()) -> "terms"
              Just (TypeDefn ()) -> "types"
            <> "that match the name"
            <> P.group (P.syntaxToColor (prettyHashQualified' name) <> ".")
  MarkedGiven name ->
    pure . P.wrap $ "Marked" <> P.syntaxToColor (prettyHashQualified' name) <> "as a given."
  AlreadyMarkedGiven name ->
    pure . P.wrap $ P.syntaxToColor (prettyHashQualified' name) <> "is already marked as a given."
  UnmarkedGiven name ->
    pure . P.wrap $ "Unmarked" <> P.syntaxToColor (prettyHashQualified' name) <> "as a given."
  NotMarkedGiven name ->
    pure . P.wrap $ P.syntaxToColor (prettyHashQualified' name) <> "is not marked as a given."
  ListGivens hashLength entries ->
    pure $
      if null entries
        then P.wrap "No definitions in the current namespace are marked as givens."
        else
          P.lines
            [ P.wrap "Definitions marked as givens (excluding libraries):",
              P.indentN 2 (P.lines [P.syntaxToColor (prettyNamedReferent hashLength name ref) | (name, ref) <- entries])
            ]
  GivenConstructorUnsupported name ->
    pure . P.warnCallout . P.wrap $ P.syntaxToColor (prettyHashQualified' name) <> "is a constructor. Create a term using the constructor, then mark that term as a given."
  TermNotFound _ ->
    pure . P.warnCallout $ "I don't know about that term."
  TypeNotFound _ ->
    pure . P.warnCallout $ "I don't know about that type."
  MoveNothingFound p ->
    pure . P.warnCallout $ "There is no term, type, or namespace at " <> prettyPath p <> "."
  MoveToResult movedItems ->
    pure . P.lines $
      [ "Moved:",
        "",
        P.indentN 2 $ prettyMovedItems movedItems
      ]
  RenameResult src dest ->
    pure . P.lines $
      [ "Renamed:",
        "",
        P.indentN 2 $ prettyPath src <> " -> " <> prettyPath dest
      ]
  MoveToConflicts movedItems conflicts dest ->
    pure . P.lines $
      ( if null movedItems
          then []
          else
            [ "Moved:",
              "",
              P.indentN 2 $ prettyMovedItems movedItems,
              ""
            ]
      )
        <> [ P.warnCallout . P.lines $
               ( [ P.wrap $ "I couldn't move some of the items, because they have the same final segment as some of the others, meaning that they would have duplicate names at the destination:",
                   ""
                 ]
                   <> prettyNumberedConflictGroups conflicts
                   <> [ "",
                        P.wrap $ "You can rename them and then use `moveTo` again, for example:",
                        ""
                      ]
                   <> prettyConflictExample conflicts dest
               )
           ]
  TermAlreadyExists path _ ->
    pure . P.warnCallout $
      P.wrap $
        "A term named"
          <> prettyName (Name.makeRelative (Path.nameFromSplit path))
          <> "already exists."
  TypeAlreadyExists _ _ ->
    pure . P.warnCallout $ "A type by that name already exists."
  BranchEmpty b ->
    pure . P.warnCallout . P.wrap $
      P.group (prettyWhichBranchEmpty b) <> "is an empty namespace."
  NothingToUndo ->
    pure . P.warnCallout . P.wrap $
      "Nothing more to undo. Use"
        <> IP.makeExample' IP.branchReflog
        <> "or"
        <> IP.makeExample' IP.history
        <> "to find an earlier state, and"
        <> IP.makeExample' IP.reset
        <> "to go back to it."
  NothingToRedo -> pure . P.warnCallout $ "Nothing more to redo."
  NoMainFunction main ppe ts ->
    pure . P.callout "😶" $
      P.lines
        [ P.wrap $
            "I looked for a function"
              <> P.backticked (P.text $ HQ.toText main)
              <> "in the most recently typechecked file and codebase but couldn't find one. It has to have the type:",
          "",
          P.indentN 2 $ P.lines [P.text (HQ.toText main) <> " : " <> TypePrinter.pretty ppe t | t <- ts]
        ]
  BadMainFunction what terms ppe ts ->
    let f (main, ty) =
          P.lines
            [ P.string "I found this function:",
              "",
              P.indentN 2 $ P.text (HQ.toText main) <> " : " <> TypePrinter.pretty ppe ty,
              "",
              P.wrap $ P.string "but in order for me to" <> P.backticked (P.text what) <> "it needs to be a subtype of:",
              "",
              P.indentN 2 $ P.lines [P.text (HQ.toText main) <> " : " <> TypePrinter.pretty ppe t | t <- ts]
            ]
     in pure . P.callout "😶" $
          intercalateMap "\n\n" f terms
  NoUnisonFile -> do
    fileName <- maybe (pure . P.group $ P.blue "〈redacted〉") (renderFileName <=< canonicalizePath) dir
    pure . P.callout "😶" $
      P.lines
        [ P.wrap "There's nothing for me to add right now.",
          "",
          P.column2 [(P.bold "Hint:", msg fileName)]
        ]
    where
      msg dir =
        P.wrap $
          "I'm currently watching for definitions in .u files under the"
            <> dir
            <> "directory. Make sure you've updated something there before using the"
            <> makeExample' IP.update
            <> "command, or use"
            <> makeExample' IP.load
            <> "to load a file explicitly."
  InvalidSourceName name ->
    pure . P.callout "😶" $
      P.wrap $
        "The file "
          <> P.blue (P.shown name)
          <> " does not exist or is not a valid source file."
  InvalidStructuredFindReplace _sym ->
    pure . P.callout "😶" $ IP.helpFor IP.sfindReplace
  InvalidStructuredFind _sym ->
    pure . P.callout "😶" $ IP.helpFor IP.sfind
  EditDestinationNotUnisonFile path ->
    pure . P.fatalCallout . P.wrap $
      "I won't write definitions to"
        <> P.backticked' (P.string path) ","
        <> "because it already exists and its name doesn't end in `.u`. Pick a `.u` file, or a file that doesn't exist yet."
  InvalidRewriteSpec reason ->
    pure . P.fatalCallout $ P.wrap (P.text reason)
  SourceLoadFailed name ->
    pure . P.callout "😶" $
      P.wrap $
        "The file "
          <> P.blue (P.shown name)
          <> " could not be loaded."
  BadNamespace msg path ->
    pure . P.warnCallout $ "Invalid namespace " <> P.blue (P.string path) <> ", " <> P.string msg
  BranchNotFound b ->
    pure . P.warnCallout $ "The namespace " <> prettyPath b <> " doesn't exist."
  EmptyLooseCodePush b ->
    pure . P.warnCallout $ "The namespace " <> prettyPath b <> " is empty. There is nothing to push."
  EmptyProjectBranchPush projectAndBranch ->
    pure . P.warnCallout . P.wrap $
      prettyProjectAndBranchName projectAndBranch <> "is empty. There is nothing to push."
  CreatedNewBranch path ->
    pure $
      "☝️  The namespace " <> prettyPath path <> " is empty."
  -- RenameOutput rootPath oldName newName r -> do
  --   nameChange "rename" "renamed" oldName newName r
  -- AliasOutput rootPath existingName newName r -> do
  --   nameChange "alias" "aliased" existingName newName r
  DeletedEverything ->
    pure . P.wrap . P.lines $
      [ "Okay, I deleted everything except the history.",
        "Use "
          <> IP.makeExample' IP.undo
          <> " to undo, or "
          <> IP.makeExample' IP.mergeBuiltins
          <> " to restore the absolute "
          <> "basics to the current path."
      ]
  DeleteEverythingConfirmation ->
    pure . P.warnCallout . P.lines $
      [ "Are you sure you want to clear away everything?",
        P.wrap
          ( "You could use "
              <> IP.makeExample' IP.projectCreate
              <> " to switch to a new project instead,"
              <> " or delete the current branch with "
              <> IP.makeExample' IP.deleteBranch
          )
      ]
  DeleteBranchConfirmation _uniqueDeletions -> error "todo"
  -- let
  --   pretty (branchName, (ppe, results)) =
  --     header $ listOfDefinitions' ppe False results
  --     where
  --     header = plural uniqueDeletions id ((P.text branchName <> ":") `P.hang`)
  --
  -- in putPrettyLn . P.warnCallout
  --   $ P.wrap ("The"
  --   <> plural uniqueDeletions "namespace contains" "namespaces contain"
  --   <> "definitions that don't exist in any other branches:")
  --   <> P.border 2 (mconcat (fmap pretty uniqueDeletions))
  --   <> P.newline
  --   <> P.wrap "Please repeat the same command to confirm the deletion."
  MoveRootBranchConfirmation ->
    pure . P.warnCallout . P.lines $
      [ "Moves which affect the root branch cannot be undone, are you sure?",
        "Re-run the same command to proceed."
      ]
  MovedOverExistingBranch dest' ->
    pure . P.warnCallout . P.lines $
      [ P.wrap $ "A branch existed at the destination:" <> prettyPath dest' <> "so I over-wrote it.",
        "",
        undoTip
      ]
  ListOfDefinitions fscope ppe detailed results ->
    listOfDefinitions fscope ppe detailed results
  GlobalFindBranchResults projBranchName ppe detailed results -> do
    output <- listOfDefinitions Input.FindGlobal ppe detailed results
    pure $
      P.lines
        [ P.wrap $ "Found results in " <> P.text (into @Text projBranchName),
          "",
          output
        ]
  ListNames namesQuery len types terms ->
    listOfNames namesQuery len types terms
  GlobalListNames namesQuery projectBranchName len types terms -> do
    output <- listOfNames namesQuery len types terms
    pure $
      P.lines
        [ P.wrap $ "Found results in " <> P.text (into @Text projectBranchName),
          "",
          output
        ]
  ListShallow buildPPE entries -> do
    let needPPE =
          entries
            & any \case
              ShallowTermEntry {} -> True
              _ -> False
    ppe <-
      if needPPE
        then buildPPE
        else pure PPE.empty
    -- todo: make a version of prettyNumberedResult to support 3-columns
    pure $
      if null entries
        then P.lit "nothing to show"
        else numberedEntries ppe entries
    where
      numberedEntries :: (Var v) => PPE.PrettyPrintEnv -> [ShallowListEntry v a] -> Pretty
      numberedEntries ppe entries =
        (P.column3 . fmap f) ([(1 :: Integer) ..] `zip` fmap (formatEntry ppe) entries)
        where
          f (i, (p1, p2)) = (P.hiBlack . fromString $ show i <> ".", p1, p2)
      formatEntry :: (Var v) => PPE.PrettyPrintEnv -> ShallowListEntry v a -> (Pretty, Pretty)
      formatEntry ppe = \case
        ShallowTermEntry termEntry ->
          ( P.syntaxToColor . prettyHashQualified' . Backend.termEntryHQName $ termEntry,
            P.lit "(" <> maybe "type missing" (TypePrinter.pretty ppe) (Backend.termEntryType termEntry) <> P.lit ")"
          )
        ShallowTypeEntry typeEntry ->
          ( P.syntaxToColor . prettyHashQualified' . Backend.typeEntryHQName $ typeEntry,
            isBuiltin (typeEntryReference typeEntry)
          )
        ShallowBranchEntry ns _ (NamespaceStats {numContainedTerms, numContainedTypes}) ->
          ( (P.syntaxToColor . prettyName . Name.fromSegment) ns <> ".",
            case catMaybes [formatCount "term" numContainedTerms, formatCount "type" numContainedTypes] of
              [] -> ""
              counts -> P.hiBlack $ "(" <> intercalateMap ", " id counts <> ")"
          )
        ShallowPatchEntry ns ->
          ( (P.syntaxToColor . prettyName . Name.fromSegment) ns,
            P.lit "(patch)"
          )
      formatCount :: Pretty -> Int -> Maybe Pretty
      formatCount _thing 0 = Nothing
      formatCount thing 1 = Just $ "1 " <> thing
      formatCount thing n = Just $ P.shown n <> " " <> thing <> "s"
      isBuiltin = \case
        Reference.Builtin {} -> P.lit "(builtin type)"
        Reference.DerivedId {} -> P.lit "(type)"
  SlurpOutput input ppe s ->
    let isPast = case input of
          Input.Update2I {} -> True
          Input.SaveExecuteResultI {} -> True
          _ -> False
     in pure $ SlurpResult.pretty isPast ppe s
  FindNoLocalMatches ->
    pure . P.callout "☝️" $ P.wrap "I couldn't find matches in this namespace, searching in 'lib'..."
  NoExactTypeMatches ->
    pure . P.callout "☝️" $ P.wrap "I couldn't find exact type matches, resorting to fuzzy matching..."
  TypeParseError src e ->
    pure . P.fatalCallout $
      P.lines
        [ P.wrap "I couldn't parse the type you supplied:",
          "",
          prettyParseError src e
        ]
  ParseResolutionFailures src es ->
    pure $
      prettyResolutionFailures src es
  TypeHasFreeVars typ ->
    pure . P.warnCallout $
      P.lines
        [ P.wrap "The type uses these names, but I'm not sure what they are:",
          P.sep ", " (map (P.text . Var.name) . toList $ ABT.freeVars typ)
        ]
  ParseErrors srcName src es ->
    let s = Text.unpack src
        firstRange = listToMaybe . concatMap snd . renderParseErrors s
        render e = withSourceLocation dir srcName (firstRange e) (prettyParseError s e)
     in pure . P.sep "\n\n" $ render <$> es
  TypeErrors srcName _curPath src ppenv notes -> do
    let s = Text.unpack src
        showNote note =
          withSourceLocation
            dir
            srcName
            (rangeForErrorNote note)
            (printNoteWithSource ppenv s (Result.TypeError note))
    pure $ intercalateMap "\n\n" showNote notes
  TypeWarns srcName _curPath src ppenv warns ->
    pure $
      withSourceLocation
        dir
        srcName
        (listToMaybe warns >>= rangeForWarn)
        (renderTypeWarnings ppenv (Text.unpack src) warns)
  CompilerBugs src env bugs -> pure $ intercalateMap "\n\n" bug bugs
    where
      bug = renderCompilerBug env (Text.unpack src)
  Evaluated fileContents ppe bindings watches ->
    if null watches
      then pure "\n"
      else -- todo: hashqualify binding names if necessary to distinguish them from
      --       defs in the codebase.  In some cases it's fine for bindings to
      --       shadow codebase names, but you don't want it to capture them in
      --       the decompiled output.
        let prettyBindings =
              P.bracket . P.lines $
                P.wrap "The watch expression(s) reference these definitions:"
                  : ""
                  : [ P.syntaxToColor $ TermPrinter.prettyBinding ppe (HQ.unsafeFromVar v) b
                    | (v, b) <- bindings
                    ]
            prettyWatches =
              P.sep
                "\n\n"
                [ watchPrinter fileContents ppe ann kind evald isCacheHit
                | (ann, kind, evald, isCacheHit) <-
                    sortOn (\(a, _, _, _) -> a) . toList $ watches
                ]
         in -- todo: use P.nonempty
            pure $
              if null bindings
                then prettyWatches
                else prettyBindings <> "\n" <> prettyWatches
  RunResult ppe term -> pure (TermPrinter.pretty ppe term)
  DisplayConflicts termNamespace typeNamespace ->
    pure $
      P.sepNonEmpty
        "\n\n"
        [ showConflicts "terms" terms,
          showConflicts "types" types
        ]
    where
      terms = R.dom termNamespace
      types = R.dom typeNamespace
      showConflicts :: (Foldable f) => Pretty -> f Name -> Pretty
      showConflicts thingsName things =
        if (null things)
          then mempty
          else
            P.lines
              [ "These " <> thingsName <> " have conflicts: ",
                "",
                P.lines [("  " <> prettyName x) | x <- toList things]
              ]
  LoadingFile sourceName -> do
    fileName <- renderFileName $ Text.unpack sourceName
    pure $ P.wrap $ "Loading changes detected in " <> P.group (fileName <> ".")
  TypeErrorsInPulledIn firstLine lastLine names ->
    pure . P.callout "☝️" . P.wrap $
      "Lines "
        <> P.shown firstLine
        <> " to "
        <> P.shown lastLine
        <> " are not in your file: they are "
        <> P.group (P.commas (P.syntaxToColor . prettyName <$> names) <> ",")
        <> "pulled in from the codebase because they use what the file redefines. An error there means the new definition"
        <> "doesn't fit the way they use it: add the definition to your file and change it too, or change the file so that it fits."
  PulledInDependents names written ->
    pure . P.wrap $
      (if written then "Added to the file, from the codebase: " else "Also typechecking, from the codebase: ")
        <> P.group (P.commas (P.syntaxToColor . prettyName <$> names) <> ".")
        <> " They use what this file redefines, so they are part of the file now, and `update` saves them rebuilt on the new definition."
        <> (if written then " A comment above them in the file says so; change them if the new definition doesn't fit the way they use it." else "")
  Typechecked oldPpe newPpe slurpEntries fileAliases aliases isMergeBranch -> do
    let newTypes0 :: [(Name, TypeDefinitionOrBuiltin Symbol Ann)]
        updatedTypes0 :: [(Name, TypeDefinitionOrBuiltin Symbol Ann, TypeDefinitionOrBuiltin Symbol Ann)]
        deletedTypes0 :: [(Name, TypeDefinitionOrBuiltin Symbol Ann)]
        numUnchangedTypes :: Int
        (newTypes0, updatedTypes0, deletedTypes0, numUnchangedTypes) =
          Map.foldlWithKey'
            ( \acc name -> \case
                SlurpResult.TypeSlurp'Add decl -> over _1 ((name, decl) :) acc
                SlurpResult.TypeSlurp'Update decl -> over _2 ((name, decl.old, decl.new) :) acc
                SlurpResult.TypeSlurp'Delete decl -> over _3 ((name, decl) :) acc
                SlurpResult.TypeSlurp'Unchanged -> over _4 (+ 1) acc
            )
            ([], [], [], 0)
            slurpEntries.types

    let newTypes :: [(Name, TypeDefinitionOrBuiltin Symbol Ann)]
        newTypes = sortAlphabeticallyOn (view _1) newTypes0
        updatedTypes :: [(Name, TypeDefinitionOrBuiltin Symbol Ann, TypeDefinitionOrBuiltin Symbol Ann)]
        updatedTypes = sortAlphabeticallyOn (view _1) updatedTypes0
        deletedTypes :: [(Name, TypeDefinitionOrBuiltin Symbol Ann)]
        deletedTypes = sortAlphabeticallyOn (view _1) deletedTypes0

    let toAliases :: Referent -> [Name]
        toAliases ref =
          maybe [] (sortAlphabetically . NEList.toList . Set.Nonempty.toList) (Map.lookup ref aliases)

    let newTerms0 :: [(Name, Type Symbol Ann, [Name])]
        updatedTerms0 :: [(Name, Type Symbol Ann, [Name], Type Symbol Ann, [Name])]
        deletedTerms0 :: [(Name, Type Symbol Ann, [Name])]
        numUnchangedTerms :: Int
        (newTerms0, updatedTerms0, deletedTerms0, numUnchangedTerms) =
          Map.foldlWithKey'
            ( \acc name -> \case
                SlurpResult.TermSlurp'Add (Typed ref ty) -> over _1 ((name, ty, toAliases (Referent.Ref ref)) :) acc
                SlurpResult.TermSlurp'Update (Updated (Typed oldRef oldTy) (Typed newRef newTy)) ->
                  over _2 ((name, oldTy, toAliases oldRef, newTy, toAliases newRef) :) acc
                SlurpResult.TermSlurp'Delete (Typed ref ty) -> over _3 ((name, ty, toAliases (Referent.Ref ref)) :) acc
                SlurpResult.TermSlurp'Unchanged -> over _4 (+ 1) acc
            )
            ([], [], [], 0)
            slurpEntries.terms

    let newTerms :: [(Name, Type Symbol Ann, [Name])]
        newTerms = sortAlphabeticallyOn (view _1) newTerms0
        updatedTerms :: [(Name, Type Symbol Ann, [Name], Type Symbol Ann, [Name])]
        updatedTerms = sortAlphabeticallyOn (view _1) updatedTerms0
        deletedTerms :: [(Name, Type Symbol Ann, [Name])]
        deletedTerms = sortAlphabeticallyOn (view _1) deletedTerms0

    let newAliases :: [(Name, TypeAlias.TypeAlias Symbol Ann)]
        newAliases =
          fileAliases
            & Map.toList
            & map (\(v, ta) -> (Name.unsafeParseVar v, ta))
            & sortAlphabeticallyOn (view _1)

    let existAdds = not (List.null newTypes && List.null newTerms && List.null newAliases)
        existUpdates = not (List.null updatedTypes && List.null updatedTerms)
        existDeletes = not (List.null deletedTypes && List.null deletedTerms)
        existChanges = existAdds || existUpdates || existDeletes

    let renderType :: Name -> TypeDefinitionOrBuiltin Symbol Ann -> Pretty
        renderType name decl =
          P.syntaxToColor
            (TypeDefinition.prettyHeader DeclPrinter.RenderUniqueTypeGuids'No (HQ.fromName name) decl)

    let renderTerm :: PPE.PrettyPrintEnv -> (Pretty -> Pretty) -> Name -> Type Symbol Ann -> (Pretty, Pretty)
        renderTerm ppe colored name ty =
          (colored (prettyNameParens name), ": " <> P.indentNAfterNewline 2 (TypePrinter.pretty ppe ty))

    let pped :: PPED.PrettyPrintEnvDecl
        pped = PPED.PrettyPrintEnvDecl newPpe newPpe
    let renderAlias :: Name -> TypeAlias.TypeAlias Symbol Ann -> Pretty
        renderAlias name ta =
          P.syntaxToColor
            (DeclPrinter.prettyTypeAlias pped (HQ.fromName name) ta)

    let renderedNewAliases :: Pretty
        renderedNewAliases =
          P.lines (map (\(name, ta) -> P.green ("+ " <> renderAlias name ta)) newAliases)

    let renderedNewTypes :: Pretty
        renderedNewTypes =
          P.lines (map (\(name, decl) -> P.green ("+ " <> renderType name decl)) newTypes)

    let renderedUpdatedTypes :: Pretty
        renderedUpdatedTypes =
          P.lines (map (\(name, _oldDecl, newDecl) -> P.yellow ("~ " <> renderType name newDecl)) updatedTypes)

    let renderedDeletedTypes :: Pretty
        renderedDeletedTypes =
          P.lines (map (\(name, decl) -> P.red ("- " <> renderType name decl)) deletedTypes)

    let mentionAliases old = \case
          [] -> mempty
          aliases ->
            P.indentN 4 $
              P.wrap $
                P.hiBlack (if old then "(was also named" else "(also named")
                  <> P.oxfordCommasWith (P.hiBlack ")") (map prettyNameParens aliases)

    let renderedNewTerms :: Pretty
        renderedNewTerms =
          newTerms
            & map (\(name, ty, _aliases) -> renderTerm newPpe (P.green . ("+ " <>)) name ty)
            & P.align
            & map P.group
            & zipWith
              ( \(_name, _ty, aliases) doc ->
                  P.linesNonEmpty
                    [ doc,
                      mentionAliases False aliases
                    ]
              )
              newTerms
            & P.lines

    let renderedUpdatedTerms :: Pretty
        renderedUpdatedTerms =
          updatedTerms
            & map (\(name, _oldTy, _oldAliases, newTy, _newAliases) -> renderTerm newPpe (P.yellow . ("~ " <>)) name newTy)
            & P.align
            & map P.group
            & zipWith
              ( \(_name, _oldTy, oldAliases, _newTy, newAliases) doc ->
                  P.linesNonEmpty
                    [ doc,
                      mentionAliases True oldAliases,
                      mentionAliases False newAliases
                    ]
              )
              updatedTerms
            & P.lines

    let renderedDeletedTerms :: Pretty
        renderedDeletedTerms =
          deletedTerms
            & map (\(name, ty, _aliases) -> renderTerm oldPpe (P.red . ("- " <>)) name ty)
            & P.align
            & map P.group
            & zipWith
              ( \(_name, _ty, aliases) doc ->
                  P.linesNonEmpty
                    [ doc,
                      mentionAliases True aliases
                    ]
              )
              deletedTerms
            & P.lines

    pure $
      if existChanges
        then
          P.sepNonEmpty
            "\n\n"
            [ P.linesNonEmpty
                [ renderedNewAliases,
                  renderedNewTypes,
                  renderedUpdatedTypes,
                  renderedDeletedTypes
                ],
              P.linesNonEmpty
                [ renderedNewTerms,
                  renderedUpdatedTerms,
                  renderedDeletedTerms
                ],
              P.hiBlack case (numUnchangedTypes, numUnchangedTerms) of
                (0, 0) -> mempty
                (0, _) ->
                  "(and "
                    <> P.num numUnchangedTerms
                    <> " unchanged term"
                    <> if numUnchangedTerms == 1 then ")" else "s)"
                (_, 0) ->
                  "(and "
                    <> P.num numUnchangedTypes
                    <> " unchanged type"
                    <> if numUnchangedTypes == 1 then ")" else "s)"
                _ ->
                  "(and "
                    <> P.num numUnchangedTypes
                    <> " unchanged type"
                    <> (if numUnchangedTypes == 1 then " and " else "s and ")
                    <> P.num numUnchangedTerms
                    <> " unchanged term"
                    <> (if numUnchangedTerms == 1 then ")" else "s)"),
              ( case prettyAddUpdateDeleteLegend existAdds existUpdates existDeletes of
                  Just legend -> legend <> P.newline <> P.newline
                  Nothing -> mempty
              )
                <> ( let addsAndUpdatesInLib =
                           let f name acc
                                 | Name.beginsWithSegment name NameSegment.libSegment = Set.insert name acc
                                 | otherwise = acc
                            in Set.empty
                                 & (\acc -> foldr (\(name, _) -> f name) acc newTypes)
                                 & (\acc -> foldr (\(name, _, _) -> f name) acc updatedTypes)
                                 & (\acc -> foldr (\(name, _, _) -> f name) acc newTerms)
                                 & (\acc -> foldr (\(name, _, _, _, _) -> f name) acc updatedTerms)
                      in if Set.null addsAndUpdatesInLib
                           then runUpdateMessage
                           else P.warnCallout (modifyingLibNotAllowed addsAndUpdatesInLib)
                   )
            ]
        else
          if isMergeBranch
            then runUpdateMessage
            else "No changes found."
    where
      runUpdateMessage =
        P.wrap $
          "Run"
            <> makeExample' IP.update
            <> if isMergeBranch
              then
                "to apply these changes to your codebase and complete the merge, or"
                  <> makeExample' IP.cancelInputPattern
                  <> "to cancel the merge."
              else "to apply these changes to your codebase."
  BustedBuiltins (Set.toList -> new) (Set.toList -> old) ->
    -- todo: this could be prettier!  Have a nice list like `find` gives, but
    -- that requires querying the codebase to determine term types.  Probably
    -- the only built-in types will be primitive types like `Int`, so no need
    -- to look up decl types.
    -- When we add builtin terms, they may depend on new derived types, so
    -- these derived types should be added to the branch too; but not
    -- necessarily ever be automatically deprecated.  (A library curator might
    -- deprecate them; more work needs to go into the idea of sharing deprecations and stuff.
    pure . P.warnCallout . P.lines $
      case (new, old) of
        ([], []) -> error "BustedBuiltins busted, as there were no busted builtins."
        ([], old) ->
          P.wrap ("This codebase includes some builtins that are considered deprecated. Use the " <> makeExample' IP.updateBuiltins <> " command when you're ready to work on eliminating them from your codebase:")
            : ""
            : fmap (P.text . Reference.toText) old
        (new, []) ->
          P.wrap ("This version of Unison provides builtins that are not part of your codebase. Use " <> makeExample' IP.updateBuiltins <> " to add them:")
            : ""
            : fmap (P.text . Reference.toText) new
        (new@(_ : _), old@(_ : _)) ->
          [ P.wrap
              ( "Sorry and/or good news!  This version of Unison supports a different set of builtins than this codebase uses.  You can use "
                  <> makeExample' IP.updateBuiltins
                  <> " to add the ones you're missing and deprecate the ones I'm missing. 😉"
              ),
            "You're missing:" `P.hang` P.lines (fmap (P.text . Reference.toText) new),
            "I'm missing:" `P.hang` P.lines (fmap (P.text . Reference.toText) old)
          ]
  NoConfiguredRemoteMapping pp p -> do
    let (localPathExample, sharePathExample) =
          if Path.isRoot p
            then ("myproject", "myuser.public.myproject")
            else (Path.toText (Path.unabsolute p), "myuser.public." <> Path.toText (Path.unabsolute p))
    pure . P.fatalCallout $
      P.lines
        [ "I don't know where to " <> PushPull.fold "push to." "pull from." pp,
          "Add a `RemoteMapping` configuration to your .unisonConfig file. E.g.",
          "",
          "```",
          "RemoteMapping {",
          P.text ("  " <> localPathExample <> " = \"" <> sharePathExample <> "\""),
          "}",
          "```",
          "",
          "Type `help " <> PushPull.fold "push" "pull" pp <> "` for more information."
        ]

  --  | ConfiguredRemoteMappingParseError PushPull Path' Text String
  ConfiguredRemoteMappingParseError pp p url err ->
    pure . P.fatalCallout . P.lines $
      [ P.wrap $
          "I couldn't understand the RemoteMapping that's set for"
            <> prettyPath p
            <> "in .unisonConfig",
        P.wrap $
          "The value I found was"
            <> (P.backticked . P.blue . P.text) url
            <> "but I encountered the following error when trying to parse it:",
        "",
        P.string err,
        "",
        P.wrap $
          "Type"
            <> P.backticked ("help " <> PushPull.fold "push" "pull" pp)
            <> "for more information."
      ]
  NoBranchWithHash _h ->
    pure . P.callout "😶" $
      P.wrap $
        "I don't know of a namespace with that hash."
  NotImplemented -> pure $ P.wrap "That's not implemented yet. Sorry! 😬"
  BranchAlreadyExists p ->
    pure . P.wrap $
      "The namespace" <> prettyPath p <> "already exists."
  LabeledReferenceNotFound hq ->
    pure . P.callout "\129300" . P.wrap . P.syntaxToColor $
      "Sorry, I couldn't find anything named" <> prettyHashQualified hq <> "."
  LabeledReferenceAmbiguous hashLen hq (LD.partition -> (tps, tms)) ->
    pure . P.callout "\129300" . P.lines $
      [ P.wrap "That name is ambiguous. It could refer to any of the following definitions:",
        "",
        P.indentN 2 (P.lines (map qualifyTerm tms ++ map qualifyType tps))
      ]
    where
      qualifyTerm :: Referent -> Pretty
      qualifyTerm =
        P.syntaxToColor . case hq of
          HQ.NameOnly n -> prettyNamedReferent hashLen n
          HQ.HashQualified n _ -> prettyNamedReferent hashLen n
          HQ.HashOnly _ -> prettyReferent hashLen
      qualifyType :: Reference -> Pretty
      qualifyType =
        P.syntaxToColor . case hq of
          HQ.NameOnly n -> prettyNamedReference hashLen n
          HQ.HashQualified n _ -> prettyNamedReference hashLen n
          HQ.HashOnly _ -> prettyReference hashLen
  DeleteNameAmbiguous hashLen p tms tys ->
    pure . P.callout "\129300" . P.lines $
      [ P.wrap "I wasn't sure which of these you meant to delete:",
        "",
        P.indentN 2 (P.lines (map qualifyTerm (Set.toList tms) ++ map qualifyType (Set.toList tys))),
        "",
        P.wrap "You may:",
        "",
        P.indentN 2 . P.bulleted $
          [ P.wrap "Delete one by an unambiguous name, given above.",
            P.wrap "Delete them all by re-issuing the previous command."
          ]
      ]
    where
      name :: Name
      name = Path.nameFromSplit $ HQ'.toName p
      qualifyTerm :: Referent -> Pretty
      qualifyTerm = P.syntaxToColor . prettyNamedReferent hashLen name
      qualifyType :: Reference -> Pretty
      qualifyType = P.syntaxToColor . prettyNamedReference hashLen name
  TermAmbiguous _ _ tms | Set.null tms -> pure "I couldn't find any term by that name."
  TermAmbiguous ppe _n tms ->
    pure . P.callout "🤔" . P.lines $
      [ P.wrap "I wasn't sure which of these you meant:",
        "",
        P.indentN 2 (P.lines (map (phq . PPE.termNameOrHashOnly ppe) (Set.toList tms))),
        "",
        tip "Try again, using one of the unambiguous choices above."
      ]
    where
      phq = P.syntaxToColor . prettyHashQualified
  HashAmbiguous h rs ->
    pure . P.callout "\129300" . P.lines $
      [ P.wrap $
          "The hash"
            <> prettyShortHash h
            <> "is ambiguous."
            <> "Did you mean one of these hashes?",
        "",
        P.indentN 2 $ P.lines (P.text . SH.toText . Referent.toShortHash <$> Set.toList rs),
        "",
        P.wrap "Try again with a few more hash characters to disambiguate."
      ]
  BranchHashAmbiguous h rs ->
    pure . P.callout "\129300" . P.lines $
      [ P.wrap $
          "The namespace hash"
            <> prettySCH h
            <> "is ambiguous."
            <> "Did you mean one of these hashes?",
        "",
        P.indentN 2 $ P.lines (prettySCH <$> Set.toList rs),
        "",
        P.wrap "Try again with a few more hash characters to disambiguate."
      ]
  BadName n -> pure . P.wrap $ P.text n <> " is not a kind of name I understand."
  TermNotFound' sh ->
    pure $
      "I could't find a term with hash "
        <> (prettyShortHash sh)
  TypeNotFound' sh ->
    pure $
      "I could't find a type with hash "
        <> (prettyShortHash sh)
  PatchInvolvesExternalDependents _ _ ->
    pure "That patch involves external dependents."
  ShowReflog [] -> pure . P.warnCallout $ "The reflog is empty"
  ShowReflog entries -> do
    now <- getCurrentTime
    pure $
      P.lines
        [ header,
          P.numberedColumnNHeader ["When", "Root Hash", "Action"] $ entries <&> renderEntry3Column now,
          "",
          tip $ "Use " <> IP.makeExample IP.diffNamespace ["1", "7"] <> " to compare namespaces between two points in history."
        ]
    where
      header =
        case entries of
          (_head : (_, prevSCH, _) : _) ->
            P.lines
              [ P.wrap $
                  "Here is a log of the root namespace hashes,"
                    <> "starting with the most recent,"
                    <> "along with the command that got us there."
                    <> "Try:",
                "",
                ( P.indentN 2 . P.wrapColumn2 $
                    [ ( IP.makeExample IP.forkLocal ["2", ".old"],
                        ""
                      ),
                      ( IP.makeExample IP.forkLocal [prettySCH prevSCH, ".old"],
                        "to make an old namespace accessible again,"
                      ),
                      (mempty, mempty),
                      ( IP.makeExample IP.reset [prettySCH prevSCH],
                        "to reset the current namespace and its history to that of the specified"
                          <> "namespace."
                      )
                    ]
                ),
                ""
              ]
          _ -> mempty
      renderEntry3Column :: UTCTime -> (Maybe UTCTime, SCH.ShortCausalHash, Text) -> [Pretty]
      renderEntry3Column now (mayTime, sch, reason) =
        [maybe "" (prettyHumanReadableTime now) mayTime, P.blue (prettySCH sch), P.text $ truncateReason reason]
      truncateReason :: Text -> Text
      truncateReason txt = case Text.splitAt 60 txt of
        (short, "") -> short
        (short, _) -> short <> "..."
  StartOfCurrentPathHistory ->
    pure $
      P.wrap "You're already at the very beginning! 🙂"
  PullAlreadyUpToDate ns dest ->
    pure . P.callout "😶" $
      P.wrap $
        prettyProjectAndBranchName (ProjectAndBranch dest.project.name dest.branch.name)
          <> "was already up-to-date with"
          <> P.group (prettyReadRemoteNamespace ns <> ".")
  PullSuccessful ns dest ->
    pure . P.okCallout $
      P.wrap $
        "Successfully updated"
          <> prettyProjectAndBranchName (ProjectAndBranch dest.project.name dest.branch.name)
          <> "from"
          <> P.group (prettyReadRemoteNamespace ns <> ".")
  MergeOverEmpty dest ->
    pure . P.okCallout $
      P.wrap $
        "Successfully pulled into "
          <> P.group
            ( prettyProjectAndBranchName (ProjectAndBranch dest.project.name dest.branch.name)
                <> ", which was empty."
            )
  MergeAlreadyUpToDate2 aliceAndBob ->
    pure . P.callout "😶" $
      P.wrap $
        prettyProjectAndBranchName aliceAndBob.alice
          <> "was already up-to-date with"
          <> P.group (prettyMergeSource aliceAndBob.bob <> ".")
  MergeConflictedAliases aliceOrBob defn ->
    pure $
      P.wrap "Sorry, I wasn't able to perform the merge:"
        <> P.newline
        <> P.newline
        <> P.wrap
          ( "On the merge ancestor,"
              <> ( let (isTerm, name1, name2) =
                         case defn of
                           TermDefn (n1, n2) -> (True, n1, n2)
                           TypeDefn (n1, n2) -> (False, n1, n2)
                    in prettyName name1
                         <> "and"
                         <> prettyName name2
                         <> "were aliases for the same"
                         <> P.group ((if isTerm then "term" else "type") <> ",")
                 )
              <> "but on"
              <> prettyMergeSourceOrTarget aliceOrBob
              <> "the names have different definitions currently. I'd need just a single new definition to use in their"
              <> "dependents when I merge."
          )
        <> P.newline
        <> P.newline
        <> P.wrap ("Please fix up" <> prettyMergeSourceOrTarget aliceOrBob <> "to resolve this. For example,")
        <> P.newline
        <> P.newline
        <> P.indentN
          2
          ( P.bulleted
              [ P.wrap
                  ( IP.makeExample' IP.update
                      <> "the definitions to be the same again, so that there's nothing for me to decide."
                  ),
                P.wrap
                  ( IP.makeExample' IP.moveAll
                      <> "or"
                      <> IP.makeExample' IP.delete
                      <> "all but one of the definitions; I'll use the remaining name when propagating updates."
                      <> "(You can"
                      <> IP.makeExample' IP.moveAll
                      <> "it back after the merge.)"
                  )
              ]
          )
        <> P.newline
        <> P.newline
        <> P.wrap "and then try merging again."
  MergeConflictInvolvingBuiltin defn ->
    let (isTerm, name) =
          case defn of
            TermDefn n -> (True, n)
            TypeDefn n -> (False, n)
     in pure . P.lines $
          [ P.wrap "Sorry, I wasn't able to perform the merge:",
            "",
            P.wrap
              ( "There's a merge conflict on"
                  <> (if isTerm then "term" else "type")
                  <> P.group (prettyName name <> ",")
                  <> "but it's a builtin on one or both branches. I can't yet handle merge conflicts involving builtins."
              ),
            "",
            P.wrap
              ( "Please eliminate this conflict by updating one branch or the other, making"
                  <> prettyName name
                  <> "the same on both branches, or making neither of them a builtin, and then try the merge again."
              )
          ]
  -- Note [DefnsInLibMessage] If you change this, also change the other similar one
  MergeDefnsInLib aliceOrBob ->
    pure . P.lines $
      [ P.wrap "Sorry, I wasn't able to perform the merge:",
        "",
        P.wrap $
          "On"
            <> P.group (prettyMergeSourceOrTarget aliceOrBob <> ",")
            <> "there's a type or term at the top level of the `lib` namespace, where I only expect to find"
            <> "subnamespaces representing library dependencies.",
        "",
        P.wrap "Please move or remove it and then try merging again."
      ]
  DumpNumberedArgs schLength args ->
    pure . P.numberedList $ fmap (P.text . IP.formatStructuredArgument (pure schLength)) args
  HelpMessage pat -> pure $ IP.showPatternHelp pat
  NoOp -> pure $ P.string "I didn't make any changes."
  DumpBitBooster head map ->
    let go output [] = output
        go output (head : queue) = case Map.lookup head map of
          Nothing -> go (renderLine head [] : output) queue
          Just tails -> go (renderLine head tails : output) (queue ++ tails)
          where
            renderHash = take 10 . Text.unpack . Hash.toBase32HexText . unCausalHash
            renderLine head tail =
              (renderHash head)
                ++ "|"
                ++ intercalateMap " " renderHash tail
                ++ case Map.lookup (Hash.toBase32HexText . unCausalHash $ head) tags of
                  Just t -> "|tag: " ++ t
                  Nothing -> ""
            -- some specific hashes that we want to label in the output
            tags :: Map Text String
            tags =
              Map.fromList . fmap swap $
                [ ("unisonbase 2019/8/6", "54s9qjhaonotuo4sp6ujanq7brngk32f30qt5uj61jb461h9fcca6vv5levnoo498bavne4p65lut6k6a7rekaruruh9fsl19agu8j8"),
                  ("unisonbase 2019/8/5", "focmbmg7ca7ht7opvjaqen58fobu3lijfa9adqp7a1l1rlkactd7okoimpfmd0ftfmlch8gucleh54t3rd1e7f13fgei86hnsr6dt1g"),
                  ("unisonbase 2019/7/31", "jm2ltsg8hh2b3c3re7aru6e71oepkqlc3skr2v7bqm4h1qgl3srucnmjcl1nb8c9ltdv56dpsgpdur1jhpfs6n5h43kig5bs4vs50co"),
                  ("unisonbase 2019/7/25", "an1kuqsa9ca8tqll92m20tvrmdfk0eksplgjbda13evdlngbcn5q72h8u6nb86ojr7cvnemjp70h8cq1n95osgid1koraq3uk377g7g"),
                  ("ucm m1b", "o6qocrqcqht2djicb1gcmm5ct4nr45f8g10m86bidjt8meqablp0070qae2tvutnvk4m9l7o1bkakg49c74gduo9eati20ojf0bendo"),
                  ("ucm m1, m1a", "auheev8io1fns2pdcnpf85edsddj27crpo9ajdujum78dsncvfdcdu5o7qt186bob417dgmbd26m8idod86080bfivng1edminu3hug")
                ]
     in pure $
          P.lines
            [ P.lines (fmap fromString . reverse . nubOrd $ go [] [head]),
              "",
              "Paste that output into http://bit-booster.com/graph.html"
            ]
  ListDependents dependencies dependents -> do
    pure $
      listDependentsOrDependencies
        "Dependents"
        "dependents"
        dependencies
        (map (HQ'.toHQ *** HQ'.toHQ) dependents.types)
        (map (HQ'.toHQ *** HQ'.toHQ) dependents.terms)
  ListDependencies dependents dependencies ->
    pure $
      listDependentsOrDependencies
        "Dependencies"
        "dependencies"
        (let f = Map.fromSet (\_ -> Nothing) in bimap f f dependents)
        dependencies.types
        dependencies.terms
  ListStructuredFind terms ->
    pure $ listFind False Nothing terms
  ListTextFind True terms ->
    pure $ listFind True Nothing terms
  ListTextFind False terms ->
    pure $ listFind False (Just tip) terms
    where
      tip = (IP.makeExample (IP.textfind True) [] <> " will search `lib` as well.")
  DumpUnisonFileHashes hqLength datas effects terms ->
    pure . P.syntaxToColor . P.lines $
      ( effects <&> \(n, r) ->
          "ability "
            <> prettyHashQualified' (HQ'.take hqLength . HQ'.fromNamedReference n $ Reference.DerivedId r)
      )
        <> ( datas <&> \(n, r) ->
               "type "
                 <> prettyHashQualified' (HQ'.take hqLength . HQ'.fromNamedReference n $ Reference.DerivedId r)
           )
        <> ( terms <&> \(n, r) ->
               prettyHashQualified' (HQ'.take hqLength . HQ'.fromNamedReference n $ Reference.DerivedId r)
           )
  GistCreated remoteNamespace ->
    pure $
      P.lines
        [ "Gist created. Pull via:",
          "",
          P.indentN 2 (IP.patternName IP.pull <> " " <> prettyReadRemoteNamespaceWith absurd remoteNamespace)
        ]
  InitiateAuthFlow authURI -> do
    pure $
      P.wrap $
        "Please navigate to " <> prettyURI authURI <> " to authorize UCM with the codebase server."
  UnknownCodeServer codeServerName -> do
    pure $
      P.lines
        [ P.wrap $ "No host configured for code server " <> P.red (P.text codeServerName) <> ".",
          "You can configure code server hosts in your .unisonConfig file."
        ]
  CredentialFailureMsg err -> pure $ case err of
    Auth.ReauthRequired host ->
      P.lines
        [ "Authentication for host " <> P.red (P.shown host) <> " is required.",
          "Run "
            <> IP.makeExample IP.help [IP.patternName IP.authLogin]
            <> " to learn how."
        ]
    Auth.CredentialParseFailure fp txt ->
      P.lines
        [ "Failed to parse the credentials file at " <> prettyFilePath fp <> ", with error: " <> P.text txt <> ".",
          "You can attempt to fix the issue, or may simply delete the credentials file and run " <> IP.makeExample IP.authLogin [] <> "."
        ]
    Auth.InvalidDiscoveryDocument uri txt ->
      P.lines
        [ "Failed to parse the discover document from " <> prettyURI uri <> ", with error: " <> P.text txt <> "."
        ]
    Auth.InvalidJWT txt ->
      P.lines
        [ "Failed to validate JWT from authentication server: " <> P.text txt
        ]
    Auth.RefreshFailure txt ->
      P.lines
        [ "Failed to refresh access token with authentication server: " <> P.text txt
        ]
    Auth.InvalidTokenResponse uri txt ->
      P.lines
        [ "Failed to parse token response from authentication server: " <> prettyURI uri,
          "The error was: " <> P.text txt
        ]
    Auth.InvalidHost host ->
      P.lines
        [ "Failed to parse a URI from the hostname: " <> P.shown host <> ".",
          "Host names should NOT include a schema or path."
        ]
    Auth.FailedToFetchUserInfo userInfoEndpoint err ->
      P.lines
        [ "Failed to parse the response from user info endpoint: " <> P.shown userInfoEndpoint,
          P.text err,
          "Please `auth.login` then try again, if this error persists please file a bug report and include the above error message."
        ]
  PrintVersion ucmVersion -> pure (P.text ucmVersion)
  ShareError shareError -> pure (prettyShareError shareError)
  ViewOnShare shareRef ->
    pure $ "View it here: " <> prettyRemoteBranchInfo shareRef
  IntegrityCheck result -> pure $ case result of
    NoIntegrityErrors -> "🎉 No issues detected 🎉"
    IntegrityErrorDetected ns -> prettyPrintIntegrityErrors ns
  DebugTerm verbose builtinOrTerm -> pure $ case builtinOrTerm of
    Left builtin -> "Builtin term: ##" <> P.text builtin
    Right trm ->
      if verbose
        then P.text . TL.toStrict . pStringNoColor $ RTTI.anythingToString trm
        else P.shown trm
  DebugDecl typ mayConId -> do
    let constructorMsg = case mayConId of
          Nothing -> ""
          Just conId -> "Constructor #" <> P.shown conId <> " of the following type:\n"
    pure $
      constructorMsg
        <> case typ of
          Left builtinTxt -> "Builtin type: ##" <> P.text builtinTxt
          Right decl -> either (P.text . TL.toStrict . pShowNoColor) (P.text . TL.toStrict . pShowNoColor) decl
  AnnotatedFoldRanges txt -> pure $ P.text txt
  DisplayDebugNameDiff NameChanges {termNameAdds, termNameRemovals, typeNameAdds, typeNameRemovals} -> do
    let referentText =
          -- We don't use the constructor type in the actual output here, so there's no
          -- point in looking up the correct one.
          P.text . Referent.toText . runIdentity . Cv.referent2to1 (\_ref -> Identity CT.Data)
    let referenceText = P.text . Reference.toText . Cv.reference2to1
    pure $
      P.columnNHeader
        ["Kind", "Name", "Change", "Ref"]
        ( (termNameAdds <&> \(n, ref) -> ["Term", prettyName n, "Added", referentText ref])
            <> (termNameRemovals <&> \(n, ref) -> ["Term", prettyName n, "Removed", referentText ref])
            <> (typeNameAdds <&> \(n, ref) -> ["Type", prettyName n, "Added", referenceText ref])
            <> (typeNameRemovals <&> \(n, ref) -> ["Type", prettyName n, "Removed", referenceText ref])
        )
  DisplayDebugCompletions completions ->
    pure $
      P.column2
        ( completions <&> \comp ->
            let isCompleteTxt =
                  if Completion.isFinished comp
                    then "*"
                    else ""
             in (isCompleteTxt, P.string (Completion.replacement comp))
        )
  DisplayDebugLSPNameCompletions completions ->
    pure $
      P.columnNHeader
        ["Matching Path", "Name", "Hash"]
        ( completions <&> \(pathText, fqn, ld) ->
            let ldRef = case ld of
                  LD.TermReferent ref -> prettyReferent 10 ref
                  LD.TypeReference ref -> prettyReference 10 ref
             in [P.text pathText, prettyName fqn, P.syntaxToColor ldRef]
        )
  DebugDisplayFuzzyOptions argDesc fuzzyOptions ->
    pure $
      P.lines
        [(FZFResolvers.fuzzySelectHeader argDesc), P.indentN 2 $ P.bulleted (P.string <$> fuzzyOptions)]
  DebugFuzzyOptionsIncorrectArgs _ -> pure $ P.string "Too many arguments were provided."
  DebugFuzzyOptionsNoCommand command -> pure $ "The command “" <> P.string command <> "” doesn’t exist."
  DebugFuzzyOptionsNoResolver -> pure "No resolver found for fuzzy options in this slot."
  ClearScreen -> do
    ANSI.clearScreen
    ANSI.setCursorPosition 0 0
    pure mempty
  PulledEmptyBranch remote ->
    pure . P.warnCallout . P.wrap $
      P.group (prettyReadRemoteNamespace remote) <> "has some history, but is currently empty."
  CreatedProject nameWasRandomlyGenerated projectName ->
    pure $
      if nameWasRandomlyGenerated
        then
          P.wrap $
            "🎉 I've created the project with the randomly-chosen name"
              <> prettyProjectName projectName
              <> "(use"
              <> IP.makeExample IP.projectRenameInputPattern ["<new-name>"]
              <> "to change it)."
        else
          P.wrap $
            "🎉 I've created the project" <> P.group (prettyProjectName projectName <> ".")
  CreatedProjectBranch from projectAndBranch ->
    case from of
      CreatedProjectBranchFrom'LooseCode path ->
        pure $
          P.wrap
            ( "Done. I've created the"
                <> prettyProjectAndBranchName projectAndBranch
                <> "branch from the namespace"
                <> prettyPath path
            )
            <> "."
      CreatedProjectBranchFrom'Nothingness ->
        pure $
          P.wrap ("Done. I've created an empty branch" <> prettyProjectAndBranchName projectAndBranch)
            <> "."
            <> P.newline
            <> P.newline
            <> tip
              ( "Use"
                  <> IP.makeExample IP.mergeInputPattern [prettySlashProjectBranchName (UnsafeProjectBranchName "somebranch")]
                  <> "to initialize this branch."
              )
      CreatedProjectBranchFrom'OtherBranch (ProjectAndBranch otherProject otherBranch) ->
        pure $
          P.wrap
            ( "Done. I've created the"
                <> prettyProjectAndBranchName projectAndBranch
                <> "branch based off"
                <> prettyProjectAndBranchName (ProjectAndBranch (otherProject ^. #name) (otherBranch ^. #name))
            )
            <> "."
      CreatedProjectBranchFrom'ParentBranch parentBranch ->
        pure $
          P.wrap
            ( "Done. I've created the"
                <> prettyProjectBranchName (projectAndBranch ^. #branch)
                <> "branch based off of"
                <> prettyProjectBranchName parentBranch
            )
            <> "."
            <> P.newline
            <> P.newline
            <> tip
              ( "To merge your work back into the"
                  <> prettyProjectBranchName parentBranch
                  <> "branch, first"
                  <> IP.makeExample IP.projectSwitch [prettySlashProjectBranchName parentBranch]
                  <> "then"
                  <> P.group (IP.makeExample IP.mergeInputPattern [prettySlashProjectBranchName (projectAndBranch ^. #branch)] <> ".")
              )
  CreatedRemoteProject host (ProjectAndBranch projectName _) ->
    pure . P.wrap $
      "I just created"
        <> prettyProjectName projectName
        <> "on"
        <> prettyShareURI host
  CreatedRemoteProjectBranch host projectAndBranch ->
    pure . P.wrap $
      "I just created" <> prettyProjectAndBranchName projectAndBranch <> "on" <> prettyShareURI host
  RemoteProjectBranchIsUpToDate host projectAndBranch ->
    pure $
      P.wrap $
        prettyProjectAndBranchName projectAndBranch
          <> "on"
          <> prettyShareURI host
          <> "is already up-to-date."
  InvalidProjectName name -> pure (P.wrap (P.text name <> "is not a valid project name."))
  InvalidProjectBranchName name -> pure (P.wrap (P.text name <> "is not a valid branch name."))
  ProjectNameAlreadyExists name ->
    pure . P.wrap $
      "Project" <> prettyProjectName name <> "already exists."
  ProjectNameRequiresUserSlug name ->
    pure . P.wrap $
      prettyProjectName name
        <> "requires a username, as in"
        <> prettyProjectName (unsafeFrom @Text "@unison/base")
  ProjectAndBranchNameAlreadyExists projectAndBranch ->
    pure . P.wrap $
      prettyProjectAndBranchName projectAndBranch
        <> "already exists."
        <> "You can switch to it with "
        <> IP.makeExampleEOS IP.projectSwitch [prettyProjectAndBranchName projectAndBranch]
  NotOnProjectBranch -> pure (P.wrap "You are not currently on a branch.")
  NoAssociatedRemoteProject host projectAndBranch ->
    pure . P.wrap $
      prettyProjectAndBranchName projectAndBranch <> "isn't associated with any project on" <> prettyShareURI host
  NoAssociatedRemoteProjectBranch host (ProjectAndBranch project branch) ->
    pure . P.wrap $
      prettyProjectAndBranchName (ProjectAndBranch (project ^. #name) (branch ^. #name))
        <> "isn't associated with any branch on"
        <> prettyShareURI host
  LocalProjectDoesntExist project ->
    pure . P.wrap $
      prettyProjectName project <> "does not exist."
  LocalProjectBranchDoesntExist projectAndBranch ->
    pure . P.wrap $
      prettyProjectAndBranchName projectAndBranch <> "does not exist."
  LocalProjectNorProjectBranchExist project branch ->
    pure . P.wrap $
      "Neither project"
        <> prettyProjectName project
        <> "nor branch"
        <> prettySlashProjectBranchName branch
        <> "exists."
  RemoteProjectDoesntExist host project ->
    pure . P.wrap $
      prettyProjectName project <> "does not exist on" <> prettyShareURI host
  RemoteProjectBranchDoesntExist host projectAndBranch ->
    pure . P.wrap $
      prettyProjectAndBranchName projectAndBranch <> "does not exist on" <> prettyShareURI host
  RemoteProjectBranchDoesntExist'Push host projectAndBranch ->
    let push = P.group . P.backticked . IP.patternName $ IP.push
     in pure . P.wrap $
          "The previous push target named"
            <> prettyProjectAndBranchName projectAndBranch
            <> "has been deleted from"
            <> P.group (prettyShareURI host <> ".")
            <> "I've deleted the invalid push target."
            <> "Run the"
            <> push
            <> "command again to push to a new target."
  RemoteProjectBranchHeadMismatch host projectAndBranch ->
    pure . P.wrap $
      prettyProjectAndBranchName projectAndBranch
        <> "on"
        <> prettyShareURI host
        <> "has some history that I don't know about."
  RemoteProjectPublishedReleaseCannotBeChanged host projectAndBranch ->
    pure . P.wrap $
      "The release"
        <> prettyProjectAndBranchName projectAndBranch
        <> "on"
        <> prettyShareURI host
        <> "has already been published and cannot be changed."
        <> "Consider making a new release instead."
  RemoteProjectReleaseIsDeprecated host projectAndBranch ->
    pure . P.wrap $
      "The release"
        <> prettyProjectAndBranchName projectAndBranch
        <> "on"
        <> prettyShareURI host
        <> "has been deprecated."
  Unauthorized message ->
    pure . P.wrap $
      P.text ("Unauthorized: " <> message)
  ShareText text -> pure (P.lines (P.text <$> Text.lines text))
  ShareDocs docs -> pure docs
  ShareFailed err -> pure (P.fatalCallout (P.wrap (P.text err)))
  ShareDefinitionMatches matches firstRef more ->
    let width = Text.length (tShow (length matches))
        renderMatch (n, E.ShareMatch {heading, origin}) =
          let label = Text.justifyRight width ' ' (tShow n) <> ". "
              pad = Text.replicate (Text.length label) " "
              headingLines = Text.lines heading
           in P.lines $
                [P.hiBlack (P.text label) <> P.text l | l <- take 1 headingLines]
                  ++ [P.text (pad <> l) | l <- drop 1 headingLines]
                  ++ [P.hiBlack (P.text (pad <> "  (in " <> origin <> ")"))]
     in pure . P.lines $
          map renderMatch (zip [1 :: Int ..] matches)
            ++ [ "",
                 P.wrap $
                   "To read one of these, use its number or its full path:"
                     <> IP.makeExample IP.shareDocs ["1"]
                     <> "shows the signature and documentation, and"
                     <> IP.makeExample IP.shareSource ["1"]
                     <> "the source. By path, for the first result:"
                     <> IP.makeExample IP.shareDocs [P.text firstRef]
               ]
            ++ [P.wrap "These are the first matches. Narrow the search with `in @user` or `in @user/project`." | more]
  ServantClientError err ->
    pure case err of
      Servant.ConnectionError exception ->
        P.wrap $
          fromMaybe "Something went wrong with the connection. Try again?" do
            case ServantClientUtils.classifyConnectionError exception of
              ServantClientUtils.ConnectionError'Offline -> Just "You appear to be offline."
              ServantClientUtils.ConnectionError'SomethingElse _ -> Nothing
              ServantClientUtils.ConnectionError'SomethingEntirelyUnexpected _ -> Nothing
      Servant.DecodeFailure message response ->
        P.wrap "Huh, I failed to decode a response from the server."
          <> P.newline
          <> P.newline
          <> P.indentN 2 (P.text message)
          <> P.newline
          <> P.newline
          <> P.wrap "Here is the full response."
          <> P.newline
          <> P.newline
          <> P.indentN 2 (P.pshown response)
      Servant.FailureResponse request response ->
        unexpectedServerResponse response
          <> P.newline
          <> P.newline
          <> P.wrap "Here is the request:"
          <> P.newline
          <> P.newline
          <> P.indentN 2 (P.pshown request)
          <> P.newline
          <> P.newline
          <> P.wrap "Here is the full response:"
          <> P.newline
          <> P.newline
          <> P.indentN 2 (P.pshown response)
      Servant.InvalidContentTypeHeader response -> wrongContentType response
      Servant.UnsupportedContentType _mediaType response -> wrongContentType response
    where
      wrongContentType response =
        P.wrap "Huh, the server sent me the wrong content type."
          <> P.newline
          <> P.newline
          <> P.wrap "Here is the full response."
          <> P.newline
          <> P.newline
          <> P.indentN 2 (P.pshown response)
  MarkdownOut md -> pure $ P.text md
  DownloadedEntities n -> pure (P.wrap ("Downloaded" <> P.num n <> "entities."))
  UploadedEntities n -> pure (P.wrap ("Uploaded" <> P.num n <> "entities."))
  NotImplementedYet message -> pure (P.wrap ("Not implemented:" <> P.text message))
  DraftingRelease branch ver ->
    pure $
      P.wrap ("😎 Great! I've created a draft release for you at " <> prettySlashProjectBranchName branch)
        <> "."
        <> P.newline
        <> P.newline
        <> P.wrap
          ( "You can create a"
              <> P.group (P.backticked "ReleaseNotes : Doc")
              <> "in this branch to give an overview of the release."
              <> "It'll automatically show up on Unison Share when you publish."
          )
        <> P.newline
        <> P.newline
        <> P.wrap
          ( "When ready to release"
              <> prettySemver ver
              <> "to the world,"
              <> IP.makeExample' IP.push
              <> "the release to Unison Share, navigate to the release, and click \"Publish\"."
          )
        <> P.newline
        <> P.newline
        <> tip
          ( "if you get pulled away from drafting your release, you can always get back to it with "
              <> IP.makeExample IP.projectSwitch [prettySlashProjectBranchName branch]
          )
        <> "."
  CannotCreateReleaseBranchWithBranchCommand branch ver ->
    pure $
      P.wrap ("Branch names like" <> prettyProjectBranchName branch <> "are reserved for releases.")
        <> P.newline
        <> P.newline
        <> tip
          ( "to download an existing release, try "
              <> IP.makeExample IP.clone [prettySlashProjectBranchName branch]
          )
        <> "."
        <> P.newline
        <> P.newline
        <> tip ("to draft a new release, try " <> IP.makeExample IP.releaseDraft [prettySemver ver])
        <> "."
  AmbiguousCloneLocal project branch -> do
    pure $
      P.wrap
        ( "I'm not sure if you wanted to clone as the branch"
            <> prettyProjectAndBranchName branch
            <> "or as the branch"
            <> P.group (prettyProjectAndBranchName project <> ".")
            <> "Could you be more specific?"
        )
        <> P.newline
        <> P.newline
        <> tip
          ( prettySlashProjectBranchName (branch ^. #branch)
              <> "refers to the branch"
              <> P.group (prettyProjectAndBranchName branch <> ".")
          )
        <> P.newline
        <> P.newline
        <> tip
          ( prettyProjectNameSlash (project ^. #project)
              <> "refers to"
              <> "the branch"
              <> P.group (prettyProjectAndBranchName project <> ".")
          )
  AmbiguousCloneRemote project (ProjectAndBranch currentProject branch) ->
    pure $
      P.wrap
        ( "I'm not sure if you wanted to clone the branch"
            <> prettyProjectAndBranchName (ProjectAndBranch currentProject branch)
            <> "or the project"
            <> P.group (prettyProjectName project <> ".")
            <> "Could you be more specific?"
        )
        <> P.newline
        <> P.newline
        <> tip
          ( prettySlashProjectBranchName branch
              <> "refers to the branch"
              <> P.group (prettyProjectAndBranchName (ProjectAndBranch currentProject branch) <> ".")
          )
        <> P.newline
        <> P.newline
        <> tip (prettyProjectNameSlash project <> "refers to the project" <> P.group (prettyProjectName project <> "."))
  ClonedProjectBranch remote local ->
    pure . P.wrap $
      "Cloned"
        <> if remote == local
          then P.group (prettyProjectAndBranchName remote <> ".")
          else prettyProjectAndBranchName remote <> "as" <> P.group (prettyProjectAndBranchName local <> ".")
  RenamedProject oldName newName ->
    pure . P.wrap $
      if oldName == newName
        then prettyProjectName oldName <> "is already named" <> P.group (prettyProjectName oldName <> "!") <> "😄"
        else "Ok, I renamed" <> prettyProjectName oldName <> "to" <> P.group (prettyProjectName newName <> ".")
  RenamedProjectBranch projectName oldBranchName newBranchName ->
    let oldProjectAndBranchName = prettyProjectAndBranchName (ProjectAndBranch projectName oldBranchName)
        newProjectAndBranchName = prettyProjectAndBranchName (ProjectAndBranch projectName newBranchName)
     in pure . P.wrap $
          if oldBranchName == newBranchName
            then oldProjectAndBranchName <> "is already named" <> P.group (newProjectAndBranchName <> "!") <> "😄"
            else "Ok, I renamed" <> oldProjectAndBranchName <> "to" <> P.group (newProjectAndBranchName <> ".")
  CantRenameBranchTo branch ->
    pure . P.wrap $
      "You can't rename a branch to" <> P.group (prettyProjectBranchName branch <> ".")
  FetchingLatestReleaseOfBase ->
    pure . P.wrap $
      "I'll now fetch the latest version of the base Unison library..."
  FailedToFetchLatestReleaseOfBase ->
    pure . P.wrap $ "Sorry something went wrong while fetching the library."
  HappyCoding -> do
    pure $
      P.wrap "🎨 Type `ui` to explore this project's code in your browser."
        <> P.newline
        <> P.wrap ("🔭 Discover libraries at https://share.unison-lang.org")
        <> P.newline
        <> P.wrap "📖 Use `help-topic projects` to learn more about projects."
        <> P.newline
        <> P.newline
        <> P.wrap "Write your first Unison code with UCM:"
        <> P.newline
        <> P.newline
        <> P.indentN
          2
          ( P.wrap "1. Open scratch.u."
              <> P.newline
              <> P.wrap "2. Write some Unison code and save the file."
              <> P.newline
              <> P.wrap "3. In UCM, type `update` to save it to your new project."
          )
        <> P.newline
        <> P.newline
        <> P.wrap "🎉 🥳 Happy coding!"
  ProjectHasNoReleases projectName ->
    pure . P.wrap $ prettyProjectName projectName <> "has no releases."
  DeleteFailure handoff ->
    pure $
      P.wrap "I couldn't complete the delete, because some definitions are still in use."
        <> P.newline
        <> P.newline
        <> scratchFileNextSteps handoff []
  UpdateTypecheckingFailure handoff ->
    pure $
      P.wrap
        ( "Typechecking failed. I've updated"
            <> P.group (prettyFilePath handoff.scratchFile)
            <> "with the definitions that still need fixing."
        )
        <> P.newline
        <> P.newline
        <> P.lines
          ( scratchFileCommands handoff
              ++ [ "",
                   P.wrap $
                     "To abandon the"
                       <> P.text handoff.action
                       <> "instead, run"
                       <> P.group (P.backticked "cancel" <> ".")
                 ]
          )
  UpdateTypecheckingFailure2 handoff ->
    pure $
      P.wrap "I couldn't complete the update, because some existing definitions would no longer typecheck."
        <> P.newline
        <> P.newline
        <> scratchFileNextSteps handoff []
  UpgradeFailure handoff names ->
    pure $
      P.wrap
        ( "I couldn't automatically upgrade"
            <> ( names
                   & fmap
                     ( \(old, new) ->
                         P.wrap $
                           prettyLibdepName old
                             <> "to"
                             <> prettyLibdepName new
                     )
                   & P.oxfordCommasWith "."
               )
        )
        <> P.newline
        <> P.newline
        <> scratchFileNextSteps handoff []
  UpgradeSuccess names unmanglings ->
    pure $
      P.wrap $
        "I upgraded"
          <> ( names
                 & fmap
                   ( \(old, new) ->
                       let oldToNew =
                             prettyLibdepName old
                               <> "to"
                               <> prettyLibdepName new
                        in P.wrap case Map.lookup new unmanglings of
                             Nothing -> oldToNew
                             Just new1 -> oldToNew <> "(renamed to" <> P.group (prettyLibdepName new1 <> ")")
                   )
                 & P.oxfordCommasWith "."
             )
  MergeFailure handoff aliceAndBob fileSize ->
    pure $
      P.wrap
        ( "I couldn't automatically"
            <> P.group (P.text handoff.action)
            <> prettyMergeSource aliceAndBob.bob
            <> "into"
            <> P.group (prettyProjectAndBranchName aliceAndBob.alice <> ".")
        )
        <> P.newline
        <> P.newline
        <> scratchFileNextSteps
          handoff
          ( case fileSize of
              Nothing -> []
              Just size
                | size.conflictCount == 0 -> [P.wrap ("The file is" <> mergeFileLines size <> "long.")]
                | otherwise ->
                    [ P.wrap $
                        "The file is"
                          <> mergeFileLines size
                          <> "long and has"
                          <> P.group (P.shown size.conflictCount <> if size.conflictCount == 1 then " conflict," else " conflicts,")
                          <> "with markers in git's style where the branches disagree. In each, the first part is"
                          <> P.group (prettyProjectBranchName aliceAndBob.alice.branch <> "'s")
                          <> "version (after"
                          <> P.group "<<<<<<<),"
                          <> "then the original (after"
                          <> P.group "|||||||),"
                          <> "and then"
                          <> P.group (prettyMergeSource aliceAndBob.bob <> "'s")
                          <> "(after"
                          <> P.group "=======)."
                          <> "Keep what you want and delete the marker lines. Search the file for"
                          <> P.group "<<<<<<<"
                          <> "and"
                          <> P.group "`-- **`"
                          <> "to find the parts that need attention."
                    ]
          )
  MergeFailureWithMergetool aliceAndBob mergetool exitCode ->
    case exitCode of
      ExitSuccess ->
        pure $
          P.lines $
            [ P.wrap $
                "I couldn't automatically merge"
                  <> prettyMergeSource aliceAndBob.bob
                  <> "into"
                  <> P.group (prettyProjectAndBranchName aliceAndBob.alice <> ",")
                  <> "so I'm running your UCM_MERGETOOL environment variable as",
              "",
              P.indentN 2 (P.text mergetool),
              "",
              P.wrap "When you're done, you can run",
              "",
              P.indentN 2 (IP.makeExampleNoBackticks IP.update []),
              "",
              P.wrap $
                "to merge your changes back into"
                  <> prettyProjectBranchName aliceAndBob.alice.branch
                  <> "and delete the temporary branch. Or, if you decide to cancel the merge instead, you can run",
              "",
              P.indentN 2 (IP.makeExampleNoBackticks IP.cancelInputPattern []),
              "",
              P.wrap $
                "to delete the temporary branch and switch back to"
                  <> P.group (prettyProjectBranchName aliceAndBob.alice.branch <> ".")
            ]
      ExitFailure code ->
        pure $
          P.lines $
            [ P.wrap $
                "I couldn't automatically merge"
                  <> prettyMergeSource aliceAndBob.bob
                  <> "into"
                  <> P.group (prettyProjectAndBranchName aliceAndBob.alice <> ",")
                  <> "so I tried to run your UCM_MERGETOOL environment variable as",
              "",
              P.indentN 2 (P.text mergetool),
              "",
              P.wrap ("but it failed with exit code" <> P.group (P.num code <> "."))
            ]
  MergeSuccess aliceAndBob ->
    pure . P.wrap $
      "I merged"
        <> prettyMergeSource aliceAndBob.bob
        <> "into"
        <> P.group (prettyProjectAndBranchName aliceAndBob.alice <> ".")
  MergeSuccessFastForward aliceAndBob ->
    pure . P.wrap $
      "I fast-forward merged"
        <> prettyMergeSource aliceAndBob.bob
        <> "into"
        <> P.group (prettyProjectAndBranchName aliceAndBob.alice <> ".")
  InstalledLibdep libdep segment ->
    pure . P.wrap $
      "I installed"
        <> prettyProjectAndBranchName libdep
        <> "into"
        <> P.group (P.text $ into @Text $ Path.fromList [NameSegment.libSegment, segment])
  LibdepAlreadyInstalled libdep segment ->
    pure . P.wrap $
      prettyProjectAndBranchName libdep
        <> "is already installed as"
        <> P.group (P.text (into @Text (Path.fromList [NameSegment.libSegment, segment])) <> ".")
        <> "I didn't install it again."
  UseLibInstallNotPull libdep ->
    pure . P.wrap $
      "The use of"
        <> IP.makeExample' IP.pull
        <> "to install libraries is now deprecated. Going forward, you can use"
        <> P.group (IP.makeExample IP.libInstallInputPattern [prettyProjectAndBranchName libdep] <> ".")
  PullIntoMissingBranch source (ProjectAndBranch maybeTargetProject targetBranch) ->
    pure . P.wrap $
      "I think you want to merge"
        <> sourcePretty
        <> "into the"
        <> targetPretty
        <> "branch, but it doesn't exist. If you want, you can create it with"
        <> P.group (IP.makeExample IP.branchEmptyInputPattern [targetPretty] <> ",")
        <> "and then"
        <> IP.makeExample' IP.pull
        <> "again."
    where
      sourcePretty = prettyReadRemoteNamespace source
      targetPretty =
        case maybeTargetProject of
          Nothing -> prettyProjectBranchName targetBranch
          Just targetProject -> prettyProjectAndBranchName (ProjectAndBranch targetProject targetBranch)
  NoMergeInProgress ->
    pure . P.wrap $ "It doesn't look like there's a merge in progress."
  Output'DebugSynhashTerm ref synhash filename ->
    pure $
      "Hash: "
        <> P.syntaxToColor (prettyReference 120 ref)
        <> P.newline
        <> "Synhash: "
        <> prettyHash synhash
        <> P.newline
        <> "Synhash tokens: "
        <> P.text filename
  ConflictedDefn defn ->
    pure . P.wrap $
      ( "Sorry, I can't do that right now, because there's more than one" <> case defn of
          TermDefn (Conflicted name _refs) -> "term with the name" <> P.group (P.backticked (prettyName name) <> ".")
          TypeDefn (Conflicted name _refs) -> "type with the name" <> P.group (P.backticked (prettyName name) <> ".")
      )
        <> P.newline
        <> "Please"
        <> ( IP.makeExample' case defn of
               TermDefn _ -> IP.renameTerm
               TypeDefn _ -> IP.renameType
           )
        <> "or"
        <> ( IP.makeExample' case defn of
               TermDefn _ -> IP.deleteTermForce
               TypeDefn _ -> IP.deleteTypeForce
           )
        <> "all but one of them, then try again."
  IncoherentDeclDuringDelete target reason ->
    let command =
          case target of
            Input.DeleteTarget'TermOrType -> IP.makeExample' IP.delete
            Input.DeleteTarget'Term -> IP.makeExample' IP.deleteTerm
            Input.DeleteTarget'Type -> IP.makeExample' IP.deleteType
     in case reason of
          IncoherentDeclReason'ConstructorAlias typeName conName1 conName2 ->
            pure $ constructorAliasError command "The type" typeName conName1 conName2
          IncoherentDeclReason'MissingConstructorName name ->
            pure $ missingConstructorNameError command "The type" name
          IncoherentDeclReason'NestedDeclAlias shorterName longerName ->
            pure $ nestedDeclAliasError "The type" command shorterName longerName
          IncoherentDeclReason'StrayConstructor _typeRef name ->
            pure $ strayConstructorError command "The constructor" name
  IncoherentDeclDuringDiffBranch diffBranchArg reason ->
    let command = IP.makeExample' IP.diffBranch
        which =
          case diffBranchArg of
            Input.DiffBranchArg'Branch branch -> prettyMaybeProjectAndBranchName branch
            Input.DiffBranchArg'Hash hash -> prettySCH hash
     in case reason of
          IncoherentDeclReason'ConstructorAlias typeName conName1 conName2 ->
            pure $
              constructorAliasError
                command
                ("On" <> P.group (which <> ",") <> "the type")
                typeName
                conName1
                conName2
          IncoherentDeclReason'MissingConstructorName name ->
            pure $
              missingConstructorNameError
                command
                ("On" <> P.group (which <> ",") <> "the type")
                name
          IncoherentDeclReason'NestedDeclAlias shorterName longerName ->
            pure $
              nestedDeclAliasError
                ("On" <> P.group (which <> ",") <> "the type")
                command
                shorterName
                longerName
          IncoherentDeclReason'StrayConstructor _typeRef name ->
            pure $
              strayConstructorError
                command
                ("On" <> P.group (which <> ",") <> "the constructor")
                name
  IncoherentDeclDuringMerge aliceOrBob reason ->
    let command = IP.makeExample' IP.mergeInputPattern
     in case reason of
          IncoherentDeclReason'ConstructorAlias typeName conName1 conName2 ->
            pure $
              constructorAliasError
                command
                ("On" <> P.group (prettyMergeSourceOrTarget aliceOrBob <> ",") <> "the type")
                typeName
                conName1
                conName2
          IncoherentDeclReason'MissingConstructorName name ->
            pure $
              missingConstructorNameError
                command
                ("On" <> P.group (prettyMergeSourceOrTarget aliceOrBob <> ",") <> "the type")
                name
          IncoherentDeclReason'NestedDeclAlias shorterName longerName ->
            pure $
              nestedDeclAliasError
                ("On" <> P.group (prettyMergeSourceOrTarget aliceOrBob <> ",") <> "the type")
                command
                shorterName
                longerName
          IncoherentDeclReason'StrayConstructor _typeRef name ->
            pure $
              strayConstructorError
                command
                ("On" <> P.group (prettyMergeSourceOrTarget aliceOrBob <> ",") <> "the constructor")
                name
  IncoherentDeclDuringUpdate reason ->
    let command = IP.makeExample' IP.update
     in case reason of
          IncoherentDeclReason'ConstructorAlias typeName conName1 conName2 ->
            pure $ constructorAliasError command "The type" typeName conName1 conName2
          IncoherentDeclReason'MissingConstructorName name ->
            pure $ missingConstructorNameError command "The type" name
          IncoherentDeclReason'NestedDeclAlias shorterName longerName ->
            pure $ nestedDeclAliasError "The type" command shorterName longerName
          IncoherentDeclReason'StrayConstructor _typeRef name ->
            pure $ strayConstructorError command "The constructor" name
  IncoherentDeclDuringUpgrade reason ->
    let command = IP.makeExample' IP.upgrade
     in case reason of
          IncoherentDeclReason'ConstructorAlias typeName conName1 conName2 ->
            pure $ constructorAliasError command "The type" typeName conName1 conName2
          IncoherentDeclReason'MissingConstructorName name ->
            pure $ missingConstructorNameError command "The type" name
          IncoherentDeclReason'NestedDeclAlias shorterName longerName ->
            pure $ nestedDeclAliasError "The type" command shorterName longerName
          IncoherentDeclReason'StrayConstructor _typeRef name ->
            pure $ strayConstructorError command "The constructor" name
  Literal message -> pure message
  SyncPullError syncErr ->
    case syncErr of
      Sync.TransportError te -> pure (prettyTransportError te)
      Sync.SyncError pullErr -> pure (prettyPullV2Error pullErr)
  SyncFromCodebaseMissingProjectBranch projectBranch ->
    pure . P.wrap $
      "I couldn't sync from the codebase because the project branch"
        <> prettyProjectAndBranchName projectBranch
        <> "doesn't exist."
  OpenCodebaseError codebasePath err -> case err of
    CodebaseInit.OpenCodebaseDoesntExist ->
      pure . P.wrap $ "I couldn't find a valid codebase at " <> prettyFilePath codebasePath
    CodebaseInit.OpenCodebaseUnknownSchemaVersion schemaVersion ->
      pure . P.wrap . P.lines $
        [ "I couldn't open the codebase at " <> prettyFilePath codebasePath <> ".",
          "The schema version appears to be newer than the current UCM version can support.",
          "You may need to upgrade UCM. The codebase is at schema version: " <> P.shown schemaVersion
        ]
    CodebaseInit.OpenCodebaseFileLockFailed -> do
      pure . P.wrap . P.lines $
        [ "I couldn't open the codebase at " <> prettyFilePath codebasePath,
          "It appears another process is using that codebase, please close other UCM instances and try again."
        ]
    CodebaseInit.OpenCodebaseRequiresMigration currentSV requiredSV ->
      pure . P.wrap . P.lines $
        [ "I couldn't open the codebase at " <> prettyFilePath codebasePath,
          "The codebase is at schema version " <> P.shown currentSV <> " but UCM requires schema version " <> P.shown requiredSV <> ".",
          "Please open the other codebase with UCM directly to upgrade it to the latest version, then try again."
        ]
  UCMServerNotRunning -> pure (P.wrap "The UCM server is not running.")
  BranchSquashSuccess srcPAB destPAB -> do
    let sourceName = prettyProjectAndBranchName (ProjectAndBranch srcPAB.project.name srcPAB.branch.name)
    let destName = prettyProjectAndBranchName (ProjectAndBranch destPAB.project.name destPAB.branch.name)
    pure $
      P.lines
        [ P.wrap $ "I squashed " <> sourceName <> " into " <> destName
        ]
  BranchUpdate'BranchChanged -> do
    pure $
      P.wrap "Another process updated the codebase while your command was running, so I didn't apply the update. Please run the command again."
  SyncingFromTo fromCausalHash toCausalHash -> do
    pure $
      P.wrap $
        "Updating branch from"
          <> P.green (prettySCH $ SCH.fromHash 10 fromCausalHash)
          <> "to"
          <> P.group (P.green $ prettySCH $ SCH.fromHash 10 toCausalHash)
  CantDeleteConstructor names ->
    pure $
      P.warnCallout $
        ( case NEList.toList (Set.NonEmpty.toList names) of
            [name] -> P.wrap ("I can't delete the constructor" <> P.group (prettyName name <> "."))
            names ->
              P.wrap ("I can't delete the constructors" <> P.group (P.commas (map prettyName names) <> "."))
        )
          <> P.newline
          <> P.newline
          <> P.wrap
            ( "You may only delete terms and types with"
                <> P.group (IP.makeExample' IP.delete <> ".")
                <> "Use"
                <> IP.makeExample' IP.deleteForce
                <> "instead."
            )
  CantDoThatDuring aVerb verb ->
    pure $
      P.wrap $
        "Sorry, I can't do that during"
          <> (P.group (P.text aVerb) <> ".")
          <> "Please complete the"
          <> (P.group (P.text verb) <> ",")
          <> "then try again."
  ShowEmptyBranchDiff -> pure prettyEmptyBranchDiff
  ShowBranchDiff branchArgs ppes libdepsDiffs diffs _maybeDifftoolResult -> do
    let isEmpty
          libdepsDiff
          Defns
            { terms = (newTerms, updatedTerms, deletedTerms),
              types = (newTypes, updatedTypes, deletedTypes)
            } =
            Map.null libdepsDiff
              && Map.null newTerms
              && Map.null updatedTerms
              && Map.null deletedTerms
              && Map.null newTypes
              && Map.null updatedTypes
              && Map.null deletedTypes

    let showBranchDiff ::
          PPE.PrettyPrintEnv ->
          Input.DiffBranchArg ->
          Map NameSegment (Merge.DiffOp CausalHash) ->
          ( Defns
              ( Map Name (Type Symbol Ann),
                Map Name (Type Symbol Ann),
                Map Name (Type Symbol Ann)
              )
              ( Map Name (TypeDefinitionOrBuiltin Symbol Ann),
                Map Name (TypeDefinitionOrBuiltin Symbol Ann),
                Map Name (TypeDefinitionOrBuiltin Symbol Ann)
              )
          ) ->
          Pretty
        showBranchDiff _ _ libdepsDiff diff | isEmpty libdepsDiff diff = mempty
        showBranchDiff ppe branchArg libdepsDiff diff = do
          let colorAdd = P.green . ("+ " <>)
              colorUpdate = P.yellow . ("~ " <>)
              colorDelete = P.red . ("- " <>)

          let renderLibdep :: NameSegment -> CausalHash -> Pretty
              renderLibdep name _hash =
                prettyName (Name.fromReverseSegments (name NEList.:| [NameSegment.libSegment]))

          let renderLibdeps :: (Pretty -> Pretty) -> [(NameSegment, CausalHash)] -> Pretty
              renderLibdeps colored libdeps =
                libdeps
                  & sortAlphabeticallyOn (view _1)
                  & map (\(name, hash) -> colored (renderLibdep name hash))
                  & P.lines

          let renderedNewLibdeps :: Pretty
              renderedNewLibdeps =
                libdepsDiff
                  & Map.toList
                  & mapMaybe
                    ( \case
                        (name, Merge.DiffOp'Add hash) -> Just (name, hash)
                        _ -> Nothing
                    )
                  & renderLibdeps colorAdd

          let renderedUpdatedLibdeps :: Pretty
              renderedUpdatedLibdeps =
                libdepsDiff
                  & Map.toList
                  & mapMaybe
                    ( \case
                        (name, Merge.DiffOp'Update hashes) -> Just (name, hashes.new)
                        _ -> Nothing
                    )
                  & renderLibdeps colorUpdate

          let renderedDeletedLibdeps :: Pretty
              renderedDeletedLibdeps =
                libdepsDiff
                  & Map.toList
                  & mapMaybe
                    ( \case
                        (name, Merge.DiffOp'Delete hash) -> Just (name, hash)
                        _ -> Nothing
                    )
                  & renderLibdeps colorDelete

          let renderTypes :: (Pretty -> Pretty) -> Map Name (TypeDefinitionOrBuiltin Symbol Ann) -> Pretty
              renderTypes colored types =
                types
                  & Map.toList
                  & sortAlphabeticallyOn (view _1)
                  & map
                    ( \(name, decl) ->
                        colored $
                          P.syntaxToColor $
                            TypeDefinition.prettyHeader
                              DeclPrinter.RenderUniqueTypeGuids'No
                              (HQ.fromName name)
                              decl
                    )
                  & P.lines

          let renderTerms :: (Pretty -> Pretty) -> Map Name (Type Symbol Ann) -> Pretty
              renderTerms colored terms =
                terms
                  & Map.toList
                  & sortAlphabeticallyOn (view _1)
                  & map
                    ( \(name, ty) ->
                        ( colored (prettyNameParens name),
                          ": " <> P.indentNAfterNewline 2 (TypePrinter.pretty ppe ty)
                        )
                    )
                  & P.align
                  & map P.group
                  & P.lines
           in P.sepNonEmpty
                "\n\n"
                [ let prettyBranchArg =
                        case branchArg of
                          Input.DiffBranchArg'Branch branch -> prettyMaybeProjectAndBranchName branch
                          Input.DiffBranchArg'Hash hash -> prettySCH hash
                   in P.wrap ("Changes on " <> P.group (prettyBranchArg <> ":")),
                  P.linesNonEmpty
                    [ renderedNewLibdeps,
                      renderedUpdatedLibdeps,
                      renderedDeletedLibdeps
                    ],
                  P.linesNonEmpty
                    [ renderTypes colorAdd (view _1 diff.types),
                      renderTypes colorUpdate (view _2 diff.types),
                      renderTypes colorDelete (view _3 diff.types)
                    ],
                  P.linesNonEmpty
                    [ renderTerms colorAdd (view _1 diff.terms),
                      renderTerms colorUpdate (view _2 diff.terms),
                      renderTerms colorDelete (view _3 diff.terms)
                    ]
                ]

    pure $
      if isEmpty libdepsDiffs.alice diffs.alice && isEmpty libdepsDiffs.bob diffs.bob
        then prettyEmptyBranchDiff
        else
          P.sepNonEmpty
            "\n\n"
            [ showBranchDiff ppes.alice branchArgs.alice libdepsDiffs.alice diffs.alice,
              showBranchDiff ppes.bob branchArgs.bob libdepsDiffs.bob diffs.bob,
              let existAdds =
                    or
                      [ not (Map.null (view _1 diffs.alice.terms)),
                        not (Map.null (view _1 diffs.alice.types)),
                        not (Map.null (view _1 diffs.bob.terms)),
                        not (Map.null (view _1 diffs.bob.types)),
                        any Merge.DiffOp.isAdd libdepsDiffs.alice,
                        any Merge.DiffOp.isAdd libdepsDiffs.bob
                      ]
                  existUpdates =
                    or
                      [ not (Map.null (view _2 diffs.alice.terms)),
                        not (Map.null (view _2 diffs.alice.types)),
                        not (Map.null (view _2 diffs.bob.terms)),
                        not (Map.null (view _2 diffs.bob.types)),
                        any Merge.DiffOp.isUpdate libdepsDiffs.alice,
                        any Merge.DiffOp.isUpdate libdepsDiffs.bob
                      ]
                  existDeletes =
                    or
                      [ not (Map.null (view _3 diffs.alice.terms)),
                        not (Map.null (view _3 diffs.alice.types)),
                        not (Map.null (view _3 diffs.bob.terms)),
                        not (Map.null (view _3 diffs.bob.types)),
                        any Merge.DiffOp.isDelete libdepsDiffs.alice,
                        any Merge.DiffOp.isDelete libdepsDiffs.bob
                      ]
               in case prettyAddUpdateDeleteLegend existAdds existUpdates existDeletes of
                    Just legend -> legend
                    Nothing -> mempty
            ]
  ShowUpdateDiff ppedNew ppedOld newDefns updatedDefns dependents -> do
    let ppe = PPED.suffixifiedPPE ppedNew

    -- Render new types with "+ " prefix on each line
    -- Similar to renderTerms, we render multiline text for full type definitions
    let renderNewTypes :: Map Name (TypeReferenceId, DD.Decl Symbol Ann) -> Pretty
        renderNewTypes types =
          types
            & Map.toList
            & sortAlphabeticallyOn (view _1)
            & map
              ( \(name, (refId, decl)) ->
                  let ref = Reference.fromId refId
                      typeText =
                        P.toPlain 80 $
                          P.syntaxToColor $
                            DeclPrinter.prettyDecl ppedNew DeclPrinter.RenderUniqueTypeGuids'No ref (HQ.fromName name) decl
                      typeLines = Text.lines typeText
                   in P.lines $ map (\line -> P.green $ P.text $ "+ " <> line) typeLines
              )
            & P.sepNonEmpty "\n"

    -- Render new terms with "+ " prefix on each line
    -- Note: We use prettyBindingForDiff which renders multiline text with actual newlines
    -- for better readability
    let renderTerms :: Map Name (Term Symbol Ann, Type Symbol Ann) -> Pretty
        renderTerms terms =
          terms
            & Map.toList
            & sortAlphabeticallyOn (view _1)
            & map
              ( \(name, (term, _typ)) ->
                  let termText = P.toPlain 80 $ P.syntaxToColor $ TermPrinter.prettyBindingForDiff ppe (HQ.fromName name) term
                      termLines = Text.lines termText
                   in P.lines $ map (\line -> P.green $ P.text $ "+ " <> line) termLines
              )
            & P.sepNonEmpty "\n"

    -- Render updated terms with inline diff (removed lines in red, added lines in green)
    -- Use ppedOld for old terms (so old refs resolve to names)
    -- Use ppedNew for new terms (so new refs resolve to names)
    -- Note: We use prettyBindingForDiff which renders multiline text with actual newlines
    -- for better line-by-line diffing
    let renderUpdatedTerms :: Map Name ((Term Symbol Ann, Type Symbol Ann), (Term Symbol Ann, Type Symbol Ann)) -> Pretty
        renderUpdatedTerms terms =
          terms
            & Map.toList
            & sortAlphabeticallyOn (view _1)
            & map
              ( \(name, ((oldTerm, _oldTyp), (newTerm, _newTyp))) ->
                  let ppeOld = PPED.suffixifiedPPE ppedOld
                      ppeNew = PPED.suffixifiedPPE ppedNew
                      oldText = P.toPlain 80 $ P.syntaxToColor $ TermPrinter.prettyBindingForDiff ppeOld (HQ.fromName name) oldTerm
                      newText = P.toPlain 80 $ P.syntaxToColor $ TermPrinter.prettyBindingForDiff ppeNew (HQ.fromName name) newTerm
                      oldLines = Text.lines oldText
                      newLines = Text.lines newText
                      diffLines = Diff.getDiff oldLines newLines
                      renderDiffLine = \case
                        Diff.First line -> P.red $ P.text $ "- " <> line
                        Diff.Second line -> P.green $ P.text $ "+ " <> line
                        Diff.Both line _ -> P.text $ "  " <> line
                   in P.lines (map renderDiffLine diffLines)
              )
            & P.sepNonEmpty "\n"

    -- Render updated types with inline diff (removed lines in red, added lines in green)
    -- Use ppedOld for old types (so old refs resolve to names)
    -- Use ppedNew for new types (so new refs resolve to names)
    let renderUpdatedTypes :: Map Name ((TypeReferenceId, DD.Decl Symbol Ann), (TypeReferenceId, DD.Decl Symbol Ann)) -> Pretty
        renderUpdatedTypes types =
          types
            & Map.toList
            & sortAlphabeticallyOn (view _1)
            & map
              ( \(name, ((oldRefId, oldDecl), (newRefId, newDecl))) ->
                  let oldRef = Reference.fromId oldRefId
                      newRef = Reference.fromId newRefId
                      oldText =
                        P.toPlain 80 $
                          P.syntaxToColor $
                            DeclPrinter.prettyDecl ppedOld DeclPrinter.RenderUniqueTypeGuids'No oldRef (HQ.fromName name) oldDecl
                      newText =
                        P.toPlain 80 $
                          P.syntaxToColor $
                            DeclPrinter.prettyDecl ppedNew DeclPrinter.RenderUniqueTypeGuids'No newRef (HQ.fromName name) newDecl
                      oldLines = Text.lines oldText
                      newLines = Text.lines newText
                      diffLines = Diff.getDiff oldLines newLines
                      renderDiffLine = \case
                        Diff.First line -> P.red $ P.text $ "- " <> line
                        Diff.Second line -> P.green $ P.text $ "+ " <> line
                        Diff.Both line _ -> P.text $ "  " <> line
                   in P.lines (map renderDiffLine diffLines)
              )
            & P.sepNonEmpty "\n"

    let renderDependents :: DefnsF (Map Name) TermReferenceId TypeReferenceId -> Pretty
        renderDependents deps =
          let names = Map.keys deps.terms ++ Map.keys deps.types
           in if null names
                then mempty
                else
                  P.wrap "The following dependents would be retypechecked:"
                    <> P.newline
                    <> P.indentN 2 (P.lines (map prettyName (sortAlphabeticallyOn id names)))

    let hasNewDefns = not (Map.null newDefns.terms && Map.null newDefns.types)
        hasUpdatedDefns = not (Map.null updatedDefns.terms && Map.null updatedDefns.types)
        hasDependents = not (Map.null dependents.terms && Map.null dependents.types)

    pure $
      if not hasNewDefns && not hasUpdatedDefns
        then P.wrap "No changes to preview. The scratch file doesn't contain any new or updated definitions."
        else
          P.sepNonEmpty
            "\n\n"
            [ P.wrap "Preview of changes that would be made by `update`:",
              if hasNewDefns
                then
                  P.linesNonEmpty
                    [ P.wrap "New definitions:",
                      if Map.null newDefns.types then mempty else P.indentN 2 $ renderNewTypes newDefns.types,
                      if Map.null newDefns.terms then mempty else P.indentN 2 $ renderTerms newDefns.terms
                    ]
                else mempty,
              if hasUpdatedDefns
                then
                  P.linesNonEmpty
                    [ P.wrap "Updated definitions:",
                      if Map.null updatedDefns.types then mempty else P.indentN 2 $ renderUpdatedTypes updatedDefns.types,
                      if Map.null updatedDefns.terms then mempty else P.indentN 2 $ renderUpdatedTerms updatedDefns.terms
                    ]
                else mempty,
              if hasDependents
                then renderDependents dependents
                else mempty,
              -- For diff.update, show + (added) and - (deleted) instead of ~ (modified)
              -- since updated definitions show inline diffs with +/- lines
              case prettyAddUpdateDeleteLegend (hasNewDefns || hasUpdatedDefns) False hasUpdatedDefns of
                Just legend -> legend
                Nothing -> mempty,
              P.wrap $ "Run " <> IP.makeExample' IP.update <> " to apply these changes."
            ]
  StaleRun ppe main (endOfPath NEList.:| reversePath) inFile ->
    let path = reverse ((True, endOfPath) : map (False,) reversePath)
     in pure $
          P.wrap
            ( "Sorry, I don't want to run"
                <> prettyMain
                <> "because it depends on something that hasn't been committed to the codebase yet:"
            )
            <> P.newline
            <> ( path
                   & map (\(end, defn) -> prettyDefn defn <> prettyWhere end)
                   & (if inFile then ((prettyMain <> prettyWhere True) :) else id)
                   & List.foldl'
                     ( \(n, acc) defn ->
                         (n + 2, acc <> P.newline <> if n > 2 then P.indentN (n - 2) ("└ " <> defn) else P.indentN n defn)
                     )
                     (2, mempty)
                   & snd
               )
            <> P.newline
            <> P.newline
            <> P.wrap
              ( "You can"
                  <> IP.makeExample' IP.update
                  <> "to save and propagate these changes into your branch."
              )
            <> P.newline
            <> P.newline
            <> P.wrap
              ( "If you don't want that, you can run"
                  <> ( if inFile
                         then
                           let dependency = prettyDefn endOfPath
                            in IP.makeExample IP.editDependents [dependency]
                                 <> "to add all callers of"
                                 <> dependency
                         else
                           IP.makeExample IP.edit [prettyMain]
                             <> "to add"
                             <> prettyMain
                     )
                  <> "to the scratch file without performing an"
                  <> P.group (IP.makeExample' IP.update <> ".")
              )
            <> P.newline
            <> P.newline
            <> P.wrap
              ( "Then, you can try"
                  <> IP.makeExample IP.execute [prettyMain]
                  <> "again for an up-to-date result."
              )
    where
      prettyWhere :: Bool -> Pretty
      prettyWhere = \case
        True -> " (in file)"
        False -> " (in codebase)"

      prettyDefn :: Defn TermReference TypeReference -> Pretty
      prettyDefn =
        P.syntaxToColor . prettyHashQualified . \case
          TermDefn ref -> PPE.termName ppe (Referent.fromTermReference ref)
          TypeDefn ref -> PPE.typeName ppe ref

      prettyMain :: Pretty
      prettyMain =
        prettyName main
  InvalidCommentTarget msg -> pure (P.wrap $ "Comment failed, " <> P.text msg)
  CommentedSuccessfully -> pure $ P.bold "Done."
  CommentAborted -> pure (P.wrap "Comment aborted.")
  CommentFailed err -> pure (P.fatalCallout $ P.wrap $ "Comment failed, " <> P.text err)
  AuthorNameRequired ->
    pure $
      P.hang "Please configure your a display name for your user." $
        P.lines
          [ "You can do so with: ",
            IP.makeExampleNoBackticks IP.configSet ["author.name", "<your name>"]
          ]
  ConfigValueGet key value ->
    case value of
      Nothing ->
        pure $
          P.wrap $
            P.text (Config.keyToText key)
              <> " is unset"
      Just value ->
        pure $
          P.wrap $
            P.text (Config.keyToText key)
              <> " = "
              <> P.text ("\"" <> value <> "\"")
  WatchDisabled ->
    pure . P.warnCallout $
      P.wrap "I can only watch for changes in interactive sessions, which this isn't."
  WatchAddResult (Just canonPath) _originalPath ->
    pure . P.lines $
      [ P.wrap $
          "I'm now watching"
            <> P.blue (P.string canonPath)
            <> "for changes.",
        "",
        tip "Use `watches` to see all locations being watched."
      ]
  WatchAddResult Nothing originalPath ->
    pure . P.warnCallout $
      P.wrap $
        "When I tried to watch"
          <> P.group (P.blue (P.string originalPath) <> ",")
          <> "it didn't seem to exist."
  CantUpdateLib names ->
    pure (P.fatalCallout (modifyingLibNotAllowed names))
  where
    mergeFileLines :: MergeFileSize -> Pretty
    mergeFileLines size = P.group (P.shown size.lineCount <> if size.lineCount == 1 then " line" else " lines")

    -- What an agent (or person) needs to do next after an action left them on a temporary branch with a scratch file.
    scratchFileNextSteps :: ScratchFileHandoff -> [Pretty] -> Pretty
    scratchFileNextSteps handoff extra =
      P.lines $
        [ P.wrap $
            "You're now on a temporary branch,"
              <> P.group (prettyProjectBranchName handoff.temporaryBranch <> ",")
              <> "and the definitions to fix are in"
              <> P.group (prettyFilePath handoff.scratchFile <> "."),
          ""
        ]
          ++ foldMap (\paragraph -> [paragraph, ""]) extra
          ++ scratchFileCommands handoff
          ++ [ "",
               P.wrap $
                 P.backticked "update"
                   <> "saves the file's definitions into"
                   <> P.group (prettyProjectBranchName handoff.baseBranch <> ",")
                   <> "removes any definitions you deleted from the file, and deletes the temporary branch. To abandon the"
                   <> P.text handoff.action
                   <> "instead, run"
                   <> P.group (P.backticked "cancel" <> "."),
               "",
               P.wrap $
                 "Note: Definitions listed in the file don't exist in the branch until a successful"
                   <> P.group (P.backticked "update" <> ".")
             ]

    -- Edit the file, check it, then update: the commands to get out of a temporary branch.
    scratchFileCommands :: ScratchFileHandoff -> [Pretty]
    scratchFileCommands handoff =
      [ P.wrap $
          if handoff.loadFirst
            then "Edit the file, then run:"
            else "Edit the file until it compiles, then run:",
        ""
      ]
        ++ ( if handoff.loadFirst
               then
                 [ P.indentN 4 (prompt <> "load " <> P.group file),
                   "",
                   P.wrap $
                     "If"
                       <> P.backticked "load"
                       <> "reports errors, fix them and run it again. When the file loads with no errors, run:",
                   ""
                 ]
               else []
           )
        ++ [P.indentN 4 (prompt <> "update")]
      where
        file = prettyFilePath handoff.scratchFile
        prompt = P.string (Text.unpack (into @Text (ProjectAndBranch handoff.project handoff.temporaryBranch))) <> "> "

    modifyingLibNotAllowed :: (Foldable f) => f Name -> Pretty
    modifyingLibNotAllowed names =
      P.wrap "Your scratch file has edits to the following definitions:"
        <> P.newline
        <> P.newline
        <> P.indentN
          2
          ( names
              & Foldable.toList
              & List.sortBy Name.compareAlphabetical
              & map prettyName
              & P.lines
          )
        <> P.newline
        <> P.newline
        <> P.wrap "Modifying definitions in `lib` is not allowed."

prettyAddUpdateDeleteLegend :: Bool -> Bool -> Bool -> Maybe Pretty
prettyAddUpdateDeleteLegend existAdds existUpdates existDeletes
  | not existUpdates && not existDeletes = Nothing
  | otherwise =
      Just $
        mconcat
          ( List.intersperse
              ", "
              ( catMaybes
                  [ if existAdds then Just legendAdded else Nothing,
                    if existUpdates then Just legendModified else Nothing,
                    if existDeletes then Just legendDeleted else Nothing
                  ]
              )
          )
  where
    legendAdded = P.green "+" <> " (added)"
    legendModified = P.yellow "~" <> " (modified)"
    legendDeleted = P.red "-" <> " (deleted)"

prettyShareError :: ShareError -> Pretty
prettyShareError =
  P.fatalCallout . \case
    ShareErrorDownloadEntities err -> prettyDownloadEntitiesError err
    ShareErrorGetCausalHashByPath err -> prettyGetCausalHashByPathError err
    ShareErrorPull err -> prettyPullError err
    ShareErrorPullV2 err -> prettyPullV2Error err
    ShareErrorTransport err -> prettyTransportError err
    ShareErrorUploadEntities err -> prettyUploadEntitiesError err
    ShareExpectedSquashedHead -> "The server failed to provide a squashed branch head when requested. Please report this as a bug to the Unison team."

prettyDownloadEntitiesError :: Share.DownloadEntitiesError -> Pretty
prettyDownloadEntitiesError = \case
  Share.DownloadEntitiesNoReadPermission repoInfo -> noReadPermissionForRepo repoInfo
  Share.DownloadEntitiesInvalidRepoInfo err repoInfo -> invalidRepoInfo err repoInfo
  Share.DownloadEntitiesUserNotFound userHandle -> shareUserNotFound (Share.RepoInfo userHandle)
  Share.DownloadEntitiesProjectNotFound project -> shareProjectNotFound project
  Share.DownloadEntitiesEntityValidationFailure err -> prettyEntityValidationFailure err

prettyBranchRef :: SyncV2.BranchRef -> Pretty
prettyBranchRef (SyncV2.BranchRef txt) = P.blue (P.text txt)

prettyDownloadEntitiesErrorV2 :: SyncV2.DownloadEntitiesError -> Pretty
prettyDownloadEntitiesErrorV2 = \case
  SyncV2.DownloadEntitiesNoReadPermission branchRef -> prettyBranchRef branchRef
  SyncV2.DownloadEntitiesUserNotFound userHandle -> shareUserNotFound (Share.RepoInfo userHandle)
  SyncV2.DownloadEntitiesProjectNotFound project -> shareProjectNotFound project
  SyncV2.DownloadEntitiesEntityValidationFailure err -> prettyEntityValidationFailure err
  SyncV2.DownloadEntitiesInvalidBranchRef msg ref -> prettyInvalidBranchRef msg ref

prettyInvalidBranchRef :: Text -> SyncV2.BranchRef -> Pretty
prettyInvalidBranchRef msg (SyncV2.BranchRef txt) =
  P.wrap $
    "The server sent an invalid branch reference."
      <> "The error was:"
      <> P.text msg
      <> "The branch reference was:"
      <> P.text txt

prettyGetCausalHashByPathError :: Share.GetCausalHashByPathError -> Pretty
prettyGetCausalHashByPathError = \case
  Share.GetCausalHashByPathErrorNoReadPermission sharePath -> noReadPermissionForPath sharePath
  Share.GetCausalHashByPathErrorInvalidRepoInfo err repoInfo -> invalidRepoInfo err repoInfo
  Share.GetCausalHashByPathErrorUserNotFound repoInfo -> shareUserNotFound repoInfo

prettyPullError :: Share.PullError -> Pretty
prettyPullError = \case
  Share.PullError'DownloadEntities err -> prettyDownloadEntitiesError err
  Share.PullError'GetCausalHash err -> prettyGetCausalHashByPathError err
  Share.PullError'NoHistoryAtPath sharePath ->
    P.wrap $ P.text "The server didn't find anything at" <> prettySharePath sharePath

prettyPullV2Error :: SyncV2.PullError -> Pretty
prettyPullV2Error = \case
  SyncV2.PullError'DownloadEntities err -> prettyDownloadEntitiesErrorV2 err
  SyncV2.PullError'Sync syncErr -> prettySyncErrorV2 syncErr

prettySyncErrorV2 :: SyncV2.SyncError -> Pretty
prettySyncErrorV2 = \case
  SyncV2.SyncErrorExpectedResultNotInMain hash ->
    P.wrap $
      "The sync finished, but I'm missing an entity I expected."
        <> "The missing hash is:"
        <> prettyCausalHash hash
  SyncV2.SyncErrorDeserializationFailure failure ->
    P.wrap $
      "Failed to decode a response from the server."
        <> "The error was:"
        <> P.shown failure
  SyncV2.SyncErrorMissingInitialChunk ->
    P.wrap "The server didn't send the initial chunk of the response."
  SyncV2.SyncErrorMisplacedInitialChunk ->
    P.wrap "The server sent the initial chunk of the response in the wrong place."
  SyncV2.SyncErrorStreamFailure msg ->
    P.wrap $
      "Failed to stream data from the server."
        <> "The error was:"
        <> P.text msg
  SyncV2.SyncErrorUnsupportedVersion version ->
    P.wrap $
      "The server sent a response with an unsupported version."
        <> "The version was:"
        <> P.shown version

prettyUploadEntitiesError :: Share.UploadEntitiesError -> Pretty
prettyUploadEntitiesError = \case
  Share.UploadEntitiesError'EntityValidationFailure validationFailureErr -> prettyEntityValidationFailure validationFailureErr
  Share.UploadEntitiesError'HashMismatchForEntity (Share.HashMismatchForEntity {supplied, computed}) ->
    hashMismatchFromShare supplied computed
  Share.UploadEntitiesError'InvalidRepoInfo err repoInfo -> invalidRepoInfo err repoInfo
  Share.UploadEntitiesError'NeedDependencies dependencies -> needDependencies dependencies
  Share.UploadEntitiesError'NoWritePermission repoInfo -> noWritePermissionForRepo repoInfo
  Share.UploadEntitiesError'ProjectNotFound project -> shareProjectNotFound project
  Share.UploadEntitiesError'UserNotFound userHandle -> shareUserNotFound (Share.RepoInfo userHandle)

prettyEntityValidationFailure :: Share.EntityValidationError -> Pretty
prettyEntityValidationFailure = \case
  Share.EntityHashMismatch entityType (Share.HashMismatchForEntity {supplied, computed}) ->
    P.lines
      [ P.wrap $ "The hash associated with the given " <> prettyEntityType entityType <> " entity is incorrect.",
        "",
        P.wrap $ "The associated hash is: " <> prettyHash32 supplied,
        P.wrap $ "The computed hash is: " <> prettyHash32 computed,
        "",
        "Please create an issue and report this to the Unison team."
      ]
  Share.UnsupportedEntityType hash32 entityType ->
    P.lines
      [ P.wrap $ "The entity with hash " <> prettyHash32 hash32 <> " of type " <> prettyEntityType entityType <> " is not supported by your version of ucm.",
        P.wrap $ "Try upgrading to the latest version of ucm."
      ]
  Share.InvalidByteEncoding hash32 entityType msg ->
    P.lines
      [ P.wrap $ "Failed to decode a " <> prettyEntityType entityType <> " entity with the hash " <> prettyHash32 hash32 <> ".",
        "Please create an issue and report this to the Unison team",
        "",
        P.wrap $ "The error was: " <> P.text msg
      ]
  Share.HashResolutionFailure hash32 ->
    -- See https://github.com/unisonweb/unison/pull/4381#discussion_r1452652087 for discussion.
    P.lines
      [ P.wrap $ "Failed to resolve a referenced hash when validating the hash for " <> prettyHash32 hash32 <> ".",
        "Please create an issue and report this to the Unison team"
      ]
  where
    prettyEntityType = \case
      Share.TermComponentType -> "term component"
      Share.DeclComponentType -> "type component"
      Share.PatchType -> "patch"
      Share.PatchDiffType -> "patch diff"
      Share.NamespaceType -> "namespace"
      Share.NamespaceDiffType -> "namespace diff"
      Share.CausalType -> "causal"
      Share.TypeAliasComponentType -> "type alias component"

prettyTransportError :: Share.CodeserverTransportError -> Pretty
prettyTransportError = \case
  Share.DecodeFailure msg resp ->
    (P.lines . catMaybes)
      [ Just ("The server sent a response that we couldn't decode: " <> P.text msg),
        responseRequestId resp <&> \responseId -> P.newline <> "Request ID: " <> P.blue (P.text responseId)
      ]
  Share.Unauthenticated codeServerURL ->
    P.wrap . P.lines $
      [ "Authentication with this code server (" <> P.string (Servant.showBaseUrl codeServerURL) <> ") is missing or expired.",
        "Please run " <> makeExample' IP.authLogin <> "."
      ]
  Share.PermissionDenied msg -> P.hang "Permission denied:" (P.text msg)
  Share.UnreachableCodeserver codeServerURL ->
    P.lines $
      [ P.wrap $ "Unable to reach the code server hosted at:" <> P.string (Servant.showBaseUrl codeServerURL),
        "",
        P.wrap "Please check your network, ensure you've provided the correct location, or try again later."
      ]
  Share.RateLimitExceeded -> "Rate limit exceeded, please try again later."
  Share.Timeout -> "The code server timed-out when responding to your request. Please try again later or report an issue if the problem persists."
  Share.UnexpectedResponse resp ->
    unexpectedServerResponse resp
  Share.StreamingError err ->
    P.lines
      [ ("We encountered an error while streaming data from the code server: " <> P.text err),
        P.red (P.text err)
      ]

unexpectedServerResponse :: Servant.ResponseF LazyByteString.ByteString -> Pretty
unexpectedServerResponse resp =
  (P.lines . catMaybes)
    [ Just
        ( "I received an unexpected status code from the server: "
            <> P.red (P.shown (Http.statusCode (Servant.responseStatusCode resp)))
        ),
      let body = Text.decodeUtf8 (LazyByteString.toStrict (Servant.responseBody resp))
       in if Text.null body then Nothing else Just (P.newline <> "Response body: " <> P.text body),
      responseRequestId resp <&> \responseId -> P.newline <> "Request ID: " <> P.blue (P.text responseId)
    ]

-- | Dig the request id out of a response header.
responseRequestId :: Servant.Response -> Maybe Text
responseRequestId =
  fmap Text.decodeUtf8 . List.lookup "X-RequestId" . Foldable.toList @Seq . Servant.responseHeaders

prettyEntityType :: Share.EntityType -> Pretty
prettyEntityType = \case
  Share.TermComponentType -> "term component"
  Share.DeclComponentType -> "type component"
  Share.PatchType -> "patch"
  Share.PatchDiffType -> "patch diff"
  Share.NamespaceType -> "namespace"
  Share.NamespaceDiffType -> "namespace diff"
  Share.CausalType -> "causal"
  Share.TypeAliasComponentType -> "type alias component"

invalidRepoInfo :: Text -> Share.RepoInfo -> Pretty
invalidRepoInfo err repoInfo =
  P.lines
    [ P.wrap $
        "The server doesn't recognize the codebase path UCM provided. This is probably a bug in UCM.",
      P.text "",
      P.text "The invalid path is:\n"
        <> P.indentN 2 (P.text (Share.unRepoInfo repoInfo)),
      P.text err
    ]

hashMismatchFromShare :: Hash32 -> Hash32 -> Pretty
hashMismatchFromShare supplied computed =
  P.lines
    [ P.wrap "Uh oh, Share double-checked the hash of something you're uploading and it didn't match.",
      P.wrap "Don't worry, you didn't do anything wrong, this is a bug in UCM, please report it and we'll do our best to sort it out 🤞",
      reportBugURL,
      "",
      "Please include the following information in your report:",
      P.wrap $ "The hash provided by your UCM is: " <> prettyHash32 supplied,
      P.wrap $ "The hash computed by Share is: " <> prettyHash32 computed
    ]

pushPublicNote :: InputPattern -> Text -> [Text] -> Pretty
pushPublicNote cmd uname ys =
  let msg =
        mconcat
          [ "Unison Share currently only supports sharing public code. ",
            "This is done by hosting code in a public namespace under your handle.",
            "It looks like you were trying to push directly to the" <> P.backticked (P.text uname),
            "handle. Try nesting under `public` like so: "
          ]
      pushCommand = IP.makeExampleNoBackticks cmd [prettySharePath exPath]
      exPath = Share.Path (uname NEList.:| "public" : ys)
   in P.lines
        [ P.wrap msg,
          "",
          P.indentN 4 pushCommand
        ]

needDependencies :: Share.NeedDependencies Hash32 -> Pretty
needDependencies (Share.NeedDependencies hashes) =
  -- maybe todo: stuff in all the args to CheckAndSetPush
  P.lines
    [ P.wrap
        ( P.text "The server was expecting to have received some stuff from UCM during that last command, but claims to have not received it."
            <> P.text "(This is probably a bug in UCM.)"
        ),
      P.text "",
      P.text "The hashes it expected are:\n"
        <> P.indentN 2 (P.lines (map prettyHash32 (toList hashes)))
    ]

noReadPermissionForPath :: Share.Path -> Pretty
noReadPermissionForPath sharePath =
  P.wrap $ P.text "The server said you don't have permission to read" <> P.group (prettySharePath sharePath <> ".")

noReadPermissionForRepo :: Share.RepoInfo -> Pretty
noReadPermissionForRepo repoInfo =
  P.wrap $ P.text "The server said you don't have permission to read" <> P.group (prettyRepoInfo repoInfo <> ".")

noWritePermissionForPath :: Share.Path -> Pretty
noWritePermissionForPath sharePath =
  case Share.pathSegments sharePath of
    _ NEList.:| "public" : _ -> P.wrap $ P.text "The server said you don't have permission to write" <> P.group (prettySharePath sharePath <> ".")
    uname NEList.:| ys -> pushPublicNote IP.pushCreate uname ys

noWritePermissionForRepo :: Share.RepoInfo -> Pretty
noWritePermissionForRepo repoInfo =
  P.wrap $ P.text "The server said you don't have permission to write" <> P.group (prettyRepoInfo repoInfo <> ".")

notFastForward :: Share.Path -> Pretty
notFastForward path =
  P.lines $
    [ P.wrap $
        "There are some changes at" <> prettySharePath path <> "that aren't in the history you pushed.",
      "",
      P.wrap $
        "If you're sure you got the right paths, try"
          <> pull
          <> "to merge these changes locally, then"
          <> push
          <> "again."
    ]
  where
    push = P.group . P.backticked . IP.patternName $ IP.push
    pull = P.group . P.backticked . IP.patternName $ IP.pull

shareProjectNotFound :: Text -> Pretty
shareProjectNotFound projectShortHand =
  P.lines
    [ P.wrap $
        "This project does not exist: " <> P.text projectShortHand
    ]

shareUserNotFound :: Share.RepoInfo -> Pretty
shareUserNotFound repoInfo =
  P.wrap ("User" <> prettyRepoInfo repoInfo <> "does not exist.")

formatMissingStuff ::
  (Show tm, Show typ) =>
  [(HQ.HashQualified Name, tm)] ->
  [(HQ.HashQualified Name, typ)] ->
  Pretty
formatMissingStuff terms types =
  ( Monoid.unlessM (null terms) . P.fatalCallout $
      P.wrap "The following terms have a missing or corrupted type signature:"
        <> "\n\n"
        <> P.column2 [(P.syntaxToColor $ prettyHashQualified name, fromString (show ref)) | (name, ref) <- terms]
  )
    <> ( Monoid.unlessM (null types) . P.fatalCallout $
           P.wrap "The following types weren't found in the codebase:"
             <> "\n\n"
             <> P.column2 [(P.syntaxToColor $ prettyHashQualified name, fromString (show ref)) | (name, ref) <- types]
       )

displayOutputRewrittenFile :: (Var v) => FilePath -> Maybe FilePath -> [v] -> IO Pretty
displayOutputRewrittenFile _fp _backup [] =
  pure "😶️ I couldn't find any definitions that these rewrites match."
displayOutputRewrittenFile fp backup vs = do
  let modifiedDefs = P.sep " " (P.blue . prettyVar <$> vs)
  pure $
    P.callout "☝️" . P.lines $
      [ P.wrap $ "I found and replaced matches in these definitions: " <> modifiedDefs,
        "",
        P.wrap case backup of
          Nothing ->
            "The rewritten definitions are in"
              <> P.backticked' (fromString fp) "."
              <> "Review them, typecheck that file with"
              <> IP.makeExample IP.load [fromString fp]
              <> "and run"
              <> IP.makeExample' IP.update
              <> "when you are done."
          Just previous ->
            "I rewrote"
              <> P.backticked (fromString fp)
              <> "in place; the version before is saved as"
              <> P.backticked' (fromString previous) "."
              <> "Review the file, typecheck it with"
              <> IP.makeExample IP.load [fromString fp]
              <> "and run"
              <> IP.makeExample' IP.update
              <> "when you are done."
      ]

displayDefinitions' ::
  (Var v) =>
  (Ord a1) =>
  PPED.PrettyPrintEnvDecl ->
  Map Reference.Reference (DisplayObject () (DD.Decl v a1)) ->
  Map Reference.Reference (DisplayObject (Type v a1) (Term v a1)) ->
  Pretty
displayDefinitions' ppe0 types terms = P.syntaxToColor $ P.sep "\n\n" (prettyTypes <> prettyTerms)
  where
    ppeBody r = PPE.declarationPPE ppe0 r
    ppeDecl = PPED.unsuffixifiedPPE ppe0
    prettyTerms =
      map go . Map.toList
      -- sort by name
      $
        Map.mapKeys (first (PPE.termName ppeDecl . Referent.Ref) . dupe) terms
    prettyTypes =
      map go2 . Map.toList $
        Map.mapKeys (first (PPE.typeName ppeDecl) . dupe) types
    go ((n, r), dt) =
      case dt of
        MissingObject r -> missing n r
        BuiltinObject typ ->
          P.hang
            ("builtin " <> prettyHashQualified n <> " :")
            (TypePrinter.prettySyntax (ppeBody r) typ)
        UserObject tm -> TermPrinter.prettyBinding (ppeBody r) n tm
    go2 ((n, r), dt) =
      case dt of
        MissingObject r -> missing n r
        BuiltinObject _ -> builtin n
        UserObject decl -> DeclPrinter.prettyDecl ppe0 DeclPrinter.RenderUniqueTypeGuids'No r n decl
    builtin n = P.wrap $ "--" <> prettyHashQualified n <> " is built-in."
    missing n r =
      P.wrap
        ( "-- The name "
            <> prettyHashQualified n
            <> " is assigned to the "
            <> "reference "
            <> fromString (show r ++ ",")
            <> "which is missing from the codebase."
        )
        <> P.newline
        <> tip "You might need to repair the codebase manually."

displayRendered :: Maybe FilePath -> Pretty -> IO Pretty
displayRendered outputLoc pp =
  pure $ maybe pp scratchMessage outputLoc
  where
    scratchMessage path =
      P.callout "☝️" $
        P.lines
          [ P.wrap $ "I added this to the top of " <> fromString path,
            "",
            P.indentN 2 pp
          ]

displayTestResults ::
  Bool -> -- whether to show the tip
  [(HQ.HashQualified Name, [Text])] ->
  [(HQ.HashQualified Name, [Text])] ->
  Pretty
displayTestResults showTip oks fails =
  let name = P.text . HQ.toText
      okMsg =
        if null oks
          then mempty
          else
            P.indentN 2 $
              P.numberedColumn2ListFrom 0 [(name r, P.lines $ P.green . ("  ◉ " <>) . P.text <$> msgs) | (r, msgs) <- oks]
      okSummary =
        if null oks
          then mempty
          else "✅ " <> P.bold (P.num (sum $ fmap (length . snd) oks)) <> P.green " test(s) passing"
      failMsg =
        if null fails
          then mempty
          else
            P.indentN 2 $
              P.numberedColumn2ListFrom
                (length oks)
                [(name r, P.lines $ P.red . ("  ✗ " <>) . P.text <$> msgs) | (r, msgs) <- fails]
      failSummary =
        if null fails
          then mempty
          else "🚫 " <> P.bold (P.num (sum $ fmap (length . snd) fails)) <> P.red " test(s) failing"
      tipMsg =
        if not showTip || (null oks && null fails)
          then mempty
          else tip $ "Use " <> P.blue "view 1" <> "to view the source of a test."
   in if null oks && null fails
        then "😶 No tests available."
        else
          P.sep "\n\n" . P.nonEmpty $
            [ okMsg,
              failMsg,
              P.sep ", " . P.nonEmpty $ [failSummary, okSummary],
              tipMsg
            ]

unsafePrettyTermResultSig' ::
  (Var v) =>
  PPE.PrettyPrintEnv ->
  SR'.TermResult' v a ->
  Pretty
unsafePrettyTermResultSig' ppe = \case
  SR'.TermResult' name (Just typ) r _aliases ->
    head (TypePrinter.prettySignaturesCT ppe [(r, name, typ)])
  _ -> error "Don't pass Nothing"

renderNameConflicts :: Int -> Names -> Numbered Pretty
renderNameConflicts hashLen conflictedNames = do
  let conflictedTypeNames :: Map Name [HQ.HashQualified Name]
      conflictedTypeNames =
        conflictedNames
          & Names.types
          & R.domain
          & Map.mapWithKey \name -> map (HQ.take hashLen . HQ.HashQualified name . Reference.toShortHash) . Set.toList
  let conflictedTermNames :: Map Name [HQ.HashQualified Name]
      conflictedTermNames =
        conflictedNames
          & Names.terms
          & R.domain
          & Map.mapWithKey \name -> map (HQ.take hashLen . HQ.HashQualified name . Referent.toShortHash) . Set.toList
  let allConflictedNames :: [Name]
      allConflictedNames = Set.toList (Map.keysSet conflictedTermNames <> Map.keysSet conflictedTypeNames)
  prettyConflictedTypes <- showConflictedNames "type" conflictedTypeNames
  prettyConflictedTerms <- showConflictedNames "term" conflictedTermNames
  pure $
    Monoid.unlessM (null allConflictedNames) $
      P.callout "❓" . P.linesSpaced . P.nonEmpty $
        [ prettyConflictedTypes,
          prettyConflictedTerms,
          tip $
            "Use "
              <> makeExample'
                ( if (not . null) conflictedTypeNames
                    then IP.renameType
                    else IP.renameTerm
                )
              <> " or "
              <> makeExample'
                ( if (not . null) conflictedTypeNames
                    then IP.deleteTypeForce
                    else IP.deleteTermForce
                )
              <> "to resolve the conflicts."
        ]
  where
    showConflictedNames :: Pretty -> Map Name [HQ.HashQualified Name] -> Numbered Pretty
    showConflictedNames thingKind conflictedNames =
      P.linesSpaced <$> do
        for (Map.toList conflictedNames) \(name, hashes) -> do
          prettyConflicts <- for hashes \hash -> do
            n <- addNumberedArg $ SA.HashQualified hash
            pure $ formatNum n <> (P.blue . P.syntaxToColor . prettyHashQualified $ hash)
          pure $
            P.wrap
              ( "The "
                  <> thingKind
                  <> " "
                  <> P.green (prettyName name)
                  <> " has conflicting definitions:"
              )
              <> P.newline
              <> P.newline
              <> P.indentN 2 (P.lines prettyConflicts)

type Numbered = State.State (Int, Seq.Seq StructuredArgument)

addNumberedArg :: StructuredArgument -> Numbered Int
addNumberedArg s = do
  (n, args) <- State.get
  let !n' = n + 1
  State.put (n', args Seq.|> s)
  pure n'

formatNum :: Int -> Pretty
formatNum n = P.string (show n <> ". ")

runNumbered :: Numbered a -> (a, NumberedArgs)
runNumbered m =
  let (a, (_, args)) = State.runState m (0, mempty)
   in (a, Foldable.toList args)

handleTodoOutput :: TodoOutput -> Numbered Pretty
handleTodoOutput todo
  | todoOutputIsEmpty todo = pure "You have no pending todo items. Good work! ✅"
  | otherwise = do
      prettyDependentsOfTodo <- do
        if Set.null todo.dependentsOfTodo
          then pure mempty
          else do
            terms <-
              for (Set.toList todo.dependentsOfTodo) \term -> do
                n <- addNumberedArg (SA.HashQualified (HQ.HashOnly (Reference.idToShortHash term)))
                let name =
                      term
                        & Referent.fromTermReferenceId
                        & PPE.termName todo.ppe.suffixifiedPPE
                        & prettyHashQualified
                        & P.syntaxToColor
                pure (formatNum n <> name)
            pure $
              P.wrap "These terms call `todo`:"
                <> P.newline
                <> P.newline
                <> P.indentN 2 (P.lines terms)

      prettyDirectTermDependenciesWithoutNames <- do
        if Set.null todo.directDependenciesWithoutNames.terms
          then pure mempty
          else do
            terms <-
              for (Set.toList todo.directDependenciesWithoutNames.terms) \term -> do
                n <- addNumberedArg (SA.HashQualified (HQ.HashOnly (Reference.toShortHash term)))
                pure (formatNum n <> P.syntaxToColor (prettyReference todo.hashLen term))
            pure $
              P.wrap "These terms do not have any names in the current namespace:"
                <> P.newline
                <> P.newline
                <> P.indentN 2 (P.lines terms)

      prettyDirectTypeDependenciesWithoutNames <- do
        if Set.null todo.directDependenciesWithoutNames.types
          then pure mempty
          else do
            types <-
              for (Set.toList todo.directDependenciesWithoutNames.types) \typ -> do
                n <- addNumberedArg (SA.HashQualified (HQ.HashOnly (Reference.toShortHash typ)))
                pure (formatNum n <> P.syntaxToColor (prettyReference todo.hashLen typ))
            pure $
              P.wrap "These types do not have any names in the current namespace:"
                <> P.newline
                <> P.newline
                <> P.indentN 2 (P.lines types)

      prettyConflicts <-
        if todo.nameConflicts == mempty
          then pure mempty
          else renderNameConflicts todo.hashLen todo.nameConflicts

      let prettyDefnsInLib =
            if todo.defnsInLib
              then
                P.wrap $
                  -- Note [DefnsInLibMessage] If you change this, also change the other similar one
                  "There's a type or term at the top level of the `lib` namespace, where I only expect to find"
                    <> "subnamespaces representing library dependencies. Please move or remove it."
              else mempty

      prettyConstructorAliases <-
        let -- We want to filter out constructor aliases whose types are part of a "nested decl alias" problem, because
            -- otherwise we'd essentially be reporting those issues twice.
            --
            -- That is, if we have two nested aliases like
            --
            --   Foo = #XYZ
            --   Foo.Bar = #XYZ#0
            --
            --   Foo.inner.Alias = #XYZ
            --   Foo.inner.Alias.Constructor = #XYZ#0
            --
            -- then we'd prefer to say "oh no Foo and Foo.inner.Alias are aliases" but *not* additionally say "oh no
            -- Foo.Bar and Foo.inner.Alias.Constructor are aliases".
            notNestedDeclAlias (typeName, _, _) =
              foldr
                (\(short, long) acc -> typeName /= short && typeName /= long && acc)
                True
                (maybe [] (view #nestedDeclAliases) todo.incoherentDeclReasons)
         in case filter notNestedDeclAlias (maybe [] (view #constructorAliases) todo.incoherentDeclReasons) of
              [] -> pure mempty
              aliases -> do
                things <-
                  for aliases \(typeName, conName1, conName2) -> do
                    n1 <- addNumberedArg (SA.Name conName1)
                    n2 <- addNumberedArg (SA.Name conName2)
                    pure (typeName, formatNum n1 <> prettyName conName1, formatNum n2 <> prettyName conName2)
                pure $
                  things
                    & map
                      ( \(typeName, prettyCon1, prettyCon2) ->
                          -- Note [ConstructorAliasMessage] If you change this, also change the other similar ones
                          P.wrap ("The type" <> prettyName typeName <> "has a constructor with multiple names.")
                            <> P.newline
                            <> P.newline
                            <> P.indentN 2 (P.lines [prettyCon1, prettyCon2])
                            <> P.newline
                            <> P.newline
                            <> P.wrap "Please delete all but one name for each constructor."
                      )
                    & P.sep "\n\n"

      prettyMissingConstructorNames <-
        case NEList.nonEmpty (maybe [] (view #missingConstructorNames) todo.incoherentDeclReasons) of
          Nothing -> pure mempty
          Just types0 -> do
            stuff <-
              for types0 \typ -> do
                n <- addNumberedArg (SA.Name typ)
                pure (n, typ)
            -- Note [MissingConstructorNameMessage] If you change this, also change the other similar ones
            pure $
              P.wrap
                "These types have some constructors with missing names."
                <> P.newline
                <> P.newline
                <> P.indentN 2 (P.lines (fmap (\(n, typ) -> formatNum n <> prettyName typ) stuff))
                <> P.newline
                <> P.newline
                <> P.wrap
                  ( "You can use"
                      <> IP.makeExample
                        IP.view
                        [ let firstNum = fst (NEList.head stuff)
                              lastNum = fst (NEList.last stuff)
                           in if firstNum == lastNum
                                then P.string (show firstNum)
                                else P.string (show firstNum) <> "-" <> P.string (show lastNum)
                        ]
                      <> "and"
                      <> IP.makeExample IP.aliasTerm ["<hash>", "<TypeName>.<ConstructorName>"]
                      <> "to give names to each unnamed constructor."
                  )

      prettyNestedDeclAliases <-
        case maybe [] (view #nestedDeclAliases) todo.incoherentDeclReasons of
          [] -> pure mempty
          aliases0 -> do
            aliases1 <-
              for aliases0 \(short, long) -> do
                n1 <- addNumberedArg (SA.Name short)
                n2 <- addNumberedArg (SA.Name long)
                pure (formatNum n1 <> prettyName short, formatNum n2 <> prettyName long)
            -- Note [NestedDeclAliasMessage] If you change this, also change the other similar ones
            pure $
              aliases1
                & map
                  ( \(short, long) ->
                      P.wrap
                        ( "These types are aliases, but one is nested under the other. Please separate them or delete"
                            <> "one copy."
                        )
                        <> P.newline
                        <> P.newline
                        <> P.indentN 2 (P.lines [short, long])
                  )
                & P.sep "\n\n"

      prettyStrayConstructors <-
        case maybe [] (view #strayConstructors) todo.incoherentDeclReasons of
          [] -> pure mempty
          constructors -> do
            nums <-
              for constructors \(_typeRef, constructor) -> do
                addNumberedArg (SA.Name constructor)
            -- Note [StrayConstructorMessage] If you change this, also change the other similar ones
            pure $
              P.wrap "These constructors are not nested beneath their corresponding type names:"
                <> P.newline
                <> P.newline
                <> P.indentN
                  2
                  ( P.lines
                      ( zipWith
                          (\n (_typeRef, constructor) -> formatNum n <> prettyName constructor)
                          nums
                          constructors
                      )
                  )
                <> P.newline
                <> P.newline
                <> P.wrap
                  ( "For each one, please either use"
                      <> IP.makeExample' IP.moveAll
                      <> "to move if, or if it's an extra copy, you can simply"
                      <> IP.makeExample' IP.delete
                      <> "it."
                  )

      (pure . P.sep "\n\n" . P.nonEmpty)
        [ prettyDependentsOfTodo,
          prettyDirectTermDependenciesWithoutNames,
          prettyDirectTypeDependenciesWithoutNames,
          prettyConflicts,
          prettyDefnsInLib,
          prettyConstructorAliases,
          prettyMissingConstructorNames,
          prettyNestedDeclAliases,
          prettyStrayConstructors
        ]

listOfDefinitions ::
  (Var v) => Input.FindScope -> PPE.PrettyPrintEnv -> E.ListDetailed -> [SR'.SearchResult' v a] -> IO Pretty
listOfDefinitions fscope ppe detailed results =
  pure $ listOfDefinitions' fscope ppe detailed results

listOfNames :: String -> Int -> [(Reference, [HQ'.HashQualified Name])] -> [(Referent, [HQ'.HashQualified Name])] -> IO Pretty
listOfNames namesQuery len types terms = do
  if null types && null terms
    then
      pure
        . P.sepNonEmpty "\n"
        $ [ P.red prettyQuery,
            P.string "😶",
            P.wrap "I couldn't find anything by that name."
          ]
    else
      pure . P.sepNonEmpty "\n" $
        [ P.green prettyQuery,
          makeTable prettyRows
        ]
  where
    prettyQuery = P.singleQuoted' (P.string namesQuery) ":"

    makeTable =
      P.column3Header "Hash" "Kind" "Names"

    prettyRows = makePrettyRows $ List.sortBy compareRows rows
    makePrettyRows =
      fmap
        ( \(ref, kind, hqs) ->
            ( P.syntaxToColor ref,
              P.blue kind,
              P.group $
                P.commas $
                  P.bold . P.syntaxToColor . prettyHashQualified'
                    <$> hqs
            )
        )

    -- Compare rows by their list of names, first by comparing each name in the list
    -- then by the length of the list of they share the same prefix
    compareRows :: (a, b, [HQ'.HashQualified Name]) -> (a, b, [HQ'.HashQualified Name]) -> Ordering
    compareRows (_, _, hqs1) (_, _, hqs2) =
      Name.compareAlphabetical hqs1 hqs2 <> comparing length hqs1 hqs2

    rows = termRows terms ++ typeRows types

    termRows terms =
      makeSortedRow "Term" <$> prettyTerms
      where
        prettyTerms = terms & over (mapped . _1) (prettyReferent len)

    typeRows types =
      makeSortedRow "Type" <$> prettyTypes
      where
        prettyTypes = types & over (mapped . _1) (prettyReference len)

    makeSortedRow kind (ref, hqs) =
      ( ref,
        kind,
        List.sortBy Name.compareAlphabetical hqs
      )

data ShowNumbers = ShowNumbers | HideNumbers

-- | `ppe` is just for rendering type signatures
--   `oldPath, newPath :: Path.Absolute` are just for producing fully-qualified
--                                       numbered args
showDiffNamespace ::
  forall v.
  (Var v) =>
  ShowNumbers ->
  PPE.PrettyPrintEnv ->
  Input.AbsBranchId ->
  Input.AbsBranchId ->
  OBD.BranchDiffOutput v Ann ->
  (Pretty, NumberedArgs)
showDiffNamespace _ _ _ _ diffOutput
  | OBD.isEmpty diffOutput =
      ("The namespaces are identical.", mempty)
showDiffNamespace sn ppe oldPath newPath OBD.BranchDiffOutput {..} =
  (P.sepNonEmpty "\n\n" p, toList args)
  where
    (p, (menuSize, args)) =
      (`State.runState` (0 :: Int, Seq.empty)) $
        sequence
          [ if (not . null) newTypeConflicts
              || (not . null) newTermConflicts
              then do
                prettyUpdatedTypes :: [Pretty] <- traverse prettyUpdateType newTypeConflicts
                prettyUpdatedTerms :: [Pretty] <- traverse prettyUpdateTerm newTermConflicts
                pure $
                  P.sepNonEmpty
                    "\n\n"
                    [ P.red "New name conflicts:",
                      P.indentN 2 . P.sepNonEmpty "\n\n" $ prettyUpdatedTypes <> prettyUpdatedTerms
                    ]
              else pure mempty,
            if (not . null) resolvedTypeConflicts
              || (not . null) resolvedTermConflicts
              then do
                prettyUpdatedTypes :: [Pretty] <- traverse prettyUpdateType resolvedTypeConflicts
                prettyUpdatedTerms :: [Pretty] <- traverse prettyUpdateTerm resolvedTermConflicts
                pure $
                  P.sepNonEmpty
                    "\n\n"
                    [ P.bold "Resolved name conflicts:",
                      P.indentN 2 . P.sepNonEmpty "\n\n" $ prettyUpdatedTypes <> prettyUpdatedTerms
                    ]
              else pure mempty,
            if (not . null) updatedTypes
              || (not . null) updatedTerms
              then do
                prettyUpdatedTypes :: [Pretty] <- traverse prettyUpdateType updatedTypes
                prettyUpdatedTerms :: [Pretty] <- traverse prettyUpdateTerm updatedTerms
                pure $
                  P.sepNonEmpty
                    "\n\n"
                    [ P.bold "Updates:",
                      P.indentNonEmptyN 2 . P.sepNonEmpty "\n\n" $ prettyUpdatedTypes <> prettyUpdatedTerms
                    ]
              else pure mempty,
            if (not . null) addedTypes
              || (not . null) addedTerms
              then do
                prettyAddedTypes :: Pretty <- prettyAddTypes addedTypes
                prettyAddedTerms :: Pretty <- prettyAddTerms addedTerms
                pure $
                  P.sepNonEmpty
                    "\n\n"
                    [ P.bold "Added definitions:",
                      P.indentNonEmptyN 2 $ P.linesNonEmpty [prettyAddedTypes, prettyAddedTerms]
                    ]
              else pure mempty,
            if (not . null) removedTypes
              || (not . null) removedTerms
              then do
                prettyRemovedTypes :: Pretty <- prettyRemoveTypes removedTypes
                prettyRemovedTerms :: Pretty <- prettyRemoveTerms removedTerms
                pure $
                  P.sepNonEmpty
                    "\n\n"
                    [ P.bold "Removed definitions:",
                      P.indentN 2 $
                        P.linesNonEmpty
                          [ prettyRemovedTypes,
                            prettyRemovedTerms
                          ]
                    ]
              else pure mempty,
            if (not . null) renamedTypes
              || (not . null) renamedTerms
              then do
                results <- prettyRenameGroups renamedTypes renamedTerms
                pure $
                  P.sepNonEmpty
                    "\n\n"
                    [ P.bold "Name changes:",
                      P.indentN 2 . P.sepNonEmpty "\n\n" $ results
                    ]
              else -- todo: change separator to just '\n' here if all the results are 1 to 1
                pure mempty
          ]

    {- new implementation
      23. X  ┐  =>  (added)   24. X'
      25. X2 ┘      (removed) 26. X2
    -}
    prettyRenameGroups ::
      [OBD.RenameTypeDisplay v a] ->
      [OBD.RenameTermDisplay v a] ->
      Numbered [Pretty]
    prettyRenameGroups types terms =
      (<>)
        <$> traverse
          (prettyGroup . (over (_1 . _1) Referent.Ref))
          (types `zip` [0 ..])
        <*> traverse prettyGroup (terms `zip` [length types ..])
      where
        leftNamePad :: P.Width =
          foldl1' max $
            map
              (foldl1' max . map (P.Width . HQ'.nameLength Name.toText) . toList . view _3)
              terms
              <> map
                (foldl1' max . map (P.Width . HQ'.nameLength Name.toText) . toList . view _3)
                types
        prettyGroup ::
          ( (Referent, b, Set (HQ'.HashQualified Name), Set (HQ'.HashQualified Name)),
            Int
          ) ->
          Numbered Pretty
        prettyGroup ((r, _, olds, news), i) =
          let -- [ "peach  ┐"
              -- , "peach' ┘"]
              olds' :: [Numbered Pretty] =
                let olds0 = List.sortBy Name.compareAlphabetical (Set.toList olds)
                 in map (\(oldhq, oldp) -> numHQ' oldPath oldhq r <&> (\n -> n <> " " <> oldp))
                      . zip olds0
                      . P.boxRight
                      . map (P.rightPad leftNamePad . phq')
                      $ olds0

              added' = toList $ Set.difference news olds
              removed' = toList $ Set.difference olds news
              -- [ "(added)   24. X'"
              -- , "(removed) 26. X2"
              -- ]

              news' :: [Numbered Pretty] =
                map (number addedLabel) added' ++ map (number removedLabel) removed'
                where
                  addedLabel = "(added)"
                  removedLabel = "(removed)"
                  number label name =
                    numHQ' newPath name r
                      <&> (\num -> num <> " " <> phq' name <> " " <> label)

              buildTable :: [Numbered Pretty] -> [Numbered Pretty] -> Numbered Pretty
              buildTable lefts rights =
                let hlefts =
                      if i == 0
                        then pure (P.bold "Original") : lefts
                        else lefts
                    hrights = if i == 0 then pure (P.bold "Changes") : rights else rights
                 in P.column2UnzippedM @Numbered mempty hlefts hrights
           in buildTable olds' news'

    prettyUpdateType :: OBD.UpdateTypeDisplay v a -> Numbered Pretty
    {-
       1. ability Foo#pqr x y
          2. - AllRightsReserved : License
          3. + MIT               : License
       4. ability Foo#abc
          5. - apiDocs : License
          6. + MIT     : License
    -}
    prettyUpdateType (OBD.UpdateTypeDisplay Nothing mdUps) =
      P.column2 <$> traverse (mdTypeLine newPath) mdUps
    {-
        1. ┌ ability Foo#pqr x y
        2. └ ability Foo#xyz a b
           ⧩
        4. ┌ ability Foo#abc
           │  5. - apiDocs : Doc
           │  6. + MIT     : License
        7. └ ability Foo#def
              8. - apiDocs : Doc
              9. + MIT     : License

        1. ┌ foo#abc : Nat -> Nat -> Poop
        2. └ foo#xyz : Nat
           ↓
        4. foo	 : Poop
             5. + foo.docs : Doc
    -}
    prettyUpdateType (OBD.UpdateTypeDisplay (Just olds) news) =
      do
        olds <- traverse (mdTypeLine oldPath) [OBD.TypeDisplay name r decl | (name, r, decl) <- olds]
        news <- traverse (mdTypeLine newPath) news
        let (oldnums, olddatas) = unzip olds
        let (newnums, newdatas) = unzip news
        pure . P.column2 $
          zip
            (oldnums <> [""] <> newnums)
            (P.boxLeft olddatas <> [downArrow] <> P.boxLeft newdatas)

    {-
    13. ┌ability Yyz
    14. └ability copies.Yyz
    -}
    prettyAddTypes :: forall a. [OBD.AddedTypeDisplay v a] -> Numbered Pretty
    prettyAddTypes = fmap P.lines . traverse prettyGroup
      where
        prettyGroup :: OBD.AddedTypeDisplay v a -> Numbered Pretty
        prettyGroup (hqs, r, odecl) = do
          pairs <- traverse (prettyLine r odecl) hqs
          let (nums, decls) = unzip pairs
          let boxLeft = case hqs of
                _ : _ : _ -> P.boxLeft
                _ -> id
          pure . P.column2 $ zip nums (boxLeft decls)
        prettyLine :: Reference -> Maybe (DD.DeclOrBuiltin v a) -> HQ'.HashQualified Name -> Numbered (Pretty, Pretty)
        prettyLine r odecl hq = do
          n <- numHQ' newPath hq (Referent.Ref r)
          pure . (n,) $ prettyDecl hq odecl

    prettyAddTerms :: forall a. [OBD.AddedTermDisplay v a] -> Numbered Pretty
    prettyAddTerms = fmap (P.column3 . mconcat) . traverse prettyGroup . reorderTerms
      where
        reorderTerms = sortOn (not . Referent.isConstructor . view _2)
        prettyGroup :: OBD.AddedTermDisplay v a -> Numbered [(Pretty, Pretty, Pretty)]
        prettyGroup (hqs, r, otype) = do
          pairs <- traverse (prettyLine r otype) hqs
          let (nums, names, decls) = unzip3 pairs
              boxLeft =
                case hqs of
                  _ : _ : _ -> P.boxLeft
                  _ -> id
          pure $ zip3 nums (boxLeft names) decls
        prettyLine ::
          Referent ->
          Maybe (Type v a) ->
          HQ'.HashQualified Name ->
          Numbered (Pretty, Pretty, Pretty)
        prettyLine r otype hq = do
          n <- numHQ' newPath hq r
          pure . (n,phq' hq,) $ ": " <> prettyType otype

    {-
     Removes:

       10. ┌ oldn'busted : Nat -> Nat -> Poop
       11. └ oldn'busted'
       12.  ability BadType
       13.  patch defunctThingy
    -}
    prettyRemoveTypes :: forall a. [OBD.RemovedTypeDisplay v a] -> Numbered Pretty
    prettyRemoveTypes = fmap P.lines . traverse prettyGroup
      where
        prettyGroup :: OBD.RemovedTypeDisplay v a -> Numbered Pretty
        prettyGroup (hqs, r, odecl) = do
          lines <- traverse (prettyLine r odecl) hqs
          let (nums, decls) = unzip lines
              boxLeft = case hqs of _ : _ : _ -> P.boxLeft; _ -> id
          pure . P.column2 $ zip nums (boxLeft decls)
        prettyLine :: Reference -> Maybe (DD.DeclOrBuiltin v a) -> HQ'.HashQualified Name -> Numbered (Pretty, Pretty)
        prettyLine r odecl hq = do
          n <- numHQ' newPath hq (Referent.Ref r)
          pure (n, prettyDecl hq odecl)

    prettyRemoveTerms :: forall a. [OBD.RemovedTermDisplay v a] -> Numbered Pretty
    prettyRemoveTerms = fmap (P.column3 . mconcat) . traverse prettyGroup . reorderTerms
      where
        reorderTerms = sortOn (not . Referent.isConstructor . view _2)
        prettyGroup :: OBD.RemovedTermDisplay v a -> Numbered [(Pretty, Pretty, Pretty)]
        prettyGroup ([], r, _) =
          error $ "trying to remove " <> show r <> " without any names."
        prettyGroup (hq1 : hqs, r, otype) = do
          line1 <- prettyLine1 r otype hq1
          lines <- traverse (prettyLine r) hqs
          let (nums, names, decls) = unzip3 (line1 : lines)
              boxLeft = case hqs of _ : _ -> P.boxLeft; _ -> id
          pure $ zip3 nums (boxLeft names) decls
        prettyLine1 r otype hq = do
          n <- numHQ' newPath hq r
          pure (n, phq' hq, ": " <> prettyType otype)
        prettyLine r hq = do
          n <- numHQ' newPath hq r
          pure (n, phq' hq, mempty)

    downArrow = P.bold "↓"
    mdTypeLine :: Input.AbsBranchId -> OBD.TypeDisplay v a -> Numbered (Pretty, Pretty)
    mdTypeLine p (OBD.TypeDisplay hq r odecl) = do
      n <- numHQ' p hq (Referent.Ref r)
      fmap ((n,) . P.linesNonEmpty) . sequence $
        [ pure $ prettyDecl hq odecl
        ]

    -- + 2. MIT               : License
    -- - 3. AllRightsReserved : License
    mdTermLine ::
      Input.AbsBranchId ->
      P.Width ->
      OBD.TermDisplay v a ->
      Numbered (Pretty, Pretty)
    mdTermLine p namesWidth (OBD.TermDisplay hq r otype) = do
      n <- numHQ' p hq r
      fmap ((n,) . P.linesNonEmpty)
        . sequence
        $ [ pure $ P.rightPad namesWidth (phq' hq) <> " : " <> prettyType otype
          ]

    prettyUpdateTerm :: OBD.UpdateTermDisplay v a -> Numbered Pretty
    prettyUpdateTerm (OBD.UpdateTermDisplay Nothing newTerms) =
      if null newTerms
        then error "Super invalid UpdateTermDisplay"
        else fmap P.column2 $ traverse (mdTermLine newPath namesWidth) newTerms
      where
        namesWidth = foldl1' max $ fmap (P.Width . HQ'.nameLength Name.toText . view #name) newTerms
    prettyUpdateTerm (OBD.UpdateTermDisplay (Just olds) news) = fmap P.column2 $ do
      olds <-
        traverse
          (mdTermLine oldPath namesWidth)
          [OBD.TermDisplay name r typ | (name, r, typ) <- olds]
      news <- traverse (mdTermLine newPath namesWidth) news
      let (oldnums, olddatas) = unzip olds
      let (newnums, newdatas) = unzip news
      pure $
        zip
          (oldnums <> [""] <> newnums)
          (P.boxLeft olddatas <> [downArrow] <> P.boxLeft newdatas)
      where
        namesWidth =
          foldl1' max $
            fmap (P.Width . HQ'.nameLength Name.toText . view #name) news
              <> fmap (P.Width . HQ'.nameLength Name.toText . view _1) olds

    prettyType :: Maybe (Type v a) -> Pretty
    prettyType = maybe (P.red "type not found") (TypePrinter.pretty ppe)
    prettyDecl hq =
      maybe
        (P.red "type not found")
        (P.syntaxToColor . DeclPrinter.prettyDeclOrBuiltinHeader DeclPrinter.RenderUniqueTypeGuids'No (HQ'.toHQ hq))
    phq' :: HQ'.HashQualified Name -> Pretty = P.syntaxToColor . prettyHashQualified'

    numHQ' :: Input.AbsBranchId -> HQ'.HashQualified Name -> Referent -> Numbered Pretty
    numHQ' prefix hq r =
      addNumberedArg' . SA.HashQualifiedWithBranchPrefix prefix $ HQ'.requalify hq r

    addNumberedArg' :: StructuredArgument -> Numbered Pretty
    addNumberedArg' s = case sn of
      ShowNumbers -> do
        n <- addNumberedArg s
        pure $ padNumber n
      HideNumbers -> pure mempty

    padNumber :: Int -> Pretty
    padNumber n = P.hiBlack . P.rightPad leftNumsWidth $ P.shown n <> "."

    leftNumsWidth = P.Width $ length (show menuSize) + length ("." :: String)

noResults :: Input.FindScope -> Pretty
noResults fscope =
  P.callout "😶" $
    P.lines $
      [ P.wrap $
          "No results. Check your spelling, or try using tab completion "
            <> "to supply command arguments.",
        ""
      ]
        ++ case fscope of
          Input.FindGlobal -> []
          Input.FindLocal _ -> [suggestFindAll]
          Input.FindLocalAndDeps _ -> []
  where
    suggestFindAll =
      P.wrap $
        IP.makeExample IP.find []
          <> "doesn't search `lib`, where libraries like base are installed:"
          <> IP.makeExample IP.findAll ["<name>"]
          <> "does."

listOfDefinitions' ::
  (Var v) =>
  Input.FindScope ->
  PPE.PrettyPrintEnv -> -- for printing types of terms :-\
  E.ListDetailed ->
  [SR'.SearchResult' v a] ->
  Pretty
listOfDefinitions' fscope ppe detailed results =
  if null results
    then noResults fscope
    else
      P.lines
        . P.nonEmpty
        $ prettyNumberedResults
          : [ formatMissingStuff termsWithMissingTypes missingTypes,
              Monoid.unlessM (null missingBuiltins)
                . bigproblem
                $ P.wrap
                  "I encountered an inconsistency in the codebase; these definitions refer to built-ins that this version of unison doesn't know about:"
                  `P.hang` P.column2
                    ( (P.bold "Name", P.bold "Built-in")
                        -- : ("-", "-")
                        : fmap
                          ( bimap
                              (P.syntaxToColor . prettyHashQualified)
                              (P.text . Referent.toText)
                          )
                          missingBuiltins
                    )
            ]
  where
    prettyNumberedResults = P.numberedList prettyResults
    -- todo: group this by namespace
    prettyResults =
      map
        (SR'.foldResult' renderTerm renderType)
        (filter (not . missingType) results)
      where
        (renderTerm, renderType) =
          if detailed
            then (unsafePrettyTermResultSigFull' ppe, prettyTypeResultHeaderFull')
            else (unsafePrettyTermResultSig' ppe, prettyTypeResultHeader')
    missingType (SR'.Tm _ Nothing _ _) = True
    missingType (SR'.Tp _ (MissingObject _) _ _) = True
    missingType _ = False
    -- termsWithTypes = [(name,t) | (name, Just t) <- sigs0 ]
    --   where sigs0 = (\(name, _, typ) -> (name, typ)) <$> terms
    termsWithMissingTypes =
      [ (name, Reference.idToShortHash r)
      | SR'.Tm name Nothing (Referent.Ref (Reference.DerivedId r)) _ <- results
      ]
    missingTypes =
      nubOrdOn snd $
        [(name, r) | SR'.Tp name (MissingObject r) _ _ <- results]
          <> [ (name, Reference.toShortHash r)
             | SR'.Tm name Nothing (Referent.toTypeReference -> Just r) _ <- results
             ]
    missingBuiltins =
      results >>= \case
        SR'.Tm name Nothing r@(Referent.Ref (Reference.Builtin _)) _ ->
          [(name, r)]
        _ -> []

watchPrinter ::
  (Var v) =>
  Text ->
  PPE.PrettyPrintEnv ->
  Ann ->
  WK.WatchKind ->
  Term v () ->
  Runtime.IsCacheHit ->
  Pretty
watchPrinter src ppe ann kind term isHit =
  P.bracket $
    let lines = Text.lines src
        lineNum = fromMaybe 1 $ startingLine ann
        lineNumWidth = length (show lineNum)
        extra = "     " <> replicate (length kind) ' ' -- for the ` | > ` after the line number
        line = lines !! (lineNum - 1)
        addCache p = if isHit then p <> " (cached)" else p
        renderTest (Term.App' (Term.Constructor' (ConstructorReference _ id)) (Term.Text' msg)) =
          "\n"
            <> if id == DD.okConstructorId
              then
                addCache
                  (P.green "✅ " <> P.bold "Passed" <> P.green (P.text msg'))
              else
                if id == DD.failConstructorId
                  then
                    addCache
                      (P.red "🚫 " <> P.bold "FAILED" <> P.red (P.text msg'))
                  else P.red "❓ " <> TermPrinter.pretty ppe term
          where
            msg' =
              if Text.take 1 msg == " "
                then msg
                else " " <> msg
        renderTest x =
          fromString $ "\n Unison bug: " <> show x <> " is not a test."
     in P.lines
          [ fromString (show lineNum) <> " | " <> P.text line,
            case (kind, term) of
              (WK.TestWatch, Term.List' tests) -> foldMap renderTest tests
              _ ->
                P.lines
                  [ fromString (replicate lineNumWidth ' ')
                      <> fromString extra
                      <> (if isHit then id else P.purple) "⧩",
                    P.indentN (P.Width (lineNumWidth + length extra))
                      . (if isHit then id else P.bold)
                      $ TermPrinter.pretty ppe term
                  ]
          ]

filestatusTip :: Pretty
filestatusTip = tip "Use `help filestatus` to learn more."

prettyDiff :: Names.Diff -> Pretty
prettyDiff diff =
  let orig = Names.originalNames diff
      adds = Names.addedNames diff
      removes = Names.removedNames diff

      addedTerms =
        [ (n, r) | (n, r) <- R.toList (Names.terms adds), not $ R.memberRan r (Names.terms removes)
        ]
      addedTypes =
        [ (n, r) | (n, r) <- R.toList (Names.types adds), not $ R.memberRan r (Names.types removes)
        ]
      added = List.sortBy Name.compareAlphabetical (hqTerms ++ hqTypes)
        where
          hqTerms = [Names.hqName adds n (Right r) | (n, r) <- addedTerms]
          hqTypes = [Names.hqName adds n (Left r) | (n, r) <- addedTypes]

      removedTerms =
        [ (n, r) | (n, r) <- R.toList (Names.terms removes), not $ R.memberRan r (Names.terms adds), Set.notMember n addedTermsSet
        ]
        where
          addedTermsSet = Set.fromList (map fst addedTerms)
      removedTypes =
        [ (n, r) | (n, r) <- R.toList (Names.types removes), not $ R.memberRan r (Names.types adds), Set.notMember n addedTypesSet
        ]
        where
          addedTypesSet = Set.fromList (map fst addedTypes)
      removed = List.sortBy Name.compareAlphabetical (hqTerms ++ hqTypes)
        where
          hqTerms = [Names.hqName removes n (Right r) | (n, r) <- removedTerms]
          hqTypes = [Names.hqName removes n (Left r) | (n, r) <- removedTypes]

      movedTerms =
        [ (n, n2) | (n, r) <- R.toList (Names.terms removes), n2 <- toList (R.lookupRan r (Names.terms adds))
        ]
      movedTypes =
        [ (n, n2) | (n, r) <- R.toList (Names.types removes), n2 <- toList (R.lookupRan r (Names.types adds))
        ]
      moved = Name.sortNamed Name.toText fst . nubOrd $ (movedTerms <> movedTypes)

      copiedTerms =
        List.multimap
          [ (n, n2) | (n2, r) <- R.toList (Names.terms adds), not (R.memberRan r (Names.terms removes)), n <- toList (R.lookupRan r (Names.terms orig))
          ]
      copiedTypes =
        List.multimap
          [ (n, n2) | (n2, r) <- R.toList (Names.types adds), not (R.memberRan r (Names.types removes)), n <- toList (R.lookupRan r (Names.types orig))
          ]
      copied =
        Name.sortNamed Name.toText fst $
          Map.toList (Map.unionWith (<>) copiedTerms copiedTypes)
   in P.sepNonEmpty
        "\n\n"
        [ if not $ null added
            then
              P.lines
                [ -- todo: split out updates
                  P.green "+ Adds / updates:",
                  "",
                  P.indentN 2 . P.wrap $
                    P.sep " " (P.syntaxToColor . prettyHashQualified' <$> added)
                ]
            else mempty,
          if not $ null removed
            then
              P.lines
                [ P.hiBlack "- Deletes:",
                  "",
                  P.indentN 2 . P.wrap $
                    P.sep " " (P.syntaxToColor . prettyHashQualified' <$> removed)
                ]
            else mempty,
          if not $ null moved
            then
              P.lines
                [ P.purple "> Moves:",
                  "",
                  P.indentN 2 $
                    P.column2 $
                      (P.hiBlack "Original name", P.hiBlack "New name")
                        : [(prettyName n, prettyName n2) | (n, n2) <- moved]
                ]
            else mempty,
          if not $ null copied
            then
              P.lines
                [ P.yellow "= Copies:",
                  "",
                  P.indentN 2 $
                    P.column2 $
                      (P.hiBlack "Original name", P.hiBlack "New name(s)")
                        : [ (prettyName n, P.sep " " (prettyName <$> ns))
                          | (n, ns) <- copied
                          ]
                ]
            else mempty
        ]

-- | Get the list of numbered args corresponding to an endangerment map, which is used by a
-- few outputs. See 'endangeredDependentsTable'.
numberedArgsForEndangerments ::
  PPED.PrettyPrintEnvDecl ->
  Map LabeledDependency (NESet LabeledDependency) ->
  NumberedArgs
numberedArgsForEndangerments (PPED.unsuffixifiedPPE -> ppe) m =
  m
    & Map.elems
    & concatMap toList
    & fmap (SA.HashQualified . PPE.labeledRefName ppe)

-- | Format and render all dependents which are endangered by references going extinct.
endangeredDependentsTable ::
  PPED.PrettyPrintEnvDecl ->
  Map LabeledDependency (NESet LabeledDependency) ->
  P.Pretty P.ColorText
endangeredDependentsTable ppeDecl m =
  m
    & Map.toList
    & fmap (second toList)
    & numberDependents
    & map
      ( \(dependency, dependents) ->
          (prettyLabeled suffixifiedEnv dependency, prettyDependents dependents)
      )
    & List.intersperse spacer
    & P.column2Header "Dependency" "Referenced In"
  where
    numberDependents :: [(x, [LabeledDependency])] -> [(x, [(Int, LabeledDependency)])]
    numberDependents xs =
      let (_acc, numbered) =
            mapAccumLOf
              (traversed . _2 . traversed)
              (\n ld -> (n + 1, (n, ld)))
              1
              xs
       in numbered
    spacer = ("", "")
    suffixifiedEnv = (PPED.suffixifiedPPE ppeDecl)
    fqnEnv = (PPED.unsuffixifiedPPE ppeDecl)
    prettyLabeled ppe = \case
      LD.TermReferent ref -> prettyTermName ppe ref
      LD.TypeReference ref -> prettyTypeName ppe ref
    numArg = (\n -> P.hiBlack . fromString $ show n <> ". ")
    prettyDependents refs =
      refs
        & fmap (\(n, dep) -> numArg n <> prettyLabeled fqnEnv dep)
        & P.lines

listFind :: Bool -> Maybe Pretty -> [HQ.HashQualified Name] -> Pretty
listFind _ Nothing [] = "😶 I couldn't find any matches."
listFind _ (Just onMissing) [] = P.lines ["😶 I couldn't find any matches.", "", tip onMissing]
listFind allowLib _ tms =
  P.callout "🔎" . P.lines $
    [ "These definitions from the current namespace " <> parenthetical <> "have matches:",
      "",
      P.indentN 2 $ P.numberedList (pnames tms),
      "",
      tip (msg (length tms))
    ]
  where
    parenthetical = if allowLib then "" else "(excluding `lib`) "
    pnames hqs = P.syntaxToColor . prettyHashQualified <$> hqs
    msg 1 = "Try " <> IP.makeExample IP.edit ["1"] <> " to bring this into your scratch file."
    msg n =
      "Try "
        <> IP.makeExample IP.edit ["1"]
        <> " or "
        <> IP.makeExample IP.edit ["1-" <> P.shown n]
        <> " to bring these into your scratch file."

listDependentsOrDependencies ::
  Text ->
  Text ->
  DefnsF2 (Map (HQ.HashQualified Name)) Maybe Bool Bool ->
  [(HQ.HashQualified Name, HQ.HashQualified Name)] ->
  [(HQ.HashQualified Name, HQ.HashQualified Name)] ->
  Pretty
listDependentsOrDependencies labelStart label targets types terms =
  if null types && null terms
    then
      P.wrap $
        prettyTargets
          <> ( if Map.size targets.terms + Map.size targets.types == 1
                 then "has"
                 else "have"
             )
          <> "no"
          <> P.group (P.text label <> ".")
    else
      P.sepNonEmpty
        "\n\n"
        [ hdr,
          typesOut,
          termsOut,
          -- Since `view foo` doesn't currently work on `foo` defined in the scratch file, as a precaution, we just omit
          -- this tip any time we're listing dependencies or dependents of anything in the scratch file.
          if any (== Just True) targets.terms || any (== Just True) targets.types
            then mempty
            else tip msg
        ]
  where
    prettyTargets =
      P.syntaxToColor $
        P.sep ", " $
          fold
            [ targets.types
                & Map.toList
                & map \case
                  (name, Nothing) -> "type " <> prettyHashQualified name
                  (name, Just False) -> "type " <> prettyHashQualified name <> " (in codebase)"
                  (name, Just True) -> "type " <> prettyHashQualified name <> " (in file)",
              targets.terms
                & Map.toList
                & map \case
                  (name, Nothing) -> prettyHashQualified name
                  (name, Just False) -> prettyHashQualified name <> " (in codebase)"
                  (name, Just True) -> prettyHashQualified name <> " (in file)"
            ]
    msg = "Try " <> IP.makeExample IP.view args <> " to see the source of any numbered item in the above list."
    args = [P.shown (length types + length terms)]
    hdr = P.text labelStart <> " of: " <> prettyTargets
    typesOut =
      if null types
        then mempty
        else
          P.lines $
            [ P.indentN 2 $ P.bold "Types:",
              "",
              P.indentN 2 . P.numberedList $ prettyHashQualifiedFull <$> types
            ]
    termsOut =
      if null terms
        then mempty
        else
          P.lines
            [ P.indentN 2 $ P.bold "Terms:",
              "",
              P.indentN 2 . P.numberedListFrom (length types) $ prettyHashQualifiedFull <$> terms
            ]

displayProjectBranchReflogEntries ::
  Maybe UTCTime ->
  E.MoreEntriesThanShown ->
  [ProjectReflog.Entry Project ProjectBranch (CausalHash, ShortCausalHash)] ->
  (Pretty, NumberedArgs)
displayProjectBranchReflogEntries _ _ [] =
  (P.warnCallout "The reflog is empty", mempty)
displayProjectBranchReflogEntries mayNow _ entries =
  let (entryRows, numberedArgs) = foldMap renderEntry entries
      rendered =
        P.lines
          [ header,
            "",
            P.numberedColumnNHeader (["Branch"] <> Monoid.whenM (isJust mayNow) ["When"] <> ["Hash", "Description"]) entryRows
          ]
   in (rendered, numberedArgs)
  where
    header =
      P.lines
        [ P.wrap $
            "Below is a record of recent changes, you can use "
              <> IP.makeExample IP.reset ["#abcdef"]
              <> " to reset the current branch to a previous state.",
          "",
          tip $ "Use " <> IP.makeExample IP.diffNamespace ["1", "7"] <> " to compare between points in history."
        ]
    renderEntry :: ProjectReflog.Entry Project ProjectBranch (CausalHash, SCH.ShortCausalHash) -> ([[Pretty]], NumberedArgs)
    renderEntry ProjectReflog.Entry {time, project, branch, toRootCausalHash = (toCH, toSCH), reason} =
      ( [ [prettyProjectAndBranchName $ ProjectAndBranch project.name branch.name]
            <> ( mayNow
                   & foldMap (\now -> [prettyHumanReadableTime now time])
               )
            <> [P.blue (prettySCH toSCH), P.text $ truncateReason reason]
        ],
        [SA.Namespace toCH]
      )
    truncateReason :: Text -> Text
    truncateReason txt = case Text.splitAt 60 txt of
      (short, "") -> short
      (short, _) -> short <> "..."

constructorAliasError :: Pretty -> Pretty -> Name -> Name -> Name -> Pretty
constructorAliasError verb theType typeName conName1 conName2 =
  P.lines $
    [ P.wrap $ "Sorry, I wasn't able to perform the" <> P.group (verb <> ":"),
      "",
      P.wrap $
        theType
          <> prettyName typeName
          <> "has a constructor with multiple names, and I can't"
          <> verb
          <> "in this situation:",
      "",
      P.indentN 2 (P.bulleted [prettyName conName1, prettyName conName2]),
      "",
      P.wrap $
        "Please"
          <> IP.makeExample' IP.deleteForce
          <> "all but one name for each constructor, and then try"
          <> verb
          <> "again."
    ]

missingConstructorNameError :: Pretty -> Pretty -> Name -> Pretty
missingConstructorNameError command theType name =
  P.lines $
    [ P.wrap $ "Sorry, I wasn't able to perform the" <> P.group (command <> ":"),
      "",
      P.wrap $
        theType
          <> prettyName name
          <> "has some constructors with missing names, and I can't"
          <> command
          <> "in this situation.",
      "",
      P.wrap $
        "You can use"
          <> IP.makeExample IP.view [prettyName name]
          <> "and"
          <> IP.makeExample IP.aliasTerm ["<hash>", prettyName name <> ".<ConstructorName>"]
          <> "to give names to each unnamed constructor, and then try"
          <> command
          <> "again."
    ]

nestedDeclAliasError :: Pretty -> Pretty -> Name -> Name -> Pretty
nestedDeclAliasError theType verb shorterName longerName =
  P.wrap $
    theType
      <> prettyName longerName
      <> "is an alias of"
      <> P.group (prettyName shorterName <> ".")
      <> "I'm not able to"
      <> verb
      <> "when a type exists nested under an alias of itself. Please separate them or"
      <> IP.makeExample' IP.deleteForce
      <> "one copy, and then try"
      <> verb
      <> "again."

strayConstructorError :: Pretty -> Pretty -> Name -> Pretty
strayConstructorError verb theConstructor name =
  P.lines
    [ P.wrap $
        "Sorry, I wasn't able to perform the"
          <> P.group (verb <> ",")
          <> "because I need all constructor names to be nested somewhere beneath the corresponding type name.",
      "",
      P.wrap $
        theConstructor
          <> prettyName name
          <> "is not nested beneath the corresponding type name. Please either use"
          <> IP.makeExample' IP.moveAll
          <> "to move it, or if it's an extra copy, you can simply"
          <> IP.makeExample' IP.deleteForce
          <> "it. Then try"
          <> verb
          <> "again."
    ]

prettyEmptyBranchDiff :: Pretty
prettyEmptyBranchDiff =
  "Those branches are the same."

-- | Pretty print a list of moved items with aligned arrows
prettyMovedItems :: [(Path.Path', Path.Path')] -> Pretty
prettyMovedItems items =
  P.column2 [(prettyPath src, "-> " <> prettyPath dest) | (src, dest) <- items]

-- | Pretty print conflict groups as numbered lists, with a blank line between groups
prettyNumberedConflictGroups :: [(NameSegment, [Path.Path'])] -> [Pretty]
prettyNumberedConflictGroups conflicts =
  let -- Group by segment, keeping track of starting index for each group
      groups = go (1 :: Int) conflicts
        where
          go _ [] = []
          go startIdx ((_, srcs) : rest) =
            let indexed = zip [startIdx ..] srcs
                nextIdx = startIdx + length srcs
             in indexed : go nextIdx rest
      -- Format each group as a numbered list
      formatGroup indexed = P.indentN 2 . P.lines $ [P.shown i <> ". " <> prettyPath p | (i, p) <- indexed]
   in intercalate [""] (map (\g -> [formatGroup g]) groups)

-- | Generate example commands for resolving the first conflict group
prettyConflictExample :: [(NameSegment, [Path.Path'])] -> Path.Path' -> [Pretty]
prettyConflictExample [] _ = []
prettyConflictExample ((_seg, srcs) : _) dest =
  case srcs of
    [] -> []
    [_] -> [] -- Only one item, no conflict (shouldn't happen)
    (_ : rest) ->
      let -- Get the parent path of the second item (the one to rename)
          secondPath = head rest
          parentPath = case Path.split secondPath of
            Just (parent, _) -> parent
            Nothing -> secondPath
          -- Example: rename 2 <newName>
          renameExample = P.indentN 2 $ P.backticked $ "rename 2 <newName>"
          -- Example: moveTo 1 parent.<newName> dest
          moveToExample =
            P.indentN 2 $
              P.backticked $
                "moveTo 1 " <> prettyPath parentPath <> ".<newName> " <> prettyPath dest
       in [renameExample, "", moveToExample]
