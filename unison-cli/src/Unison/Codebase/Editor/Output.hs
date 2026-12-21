module Unison.Codebase.Editor.Output
  ( Output (..),
    AmbiguousReset'Argument (..),
    CreatedProjectBranchFrom (..),
    MergeFileSize (..),
    ScratchFileHandoff (..),
    WhichBranchEmpty (..),
    NumberedOutput (..),
    NumberedArgs,
    ListDetailed,
    HistoryTail (..),
    TestReportStats (..),
    TodoOutput (..),
    todoOutputIsEmpty,
    MoreEntriesThanShown (..),
    ShareError (..),
    ShareMatch (..),
    isFailure,
    isFailureForMcp,
    isNumberedFailureForMcp,
    isNumberedFailure,
    outputShouldUsePager,
  )
where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as List (NonEmpty)
import Data.Set qualified as Set
import Data.Set.NonEmpty (NESet)
import Data.Time (UTCTime)
import Network.URI (URI)
import Servant.Client qualified as Servant (ClientError)
import System.Console.Haskeline qualified as Completion
import System.Exit (ExitCode)
import U.Codebase.Branch.Diff (NameChanges)
import U.Codebase.Config (ConfigKey)
import U.Codebase.HashTags (CausalHash)
import U.Codebase.Sqlite.Project qualified as Sqlite
import U.Codebase.Sqlite.ProjectBranch qualified as Sqlite
import U.Codebase.Sqlite.ProjectReflog qualified as ProjectReflog
import Unison.Auth.Types (CredentialFailure)
import Unison.Cli.MergeTypes (MergeSourceAndTarget, MergeSourceOrTarget)
import Unison.Cli.Share.Projects.Types qualified as Share
import Unison.Codebase (CodebasePath)
import Unison.Codebase.Editor.Input
import Unison.Codebase.Editor.Output.BranchDiff (BranchDiffOutput)
import Unison.Codebase.Editor.Output.BranchDiff qualified as BD
import Unison.Codebase.Editor.Output.PushPull (PushPull)
import Unison.Codebase.Editor.RemoteRepo
import Unison.Codebase.Editor.SlurpResult (SlurpResult (..))
import Unison.Codebase.Editor.SlurpResult qualified as SR
import Unison.Codebase.Editor.StructuredArgument (StructuredArgument)
import Unison.Codebase.Init.OpenCodebaseError (OpenCodebaseError)
import Unison.Codebase.IntegrityCheck (IntegrityResult (..))
import Unison.Codebase.Path (Path')
import Unison.Codebase.Path qualified as Path
import Unison.Codebase.ProjectPath (Project, ProjectBranch, ProjectPath)
import Unison.Codebase.Runtime qualified as Runtime
import Unison.Codebase.ShortCausalHash (ShortCausalHash)
import Unison.Codebase.ShortCausalHash qualified as SCH
import Unison.CommandLine.InputPattern qualified as Input
import Unison.DataDeclaration (DeclOrBuiltin)
import Unison.DataDeclaration qualified as DD
import Unison.DataDeclaration.ConstructorId (ConstructorId)
import Unison.DeclCoherencyCheck (IncoherentDeclReason, IncoherentDeclReasons (..))
import Unison.Hash (Hash)
import Unison.HashQualified qualified as HQ
import Unison.HashQualifiedPrime qualified as HQ'
import Unison.HistoryComment (LatestHistoryComment)
import Unison.LabeledDependency (LabeledDependency)
import Unison.Merge qualified as Merge
import Unison.Name (Name)
import Unison.NameSegment (NameSegment)
import Unison.Names (Names)
import Unison.Names qualified as Names
import Unison.Names.ResolutionResult qualified as Names
import Unison.NamesWithHistory qualified as Names
import Unison.Parser.Ann (Ann)
import Unison.Prelude
import Unison.PrettyPrintEnv (PrettyPrintEnv)
import Unison.PrettyPrintEnv qualified as PPE
import Unison.PrettyPrintEnvDecl (PrettyPrintEnvDecl)
import Unison.PrettyPrintEnvDecl qualified as PPE
import Unison.Project (ProjectAndBranch, ProjectBranchName, ProjectName, Semver)
import Unison.Reference (Reference, TermReference, TermReferenceId, TypeReference, TypeReferenceId)
import Unison.Reference qualified as Reference
import Unison.Referent (Referent)
import Unison.Runtime (Error)
import Unison.Server.Backend (ShallowListEntry (..))
import Unison.Server.SearchResultPrime (SearchResult')
import Unison.Share.Sync.Types qualified as Sync
import Unison.ShortHash (ShortHash)
import Unison.Symbol (Symbol)
import Unison.Sync.Types qualified as Share (DownloadEntitiesError, UploadEntitiesError)
import Unison.SyncV2.Types qualified as SyncV2
import Unison.Syntax.Parser qualified as Parser
import Unison.Term (Term)
import Unison.Type (Type)
import Unison.Typechecker.Context qualified as Context
import Unison.Typechecker.GivenResolver qualified as GR
import Unison.Util.Conflicted (Conflicted)
import Unison.Util.Defn (Defn)
import Unison.Util.Defns (Defns, DefnsF, DefnsF2, defnsAreEmpty)
import Unison.Util.Pretty qualified as P
import Unison.Util.Relation (Relation)
import Unison.WatchKind qualified as WK

type ListDetailed = Bool

type SourceName = Text

-- |
--
--  __NB__: This only temporarily holds `Text`. Until all of the inputs are
--          updated to handle `StructuredArgument`s, we need to ensure that the
--          serialization remains unchanged.
type NumberedArgs = [StructuredArgument]

type HashLength = Int

data NumberedOutput
  = ShowDiffNamespace (Either ShortCausalHash ProjectPath) (Either ShortCausalHash ProjectPath) PPE.PrettyPrintEnv (BranchDiffOutput Symbol Ann)
  | ShowDiffAfterUndo PPE.PrettyPrintEnv (BranchDiffOutput Symbol Ann)
  | ShowDiffAfterRedo PPE.PrettyPrintEnv (BranchDiffOutput Symbol Ann)
  | ShowDiffAfterDeleteBranch Path.Absolute PPE.PrettyPrintEnv (BranchDiffOutput Symbol Ann)
  | ShowDiffAfterModifyBranch Path.Path' Path.Absolute PPE.PrettyPrintEnv (BranchDiffOutput Symbol Ann)
  | ShowDiffAfterPull Path.Path' Path.Absolute PPE.PrettyPrintEnv (BranchDiffOutput Symbol Ann)
  | -- <authorIdentifier> <authorPath> <relativeBase>
    ShowDiffAfterCreateAuthor NameSegment Path.Path' Path.Absolute PPE.PrettyPrintEnv (BranchDiffOutput Symbol Ann)
  | TestResults
      TestReportStats
      PPE.PrettyPrintEnv
      ShowSuccesses
      ShowFailures
      (Map TermReferenceId [Text]) -- oks
      (Map TermReferenceId [Text]) -- fails
  | Output'Todo !TodoOutput
  | -- | CantDeleteNamespace ppe couldntDelete becauseTheseStillReferenceThem
    CantDeleteNamespace PPE.PrettyPrintEnvDecl (Map LabeledDependency (NESet LabeledDependency))
  | -- | DeletedDespiteDependents ppe deletedThings thingsWhichNowHaveUnnamedReferences
    DeletedDespiteDependents PPE.PrettyPrintEnvDecl (Map LabeledDependency (NESet LabeledDependency))
  | -- |    size limit, history                       , how the history ends
    History
      (Maybe Int) -- Amount of history to print
      HashLength
      [(CausalHash, Maybe (LatestHistoryComment () () () ()), Names.Diff)]
      (Maybe (LatestHistoryComment () () () ()), HistoryTail) -- 'origin point' of this view of history.
  | ListProjects [Sqlite.Project]
  | ListBranches ProjectName [(ProjectBranchName, [(URI, ProjectName, ProjectBranchName)])]
  | AmbiguousSwitch ProjectName (ProjectAndBranch ProjectName ProjectBranchName)
  | AmbiguousReset AmbiguousReset'Argument (ProjectAndBranch Sqlite.Project Sqlite.ProjectBranch, Path.Path) (ProjectAndBranch ProjectName ProjectBranchName)
  | -- | List all direct dependencies which don't have any names in the current branch
    ListNamespaceDependencies
      PPE.PrettyPrintEnv -- PPE containing names for everything from the root namespace.
      ProjectPath -- The namespace we're checking dependencies for.
      (Map LabeledDependency (Set Name)) -- Mapping of external dependencies to their local dependents.
  | ShowProjectBranchReflog
      (Maybe UTCTime {- current time, omitted in transcript tests to be more deterministic -})
      MoreEntriesThanShown
      [ProjectReflog.Entry Project ProjectBranch (CausalHash, SCH.ShortCausalHash)]
  | DeletedDefinitions (DefnsF Set Name Name)
  | -- | List of currently watched paths (working dir is included)
    WatchList ![FilePath]
  | -- | Successfully removed paths from the watch list
    -- (removed paths, failed paths, remaining paths)
    WatchRemoved ![FilePath] ![FilePath] ![FilePath]
  | AmbiguousMainFunction Text [(HQ.HashQualified Name, Type Symbol Ann)] PPE.PrettyPrintEnv

data TodoOutput = TodoOutput
  { defnsInLib :: !Bool,
    dependentsOfTodo :: !(Set TermReferenceId),
    directDependenciesWithoutNames :: !(DefnsF Set TermReference TypeReference),
    hashLen :: !Int,
    incoherentDeclReasons :: !(Maybe IncoherentDeclReasons),
    nameConflicts :: !Names,
    ppe :: !PrettyPrintEnvDecl
  }

todoOutputIsEmpty :: TodoOutput -> Bool
todoOutputIsEmpty todo =
  Set.null todo.dependentsOfTodo
    && defnsAreEmpty todo.directDependenciesWithoutNames
    && Names.isEmpty todo.nameConflicts
    && not todo.defnsInLib
    && isNothing todo.incoherentDeclReasons

data AmbiguousReset'Argument
  = AmbiguousReset'Hash
  | AmbiguousReset'Target

--  | ShowDiff

-- | What an action (@update@, @delete@, @merge@, @pull@, @upgrade@) that couldn't produce a branch that compiles leaves
-- behind: a temporary branch, which the user has been switched to, and a scratch file of the definitions to fix up.
-- | How much is in the file a merge left behind, for someone who can't see it and has to decide how to read it.
data MergeFileSize = MergeFileSize
  { lineCount :: !Int,
    conflictCount :: !Int
  }

data ScratchFileHandoff = ScratchFileHandoff
  { -- | The action, like @update@ or @merge@.
    action :: !Text,
    -- | The scratch file to get compiling.
    scratchFile :: !FilePath,
    -- | The temporary branch the user is now on.
    temporaryBranch :: !ProjectBranchName,
    -- | The branch the action was run on, which @update@ will get back to.
    baseBranch :: !ProjectBranchName,
    -- | The project, for the prompt in the instructions.
    project :: !ProjectName,
    -- | Whether the file has to be @load@ed to be checked: not if UCM is watching it.
    loadFirst :: !Bool
  }

-- | One definition found by a search of Share.
data ShareMatch = ShareMatch
  { -- | Its name in its project, followed by its type for a term, with @builtin@ in front of a builtin.
    heading :: Text,
    -- | Where it comes from, like @\@unison/base/releases/7.20.0@.
    origin :: Text
  }

data Output
  = -- Generic Success response; we might consider deleting this.
    Success
  | -- User did `update` before typechecking a file?
    NoUnisonFile
  | InvalidSourceName String
  | SourceLoadFailed String
  | -- No main function, the [Type v Ann] are the allowed types
    NoMainFunction (HQ.HashQualified Name) PPE.PrettyPrintEnv [Type Symbol Ann]
  | -- | Function found, but has improper type
    -- Note: the constructor name is misleading here; we weren't necessarily looking for a "main".
    BadMainFunction
      -- | what we were trying to do (e.g. "run", "io.test")
      Text
      -- | names and bad types of functions matching input name. invariant: length >= 1
      [(HQ.HashQualified Name, Type Symbol Ann)]
      PPE.PrettyPrintEnv
      -- | acceptable type(s) of function
      [Type Symbol Ann]
  | BranchEmpty WhichBranchEmpty
  | CreatedNewBranch Path.Absolute
  | BranchAlreadyExists Path'
  | FindNoLocalMatches
  | NoExactTypeMatches
  | TypeAlreadyExists (Path.Split Path') (Set Reference)
  | TypeParseError String (Parser.Err Symbol)
  | ParseResolutionFailures String [Names.ResolutionFailure Ann]
  | TypeHasFreeVars (Type Symbol Ann)
  | TermAlreadyExists (Path.Split Path') (Set Referent)
  | LabeledReferenceAmbiguous Int (HQ.HashQualified Name) (Set LabeledDependency)
  | LabeledReferenceNotFound (HQ.HashQualified Name)
  | DeleteNameAmbiguous Int (HQ'.HashQualified (Path.Split Path')) (Set Referent) (Set Reference)
  | TermAmbiguous PPE.PrettyPrintEnv (HQ.HashQualified Name) (Set Referent)
  | HashAmbiguous ShortHash (Set Referent)
  | BranchHashAmbiguous ShortCausalHash (Set ShortCausalHash)
  | BadNamespace String String
  | BranchNotFound Path'
  | EmptyLooseCodePush Path'
  | EmptyProjectBranchPush (ProjectAndBranch ProjectName ProjectBranchName)
  | TermAndOrTypeNameNotFound !(Maybe (Defn () ())) !(HQ'.HashQualified Name)
  | TypeNotFound (HQ'.HashQualified (Path.Split Path'))
  | TermNotFound (HQ'.HashQualified (Path.Split Path'))
  | MoveNothingFound Path'
  | MoveToResult
      [(Path', Path')] -- moved items: (source, destination)
  | MoveToConflicts
      [(Path', Path')] -- moved items: (source, destination)
      [(NameSegment, [Path'])] -- conflicts: name segment and the conflicting source paths
      Path' -- destination namespace
  | RenameResult
      Path' -- source
      Path' -- destination
  | TypeNotFound' ShortHash
  | TermNotFound' ShortHash
  | NoLastRunResult
  | SaveTermNameConflict Name
  | SearchTermsNotFound [HQ.HashQualified Name]
  | -- Like 'SearchTermsNotFound' but additionally contains term hits
    -- if we are searching for types or type hits if we are searching
    -- for terms. This additional info is used to provide an enhanced
    -- error message.
    SearchTermsNotFoundDetailed
      -- | @True@ if we are searching for a term, @False@ if we are searching for a type
      Bool
      -- | Misses (search terms that returned no hits for terms or types)
      [HQ.HashQualified Name]
      -- | Hits for types if we are searching for terms or terms if we are searching for types
      [HQ.HashQualified Name]
  | -- ask confirmation before deleting the last branch that contains some defns
    -- `Path` is one of the paths the user has requested to delete, and is paired
    -- with whatever named definitions would not have any remaining names if
    -- the path is deleted.
    DeleteBranchConfirmation
      [(Path', (Names, [SearchResult' Symbol Ann]))]
  | DeleteEverythingConfirmation
  | MoveRootBranchConfirmation
  | MovedOverExistingBranch Path'
  | DeletedEverything
  | ListNames
      String -- input namesQuery for which this output is being produced
      Int -- hq length to print References
      [(Reference, [HQ'.HashQualified Name])] -- type match, type names
      [(Referent, [HQ'.HashQualified Name])] -- term match, term names
  | GlobalListNames
      String -- input namesQuery for which this output is being produced
      (ProjectAndBranch ProjectName ProjectBranchName)
      Int -- hq length to print References
      [(Reference, [HQ'.HashQualified Name])] -- type match, type names
      [(Referent, [HQ'.HashQualified Name])] -- term match, term names
      -- list of all the definitions within this branch
  | ListOfDefinitions FindScope PPE.PrettyPrintEnv ListDetailed [SearchResult' Symbol Ann]
  | ListShallow (IO PPE.PrettyPrintEnv) [ShallowListEntry Symbol Ann]
  | ListStructuredFind [HQ.HashQualified Name]
  | ListTextFind Bool [HQ.HashQualified Name] -- whether lib was included in the search
  | GlobalFindBranchResults (ProjectAndBranch ProjectName ProjectBranchName) PPE.PrettyPrintEnv ListDetailed [SearchResult' Symbol Ann]
  | -- ListStructuredFind patternMatchingUsages termBodyUsages
    -- show the result of add/update
    SlurpOutput Input PPE.PrettyPrintEnv SlurpResult
  | -- Source file name, original source, followed by the errors:
    ParseErrors SourceName Text [Parser.Err Symbol]
  | TypeErrors SourceName Path.Absolute Text PPE.PrettyPrintEnv [Context.ErrorNote Symbol Ann]
  | TypeWarns SourceName Path.Absolute Text PPE.PrettyPrintEnv [Context.Warn Symbol Ann]
  | -- | An implicit-resolution failure surfaced from
    -- 'Unison.FileParsers.synthesizeFile'. The payload list mirrors
    -- 'Result.UnresolvedImplicit': @(loc, goal, error)@.
    UnresolvedImplicits Path.Absolute Text PPE.PrettyPrintEnv [(Ann, Type Symbol Ann, GR.ResolveError Symbol Ann)]
  | CompilerBugs Text PPE.PrettyPrintEnv [Context.CompilerBug Symbol Ann]
  | DisplayConflicts (Relation Name Referent) (Relation Name Reference)
  | -- | `bundle` wrote a self-contained executable
    BundleWritten FilePath
  | -- | `bundle` could not: why
    BundleFailed Text
  | EvaluationFailure
      -- | A function to apply to the `Error` after serializing it, allowing more context to be added.
      (P.Pretty P.ColorText -> P.Pretty P.ColorText)
      Error
  | Evaluated
      SourceFileContents
      PPE.PrettyPrintEnv
      [(Symbol, Term Symbol ())]
      (Map Symbol (Ann, WK.WatchKind, Term Symbol (), Runtime.IsCacheHit))
  | RunResult PPE.PrettyPrintEnv (Term Symbol ())
  | LoadingFile SourceName
  | -- | Definitions of the codebase made part of the file being typechecked, because they use what it redefines, and
    -- whether they were written into the file (a real file) or only typechecked with it (a transcript's block).
    PulledInDependents [Name] Bool
  | -- | Some of the type errors just reported are in pulled-in definitions, which occupy the given lines (first and
    -- last) of the text as typechecked; these are the definitions.
    TypeErrorsInPulledIn Int Int [Name]
  | Typechecked
      !PPE.PrettyPrintEnv
      !PPE.PrettyPrintEnv
      !(DefnsF (Map Name) SR.TermSlurp SR.TypeSlurp)
      !(Map Referent (NESet Name))
      !(Set Name) -- names the parser tagged as 'class' bindings
      !Bool -- merging? (can expand later to include: upgrading?)
  | DisplayRendered (Maybe FilePath) (P.Pretty P.ColorText)
  | -- "display" the provided code to the console.
    DisplayDefinitions (P.Pretty P.ColorText)
  | -- | `docs` on a definition with no documentation, when a program is driving UCM.
    NoDocumentation Name
  | LoadedDefinitionsToSourceFile FilePath Int
  | TestIncrementalOutputStart PPE.PrettyPrintEnv (Int, Int) TermReferenceId
  | TestIncrementalOutputEnd PPE.PrettyPrintEnv (Int, Int) TermReferenceId Bool {- True if success, False for Failure -}
  | NothingToUndo
  | NothingToRedo
  | -- new/unrepresented references followed by old/removed
    -- todo: eventually replace these sets with [SearchResult' v Ann]
    -- and a nicer render.
    BustedBuiltins (Set Reference) (Set Reference)
  | ShareError ShareError
  | ViewOnShare (URI, ProjectName, ProjectBranchName)
  | NoConfiguredRemoteMapping PushPull Path.Absolute
  | ConfiguredRemoteMappingParseError PushPull Path.Absolute Text String
  | TermMissingType Reference
  | PatchInvolvesExternalDependents PPE.PrettyPrintEnv (Set Reference)
  | StartOfCurrentPathHistory
  | ShowReflog [(Maybe UTCTime, SCH.ShortCausalHash, Text)]
  | PullAlreadyUpToDate
      (ReadRemoteNamespace Share.RemoteProjectBranch)
      (ProjectAndBranch Sqlite.Project Sqlite.ProjectBranch)
  | PullSuccessful
      (ReadRemoteNamespace Share.RemoteProjectBranch)
      (ProjectAndBranch Sqlite.Project Sqlite.ProjectBranch)
  | -- | Indicates a trivial merge where the destination was empty and was just replaced.
    MergeOverEmpty (ProjectAndBranch Sqlite.Project Sqlite.ProjectBranch)
  | MergeAlreadyUpToDate2 !MergeSourceAndTarget
  | NotImplemented
  | NoBranchWithHash ShortCausalHash
  | -- | List direct dependencies of a type or term.
    ListDependencies
      (DefnsF2 Set HQ.HashQualified Name Name)
      ( DefnsF
          []
          (HQ.HashQualified Name, HQ.HashQualified Name)
          (HQ.HashQualified Name, HQ.HashQualified Name)
      )
  | -- | List direct dependents of a type or term.
    ListDependents
      -- Nothing = don't say where the dependency is (because it's in the codebase and not in the file)
      -- Just False = say "in codebase" (because it's in both, and we are reporting on codebase version)
      -- Just True = say "in file" (because it's not in the codebase)
      !(DefnsF2 (Map (HQ.HashQualified Name)) Maybe Bool Bool)
      !( DefnsF
           []
           (HQ'.HashQualified Name, HQ'.HashQualified Name)
           (HQ'.HashQualified Name, HQ'.HashQualified Name)
       )
  | DumpNumberedArgs HashLength NumberedArgs
  | DumpBitBooster CausalHash (Map CausalHash [CausalHash])
  | DumpUnisonFileHashes Int [(Name, Reference.Id)] [(Name, Reference.Id)] [(Name, Reference.Id)]
  | BadName Text
  | HelpMessage Input.InputPattern
  | NamespaceEmpty (NonEmpty (Either ShortCausalHash ProjectPath))
  | NoOp
  | -- | @GistCreated repo@ means a causal was just published to @repo@.
    GistCreated (ReadRemoteNamespace Void)
  | -- | Directs the user to URI to begin an authorization flow.
    InitiateAuthFlow URI
  | UnknownCodeServer Text
  | CredentialFailureMsg CredentialFailure
  | PrintVersion Text
  | IntegrityCheck IntegrityResult
  | DisplayDebugNameDiff NameChanges
  | DisplayDebugCompletions [Completion.Completion]
  | DisplayDebugLSPNameCompletions [(Text, Name, LabeledDependency)]
  | DebugDisplayFuzzyOptions Text [String {- arg description, options -}]
  | DebugFuzzyOptionsIncorrectArgs (NonEmpty String)
  | DebugFuzzyOptionsNoCommand String
  | DebugFuzzyOptionsNoResolver
  | DebugTerm (Bool {- verbose mode -}) (Either (Text {- A builtin hash -}) (Term Symbol Ann))
  | DebugDecl (Either (Text {- A builtin hash -}) (DD.Decl Symbol Ann)) (Maybe ConstructorId {- If 'Just' we're debugging a constructor of the given decl -})
  | AnnotatedFoldRanges Text
  | ClearScreen
  | PulledEmptyBranch (ReadRemoteNamespace Share.RemoteProjectBranch)
  | CreatedProject Bool {- randomly-generated name? -} ProjectName
  | CreatedProjectBranch CreatedProjectBranchFrom (ProjectAndBranch ProjectName ProjectBranchName)
  | CreatedRemoteProject URI (ProjectAndBranch ProjectName ProjectBranchName)
  | CreatedRemoteProjectBranch URI (ProjectAndBranch ProjectName ProjectBranchName)
  | -- We didn't push anything because the remote server is already in the state we want it to be
    RemoteProjectBranchIsUpToDate URI (ProjectAndBranch ProjectName ProjectBranchName)
  | InvalidProjectName Text
  | InvalidProjectBranchName Text
  | InvalidStructuredFindReplace (HQ.HashQualified Name)
  | InvalidStructuredFind (HQ.HashQualified Name)
  | InvalidRewriteSpec Text
  | -- | An edit command was asked to write to an existing file that isn't a `.u` file.
    EditDestinationNotUnisonFile FilePath
  | ProjectNameAlreadyExists ProjectName
  | ProjectNameRequiresUserSlug ProjectName -- invariant: this project name doesn't have a user slug :)
  | ProjectAndBranchNameAlreadyExists (ProjectAndBranch ProjectName ProjectBranchName)
  | -- ran a command that only makes sense if on a project branch
    NotOnProjectBranch
  | -- there's no remote project associated with branch, nor any of its parent branches
    NoAssociatedRemoteProject URI (ProjectAndBranch ProjectName ProjectBranchName)
  | -- there's no remote branch associated with branch
    NoAssociatedRemoteProjectBranch URI (ProjectAndBranch Sqlite.Project Sqlite.ProjectBranch)
  | LocalProjectDoesntExist ProjectName
  | LocalProjectBranchDoesntExist (ProjectAndBranch ProjectName ProjectBranchName)
  | LocalProjectNorProjectBranchExist ProjectName ProjectBranchName
  | RemoteProjectDoesntExist URI ProjectName
  | RemoteProjectBranchDoesntExist URI (ProjectAndBranch ProjectName ProjectBranchName)
  | RemoteProjectBranchDoesntExist'Push URI (ProjectAndBranch ProjectName ProjectBranchName)
  | RemoteProjectReleaseIsDeprecated URI (ProjectAndBranch ProjectName ProjectBranchName)
  | RemoteProjectPublishedReleaseCannotBeChanged URI (ProjectAndBranch ProjectName ProjectBranchName)
  | -- A remote project branch head wasn't in the expected state
    RemoteProjectBranchHeadMismatch URI (ProjectAndBranch ProjectName ProjectBranchName)
  | Unauthorized Text
  | ServantClientError Servant.ClientError
  | -- | Plain text from a @share.*@ command.
    ShareText Text
  | -- | Rendered documentation from Share, laid out at the width the output is shown at.
    ShareDocs (P.Pretty P.ColorText)
  | ShareFailed Text
  | -- | The definitions a search of Share found, numbered, and the reference of the first one (for the tip), and whether
    -- there may be more.
    ShareDefinitionMatches [ShareMatch] Text Bool
  | MarkdownOut Text
  | DownloadedEntities Int
  | UploadedEntities Int
  | -- A generic "not implemented" message, for WIP code that's nonetheless been merged into trunk
    NotImplementedYet Text
  | DraftingRelease ProjectBranchName Semver
  | CannotCreateReleaseBranchWithBranchCommand ProjectBranchName Semver
  | -- | The `local` in a `clone remote local` is ambiguous
    AmbiguousCloneLocal
      -- | Treating `local` as a project. We may know the branch name, if it was provided in `remote`.
      (ProjectAndBranch ProjectName ProjectBranchName)
      (ProjectAndBranch ProjectName ProjectBranchName)
  | -- | The `remote` in a `clone remote local` is ambiguous
    AmbiguousCloneRemote ProjectName (ProjectAndBranch ProjectName ProjectBranchName)
  | ClonedProjectBranch
      (ProjectAndBranch ProjectName ProjectBranchName)
      (ProjectAndBranch ProjectName ProjectBranchName)
  | RenamedProject ProjectName ProjectName
  | OutputRewrittenFile FilePath (Maybe FilePath {- where the version before was saved, for a file rewritten in place -}) ([Symbol {- symbols rewritten -}])
  | RenamedProjectBranch ProjectName ProjectBranchName ProjectBranchName
  | CantRenameBranchTo ProjectBranchName
  | FetchingLatestReleaseOfBase
  | FailedToFetchLatestReleaseOfBase
  | HappyCoding
  | ProjectHasNoReleases ProjectName
  | DeleteFailure !ScratchFileHandoff
  | UpdateTypecheckingFailure !ScratchFileHandoff
  | UpdateTypecheckingFailure2 !ScratchFileHandoff
  | UpgradeFailure !ScratchFileHandoff !(List.NonEmpty (NameSegment, NameSegment))
  | UpgradeSuccess !(List.NonEmpty (NameSegment, NameSegment)) !(Map NameSegment NameSegment)
  | -- | Whether the scratch file has conflict markers.
    MergeFailure !ScratchFileHandoff !MergeSourceAndTarget !(Maybe MergeFileSize)
  | MergeFailureWithMergetool !MergeSourceAndTarget !Text !ExitCode
  | MergeSuccess !MergeSourceAndTarget
  | MergeSuccessFastForward !MergeSourceAndTarget
  | MergeConflictedAliases !MergeSourceOrTarget !(Defn (Name, Name) (Name, Name))
  | MergeConflictInvolvingBuiltin !(Defn Name Name)
  | MergeDefnsInLib !MergeSourceOrTarget
  | InstalledLibdep !(ProjectAndBranch ProjectName ProjectBranchName) !NameSegment
  | -- | The library, at this release, was already installed under this name in @lib@, so nothing was installed.
    LibdepAlreadyInstalled !(ProjectAndBranch ProjectName ProjectBranchName) !NameSegment
  | UseLibInstallNotPull !(ProjectAndBranch ProjectName ProjectBranchName)
  | PullIntoMissingBranch !(ReadRemoteNamespace Share.RemoteProjectBranch) !(ProjectAndBranch (Maybe ProjectName) ProjectBranchName)
  | NoMergeInProgress
  | Output'DebugSynhashTerm !TermReference !Hash !Text
  | ConflictedDefn !(Defn (Conflicted Name Referent) (Conflicted Name TypeReference))
  | IncoherentDeclDuringDelete !DeleteTarget !IncoherentDeclReason
  | IncoherentDeclDuringDiffBranch !DiffBranchArg !IncoherentDeclReason
  | IncoherentDeclDuringMerge !MergeSourceOrTarget !IncoherentDeclReason
  | IncoherentDeclDuringUpdate !IncoherentDeclReason
  | IncoherentDeclDuringUpgrade !IncoherentDeclReason
  | -- | A literal output message. Use this if it's too cumbersome to create a new Output constructor, e.g. for
    -- ephemeral progress messages that are just simple strings like "Loading branch..."
    Literal !(P.Pretty P.ColorText)
  | SyncPullError (Sync.SyncError SyncV2.PullError)
  | SyncFromCodebaseMissingProjectBranch (ProjectAndBranch ProjectName ProjectBranchName)
  | OpenCodebaseError CodebasePath OpenCodebaseError
  | UCMServerNotRunning
  | BranchSquashSuccess ({- source -} ProjectAndBranch Project ProjectBranch) ({- dest branch -} ProjectAndBranch Project ProjectBranch)
  | BranchUpdate'BranchChanged
  | SyncingFromTo CausalHash CausalHash
  | CantDeleteConstructor !(NESet Name)
  | CantDoThatDuring !Text {- "an upgrade" / "a merge" -} !Text {- "upgrade" / "merge" -}
  | ShowEmptyBranchDiff
  | ShowBranchDiff
      !(Merge.TwoWay DiffBranchArg)
      !(Merge.TwoWay PPE.PrettyPrintEnv)
      !(Merge.TwoWay (Map NameSegment (Merge.DiffOp CausalHash)))
      !( Merge.TwoWay
           ( Defns
               ( Map Name (Type Symbol Ann),
                 Map Name (Type Symbol Ann),
                 Map Name (Type Symbol Ann)
               )
               ( Map Name (DeclOrBuiltin Symbol Ann),
                 Map Name (DeclOrBuiltin Symbol Ann),
                 Map Name (DeclOrBuiltin Symbol Ann)
               )
           )
       )
      !(Maybe (Text, ExitCode))
  | ShowUpdateDiff
      !PPE.PrettyPrintEnvDecl
      -- PPE for old definitions (namespace names without file shadowing)
      !PPE.PrettyPrintEnvDecl
      -- New definitions (terms with body and type, types with refId and decl)
      !(Defns (Map Name (Term Symbol Ann, Type Symbol Ann)) (Map Name (TypeReferenceId, DD.Decl Symbol Ann)))
      -- Updated definitions: ((old term, old type), (new term, new type)) for terms,
      -- ((old refId, old decl), (new refId, new decl)) for types
      !(Defns (Map Name ((Term Symbol Ann, Type Symbol Ann), (Term Symbol Ann, Type Symbol Ann))) (Map Name ((TypeReferenceId, DD.Decl Symbol Ann), (TypeReferenceId, DD.Decl Symbol Ann))))
      -- Dependents that would be retypechecked (terms, types)
      !(DefnsF (Map Name) TermReferenceId TypeReferenceId)
  | StaleRun !PrettyPrintEnv !Name !(List.NonEmpty (Defn TermReference TypeReference)) !Bool {- True = found in file, False = found in codebase -}
  | InvalidCommentTarget Text
  | CommentedSuccessfully
  | CommentAborted
  | CommentFailed Text
  | AuthorNameRequired
  | ConfigValueGet ConfigKey (Maybe Text)
  | WatchDisabled
  | -- | Result of attempting to add a path to the watch list.
    -- First FilePath is the canonical path on success (Nothing on failure),
    -- second is the original path requested.
    WatchAddResult !(Maybe FilePath) !FilePath
  | -- `update` was attempted, but it would have either added or edited something in lib.*
    CantUpdateLib !(NESet Name)
  | -- | The user ran `mark.given <name>` and the marking was applied.
    -- The 'HQ'.HashQualified Name' identifies the name that was marked.
    MarkedGiven !(HQ'.HashQualified Name)
  | -- | The user ran `mark.given <name>` but the name was already
    -- tagged. Idempotent no-op.
    AlreadyMarkedGiven !(HQ'.HashQualified Name)
  | -- | The user ran `unmark.given <name>` and the tag was removed.
    UnmarkedGiven !(HQ'.HashQualified Name)
  | -- | The user ran `unmark.given <name>` but no sentinel was
    -- present. Idempotent no-op.
    NotMarkedGiven !(HQ'.HashQualified Name)
  | -- | Result of `givens`: the list of (name, referent) pairs in the
    -- current namespace whose metadata carries the given sentinel.
    ListGivens ![(Name, Referent)]
  | -- | The user ran `mark.given`/`unmark.given` on a name that
    -- resolves to more than one term. Carries the hash length to use
    -- when disambiguating, the name as written, and the candidates.
    GivenNameAmbiguous !Int !(HQ'.HashQualified Name) !(Set Referent)

data MoreEntriesThanShown = MoreEntriesThanShown | AllEntriesShown
  deriving (Eq, Show)

-- | What did we create a project branch from?
--
--   * Loose code
--   * Nothingness (we made an empty branch)
--   * Other branch (in another project)
--   * Parent branch (in this project)
data CreatedProjectBranchFrom
  = CreatedProjectBranchFrom'LooseCode Path.Absolute
  | CreatedProjectBranchFrom'Nothingness
  | CreatedProjectBranchFrom'OtherBranch (ProjectAndBranch Sqlite.Project Sqlite.ProjectBranch)
  | CreatedProjectBranchFrom'ParentBranch ProjectBranchName

-- | A branch was empty. But how do we refer to that branch?
data WhichBranchEmpty
  = WhichBranchEmptyHash ShortCausalHash
  | WhichBranchEmptyPath ProjectPath

data ShareError
  = ShareErrorDownloadEntities Share.DownloadEntitiesError
  | ShareErrorGetCausalHashByPath Sync.GetCausalHashByPathError
  | ShareErrorPull Sync.PullError
  | ShareErrorPullV2 SyncV2.PullError
  | ShareErrorTransport Sync.CodeserverTransportError
  | ShareErrorUploadEntities Share.UploadEntitiesError
  | ShareExpectedSquashedHead

data HistoryTail
  = EndOfLog CausalHash
  | MergeTail CausalHash [CausalHash]
  | PageEnd CausalHash Int -- PageEnd nextHash nextIndex
  deriving (Show)

data TestReportStats
  = CachedTests TotalCount CachedCount
  | NewlyComputed
  deriving (Show)

type TotalCount = Int -- total number of tests

type CachedCount = Int -- number of tests found in the cache

type ShowSuccesses = Bool -- whether to list results or just summarize

type ShowFailures = Bool -- whether to list results or just summarize

type SourceFileContents = Text

outputShouldUsePager :: Output -> Bool
outputShouldUsePager o = case o of
  -- These are typically non-interactive outputs, so we don't page them.
  LoadingFile {} -> False
  PulledInDependents {} -> False
  TypeErrorsInPulledIn {} -> False
  Typechecked {} -> False
  TypeErrors {} -> False
  UnresolvedImplicits {} -> False
  Evaluated {} -> False
  EvaluationFailure {} -> False
  _ -> True

-- | Like 'isFailure', except that an output that is only an empty result (a search that found nothing, a listing of an empty
-- namespace) is not a failure. A transcript test wants those to stop it, since an empty result usually means the test is
-- wrong, but an agent driving UCM through the MCP server needs the rest of its transcript to run.
isFailureForMcp :: Output -> Bool
isFailureForMcp o = isFailure o && not (isEmptyResult o)
  where
    isEmptyResult = \case
      ListNames _ _ tys tms -> null tms && null tys
      ListOfDefinitions _ _ _ ds -> null ds
      ListStructuredFind tms -> null tms
      ListTextFind _ tms -> null tms
      ListShallow _ es -> null es
      NoExactTypeMatches -> True
      BranchEmpty {} -> True
      NamespaceEmpty {} -> True
      _ -> False

-- | 'isFailureForMcp' for numbered outputs: a diff of two identical namespaces is just an empty result.
isNumberedFailureForMcp :: NumberedOutput -> Bool
isNumberedFailureForMcp o = isNumberedFailure o && not (isEmptyDiff o)
  where
    isEmptyDiff = \case
      ShowDiffNamespace _ _ _ bd -> BD.isEmpty bd
      _ -> False

isFailure :: Output -> Bool
isFailure o = case o of
  DeleteFailure {} -> True
  UpdateTypecheckingFailure {} -> True
  UpdateTypecheckingFailure2 {} -> True
  AmbiguousCloneLocal {} -> True
  AmbiguousCloneRemote {} -> True
  ClonedProjectBranch {} -> False
  NoLastRunResult {} -> True
  SaveTermNameConflict {} -> True
  RunResult {} -> False
  Success {} -> False
  NoUnisonFile {} -> True
  InvalidSourceName {} -> True
  SourceLoadFailed {} -> True
  NoMainFunction {} -> True
  BadMainFunction {} -> True
  CreatedNewBranch {} -> False
  BranchAlreadyExists {} -> True
  -- we do a global search after finding no local matches, so let's not call this a failure yet
  FindNoLocalMatches {} -> False
  NoExactTypeMatches -> True
  BranchEmpty {} -> True
  EmptyLooseCodePush {} -> True
  EmptyProjectBranchPush {} -> True
  TypeAlreadyExists {} -> True
  TypeParseError {} -> True
  ParseResolutionFailures {} -> True
  TypeHasFreeVars {} -> True
  TermAlreadyExists {} -> True
  LabeledReferenceAmbiguous {} -> True
  LabeledReferenceNotFound {} -> True
  DeleteNameAmbiguous {} -> True
  TermAmbiguous {} -> True
  BranchHashAmbiguous {} -> True
  BadName {} -> True
  BadNamespace {} -> True
  BranchNotFound {} -> True
  TermAndOrTypeNameNotFound {} -> True
  TypeNotFound {} -> True
  TypeNotFound' {} -> True
  TermNotFound {} -> True
  MoveNothingFound {} -> True
  MoveToResult {} -> False
  MoveToConflicts {} -> True
  RenameResult {} -> False
  TermNotFound' {} -> True
  SearchTermsNotFound ts -> not (null ts)
  SearchTermsNotFoundDetailed _ misses otherHits -> not (null misses && null otherHits)
  DeleteBranchConfirmation {} -> False
  DeleteEverythingConfirmation -> False
  MoveRootBranchConfirmation -> False
  MovedOverExistingBranch {} -> False
  DeletedEverything -> False
  ListNames _ _ tys tms -> null tms && null tys
  GlobalListNames {} -> False
  ListOfDefinitions _ _ _ ds -> null ds
  GlobalFindBranchResults _ _ _ _ -> False
  ListStructuredFind tms -> null tms
  ListTextFind _ tms -> null tms
  SlurpOutput _ _ sr -> not $ SR.isOk sr
  ParseErrors {} -> True
  TypeWarns {} -> False
  TypeErrors {} -> True
  UnresolvedImplicits {} -> True
  CompilerBugs {} -> True
  DisplayConflicts {} -> False
  BundleWritten {} -> False
  BundleFailed {} -> True
  EvaluationFailure {} -> True
  Evaluated {} -> False
  LoadingFile {} -> False
  PulledInDependents {} -> False
  TypeErrorsInPulledIn {} -> False
  Typechecked {} -> False
  LoadedDefinitionsToSourceFile {} -> False
  DisplayDefinitions {} -> False
  NoDocumentation {} -> False
  DisplayRendered {} -> False
  TestIncrementalOutputStart {} -> False
  TestIncrementalOutputEnd {} -> False
  NothingToUndo -> True
  NothingToRedo -> True
  BustedBuiltins {} -> True
  NoConfiguredRemoteMapping {} -> True
  ConfiguredRemoteMappingParseError {} -> True
  PatchInvolvesExternalDependents {} -> True
  StartOfCurrentPathHistory -> True
  NotImplemented -> True
  DumpNumberedArgs {} -> False
  DumpBitBooster {} -> False
  NoBranchWithHash {} -> True
  PullAlreadyUpToDate {} -> False
  PullSuccessful {} -> False
  MergeOverEmpty {} -> False
  MergeAlreadyUpToDate2 {} -> False
  ListShallow _ es -> null es
  HashAmbiguous {} -> True
  ShowReflog {} -> False
  HelpMessage {} -> True
  NoOp -> False
  ListDependencies {} -> False
  ListDependents {} -> False
  TermMissingType {} -> True
  DumpUnisonFileHashes _ x y z -> x == mempty && y == mempty && z == mempty
  NamespaceEmpty {} -> True
  GistCreated {} -> False
  InitiateAuthFlow {} -> False
  UnknownCodeServer {} -> True
  CredentialFailureMsg {} -> True
  PrintVersion {} -> False
  IntegrityCheck r ->
    case r of
      NoIntegrityErrors -> False
      IntegrityErrorDetected {} -> True
  ShareError {} -> True
  ViewOnShare {} -> False
  DisplayDebugCompletions completions -> null completions
  DisplayDebugLSPNameCompletions {} -> False
  DebugDisplayFuzzyOptions {} -> False
  DebugFuzzyOptionsIncorrectArgs {} -> True
  DebugFuzzyOptionsNoCommand {} -> True
  DebugFuzzyOptionsNoResolver {} -> True
  DebugTerm {} -> False
  DebugDecl {} -> False
  AnnotatedFoldRanges {} -> False
  DisplayDebugNameDiff {} -> False
  ClearScreen -> False
  PulledEmptyBranch {} -> False
  CreatedProject {} -> False
  CreatedProjectBranch {} -> False
  CreatedRemoteProject {} -> False
  CreatedRemoteProjectBranch {} -> False
  InvalidProjectName {} -> True
  InvalidProjectBranchName {} -> True
  InvalidStructuredFindReplace {} -> True
  InvalidStructuredFind {} -> True
  InvalidRewriteSpec {} -> True
  EditDestinationNotUnisonFile {} -> True
  ProjectNameAlreadyExists {} -> True
  ProjectNameRequiresUserSlug {} -> True
  NotOnProjectBranch {} -> True
  NoAssociatedRemoteProject {} -> True
  NoAssociatedRemoteProjectBranch {} -> True
  ProjectAndBranchNameAlreadyExists {} -> True
  LocalProjectDoesntExist {} -> True
  LocalProjectBranchDoesntExist {} -> True
  LocalProjectNorProjectBranchExist {} -> True
  RemoteProjectDoesntExist {} -> True
  RemoteProjectBranchDoesntExist {} -> True
  RemoteProjectBranchDoesntExist'Push {} -> True
  RemoteProjectReleaseIsDeprecated {} -> True
  RemoteProjectPublishedReleaseCannotBeChanged {} -> True
  RemoteProjectBranchHeadMismatch {} -> True
  Unauthorized {} -> True
  ServantClientError {} -> True
  ShareText {} -> False
  ShareDocs {} -> False
  ShareFailed {} -> True
  ShareDefinitionMatches {} -> False
  MarkdownOut {} -> False
  NotImplementedYet {} -> True
  RemoteProjectBranchIsUpToDate {} -> False
  DownloadedEntities {} -> False
  UploadedEntities {} -> False
  DraftingRelease {} -> False
  CannotCreateReleaseBranchWithBranchCommand {} -> True
  RenamedProject {} -> False
  OutputRewrittenFile {} -> False
  RenamedProjectBranch {} -> False
  CantRenameBranchTo {} -> True
  FetchingLatestReleaseOfBase {} -> False
  FailedToFetchLatestReleaseOfBase {} -> True
  HappyCoding {} -> False
  ProjectHasNoReleases {} -> True
  UpgradeFailure {} -> True
  UpgradeSuccess {} -> False
  MergeFailure {} -> True
  MergeFailureWithMergetool {} -> True
  MergeSuccess {} -> False
  MergeSuccessFastForward {} -> False
  MergeConflictedAliases {} -> True
  MergeConflictInvolvingBuiltin {} -> True
  MergeDefnsInLib {} -> True
  InstalledLibdep {} -> False
  LibdepAlreadyInstalled {} -> False
  UseLibInstallNotPull {} -> False
  PullIntoMissingBranch {} -> True
  NoMergeInProgress {} -> True
  Output'DebugSynhashTerm {} -> False
  ConflictedDefn {} -> True
  IncoherentDeclDuringDelete {} -> True
  IncoherentDeclDuringDiffBranch {} -> True
  IncoherentDeclDuringMerge {} -> True
  IncoherentDeclDuringUpdate {} -> True
  IncoherentDeclDuringUpgrade {} -> True
  Literal _ -> False
  SyncPullError {} -> True
  SyncFromCodebaseMissingProjectBranch {} -> True
  OpenCodebaseError {} -> True
  UCMServerNotRunning -> True
  BranchSquashSuccess {} -> False
  BranchUpdate'BranchChanged {} -> True
  SyncingFromTo {} -> False
  CantDeleteConstructor {} -> True
  CantDoThatDuring {} -> True
  ShowEmptyBranchDiff {} -> False
  ShowBranchDiff {} -> False
  ShowUpdateDiff {} -> False
  StaleRun {} -> True
  InvalidCommentTarget {} -> True
  CommentedSuccessfully {} -> False
  CommentAborted {} -> True
  CommentFailed {} -> True
  AuthorNameRequired {} -> True
  ConfigValueGet {} -> False
  WatchDisabled -> True
  WatchAddResult Nothing _ -> True
  WatchAddResult (Just _) _ -> False
  CantUpdateLib _ -> True
  MarkedGiven {} -> False
  AlreadyMarkedGiven {} -> False
  UnmarkedGiven {} -> False
  NotMarkedGiven {} -> False
  GivenNameAmbiguous {} -> True
  ListGivens {} -> False

isNumberedFailure :: NumberedOutput -> Bool
isNumberedFailure = \case
  AmbiguousMainFunction {} -> True
  AmbiguousReset {} -> True
  AmbiguousSwitch {} -> True
  CantDeleteNamespace {} -> True
  DeletedDespiteDependents {} -> False
  History {} -> False
  ListBranches {} -> False
  ListProjects {} -> False
  ShowDiffAfterCreateAuthor {} -> False
  ShowDiffAfterDeleteBranch {} -> False
  ShowDiffAfterModifyBranch {} -> False
  ShowDiffAfterPull {} -> False
  ShowDiffAfterUndo {} -> False
  ShowDiffAfterRedo {} -> False
  ShowDiffNamespace _ _ _ bd -> BD.isEmpty bd
  ListNamespaceDependencies {} -> False
  TestResults _ _ _ _ _ fails -> not (null fails)
  Output'Todo {} -> False
  ShowProjectBranchReflog {} -> False
  DeletedDefinitions {} -> False
  WatchList {} -> False
  WatchRemoved _ failedPaths _ -> not (null failedPaths)
