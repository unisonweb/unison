-- | @upgrade@ input handler.
module Unison.Codebase.Editor.HandleInput.Upgrade
  ( handleUpgrade,
  )
where

import Control.Lens qualified as Lens
import Control.Monad.Reader (ask)
import Control.Monad.State.Strict (State)
import Control.Monad.State.Strict qualified as State
import Control.Monad.Trans.Writer.CPS (WriterT)
import Control.Monad.Trans.Writer.CPS qualified as Writer
import Data.Char qualified as Char
import Data.Containers.ListUtils qualified as List
import Data.List qualified as List
import Data.List.NonEmpty (pattern (:|))
import Data.List.NonEmpty qualified as List (NonEmpty)
import Data.List.NonEmpty qualified as List.NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import TextBuilder qualified
import U.Codebase.Sqlite.DbId (ProjectId)
import U.Codebase.Sqlite.Project (Project (..))
import U.Util.Text qualified as Text (unsafeToInt)
import Unison.Cli.Monad (Cli)
import Unison.Cli.Monad qualified as Cli
import Unison.Cli.MonadUtils qualified as Cli
import Unison.Cli.Pretty qualified as Pretty
import Unison.Cli.ProjectUtils qualified as Cli
import Unison.Cli.ScratchFile qualified as ScratchFile
import Unison.Cli.UpdateUtils (checkDependentSyntax, getNamespaceDependentsOf, hydrateMergeRefs, makeUniqueTypeGuids, nameHydratedRefIds, parseAndTypecheck, subtractDependents)
import Unison.Codebase qualified as Codebase
import Unison.Codebase.Branch (Branch0)
import Unison.Codebase.Branch qualified as Branch
import Unison.Codebase.Editor.HandleInput.Branch (CreateFrom (..))
import Unison.Codebase.Editor.HandleInput.Branch qualified as HandleInput.Branch
import Unison.Codebase.Editor.HandleInput.Update2 (typecheckedUnisonFileToBranchUpdates)
import Unison.Codebase.Editor.NamespaceMarks qualified as NamespaceMarks
import Unison.Codebase.Editor.Output qualified as Output
import Unison.Codebase.Path qualified as Path
import Unison.Codebase.ProjectPath qualified as PP
import Unison.Codebase.SourceMarks qualified as SourceMarks
import Unison.CommandLine.InputPatterns qualified as InputPatterns
import Unison.DeclCoherencyCheck qualified as DeclCoherencyCheck
import Unison.DeclNameLookup (DeclNameLookup (..))
import Unison.HashQualifiedPrime qualified as HQ'
import Unison.Merge.TypeDefinition qualified as TypeDefinition
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.NameSegment (NameSegment)
import Unison.NameSegment qualified as NameSegment
import Unison.NameSegment.Internal (NameSegment (NameSegment))
import Unison.Names qualified as Names
import Unison.NamesUtils qualified as NamesUtils
import Unison.Prelude
import Unison.PrettyPrintEnv qualified as PPE
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.PrettyPrintEnvDecl (PrettyPrintEnvDecl (..))
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Project (ProjectBranchName)
import Unison.Reference (TermReference, TermReferenceId, TypeReference, TypeReferenceId)
import Unison.Referent (Referent)
import Unison.Referent qualified as Referent
import Unison.Sqlite (Transaction)
import Unison.Syntax.ImplicitFilePrinter qualified as ImplicitFilePrinter
import Unison.Syntax.NameSegment qualified as NameSegment (toEscapedText)
import Unison.Syntax.Parser qualified as Parser
import Unison.Syntax.SourceFilePrinter qualified as SourceFilePrinter
import Unison.UnconflictedLocalDefnsView qualified
import Unison.Util.Alphabetical (sortAlphabeticallyOn)
import Unison.Util.BiMultimap qualified as BiMultimap
import Unison.Util.Defns (Defns (..), DefnsF, zipDefnsWith)
import Unison.Util.Map qualified as Map
import Unison.Util.Pretty (ColorText, Pretty)
import Unison.Util.Pretty qualified as Pretty
import Unison.Util.Relation (Relation)
import Unison.Util.Relation qualified as Relation
import Unison.Util.Set qualified as Set
import Witch (unsafeFrom)

handleUpgrade :: [NameSegment] -> Cli ()
handleUpgrade names0 = do
  namePairs <-
    let loop = \case
          old : new : names1 -> do
            when (old == new) do
              Cli.returnEarly $
                Output.Literal (Pretty.wrap ("I can't upgrade" <> Pretty.prettyLibdepName old <> "to itself!"))
            ((old, new) :) <$> loop names1
          [] -> pure []
          [_] ->
            Cli.returnEarly $
              Output.Literal $
                Pretty.wrap
                  (InputPatterns.makeExample' InputPatterns.upgrade <> "takes an even number of arguments.")
     in loop names0
  case List.NonEmpty.nonEmpty (List.nubOrd namePairs) of
    Just namePairs1 -> handleUpgrade1 namePairs1
    -- I don't think the CLI actually lets you get here, because zero-arg `upgrade` kicks off FZF
    Nothing ->
      Cli.returnEarly $
        Output.Literal $
          Pretty.wrap (InputPatterns.makeExample' InputPatterns.upgrade <> "takes at least two arguments.")

handleUpgrade1 :: List.NonEmpty (NameSegment, NameSegment) -> Cli ()
handleUpgrade1 namePairs = do
  env <- ask
  pp <- Cli.getCurrentProjectPath

  when pp.branch.isUpdate (Cli.returnEarly (Output.CantDoThatDuring "an update" "update"))
  when pp.branch.isUpgrade (Cli.returnEarly (Output.CantDoThatDuring "an upgrade" "upgrade"))
  when pp.branch.isMerge (Cli.returnEarly (Output.CantDoThatDuring "a merge" "merge"))

  let makeUpgradeInfo (oldName, newName) = do
        let oldPath = Path.Absolute (Path.fromList [NameSegment.libSegment, oldName])
        let newPath = Path.Absolute (Path.fromList [NameSegment.libSegment, newName])

        oldNamespace <- Cli.expectBranch0AtPath' (Path.AbsolutePath' oldPath)
        newLocalDefns <- Branch.deepDefns . Branch.deleteLibdeps <$> Cli.expectBranch0AtPath' (Path.AbsolutePath' newPath)

        pure
          UpgradeInfo
            { oldName,
              oldNamespace,
              oldDeepDefns = Branch.deepDefns oldNamespace,
              oldLocalDefns = Branch.deepDefns (Branch.deleteLibdeps oldNamespace),
              newName,
              newLocalDefns
            }

  currentNamespace <- Cli.getCurrentProjectRoot
  let currentNamespace0 = Branch.head currentNamespace

  upgradeInfos <-
    traverse makeUpgradeInfo namePairs

  let deleteAllOlds namespace =
        List.foldl' (\acc info -> Branch.deleteLibdep info.oldName acc) namespace upgradeInfos

  let currentNamespaceSansOlds0 = deleteAllOlds currentNamespace0
  let currentDeepDefnsSansOlds = Branch.deepDefns currentNamespaceSansOlds0

  -- Assert that the namespace doesn't have any conflicted names
  unconflictedView <-
    Branch.asUnconflicted currentNamespace0
      & onLeft (Cli.returnEarly . Output.ConflictedDefn)

  -- High-level idea: we are trying to perform substitution in every term that depends on something in `old` with the
  -- corresponding thing in `new`, by first rendering the user's code with a particular pretty-print environment, then
  -- parsing it back in a particular parsing environment.
  --
  -- For example, if a user with the namespace
  --
  --     lib.old.foo#oldfoo = 17
  --     lib.new.foo#newfoo = 18
  --     mything#mything    = #oldfoo + 10
  --
  -- runs `upgrade old new`, we will first render
  --
  --     mything#mything    = #oldfoo + 10
  --
  -- as
  --
  --     mything = foo + 10
  --
  -- (note, "foo" here is the shortest unambiguous suffix of all names minus those in `old`), then parse it back in the
  -- parsing environment with names
  --
  --     lib.new.foo = #newfoo
  --
  -- resulting in
  --
  --     mything#mything2 = #newfoo + 10

  (declNameLookup, dependents, dependentsRefs, hydratedDependents) <-
    Cli.runTransactionWithRollback \rollback -> do
      -- Assert that the namespace doesn't have any incoherent decls
      declNameLookup <-
        Codebase.getBranchDeclNameLookup env.codebase (Branch.namespaceHash currentNamespace) unconflictedView
          & onLeftM (rollback . Output.IncoherentDeclDuringUpgrade . DeclCoherencyCheck.asOneRandomIncoherentDeclReason)

      dependents <-
        getNamespaceDependentsOf
          unconflictedView.defns
          (upgradeInfosToDependencies upgradeInfos (Branch.deepDefnsRefs currentNamespaceSansOlds0))

      let dependentsRefs :: DefnsF Set TermReferenceId TypeReferenceId
          dependentsRefs =
            bimap Map.elemsSet Map.elemsSet dependents

      hydratedDependents0 <-
        hydrateMergeRefs env.codebase dependentsRefs

      let hydratedDependents1 =
            nameHydratedRefIds dependents hydratedDependents0

      pure (declNameLookup, dependents, dependentsRefs, hydratedDependents1)

  parsingEnv <- Cli.makeParsingEnv pp (Names.fromRelations currentDeepDefnsSansOlds)
  let ppe =
        PPED.leftBiased
          [ makeOldDepPPE upgradeInfos currentDeepDefnsSansOlds,
            PPED.makePPED
              (PPE.namer (Names.fromUnconflictedReferenceIds dependents))
              (PPE.suffixifyByName (Names.fromRelations currentDeepDefnsSansOlds)),
            PPED.makePPED
              (PPE.hqNamer 10 (Names.fromRelations currentDeepDefnsSansOlds))
              (PPE.suffixifyByHash (Names.fromRelations currentDeepDefnsSansOlds))
          ]
  unless (Parser.allowImplicitSyntax parsingEnv) (checkDependentSyntax env.codebase (TypeDefinition.declarationsOnly hydratedDependents) [a | (_, TypeDefinition.Alias a) <- Map.elems hydratedDependents.types])
  rendered <-
    if Parser.allowImplicitSyntax parsingEnv
      then
        TypeDefinition.renderWithAliases ppe (ImplicitFilePrinter.renderMarkedDefns (SourceMarks.fromBranch currentNamespace0) declNameLookup ppe Set.empty) hydratedDependents
          & onLeft (Cli.returnEarly . Output.SourceFileRenderingFailure . SourceFilePrinter.MissingClassFields)
      else pure (TypeDefinition.renderDefns declNameLookup ppe Set.empty (over (#terms . Lens.mapped) snd hydratedDependents))
  let prettyUnisonFile = makePrettyUnisonFile rendered

  typecheckedUnisonFile <- do
    parseAndTypecheck prettyUnisonFile parsingEnv & onNothingM do
      uniqueTypeGuidsByName <-
        Cli.runTransaction (makeUniqueTypeGuids (BiMultimap.range unconflictedView.defns.types))

      (_, temporaryBranch) <-
        HandleInput.Branch.createBranch
          (textualDescriptionOfUpgrade upgradeInfos)
          ( CreateFrom'Upgrade
              (pp.branch, Branch.headHash currentNamespace, uniqueTypeGuidsByName)
              ( unconflictedView.defns
                  & NamesUtils.byName
                  & subtractDependents dependentsRefs
                  & NamespaceMarks.rebuild currentNamespace0
                  & Branch.setLibdeps
                    (Branch.getAt0 (Path.singleton NameSegment.libSegment) currentNamespaceSansOlds0)
                  & (`Branch.cons` currentNamespace)
              )
          )
          pp.project
          (findTemporaryBranchName pp.project.projectId ((\info -> (info.oldName, info.newName)) <$> upgradeInfos))
      scratchFilePath <-
        ScratchFile.writeActionScratchFile
          "upgrade"
          (foldMap (\info -> [NameSegment.toUnescapedText info.oldName, "to", NameSegment.toUnescapedText info.newName]) upgradeInfos)
          ( into @Text pp.project.name
              : into @Text pp.branch.name
              : into @Text (Branch.headHash currentNamespace)
              : foldMap (\info -> [NameSegment.toUnescapedText info.oldName, NameSegment.toUnescapedText info.newName]) upgradeInfos
          )
          (Pretty.toPlain 80 prettyUnisonFile)
      Cli.returnEarly
        ( Output.UpgradeFailure
            Output.ScratchFileHandoff
              { action = "upgrade",
                scratchFile = scratchFilePath,
                temporaryBranch,
                baseBranch = pp.branch.name,
                project = pp.project.name,
                loadFirst = isNothing env.watchState
              }
            ((\info -> (info.oldName, info.newName)) <$> upgradeInfos)
        )

  branchUpdates <-
    Cli.runTransactionWithRollback \abort -> do
      Codebase.addDefsToCodebase env.codebase typecheckedUnisonFile
      typecheckedUnisonFileToBranchUpdates
        abort
        (\typeName -> Right (Map.lookup typeName declNameLookup.declToConstructors))
        typecheckedUnisonFile

  let (unmanglings, newLibdeps) =
        currentNamespace0
          -- Start with the current namespace's libdeps
          & view Branch.libdeps_
          -- Delete all "old"
          & (`Map.withoutKeys` foldMap (\info -> Set.singleton info.oldName) upgradeInfos)
          -- Unmangle all "new", if possible, e.g. rename `foo__2` to `foo` if `foo` is available
          & State.runState (Writer.execWriterT (traverse_ (\info -> maybeUnmangle info.newName) upgradeInfos))
        where
          -- If new name ends in `__N`, that looks like a name we generated due to a name clash (e.g. by installing a
          -- `main` branch of an unreleased dependency more than once), so we remove it, if possible.
          maybeUnmangle :: NameSegment -> WriterT (Map NameSegment NameSegment) (State (Map NameSegment libdep)) ()
          maybeUnmangle newName =
            whenJust (unsnocUnderscoreUnderscoreNumber (NameSegment.toUnescapedText newName)) \(NameSegment -> newNameWithoutSuffix, _) -> do
              libdeps <- State.get
              when (Map.notMember newNameWithoutSuffix libdeps) do
                let (libdep, libdeps1) = Map.deleteLookupJust newName libdeps
                Writer.tell (Map.singleton newName newNameWithoutSuffix)
                State.put (Map.insert newNameWithoutSuffix libdep libdeps1)

  Cli.stepAt
    (textualDescriptionOfUpgrade upgradeInfos)
    ( PP.toRoot pp,
      set Branch.libdeps_ newLibdeps . Branch.batchUpdates branchUpdates
    )

  Cli.respond (Output.UpgradeSuccess namePairs unmanglings)
  where
    textualDescriptionOfUpgrade :: List.NonEmpty UpgradeInfo -> Text
    textualDescriptionOfUpgrade infos =
      Text.unwords $
        "upgrade"
          : concatMap
            (\info -> [NameSegment.toEscapedText info.oldName, NameSegment.toEscapedText info.newName])
            (toList infos)

makePrettyUnisonFile :: DefnsF (Map Name) (Pretty ColorText) (Pretty ColorText) -> Pretty ColorText
makePrettyUnisonFile dependents =
  "-- The definitions below no longer typecheck after upgrading."
    <> Pretty.newline
    <> "-- Please fix the errors, then run `update`."
    <> Pretty.newline
    <> Pretty.newline
    <> renderDefns dependents.types
    <> renderDefns dependents.terms
  where
    renderDefns :: Map Name (Pretty ColorText) -> Pretty ColorText
    renderDefns =
      foldMap (\(_, defn) -> defn <> Pretty.newline <> Pretty.newline)
        . sortAlphabeticallyOn fst
        . Map.toList

data UpgradeInfo = UpgradeInfo
  { oldName :: NameSegment,
    oldNamespace :: Branch0 IO,
    oldDeepDefns :: Defns (Relation Referent Name) (Relation TypeReference Name),
    oldLocalDefns :: Defns (Relation Referent Name) (Relation TypeReference Name),
    newName :: NameSegment,
    newLocalDefns :: Defns (Relation Referent Name) (Relation TypeReference Name)
  }

upgradeInfosToDependencies :: List.NonEmpty UpgradeInfo -> DefnsF Set TermReference TypeReference -> DefnsF Set TermReference TypeReference
upgradeInfosToDependencies infos currentNamespaceSansOlds =
  fold
    [ -- old definitions that aren't in their new counterpart
      foldMap
        ( \info ->
            zipDefnsWith
              ( let f = Set.mapMaybe Referent.toTermReference . Relation.dom
                 in \old new -> f old `Set.difference` f new
              )
              (\old new -> Relation.dom old `Set.difference` Relation.dom new)
              info.oldLocalDefns
              info.newLocalDefns
        )
        infos,
      -- transitive deps that aren't named in current namespace after subtracting all old definitions
      zipDefnsWith Set.difference Set.difference transitiveDeps currentNamespaceSansOlds
    ]
  where
    transitiveDeps :: DefnsF Set TermReference TypeReference
    transitiveDeps =
      foldMap transitiveDepsOf infos

    transitiveDepsOf :: UpgradeInfo -> DefnsF Set TermReference TypeReference
    transitiveDepsOf info =
      info.oldNamespace
        & view Branch.libdeps_
        & foldMap (Branch.deepDefnsRefs . Branch.head)

makeOldDepPPE :: List.NonEmpty UpgradeInfo -> Defns (Relation Referent Name) (Relation TypeReference Name) -> PrettyPrintEnvDecl
makeOldDepPPE infos currentDeepNamesSansOlds =
  let makePPE suffixifier =
        PPE.PrettyPrintEnv termToNames typeToNames
        where
          inOldAndNewNamespaces ::
            (Ord ref) =>
            (Defns (Relation Referent Name) (Relation TypeReference Name) -> Relation ref Name) ->
            ref ->
            UpgradeInfo ->
            Bool
          inOldAndNewNamespaces which ref info =
            Relation.memberDom ref (which info.oldDeepDefns)
              && Relation.memberDom ref (which info.newLocalDefns)

          hasNewLocalDefnsForOldLocalNames ::
            (Ord ref) =>
            (Defns (Relation Referent Name) (Relation TypeReference Name) -> Relation ref Name) ->
            ref ->
            UpgradeInfo ->
            Bool
          hasNewLocalDefnsForOldLocalNames which ref info =
            not (Map.null (Relation.range (which info.newLocalDefns) `Map.restrictKeys` theOldLocalNames))
            where
              theOldLocalNames = Relation.lookupDom ref (which info.oldLocalDefns)

          onlyInOldNamespace ::
            (Ord ref) =>
            (Defns (Relation Referent Name) (Relation TypeReference Name) -> Relation ref Name) ->
            ref ->
            UpgradeInfo ->
            Bool
          onlyInOldNamespace which ref info =
            inOldNamespace && not inCurrentNamespaceSansOlds
            where
              inOldNamespace :: Bool
              inOldNamespace =
                Relation.memberDom ref (which info.oldDeepDefns)

              inCurrentNamespaceSansOlds :: Bool
              inCurrentNamespaceSansOlds =
                Relation.memberDom ref (which currentDeepNamesSansOlds)

          termToNames :: Referent -> [(HQ'.HashQualified Name, HQ'.HashQualified Name)]
          termToNames ref
            | any (inOldAndNewNamespaces (.terms) ref) infos = []
            | Just info <- List.find (hasNewLocalDefnsForOldLocalNames (.terms) ref) infos =
                PPE.makeTermNames (fakeLocalNames info) suffixifier ref
            | Just info <- List.find (onlyInOldNamespace (.terms) ref) infos =
                PPE.makeTermNames (fullOldDeepNames info) PPE.dontSuffixify ref
            | otherwise = []

          typeToNames :: TypeReference -> [(HQ'.HashQualified Name, HQ'.HashQualified Name)]
          typeToNames ref
            | any (inOldAndNewNamespaces (.types) ref) infos = []
            | Just info <- List.find (hasNewLocalDefnsForOldLocalNames (.types) ref) infos =
                PPE.makeTypeNames (fakeLocalNames info) suffixifier ref
            | Just info <- List.find (onlyInOldNamespace (.types) ref) infos =
                PPE.makeTypeNames (fullOldDeepNames info) PPE.dontSuffixify ref
            | otherwise = []
   in PrettyPrintEnvDecl
        { unsuffixifiedPPE = makePPE PPE.dontSuffixify,
          suffixifiedPPE = makePPE (PPE.suffixifyByHash (Names.fromRelations currentDeepNamesSansOlds))
        }
  where
    -- "full" means "with lib.old.* prefix"
    fullOldDeepNames info =
      PPE.namer $
        Names.prefix0
          (Name.fromReverseSegments (info.oldName :| [NameSegment.libSegment]))
          (Names.fromRelations info.oldDeepDefns)
    fakeLocalNames info =
      PPE.namer $
        Names.prefix0
          (Name.fromReverseSegments (info.newName :| [NameSegment.libSegment]))
          (Names.fromRelations info.oldLocalDefns)

-- @findTemporaryBranchName projectId names@ finds some unused branch name in @projectId@ with a name
-- like "upgrade-<oldDepName>-to-<newDepName>", if names is a singleton list (the common case of upgrading one library).
-- If multiple libraries are being upgraded simultaneously, though, we just use a a generic name like "upgrade-2", since
-- otherwise the name might get too long.
findTemporaryBranchName :: ProjectId -> List.NonEmpty (NameSegment, NameSegment) -> Transaction ProjectBranchName
findTemporaryBranchName projectId = \case
  (oldDepName, newDepName) :| [] -> do
    Cli.findTemporaryBranchName projectId $
      -- First try something like
      --
      --   upgrade-unison_base_3_0_0-to-unison_base_4_0_0
      --
      -- and if that fails (which it shouldn't, but may because of symbols or something), back off to some
      -- more-guaranteed-to-work mangled name like
      --
      --   upgrade-unisonbase300-to-unisonbase400
      tryFrom @Text (mk oldDepText newDepText)
        & fromRight (unsafeFrom @Text (mk (scrub oldDepText) (scrub newDepText)))
    where
      mk :: Text -> Text -> Text
      mk old new =
        TextBuilder.toText ("upgrade-" <> TextBuilder.text old <> "-to-" <> TextBuilder.text new)

      scrub :: Text -> Text
      scrub =
        Text.filter Char.isAlphaNum

      oldDepText = NameSegment.toEscapedText oldDepName
      newDepText = NameSegment.toEscapedText newDepName
  _ ->
    Cli.findTemporaryBranchName projectId (unsafeFrom @Text @ProjectBranchName "upgrade")

-- >>> unsnocUnderscoreUnderscoreNumber "unison_base_main__13"
-- Just ("unison_base_main",13)
--
-- >>> unsnocUnderscoreUnderscoreNumber "unison_base_4_0_2"
-- Nothing
unsnocUnderscoreUnderscoreNumber :: Text -> Maybe (Text, Int)
unsnocUnderscoreUnderscoreNumber text =
  let digits = Text.takeWhileEnd Char.isDigit text
      numDigits = Text.length digits
   in if numDigits > 0 && ("__" `Text.isSuffixOf` Text.dropEnd numDigits text)
        then Just (Text.dropEnd (numDigits + 2) text, Text.unsafeToInt digits)
        else Nothing
