module Unison.Cli.TypeCheck
  ( computeTypecheckingEnvironment,
    computeTypecheckingEnvironmentWithGivens,
    typecheckTerm,
    typecheckFileWithGivens,
  )
where

import Data.Map.Strict qualified as Map
import Unison.Codebase (Codebase)
import Unison.Codebase qualified as Codebase
import Unison.Codebase.Branch (Branch0)
import Unison.Codebase.Givens qualified as Givens
import Unison.FileParsers qualified as FileParsers
import Unison.Parser.Ann (Ann (..))
import Unison.Prelude
import Unison.Reference (TermReference)
import Unison.Result qualified as Result
import Unison.Sqlite qualified as Sqlite
import Unison.Symbol (Symbol (Symbol))
import Unison.Term (Term)
import Unison.Type (Type)
import Unison.Typechecker qualified as Typechecker
import Unison.Typechecker.GivenResolver qualified as Given
import Unison.Typechecker.Variance qualified as Variance
import Unison.UnisonFile (UnisonFile)
import Unison.UnisonFile qualified as UF
import Unison.Var qualified as Var

computeTypecheckingEnvironment ::
  FileParsers.ShouldUseTndr Sqlite.Transaction ->
  Codebase IO Symbol Ann ->
  [Type Symbol Ann] ->
  UnisonFile Symbol Ann ->
  Sqlite.Transaction (Typechecker.Env Symbol Ann)
computeTypecheckingEnvironment shouldUseTndr codebase ambientAbilities unisonFile =
  FileParsers.computeTypecheckingEnvironment
    shouldUseTndr
    ambientAbilities
    (Codebase.typeLookupForDependencies codebase)
    unisonFile

-- | Build a checked dictionary pool and include its dependencies in the
-- environment. Callers decide which namespace is in scope and how to report
-- missing marked references; collection retains every alias, including lib.
computeTypecheckingEnvironmentWithGivens ::
  FileParsers.ShouldUseTndr Sqlite.Transaction ->
  Codebase IO Symbol Ann ->
  [Type Symbol Ann] ->
  Branch0 m ->
  UnisonFile Symbol Ann ->
  Sqlite.Transaction (Either (Set TermReference) (Typechecker.Env Symbol Ann, [Given.Given Symbol Ann]))
computeTypecheckingEnvironmentWithGivens tdnr codebase abilities branch =
  FileParsers.computeTypecheckingEnvironmentWithGivens
    tdnr
    abilities
    (Codebase.typeLookupForDependencies codebase)
    (Givens.givenTermNames branch)

-- | Check a source file against the visible namespace's exact dictionary set.
typecheckFileWithGivens ::
  FileParsers.ShouldUseTndr Sqlite.Transaction ->
  Codebase IO Symbol Ann ->
  [Type Symbol Ann] ->
  Branch0 m ->
  UnisonFile Symbol Ann ->
  Sqlite.Transaction (Result.Result (Seq (Result.Note Symbol Ann)) (UF.TypecheckedUnisonFile Symbol Ann))
typecheckFileWithGivens tdnr codebase abilities branch =
  FileParsers.synthesizeFileInNamespace tdnr abilities (Codebase.typeLookupForDependencies codebase) (Givens.givenTermNames branch)

typecheckTerm ::
  Codebase IO Symbol Ann ->
  Term Symbol Ann ->
  Sqlite.Transaction
    ( Result.Result
        (Seq (Result.Note Symbol Ann))
        (Type Symbol Ann)
    )
typecheckTerm codebase tm = do
  let v = Symbol 0 (Var.Inference Var.Other)
  let file = UF.UnisonFileId Nothing mempty mempty mempty (Map.singleton v (External, tm)) mempty
  typeLookup <- Codebase.typeLookupForDependencies codebase (UF.dependencies file)
  let typecheckingEnv =
        Typechecker.Env
          { ambientAbilities = [],
            typeLookup,
            termsByShortname = Map.empty,
            freeNameToFuzzyTermsByShortName = Map.empty,
            topLevelComponents = Map.empty,
            variances = Variance.fromTypeLookup typeLookup
          }
  pure $ fmap extract $ FileParsers.synthesizeFile typecheckingEnv file
  where
    extract tuf
      | [[(_, _, _, ty)]] <- UF.topLevelComponents' tuf = ty
      | otherwise = error "internal error: typecheckTerm"
