module Unison.Codebase.Editor.HandleInput.Givens (handleMarkGiven, handleUnmarkGiven, handleGivens) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.Cli.Monad (Cli)
import Unison.Cli.Monad qualified as Cli
import Unison.Cli.MonadUtils qualified as Cli
import Unison.Codebase qualified as Codebase
import Unison.Codebase.Branch qualified as Branch
import Unison.Codebase.Editor.Output (Output (..))
import Unison.Codebase.Givens qualified as Givens
import Unison.Codebase.Path (Path')
import Unison.Codebase.Path qualified as Path
import Unison.Codebase.ProjectPath qualified as PP
import Unison.HashQualifiedPrime qualified as HQ'
import Unison.LabeledDependency qualified as LD
import Unison.Prelude
import Unison.Referent qualified as Referent
import Unison.Syntax.Name qualified as Name

handleMarkGiven :: HQ'.HashQualified (Path.Split Path') -> Cli ()
handleMarkGiven = setGiven True

handleUnmarkGiven :: HQ'.HashQualified (Path.Split Path') -> Cli ()
handleUnmarkGiven = setGiven False

setGiven :: Bool -> HQ'.HashQualified (Path.Split Path') -> Cli ()
setGiven marked hq = do
  resolved <- traverse Cli.resolveSplit' hq
  matches <- Cli.getTermsAt resolved
  let name = Path.nameFromSplit <$> hq
  referent <- case Set.toList matches of
    [] -> Cli.returnEarly (TermNotFound hq)
    [r@Referent.Ref {}] -> pure r
    [Referent.Con {}] -> Cli.returnEarly (GivenConstructorUnsupported name)
    _ -> do
      hashLength <- Cli.runTransaction Codebase.hashLength
      Cli.returnEarly (LabeledReferenceAmbiguous hashLength (HQ'.toHQ name) (LD.referents matches))
  let (parent, segment) = first (view PP.absPath_) (HQ'.toName resolved)
  root <- Cli.getCurrentProjectRoot0
  if Givens.isGivenAt referent segment (Branch.getAt0 (Path.unabsolute parent) root) == marked
    then Cli.respond (if marked then AlreadyMarkedGiven name else NotMarkedGiven name)
    else do
      project <- Cli.getCurrentProjectBranch
      let command = if marked then "mark.given " else "unmark.given "
          update = if marked then Givens.markGivenAt else Givens.unmarkGivenAt
      Cli.stepManyAt project (command <> HQ'.toTextWith Name.toText name) [(parent, update referent segment)]
      Cli.respond (if marked then MarkedGiven name else UnmarkedGiven name)

-- List user definitions; library dictionaries still participate in resolution.
handleGivens :: Cli ()
handleGivens = do
  branch <- Cli.getCurrentBranch0
  hashLength <- Cli.runTransaction Codebase.hashLength
  let entries =
        [(name, Referent.Ref ref) | (ref, names) <- Map.toList (Givens.givenTermNames (Branch.withoutLib branch)), name <- Set.toList names]
  Cli.respond (ListGivens hashLength (sortOn fst entries))
