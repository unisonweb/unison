module Unison.Codebase.Editor.HandleInput.Givens (handleMarkGiven) where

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
handleMarkGiven hq = do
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
  if Givens.isGivenAt referent segment (Branch.getAt0 (Path.unabsolute parent) root)
    then Cli.respond (AlreadyMarkedGiven name)
    else do
      project <- Cli.getCurrentProjectBranch
      Cli.stepManyAt project ("mark.given " <> HQ'.toTextWith Name.toText name) [(parent, Givens.markGivenAt referent segment)]
      Cli.respond (MarkedGiven name)
