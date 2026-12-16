-- | The provisional checker and resolver have one verified exit point.
module Unison.Typechecker.GivenElaboration (ElaborationError (..), synthesize, synthesizeWith, errorNotes) where

import Control.Monad.State (runStateT)
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Unison.ABT qualified as ABT
import Unison.Codebase.BuiltinAnnotation (BuiltinAnnotation)
import Unison.Parser.Ann (Ann, SourceRole (..), siteId, sourceRole)
import Unison.Prelude
import Unison.PrettyPrintEnv (PrettyPrintEnv)
import Unison.Result (pattern Result)
import Unison.Term (Term)
import Unison.Term qualified as Term
import Unison.Type qualified as Type
import Unison.Typechecker qualified as TC
import Unison.Typechecker.Context qualified as Context
import Unison.Typechecker.GivenCore qualified as Core
import Unison.Typechecker.GivenFinish qualified as Finish
import Unison.Typechecker.GivenPlan qualified as Plan
import Unison.Typechecker.GivenResolver qualified as Given
import Unison.Typechecker.GivenSites qualified as Sites
import Unison.Typechecker.TypeLookup qualified as TL
import Unison.Typechecker.TypeVar qualified as TV
import Unison.Var (Var)

data ElaborationError v
  = CheckingFailed (TC.Notes v Ann)
  | ResolutionChangedSource
  | VerificationFailed (Finish.FinishError v)
  deriving stock (Show)

-- | Keep expected resolution failures in the ordinary located-error channel.
-- Unexpected core failures and invalid insertion plans indicate compiler bugs.
errorNotes :: (Var v) => ElaborationError v -> TC.Notes v Ann
errorNotes = \case
  CheckingFailed notes -> notes
  VerificationFailed (Finish.PlanFailure (Plan.GoalFailure loc problem)) ->
    failure (Context.ImplicitGoalFailure loc problem)
  VerificationFailed (Finish.PlanFailure (Plan.GivenNeedsAnnotation loc name)) ->
    failure (Context.ImplicitGivenNeedsAnnotation loc name)
  -- New dependencies can introduce an unguarded cycle in otherwise valid
  -- source. Preserve the ordinary cycle diagnostic and its original locations.
  VerificationFailed (Finish.CoreTypeErrors errors)
    | not (null errors), all isCycle errors -> TC.Notes mempty (Seq.fromList errors) mempty
  problem -> TC.Notes (Seq.singleton (Context.OtherBug (show problem))) mempty mempty
  where
    isCycle (Context.ErrorNote Context.UnguardedLetRecCycle {} _) = True
    isCycle _ = False
    failure cause = TC.Notes mempty (Seq.singleton (Context.ErrorNote cause mempty)) mempty

-- | Keep names and diagnostics in source form until checking succeeds. Neither
-- provisional terms nor pre-insertion component groups escape this function.
synthesize ::
  (Var v, BuiltinAnnotation Ann) =>
  PrettyPrintEnv ->
  TC.Env v Ann ->
  [Given.Given v Ann] ->
  Term v Ann ->
  Either (ElaborationError v) (Finish.VerifiedBindings v, TC.Notes v Ann)
synthesize = synthesizeWith Context.PatternMatchCoverageCheckAndKindInferenceSwitch'Enabled

-- | Generated record getters can be reconstructed without loading declarations
-- for their opaque field types. Ordinary source always uses full checking above.
synthesizeWith ::
  (Var v, BuiltinAnnotation Ann) =>
  Context.PatternMatchCoverageCheckAndKindInferenceSwitch ->
  PrettyPrintEnv ->
  TC.Env v Ann ->
  [Given.Given v Ann] ->
  Term v Ann ->
  Either (ElaborationError v) (Finish.VerifiedBindings v, TC.Notes v Ann)
synthesizeWith coverage ppe env ambient source =
  let prepared = Sites.prepare (Term.prepareTDNR source)
      marked = Sites.markedBinders prepared
      config = Context.ParameterConfig (Sites.expressionDepths prepared) (Set.fromList (Map.elems (Sites.binderRenamings prepared))) (Sites.explicitSites prepared)
      check current term =
        case Context.synthesizeClosedWithParameters siteId marked config ppe coverage (TC.variances current) (TV.liftType <$> TC.ambientAbilities current) (TC.typeLookup current) (TV.liftTerm term) of
          Context.Success notes typ -> Result (TC.Notes mempty mempty notes) (Just (TV.lowerType typ))
          Context.TypeError errors notes -> Result (TC.Notes mempty (Seq.fromList (toList errors)) notes) Nothing
          Context.CompilerBug bug errors notes -> Result (TC.Notes (Seq.singleton bug) errors notes) Nothing
      -- Name matching is provisional too: recheck every selected reference at
      -- its real qualified type before searching for any dictionaries.
      candidateType location
        | sourceRole location == Just ExplicitDictionaries = Core.lowerType
        | otherwise = ABT.rebuildUp' \case
            Type.ImplicitArrow' _ result -> result
            typ -> typ
   in case runStateT (TC.synthesizeAndResolveWith siteId candidateType check ppe env) (Sites.preparedTerm prepared) of
        Result notes Nothing -> Left (CheckingFailed notes)
        Result notes (Just (_, resolved)) -> do
          resolved <- maybe (Left ResolutionChangedSource) Right (Sites.acceptResolvedTerm prepared resolved)
          (pool, planNotes) <- case Context.normalizeDictionaryTypes (TL.typeAliases (TC.typeLookup env)) ambient (toList (TC.infos notes)) of
            Context.Success _ value -> Right value
            Context.TypeError errs _ -> Left (CheckingFailed (TC.Notes mempty (Seq.fromList (toList errs)) mempty))
            Context.CompilerBug bug errs _ -> Left (CheckingFailed (TC.Notes (Seq.singleton bug) errs mempty))
          verified <- first VerificationFailed (Finish.finishWith coverage ppe (TC.ambientAbilities env) (TC.typeLookup env) resolved (Map.keysSet marked) pool planNotes)
          let components = [Context.TopLevelComponent [(v, typ, False) | (v, _, typ) <- group] | group <- Finish.components verified]
              keep = \case
                Context.TopLevelComponent {} -> False
                Context.ConstraintGoal {} -> False
                Context.DictionaryParameter {} -> False
                Context.GivenBinding {} -> False
                _ -> True
          pure (verified, notes {TC.infos = Seq.filter keep (TC.infos notes) <> Seq.fromList components})
