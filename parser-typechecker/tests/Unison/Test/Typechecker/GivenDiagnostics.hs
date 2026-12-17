module Unison.Test.Typechecker.GivenDiagnostics (test) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as Text
import EasyTest
import Unison.Parser.Ann (Ann (..))
import Unison.Prelude
import Unison.PrettyPrintEnv qualified as PPE
import Unison.PrintError qualified as PrintError
import Unison.Reference qualified as Reference
import Unison.Result qualified as Result
import Unison.Symbol (Symbol)
import Unison.Syntax.Lexer (Pos (..))
import Unison.Type qualified as Type
import Unison.Typechecker qualified as TC
import Unison.Typechecker.Context qualified as Context
import Unison.Typechecker.GivenElaboration qualified as Elaboration
import Unison.Typechecker.GivenFinish qualified as Finish
import Unison.Typechecker.GivenGoal qualified as Goal
import Unison.Typechecker.GivenPlan qualified as Plan
import Unison.Typechecker.GivenResolver qualified as Given
import Unison.Util.Pretty qualified as PP
import Unison.Util.Range (Range (..))
import Unison.Var qualified as Var

test :: Test ()
test =
  let location = Ann (Pos 1 1) (Pos 1 7)
      name = Var.named "dictionary" :: Symbol
      nat = Type.nat location
      goal problem = Elaboration.VerificationFailed (Finish.PlanFailure (Plan.GoalFailure location problem))
      inspect :: Elaboration.ElaborationError Symbol -> [Text] -> Test ()
      inspect problem expected = do
        let notes = Elaboration.errorNotes problem
        expect (null (TC.bugs notes))
        case toList (TC.errors notes) of
          [note] -> do
            expectEqual (PrintError.rangeForErrorNote note) (Just (Range (Pos 1 1) (Pos 1 7)))
            case Context.cause note of
              Context.ImplicitGoalFailure actual _ -> expectEqual actual location
              Context.ImplicitGivenNeedsAnnotation actual _ -> expectEqual actual location
              other -> crash (show other)
            let rendered = PP.toPlain 80 (PrintError.printNoteWithSource PPE.empty "summon\n" (Result.TypeError note))
            for_ expected \part -> unless (Text.isInfixOf part (Text.unwords (Text.words rendered))) (crash (Text.unpack rendered))
          _ -> crash "expected one located user error"
   in scope "given-diagnostics" $
        tests
          [ scope "annotation-required-is-a-located-user-error" $
              inspect (goal (Goal.AnnotationRequired (Set.singleton name))) ["type annotation", "before searching", "give", "summon"],
            scope "missing-given-shows-the-wanted-type" $
              inspect (goal (Goal.ResolutionFailed (Given.NoGiven nat))) ["couldn't find", "Nat", "summon"],
            scope "ambiguity-names-candidates-and-explicit-escape" $
              inspect (goal (Goal.ResolutionFailed (Given.Ambiguous nat (Given.Local name :| [Given.Global (Reference.Builtin "alternative")])))) ["dictionary", "alternative", "Use give"],
            scope "search-limit-is-not-reported-as-no-given" $
              inspect (goal (Goal.ResolutionFailed (Given.SearchLimit [nat]))) ["work limit", "recursive givens"],
            scope "unresolved-given-requires-annotation" $
              inspect (Elaboration.VerificationFailed (Finish.PlanFailure (Plan.GivenNeedsAnnotation location name))) ["dictionary", "type annotation"],
            scope "qualified-goal-types-render-without-crashing" $
              inspect (goal (Goal.ResolutionFailed (Given.NoGiven (Type.implicitArrow location nat nat)))) ["Nat", "=>"],
            scope "missing-marked-types-name-the-reference" $
              inspect (goal (Goal.MissingGivenTypes (Set.singleton (Reference.Builtin "missingDictionary")))) ["couldn't load", "missingDictionary", "unmark.given"],
            scope "invalid-insertion-plan-is-a-compiler-bug" $ do
              let notes = Elaboration.errorNotes (Elaboration.VerificationFailed Finish.ExpectedFileBindings :: Elaboration.ElaborationError Symbol)
              expectEqual (length (TC.bugs notes)) 1
              expect (null (TC.errors notes)),
            scope "checking-errors-keep-their-original-location" $ do
              let notes = Elaboration.errorNotes (Elaboration.CheckingFailed (TC.Notes mempty (Seq.singleton (Context.ErrorNote (Context.UnknownSymbol location name) mempty)) mempty))
              case toList (TC.errors notes) of
                [Context.ErrorNote (Context.UnknownSymbol actual actualName) _] -> do
                  expectEqual actual location
                  expectEqual actualName name
                _ -> crash "checker error was replaced"
          ]
