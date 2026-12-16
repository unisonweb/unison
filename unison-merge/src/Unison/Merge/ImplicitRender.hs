-- | Render each merge input with its own provenance and the result with merged marks.
module Unison.Merge.ImplicitRender (renderUnisonFiles) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.Codebase.SourceMarks qualified as SourceMarks
import Unison.DeclNameLookup (DeclNameLookup)
import Unison.Merge.NamespaceMarks qualified as Marks
import Unison.Merge.Render qualified as Render
import Unison.Merge.ThreeWay (GThreeWay, ThreeWay (..))
import Unison.Merge.TwoWay (TwoWay)
import Unison.Merge.TypeDefinition (TypeDefinition)
import Unison.Merge.TypeDefinition qualified as TypeDefinition
import Unison.Merge.Updated (Updated)
import Unison.Name (Name)
import Unison.Names (Names)
import Unison.Parser.Ann (Ann)
import Unison.PartialDeclNameLookup (PartialDeclNameLookup)
import Unison.Prelude
import Unison.Reference (TermReferenceId, TypeReference, TypeReferenceId)
import Unison.Reference qualified as Reference
import Unison.Referent (Referent)
import Unison.Symbol (Symbol)
import Unison.Syntax.ImplicitFilePrinter qualified as Printer
import Unison.Term (Term)
import Unison.Type (Type)
import Unison.Util.Defns (Defns (..), DefnsF)
import Unison.Util.Pretty (ColorText, Pretty)

renderUnisonFiles ::
  ThreeWay SourceMarks.Marks ->
  TwoWay Text ->
  GThreeWay PartialDeclNameLookup DeclNameLookup ->
  ThreeWay (DefnsF (Map Name) Referent TypeReference) ->
  ThreeWay (DefnsF (Map Name) (TermReferenceId, (Term Symbol Ann, Type Symbol Ann)) (TypeReferenceId, TypeDefinition Symbol Ann)) ->
  Updated Names ->
  TwoWay (DefnsF Set Name Name) ->
  TwoWay (DefnsF Set Name Name) ->
  Either Name (Pretty ColorText, ThreeWay (Pretty ColorText), ThreeWay (Map Name Text))
renderUnisonFiles sourceMarks authors lookups names hydrated libraries conflicts dependents = do
  let marks = (\m -> Defns (Marks.fromNames (Set.toList m.terms)) (Marks.fromNames (Set.toList m.types))) <$> sourceMarks
      merged = Defns (Marks.merge ((.terms) <$> marks)) (Marks.merge ((.types) <$> marks))
      render membership lookup ppe needsGuid definitions =
        let termNames = Map.keysSet (Marks.atSurvivingNames (Reference.fromId . fst <$> definitions.terms) membership.terms)
            typeNames = Map.keysSet (Marks.atSurvivingNames (Reference.fromId . fst <$> definitions.types) membership.types)
         in TypeDefinition.renderWithAliases ppe (Printer.renderDefns termNames typeNames lookup ppe needsGuid) (Defns (snd <$> definitions.terms) definitions.types)
      run membership = Render.renderUnisonFilesWith (render membership) authors lookups names hydrated libraries conflicts dependents
  (combined, _, _) <- run merged
  -- Dependents appear in every solo file too. Render them under that file's
  -- membership, so a unilateral unmark remains a real textual difference.
  versions <- traverse run marks
  let (_, lcaFiles, lcaTexts) = versions.lca
      (_, aliceFiles, aliceTexts) = versions.alice
      (_, bobFiles, bobTexts) = versions.bob
  pure (combined, ThreeWay lcaFiles.lca aliceFiles.alice bobFiles.bob, ThreeWay lcaTexts.lca aliceTexts.alice bobTexts.bob)
