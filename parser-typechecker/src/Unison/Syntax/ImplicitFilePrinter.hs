-- | Canonical source for definitions which have already been elaborated.
module Unison.Syntax.ImplicitFilePrinter (renderDefns, renderMarkedDefns, renderDefnsWithTestNames) where

import Control.Monad.Writer (WriterT (..), runWriter, runWriterT)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.Builtin.Decls qualified as Builtin
import Unison.Codebase.SourceMarks qualified as Marks
import Unison.DataDeclaration (Decl)
import Unison.DeclNameLookup (DeclNameLookup)
import Unison.HashQualified qualified as HQ
import Unison.Name (Name)
import Unison.Prelude
import Unison.PrettyPrintEnvDecl (PrettyPrintEnvDecl (..))
import Unison.Reference (TermReferenceId, TypeReferenceId)
import Unison.Reference qualified as Reference
import Unison.Syntax.DeclPrinter qualified as DeclPrinter
import Unison.Syntax.FilePrinter qualified as FilePrinter
import Unison.Syntax.TermPrinter qualified as TermPrinter
import Unison.Term (Term)
import Unison.Type (Type)
import Unison.Typechecker qualified as Typechecker
import Unison.Util.Defns (Defns (..), DefnsF)
import Unison.Util.Pretty (ColorText, Pretty)
import Unison.Util.Pretty qualified as Pretty
import Unison.Var (Var)

-- | The sets describe exact names in this file, after namespace metadata has
-- been resolved against their references. Missing class getter names are an
-- error: silently printing an ordinary type would lose class provenance.
-- Every term is explicit core, including ordinary results which depend on
-- qualified functions. No dictionary search is needed to reload this source.
renderDefns ::
  forall v a.
  (Var v, Monoid a) =>
  Set Name ->
  Set Name ->
  DeclNameLookup ->
  PrettyPrintEnvDecl ->
  Set Name ->
  DefnsF (Map Name) (Term v a, Type v a) (TypeReferenceId, Decl v a) ->
  Either Name (DefnsF (Map Name) (Pretty ColorText) (Pretty ColorText))
renderDefns givens classes constructors ppe needsGuid defns =
  let tests = Map.keysSet (Map.filter (Typechecker.isEqual (Builtin.testResultListType mempty) . snd) defns.terms)
   in renderDefnsWithTestNames tests givens classes constructors ppe needsGuid defns

-- | Select provenance by both source name and reference before discarding
-- hydrated references. Reusing a name for another definition transfers no mark.
renderMarkedDefns ::
  (Var v, Monoid a) =>
  Marks.Marks ->
  DeclNameLookup ->
  PrettyPrintEnvDecl ->
  Set Name ->
  DefnsF (Map Name) (TermReferenceId, (Term v a, Type v a)) (TypeReferenceId, Decl v a) ->
  Either Name (DefnsF (Map Name) (Pretty ColorText) (Pretty ColorText))
renderMarkedDefns provenance constructors ppe needsGuid definitions =
  let references = bimap (fmap (Reference.fromId . fst)) (fmap (Reference.fromId . fst)) definitions
      marks = Marks.namesFor references provenance
   in renderDefns marks.terms marks.types constructors ppe needsGuid (Defns (snd <$> definitions.terms) definitions.types)

-- | Checked files know which bindings are test watches. A term whose type is
-- [Test.Result] alone must not be converted into a test watch during printing.
renderDefnsWithTestNames ::
  forall v a.
  (Var v, Monoid a) =>
  Set Name ->
  Set Name ->
  Set Name ->
  DeclNameLookup ->
  PrettyPrintEnvDecl ->
  Set Name ->
  DefnsF (Map Name) (Term v a, Type v a) (TypeReferenceId, Decl v a) ->
  Either Name (DefnsF (Map Name) (Pretty ColorText) (Pretty ColorText))
renderDefnsWithTestNames tests givens classes constructors ppe needsGuid defns = do
  (types, accessors) <- runWriterT (Map.traverseWithKey renderType defns.types)
  pure Defns {types, terms = Map.mapMaybeWithKey (renderTerm accessors) defns.terms}
  where
    renderType name (ref, decl) = WriterT do
      let guid = if Set.member name needsGuid then DeclPrinter.RenderUniqueTypeGuids'Yes else DeclPrinter.RenderUniqueTypeGuids'No
          ordinary = DeclPrinter.prettyDeclW (FilePrinter.setPpedToConstructorNames constructors name ref ppe) guid (Reference.fromId ref) (HQ.NameOnly name) decl
      rendered <-
        if Set.member name classes
          then case decl of
            Right dataDecl -> maybe (Left name) Right (DeclPrinter.prettyClassDeclW ppe guid (Reference.fromId ref) (HQ.NameOnly name) dataDecl)
            Left _ -> Left name
          else Right ordinary
      pure (first Pretty.syntaxToColor (runWriter rendered))

    renderTerm accessors name (body, typ) = do
      guard (Set.notMember name accessors)
      let marked = Set.member name givens
          isTest = not marked && Set.member name tests
          printer
            | isTest = TermPrinter.prettyBindingExplicitWithoutTypeSignature
            | marked = TermPrinter.prettyGivenBindingExplicit
            | otherwise = TermPrinter.prettyBindingExplicit
          prefix = if isTest then "test> " else mempty
      pure (Pretty.syntaxToColor (prefix <> printer ppe.suffixifiedPPE (HQ.NameOnly name) body typ))
