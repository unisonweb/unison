-- | The two kinds of definitions that occupy a namespace's type slots.
module Unison.Merge.TypeDefinition
  ( TypeDefinition (..),
    TypeDefinitionOrBuiltin,
    uniqueTypeGuid,
    labeledDependencies,
    renderDefns,
    renderWithAliases,
    declarationsOnly,
    prettyHeader,
  )
where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.ConstructorType (ConstructorType)
import Unison.DataDeclaration (Decl)
import Unison.DataDeclaration qualified as DD
import Unison.DataDeclaration.Dependencies qualified as DD
import Unison.DeclNameLookup (DeclNameLookup)
import Unison.HashQualified qualified as HQ
import Unison.LabeledDependency (LabeledDependency)
import Unison.LabeledDependency qualified as LD
import Unison.Name (Name)
import Unison.OrBuiltin (OrBuiltin (..))
import Unison.Prelude
import Unison.PrettyPrintEnvDecl (PrettyPrintEnvDecl)
import Unison.Reference (TypeReference, TypeReferenceId)
import Unison.Syntax.DeclPrinter qualified as DeclPrinter
import Unison.Syntax.FilePrinter qualified as FilePrinter
import Unison.Syntax.NamePrinter (SyntaxText)
import Unison.Term (Term)
import Unison.Type (Type)
import Unison.Type qualified as Type
import Unison.TypeAlias (TypeAlias (..))
import Unison.Util.Defns (Defns (..), DefnsF)
import Unison.Util.Pretty (ColorText, Pretty)
import Unison.Util.Pretty qualified as Pretty
import Unison.Var (Var)

data TypeDefinition v a = Declaration (Decl v a) | Alias (TypeAlias v a)

type TypeDefinitionOrBuiltin v a = OrBuiltin ConstructorType (TypeDefinition v a)

uniqueTypeGuid :: TypeDefinition v a -> Maybe Text
uniqueTypeGuid = \case
  Declaration decl -> DD.uniqueTypeGuid decl
  Alias _ -> Nothing

labeledDependencies :: (Var v) => TypeReference -> TypeDefinition v a -> Set LabeledDependency
labeledDependencies ref = \case
  Declaration decl -> DD.labeledDeclDependenciesIncludingSelfAndFieldAccessors ref decl
  Alias alias -> Set.insert (LD.typeRef ref) (Type.labeledDependencies alias.body)

renderDefns ::
  (Var v, Monoid a) =>
  DeclNameLookup ->
  PrettyPrintEnvDecl ->
  Set Name ->
  DefnsF (Map Name) (Term v a, Type v a) (TypeReferenceId, TypeDefinition v a) ->
  DefnsF (Map Name) (Pretty ColorText) (Pretty ColorText)
renderDefns declNames ppe needsGuid defns =
  runIdentity (renderWithAliases ppe (Identity . FilePrinter.renderDefnsForUnisonFile declNames ppe needsGuid) defns)

declarationsOnly ::
  DefnsF (Map Name) t (TypeReferenceId, TypeDefinition v a) ->
  DefnsF (Map Name) t (TypeReferenceId, Decl v a)
declarationsOnly defs =
  defs {types = Map.mapMaybe (\case (ref, Declaration decl) -> Just (ref, decl); _ -> Nothing) defs.types}

-- Alias definitions have no constructors or generated accessors. Keep them
-- separate while rendering classes and ordinary type declarations.
renderWithAliases ::
  (Functor f, Var v) =>
  PrettyPrintEnvDecl ->
  (DefnsF (Map Name) t (TypeReferenceId, Decl v a) -> f (DefnsF (Map Name) (Pretty ColorText) (Pretty ColorText))) ->
  DefnsF (Map Name) t (TypeReferenceId, TypeDefinition v a) ->
  f (DefnsF (Map Name) (Pretty ColorText) (Pretty ColorText))
renderWithAliases ppe render defns =
  let aliases = Map.mapMaybe (\case (_, Alias alias) -> Just alias; _ -> Nothing) defns.types
      renderedAliases = Map.mapWithKey (\name -> Pretty.syntaxToColor . DeclPrinter.prettyTypeAlias ppe (HQ.NameOnly name)) aliases
   in (\rendered -> rendered {types = rendered.types <> renderedAliases}) <$> render (declarationsOnly defns)

prettyHeader :: forall v a. (Var v) => DeclPrinter.RenderUniqueTypeGuids -> HQ.HashQualified Name -> TypeDefinitionOrBuiltin v a -> Pretty SyntaxText
prettyHeader guid name = \case
  Builtin ctor -> DeclPrinter.prettyDeclOrBuiltinHeader guid name (Builtin ctor :: DD.DeclOrBuiltin v a)
  NotBuiltin (Declaration decl) -> DeclPrinter.prettyDeclOrBuiltinHeader guid name (NotBuiltin decl)
  NotBuiltin (Alias alias) -> DeclPrinter.prettyTypeAliasHeader name alias
