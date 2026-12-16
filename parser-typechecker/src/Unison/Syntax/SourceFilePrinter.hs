-- | Rewrite parsed source while retaining dictionary inference and declaration intent.
module Unison.Syntax.SourceFilePrinter (SourcePrintingError (..), describeError, render) where

import Control.Monad.Writer (runWriter)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.ABT qualified as ABT
import Unison.DataDeclaration qualified as DD
import Unison.HashQualified qualified as HQ
import Unison.Name (Name)
import Unison.Parser.Ann (Ann, SourceRole (..), sourceRole)
import Unison.Prelude
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Reference qualified as Reference
import Unison.Syntax.ClassFields qualified as ClassFields
import Unison.Syntax.DeclPrinter qualified as DeclPrinter
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.NamePrinter qualified as NamePrinter
import Unison.Syntax.TermPrinter qualified as TermPrinter
import Unison.Term qualified as Term
import Unison.TypeAlias (TypeAlias (..))
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UF
import Unison.Util.Pretty (ColorText, Pretty)
import Unison.Util.Pretty qualified as Pretty
import Unison.Var (Var)
import Unison.Var qualified as Var

data SourcePrintingError = ImplicitSyntaxDisabled | MissingClassFields Name | MissingGivenAnnotation Name | MissingTermAnnotation (HQ.HashQualified Name)
  deriving stock (Eq, Show)

-- | Shared by CLI file writers and editor diagnostics.
describeError :: SourcePrintingError -> Text
describeError = \case
  ImplicitSyntaxDisabled -> "This source needs explicit dictionary syntax. Run `config.set experimental.implicits true` and retry."
  MissingClassFields name -> "I couldn't recover the fields of class " <> Name.toText name <> ". Restore its field names before writing this source."
  MissingGivenAnnotation name -> "The rewrite removed the required type annotation on given " <> Name.toText name <> ". Preserve that annotation in the rewrite rule."
  MissingTermAnnotation name -> "I couldn't recover the checked type of " <> HQ.toTextWith Name.toText name <> ". Reload its definition before writing source."

render :: (Var v) => PPED.PrettyPrintEnvDecl -> UF.UnisonFile v Ann -> Either SourcePrintingError (Pretty ColorText)
render ppe file = do
  traverse_ validateBinding (UF.termBindings file <> UF.allWatches file)
  declarations <- traverse renderData (Map.toList (UF.dataDeclarationsId file))
  let accessors = Set.unions (snd <$> declarations)
      terms = [(a, binding v a tm) | (v, a, tm) <- UF.termBindings file, Set.notMember (Name.unsafeParseVar v) accessors]
      aliases = [(ABT.annotation alias.body, Pretty.syntaxToColor (DeclPrinter.prettyTypeAlias local (HQ.NameOnly (Name.unsafeParseVar v)) alias)) | (v, (_, alias)) <- Map.toList (UF.typeAliasesId file)]
      watches = [(a, watch kind v tm) | (kind, bindings) <- Map.toList (UF.watches file), (v, a, tm) <- bindings]
      effects = [(DD.annotation (DD.toDataDecl decl), Pretty.syntaxToColor (DeclPrinter.prettyDecl local DeclPrinter.RenderUniqueTypeGuids'Yes (Reference.fromId ref) (HQ.NameOnly (Name.unsafeParseVar v)) (Left decl))) | (v, (ref, decl)) <- Map.toList (UF.effectDeclarationsId file)]
  pure (Pretty.sep "\n\n" (map snd (sortOn fst (map fst declarations <> effects <> terms <> aliases <> watches))))
  where
    names = PPE.makePPE (PPE.namer (UF.toNames file)) PPE.dontSuffixify
    local = PPED.PrettyPrintEnvDecl names names `PPED.addFallback` ppe
    renderData (v, (ref, decl)) = do
      let name = Name.unsafeParseVar v
          ordinary = DeclPrinter.prettyDeclW local DeclPrinter.RenderUniqueTypeGuids'Yes (Reference.fromId ref) (HQ.NameOnly name) (Right decl)
      printer <-
        if sourceRole (DD.annotation decl) == Just ClassDeclaration
          then do
            fields <- maybe (Left (MissingClassFields name)) Right (ClassFields.parsedFields name decl (UF.termBindings file))
            maybe (Left (MissingClassFields name)) Right (DeclPrinter.prettyClassDeclWithFieldsW local DeclPrinter.RenderUniqueTypeGuids'Yes (Reference.fromId ref) (HQ.NameOnly name) decl fields)
          else Right ordinary
      let (printed, accessors) = runWriter printer
      pure ((DD.annotation decl, Pretty.syntaxToColor printed), accessors)
    binding v a = Pretty.syntaxToColor . TermPrinter.prettyBindingSource local.suffixifiedPPE (HQ.NameOnly (Name.unsafeParseVar v)) a
    watch kind v tm =
      let prefix = Pretty.string kind <> "> "
          value = Pretty.syntaxToColor (TermPrinter.prettySource local.suffixifiedPPE tm)
          expression = case Var.typeOf v of
            Var.UnnamedWatch _ _ -> value
            _ -> (NamePrinter.prettyNameParens (Name.unsafeParseVar v) <> " =") `Pretty.hang` value
       in prefix <> Pretty.indentNAfterNewline (Pretty.Width (length kind + 2)) expression
    validateBinding (v, a, tm) = do
      when (sourceRole a == Just GivenBinder) $ case tm of
        Term.Ann' _ _ -> pure ()
        _ -> Left (MissingGivenAnnotation (Name.unsafeParseVar v))
      validateTerm tm
    validateTerm tm = case tm of
      Term.LetRecNamedAnnotatedTop' _ _ bindings body -> do
        traverse_ (\((a, v), value) -> validateBinding (v, a, value)) bindings
        validateTerm body
      ABT.Tm' (Term.Let _ value binder@(ABT.Abs'' v body)) -> do
        validateBinding (v, ABT.annotation binder, value)
        validateTerm body
      _ -> traverse_ validateTerm (ABT.out tm)
