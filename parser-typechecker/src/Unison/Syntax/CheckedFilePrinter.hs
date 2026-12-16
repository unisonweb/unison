-- | Complete, canonical source for a checked file, including every watch kind.
module Unison.Syntax.CheckedFilePrinter (render) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.ABT qualified as ABT
import Unison.Codebase.SourceMarks qualified as Marks
import Unison.DataDeclaration qualified as DD
import Unison.DeclNameLookup (DeclNameLookup (..))
import Unison.HashQualified qualified as HQ
import Unison.Name (Name)
import Unison.Parser.Ann (Ann)
import Unison.Prelude
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Reference qualified as Reference
import Unison.Syntax.DeclPrinter qualified as DeclPrinter
import Unison.Syntax.ImplicitFilePrinter qualified as ImplicitFilePrinter
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.NamePrinter qualified as NamePrinter
import Unison.Syntax.TermPrinter qualified as TermPrinter
import Unison.TypeAlias (TypeAlias (..))
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UF
import Unison.Util.Defns (Defns (..))
import Unison.Util.Pretty (ColorText, Pretty)
import Unison.Util.Pretty qualified as Pretty
import Unison.Var (Var)
import Unison.Var qualified as Var
import Unison.WatchKind qualified as WatchKind

render :: (Var v) => Marks.Marks -> PPED.PrettyPrintEnvDecl -> UF.TypecheckedUnisonFile v Ann -> Either Name (Pretty ColorText)
render inherited ppe file = do
  definitions <- ImplicitFilePrinter.renderDefnsWithTestNames Set.empty marks.terms marks.types constructors local (Map.keysSet types) (Defns terms types)
  let at locations (name, text) = (Map.lookup name locations, text)
      typeLocations = DD.annotation . DD.asDataDecl . snd <$> types
      termLocations = Map.fromList [(Name.unsafeParseVar v, a) | (v, a, _, _) <- concat (UF.topLevelComponents' file)]
      rendered = map (at typeLocations) (Map.toList definitions.types) <> map (at termLocations) (Map.toList definitions.terms)
      aliases = [(Just (ABT.annotation alias.body), Pretty.syntaxToColor (DeclPrinter.prettyTypeAlias local (HQ.NameOnly (Name.unsafeParseVar v)) alias)) | (v, (_, alias)) <- Map.toList (UF.typeAliasesId' file)]
      watches = [(Just a, watch kind v body typ) | (kind, group) <- UF.watchComponents file, (v, a, body, typ) <- group]
  pure (Pretty.sep "\n\n" (map snd (sortOn fst (rendered <> aliases <> watches))))
  where
    references = bimap (fmap Reference.fromId) (fmap Reference.fromId) (UF.toDefnsIdsByName file)
    marks = Marks.namesFor references (inherited <> Marks.fromFile file)
    names = PPE.makePPE (PPE.namer (UF.typecheckedToNames file)) PPE.dontSuffixify
    local = PPED.PrettyPrintEnvDecl names names `PPED.addFallback` ppe
    types = Map.mapKeys Name.unsafeParseVar (Map.map (second Right) (UF.dataDeclarationsId' file) <> Map.map (second Left) (UF.effectDeclarationsId' file))
    byType = Map.map (map Name.unsafeParseVar . DD.constructorVars . DD.asDataDecl . snd) types
    constructors = DeclNameLookup (Map.fromList [(ctor, name) | (name, ctors) <- Map.toList byType, ctor <- ctors]) byType
    terms = Map.fromList [(Name.unsafeParseVar v, (body, typ)) | (v, _, body, typ) <- concat (UF.topLevelComponents' file)]
    watch kind v body typ =
      let prefix = Pretty.string kind <> "> "
          printer = case (Var.typeOf v, kind) of
            (Var.UnnamedWatch _ _, WatchKind.TestWatch) -> TermPrinter.prettyExplicitWithoutTypeSignature local.suffixifiedPPE body
            (Var.UnnamedWatch _ _, _) -> TermPrinter.prettyExplicit local.suffixifiedPPE body typ
            (_, WatchKind.TestWatch) -> TermPrinter.prettyBindingExplicitWithoutTypeSignature local.suffixifiedPPE (HQ.NameOnly (Name.unsafeParseVar v)) body typ
            _ -> (NamePrinter.prettyNameParens (Name.unsafeParseVar v) <> " =") `Pretty.hang` TermPrinter.prettyExplicit local.suffixifiedPPE body typ
       in prefix <> Pretty.indentNAfterNewline (Pretty.Width (length kind + 2)) (Pretty.syntaxToColor printer)
