module Unison.PrettyPrintEnv.Names
  ( -- * Namer
    Namer (..),
    alwaysHqNamer,
    hqNamer,
    namer,

    -- * Suffixifier
    Suffixifier,
    dontSuffixify,
    suffixifyByHash,
    suffixifyByHashName,
    suffixifyByName,
    suffixifyByHashWithUnhashedTermsInScope,

    -- * Pretty-print env
    hashQualifyShadowed,
    makePPE,
    makeTermNames,
    makeTypeNames,
  )
where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.HashQualifiedPrime qualified as HQ'
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.Names (Names)
import Unison.Names qualified as Names
import Unison.Names.ResolvesTo (ResolvesTo (..))
import Unison.NamesWithHistory qualified as Names
import Unison.Prelude
import Unison.PrettyPrintEnv (PrettyPrintEnv (..))
import Unison.Reference (TypeReference)
import Unison.Referent (Referent)
import Unison.Util.Relation (Relation)
import Unison.Util.Relation qualified as Relation

------------------------------------------------------------------------------------------------------------------------
-- Namer

-- | A "namer" associates a set of (possibly hash-qualified) names with a referent / type reference.
data Namer = Namer
  { nameTerm :: Referent -> Set (HQ'.HashQualified Name),
    nameType :: TypeReference -> Set (HQ'.HashQualified Name)
  }

-- | Make a "namer" out of a collection of names, ignoring conflicted names. That is, if references #foo and #bar are
-- both associated with name "baz", then the returned namer maps #foo too "baz" (not "baz"#foo) and #bar to "baz" (not
-- "baz"#bar).
namer :: Names -> Namer
namer names =
  Namer
    { nameTerm = Set.map HQ'.fromName . Names.namesForReferent names,
      nameType = Set.map HQ'.fromName . Names.namesForReference names
    }

-- | Make a "namer" out of a collection of names, respecting conflicted names. That is, if references #foo and #bar are
-- both associated with name "baz", then the returned namer maps #foo too "baz"#foo and #bar to "baz"#bar, but otherwise
-- if a reference #qux has a single name "qux", then the returned namer maps #qux to "qux" (not "qux"#qux).
hqNamer :: Int -> Names -> Namer
hqNamer hashLen names =
  Namer
    { nameTerm = \ref -> Names.termName hashLen ref names,
      nameType = \ref -> Names.typeName hashLen ref names
    }

-- | Make a "namer" that hash-qualifies every name, conflicted or not. This suits names that may no longer mean what
-- they say: for instance, a name in the codebase that a Unison file shadows.
alwaysHqNamer :: Int -> Names -> Namer
alwaysHqNamer hashLen names =
  Namer
    { nameTerm = \ref -> Set.map (\name -> HQ'.take hashLen (HQ'.fromNamedReferent name ref)) (Names.namesForReferent names ref),
      nameType = \ref -> Set.map (\name -> HQ'.take hashLen (HQ'.fromNamedReference name ref)) (Names.namesForReference names ref)
    }

------------------------------------------------------------------------------------------------------------------------
-- Suffixifier

data Suffixifier = Suffixifier
  { suffixifyTerm :: Name -> Name,
    suffixifyType :: Name -> Name
  }

dontSuffixify :: Suffixifier
dontSuffixify =
  Suffixifier id id

suffixifyByName :: Names -> Suffixifier
suffixifyByName names =
  let terms = Names.terms names
      types = Names.types names
   in Suffixifier
        { suffixifyTerm = (`Name.suffixifyByName` terms),
          suffixifyType = (`Name.suffixifyByName` types)
        }

suffixifyByHash :: Names -> Suffixifier
suffixifyByHash names =
  let terms = Names.terms names
      types = Names.types names
   in Suffixifier
        { suffixifyTerm = (`Name.suffixifyByHash` terms),
          suffixifyType = (`Name.suffixifyByHash` types)
        }

suffixifyByHashName :: Names -> Suffixifier
suffixifyByHashName names =
  let terms = Names.terms names
      types = Names.types names
   in Suffixifier
        { suffixifyTerm = (`Name.suffixifyByHashName` terms),
          suffixifyType = (`Name.suffixifyByHashName` types)
        }

suffixifyByHashWithUnhashedTermsInScope :: Set Name -> Names -> Suffixifier
suffixifyByHashWithUnhashedTermsInScope localTermNames namespaceNames =
  Suffixifier
    { suffixifyTerm = (`Name.suffixifyByHash` terms),
      suffixifyType = (`Name.suffixifyByHash` types)
    }
  where
    terms :: Relation Name (ResolvesTo Referent)
    terms =
      Names.terms namespaceNames
        & Relation.subtractDom localTermNames
        & Relation.mapRan ResolvesToNamespace
        & Relation.union (Relation.fromList (map (\name -> (name, ResolvesToLocal name)) (Set.toList localTermNames)))

    types :: Relation Name TypeReference
    types =
      Names.types namespaceNames

------------------------------------------------------------------------------------------------------------------------
-- Pretty-print env

-- | Hash-qualify the names in a pretty-print env that the given names shadow, unless the reference has another name that
-- isn't shadowed. This is a cheap alternative to rebuilding a large pretty-print env with 'Names.shadowing'.
hashQualifyShadowed :: Int -> Names -> PrettyPrintEnv -> PrettyPrintEnv
hashQualifyShadowed hashLen shadowing ppe =
  PrettyPrintEnv
    { termNames = \ref -> go (`Relation.memberDom` Names.terms shadowing) (`HQ'.fromNamedReferent` ref) (termNames ppe ref),
      typeNames = \ref -> go (`Relation.memberDom` Names.types shadowing) (`HQ'.fromNamedReference` ref) (typeNames ppe ref),
      literalFormats = literalFormats ppe
    }
  where
    go ::
      (Name -> Bool) ->
      (Name -> HQ'.HashQualified Name) ->
      [(HQ'.HashQualified Name, HQ'.HashQualified Name)] ->
      [(HQ'.HashQualified Name, HQ'.HashQualified Name)]
    go isShadowed qualify names =
      case filter (not . isShadowed . HQ'.toName . fst) names of
        [] -> map (bimap qualify' qualify') names
        unshadowed -> unshadowed
      where
        qualify' = HQ'.take hashLen . qualify . HQ'.toName

makePPE :: Namer -> Suffixifier -> PrettyPrintEnv
makePPE namer suffixifier =
  PrettyPrintEnv
    { termNames = makeTermNames namer suffixifier,
      typeNames = makeTypeNames namer suffixifier,
      literalFormats = Map.empty
    }

makeTermNames :: Namer -> Suffixifier -> Referent -> [(HQ'.HashQualified Name, HQ'.HashQualified Name)]
makeTermNames Namer {nameTerm} Suffixifier {suffixifyTerm} =
  prioritize . map (\name -> (name, suffixifyTerm <$> name)) . Set.toList . nameTerm

makeTypeNames :: Namer -> Suffixifier -> TypeReference -> [(HQ'.HashQualified Name, HQ'.HashQualified Name)]
makeTypeNames Namer {nameType} Suffixifier {suffixifyType} =
  prioritize . map (\name -> (name, suffixifyType <$> name)) . Set.toList . nameType

-- | Sort the names for a given ref by the following factors (in priority order):
--
-- 1. Prefer Relative Names to Absolute Names
-- 2. Prefer names that aren't hash qualified to those that are
-- 3. Prefer names which have fewer segments in their fully-qualified form
-- 4. Prefer names which have fewer segments in their suffixified form (if applicable)
prioritize :: [(HQ'.HashQualified Name, HQ'.HashQualified Name)] -> [(HQ'.HashQualified Name, HQ'.HashQualified Name)]
prioritize =
  sortOn \case
    (fqn, HQ'.NameOnly name) -> (Name.isAbsolute name, Nothing, Name.countSegments (HQ'.toName fqn), Name.countSegments name)
    (fqn, HQ'.HashQualified name hash) -> (Name.isAbsolute name, Just hash, Name.countSegments (HQ'.toName fqn), Name.countSegments name)
