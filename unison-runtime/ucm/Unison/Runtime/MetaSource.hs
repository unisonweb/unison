{-# LANGUAGE QuasiQuotes #-}
{-# OPTIONS_GHC -fno-warn-missing-signatures #-}

-- | Embedded Unison source for the syntax types and builders, derived
-- from @meta/main@. The GUIDs preserve type identity across edits, but
-- changing a declaration also changes its content hash and those of
-- dependent types. Keep the pins in Unison.Type and the versions of
-- builtins using these types in sync. Use UCM's find.verbose on the
-- declarations alone to obtain the new hashes before checking the builders.
--
-- The @abilities.Literal@ format operations return a mandatory
-- @Pretty Text@ (issue #13), using the builtin @Pretty@ type from
-- "Unison.Runtime.IOSource"; a handler that declines to format
-- returns @Pretty.empty@, which consumers treat as no format.
module Unison.Runtime.MetaSource where

import Control.Monad.Morph (hoist)
import Data.List (elemIndex)
import Data.Map qualified as Map
import Data.Text qualified as Text
import Text.RawString.QQ (r)
import Unison.Builtin qualified as Builtin
import Unison.Codebase.CodeLookup (CodeLookup (..))
import Unison.Codebase.CodeLookup.Util qualified as CL
import Unison.DataDeclaration qualified as DD
import Unison.DataDeclaration.ConstructorId qualified as DD
import Unison.FileParsers (ShouldUseTndr (..), computeTypecheckingEnvironment, synthesizeFile)
import Unison.Parser.Ann (Ann (..))
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.PrettyPrintEnv qualified as PPE
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.PrintError qualified as PrintError
import Unison.Reference qualified as R
import Unison.Result qualified as Result
import Unison.Runtime.IOSource qualified as IOSource
import Unison.Symbol (Symbol)
import Unison.Syntax.Parser qualified as Parser
import Unison.Typechecker qualified as Typechecker
import Unison.Typechecker.TypeLookup qualified as TL
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UFNames
import Unison.Util.Monoid (intercalateMap)
import Unison.Util.Pretty qualified as Pretty
import Unison.Var qualified as Var

parsingEnv :: Parser.ParsingEnv Identity
parsingEnv =
  Parser.ParsingEnv
    { uniqueNames = mempty,
      uniqueTypeGuid = \_ -> pure Nothing,
      names = Builtin.names <> UFNames.typecheckedToNames IOSource.typecheckedFile',
      maybeNamespace = Nothing,
      insideQuote = False,
      localNamespacePrefixedTypesAndConstructors = mempty,
      allowImplicitSyntax = False
    }

-- | The external declarations available when typechecking this
-- file: the Haskell builtins plus the declarations from
-- "Unison.Runtime.IOSource", whose names are also merged into
-- 'parsingEnv'. The IOSource types are needed here because the
-- @abilities.Literal@ format operations return the builtin
-- @Pretty Text@ type (issue #13), which is defined there.
mergedTypeLookup :: TL.TypeLookup Symbol Ann
mergedTypeLookup =
  TL.TypeLookup
    { TL.typeOfTerms =
        Map.union
          (Map.fromList [(ref, ty) | (_, ref, _, _, ty) <- Map.elems (UF.hashTerms ioFile)])
          (TL.typeOfTerms Builtin.typeLookup)
    , TL.dataDecls =
        Map.union
          (Map.fromList [pair | pair <- Map.elems (UF.dataDeclarations' ioFile)])
          (TL.dataDecls Builtin.typeLookup)
    , TL.effectDecls =
        Map.union
          (Map.fromList [pair | pair <- Map.elems (UF.effectDeclarations' ioFile)])
          (TL.effectDecls Builtin.typeLookup)
    }
  where
    ioFile = IOSource.typecheckedFile'

typecheckingEnv :: Typechecker.Env Symbol Ann
typecheckingEnv =
  runIdentity do
    computeTypecheckingEnvironment
      (ShouldUseTndr'Yes parsingEnv)
      []
      (\_ -> pure (External <$ mergedTypeLookup))
      parsedFile

parsedFile :: UF.UnisonFile Symbol Ann
parsedFile =
  case runIdentity (Parsers.parseFile "<meta builtin>" sourceString parsingEnv) of
    Left err -> error (Text.unpack $ Pretty.toANSI 0 (PrintError.prettyParseError sourceString err))
    Right file -> file

typecheckedFile :: UF.TypecheckedUnisonFile Symbol Ann
typecheckedFile =
  case synthesizeFile typecheckingEnv parsedFile of
    Result.Result notes Nothing -> error (showNotes sourceString ppEnv notes)
    Result.Result _ (Just file) -> file

codeLookup :: CodeLookup Symbol Identity Ann
codeLookup = CL.fromTypecheckedUnisonFile typecheckedFile

codeLookupM :: (Applicative m) => CodeLookup Symbol m Ann
codeLookupM = hoist (pure . runIdentity) codeLookup

typeNamedId :: String -> R.Id
typeNamedId s =
  case Map.lookup (Var.nameds s) (UF.dataDeclarationsId' typecheckedFile) of
    Nothing -> error $ "No meta-builtin type called: " <> s
    Just (rid, _) -> rid

abilityNamedId :: String -> R.Id
abilityNamedId s =
  case Map.lookup (Var.nameds s) (UF.effectDeclarationsId' typecheckedFile) of
    Nothing -> error $ "No meta-builtin ability called: " <> s
    Just (rid, _) -> rid

typeNamed :: String -> R.Reference
typeNamed = R.DerivedId . typeNamedId

constructorNamed :: R.Reference -> Text -> DD.ConstructorId
constructorNamed ref name =
  case runIdentity . getTypeDeclaration codeLookup $ R.unsafeId ref of
    Nothing ->
      error $
        "Unison runtime bug. Couldn't find meta type "
          <> show ref
    Just decl ->
      fromIntegral
        . fromMaybe
          ( error $
              "Unison runtime bug. The meta type "
                <> show ref
                <> " has no constructor named "
                <> show name
          )
        . elemIndex name
        . DD.constructorNames
        $ DD.asDataDecl decl

-- ---------------------------------------------------------------
-- Type references
-- ---------------------------------------------------------------

nameRef, hashRef, referenceRef, constructorReferenceRef, referentRef :: R.Reference
nameRef = typeNamed "Name"
hashRef = typeNamed "Hash"
referenceRef = typeNamed "Reference"
constructorReferenceRef = typeNamed "ConstructorReference"
referentRef = typeNamed "Referent"

literalRef, seqOpRef, patternRef, kindRef, matchCaseRef :: R.Reference
literalRef = typeNamed "Literal"
seqOpRef = typeNamed "SeqOp"
patternRef = typeNamed "Pattern"
kindRef = typeNamed "Kind"
matchCaseRef = typeNamed "MatchCase"

abtRef, termRef, termFRef, typeFRef :: R.Reference
abtRef = typeNamed "ABT"
termRef = typeNamed "Term"
termFRef = typeNamed "TermF"
typeFRef = typeNamed "TypeF"

-- | Typed-literal-notation additions (prototype/tlm): the segment
-- type carried by splice references, and the `Literal` ability
-- whose `parseExpression` operation a notation handler implements.
segmentRef :: R.Reference
segmentRef = typeNamed "literal.Segment"

literalAbilityRef :: R.Reference
literalAbilityRef = R.DerivedId $ abilityNamedId "abilities.Literal"

literalParseExpressionId, literalParsePatternId, literalFormatExpressionId, literalFormatPatternId :: DD.ConstructorId
literalParseExpressionId = constructorNamed literalAbilityRef "abilities.Literal.parseExpression"
literalParsePatternId = constructorNamed literalAbilityRef "abilities.Literal.parsePattern"
literalFormatExpressionId = constructorNamed literalAbilityRef "abilities.Literal.formatExpression"
literalFormatPatternId = constructorNamed literalAbilityRef "abilities.Literal.formatPattern"

-- | All 14 meta-type references in declaration order. Exposed so
-- 'Unison.Runtime.Builtin.Types' can fold them into the runtime's
-- @builtinTypeNumbering@ map (which is what @mkTags@/@packTags@
-- in "Unison.Runtime.TypeTags" consult).
typeReferences :: [R.Reference]
typeReferences =
  [ nameRef,
    hashRef,
    referenceRef,
    constructorReferenceRef,
    referentRef,
    literalRef,
    seqOpRef,
    patternRef,
    kindRef,
    matchCaseRef,
    abtRef,
    termRef,
    termFRef,
    typeFRef,
    segmentRef,
    literalAbilityRef
  ]

-- ---------------------------------------------------------------
-- Constructor IDs (looked up by name; canonical-order-agnostic).
-- ---------------------------------------------------------------

nameNameId :: DD.ConstructorId
nameNameId = constructorNamed nameRef "Name.Name"

hashHashId :: DD.ConstructorId
hashHashId = constructorNamed hashRef "Hash.Hash"

referenceBuiltinId, referenceDerivedId :: DD.ConstructorId
referenceBuiltinId = constructorNamed referenceRef "Reference.ReferenceBuiltin"
referenceDerivedId = constructorNamed referenceRef "Reference.ReferenceDerived"

constructorReferenceCtorId :: DD.ConstructorId
constructorReferenceCtorId =
  constructorNamed constructorReferenceRef "ConstructorReference.ConstructorReference"

referentRefRefId, referentRefConId :: DD.ConstructorId
referentRefRefId = constructorNamed referentRef "Referent.RefRef"
referentRefConId = constructorNamed referentRef "Referent.RefCon"

litNatId, litIntId, litTextId, litCharId, litFloatId, litBooleanId, litBytesId :: DD.ConstructorId
litNatId = constructorNamed literalRef "Literal.LitNat"
litIntId = constructorNamed literalRef "Literal.LitInt"
litTextId = constructorNamed literalRef "Literal.LitText"
litCharId = constructorNamed literalRef "Literal.LitChar"
litFloatId = constructorNamed literalRef "Literal.LitFloat"
litBooleanId = constructorNamed literalRef "Literal.LitBoolean"
litBytesId = constructorNamed literalRef "Literal.LitBytes"

seqOpPConsId, seqOpPSnocId, seqOpPConcatId :: DD.ConstructorId
seqOpPConsId = constructorNamed seqOpRef "SeqOp.PCons"
seqOpPSnocId = constructorNamed seqOpRef "SeqOp.PSnoc"
seqOpPConcatId = constructorNamed seqOpRef "SeqOp.PConcat"

patternPUnboundId,
  patternPVarId,
  patternPBooleanId,
  patternPIntId,
  patternPNatId,
  patternPFloatId,
  patternPTextId,
  patternPCharId,
  patternPBytesId ::
    DD.ConstructorId
patternPUnboundId = constructorNamed patternRef "Pattern.PUnbound"
patternPVarId = constructorNamed patternRef "Pattern.PVar"
patternPBooleanId = constructorNamed patternRef "Pattern.PBoolean"
patternPIntId = constructorNamed patternRef "Pattern.PInt"
patternPNatId = constructorNamed patternRef "Pattern.PNat"
patternPFloatId = constructorNamed patternRef "Pattern.PFloat"
patternPTextId = constructorNamed patternRef "Pattern.PText"
patternPCharId = constructorNamed patternRef "Pattern.PChar"
patternPBytesId = constructorNamed patternRef "Pattern.PBytes"

patternPConstructorId,
  patternPAsId,
  patternPEffectPureId,
  patternPEffectBindId,
  patternPRecordId,
  patternPSequenceLiteralId,
  patternPSequenceOpId,
  patternPSplicedId ::
    DD.ConstructorId
patternPConstructorId = constructorNamed patternRef "Pattern.PConstructor"
patternPAsId = constructorNamed patternRef "Pattern.PAs"
patternPEffectPureId = constructorNamed patternRef "Pattern.PEffectPure"
patternPEffectBindId = constructorNamed patternRef "Pattern.PEffectBind"
patternPRecordId = constructorNamed patternRef "Pattern.PRecord"
patternPSequenceLiteralId = constructorNamed patternRef "Pattern.PSequenceLiteral"
patternPSequenceOpId = constructorNamed patternRef "Pattern.PSequenceOp"
patternPSplicedId = constructorNamed patternRef "Pattern.PSpliced"

kindKStarId, kindKArrowId :: DD.ConstructorId
kindKStarId = constructorNamed kindRef "Kind.KStar"
kindKArrowId = constructorNamed kindRef "Kind.KArrow"

matchCaseCtorId :: DD.ConstructorId
matchCaseCtorId = constructorNamed matchCaseRef "MatchCase.MatchCase"

abtVarId, abtAbsId, abtCycleId, abtTmId :: DD.ConstructorId
abtVarId = constructorNamed abtRef "ABT.Var"
abtAbsId = constructorNamed abtRef "ABT.Abs"
abtCycleId = constructorNamed abtRef "ABT.Cycle"
abtTmId = constructorNamed abtRef "ABT.Tm"

termTermId :: DD.ConstructorId
termTermId = constructorNamed termRef "Term.Term"

termFAppId,
  termFLamId,
  termFLetId,
  termFLetRecId,
  termFIfId,
  termFMatchId,
  termFHandleId,
  termFAnnId ::
    DD.ConstructorId
termFAppId = constructorNamed termFRef "TermF.App"
termFLamId = constructorNamed termFRef "TermF.Lam"
termFLetId = constructorNamed termFRef "TermF.Let"
termFLetRecId = constructorNamed termFRef "TermF.LetRec"
termFIfId = constructorNamed termFRef "TermF.If"
termFMatchId = constructorNamed termFRef "TermF.Match"
termFHandleId = constructorNamed termFRef "TermF.Handle"
termFAnnId = constructorNamed termFRef "TermF.Ann"

termFRefId,
  termFConstructorId,
  termFRequestId,
  termFLitId,
  termFRecordId,
  termFRecordSetId,
  termFRecordSetBlockId,
  termFListId,
  termFTermLinkId,
  termFTypeLinkId,
  termFSplicedId ::
    DD.ConstructorId
termFRefId = constructorNamed termFRef "TermF.Ref"
termFConstructorId = constructorNamed termFRef "TermF.Constructor"
termFRequestId = constructorNamed termFRef "TermF.Request"
termFLitId = constructorNamed termFRef "TermF.Lit"
termFRecordId = constructorNamed termFRef "TermF.Record"
termFRecordSetId = constructorNamed termFRef "TermF.RecordSet"
termFRecordSetBlockId = constructorNamed termFRef "TermF.RecordSetBlock"
termFListId = constructorNamed termFRef "TermF.List"
termFTermLinkId = constructorNamed termFRef "TermF.TermLink"
termFTypeLinkId = constructorNamed termFRef "TermF.TypeLink"
termFSplicedId = constructorNamed termFRef "TermF.Spliced"

segmentCtorId :: DD.ConstructorId
segmentCtorId = constructorNamed segmentRef "literal.Segment.literal.Segment"

typeFArrowId,
  typeFImplicitArrowId,
  typeFAppId,
  typeFEffectId,
  typeFRecordId,
  typeFEffectsId,
  typeFForallId,
  typeFIntroOuterId,
  typeFRefId,
  typeFAnnId ::
    DD.ConstructorId
typeFArrowId = constructorNamed typeFRef "TypeF.Arrow"
typeFImplicitArrowId = constructorNamed typeFRef "TypeF.ImplicitArrow"
typeFAppId = constructorNamed typeFRef "TypeF.App"
typeFEffectId = constructorNamed typeFRef "TypeF.Effect"
typeFRecordId = constructorNamed typeFRef "TypeF.Record"
typeFEffectsId = constructorNamed typeFRef "TypeF.Effects"
typeFForallId = constructorNamed typeFRef "TypeF.Forall"
typeFIntroOuterId = constructorNamed typeFRef "TypeF.IntroOuter"
typeFRefId = constructorNamed typeFRef "TypeF.Ref"
typeFAnnId = constructorNamed typeFRef "TypeF.Ann"

-- ---------------------------------------------------------------
-- Note formatting (for parse / typecheck errors).
-- ---------------------------------------------------------------

type Note = Result.Note Symbol Ann

showNotes :: (Foldable f) => String -> PrintError.Env -> f Note -> String
showNotes src env notes =
  Text.unpack $ intercalateMap "\n\n" (PrintError.renderNoteAsANSI 60 env src) notes

ppEnv :: PPE.PrettyPrintEnv
ppEnv = PPE.makePPE (PPE.hqNamer 10 Builtin.names) PPE.dontSuffixify

-- ---------------------------------------------------------------
-- The Unison source. Type identities use the @unique[…]@ literals;
-- see the warning at the top of this module before editing.
-- ---------------------------------------------------------------

sourceString :: String
sourceString = Text.unpack source

source :: Text
source =
  fromString
    [r|

unique[t2fl4li6s59vha7q9ccq9gtose5ue420] type Name = Name Text

unique[evog4t6mvrq0tcpclc161g0107k0vo3e] type Hash = Hash Bytes

unique[maf6nft0n3eaci4s0m6jdmbiau9c31cf] type Reference
  = ReferenceBuiltin Text
  | ReferenceDerived Hash Nat

unique[lh68ps3ira5hrd3ku95d0gr9596utmis] type ConstructorReference =
  ConstructorReference Reference Nat

unique[h86vovm1ssp5ouuians13rqvjir9gu6g] type Referent
  = RefRef Reference
  | RefCon ConstructorReference

unique[hh3e1jv3rc1d6s10fghha314embgfg62] type Literal
  = LitNat Nat
  | LitInt Int
  | LitText Text
  | LitChar Char
  | LitFloat Float
  | LitBoolean Boolean
  | LitBytes Bytes

unique[e5j087ioc7sfa7ul1epkmrchbsta4udp] type SeqOp = PCons | PSnoc | PConcat

unique[fhev77u0iqgr0uuqfa5kbba2cnvfbrb6] type Pattern
  = PUnbound
  | PVar Text
  | PBoolean Boolean
  | PInt Int
  | PNat Nat
  | PFloat Float
  | PText Text
  | PChar Char
  | PBytes Bytes
  | PConstructor Reference Nat [Pattern]
  | PAs Text Pattern
  | PEffectPure Pattern
  | PEffectBind Reference Nat [Pattern] Pattern
  | PRecord [(Text, Pattern)]
  | PSequenceLiteral [Pattern]
  | PSequenceOp Pattern SeqOp Pattern
  | PSpliced literal.Segment (Term TypeF)

unique[g97m4j0ovcl5s1ptllnvkrqi54ioikdj] type Kind
  = KStar
  | KArrow Kind Kind

unique[v4okrq0ttha7if61102qsl69rk50sm54] type MatchCase a =
  MatchCase Pattern (Optional a) a

unique[vf7u61ih3hqiie7tcllu65j97jhv1hvc] type ABT f a
  = Var Name
  | Abs Name a
  | Cycle a
  | Tm (f a)

unique[h18fbo09gcagjvueom878lurtosfq5q0] type Term f =
  Term (Set Name) (ABT f (Term f))

unique[ahl6qy0hlqm4eyczbswh9kbxqdvebv3h] type literal.Segment = literal.Segment Nat Nat

unique[a3c5nm68h7v8hb8ngbb87fgijjp16nha] type TermF a
  = App a a
  | Lam a
  | Let a a
  | LetRec [a] a
  | If a a a
  | Match a [MatchCase a]
  | Handle a a
  | Ann a (Term TypeF)
  | Ref Reference
  | Constructor ConstructorReference
  | Request ConstructorReference
  | Lit Literal
  | List [a]
  | Record [(Text, a)]
  | RecordSet Text a a
  | RecordSetBlock [Text] [(Text, a)] a
  | TermLink Referent
  | TypeLink Reference
  | Spliced literal.Segment (Term TypeF)

unique[jju6gn1j4easdp7sf3681ui4iha1fhde] type TypeF a
  = Arrow a a
  | ImplicitArrow a a
  | App a a
  | Effect a a
  | Effects [a]
  | Record (Optional a) [(Text, a)]
  | Forall a
  | IntroOuter a
  | Ref Reference
  | Ann a Kind

-- HOAS is ordinary, public data. Only the reifier turns a variable
-- into a textual name. Each invocation of a binder gets a fresh identity.
unique[epb72grucioeah8ann7hftf3vo8d6c3d] type Builder.Key =
  Key (forall r. (forall s. Ref {Scope s} () ->{} r) ->{} r)

-- Only compare references of the same representation. The existential
-- hides the region parameter, not the type of the stored value.
Builder.sameKey : Builder.Key -> Builder.Key -> Boolean
Builder.sameKey a b =
  keyRef = cases Builder.Key.Key unpack -> unpack (r -> Any.Any r)
  (Universal.==) (keyRef a) (keyRef b)

unique[khsh8uf0pp7cf7h1tf7mf5guvptdflve] type Builder
  = Node (TermF Builder)
  | Bind Text (Builder ->{} Builder)
  | Cycle Builder
  | Var Builder.Key
  | Closed (Term TermF)
  | Splice Builder
  | Quote Builder

unique[nov1kmqdvnmlrt01ajua4mm4nh3rvnj2] ability Builder.Invalid where
  reject : Text -> a

Builder.raw : ABT TermF (Term TermF) -> Term TermF
Builder.raw t = Term.Term (Set.Set Map.Tip) t

Builder.fresh : Text -> [(Builder.Key, Text)] -> Text
Builder.fresh hint env =
  go n = cases
    [] -> n
    (_, h) +: t -> if (Universal.==) n h then go (n Text.++ "'") env else go n t
  go hint env

Builder.resolve : Builder.Key -> [(Builder.Key, Text)] ->{Builder.Invalid} Text
Builder.resolve v = cases
  [] -> Builder.Invalid.reject "Unbound variable in generated code."
  (key, name) +: rest -> if Builder.sameKey v key then name else Builder.resolve v rest

Builder.mapList : (a ->{e} b) -> [a] ->{e} [b]
Builder.mapList f = cases
  [] -> []
  x +: xs -> f x +: Builder.mapList f xs

Builder.mapLayer : (a ->{e} b) -> TermF a ->{e} TermF b
Builder.mapLayer go layer =
  branch = cases
    MatchCase.MatchCase pat guard body ->
      cond = match guard with
        None -> None
        Some g -> Some (go g)
      MatchCase.MatchCase pat cond (go body)
  field = cases (name, value) -> (name, go value)
  match layer with
    TermF.App f x -> TermF.App (go f) (go x)
    TermF.Lam b -> TermF.Lam (go b)
    TermF.Let x b -> TermF.Let (go x) (go b)
    TermF.LetRec xs b -> TermF.LetRec (Builder.mapList go xs) (go b)
    TermF.If c t e -> TermF.If (go c) (go t) (go e)
    TermF.Match x bs -> TermF.Match (go x) (Builder.mapList branch bs)
    TermF.Handle h x -> TermF.Handle (go h) (go x)
    TermF.Ann x ty -> TermF.Ann (go x) ty
    TermF.Ref r -> TermF.Ref r
    TermF.Constructor c -> TermF.Constructor c
    TermF.Request r -> TermF.Request r
    TermF.Lit l -> TermF.Lit l
    TermF.List xs -> TermF.List (Builder.mapList go xs)
    TermF.Record fields -> TermF.Record (Builder.mapList field fields)
    TermF.RecordSet label r v -> TermF.RecordSet label (go r) (go v)
    TermF.RecordSetBlock path fields r -> TermF.RecordSetBlock path (Builder.mapList field fields) (go r)
    TermF.TermLink l -> TermF.TermLink l
    TermF.TypeLink l -> TermF.TypeLink l
    TermF.Spliced seg ty -> TermF.Spliced seg ty

Builder.reify : [(Builder.Key, Text)] -> Builder ->{Scope s, Builder.Invalid} Term TermF
Builder.reify env = cases
  Builder.Var token -> Builder.raw (ABT.Var (Name.Name (Builder.resolve token env)))
  Builder.Bind hint body ->
    ref = Scope.ref ()
    token = Builder.Key.Key (k -> k ref)
    name = Builder.fresh hint env
    inner = Builder.reify ((token, name) +: env) (body (Builder.Var token))
    Builder.raw (ABT.Abs (Name.Name name) inner)
  Builder.Node layer -> Builder.raw (ABT.Tm (Builder.mapLayer (Builder.reify env) layer))
  Builder.Cycle inner -> Builder.raw (ABT.Cycle (Builder.reify env inner))
  Builder.Splice inner -> Builder.reify env inner
  Builder.Quote inner -> Builder.reify env inner
  Builder.Closed t -> match Meta.normalize t with
    Left e -> Builder.Invalid.reject e
    Right closed -> closed

Builder.toTerm : Builder -> Either Text (Term TermF)
Builder.toTerm code = Scope.run do
  handle Builder.reify [] code with cases
    { t } -> Meta.normalize t
    { Builder.Invalid.reject e -> _ } -> Left e

Builder.fromTerm : Term TermF -> Either Text Builder
Builder.fromTerm t = match Meta.normalize t with
  Left e -> Left e
  Right closed -> Right (Builder.Closed closed)

Builder.lam : (Builder ->{} Builder) -> Builder
Builder.lam f = Builder.Node (TermF.Lam (Builder.Bind "x" f))

Builder.app : Builder -> Builder -> Builder
Builder.app f x = Builder.Node (TermF.App f x)

Builder.nat : Nat -> Builder
Builder.nat n = Builder.Node (TermF.Lit (Literal.LitNat n))

Builder.run : Builder ->{IO} Either Text (Term TermF)
Builder.run code = match Builder.toTerm code with
  Left e -> Left e
  Right t -> Meta.run t

Builder.store : Builder ->{IO} Either Text Link.Term
Builder.store code = match Builder.toTerm code with
  Left e -> Left e
  Right t -> Meta.store t

Builder.typecheck : Builder ->{IO} Either Text (Term TypeF)
Builder.typecheck code = match Builder.toTerm code with
  Left e -> Left e
  Right t -> Meta.typecheck t
unique[dk2sontxtqv7a5atmyh9y9ap3q70zq5j] ability abilities.Literal t where
  parseExpression : Text -> {abilities.Literal t} Term TermF
  parsePattern : Text -> {abilities.Literal t} Pattern
  formatExpression : Term TermF -> Pretty Text
  formatPattern : Pattern -> Pretty Text

|]
