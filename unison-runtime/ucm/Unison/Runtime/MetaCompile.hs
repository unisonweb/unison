{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Inverse of "Unison.Runtime.MetaDecompile": decode a runtime 'Val'
-- shaped as @meta.Term meta.TermF@ back into a source-level
-- 'Term Symbol ()'.
--
-- This is the substrate for the @Meta.typecheck@ builtin. The
-- decoded term is what gets handed to "Unison.Typechecker".
--
-- Covers every @TermF@/@TypeF@ shape currently in 'MetaSource':
-- variables, lambdas, applications, references, constructors,
-- requests, literals (including bytes), lists, term/type links,
-- conditionals, lets, letrec, match (full pattern coverage),
-- handle, and ann. Anything new added to @MetaSource.TermF@ needs
-- a matching decoder branch here.
module Unison.Runtime.MetaCompile
  ( compileTerm,
    decodeProtoTerm,
    decodeSegment,
    decodeReference,
    typecheckTerm,
    typecheckVal,
  )
where

import Control.Monad (unless, when)
import Data.Foldable (toList, traverse_)
import Data.Functor.Identity (runIdentity)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word64)
import Unison.ABT qualified as ABT
import Unison.Builtin qualified as Builtin
import Unison.ConstructorReference (GConstructorReference (..))
import Unison.ConstructorType qualified as CT
import Unison.Hash qualified as Hash
import Unison.Kind qualified as Kind
import Unison.Pattern (Pattern, SeqOp)
import Unison.Pattern qualified as Pat
import Unison.PrettyPrintEnv qualified as PPE
import Unison.Reference (Reference)
import Unison.Reference qualified as Reference
import Unison.Referent (Referent)
import Unison.Referent qualified as Referent
import Unison.Result qualified as Result
import Unison.Runtime.MetaSource qualified as Meta
import Unison.Runtime.MetaTags qualified as TT
import Unison.Runtime.TypeTags qualified as Tags
import Unison.Runtime.Stack
  ( Closure (..),
    Val (..),
    pattern BoxedVal,
    pattern CharVal,
    pattern DataC,
    pattern DoubleVal,
    pattern IntVal,
    pattern NatVal,
  )
import Unison.Runtime.TypeNumbers qualified as TN
import Unison.Symbol (Symbol)
import Unison.Syntax.LiteralProto (ProtoABT (..), ProtoF (..), ProtoLit (..), ProtoMatchCase (..), ProtoPat (..), ProtoTerm (..))
import Unison.Term (MatchCase (..), Term)
import Unison.Term qualified as Term
import Unison.Type (Type)
import Unison.Type qualified as Type
import Unison.Typechecker (Env (..))
import Unison.Typechecker qualified as Typechecker
import Unison.Typechecker.Context qualified as Context
import Unison.Typechecker.TypeLookup qualified as TL
import Unison.Util.Bytes qualified as Bytes
import Unison.Util.Text qualified as Util.Text
import Unison.Var qualified as Var

-- ---------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------

-- | Decode a runtime 'Val' (expected to be a @meta.Term meta.TermF@
-- closure) into a source-level 'Term Symbol ()'.
compileTerm :: Val -> Either Text (Term Symbol ())
compileTerm val = do
  source <- decodeMetaTerm val
  if Set.null (ABT.freeVars source)
    then validateBindings source >> Right source
    else Left "Cannot compile open syntax. A variable has no enclosing binder."

-- The public tree type also represents intermediate Abs and Cycle nodes.
-- Accept those only in the positions where the typechecker expects them.
-- In particular, a hand-built lambda must actually bind one variable.
validateBindings :: Term Symbol () -> Either Text ()
validateBindings = go
  where
    invalid = Left "Malformed binding in meta syntax."
    go = \case
      Term.LamNamed' _ body -> go body
      Term.Let1Named' _ value body -> go value >> go body
      Term.LetRecNamed' bs body -> traverse_ (go . snd) bs >> go body
      Term.RecordSetBlock' _ fields target -> do
        go target
        traverse_ (checkUpdate . snd) fields
      Term.Match' scrut cases -> go scrut >> traverse_ checkCase cases
      t -> case ABT.out t of
        ABT.Var _ -> Right ()
        ABT.Tm Term.Lam {} -> invalid
        ABT.Tm Term.Let {} -> invalid
        ABT.Tm Term.LetRec {} -> invalid
        ABT.Tm f -> traverse_ go f
        _ -> invalid

    checkUpdate t = case ABT.out t of
      ABT.Abs _ body -> go body
      _ -> invalid

    checkCase (MatchCase pat guard body) =
      let check branch = case ABT.unabsA branch of
            (vs, inner) | length vs == arity pat -> go inner
            _ -> invalid
       in traverse_ check guard >> check body

    arity :: Pattern () -> Int
    arity = \case
      Pat.RecordLiteral _ fields -> sum (arity <$> fields)
      Pat.Var _ -> 1
      Pat.As _ p -> 1 + arity p
      Pat.Constructor _ _ ps -> sum (arity <$> ps)
      Pat.EffectPure _ p -> arity p
      Pat.EffectBind _ _ ps k -> sum (arity <$> (k : ps))
      Pat.SequenceLiteral _ ps -> sum (arity <$> ps)
      Pat.SequenceOp _ l _ r -> arity l + arity r
      _ -> 0

-- ---------------------------------------------------------------
-- Proto-expansion decoding (prototype/tlm)
--
-- Like 'decodeMetaTerm', but splice references decode to
-- 'PSpliced' nodes instead of failing, for use by the literal
-- expansion pass.
-- ---------------------------------------------------------------

decodeProtoTerm :: Val -> Either Text (ProtoTerm Symbol ())
decodeProtoTerm v = case v of
  BoxedVal (Data2 tag _freeVars abtVal)
    | tag == TT.metaTermTermTag ->
        ProtoTerm <$> decodeProtoAbt abtVal
  _ -> shapeError "meta.Term (proto)" v

decodeProtoAbt :: Val -> Either Text (ProtoABT Symbol ())
decodeProtoAbt = \case
  BoxedVal (Data1 tag nameVal)
    | tag == TT.metaAbtVarTag -> do
        name <- decodeName nameVal
        pure (PVar (nameToSymbol name))
  BoxedVal (Data2 tag nameVal bodyVal)
    | tag == TT.metaAbtAbsTag -> do
        name <- decodeName nameVal
        body <- decodeProtoTerm bodyVal
        pure (PAbs (nameToSymbol name) body)
  BoxedVal (Data1 tag bodyVal)
    | tag == TT.metaAbtCycleTag ->
        PCycle <$> decodeProtoTerm bodyVal
  BoxedVal (Data1 tag fVal)
    | tag == TT.metaAbtTmTag ->
        PTm <$> decodeProtoTermF fVal
  v -> shapeError "meta.ABT (proto)" v

decodeProtoTermF :: Val -> Either Text (ProtoF Symbol ())
decodeProtoTermF = \case
  BoxedVal (Data2 tag fnVal argVal)
    | tag == TT.metaTermFAppTag ->
        PApp <$> decodeProtoTerm fnVal <*> decodeProtoTerm argVal
  BoxedVal (Data1 tag absVal)
    | tag == TT.metaTermFLamTag ->
        PLam <$> decodeProtoTerm absVal
  BoxedVal (Data2 tag bndVal absVal)
    | tag == TT.metaTermFLetTag ->
        PLet <$> decodeProtoTerm bndVal <*> decodeProtoTerm absVal
  BoxedVal (DataC tag [cVal, tVal, eVal])
    | tag == TT.metaTermFIfTag ->
        PIf <$> decodeProtoTerm cVal <*> decodeProtoTerm tVal <*> decodeProtoTerm eVal
  BoxedVal (Data2 tag hVal eVal)
    | tag == TT.metaTermFHandleTag ->
        PHandle <$> decodeProtoTerm hVal <*> decodeProtoTerm eVal
  BoxedVal (Data2 tag tmVal tyVal)
    | tag == TT.metaTermFAnnTag ->
        PAnn <$> decodeProtoTerm tmVal <*> decodeMetaType tyVal
  BoxedVal (Data1 tag refVal)
    | tag == TT.metaTermFRefTag ->
        PRef <$> decodeReference refVal
  BoxedVal (Data1 tag crVal)
    | tag == TT.metaTermFConstructorTag ->
        PConstructor <$> decodeConstructorReference crVal
  BoxedVal (Data1 tag crVal)
    | tag == TT.metaTermFRequestTag ->
        PRequest <$> decodeConstructorReference crVal
  BoxedVal (Data1 tag litVal)
    | tag == TT.metaTermFLitTag ->
        PLit <$> decodeProtoLiteral litVal
  BoxedVal (Data1 tag seqVal)
    | tag == TT.metaTermFListTag ->
        PList <$> decodeList decodeProtoTerm seqVal
  BoxedVal (Data1 tag rVal)
    | tag == TT.metaTermFTermLinkTag ->
        PTermLink <$> decodeReferent rVal
  BoxedVal (Data1 tag rVal)
    | tag == TT.metaTermFTypeLinkTag ->
        PTypeLink <$> decodeReference rVal
  BoxedVal (Data2 tag bsVal bodyVal)
    | tag == TT.metaTermFLetRecTag ->
        PLetRec <$> decodeList decodeProtoTerm bsVal <*> decodeProtoTerm bodyVal
  BoxedVal (Data2 tag scrutVal casesVal)
    | tag == TT.metaTermFMatchTag ->
        PMatch <$> decodeProtoTerm scrutVal <*> decodeList decodeProtoMatchCase casesVal
  BoxedVal (Data2 tag segVal tyVal)
    | tag == TT.metaTermFSplicedTag ->
        PSpliced <$> decodeSegment segVal <*> decodeMetaType tyVal
  v -> shapeError "meta.TermF (proto)" v

decodeProtoMatchCase :: Val -> Either Text (ProtoMatchCase Symbol ())
decodeProtoMatchCase = \case
  BoxedVal (DataC tag [pVal, gVal, bVal])
    | tag == TT.metaMatchCaseTag -> do
        pat <- decodeProtoPattern pVal
        guard <- decodeOptional decodeProtoTerm gVal
        body <- decodeProtoTerm bVal
        pure (ProtoMatchCase pat guard body)
  v -> shapeError "meta.MatchCase (proto)" v

decodeProtoLiteral :: Val -> Either Text ProtoLit
decodeProtoLiteral = \case
  BoxedVal (Data1 tag inner)
    | TN.typeReference (Tags.typeTag tag) == Meta.literalRef ->
        if
          | tag == TT.metaLitNatTag, NatVal n <- inner -> pure (PNat n)
          | tag == TT.metaLitIntTag, IntVal i <- inner -> pure (PInt (fromIntegral i))
          | tag == TT.metaLitFloatTag, DoubleVal f <- inner -> pure (PFloat f)
          | tag == TT.metaLitCharTag, CharVal c <- inner -> pure (PChar c)
          | tag == TT.metaLitBooleanTag -> PBoolean <$> decodeBoolean inner
          | tag == TT.metaLitTextTag -> PText <$> decodeText inner
          | tag == TT.metaLitBytesTag -> PBytes <$> decodeBytes inner
          | otherwise -> Left ("Meta.compile: unknown Literal tag (proto): " <> Text.pack (show tag))
  v -> shapeError "meta.Literal (proto)" v

decodeSegment :: Val -> Either Text (Int, Int)
decodeSegment = \case
  BoxedVal (Data2 tag startVal endVal)
    | tag == TT.metaSegmentTag -> do
        start <- decodeNat startVal
        end <- decodeNat endVal
        pure (fromIntegral start, fromIntegral end)
  v -> shapeError "literal.Segment" v

-- ---------------------------------------------------------------
-- meta.Term f wrapper
-- ---------------------------------------------------------------

decodeMetaTerm :: Val -> Either Text (Term Symbol ())
decodeMetaTerm v = case v of
  BoxedVal (Data2 tag _freeVars abtVal)
    | tag == TT.metaTermTermTag ->
        decodeAbt abtVal
  _ -> shapeError "meta.Term" v

-- ---------------------------------------------------------------
-- meta.ABT f a
--
-- @ABT f a = Var Name | Abs Name a | Cycle a | Tm (f a)@
-- ---------------------------------------------------------------

decodeAbt :: Val -> Either Text (Term Symbol ())
decodeAbt = \case
  BoxedVal (Data1 tag nameVal)
    | tag == TT.metaAbtVarTag -> do
        name <- decodeName nameVal
        pure (Term.var () (nameToSymbol name))
  BoxedVal (Data2 tag nameVal bodyVal)
    | tag == TT.metaAbtAbsTag -> do
        name <- decodeName nameVal
        body <- decodeMetaTerm bodyVal
        pure (ABT.abs' () (nameToSymbol name) body)
  BoxedVal (Data1 tag bodyVal)
    | tag == TT.metaAbtCycleTag -> do
        body <- decodeMetaTerm bodyVal
        pure (ABT.cycle' () body)
  BoxedVal (Data1 tag fVal)
    | tag == TT.metaAbtTmTag ->
        decodeTermF fVal
  v -> shapeError "meta.ABT" v

-- ---------------------------------------------------------------
-- meta.TermF — Unison-term base functor.
-- ---------------------------------------------------------------

decodeTermF :: Val -> Either Text (Term Symbol ())
decodeTermF = \case
  BoxedVal (Data1 tag fields)
    | tag == TT.metaTermFRecordTag ->
        Term.record () . Map.fromList <$> decodeFields decodeMetaTerm fields
  BoxedVal (DataC tag [label, target, value])
    | tag == TT.metaTermFRecordSetTag ->
        Term.recordSet () <$> decodeText label <*> decodeMetaTerm target <*> decodeMetaTerm value
  BoxedVal (DataC tag [path, updates, target])
    | tag == TT.metaTermFRecordSetBlockTag -> do
        fields <- decodeFields decodeMetaTerm updates
        when (null fields) (Left "Empty record update block.")
        Term.recordSetBlock () <$> decodeList decodeText path <*> pure fields <*> decodeMetaTerm target
  -- App fn arg
  BoxedVal (Data2 tag fnVal argVal)
    | tag == TT.metaTermFAppTag -> do
        fn <- decodeMetaTerm fnVal
        arg <- decodeMetaTerm argVal
        pure (Term.app () fn arg)
  -- Lam wraps an Abs Term
  BoxedVal (Data1 tag absVal)
    | tag == TT.metaTermFLamTag -> do
        absT <- decodeMetaTerm absVal
        pure (ABT.tm' () (Term.Lam absT))
  -- Let bnd body (body is an Abs)
  BoxedVal (Data2 tag bndVal absVal)
    | tag == TT.metaTermFLetTag -> do
        bnd <- decodeMetaTerm bndVal
        absT <- decodeMetaTerm absVal
        pure (ABT.tm' () (Term.Let False bnd absT))
  -- If c t e — uses DataG (3 args)
  BoxedVal (DataC tag [cVal, tVal, eVal])
    | tag == TT.metaTermFIfTag -> do
        c <- decodeMetaTerm cVal
        t <- decodeMetaTerm tVal
        e <- decodeMetaTerm eVal
        pure (Term.iff () c t e)
  -- Handle h e
  BoxedVal (Data2 tag hVal eVal)
    | tag == TT.metaTermFHandleTag -> do
        h <- decodeMetaTerm hVal
        e <- decodeMetaTerm eVal
        pure (ABT.tm' () (Term.Handle h e))
  -- Ann a (Term TypeF)
  BoxedVal (Data2 tag tmVal tyVal)
    | tag == TT.metaTermFAnnTag -> do
        tm <- decodeMetaTerm tmVal
        ty <- decodeMetaType tyVal
        pure (Term.ann () tm ty)
  -- Ref Reference
  BoxedVal (Data1 tag refVal)
    | tag == TT.metaTermFRefTag -> do
        r <- decodeReference refVal
        pure (Term.ref () r)
  -- Constructor ConstructorReference
  BoxedVal (Data1 tag crVal)
    | tag == TT.metaTermFConstructorTag -> do
        cr <- decodeConstructorReference crVal
        pure (Term.constructor () cr)
  -- Request ConstructorReference
  BoxedVal (Data1 tag crVal)
    | tag == TT.metaTermFRequestTag -> do
        cr <- decodeConstructorReference crVal
        pure (Term.request () cr)
  -- Lit Literal
  BoxedVal (Data1 tag litVal)
    | tag == TT.metaTermFLitTag ->
        decodeLiteral litVal
  -- List [a]
  BoxedVal (Data1 tag seqVal)
    | tag == TT.metaTermFListTag -> do
        xs <- decodeList decodeMetaTerm seqVal
        pure (Term.list () xs)
  -- TermLink Referent
  BoxedVal (Data1 tag rVal)
    | tag == TT.metaTermFTermLinkTag -> do
        r <- decodeReferent rVal
        pure (Term.termLink () r)
  -- TypeLink Reference
  BoxedVal (Data1 tag rVal)
    | tag == TT.metaTermFTypeLinkTag -> do
        r <- decodeReference rVal
        pure (Term.typeLink () r)
  -- LetRec [bindings] body — bindings and body are sub-Terms (the
  -- ABT.Cycle binders live above this LetRec node, so what we get
  -- here is the F-level constructor only).
  BoxedVal (Data2 tag bsVal bodyVal)
    | tag == TT.metaTermFLetRecTag -> do
        bs <- decodeList decodeMetaTerm bsVal
        body <- decodeMetaTerm bodyVal
        -- isTop = False is the conservative default; the typechecker
        -- and runtime don't distinguish top vs nested let-rec for
        -- meta-decoded terms.
        pure (ABT.tm' () (Term.LetRec False bs body))
  BoxedVal (Data2 tag scrutVal casesVal)
    | tag == TT.metaTermFMatchTag -> do
        scrut <- decodeMetaTerm scrutVal
        cases <- decodeList decodeMatchCase casesVal
        pure (ABT.tm' () (Term.Match scrut cases))
  v -> shapeError "meta.TermF" v

-- ---------------------------------------------------------------
-- meta.Term meta.TypeF — inverse of MetaDecompile.typeTermVal.
--
-- A 'meta.Term meta.TypeF' is the same @Term f = Term (Set Name)
-- (ABT f (Term f))@ wrapper as a meta.Term meta.TermF, just
-- parameterised by 'meta.TypeF' instead of 'meta.TermF'. The decode
-- pipeline mirrors 'decodeMetaTerm'/'decodeAbt'/'decodeTermF' but
-- produces 'Type.Type Symbol ()' values instead of source terms.
-- ---------------------------------------------------------------

decodeMetaType :: Val -> Either Text (Type.Type Symbol ())
decodeMetaType v = case v of
  BoxedVal (Data2 tag _freeVars abtVal)
    | tag == TT.metaTermTermTag ->
        decodeTypeAbt abtVal
  _ -> shapeError "meta.Term meta.TypeF" v

decodeTypeAbt :: Val -> Either Text (Type.Type Symbol ())
decodeTypeAbt = \case
  BoxedVal (Data1 tag nameVal)
    | tag == TT.metaAbtVarTag -> do
        name <- decodeName nameVal
        pure (Type.var () (nameToSymbol name))
  BoxedVal (Data2 tag nameVal bodyVal)
    | tag == TT.metaAbtAbsTag -> do
        name <- decodeName nameVal
        body <- decodeMetaType bodyVal
        pure (ABT.abs' () (nameToSymbol name) body)
  BoxedVal (Data1 tag bodyVal)
    | tag == TT.metaAbtCycleTag -> do
        body <- decodeMetaType bodyVal
        pure (ABT.cycle' () body)
  BoxedVal (Data1 tag fVal)
    | tag == TT.metaAbtTmTag ->
        decodeTypeF fVal
  v -> shapeError "meta.ABT (TypeF)" v

decodeTypeF :: Val -> Either Text (Type.Type Symbol ())
decodeTypeF = \case
  BoxedVal (Data2 tag row fields)
    | tag == TT.metaTypeFRecordTag -> do
        extra <- decodeOptional decodeMetaType row
        Type.record () (maybe Type.NoExtraFields Type.HasExtraFields extra) . Map.fromList <$> decodeFields decodeMetaType fields
  BoxedVal (Data1 tag refVal)
    | tag == TT.metaTypeFRefTag -> do
        r <- decodeReference refVal
        pure (Type.ref () r)
  BoxedVal (Data2 tag aVal bVal)
    | tag == TT.metaTypeFArrowTag -> do
        a <- decodeMetaType aVal
        b <- decodeMetaType bVal
        pure (Type.arrow () a b)
  BoxedVal (Data2 tag aVal bVal)
    | tag == TT.metaTypeFImplicitArrowTag -> do
        a <- decodeMetaType aVal
        b <- decodeMetaType bVal
        pure (ABT.tm' () (Type.ImplicitArrow a b))
  BoxedVal (Data2 tag aVal bVal)
    | tag == TT.metaTypeFAppTag -> do
        a <- decodeMetaType aVal
        b <- decodeMetaType bVal
        pure (Type.app () a b)
  BoxedVal (Data2 tag aVal bVal)
    | tag == TT.metaTypeFEffectTag -> do
        a <- decodeMetaType aVal
        b <- decodeMetaType bVal
        pure (ABT.tm' () (Type.Effect a b))
  BoxedVal (Data1 tag seqVal)
    | tag == TT.metaTypeFEffectsTag -> do
        es <- decodeList decodeMetaType seqVal
        pure (ABT.tm' () (Type.Effects es))
  BoxedVal (Data1 tag bodyVal)
    | tag == TT.metaTypeFForallTag -> do
        body <- decodeMetaType bodyVal
        pure (ABT.tm' () (Type.Forall body))
  BoxedVal (Data1 tag bodyVal)
    | tag == TT.metaTypeFIntroOuterTag -> do
        body <- decodeMetaType bodyVal
        pure (ABT.tm' () (Type.IntroOuter body))
  BoxedVal (Data2 tag aVal kVal)
    | tag == TT.metaTypeFAnnTag -> do
        a <- decodeMetaType aVal
        k <- decodeKind kVal
        pure (ABT.tm' () (Type.Ann a k))
  v -> shapeError "meta.TypeF" v

-- meta.Kind = KStar | KArrow Kind Kind
decodeKind :: Val -> Either Text Kind.Kind
decodeKind = \case
  BoxedVal (Enum tag)
    | tag == TT.metaKindKStarTag ->
        pure Kind.Star
  BoxedVal (Data2 tag aVal bVal)
    | tag == TT.metaKindKArrowTag -> do
        a <- decodeKind aVal
        b <- decodeKind bVal
        pure (Kind.Arrow a b)
  v -> shapeError "meta.Kind" v

-- ---------------------------------------------------------------
-- meta.MatchCase — inverse of MetaDecompile.matchCaseVal.
-- ---------------------------------------------------------------

decodeMatchCase :: Val -> Either Text (MatchCase () (Term Symbol ()))
decodeMatchCase = \case
  BoxedVal (DataC tag [pVal, gVal, bVal])
    | tag == TT.metaMatchCaseTag -> do
        pat <- decodePattern pVal
        guard <- decodeOptional decodeMetaTerm gVal
        body <- decodeMetaTerm bVal
        pure (MatchCase pat guard body)
  v -> shapeError "meta.MatchCase" v

-- ---------------------------------------------------------------
-- meta.Pattern — inverse of MetaDecompile.patternVal.
-- ---------------------------------------------------------------

decodePattern :: Val -> Either Text (Pattern ())
decodePattern = \case
  BoxedVal (Enum tag)
    | tag == TT.metaPatternPUnboundTag ->
        pure (Pat.Unbound ())
  BoxedVal (Data1 tag inner)
    | TN.typeReference (Tags.typeTag tag) == Meta.patternRef ->
        if
          | tag == TT.metaPatternPBooleanTag -> do
              b <- decodeBoolean inner
              pure (Pat.Boolean () b)
          | tag == TT.metaPatternPIntTag,
            IntVal i <- inner ->
              pure (Pat.Int () (fromIntegral i))
          | tag == TT.metaPatternPNatTag,
            NatVal n <- inner ->
              pure (Pat.Nat () n)
          | tag == TT.metaPatternPFloatTag,
            DoubleVal f <- inner ->
              pure (Pat.Float () f)
          | tag == TT.metaPatternPTextTag -> do
              t <- decodeText inner
              pure (Pat.Text () t)
          | tag == TT.metaPatternPCharTag,
            CharVal c <- inner ->
              pure (Pat.Char () c)
          | tag == TT.metaPatternPBytesTag -> do
              b <- decodeBytes inner
              pure (Pat.Bytes () b)
          | tag == TT.metaPatternPVarTag -> do
              _name <- decodeText inner
              pure (Pat.Var ())
          | tag == TT.metaPatternPEffectPureTag -> do
              p <- decodePattern inner
              pure (Pat.EffectPure () p)
          | tag == TT.metaPatternPRecordTag -> do
              fields <- decodeFields decodePattern inner
              -- Pattern binders are positional. Sorting here would silently
              -- change which variable is bound to which field.
              let ps = Map.fromList fields
              unless (Map.keys ps == fmap fst fields) (Left "Record pattern fields must be in ascending order.")
              pure (Pat.RecordLiteral () ps)
          | tag == TT.metaPatternPSequenceLiteralTag -> do
              ps <- decodeList decodePattern inner
              pure (Pat.SequenceLiteral () ps)
          | otherwise ->
              Left ("Meta.compile: unknown Pattern Data1 tag: " <> Text.pack (show tag))
  BoxedVal (DataC tag [rVal, cidVal, psVal])
    | tag == TT.metaPatternPConstructorTag -> do
        r <- decodeReference rVal
        cid <- decodeNat cidVal
        ps <- decodeList decodePattern psVal
        pure (Pat.Constructor () (ConstructorReference r (fromIntegral cid)) ps)
  BoxedVal (DataC tag [rVal, cidVal, psVal, contVal])
    | tag == TT.metaPatternPEffectBindTag -> do
        r <- decodeReference rVal
        cid <- decodeNat cidVal
        ps <- decodeList decodePattern psVal
        cont <- decodePattern contVal
        pure (Pat.EffectBind () (ConstructorReference r (fromIntegral cid)) ps cont)
  BoxedVal (DataC tag [_nameVal, pVal])
    | tag == TT.metaPatternPAsTag -> do
        p <- decodePattern pVal
        pure (Pat.As () p)
  BoxedVal (DataC tag [lVal, opVal, rVal])
    | tag == TT.metaPatternPSequenceOpTag -> do
        l <- decodePattern lVal
        op <- decodeSeqOp opVal
        r <- decodePattern rVal
        pure (Pat.SequenceOp () l op r)
  v -> shapeError "meta.Pattern" v

decodeProtoPattern :: Val -> Either Text (ProtoPat Symbol ())
decodeProtoPattern = \case
  BoxedVal (Enum tag)
    | tag == TT.metaPatternPUnboundTag ->
        pure PPUnbound
  BoxedVal (Data1 tag inner)
    | TN.typeReference (Tags.typeTag tag) == Meta.patternRef ->
        if
          | tag == TT.metaPatternPBooleanTag -> do
              b <- decodeBoolean inner
              pure (PPBoolean b)
          | tag == TT.metaPatternPIntTag,
            IntVal i <- inner ->
              pure (PPInt (fromIntegral i))
          | tag == TT.metaPatternPNatTag,
            NatVal n <- inner ->
              pure (PPNat n)
          | tag == TT.metaPatternPFloatTag,
            DoubleVal f <- inner ->
              pure (PPFloat f)
          | tag == TT.metaPatternPTextTag -> do
              t <- decodeText inner
              pure (PPText t)
          | tag == TT.metaPatternPCharTag,
            CharVal c <- inner ->
              pure (PPChar c)
          | tag == TT.metaPatternPBytesTag -> do
              b <- decodeBytes inner
              pure (PPBytes b)
          | tag == TT.metaPatternPVarTag -> do
              name <- decodeText inner
              pure (PPVar name)
          | tag == TT.metaPatternPEffectPureTag -> do
              p <- decodeProtoPattern inner
              pure (PPEffectPure p)
          | tag == TT.metaPatternPRecordTag -> do
              fields <- decodeFields decodeProtoPattern inner
              pure (PPRecord fields)
          | tag == TT.metaPatternPSequenceLiteralTag -> do
              ps <- decodeList decodeProtoPattern inner
              pure (PPSequenceLiteral ps)
          | otherwise ->
              Left ("Meta.compile: unknown Pattern Data1 tag (proto): " <> Text.pack (show tag))
  BoxedVal (DataC tag [rVal, cidVal, psVal])
    | tag == TT.metaPatternPConstructorTag -> do
        r <- decodeReference rVal
        cid <- decodeNat cidVal
        ps <- decodeList decodeProtoPattern psVal
        pure (PPConstructor (ConstructorReference r (fromIntegral cid)) ps)
  BoxedVal (DataC tag [rVal, cidVal, psVal, contVal])
    | tag == TT.metaPatternPEffectBindTag -> do
        r <- decodeReference rVal
        cid <- decodeNat cidVal
        ps <- decodeList decodeProtoPattern psVal
        cont <- decodeProtoPattern contVal
        pure (PPEffectBind (ConstructorReference r (fromIntegral cid)) ps cont)
  BoxedVal (DataC tag [nameVal, pVal])
    | tag == TT.metaPatternPAsTag -> do
        name <- decodeText nameVal
        p <- decodeProtoPattern pVal
        pure (PPAs name p)
  BoxedVal (DataC tag [lVal, opVal, rVal])
    | tag == TT.metaPatternPSequenceOpTag -> do
        l <- decodeProtoPattern lVal
        op <- decodeSeqOp opVal
        r <- decodeProtoPattern rVal
        pure (PPSequenceOp l op r)
  BoxedVal (Data2 tag segVal tyVal)
    | tag == TT.metaPatternPSplicedTag -> do
        seg <- decodeSegment segVal
        ty <- decodeMetaType tyVal
        pure (PPSpliced seg ty)
  v -> shapeError "meta.Pattern (proto)" v

decodeSeqOp :: Val -> Either Text SeqOp
decodeSeqOp = \case
  BoxedVal (Enum tag)
    | TN.typeReference (Tags.typeTag tag) == Meta.seqOpRef ->
        if
          | tag == TT.metaSeqOpPConsTag -> pure Pat.Cons
          | tag == TT.metaSeqOpPSnocTag -> pure Pat.Snoc
          | tag == TT.metaSeqOpPConcatTag -> pure Pat.Concat
          | otherwise -> Left ("Meta.compile: unknown SeqOp tag: " <> Text.pack (show tag))
  v -> shapeError "meta.SeqOp" v

decodeOptional :: (Val -> Either Text a) -> Val -> Either Text (Maybe a)
decodeOptional f = \case
  BoxedVal (Enum tag)
    | tag == Tags.noneTag -> pure Nothing
  BoxedVal (Data1 tag inner)
    | tag == Tags.someTag -> Just <$> f inner
  v -> shapeError "Optional" v

decodeNat :: Val -> Either Text Word64
decodeNat = \case
  NatVal n -> pure n
  v -> shapeError "Nat" v

-- ---------------------------------------------------------------
-- meta.Literal
-- ---------------------------------------------------------------

decodeLiteral :: Val -> Either Text (Term Symbol ())
decodeLiteral = \case
  BoxedVal (Data1 tag inner)
    | TN.typeReference (Tags.typeTag tag) == Meta.literalRef ->
        if
          | tag == TT.metaLitNatTag, NatVal n <- inner -> pure (Term.nat () n)
          | tag == TT.metaLitIntTag, IntVal i <- inner -> pure (Term.int () (fromIntegral i))
          | tag == TT.metaLitFloatTag, DoubleVal f <- inner -> pure (Term.float () f)
          | tag == TT.metaLitCharTag, CharVal c <- inner -> pure (Term.char () c)
          | tag == TT.metaLitBooleanTag -> do
              b <- decodeBoolean inner
              pure (Term.boolean () b)
          | tag == TT.metaLitTextTag -> do
              t <- decodeText inner
              pure (Term.text () t)
          | tag == TT.metaLitBytesTag -> do
              b <- decodeBytes inner
              -- Bytes literals have no dedicated Term constructor;
              -- mirror Decompile.decompileBytes by lowering to a
              -- `Bytes.fromList [n0, n1, …]` call. The typechecker
              -- and runtime both understand this form.
              let nats = Term.list () (Term.nat () . fromIntegral <$> Bytes.toWord8s b)
              pure (Term.app () (Term.builtin () (fromString "Bytes.fromList")) nats)
          | otherwise ->
              Left ("Meta.compile: unknown Literal tag: " <> Text.pack (show tag))
  v -> shapeError "meta.Literal" v

-- ---------------------------------------------------------------
-- Leaf decoders
-- ---------------------------------------------------------------

decodeName :: Val -> Either Text Text
decodeName = \case
  BoxedVal (Data1 tag inner)
    | tag == TT.metaNameNameTag -> decodeText inner
  v -> shapeError "meta.Name" v

decodeReference :: Val -> Either Text Reference
decodeReference = \case
  BoxedVal (Data1 tag inner)
    | tag == TT.metaReferenceBuiltinTag -> do
        t <- decodeText inner
        pure (Reference.Builtin t)
  BoxedVal (Data2 tag hashVal posVal)
    | tag == TT.metaReferenceDerivedTag -> do
        h <- decodeHash hashVal
        case posVal of
          NatVal n -> pure (Reference.DerivedId (Reference.Id h n))
          _ -> shapeError "Reference position (Nat)" posVal
  v -> shapeError "meta.Reference" v

decodeHash :: Val -> Either Text Hash.Hash
decodeHash = \case
  BoxedVal (Data1 tag inner)
    | tag == TT.metaHashHashTag -> do
        bs <- decodeBytes inner
        pure (Hash.fromByteString (Bytes.toByteString bs))
  v -> shapeError "meta.Hash" v

decodeConstructorReference :: Val -> Either Text (GConstructorReference Reference)
decodeConstructorReference = \case
  BoxedVal (Data2 tag rVal posVal)
    | tag == TT.metaConstructorReferenceTag -> do
        r <- decodeReference rVal
        case posVal of
          NatVal n -> pure (ConstructorReference r (fromIntegral n))
          _ -> shapeError "ConstructorReference index (Nat)" posVal
  v -> shapeError "meta.ConstructorReference" v

decodeReferent :: Val -> Either Text Referent
decodeReferent = \case
  BoxedVal (Data1 tag inner)
    | tag == TT.metaReferentRefRefTag -> do
        r <- decodeReference inner
        pure (Referent.Ref r)
    | tag == TT.metaReferentRefConTag -> do
        cr <- decodeConstructorReference inner
        -- We don't have ConstructorType info; default to Data. The
        -- typechecker mostly cares about the reference, not whether
        -- it's a data ctor vs effect ctor, when looking up types.
        pure (Referent.Con cr CT.Data)
  v -> shapeError "meta.Referent" v

-- ---------------------------------------------------------------
-- Container/primitive helpers
-- ---------------------------------------------------------------

-- Preserve source order for update blocks. Reject duplicates before
-- constructing a map so a hand-built tree cannot silently lose a field.
decodeFields :: (Val -> Either Text a) -> Val -> Either Text [(Text, a)]
decodeFields f val = do
  fields <- decodeList field val
  unless (Set.size (Set.fromList (fst <$> fields)) == length fields) (Left "Duplicate record field.")
  pure fields
  where
    field (BoxedVal (Data2 tag label (BoxedVal (Data2 inner value (BoxedVal (Enum unit))))))
      | tag == Tags.pairTag,
        inner == Tags.pairTag,
        unit == Tags.unitTag =
          (,) <$> decodeText label <*> f value
    field v = shapeError "(Text, value)" v

decodeText :: Val -> Either Text Text
decodeText = \case
  BoxedVal (TextC t) -> pure (Util.Text.toText t)
  v -> shapeError "Text" v

decodeBytes :: Val -> Either Text Bytes.Bytes
decodeBytes = \case
  BoxedVal (BytesC b) -> pure b
  v -> shapeError "Bytes" v

decodeBoolean :: Val -> Either Text Bool
decodeBoolean = \case
  BoxedVal (Enum tag)
    | tag == Tags.trueTag -> pure True
    | tag == Tags.falseTag -> pure False
  v -> shapeError "Boolean" v

decodeList :: (Val -> Either Text a) -> Val -> Either Text [a]
decodeList f = \case
  BoxedVal (ListC sq) -> traverse f (toList sq)
  v -> shapeError "List" v

-- ---------------------------------------------------------------
-- Symbol / Var helpers
-- ---------------------------------------------------------------

nameToSymbol :: Text -> Symbol
nameToSymbol = Var.named

-- ---------------------------------------------------------------
-- Errors
-- ---------------------------------------------------------------

shapeError :: Text -> Val -> Either Text a
shapeError expected _v =
  Left ("Meta.compile: expected " <> expected <> ", got mismatched runtime shape")

-- ---------------------------------------------------------------
-- Typechecker call
-- ---------------------------------------------------------------

-- | Run Unison's typechecker on a source-level term using only the
-- builtin type environment plus the caller-supplied 'TypeLookup'.
-- Returns either an explanation of the typecheck failure or the
-- inferred 'Type'.
--
-- The caller is responsible for assembling a 'TypeLookup' covering
-- the transitive type/decl dependencies of @tm@ — see
-- 'Unison.Runtime.Interface.typeLookupForMetaTerm' for the canonical
-- IO-side dep walk over a 'CodeLookup'. Builtins are always merged
-- in; pass 'mempty' if the term only references builtins.
--
-- The constructed 'Env' has no TDNR, no ambient abilities, and no
-- namespace givens — sufficient for typechecking fully-elaborated
-- terms that came back through 'Meta.decompile' or were constructed
-- programmatically. Adding any of those is straightforward when a
-- future meta surface needs them.
typecheckTerm :: TL.TypeLookup Symbol () -> Term Symbol () -> Either Text (Type Symbol ())
typecheckTerm extraTL tm =
  let env :: Env Symbol ()
      env =
        Env
          { ambientAbilities = [],
            typeLookup = extraTL <> (() <$ Builtin.typeLookup),
            termsByShortname = Map.empty,
            freeNameToFuzzyTermsByShortName = Map.empty,
            topLevelComponents = Map.empty,
            variances = Map.empty
          }
      ppe = PPE.empty
      pmccSwitch = Context.PatternMatchCoverageCheckAndKindInferenceSwitch'Enabled
      (maybeTy, notes) =
        runIdentity (Result.runResultT (Typechecker.synthesize ppe pmccSwitch env tm))
   in case maybeTy of
        Just ty -> Right ty
        Nothing -> Left ("Meta.typecheck: failed: " <> Text.pack (show notes))

-- | Combined entry point used by the @MTYC@ primop: decode the
-- runtime 'Val', then run 'typecheckTerm' on the result. Returns
-- the inferred 'Type' on success, or an explanation otherwise.
--
-- The 'TypeLookup' argument extends 'Builtin.typeLookup' with any
-- codebase-resident dependencies the term may reference.
typecheckVal :: TL.TypeLookup Symbol () -> Val -> Either Text (Type Symbol ())
typecheckVal extraTL v = compileTerm v >>= typecheckTerm extraTL
