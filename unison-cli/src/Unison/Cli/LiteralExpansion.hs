-- | CLI executor for the literal expansion pass (prototype/tlm):
-- resolves notation heads against the current names snapshot,
-- evaluates handler terms with the sandboxed runtime, and decodes
-- their proto-expansion results.
module Unison.Cli.LiteralExpansion
  ( runLiteralExpansion,
  )
where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Unison.ABT qualified as ABT
import Unison.Cli.Monad (Env (..))
import Unison.Codebase qualified as Codebase
import Unison.Codebase.Execute qualified as Exec
import Unison.Codebase.Runtime qualified as Runtime
import Unison.Builtin.Decls qualified as DD
import Unison.ConstructorReference (GConstructorReference)
import Unison.ConstructorReference qualified as GConstructorReference
import Unison.ConstructorType qualified as CT
import Unison.Hash qualified as Hash
import Unison.Kind qualified as Kind
import Unison.Pattern (Pattern)
import Unison.Pattern qualified as Pat
import Unison.Codebase.Runtime.Profile (ProfileSpec (NoProf))
import Unison.HashQualified qualified as HQ
import Unison.Names (Names (..))
import Unison.Names qualified as Names
import Unison.NamesWithHistory qualified as NamesWithHistory
import Unison.Parser.Ann (Ann)
import Unison.Prelude
import Unison.PrettyPrintEnv qualified as PPE
import Unison.Reference (Reference)
import Unison.Reference qualified as Reference
import Unison.Referent (Referent)
import Unison.Referent qualified as Referent
import Unison.Runtime.Interface qualified as RuntimeInterface
import Unison.Runtime.MetaSource qualified as MetaSource
import Unison.Symbol (Symbol)
import Unison.Syntax.LiteralExpansion (Executor, ExpansionResult (..), desugarUnisonBody, expandLiteralsInFile)
import Unison.Syntax.LiteralProto (ProtoABT (..), ProtoF (..), ProtoLit (..), ProtoMatchCase (..), ProtoTerm (..))
import Unison.Syntax.Parser qualified as Parser
import Unison.Syntax.Name qualified as SyntaxName
import Unison.Term (Term)
import Unison.Term qualified as Term
import Unison.Type (Type)
import Unison.Type qualified as Type
import Unison.UnisonFile (UnisonFile)
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UFNames
import Unison.Util.Bytes qualified as Bytes
import Unison.Util.Pretty qualified as Pretty
import Unison.Var qualified as Var

runLiteralExpansion ::
  Env ->
  Names ->
  Parser.ParsingEnv IO ->
  UnisonFile Symbol Ann ->
  IO (Either Text (UnisonFile Symbol Ann))
runLiteralExpansion env names penv uf =
  expandLiteralsInFile penv executor uf
  where
    executor :: Executor Symbol
    executor ann headName body = do
      isUnison <- routesUnisonTemplate env names uf headName
      if isUnison
        then do
          result <- desugarUnisonBody penv ann ("$" <> headName <> "{{...}}") body
          pure (UnisonTemplate <$> result)
        else case resolveHead names uf headName of
          Left err -> pure (Left err)
          Right handlerRef -> do
            result <- runHandler env handlerRef headName body
            pure ((\(proto, declaredTy) -> ProtoExpansion proto declaredTy) <$> result)


-- | Whether a literal head routes to the @$unison@ desugaring
-- (prototype/tlm stage 2, Q48): the head resolves to the builtin
-- @@unison@ handler definition, or to a simple alias of it (a
-- same-file definition whose body is the builtin, or a codebase
-- definition whose term is a reference to it).
routesUnisonTemplate :: Env -> Names -> UnisonFile Symbol Ann -> Text -> IO Bool
routesUnisonTemplate env names uf headName
  | fileAlias = pure True
  | otherwise = case resolvedRef of
      Nothing -> pure False
      Just r
        | r == Reference.Builtin "unison" -> pure True
        | otherwise -> case r of
            Reference.DerivedId rid -> do
              mTerm <- Codebase.runTransaction env.codebase (Codebase.getTerm env.codebase rid)
              pure case mTerm of
                Just tm -> isUnisonRefTerm tm
                Nothing -> False
            _ -> pure False
  where
    fileAlias = case Map.lookup (Var.named headName) (UF.terms uf) of
      Just (_, tm) -> isUnisonAliasTerm tm
      Nothing -> False
    resolvedRef = case SyntaxName.parseText headName of
      Nothing -> Nothing
      Just parsedName ->
        case NamesWithHistory.lookupHQTerm NamesWithHistory.IncludeSuffixes (HQ.NameOnly parsedName) shadowedNames of
          refs
            | Set.size refs == 1 -> case Set.findMin refs of
                Referent.Ref r -> Just r
                Referent.Con _ _ -> Nothing
            | otherwise -> Nothing
    shadowedNames = Names.shadowing (UFNames.toNames uf) names
    isUnisonRefTerm tm = case tm of
      Term.Ref' r -> r == Reference.Builtin "unison"
      _ -> False
    isUnisonAliasTerm tm = case tm of
      Term.Var' v -> Var.name v == "unison"
      Term.Ref' r -> r == Reference.Builtin "unison"
      _ -> False

resolveHead :: Names -> UnisonFile Symbol Ann -> Text -> Either Text Referent
resolveHead names uf headName
  | headName `elem` fileTermNames =
      Left ("$" `Text.append` headName `Text.append` "{{...}}: same-file notation handlers are not yet supported")
  | otherwise =
      case SyntaxName.parseText headName of
        Nothing -> Left ("invalid notation head $" `Text.append` headName)
        Just parsedName ->
          case NamesWithHistory.lookupHQTerm NamesWithHistory.IncludeSuffixes (HQ.NameOnly parsedName) shadowedNames of
            refs
              | Set.null refs ->
                  Left ("unknown notation head $" `Text.append` headName)
              | Set.size refs > 1 ->
                  Left ("ambiguous notation head $" `Text.append` headName)
              | otherwise ->
                  case Set.findMin refs of
                    Referent.Ref r -> Right (Referent.Ref r)
                    Referent.Con _ _ -> Left ("notation head $" `Text.append` headName `Text.append` " is not a term handler")
  where
    fileTermNames = [Var.name v | v <- Map.keys (UF.terms uf)]
    shadowedNames = Names.shadowing (UFNames.toNames uf) names

runHandler :: Env -> Referent -> Text -> Text -> IO (Either Text (ProtoTerm Symbol (), Type Symbol ()))
runHandler env handlerRef headName body = case handlerRef of
  Referent.Ref termRef -> do
    mTy <- Codebase.runTransaction env.codebase (Codebase.getTypeOfTerm env.codebase termRef)
    case mTy of
      Nothing -> pure (Left (headDescription <> ": handler has no known type"))
      Just ty -> case declaredResultType ty of
        Left err -> pure (Left (headDescription <> ": " <> err))
        Right declaredTy -> evaluateHandler env termRef declaredTy body
  Referent.Con _ _ -> pure (Left (headDescription <> ": notation head is not a term handler"))
  where
    headDescription = "$" <> headName <> "{{...}}"

declaredResultType :: Type Symbol Ann -> Either Text (Type Symbol ())
declaredResultType ty = go ty
  where
    notHandler = Left "handler does not handle the Literal ability"
    go t = case ABT.out t of
      ABT.Abs _ body -> go body
      ABT.Tm (Type.Forall body) -> go body
      ABT.Tm (Type.IntroOuter body) -> go body
      ABT.Tm (Type.Ann body _) -> go body
      ABT.Tm (Type.ImplicitArrow _ body) -> go body
      ABT.Tm (Type.Arrow input _output) -> case input of
        Type.Apps' (Type.Ref' r) [abilitiesTy, _result]
          | r == Type.effectRef ->
              case findLiteralResultType (Type.flattenEffects abilitiesTy) of
                Just resultTy -> Right (generalize (ABT.amap (const ()) resultTy))
                Nothing -> notHandler
        _ -> notHandler
      _ -> notHandler
    generalize ty = case Set.toList (ABT.freeVars ty) of
      [] -> ty
      vs -> Type.foralls () vs ty
    findLiteralResultType [] = Nothing
    findLiteralResultType (ty : rest) = case ty of
      Type.App' (Type.Ref' r) resultTy
        | r == MetaSource.literalAbilityRef -> Just resultTy
      _ -> findLiteralResultType rest

evaluateHandler :: Env -> Reference -> Type Symbol () -> Text -> IO (Either Text (ProtoTerm Symbol (), Type Symbol ()))
evaluateHandler env termRef declaredTy body = do
    let requestTerm =
          Term.app ()
            (Term.request () (GConstructorReference.ConstructorReference MetaSource.literalAbilityRef 0))
            (Term.text () body)
        appTerm = Term.handle () (Term.ref () termRef) requestTerm
        codeLookup = const () <$> Exec.codebaseToCodeLookup env.codebase
    result <- Runtime.evaluateTerm codeLookup PPE.empty NoProf env.sandboxedRuntime appTerm
    case result of
      Left err -> pure (Left (Pretty.toANSI 80 (runIdentity (RuntimeInterface.prettyError (const (pure mempty)) err))))
      Right (_response, resultTerm) -> do
        pure $ case decodeProtoFromTerm resultTerm of
          Left err -> Left err
          Right proto -> Right (proto, declaredTy)

-- ---------------------------------------------------------------
-- Decode a decompiled proto-expansion value term
--
-- `Runtime.evaluateTerm` returns the handler result decompiled to
-- a source term (constructor applications), not a runtime `Val`,
-- so we walk that term directly. Constructor applications form a
-- spine: `App (App (Constructor cr) arg1) arg2 ...`.
-- ---------------------------------------------------------------

ctorSpine :: Term Symbol () -> (Term Symbol (), [Term Symbol ()])
ctorSpine tm = go tm []
  where
    go (Term.App' f x) acc = go f (x : acc)
    go t acc = (t, acc)

ctorIdOf :: Term Symbol () -> Either Text (Reference, Word64, [Term Symbol ()])
ctorIdOf tm = case ctorSpine tm of
  (Term.Constructor' (GConstructorReference.ConstructorReference r cid), args) ->
    Right (r, fromIntegral cid, args)
  _ -> Left "expected constructor application"

expectArgs :: String -> Int -> [Term Symbol ()] -> Either Text [Term Symbol ()]
expectArgs _name n args
  | length args == n = Right args
  | otherwise = Left ("wrong number of constructor arguments: " <> Text.pack (show (length args)))

arg1 :: String -> [Term Symbol ()] -> Either Text (Term Symbol ())
arg1 name args = case expectArgs name 1 args of
  Right [x] -> Right x
  Left err -> Left err
  _ -> Left "arg1: unexpected"

arg2 :: String -> [Term Symbol ()] -> Either Text (Term Symbol (), Term Symbol ())
arg2 name args = case expectArgs name 2 args of
  Right [x, y] -> Right (x, y)
  Left err -> Left err
  _ -> Left "arg2: unexpected"

arg3 :: String -> [Term Symbol ()] -> Either Text (Term Symbol (), Term Symbol (), Term Symbol ())
arg3 name args = case expectArgs name 3 args of
  Right [x, y, z] -> Right (x, y, z)
  Left err -> Left err
  _ -> Left "arg3: unexpected"

arg4 :: String -> [Term Symbol ()] -> Either Text (Term Symbol (), Term Symbol (), Term Symbol (), Term Symbol ())
arg4 name args = case expectArgs name 4 args of
  Right [w, x, y, z] -> Right (w, x, y, z)
  Left err -> Left err
  _ -> Left "arg4: unexpected"

decodeProtoFromTerm :: Term Symbol () -> Either Text (ProtoTerm Symbol ())
decodeProtoFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == MetaSource.termRef && cid == fromIntegral MetaSource.termTermId
    then do
      (_frees, abt) <- arg2 "meta.Term" args
      ProtoTerm <$> decodeProtoAbtFromTerm abt
    else Left "expected meta.Term value"

decodeProtoAbtFromTerm :: Term Symbol () -> Either Text (ProtoABT Symbol ())
decodeProtoAbtFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.abtRef
    then Left "expected meta.ABT value"
    else
      if cid == fromIntegral MetaSource.abtVarId
        then do
          nameTm <- arg1 "meta.ABT.Var" args
          PVar . Var.named <$> decodeNameFromTerm nameTm
        else if cid == fromIntegral MetaSource.abtAbsId
          then do
            (nameTm, bodyTm) <- arg2 "meta.ABT.Abs" args
            PAbs . Var.named <$> decodeNameFromTerm nameTm <*> decodeProtoFromTerm bodyTm
          else if cid == fromIntegral MetaSource.abtCycleId
            then do
              bodyTm <- arg1 "meta.ABT.Cycle" args
              PCycle <$> decodeProtoFromTerm bodyTm
            else if cid == fromIntegral MetaSource.abtTmId
              then do
                fTm <- arg1 "meta.ABT.Tm" args
                PTm <$> decodeProtoTermFFromTerm fTm
              else Left "unknown meta.ABT constructor"

decodeProtoTermFFromTerm :: Term Symbol () -> Either Text (ProtoF Symbol ())
decodeProtoTermFFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.termFRef
    then Left "expected meta.TermF value"
    else do
      let cidOf = fromIntegral
      case () of
        _
          | cid == cidOf MetaSource.termFAppId -> do
              (fTm, xTm) <- arg2 "meta.TermF.App" args
              PApp <$> decodeProtoFromTerm fTm <*> decodeProtoFromTerm xTm
          | cid == cidOf MetaSource.termFLamId -> do
              bodyTm <- arg1 "meta.TermF.Lam" args
              PLam <$> decodeProtoFromTerm bodyTm
          | cid == cidOf MetaSource.termFLetId -> do
              (bndTm, bodyTm) <- arg2 "meta.TermF.Let" args
              PLet <$> decodeProtoFromTerm bndTm <*> decodeProtoFromTerm bodyTm
          | cid == cidOf MetaSource.termFLetRecId -> do
              (bsTm, bodyTm) <- arg2 "meta.TermF.LetRec" args
              PLetRec <$> decodeTermListFromTerm decodeProtoFromTerm bsTm <*> decodeProtoFromTerm bodyTm
          | cid == cidOf MetaSource.termFIfId -> do
              (cTm, tTm, eTm) <- arg3 "meta.TermF.If" args
              PIf <$> decodeProtoFromTerm cTm <*> decodeProtoFromTerm tTm <*> decodeProtoFromTerm eTm
          | cid == cidOf MetaSource.termFMatchId -> do
              (scrutTm, casesTm) <- arg2 "meta.TermF.Match" args
              PMatch <$> decodeProtoFromTerm scrutTm <*> decodeTermListFromTerm decodeProtoMatchCaseFromTerm casesTm
          | cid == cidOf MetaSource.termFHandleId -> do
              (hTm, bodyTm) <- arg2 "meta.TermF.Handle" args
              PHandle <$> decodeProtoFromTerm hTm <*> decodeProtoFromTerm bodyTm
          | cid == cidOf MetaSource.termFAnnId -> do
              (tmTm, tyTm) <- arg2 "meta.TermF.Ann" args
              PAnn <$> decodeProtoFromTerm tmTm <*> decodeMetaTypeFromTerm tyTm
          | cid == cidOf MetaSource.termFRefId -> do
              refTm <- arg1 "meta.TermF.Ref" args
              PRef <$> decodeReferenceFromTerm refTm
          | cid == cidOf MetaSource.termFConstructorId -> do
              crTm <- arg1 "meta.TermF.Constructor" args
              PConstructor <$> decodeConstructorReferenceFromTerm crTm
          | cid == cidOf MetaSource.termFRequestId -> do
              crTm <- arg1 "meta.TermF.Request" args
              PRequest <$> decodeConstructorReferenceFromTerm crTm
          | cid == cidOf MetaSource.termFLitId -> do
              litTm <- arg1 "meta.TermF.Lit" args
              PLit <$> decodeProtoLitFromTerm litTm
          | cid == cidOf MetaSource.termFListId -> do
              xsTm <- arg1 "meta.TermF.List" args
              PList <$> decodeTermListFromTerm decodeProtoFromTerm xsTm
          | cid == cidOf MetaSource.termFTermLinkId -> do
              rTm <- arg1 "meta.TermF.TermLink" args
              PTermLink <$> decodeReferentFromTerm rTm
          | cid == cidOf MetaSource.termFTypeLinkId -> do
              rTm <- arg1 "meta.TermF.TypeLink" args
              PTypeLink <$> decodeReferenceFromTerm rTm
          | cid == cidOf MetaSource.termFSplicedId -> do
              (segTm, tyTm) <- arg2 "meta.TermF.Spliced" args
              PSpliced <$> decodeSegmentFromTerm segTm <*> decodeMetaTypeFromTerm tyTm
          | otherwise -> Left "unknown meta.TermF constructor"

asNatTerm :: Term Symbol () -> Either Text Word64
asNatTerm (Term.Nat' n) = Right n
asNatTerm _ = Left "expected Nat term"

asTextTerm :: Term Symbol () -> Either Text Text
asTextTerm (Term.Text' t) = Right t
asTextTerm _ = Left "expected Text term"

asBytesTerm :: Term Symbol () -> Either Text Bytes.Bytes
asBytesTerm tm = case tm of
  Term.App' (Term.Ref' r) listTm
    | r == Reference.Builtin "Bytes.fromList" -> do
        ns <- decodeTermListFromTerm asNatTerm listTm
        pure (Bytes.fromWord8s (map fromIntegral ns))
  _ -> Left "expected Bytes term"

decodeTermListFromTerm :: (Term Symbol () -> Either Text a) -> Term Symbol () -> Either Text [a]
decodeTermListFromTerm f (Term.List' xs) = traverse f (toList xs)
decodeTermListFromTerm _ _ = Left "expected list term"

decodeNameFromTerm :: Term Symbol () -> Either Text Text
decodeNameFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == MetaSource.nameRef && cid == fromIntegral MetaSource.nameNameId
    then do
      textTm <- arg1 "meta.Name" args
      asTextTerm textTm
    else Left "expected meta.Name value"

decodeHashFromTerm :: Term Symbol () -> Either Text Hash.Hash
decodeHashFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == MetaSource.hashRef && cid == fromIntegral MetaSource.hashHashId
    then do
      bytesTm <- arg1 "meta.Hash" args
      bs <- asBytesTerm bytesTm
      pure (Hash.fromByteString (Bytes.toByteString bs))
    else Left "expected meta.Hash value"

decodeReferenceFromTerm :: Term Symbol () -> Either Text Reference
decodeReferenceFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.referenceRef
    then Left "expected meta.Reference value"
    else if cid == fromIntegral MetaSource.referenceBuiltinId
      then do
        textTm <- arg1 "meta.Reference.ReferenceBuiltin" args
        Reference.Builtin <$> asTextTerm textTm
      else if cid == fromIntegral MetaSource.referenceDerivedId
        then do
          (hashTm, natTm) <- arg2 "meta.Reference.ReferenceDerived" args
          h <- decodeHashFromTerm hashTm
          n <- asNatTerm natTm
          pure (Reference.DerivedId (Reference.Id h (fromIntegral n)))
        else Left "unknown meta.Reference constructor"

decodeConstructorReferenceFromTerm :: Term Symbol () -> Either Text (GConstructorReference Reference)
decodeConstructorReferenceFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == MetaSource.constructorReferenceRef && cid == fromIntegral MetaSource.constructorReferenceCtorId
    then do
      (refTm, natTm) <- arg2 "meta.ConstructorReference" args
      ref <- decodeReferenceFromTerm refTm
      n <- asNatTerm natTm
      pure (GConstructorReference.ConstructorReference ref (fromIntegral n))
    else Left "expected meta.ConstructorReference value"

decodeReferentFromTerm :: Term Symbol () -> Either Text Referent
decodeReferentFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.referentRef
    then Left "expected meta.Referent value"
    else if cid == fromIntegral MetaSource.referentRefRefId
      then do
        refTm <- arg1 "meta.Referent.RefRef" args
        Referent.Ref <$> decodeReferenceFromTerm refTm
      else if cid == fromIntegral MetaSource.referentRefConId
        then do
          crTm <- arg1 "meta.Referent.RefCon" args
          Referent.Con <$> decodeConstructorReferenceFromTerm crTm <*> pure CT.Data
        else Left "unknown meta.Referent constructor"

singleArgTerm :: (Term Symbol () -> Either Text a) -> [Term Symbol ()] -> Either Text a
singleArgTerm f args = do
  payloadTm <- arg1 "single-arg constructor" args
  f payloadTm

decodeProtoLitFromTerm :: Term Symbol () -> Either Text ProtoLit
decodeProtoLitFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.literalRef
    then Left "expected meta.Literal value"
    else case () of
      _
        | cid == fromIntegral MetaSource.litNatId -> PNat <$> singleArgTerm asNatTerm args
        | cid == fromIntegral MetaSource.litIntId -> PInt <$> singleArgTerm asIntTerm args
        | cid == fromIntegral MetaSource.litFloatId -> PFloat <$> singleArgTerm asFloatTerm args
        | cid == fromIntegral MetaSource.litBooleanId -> PBoolean <$> singleArgTerm asBoolTerm args
        | cid == fromIntegral MetaSource.litTextId -> PText <$> singleArgTerm asTextTerm args
        | cid == fromIntegral MetaSource.litCharId -> PChar <$> singleArgTerm asCharTerm args
        | cid == fromIntegral MetaSource.litBytesId -> PBytes <$> singleArgTerm asBytesTerm args
        | otherwise -> Left "unknown meta.Literal constructor"
  where
    asIntTerm (Term.Int' n) = Right n
    asIntTerm _ = Left "expected Int term"
    asFloatTerm (Term.Float' f) = Right f
    asFloatTerm _ = Left "expected Float term"
    asBoolTerm (Term.Boolean' b) = Right b
    asBoolTerm _ = Left "expected Boolean term"
    asCharTerm (Term.Char' c) = Right c
    asCharTerm _ = Left "expected Char term"

decodeSegmentFromTerm :: Term Symbol () -> Either Text (Int, Int)
decodeSegmentFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == MetaSource.segmentRef && cid == fromIntegral MetaSource.segmentCtorId
    then do
      (startTm, endTm) <- arg2 "literal.Segment" args
      start <- asNatTerm startTm
      end <- asNatTerm endTm
      pure (fromIntegral start, fromIntegral end)
    else Left "expected literal.Segment value"

decodeOptionalFromTerm :: (Term Symbol () -> Either Text a) -> Term Symbol () -> Either Text (Maybe a)
decodeOptionalFromTerm f tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == DD.optionalRef && cid == fromIntegral DD.noneId
    then pure Nothing
    else if r == DD.optionalRef && cid == fromIntegral DD.someId
      then do
        xTm <- arg1 "Optional.Some" args
        Just <$> f xTm
      else Left "expected Optional value"

decodeProtoMatchCaseFromTerm :: Term Symbol () -> Either Text (ProtoMatchCase Symbol ())
decodeProtoMatchCaseFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == MetaSource.matchCaseRef && cid == fromIntegral MetaSource.matchCaseCtorId
    then do
      (patTm, guardTm, bodyTm) <- arg3 "meta.MatchCase" args
      ProtoMatchCase
        <$> decodePatternFromTerm patTm
        <*> decodeOptionalFromTerm decodeProtoFromTerm guardTm
        <*> decodeProtoFromTerm bodyTm
    else Left "expected meta.MatchCase value"

decodePatternFromTerm :: Term Symbol () -> Either Text (Pattern ())
decodePatternFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.patternRef
    then Left "expected meta.Pattern value"
    else case () of
      _
        | cid == fromIntegral MetaSource.patternPUnboundId -> pure (Pat.Unbound ())
        | cid == fromIntegral MetaSource.patternPVarId -> pure (Pat.Var ())
        | cid == fromIntegral MetaSource.patternPBooleanId -> Pat.Boolean () <$> singleArgTerm asBool args
        | cid == fromIntegral MetaSource.patternPIntId -> Pat.Int () <$> singleArgTerm asInt args
        | cid == fromIntegral MetaSource.patternPNatId -> Pat.Nat () <$> singleArgTerm asNatTerm args
        | cid == fromIntegral MetaSource.patternPFloatId -> Pat.Float () <$> singleArgTerm asFloat args
        | cid == fromIntegral MetaSource.patternPTextId -> Pat.Text () <$> singleArgTerm asTextTerm args
        | cid == fromIntegral MetaSource.patternPCharId -> Pat.Char () <$> singleArgTerm asChar args
        | cid == fromIntegral MetaSource.patternPBytesId -> Pat.Bytes () <$> singleArgTerm asBytesTerm args
        | cid == fromIntegral MetaSource.patternPConstructorId -> do
            (refTm, natTm, patsTm) <- arg3 "meta.Pattern.PConstructor" args
            ref <- decodeReferenceFromTerm refTm
            n <- asNatTerm natTm
            pats <- decodeTermListFromTerm decodePatternFromTerm patsTm
            pure (Pat.Constructor () (GConstructorReference.ConstructorReference ref (fromIntegral n)) pats)
        | cid == fromIntegral MetaSource.patternPAsId -> do
            pTm <- arg1 "meta.Pattern.PAs" args
            Pat.As () <$> decodePatternFromTerm pTm
        | cid == fromIntegral MetaSource.patternPEffectPureId -> do
            pTm <- arg1 "meta.Pattern.PEffectPure" args
            Pat.EffectPure () <$> decodePatternFromTerm pTm
        | cid == fromIntegral MetaSource.patternPEffectBindId -> do
            (refTm, natTm, patsTm, contTm) <- arg4 "meta.Pattern.PEffectBind" args
            ref <- decodeReferenceFromTerm refTm
            n <- asNatTerm natTm
            pats <- decodeTermListFromTerm decodePatternFromTerm patsTm
            cont <- decodePatternFromTerm contTm
            pure (Pat.EffectBind () (GConstructorReference.ConstructorReference ref (fromIntegral n)) pats cont)
        | cid == fromIntegral MetaSource.patternPSequenceLiteralId -> do
            patsTm <- arg1 "meta.Pattern.PSequenceLiteral" args
            Pat.SequenceLiteral () <$> decodeTermListFromTerm decodePatternFromTerm patsTm
        | cid == fromIntegral MetaSource.patternPSequenceOpId -> do
            (lTm, opTm, rTm) <- arg3 "meta.Pattern.PSequenceOp" args
            Pat.SequenceOp () <$> decodePatternFromTerm lTm <*> decodeSeqOpFromTerm opTm <*> decodePatternFromTerm rTm
        | otherwise -> Left "unknown meta.Pattern constructor"
  where
    asBool (Term.Boolean' b) = Right b
    asBool _ = Left "expected Boolean term"
    asInt (Term.Int' n) = Right n
    asInt _ = Left "expected Int term"
    asFloat (Term.Float' f) = Right f
    asFloat _ = Left "expected Float term"
    asChar (Term.Char' c) = Right c
    asChar _ = Left "expected Char term"

decodeSeqOpFromTerm :: Term Symbol () -> Either Text Pat.SeqOp
decodeSeqOpFromTerm tm = do
  (r, cid, _args) <- ctorIdOf tm
  if r /= MetaSource.seqOpRef
    then Left "expected meta.SeqOp value"
    else if cid == fromIntegral MetaSource.seqOpPConsId then Right Pat.Cons
    else if cid == fromIntegral MetaSource.seqOpPSnocId then Right Pat.Snoc
    else if cid == fromIntegral MetaSource.seqOpPConcatId then Right Pat.Concat
    else Left "unknown meta.SeqOp constructor"

decodeKindFromTerm :: Term Symbol () -> Either Text Kind.Kind
decodeKindFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.kindRef
    then Left "expected meta.Kind value"
    else if cid == fromIntegral MetaSource.kindKStarId then Right Kind.Star
    else if cid == fromIntegral MetaSource.kindKArrowId
      then do
        (aTm, bTm) <- arg2 "meta.Kind.KArrow" args
        Kind.Arrow <$> decodeKindFromTerm aTm <*> decodeKindFromTerm bTm
      else Left "unknown meta.Kind constructor"

decodeMetaTypeFromTerm :: Term Symbol () -> Either Text (Type Symbol ())
decodeMetaTypeFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == MetaSource.termRef && cid == fromIntegral MetaSource.termTermId
    then do
      (_frees, abt) <- arg2 "meta.Term (TypeF)" args
      decodeTypeAbtFromTerm abt
    else Left "expected meta.Term TypeF value"

decodeTypeAbtFromTerm :: Term Symbol () -> Either Text (Type Symbol ())
decodeTypeAbtFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.abtRef
    then Left "expected meta.ABT (TypeF) value"
    else if cid == fromIntegral MetaSource.abtVarId
      then do
        nameTm <- arg1 "meta.ABT.Var (TypeF)" args
        Type.var () . Var.named <$> decodeNameFromTerm nameTm
      else if cid == fromIntegral MetaSource.abtAbsId
        then do
          (nameTm, bodyTm) <- arg2 "meta.ABT.Abs (TypeF)" args
          ABT.abs' () . Var.named <$> decodeNameFromTerm nameTm <*> decodeMetaTypeFromTerm bodyTm
        else if cid == fromIntegral MetaSource.abtCycleId
          then do
            bodyTm <- arg1 "meta.ABT.Cycle (TypeF)" args
            ABT.cycle' () <$> decodeMetaTypeFromTerm bodyTm
          else if cid == fromIntegral MetaSource.abtTmId
            then do
              fTm <- arg1 "meta.ABT.Tm (TypeF)" args
              decodeTypeFFromTerm fTm
            else Left "unknown meta.ABT (TypeF) constructor"

decodeTypeFFromTerm :: Term Symbol () -> Either Text (Type Symbol ())
decodeTypeFFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.typeFRef
    then Left "expected meta.TypeF value"
    else case () of
      _
        | cid == fromIntegral MetaSource.typeFRefId -> do
            refTm <- arg1 "meta.TypeF.Ref" args
            Type.ref () <$> decodeReferenceFromTerm refTm
        | cid == fromIntegral MetaSource.typeFArrowId -> do
            (aTm, bTm) <- arg2 "meta.TypeF.Arrow" args
            Type.arrow () <$> decodeMetaTypeFromTerm aTm <*> decodeMetaTypeFromTerm bTm
        | cid == fromIntegral MetaSource.typeFImplicitArrowId -> do
            (aTm, bTm) <- arg2 "meta.TypeF.ImplicitArrow" args
            do
              a <- decodeMetaTypeFromTerm aTm
              b <- decodeMetaTypeFromTerm bTm
              pure (ABT.tm' () (Type.ImplicitArrow a b))
        | cid == fromIntegral MetaSource.typeFAppId -> do
            (aTm, bTm) <- arg2 "meta.TypeF.App" args
            Type.app () <$> decodeMetaTypeFromTerm aTm <*> decodeMetaTypeFromTerm bTm
        | cid == fromIntegral MetaSource.typeFEffectId -> do
            (aTm, bTm) <- arg2 "meta.TypeF.Effect" args
            do
              a <- decodeMetaTypeFromTerm aTm
              b <- decodeMetaTypeFromTerm bTm
              pure (ABT.tm' () (Type.Effect a b))
        | cid == fromIntegral MetaSource.typeFEffectsId -> do
            xsTm <- arg1 "meta.TypeF.Effects" args
            (ABT.tm' () . Type.Effects) <$> decodeTermListFromTerm decodeMetaTypeFromTerm xsTm
        | cid == fromIntegral MetaSource.typeFForallId -> do
            bodyTm <- arg1 "meta.TypeF.Forall" args
            (ABT.tm' () . Type.Forall) <$> decodeMetaTypeFromTerm bodyTm
        | cid == fromIntegral MetaSource.typeFIntroOuterId -> do
            bodyTm <- arg1 "meta.TypeF.IntroOuter" args
            (ABT.tm' () . Type.IntroOuter) <$> decodeMetaTypeFromTerm bodyTm
        | cid == fromIntegral MetaSource.typeFAnnId -> do
            (aTm, kTm) <- arg2 "meta.TypeF.Ann" args
            do
              a <- decodeMetaTypeFromTerm aTm
              k <- decodeKindFromTerm kTm
              pure (ABT.tm' () (Type.Ann a k))
        | otherwise -> Left "unknown meta.TypeF constructor"
