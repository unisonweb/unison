-- | CLI executor for the literal expansion pass (prototype/tlm):
-- resolves notation heads against the current names snapshot,
-- evaluates handler terms with the sandboxed runtime, and decodes
-- their proto-expansion results.
module Unison.Cli.LiteralExpansion
  ( runLiteralExpansion,
    runLiteralFormat,
    runLiteralPatternFormat,
  )
where

import Control.Concurrent (threadDelay)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import UnliftIO (race)
import Unison.ABT qualified as ABT
import Unison.Cli.Monad (Env (..))
import Unison.Codebase qualified as Codebase
import Unison.Codebase.Execute qualified as Exec
import Unison.Codebase.Runtime qualified as Runtime
import Unison.Builtin.Decls qualified as DD
import Unison.ConstructorReference (GConstructorReference)
import Unison.ConstructorReference qualified as GConstructorReference
import Unison.ConstructorType qualified as CT
import Unison.DataDeclaration qualified as DDecl
import Unison.Hash qualified as Hash
import Unison.Kind qualified as Kind
import Unison.Pattern (Pattern)
import Unison.Pattern qualified as Pat
import Unison.Codebase.Runtime.Profile (ProfileSpec (NoProf))
import Unison.HashQualified qualified as HQ
import Unison.Name qualified as Name
import Unison.NameSegment qualified as NameSegment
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
import Unison.Runtime.IOSource qualified as IOI
import Unison.Runtime.MetaSource qualified as MetaSource
import Unison.Symbol (Symbol)
import Unison.Syntax.LiteralExpansion (ExpansionError, Executor (..), ExpansionResult (..), ExpansionSort (..), desugarUnisonBody, desugarUnisonBodyPattern, expandLiteralsInFile, plainErr)
import Unison.Syntax.LiteralProto (ProtoABT (..), ProtoF (..), ProtoLit (..), ProtoMatchCase (..), ProtoPat (..), ProtoTerm (..), protoPatSplices)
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
import Unison.Util.Relation qualified as Relation
import Unison.Var qualified as Var

runLiteralExpansion ::
  Env ->
  Names ->
  Parser.ParsingEnv IO ->
  Text ->
  UnisonFile Symbol Ann ->
  IO (Either ExpansionError (UnisonFile Symbol Ann))
runLiteralExpansion env names penv source uf = do
  typedHandlerCache <- newIORef Map.empty
  let executor :: Executor Symbol
      executor =
        Executor
          { runExpansion = \ann sort headName body -> case sort of
              ExpressionSort -> runExpansionExpression ann headName body
              PatternSort -> runExpansionPattern ann headName body
          , runTypedExpansion = \ann sort expectedTy body ->
              runTypedExpansionFor env names uf typedHandlerCache ann sort expectedTy body
          , runTermType = lookupNameType env names uf
          , runRefType = \r -> do
              mty <- Codebase.runTransaction env.codebase (Codebase.getTypeOfTerm env.codebase r)
              pure (ABT.amap (const ()) <$> mty)
          , runCtorType = lookupCtorType env
          , runFormat = runFormatForHandler env
          , runParseBody = runParseBodyForHandler env
          }
  expandLiteralsInFile penv executor source uf
  where
    runExpansionExpression ann headName body = do
      isUnison <- routesUnisonTemplate env names uf headName
      if isUnison
        then do
          result <- desugarUnisonBody penv ann ("$" <> headName <> "{{...}}") body
          pure (UnisonTemplate <$> result)
        else pure (Left (explicitHeadError headName))
    runExpansionPattern ann headName body = do
      isUnison <- routesUnisonTemplate env names uf headName
      if isUnison
        then do
          result <- desugarUnisonBodyPattern penv ann ("$" <> headName <> "{{...}}") body
          case result of
            Left err -> pure (Left err)
            Right tm -> do
              evaluated <- case resolveFreeVars (Names.shadowing (UFNames.toNames uf) names) tm of
                Left err -> pure (Left err)
                Right tm' -> evaluatePlainTerm env tm'
              pure $ case evaluated of
                Left err -> Left err
                Right valTerm -> case decodePatternFromTerm valTerm of
                  Left err -> Left err
                  Right protoPat
                    | null (protoPatSplices protoPat) -> Right (ProtoPatternExpansion (Reference.Builtin "unison") protoPat)
                    | otherwise -> Left (plainErr ("$" <> headName <> "{{...}}: $unison pattern template result contains a splice reference"))
        else pure (Left (explicitHeadError headName))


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

explicitHeadError :: Text -> ExpansionError
explicitHeadError headName =
  plainErr ("$" <> headName <> "{{...}}: explicit notation heads are no longer supported; register the handler in the namespace of its result type (for example Text." <> headName <> ") and apply it with a bare {{...}} form")

shadowedNamesOf :: Names -> UnisonFile Symbol Ann -> Names
shadowedNamesOf names uf = Names.shadowing (UFNames.toNames uf) names

typeHeadRef :: Type Symbol () -> Maybe Reference
typeHeadRef ty = case ty of
  Type.Ref' r -> Just r
  Type.Apps' f _ -> typeHeadRef f
  Type.Arrow' i _ -> typeHeadRef i
  _ -> Nothing

lastSegmentText :: Name.Name -> Text
lastSegmentText n = NameSegment.toUnescapedText (Name.lastSegment n)

secondLastSegmentText :: Name.Name -> Maybe Text
secondLastSegmentText n = case toList (Name.reverseSegments n) of
  _seg1 : seg2 : _rest -> Just (NameSegment.toUnescapedText seg2)
  _ -> Nothing

typeLeafName :: Names -> Reference -> Maybe Text
typeLeafName shadowed r = case [lastSegmentText n | (n, r2) <- Relation.toList shadowed.types, r2 == r] of
  (x : _) -> Just x
  [] -> case r of
    Reference.Builtin s -> Just (last (Text.splitOn "." s))
    _ -> Nothing

lookupNameType :: Env -> Names -> UnisonFile Symbol Ann -> Text -> IO (Maybe (Type Symbol ()))
lookupNameType env names uf nameText = case SyntaxName.parseText nameText of
  Nothing -> pure Nothing
  Just parsedName -> do
    let refs = NamesWithHistory.lookupHQTerm NamesWithHistory.IncludeSuffixes (HQ.NameOnly parsedName) (shadowedNamesOf names uf)
    if Set.size refs /= 1
      then pure Nothing
      else case Set.findMin refs of
        Referent.Ref r -> do
          mty <- Codebase.runTransaction env.codebase (Codebase.getTypeOfTerm env.codebase r)
          pure (ABT.amap (const ()) <$> mty)
        Referent.Con cr _ -> lookupCtorType env cr

lookupCtorType :: Env -> GConstructorReference Reference -> IO (Maybe (Type Symbol ()))
lookupCtorType env (GConstructorReference.ConstructorReference r cid) = case r of
  Reference.DerivedId rid -> do
    mdecl <- Codebase.runTransaction env.codebase (Codebase.getTypeDeclaration env.codebase rid)
    pure $ case mdecl of
      Nothing -> Nothing
      Just decl -> ABT.amap (const ()) <$> DDecl.typeOfConstructor (either DDecl.toDataDecl id decl) cid
  _ -> pure Nothing

runTypedExpansionFor :: Env -> Names -> UnisonFile Symbol Ann -> IORef (Map.Map Text (Either ExpansionError (Maybe (Reference, Type Symbol ())))) -> Ann -> ExpansionSort -> Type Symbol Ann -> Text -> IO (Either ExpansionError (Maybe (ExpansionResult Symbol)))
runTypedExpansionFor env names uf cache _ann sort expectedTyAnn body = do
  let expectedTy = ABT.amap (const ()) expectedTyAnn
      key = Text.pack (show expectedTy)
  cached <- readIORef cache
  found <- case Map.lookup key cached of
    Just r -> pure r
    Nothing -> do
      r <- scanTypedHandler env names uf expectedTy
      writeIORef cache (Map.insert key r cached)
      pure r
  case found of
    Left err -> pure (Left err)
    Right Nothing -> pure (Right Nothing)
    Right (Just (handlerRef, declaredTy)) -> case sort of
      ExpressionSort -> do
        result <- evaluateHandler env handlerRef declaredTy body
        pure ((\(proto, ty') -> Just (ProtoExpansion handlerRef proto ty')) <$> result)
      PatternSort -> do
        result <- evaluateLiteralRequest env handlerRef (fromIntegral MetaSource.literalParsePatternId) (Term.text () body)
        pure $ case result >>= decodePatternFromTerm of
          Left err -> Left err
          Right protoPat -> Right (Just (ProtoPatternExpansion handlerRef protoPat))

scanTypedHandler :: Env -> Names -> UnisonFile Symbol Ann -> Type Symbol () -> IO (Either ExpansionError (Maybe (Reference, Type Symbol ())))
scanTypedHandler env names uf expectedTy = case typeHeadRef expectedTy of
  Nothing -> pure (Right Nothing)
  Just href -> case typeLeafName (shadowedNamesOf names uf) href of
    Nothing -> pure (Right Nothing)
    Just leaf
      | leaf == "Doc2" -> pure (Right Nothing)
      | otherwise -> do
          let shadowed = shadowedNamesOf names uf
              candidateNames = [(n, r) | (n, Referent.Ref r) <- Relation.toList shadowed.terms, secondLastSegmentText n == Just leaf]
              byRef = Map.fromListWith (++) [(r, [n]) | (n, r) <- candidateNames]
          checked <- traverse checkCandidate (Map.toList byRef)
          case catMaybes checked of
            [] -> pure (Right Nothing)
            [(ref, declaredTy, _ns)] -> pure (Right (Just (ref, declaredTy)))
            matches ->
              pure (Left (plainErr ("multiple notation handlers registered for " <> leaf <> ": " <> Text.intercalate ", " [renderName n | (_r, _t, ns) <- matches, n <- ns] <> "; a bare {{...}} form is ambiguous")))
          where
            renderName n = Text.intercalate "." (NameSegment.toUnescapedText <$> toList (Name.segments n))
            checkCandidate (ref, ns) = do
              mty <- Codebase.runTransaction env.codebase (Codebase.getTypeOfTerm env.codebase ref)
              pure $ case mty of
                Nothing -> Nothing
                Just ty -> case declaredResultType ty of
                  Right declaredTy | normalizeForCompare declaredTy == normalizeForCompare expectedTy -> Just (ref, declaredTy, ns)
                  _ -> Nothing

-- | Substituting resolved references for the free variables of a
-- @$unison@ pattern-template construction term (stage 3, Q71):
-- the desugared code is evaluated during expansion to a
-- @meta.Pattern@ value, so its free variables (the @meta.Pattern@
-- constructors and closed antiquation code) must be resolved
-- against the client names first. Antiquations referencing
-- client locals cannot be evaluated this way and are rejected.
resolveFreeVars :: Names -> Term Symbol Ann -> Either ExpansionError (Term Symbol Ann)
resolveFreeVars names tm =
  let freeVarsList = Set.toList (ABT.freeVars tm)
      resolve v = case SyntaxName.parseText (Var.name v) of
        Nothing -> Left v
        Just nm ->
          case NamesWithHistory.lookupHQTerm NamesWithHistory.IncludeSuffixes (HQ.NameOnly nm) names of
            refs
              | Set.size refs == 1 -> case Set.findMin refs of
                  Referent.Ref r -> Right (Term.ref (ABT.annotation tm) r)
                  Referent.Con cr _ct -> Right (Term.constructor (ABT.annotation tm) cr)
              | otherwise -> Left v
      resolved = zip freeVarsList (map resolve freeVarsList)
   in case [v | (v, Left _) <- resolved] of
        (v : _) -> Left (plainErr ("$" <> Var.name v <> "{{...}}: unresolved variable `" <> Var.name v <> "` in $unison pattern template (antiquations must be closed provider code)"))
        [] -> Right (ABT.substs [(v, tm') | (v, Right tm') <- resolved] tm)

-- | Compare handler result types modulo effect rows and top-level
-- foralls (declared types carry a generalised effect variable where
-- source annotations write an empty row).
normalizeForCompare :: Type Symbol () -> Type Symbol ()
normalizeForCompare ty = eraseEffects (stripForalls ty)
  where
    stripForalls t = case Type.unForalls t of
      Just (_vs, body) -> stripForalls body
      Nothing -> t
    eraseEffects = ABT.visitPure go
      where
        go t = case Type.stripEffect t of
          ([], _) -> Nothing
          (_, body) -> Just body

declaredResultType :: Type Symbol Ann -> Either ExpansionError (Type Symbol ())
declaredResultType ty = go ty
  where
    notHandler = Left $ plainErr $ "handler does not handle the Literal ability"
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

evaluateHandler :: Env -> Reference -> Type Symbol () -> Text -> IO (Either ExpansionError (ProtoTerm Symbol (), Type Symbol ()))
evaluateHandler env termRef declaredTy body = do
  result <- evaluateLiteralRequest env termRef (fromIntegral MetaSource.literalParseExpressionId) (Term.text () body)
  pure $ case result >>= decodeProtoFromTerm of
    Left err -> Left err
    Right proto -> Right (proto, declaredTy)

-- | Wall-clock budget for one literal-executor evaluation
-- (handler request, formatter request, or @$unison@ construction
-- term), in microseconds. Generous on purpose: providers are
-- ordinary parsers that finish in milliseconds, and the bound
-- exists only so a nonterminating handler fails promptly with
-- an expansion error instead of hanging elaboration (issue #10,
-- Q23/Q66). Enforcement is by racing the evaluation against a
-- timer and cancelling the loser, since the runtime's top-level
-- watch evaluation path does not thread `KnownLimits` fuel
-- through `Runtime.evaluateTerm`.
literalEvalTimeoutMicros :: Int
literalEvalTimeoutMicros = 10000000

-- | Evaluate a term with the sandboxed runtime under
-- 'literalEvalTimeoutMicros', returning the decompiled result
-- term or a failure message. Timeout surfaces as an ordinary
-- failure so expansion reports it at the literal form.
boundedEvaluate :: Env -> Term Symbol () -> IO (Either ExpansionError (Term Symbol ()))
boundedEvaluate env tm = do
  let codeLookup = const () <$> Exec.codebaseToCodeLookup env.codebase
      action = Runtime.evaluateTerm codeLookup PPE.empty NoProf env.sandboxedRuntime tm
      timer = threadDelay literalEvalTimeoutMicros
  raced <- race timer action
  case raced of
    Left () ->
      pure (Left $ plainErr $ "notation evaluation exceeded the time limit; the handler may not terminate")
    Right (Left err) ->
      pure (Left (plainErr (Pretty.toANSI 80 (runIdentity (RuntimeInterface.prettyError (const (pure mempty)) err)))))
    Right (Right (_response, resultTerm)) -> pure (Right resultTerm)

-- | Evaluate `handle handler (request Literal.<ctor> arg)` with
-- the sandboxed runtime, returning the decompiled result term.
evaluateLiteralRequest :: Env -> Reference -> Word64 -> Term Symbol () -> IO (Either ExpansionError (Term Symbol ()))
evaluateLiteralRequest env termRef ctorIx argTerm = do
  let requestTerm =
        Term.app ()
          (Term.request () (GConstructorReference.ConstructorReference MetaSource.literalAbilityRef ctorIx))
          argTerm
      appTerm = Term.handle () (Term.ref () termRef) requestTerm
  boundedEvaluate env appTerm

-- | Evaluate a plain provider/code term with the sandboxed
-- runtime, returning the decompiled result term (used for
-- @$unison@ pattern templates, which compute a @meta.Pattern@
-- value, stage 3 Q71).
evaluatePlainTerm :: Env -> Term Symbol Ann -> IO (Either ExpansionError (Term Symbol ()))
evaluatePlainTerm env tm = boundedEvaluate env (Term.amap (const ()) tm)

-- | Run a handler's @formatExpression@ (constructor 2) on a final
-- expansion, encoding the expansion as a @meta.Term meta.TermF@
-- value term for the request argument (stage 2b, Q62/Q63).
-- Also used at print time to recompute literal bodies (Q61).
-- With a pattern argument, runs @formatPattern@ (constructor 3).
runLiteralFormat :: Env -> Reference -> Term Symbol Ann -> IO (Either ExpansionError (Pretty.Pretty Text))
runLiteralFormat env ref tm = runFormatForHandler env ref (Left tm)

runLiteralPatternFormat :: Env -> Reference -> Pattern Ann -> [Symbol] -> IO (Either ExpansionError (Pretty.Pretty Text))
runLiteralPatternFormat env ref pat names = runFormatForHandler env ref (Right (pat, names))

runFormatForHandler :: Env -> Reference -> Either (Term Symbol Ann) (Pattern Ann, [Symbol]) -> IO (Either ExpansionError (Pretty.Pretty Text))
runFormatForHandler env handlerRef finalExpansion = case finalExpansion of
  Left finalTerm -> case encodeMetaTermValue (Term.amap (const ()) finalTerm) of
    Left err -> pure (Left err)
    Right argTerm -> do
      result <- evaluateLiteralRequest env handlerRef (fromIntegral MetaSource.literalFormatExpressionId) argTerm
      pure (result >>= decodePrettyTextFromTerm)
  Right (finalPat, binderNames) -> case encodeMetaPatternWithNames (map Var.name binderNames) (fmap (const ()) finalPat) of
    Left err -> pure (Left err)
    Right (_names', argTerm) -> do
      result <- evaluateLiteralRequest env handlerRef (fromIntegral MetaSource.literalFormatPatternId) argTerm
      pure (result >>= decodePrettyTextFromTerm)

runParseBodyForHandler :: Env -> Reference -> ExpansionSort -> Text -> IO (Either ExpansionError (Either (ProtoTerm Symbol ()) (ProtoPat Symbol ())))
runParseBodyForHandler env handlerRef sort body = case sort of
  ExpressionSort -> do
    result <- evaluateLiteralRequest env handlerRef (fromIntegral MetaSource.literalParseExpressionId) (Term.text () body)
    pure (Left <$> (result >>= decodeProtoFromTerm))
  PatternSort -> do
    result <- evaluateLiteralRequest env handlerRef (fromIntegral MetaSource.literalParsePatternId) (Term.text () body)
    pure (Right <$> (result >>= decodePatternFromTerm))

-- | Decode a mandatory @Pretty Text@ result (issue #13) from a
-- decompiled @builtin.Pretty@ value term: unwrap the @Pretty@
-- constructor and walk the @Pretty.Annotated () Text@ tree using
-- the pattern synonyms from "Unison.Runtime.IOSource", mirroring
-- @DisplayValues.displayPretty@ but with plain text leaves. An
-- empty result is how a handler declines to format.
decodePrettyTextFromTerm :: Term Symbol () -> Either ExpansionError (Pretty.Pretty Text)
decodePrettyTextFromTerm tm = go (unwrapPretty tm)
  where
    unwrapPretty tm0 = case ctorSpine tm0 of
      (Term.Constructor' (GConstructorReference.ConstructorReference r _), [arg])
        | r == IOI.prettyRef -> arg
      _ -> tm0
    go = \case
      IOI.PrettyEmpty -> Right mempty
      IOI.PrettyLit _ (Term.Text' t) -> Right (Pretty.lit t)
      IOI.PrettyGroup _ p -> Pretty.group <$> go p
      IOI.PrettyWrap _ p -> Pretty.wrap' (pure . Pretty.lit) <$> go p
      IOI.PrettyOrElse _ p1 p2 -> Pretty.orElse <$> go p1 <*> go p2
      IOI.PrettyIndent _ initial afterNl p -> do
        initial' <- go initial
        afterNl' <- go afterNl
        p' <- go p
        pure $ initial' <> Pretty.indentAfterNewline afterNl' p'
      IOI.PrettyAppend _ ps -> mconcat <$> traverse go (toList ps)
      IOI.PrettyTable _ rows -> Pretty.table <$> traverse goRow (toList rows)
      _ -> Left $ plainErr "expected Pretty Text term"
    goRow (Term.List' row) = traverse go (toList row)
    goRow _ = Left $ plainErr "expected Pretty table row term"

-- ---------------------------------------------------------------
-- Encode an internal term as a @meta.Term meta.TermF@ value term
-- (stage 2b): constructor applications of the pinned meta types,
-- mirroring the shapes the decoders below expect, for use as the
-- @formatExpression@ request argument.
-- ---------------------------------------------------------------

metaCtorApp :: Reference -> Word64 -> [Term Symbol ()] -> Term Symbol ()
metaCtorApp ref cid args =
  foldl (Term.app ()) (Term.constructor () (GConstructorReference.ConstructorReference ref cid)) args

metaNameTerm :: Text -> Term Symbol ()
metaNameTerm t = metaCtorApp MetaSource.nameRef MetaSource.nameNameId [Term.text () t]

emptyNameSetTerm :: Term Symbol ()
emptyNameSetTerm =
  metaCtorApp (Reference.Builtin "Set") 0
    [metaCtorApp (Reference.Builtin "Map") 0 []]

bytesTerm :: Bytes.Bytes -> Term Symbol ()
bytesTerm bs =
  Term.app () (Term.ref () (Reference.Builtin "Bytes.fromList"))
    (Term.list () (map (\w -> Term.nat () (fromIntegral w)) (Bytes.toWord8s bs)))

encodeMetaTermValue :: Term Symbol () -> Either ExpansionError (Term Symbol ())
encodeMetaTermValue tm = do
  abt <- encodeMetaAbt tm
  pure (metaCtorApp MetaSource.termRef MetaSource.termTermId [emptyNameSetTerm, abt])

encodeMetaAbt :: Term Symbol () -> Either ExpansionError (Term Symbol ())
encodeMetaAbt tm = case ABT.out tm of
  ABT.Var v -> pure (metaCtorApp MetaSource.abtRef MetaSource.abtVarId [metaNameTerm (Var.name v)])
  ABT.Abs v body -> do
    bodyTm <- encodeMetaTermValue body
    pure (metaCtorApp MetaSource.abtRef MetaSource.abtAbsId [metaNameTerm (Var.name v), bodyTm])
  ABT.Cycle body -> do
    bodyTm <- encodeMetaTermValue body
    pure (metaCtorApp MetaSource.abtRef MetaSource.abtCycleId [bodyTm])
  ABT.Tm f -> do
    fTm <- encodeMetaF f
    pure (metaCtorApp MetaSource.abtRef MetaSource.abtTmId [fTm])

pairTerm :: Term Symbol () -> Term Symbol () -> Term Symbol ()
pairTerm x y = metaCtorApp (Reference.Builtin "Pair") 0 [x, y]

encodeFieldList :: Map.Map Text (Term Symbol ()) -> Either ExpansionError (Term Symbol ())
encodeFieldList fields = do
  pairs <- traverse (\(name, tm) -> pairTerm (Term.text () name) <$> encodeMetaTermValue tm) (Map.toAscList fields)
  pure (Term.list () pairs)

encodeMetaF :: Term.F Symbol () () (Term Symbol ()) -> Either ExpansionError (Term Symbol ())
encodeMetaF f = case f of
  Term.App tf tx -> do
    fTm <- encodeMetaTermValue tf
    xTm <- encodeMetaTermValue tx
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFAppId [fTm, xTm])
  Term.Lam body -> do
    bodyTm <- encodeMetaTermValue body
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFLamId [bodyTm])
  Term.Let _isTop bnd body -> do
    bndTm <- encodeMetaTermValue bnd
    bodyTm <- encodeMetaTermValue body
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFLetId [bndTm, bodyTm])
  Term.LetRec _isTop bindings body -> do
    bindingTms <- traverse encodeMetaTermValue bindings
    bodyTm <- encodeMetaTermValue body
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFLetRecId [Term.list () bindingTms, bodyTm])
  Term.If c t e -> do
    cTm <- encodeMetaTermValue c
    tTm <- encodeMetaTermValue t
    eTm <- encodeMetaTermValue e
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFIfId [cTm, tTm, eTm])
  Term.And a b -> do
    aTm <- encodeMetaTermValue a
    bTm <- encodeMetaTermValue b
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFIfId [aTm, bTm, metaLitTerm (MetaSource.litBooleanId, Term.boolean () False)])
  Term.Or a b -> do
    aTm <- encodeMetaTermValue a
    bTm <- encodeMetaTermValue b
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFIfId [aTm, metaLitTerm (MetaSource.litBooleanId, Term.boolean () True), bTm])
  Term.Match scrut cases -> do
    scrutTm <- encodeMetaTermValue scrut
    caseTms <- traverse encodeMetaMatchCase cases
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFMatchId [scrutTm, Term.list () caseTms])
  Term.Handle h body -> do
    hTm <- encodeMetaTermValue h
    bodyTm <- encodeMetaTermValue body
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFHandleId [hTm, bodyTm])
  Term.Ann tm ty -> do
    tmTm <- encodeMetaTermValue tm
    tyTm <- encodeMetaTypeValue ty
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFAnnId [tmTm, tyTm])
  Term.List xs -> do
    xTms <- traverse encodeMetaTermValue (toList xs)
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFListId [Term.list () xTms])
  Term.Ref r ->
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFRefId [encodeMetaReference r])
  Term.Constructor cr ->
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFConstructorId [encodeMetaCtorRef cr])
  Term.Request cr ->
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFRequestId [encodeMetaCtorRef cr])
  Term.Int n ->
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFLitId [metaLitTerm (MetaSource.litIntId, Term.int () n)])
  Term.Nat n ->
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFLitId [metaLitTerm (MetaSource.litNatId, Term.nat () n)])
  Term.Float n ->
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFLitId [metaLitTerm (MetaSource.litFloatId, Term.float () n)])
  Term.Boolean b ->
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFLitId [metaLitTerm (MetaSource.litBooleanId, Term.boolean () b)])
  Term.Text t ->
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFLitId [metaLitTerm (MetaSource.litTextId, Term.text () t)])
  Term.Char c ->
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFLitId [metaLitTerm (MetaSource.litCharId, Term.char () c)])
  Term.Blank _ ->
    Left $ plainErr $ "cannot encode Blank in a meta term"
  Term.TermLink r ->
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFTermLinkId [encodeMetaReferent r])
  Term.TypeLink r ->
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFTypeLinkId [encodeMetaReference r])
  Term.Record fields -> do
    fieldsTm <- encodeFieldList fields
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFRecordId [fieldsTm])
  Term.RecordSet field target value -> do
    targetTm <- encodeMetaTermValue target
    valueTm <- encodeMetaTermValue value
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFRecordSetId [Term.text () field, targetTm, valueTm])
  Term.RecordSetBlock path fields target -> do
    fieldTms <- traverse (\(name, tm) -> pairTerm (Term.text () name) <$> encodeMetaTermValue tm) fields
    targetTm <- encodeMetaTermValue target
    pure (metaCtorApp MetaSource.termFRef MetaSource.termFRecordSetBlockId [Term.list () (map (Term.text ()) path), Term.list () fieldTms, targetTm])

metaLitTerm :: (Word64, Term Symbol ()) -> Term Symbol ()
metaLitTerm (cid, payload) = metaCtorApp MetaSource.literalRef cid [payload]

encodeMetaMatchCase :: Term.MatchCase () (Term Symbol ()) -> Either ExpansionError (Term Symbol ())
encodeMetaMatchCase mc = do
  patTm <- encodeMetaPattern mc.matchPattern
  guardTm <- encodeMetaOptional encodeMetaTermValue mc.matchGuard
  bodyTm <- encodeMetaTermValue mc.matchBody
  pure (metaCtorApp MetaSource.matchCaseRef MetaSource.matchCaseCtorId [patTm, guardTm, bodyTm])

encodeMetaOptional :: (a -> Either ExpansionError (Term Symbol ())) -> Maybe a -> Either ExpansionError (Term Symbol ())
encodeMetaOptional _ Nothing = pure (metaCtorApp DD.optionalRef DD.noneId [])
encodeMetaOptional f (Just x) = do
  xTm <- f x
  pure (metaCtorApp DD.optionalRef DD.someId [xTm])

encodeMetaPattern :: Pattern () -> Either ExpansionError (Term Symbol ())
encodeMetaPattern pat = snd <$> encodeMetaPatternWithNames (cycle [""]) pat

-- | Encode an internal pattern as a @meta.Pattern@ value term,
-- consuming binder names (for variable and as-patterns, in
-- preorder) from the supplied list.
encodeMetaPatternWithNames :: [Text] -> Pattern () -> Either ExpansionError ([Text], Term Symbol ())
encodeMetaPatternWithNames names pat = case pat of
  Pat.Unbound _ -> pure (names, metaCtorApp MetaSource.patternRef MetaSource.patternPUnboundId [])
  Pat.Var _ -> case names of
    (n : ns) -> pure (ns, metaCtorApp MetaSource.patternRef MetaSource.patternPVarId [Term.text () n])
    [] -> pure ([], metaCtorApp MetaSource.patternRef MetaSource.patternPVarId [Term.text () ""])
  Pat.Boolean _ b -> pure (names, metaCtorApp MetaSource.patternRef MetaSource.patternPBooleanId [Term.boolean () b])
  Pat.Int _ n -> pure (names, metaCtorApp MetaSource.patternRef MetaSource.patternPIntId [Term.int () n])
  Pat.Nat _ n -> pure (names, metaCtorApp MetaSource.patternRef MetaSource.patternPNatId [Term.nat () n])
  Pat.Float _ n -> pure (names, metaCtorApp MetaSource.patternRef MetaSource.patternPFloatId [Term.float () n])
  Pat.Text _ t -> pure (names, metaCtorApp MetaSource.patternRef MetaSource.patternPTextId [Term.text () t])
  Pat.Char _ c -> pure (names, metaCtorApp MetaSource.patternRef MetaSource.patternPCharId [Term.char () c])
  Pat.Bytes _ bs -> pure (names, metaCtorApp MetaSource.patternRef MetaSource.patternPBytesId [bytesTerm bs])
  Pat.Constructor _ (GConstructorReference.ConstructorReference ref ix) pats -> do
    (names', patTms) <- encodeMany names pats
    pure (names', metaCtorApp MetaSource.patternRef MetaSource.patternPConstructorId [encodeMetaReference ref, Term.nat () (fromIntegral ix), Term.list () patTms])
  Pat.As _ p -> case names of
    (n : ns) -> do
      (ns', pTm) <- encodeMetaPatternWithNames ns p
      pure (ns', metaCtorApp MetaSource.patternRef MetaSource.patternPAsId [Term.text () n, pTm])
    [] -> do
      (ns', pTm) <- encodeMetaPatternWithNames [] p
      pure (ns', metaCtorApp MetaSource.patternRef MetaSource.patternPAsId [Term.text () "", pTm])
  Pat.EffectPure _ p -> do
    (names', pTm) <- encodeMetaPatternWithNames names p
    pure (names', metaCtorApp MetaSource.patternRef MetaSource.patternPEffectPureId [pTm])
  Pat.EffectBind _ (GConstructorReference.ConstructorReference ref ix) pats cont -> do
    (names1, patTms) <- encodeMany names pats
    (names2, contTm) <- encodeMetaPatternWithNames names1 cont
    pure (names2, metaCtorApp MetaSource.patternRef MetaSource.patternPEffectBindId [encodeMetaReference ref, Term.nat () (fromIntegral ix), Term.list () patTms, contTm])
  Pat.SequenceLiteral _ pats -> do
    (names', patTms) <- encodeMany names pats
    pure (names', metaCtorApp MetaSource.patternRef MetaSource.patternPSequenceLiteralId [Term.list () patTms])
  Pat.SequenceOp _ l op r -> do
    (names1, lTm) <- encodeMetaPatternWithNames names l
    (names2, rTm) <- encodeMetaPatternWithNames names1 r
    pure (names2, metaCtorApp MetaSource.patternRef MetaSource.patternPSequenceOpId [lTm, encodeMetaSeqOp op, rTm])
  Pat.RecordLiteral _ fields -> do
    (names', fieldTms) <- encodeMany names (Map.elems fields)
    let fieldPairs = zipWith (\name patTm -> Term.apps' (Term.constructor () (GConstructorReference.ConstructorReference (Reference.Builtin "Pair") 0)) [Term.text () name, patTm]) (Map.keys fields) fieldTms
    pure (names', metaCtorApp MetaSource.patternRef MetaSource.patternPRecordId [Term.list () fieldPairs])
  Pat.Marked _ _ inner -> encodeMetaPatternWithNames names inner
  Pat.LiteralForm _ _ _ -> Left $ plainErr $ "cannot encode literal form patterns in a meta term"
  where
    encodeMany :: [Text] -> [Pattern ()] -> Either ExpansionError ([Text], [Term Symbol ()])
    encodeMany ns [] = pure (ns, [])
    encodeMany ns (q : qs) = do
      (ns1, tm) <- encodeMetaPatternWithNames ns q
      (ns2, tms) <- encodeMany ns1 qs
      pure (ns2, tm : tms)

encodeMetaSeqOp :: Pat.SeqOp -> Term Symbol ()
encodeMetaSeqOp Pat.Cons = metaCtorApp MetaSource.seqOpRef MetaSource.seqOpPConsId []
encodeMetaSeqOp Pat.Snoc = metaCtorApp MetaSource.seqOpRef MetaSource.seqOpPSnocId []
encodeMetaSeqOp Pat.Concat = metaCtorApp MetaSource.seqOpRef MetaSource.seqOpPConcatId []

encodeMetaReference :: Reference -> Term Symbol ()
encodeMetaReference (Reference.Builtin name) =
  metaCtorApp MetaSource.referenceRef MetaSource.referenceBuiltinId [Term.text () name]
encodeMetaReference (Reference.DerivedId (Reference.Id h ix)) =
  metaCtorApp MetaSource.referenceRef MetaSource.referenceDerivedId [encodeMetaHash h, Term.nat () (fromIntegral ix)]

encodeMetaHash :: Hash.Hash -> Term Symbol ()
encodeMetaHash h =
  metaCtorApp MetaSource.hashRef MetaSource.hashHashId [bytesTerm (Bytes.fromByteString (Hash.toByteString h))]

encodeMetaCtorRef :: GConstructorReference Reference -> Term Symbol ()
encodeMetaCtorRef (GConstructorReference.ConstructorReference ref ix) =
  metaCtorApp MetaSource.constructorReferenceRef MetaSource.constructorReferenceCtorId [encodeMetaReference ref, Term.nat () (fromIntegral ix)]

encodeMetaReferent :: Referent -> Term Symbol ()
encodeMetaReferent (Referent.Ref r) =
  metaCtorApp MetaSource.referentRef MetaSource.referentRefRefId [encodeMetaReference r]
encodeMetaReferent (Referent.Con cr _ct) =
  metaCtorApp MetaSource.referentRef MetaSource.referentRefConId [encodeMetaCtorRef cr]

encodeMetaTypeValue :: Type Symbol () -> Either ExpansionError (Term Symbol ())
encodeMetaTypeValue ty = do
  abt <- encodeMetaTypeAbt ty
  pure (metaCtorApp MetaSource.termRef MetaSource.termTermId [emptyNameSetTerm, abt])

encodeMetaTypeAbt :: Type Symbol () -> Either ExpansionError (Term Symbol ())
encodeMetaTypeAbt ty = case ABT.out ty of
  ABT.Var v -> pure (metaCtorApp MetaSource.abtRef MetaSource.abtVarId [metaNameTerm (Var.name v)])
  ABT.Abs v body -> do
    bodyTm <- encodeMetaTypeValue body
    pure (metaCtorApp MetaSource.abtRef MetaSource.abtAbsId [metaNameTerm (Var.name v), bodyTm])
  ABT.Cycle body -> do
    bodyTm <- encodeMetaTypeValue body
    pure (metaCtorApp MetaSource.abtRef MetaSource.abtCycleId [bodyTm])
  ABT.Tm tf -> do
    fTm <- encodeMetaTypeF tf
    pure (metaCtorApp MetaSource.abtRef MetaSource.abtTmId [fTm])

encodeMetaTypeF :: Type.F (Type Symbol ()) -> Either ExpansionError (Term Symbol ())
encodeMetaTypeF tf = case tf of
  Type.App f x -> do
    fTm <- encodeMetaTypeValue f
    xTm <- encodeMetaTypeValue x
    pure (metaCtorApp MetaSource.typeFRef MetaSource.typeFAppId [fTm, xTm])
  Type.Arrow a b -> do
    aTm <- encodeMetaTypeValue a
    bTm <- encodeMetaTypeValue b
    pure (metaCtorApp MetaSource.typeFRef MetaSource.typeFArrowId [aTm, bTm])
  Type.ImplicitArrow a b -> do
    aTm <- encodeMetaTypeValue a
    bTm <- encodeMetaTypeValue b
    pure (metaCtorApp MetaSource.typeFRef MetaSource.typeFImplicitArrowId [aTm, bTm])
  Type.Effect a b -> do
    aTm <- encodeMetaTypeValue a
    bTm <- encodeMetaTypeValue b
    pure (metaCtorApp MetaSource.typeFRef MetaSource.typeFEffectId [aTm, bTm])
  Type.Record row fields -> do
    rowTm <- case row of
      Type.HasExtraFields t -> encodeMetaOptional encodeMetaTypeValue (Just t)
      Type.NoExtraFields -> encodeMetaOptional encodeMetaTypeValue Nothing
    fieldTms <- traverse (\(name, tm) -> pairTerm (Term.text () name) <$> encodeMetaTypeValue tm) (Map.toAscList fields)
    pure (metaCtorApp MetaSource.typeFRef MetaSource.typeFRecordId [rowTm, Term.list () fieldTms])
  Type.Effects es -> do
    eTms <- traverse encodeMetaTypeValue (toList es)
    pure (metaCtorApp MetaSource.typeFRef MetaSource.typeFEffectsId [Term.list () eTms])
  Type.Forall body -> do
    bodyTm <- encodeMetaTypeValue body
    pure (metaCtorApp MetaSource.typeFRef MetaSource.typeFForallId [bodyTm])
  Type.IntroOuter body -> do
    bodyTm <- encodeMetaTypeValue body
    pure (metaCtorApp MetaSource.typeFRef MetaSource.typeFIntroOuterId [bodyTm])
  Type.Ref r ->
    pure (metaCtorApp MetaSource.typeFRef MetaSource.typeFRefId [encodeMetaReference r])
  Type.Ann ty kind -> do
    tyTm <- encodeMetaTypeValue ty
    pure (metaCtorApp MetaSource.typeFRef MetaSource.typeFAnnId [tyTm, encodeMetaKind kind])

encodeMetaKind :: Kind.Kind -> Term Symbol ()
encodeMetaKind Kind.Star = metaCtorApp MetaSource.kindRef MetaSource.kindKStarId []
encodeMetaKind (Kind.Arrow a b) = metaCtorApp MetaSource.kindRef MetaSource.kindKArrowId [encodeMetaKind a, encodeMetaKind b]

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

ctorIdOf :: Term Symbol () -> Either ExpansionError (Reference, Word64, [Term Symbol ()])
ctorIdOf tm = case ctorSpine tm of
  (Term.Constructor' (GConstructorReference.ConstructorReference r cid), args) ->
    Right (r, fromIntegral cid, args)
  _ -> Left $ plainErr $ "expected constructor application"

expectArgs :: String -> Int -> [Term Symbol ()] -> Either ExpansionError [Term Symbol ()]
expectArgs _name n args
  | length args == n = Right args
  | otherwise = Left (plainErr ("wrong number of constructor arguments: " <> Text.pack (show (length args))))

arg1 :: String -> [Term Symbol ()] -> Either ExpansionError (Term Symbol ())
arg1 name args = case expectArgs name 1 args of
  Right [x] -> Right x
  Left err -> Left err
  _ -> Left $ plainErr $ "arg1: unexpected"

arg2 :: String -> [Term Symbol ()] -> Either ExpansionError (Term Symbol (), Term Symbol ())
arg2 name args = case expectArgs name 2 args of
  Right [x, y] -> Right (x, y)
  Left err -> Left err
  _ -> Left $ plainErr $ "arg2: unexpected"

arg3 :: String -> [Term Symbol ()] -> Either ExpansionError (Term Symbol (), Term Symbol (), Term Symbol ())
arg3 name args = case expectArgs name 3 args of
  Right [x, y, z] -> Right (x, y, z)
  Left err -> Left err
  _ -> Left $ plainErr $ "arg3: unexpected"

arg4 :: String -> [Term Symbol ()] -> Either ExpansionError (Term Symbol (), Term Symbol (), Term Symbol (), Term Symbol ())
arg4 name args = case expectArgs name 4 args of
  Right [w, x, y, z] -> Right (w, x, y, z)
  Left err -> Left err
  _ -> Left $ plainErr $ "arg4: unexpected"

decodeProtoFromTerm :: Term Symbol () -> Either ExpansionError (ProtoTerm Symbol ())
decodeProtoFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == MetaSource.termRef && cid == fromIntegral MetaSource.termTermId
    then do
      (_frees, abt) <- arg2 "meta.Term" args
      ProtoTerm <$> decodeProtoAbtFromTerm abt
    else Left $ plainErr $ "expected meta.Term value"

decodeProtoAbtFromTerm :: Term Symbol () -> Either ExpansionError (ProtoABT Symbol ())
decodeProtoAbtFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.abtRef
    then Left $ plainErr $ "expected meta.ABT value"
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
              else Left $ plainErr $ "unknown meta.ABT constructor"

decodeProtoTermFFromTerm :: Term Symbol () -> Either ExpansionError (ProtoF Symbol ())
decodeProtoTermFFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.termFRef
    then Left $ plainErr $ "expected meta.TermF value"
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
          | otherwise -> Left $ plainErr $ "unknown meta.TermF constructor"

asNatTerm :: Term Symbol () -> Either ExpansionError Word64
asNatTerm (Term.Nat' n) = Right n
asNatTerm _ = Left $ plainErr $ "expected Nat term"

asTextTerm :: Term Symbol () -> Either ExpansionError Text
asTextTerm (Term.Text' t) = Right t
asTextTerm _ = Left $ plainErr $ "expected Text term"

asBytesTerm :: Term Symbol () -> Either ExpansionError Bytes.Bytes
asBytesTerm tm = case tm of
  Term.App' (Term.Ref' r) listTm
    | r == Reference.Builtin "Bytes.fromList" -> do
        ns <- decodeTermListFromTerm asNatTerm listTm
        pure (Bytes.fromWord8s (map fromIntegral ns))
  _ -> Left $ plainErr $ "expected Bytes term"

decodeTermListFromTerm :: (Term Symbol () -> Either ExpansionError a) -> Term Symbol () -> Either ExpansionError [a]
decodeTermListFromTerm f (Term.List' xs) = traverse f (toList xs)
decodeTermListFromTerm _ _ = Left $ plainErr $ "expected list term"

decodeNameFromTerm :: Term Symbol () -> Either ExpansionError Text
decodeNameFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == MetaSource.nameRef && cid == fromIntegral MetaSource.nameNameId
    then do
      textTm <- arg1 "meta.Name" args
      asTextTerm textTm
    else Left $ plainErr $ "expected meta.Name value"

decodeHashFromTerm :: Term Symbol () -> Either ExpansionError Hash.Hash
decodeHashFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == MetaSource.hashRef && cid == fromIntegral MetaSource.hashHashId
    then do
      bytesTm <- arg1 "meta.Hash" args
      bs <- asBytesTerm bytesTm
      pure (Hash.fromByteString (Bytes.toByteString bs))
    else Left $ plainErr $ "expected meta.Hash value"

decodeReferenceFromTerm :: Term Symbol () -> Either ExpansionError Reference
decodeReferenceFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.referenceRef
    then Left $ plainErr $ "expected meta.Reference value"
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
        else Left $ plainErr $ "unknown meta.Reference constructor"

decodeConstructorReferenceFromTerm :: Term Symbol () -> Either ExpansionError (GConstructorReference Reference)
decodeConstructorReferenceFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == MetaSource.constructorReferenceRef && cid == fromIntegral MetaSource.constructorReferenceCtorId
    then do
      (refTm, natTm) <- arg2 "meta.ConstructorReference" args
      ref <- decodeReferenceFromTerm refTm
      n <- asNatTerm natTm
      pure (GConstructorReference.ConstructorReference ref (fromIntegral n))
    else Left $ plainErr $ "expected meta.ConstructorReference value"

decodeReferentFromTerm :: Term Symbol () -> Either ExpansionError Referent
decodeReferentFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.referentRef
    then Left $ plainErr $ "expected meta.Referent value"
    else if cid == fromIntegral MetaSource.referentRefRefId
      then do
        refTm <- arg1 "meta.Referent.RefRef" args
        Referent.Ref <$> decodeReferenceFromTerm refTm
      else if cid == fromIntegral MetaSource.referentRefConId
        then do
          crTm <- arg1 "meta.Referent.RefCon" args
          Referent.Con <$> decodeConstructorReferenceFromTerm crTm <*> pure CT.Data
        else Left $ plainErr $ "unknown meta.Referent constructor"

singleArgTerm :: (Term Symbol () -> Either ExpansionError a) -> [Term Symbol ()] -> Either ExpansionError a
singleArgTerm f args = do
  payloadTm <- arg1 "single-arg constructor" args
  f payloadTm

decodeProtoLitFromTerm :: Term Symbol () -> Either ExpansionError ProtoLit
decodeProtoLitFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.literalRef
    then Left $ plainErr $ "expected meta.Literal value"
    else case () of
      _
        | cid == fromIntegral MetaSource.litNatId -> PNat <$> singleArgTerm asNatTerm args
        | cid == fromIntegral MetaSource.litIntId -> PInt <$> singleArgTerm asIntTerm args
        | cid == fromIntegral MetaSource.litFloatId -> PFloat <$> singleArgTerm asFloatTerm args
        | cid == fromIntegral MetaSource.litBooleanId -> PBoolean <$> singleArgTerm asBoolTerm args
        | cid == fromIntegral MetaSource.litTextId -> PText <$> singleArgTerm asTextTerm args
        | cid == fromIntegral MetaSource.litCharId -> PChar <$> singleArgTerm asCharTerm args
        | cid == fromIntegral MetaSource.litBytesId -> PBytes <$> singleArgTerm asBytesTerm args
        | otherwise -> Left $ plainErr $ "unknown meta.Literal constructor"
  where
    asIntTerm (Term.Int' n) = Right n
    asIntTerm _ = Left $ plainErr $ "expected Int term"
    asFloatTerm (Term.Float' f) = Right f
    asFloatTerm _ = Left $ plainErr $ "expected Float term"
    asBoolTerm (Term.Boolean' b) = Right b
    asBoolTerm _ = Left $ plainErr $ "expected Boolean term"
    asCharTerm (Term.Char' c) = Right c
    asCharTerm _ = Left $ plainErr $ "expected Char term"

decodeSegmentFromTerm :: Term Symbol () -> Either ExpansionError (Int, Int)
decodeSegmentFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == MetaSource.segmentRef && cid == fromIntegral MetaSource.segmentCtorId
    then do
      (startTm, endTm) <- arg2 "literal.Segment" args
      start <- asNatTerm startTm
      end <- asNatTerm endTm
      pure (fromIntegral start, fromIntegral end)
    else Left $ plainErr $ "expected literal.Segment value"

decodeOptionalFromTerm :: (Term Symbol () -> Either ExpansionError a) -> Term Symbol () -> Either ExpansionError (Maybe a)
decodeOptionalFromTerm f tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == DD.optionalRef && cid == fromIntegral DD.noneId
    then pure Nothing
    else if r == DD.optionalRef && cid == fromIntegral DD.someId
      then do
        xTm <- arg1 "Optional.Some" args
        Just <$> f xTm
      else Left $ plainErr $ "expected Optional value"

decodeProtoMatchCaseFromTerm :: Term Symbol () -> Either ExpansionError (ProtoMatchCase Symbol ())
decodeProtoMatchCaseFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == MetaSource.matchCaseRef && cid == fromIntegral MetaSource.matchCaseCtorId
    then do
      (patTm, guardTm, bodyTm) <- arg3 "meta.MatchCase" args
      ProtoMatchCase
        <$> decodePatternFromTerm patTm
        <*> decodeOptionalFromTerm decodeProtoFromTerm guardTm
        <*> decodeProtoFromTerm bodyTm
    else Left $ plainErr $ "expected meta.MatchCase value"

decodePatternFromTerm :: Term Symbol () -> Either ExpansionError (ProtoPat Symbol ())
decodePatternFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.patternRef
    then Left $ plainErr $ "expected meta.Pattern value"
    else case () of
      _
        | cid == fromIntegral MetaSource.patternPUnboundId -> pure PPUnbound
        | cid == fromIntegral MetaSource.patternPVarId -> PPVar <$> singleArgTerm asTextTerm args
        | cid == fromIntegral MetaSource.patternPBooleanId -> PPBoolean <$> singleArgTerm asBool args
        | cid == fromIntegral MetaSource.patternPIntId -> PPInt <$> singleArgTerm asInt args
        | cid == fromIntegral MetaSource.patternPNatId -> PPNat <$> singleArgTerm asNatTerm args
        | cid == fromIntegral MetaSource.patternPFloatId -> PPFloat <$> singleArgTerm asFloat args
        | cid == fromIntegral MetaSource.patternPTextId -> PPText <$> singleArgTerm asTextTerm args
        | cid == fromIntegral MetaSource.patternPCharId -> PPChar <$> singleArgTerm asChar args
        | cid == fromIntegral MetaSource.patternPBytesId -> PPBytes <$> singleArgTerm asBytesTerm args
        | cid == fromIntegral MetaSource.patternPConstructorId -> do
            (refTm, natTm, patsTm) <- arg3 "meta.Pattern.PConstructor" args
            ref <- decodeReferenceFromTerm refTm
            n <- asNatTerm natTm
            pats <- decodeTermListFromTerm decodePatternFromTerm patsTm
            pure (PPConstructor (GConstructorReference.ConstructorReference ref (fromIntegral n)) pats)
        | cid == fromIntegral MetaSource.patternPAsId -> do
            (nameTm, pTm) <- arg2 "meta.Pattern.PAs" args
            PPAs <$> asTextTerm nameTm <*> decodePatternFromTerm pTm
        | cid == fromIntegral MetaSource.patternPEffectPureId -> do
            pTm <- arg1 "meta.Pattern.PEffectPure" args
            PPEffectPure <$> decodePatternFromTerm pTm
        | cid == fromIntegral MetaSource.patternPEffectBindId -> do
            (refTm, natTm, patsTm, contTm) <- arg4 "meta.Pattern.PEffectBind" args
            ref <- decodeReferenceFromTerm refTm
            n <- asNatTerm natTm
            pats <- decodeTermListFromTerm decodePatternFromTerm patsTm
            cont <- decodePatternFromTerm contTm
            pure (PPEffectBind (GConstructorReference.ConstructorReference ref (fromIntegral n)) pats cont)
        | cid == fromIntegral MetaSource.patternPRecordId -> do
            fieldsTm <- arg1 "meta.Pattern.PRecord" args
            PPRecord <$> decodeTermListFromTerm decodeField fieldsTm
        | cid == fromIntegral MetaSource.patternPSequenceLiteralId -> do
            patsTm <- arg1 "meta.Pattern.PSequenceLiteral" args
            PPSequenceLiteral <$> decodeTermListFromTerm decodePatternFromTerm patsTm
        | cid == fromIntegral MetaSource.patternPSequenceOpId -> do
            (lTm, opTm, rTm) <- arg3 "meta.Pattern.PSequenceOp" args
            PPSequenceOp <$> decodePatternFromTerm lTm <*> decodeSeqOpFromTerm opTm <*> decodePatternFromTerm rTm
        | cid == fromIntegral MetaSource.patternPSplicedId -> do
            (segTm, tyTm) <- arg2 "meta.Pattern.PSpliced" args
            PPSpliced <$> decodeSegmentFromTerm segTm <*> decodeMetaTypeFromTerm tyTm
        | otherwise -> Left $ plainErr $ "unknown meta.Pattern constructor"
  where
    decodeField tm = do
      let (_pairId, pairArgs) = ctorSpine tm
      (nameTm, patTm) <- arg2 "meta.Pattern.PRecord field" pairArgs
      (,) <$> asTextTerm nameTm <*> decodePatternFromTerm patTm
    asBool (Term.Boolean' b) = Right b
    asBool _ = Left $ plainErr $ "expected Boolean term"
    asInt (Term.Int' n) = Right n
    asInt _ = Left $ plainErr $ "expected Int term"
    asFloat (Term.Float' f) = Right f
    asFloat _ = Left $ plainErr $ "expected Float term"
    asChar (Term.Char' c) = Right c
    asChar _ = Left $ plainErr $ "expected Char term"

decodeSeqOpFromTerm :: Term Symbol () -> Either ExpansionError Pat.SeqOp
decodeSeqOpFromTerm tm = do
  (r, cid, _args) <- ctorIdOf tm
  if r /= MetaSource.seqOpRef
    then Left $ plainErr $ "expected meta.SeqOp value"
    else if cid == fromIntegral MetaSource.seqOpPConsId then Right Pat.Cons
    else if cid == fromIntegral MetaSource.seqOpPSnocId then Right Pat.Snoc
    else if cid == fromIntegral MetaSource.seqOpPConcatId then Right Pat.Concat
    else Left $ plainErr $ "unknown meta.SeqOp constructor"

decodeKindFromTerm :: Term Symbol () -> Either ExpansionError Kind.Kind
decodeKindFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.kindRef
    then Left $ plainErr $ "expected meta.Kind value"
    else if cid == fromIntegral MetaSource.kindKStarId then Right Kind.Star
    else if cid == fromIntegral MetaSource.kindKArrowId
      then do
        (aTm, bTm) <- arg2 "meta.Kind.KArrow" args
        Kind.Arrow <$> decodeKindFromTerm aTm <*> decodeKindFromTerm bTm
      else Left $ plainErr $ "unknown meta.Kind constructor"

decodeMetaTypeFromTerm :: Term Symbol () -> Either ExpansionError (Type Symbol ())
decodeMetaTypeFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r == MetaSource.termRef && cid == fromIntegral MetaSource.termTermId
    then do
      (_frees, abt) <- arg2 "meta.Term (TypeF)" args
      decodeTypeAbtFromTerm abt
    else Left $ plainErr $ "expected meta.Term TypeF value"

decodeTypeAbtFromTerm :: Term Symbol () -> Either ExpansionError (Type Symbol ())
decodeTypeAbtFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.abtRef
    then Left $ plainErr $ "expected meta.ABT (TypeF) value"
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
            else Left $ plainErr $ "unknown meta.ABT (TypeF) constructor"

decodeTypeFFromTerm :: Term Symbol () -> Either ExpansionError (Type Symbol ())
decodeTypeFFromTerm tm = do
  (r, cid, args) <- ctorIdOf tm
  if r /= MetaSource.typeFRef
    then Left $ plainErr $ "expected meta.TypeF value"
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
        | cid == fromIntegral MetaSource.typeFRecordId -> do
            (rowTm, fieldsTm) <- arg2 "meta.TypeF.Record" args
            row <- decodeOptionalFromTerm decodeMetaTypeFromTerm rowTm
            fields <- decodeTermListFromTerm decodeTypeField fieldsTm
            pure (Type.record () (maybe Type.NoExtraFields Type.HasExtraFields row) (Map.fromList fields))
        | cid == fromIntegral MetaSource.typeFAnnId -> do
            (aTm, kTm) <- arg2 "meta.TypeF.Ann" args
            do
              a <- decodeMetaTypeFromTerm aTm
              k <- decodeKindFromTerm kTm
              pure (ABT.tm' () (Type.Ann a k))
        | otherwise -> Left $ plainErr $ "unknown meta.TypeF constructor"
  where
    decodeTypeField tm = do
      let (_pairId, pairArgs) = ctorSpine tm
      (nameTm, tyTm) <- arg2 "meta.TypeF.Record field" pairArgs
      (,) <$> asTextTerm nameTm <*> decodeMetaTypeFromTerm tyTm
