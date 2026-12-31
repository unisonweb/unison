{-# LANGUAGE ScopedTypeVariables #-}

-- | Literal expansion pass (prototype/tlm).
--
-- Consumes the parser's generalized-literal sentinel applications
-- (@literal.form head body@, see "Unison.Syntax.TermParser") in a
-- parsed 'UnisonFile', invoking a notation handler for each form
-- through the supplied executor, validating the resulting
-- proto-expansion, substituting spliced terms parsed from the
-- literal body, and replacing each form by its final expansion
-- annotated with the handler's declared result type (and each
-- spliced term annotated with its expected segment type, so the
-- ordinary typechecker enforces segment typing).
--
-- Expansion is outside-in: an outer form is expanded before the
-- forms in its spliced terms, which are themselves expanded
-- recursively, and the whole converted expansion is re-scanned so
-- provider-constructed sentinels also expand, to a fixpoint.
module Unison.Syntax.LiteralExpansion
  ( ExpansionError,
    plainErr,
    errAt,
    stampAnn,
    prefixErr,
    segmentErr,
    Executor (..),
    ExpansionResult (..),
    ExpansionSort (..),
    desugarUnisonBody,
    desugarUnisonBodyPattern,
    expandLiteralsInFile,
    expandLiteralsInTerm,
  )
where

import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as Text
import Unison.ABT qualified as ABT
import Unison.Builtin.Decls (pattern TupleTerm')
import Unison.Name qualified as Name
import Unison.Names (Names (..))
import Unison.NameSegment qualified as NameSegment
import Unison.ConstructorReference (GConstructorReference)
import Unison.Lexer.Pos (Pos (..))
import Unison.Parser.Ann (Ann (..))
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.Pattern (Pattern)
import Unison.Pattern qualified as Pattern
import Unison.Reference (Reference)
import Unison.Reference qualified as Reference
import Unison.Syntax.Lexer.Token (Token (..))
import Unison.Syntax.LiteralProto (ProtoABT (..), ProtoF (..), ProtoLit (..), ProtoMatchCase (..), ProtoPat (..), ProtoTerm (..), protoFreeVars, protoPatSplices, protoSplices, protoTermPatSplices)
import Unison.Syntax.Parser qualified as Parser
import Unison.Syntax.TermParser (AntiqPayload (..), desugarUnisonPatternTemplate, desugarUnisonTemplate, literalFormVarName)
import Unison.Term (MatchCase (..), Term)
import Unison.Term qualified as Term
import Unison.Type (Type)
import Unison.Type qualified as Type
import Unison.UnisonFile (UnisonFile (..))
import Unison.UnisonFile qualified as UF
import Unison.Util.Bytes qualified as Bytes
import Unison.Util.Pretty qualified as Pretty
import Unison.Referent qualified as Referent
import Unison.Var (Var)
import Unison.Util.Relation qualified as Relation
import Unison.Var qualified as Var

-- | Internal error type for the expansion pass: a message token
-- carrying a source span (start and end 'Pos'). Errors without a
-- precise location use the zero span and are stamped with the
-- enclosing form's annotation at the boundary that knows it
-- ('stampAnn'), or with a segment span computed from body offsets
-- ('segmentErr', issue #12).
type ExpansionError = Token Text

plainErr :: Text -> ExpansionError
plainErr msg = Token msg (Pos 0 0) (Pos 0 0)

annPositions :: Ann -> (Pos, Pos)
annPositions (Ann s e) = (s, e)
annPositions _ = (Pos 0 0, Pos 0 0)

errAt :: Ann -> Text -> ExpansionError
errAt ann msg = let (s, e) = annPositions ann in Token msg s e

stampAnn :: Ann -> ExpansionError -> ExpansionError
stampAnn ann tok@(Token _ s _)
  | s == Pos 0 0 = let (s', e') = annPositions ann in case tok of Token msg _ _ -> Token msg s' e'
  | otherwise = tok

prefixErr :: Text -> ExpansionError -> ExpansionError
prefixErr prefix (Token msg s e) = Token (prefix <> msg) s e

-- | An error located at a segment of a literal body: segment
-- offsets are code-point offsets into the body (Q46), converted to
-- a 'Pos' span from the form's starting position (the body begins
-- after "$" + head name + "{{" on the form's first line; head
-- names contain no newlines).
segmentErr :: Ann -> Text -> Text -> (Int, Int) -> Text -> ExpansionError
segmentErr ann headName bodyText (segStart, segEnd) msg =
  Token msg (posAt segStart) (posAt segEnd)
  where
    (formStart, _) = annPositions ann
    origin = Pos (line formStart) (column formStart + (if Text.null headName then 0 else 1 + Text.length headName) + 2)
    posAt offset = Text.foldl' step origin (Text.take offset bodyText)
    step (Pos l c) ch
      | ch == '\n' = Pos (l + 1) 1
      | otherwise = Pos l (c + 1)

-- | Which sort an invocation occupies: expression position
-- (whole terms) or pattern position (match case patterns).
data ExpansionSort = ExpressionSort | PatternSort
  deriving (Eq, Show)

-- | The result of expanding one literal form through the executor:
-- either an ordinary proto-expansion (with the handler's declared
-- result type), a proto-pattern expansion (stage 3), or a complete
-- replacement term produced directly by the executor (the @$unison@
-- desugaring route, Q48, expression position only).
data ExpansionResult v
  = ProtoExpansion Reference (ProtoTerm v ()) (Type v ())
  | ProtoPatternExpansion Reference (ProtoPat v ())
  | UnisonTemplate (Term v Ann)

-- | Operations the expansion pass needs from the hosting
-- environment: run a notation handler for one literal form;
-- run a handler's @formatExpression@/@formatPattern@ on a final
-- expansion (stage 2b/3 round-trip check, Q63); and re-run a
-- handler's @parseExpression@/@parsePattern@ on formatted body
-- text.
data Executor v = Executor
  { runExpansion :: Ann -> ExpansionSort -> Text -> Text -> IO (Either ExpansionError (ExpansionResult v))
  , runTypedExpansion :: Ann -> ExpansionSort -> Type v Ann -> Text -> IO (Either ExpansionError (Maybe (ExpansionResult v)))
  , runTermType :: Text -> IO (Maybe (Type v ()))
  , runRefType :: Reference -> IO (Maybe (Type v ()))
  , runCtorType :: GConstructorReference Reference -> IO (Maybe (Type v ()))
  , runFormat :: Reference -> Either (Term v Ann) (Pattern Ann, [v]) -> IO (Either ExpansionError (Pretty.Pretty Text))
  , runParseBody :: Reference -> ExpansionSort -> Text -> IO (Either ExpansionError (Either (ProtoTerm v ()) (ProtoPat v ())))
  }

expandLiteralsInFile ::
  (Var v) =>
  Parser.ParsingEnv IO ->
  Executor v ->
  Text ->
  UnisonFile v Ann ->
  IO (Either ExpansionError (UnisonFile v Ann))
expandLiteralsInFile penv executor source uf = case uf of
  UnisonFileId fn ds es terms watches -> do
    termsResult <- goTerms (Map.toList terms) Map.empty
    case termsResult of
      Left err -> pure (Left err)
      Right terms' -> do
        watchesResult <- goWatches (Map.toList watches) Map.empty
        pure $ case watchesResult of
          Left err -> Left err
          Right watches' -> Right (UnisonFileId fn ds es terms' watches')
  where
    -- Signatures of annotated definitions in this file, keyed by the
    -- name as written, for expected-type propagation (issue #1).
    fileSigEnv =
      Map.fromList
        [ (Var.name name, ty)
        | (name, (_, tm)) <- Map.toList (UF.terms uf),
          Term.Ann' _ ty <- [tm]
        ]
    goTerms [] acc = pure (Right acc)
    goTerms ((name, (a, tm)) : rest) acc = do
      result <- expandLiteralsInTerm penv executor source Nothing fileSigEnv tm
      case result of
        Left err -> pure (Left err)
        Right tm' -> goTerms rest (Map.insert name (a, tm') acc)
    goWatches [] acc = pure (Right acc)
    goWatches ((kind, ws) : rest) acc = do
      wsResult <- goWatchList ws []
      case wsResult of
        Left err -> pure (Left err)
        Right ws' -> goWatches rest (Map.insert kind ws' acc)
    goWatchList [] acc = pure (Right (reverse acc))
    goWatchList ((v, a, tm) : rest) acc = do
      result <- expandLiteralsInTerm penv executor source Nothing fileSigEnv tm
      case result of
        Left err -> pure (Left err)
        Right tm' -> goWatchList rest ((v, a, tm') : acc)

-- | Expand all literal forms in a term, to a fixpoint. The source
-- text is the text the term's annotations refer to (the file text
-- for file terms, the segment text for spliced terms), used to
-- recover verbatim bodies of bare documentation forms (issue #1).
-- @rootExpected@ is the expected type of the whole term when known
-- (a spliced segment's expected type); @typeEnv@ maps variable
-- names as written to their annotated types for propagation.
expandLiteralsInTerm ::
  forall v. (Var v) =>
  Parser.ParsingEnv IO ->
  Executor v ->
  Text ->
  Maybe (Type v Ann) ->
  Map.Map Text (Type v Ann) ->
  Term v Ann ->
  IO (Either ExpansionError (Term v Ann))
expandLiteralsInTerm penv executor source rootExpected typeEnv tm = do
  typedResult <- walkTyped typeEnv rootExpected tm
  case typedResult of
    Left err -> pure (Left err)
    Right tm1 -> scanFixpoint (100 :: Int) tm1
  where
    scanFixpoint remaining term = do
      expandedRef <- newIORef False
      result <- mapTermM (step expandedRef) expandPatternForms term
      case result of
        Left err -> pure (Left err)
        Right term' -> do
          expanded <- readIORef expandedRef
          if not expanded
            then pure (Right term')
            else if remaining <= 0
              then pure (Left (plainErr "literal expansion did not reach a fixpoint"))
              else scanFixpoint (remaining - 1) term'
    step expandedRef tm = case sentinelParts tm of
      Just (headName, body) -> do
        writeIORef expandedRef True
        expandForm (ABT.annotation tm) headName body
      Nothing -> pure (Right tm)
    expandForm ann headName body = do
      execResult <- runExpansion executor ann ExpressionSort headName body
      case execResult of
        Left err -> pure (Left (stampAnn ann (prefixErr (formDescription headName <> ": ") err)))
        Right (ProtoExpansion handlerRef proto declaredTy) ->
          validateAndExpand ann headName body handlerRef proto declaredTy
        Right (ProtoPatternExpansion _ _) ->
          pure (Left (plainErr (formDescription headName <> ": pattern expansion returned for an expression form")))
        Right (UnisonTemplate template) ->
          pure (Right (markTerm ann (Reference.Builtin "unison") template))
    validateAndExpand :: Ann -> Text -> Text -> Reference -> ProtoTerm v () -> Type v () -> IO (Either ExpansionError (Term v Ann))
    validateAndExpand ann headName body handlerRef proto declaredTy = do
      case validateSegments ann headName body (protoSplices proto ++ protoTermPatSplices proto) of
        Left err -> pure (Left err)
        Right () -> case validateClosed headName proto of
          Left err -> pure (Left err)
          Right () -> case validateHiddenBindings headName (protoPatsInTerm proto) of
            Left err -> pure (Left err)
            Right () -> do
              spliceResult <- parseSplices ann headName body (protoSplices proto)
              case spliceResult of
                Left err -> pure (Left err)
                Right replacements -> do
                  patSpliceResult <- parsePatternSplices ann headName body (protoTermPatSplices proto)
                  case patSpliceResult of
                    Left err -> pure (Left err)
                    Right (patRepls, _names) -> do
                      let finalExpansion = ABT.substs replacements (convertProto ann patRepls proto)
                      marked <- roundtripMarker ann headName handlerRef finalExpansion
                      pure (Right (Term.ann ann marked (typeWithAnn declaredTy ann)))
    -- Stage 2b (Q60/Q63): run the handler's formatter on the final
    -- expansion and re-parse its output; only a body that
    -- round-trips to the same final expansion (modulo annotations)
    -- earns a provenance marker. Any failure leaves the plain
    -- expansion, so the definition still elaborates. The mandatory
    -- @Pretty Text@ result is rendered at width zero here, which
    -- deterministically selects the first alternative of every
    -- @Pretty.orElse@ and never breaks a @Pretty.wrap@, and an
    -- empty result is the handler declining to format (issue #13).
    roundtripMarker :: Ann -> Text -> Reference -> Term v Ann -> IO (Term v Ann)
    roundtripMarker ann headName handlerRef finalExpansion = do
      formatResult <- runFormat executor handlerRef (Left finalExpansion)
      case formatResult of
        Right bodyPretty
          | not (Pretty.isEmpty bodyPretty), let bodyText = Pretty.render (Pretty.Width 0) bodyPretty -> do
          protoResult <- runParseBody executor handlerRef ExpressionSort bodyText
          case protoResult of
            Right (Left proto2) -> case validateSegments ann headName bodyText (protoSplices proto2 ++ protoTermPatSplices proto2) of
              Right () -> case validateClosed headName proto2 of
                Right () -> case validateHiddenBindings headName (protoPatsInTerm proto2) of
                  Right () -> do
                    spliceResult <- parseSplices ann headName bodyText (protoSplices proto2)
                    case spliceResult of
                      Left _err -> pure finalExpansion
                      Right replacements2 -> do
                        patSpliceResult <- parsePatternSplices ann headName bodyText (protoTermPatSplices proto2)
                        case patSpliceResult of
                          Left _err -> pure finalExpansion
                          Right (patRepls2, _names2) -> do
                            let final2 = ABT.substs replacements2 (convertProto ann patRepls2 proto2)
                            pure $
                              if Term.amap (const ()) final2 == Term.amap (const ()) finalExpansion
                                then markTerm ann handlerRef finalExpansion
                                else finalExpansion
                  Left _err -> pure finalExpansion
                Left _err -> pure finalExpansion
              Left _err -> pure finalExpansion
            _ -> pure finalExpansion
        _ -> pure finalExpansion
    -- Type-directed selection (issue #1): a propagation walk that
    -- recovers expected types at annotated and otherwise-known
    -- positions and expands bare documentation forms against a
    -- registered handler for that type. Positions whose expected
    -- type cannot be recovered fall back to the existing expansion
    -- scan below, leaving bare forms as Doc literals. The ordinary
    -- typechecker rechecks every expansion afterwards, so an
    -- incomplete propagation only loses coverage.
    expandTypedExprForm :: Ann -> Type v Ann -> Text -> IO (Either ExpansionError (Maybe (Term v Ann)))
    expandTypedExprForm ann ty body = do
      execResult <- runTypedExpansion executor ann ExpressionSort ty body
      case execResult of
        Left err -> pure (Left (stampAnn ann (prefixErr "{{...}}: " err)))
        Right Nothing -> pure (Right Nothing)
        Right (Just (ProtoExpansion handlerRef proto declaredTy)) ->
          (<&> Just) <$> validateAndExpand ann "" body handlerRef proto declaredTy
        Right (Just _) -> pure (Left (plainErr "{{...}}: pattern expansion returned for an expression form"))
    expandTypedPatternForm :: Ann -> Type v Ann -> Text -> IO (Either ExpansionError (Maybe (Pattern Ann, [v])))
    expandTypedPatternForm ann ty body = do
      execResult <- runTypedExpansion executor ann PatternSort ty body
      case execResult of
        Left err -> pure (Left (stampAnn ann (prefixErr "{{...}}: " err)))
        Right Nothing -> pure (Right Nothing)
        Right (Just (ProtoPatternExpansion handlerRef protoPat)) ->
          (<&> Just) <$> validateAndExpandPattern ann "" body handlerRef protoPat
        Right (Just _) -> pure (Left (plainErr "{{...}}: expression expansion returned for a pattern form"))
    eitherBind :: IO (Either ExpansionError a) -> (a -> IO (Either ExpansionError b)) -> IO (Either ExpansionError b)
    eitherBind m f = do
      r <- m
      case r of
        Left err -> pure (Left err)
        Right a -> f a
    unabs1 :: Term v Ann -> (v, Bool, Term v Ann)
    unabs1 tm = case ABT.out tm of
      ABT.Abs v body -> (v, True, body)
      _ -> (Var.named "_", False, tm)
    reabs1 :: Ann -> (v, Bool, Term v Ann) -> Term v Ann
    reabs1 ann (v, wasAbs, body)
      | wasAbs = ABT.abs' ann v body
      | otherwise = body
    absChain :: [v] -> Term v Ann -> Term v Ann
    absChain names t = foldr (\v acc -> ABT.abs' (ABT.annotation acc) v acc) t names
    walkTyped :: Map.Map Text (Type v Ann) -> Maybe (Type v Ann) -> Term v Ann -> IO (Either ExpansionError (Term v Ann))
    walkTyped env expected tm
      | isDocLiteralTerm penv tm,
        Just ty <- selectionType expected,
        Just body <- sliceDocBody source (ABT.annotation tm) = do
          typedResult <- expandTypedExprForm (ABT.annotation tm) ty body
          case typedResult of
            Left err -> pure (Left err)
            Right (Just tm') -> pure (Right tm')
            Right Nothing -> pure (Right tm)
      | otherwise = descendTyped env expected tm
    descendTyped :: Map.Map Text (Type v Ann) -> Maybe (Type v Ann) -> Term v Ann -> IO (Either ExpansionError (Term v Ann))
    descendTyped env expected tm = case ABT.out tm of
      ABT.Var _ -> pure (Right tm)
      ABT.Abs v body -> eitherBind (walkTyped (Map.delete (Var.name v) env) Nothing body) (\body' -> pure (Right (ABT.abs' (ABT.annotation tm) v body')))
      ABT.Cycle body -> eitherBind (walkTyped env expected body) (\body' -> pure (Right (ABT.cycle' (ABT.annotation tm) body')))
      ABT.Tm f -> eitherBind (descendTypedF env expected f) (\f' -> pure (Right (ABT.tm' (ABT.annotation tm) f')))
    descendTypedF :: Map.Map Text (Type v Ann) -> Maybe (Type v Ann) -> Term.F v Ann Ann (Term v Ann) -> IO (Either ExpansionError (Term.F v Ann Ann (Term v Ann)))
    descendTypedF env expected = \case
      Term.Int n -> pure (Right (Term.Int n))
      Term.Nat n -> pure (Right (Term.Nat n))
      Term.Float f -> pure (Right (Term.Float f))
      Term.Boolean b -> pure (Right (Term.Boolean b))
      Term.Text t -> pure (Right (Term.Text t))
      Term.Char c -> pure (Right (Term.Char c))
      Term.Blank b -> pure (Right (Term.Blank b))
      Term.Ref r -> pure (Right (Term.Ref r))
      Term.Constructor cr -> pure (Right (Term.Constructor cr))
      Term.Request cr -> pure (Right (Term.Request cr))
      Term.Handle h body -> do
        hr <- walkTyped env Nothing h
        case hr of
          Left err -> pure (Left err)
          Right h' -> eitherBind (walkTyped env expected body) (\body' -> pure (Right (Term.Handle h' body')))
      Term.App f x -> do
        mfty <- synthType env f
        eitherBind (walkTyped env Nothing f) (\f' -> eitherBind (walkTyped env (mfty >>= arrowDomain) x) (\x' -> pure (Right (Term.App f' x'))))
      Term.Ann body ty -> eitherBind (walkTyped env (Just ty) body) $ \body' ->
        case body' of
          Term.Ann' _ _ -> case ABT.out body' of
            ABT.Tm f' -> pure (Right f')
            _ -> pure (Right (Term.Ann body' ty))
          _ -> pure (Right (Term.Ann body' ty))
      Term.List xs -> do
        let elemTy = expected >>= listElemType
        rs <- traverse (walkTyped env elemTy) (toList xs)
        pure $ case traverse id rs of
          Left err -> Left err
          Right xs' -> Right (Term.List (Seq.fromList xs'))
      Term.If c t e -> do
        cr <- walkTyped env Nothing c
        case cr of
          Left err -> pure (Left err)
          Right c' -> eitherBind (walkTyped env expected t) (\t' -> eitherBind (walkTyped env expected e) (\e' -> pure (Right (Term.If c' t' e'))))
      Term.And a b -> rebuildTypedF env Term.And a b
      Term.Or a b -> rebuildTypedF env Term.Or a b
      Term.Lam bodyAbs -> do
        let (v, wasAbs, body) = unabs1 bodyAbs
            binderTy = expected >>= arrowDomain
            outTy = expected >>= arrowCodomain
            env' = case binderTy of
              Just ty -> Map.insert (Var.name v) ty env
              Nothing -> Map.delete (Var.name v) env
        eitherBind (walkTyped env' outTy body) (\body' -> pure (Right (Term.Lam (reabs1 (ABT.annotation bodyAbs) (v, wasAbs, body')))))
      Term.Let isTop bnd body -> do
        let (v, wasB, val) = unabs1 bnd
            (v2, wasBody, body0) = unabs1 body
        mty <- synthType env val
        eitherBind (walkTyped env mty val) $ \val' ->
          let env' = case mty of
                Just ty -> Map.insert (Var.name v) ty env
                Nothing -> Map.delete (Var.name v) env
           in eitherBind (walkTyped env' expected body0) $ \body' ->
                pure (Right (Term.Let isTop (reabs1 (ABT.annotation bnd) (v, wasB, val')) (reabs1 (ABT.annotation body) (v2, wasBody, body'))))
      Term.LetRec isTop bs body -> do
        let parts = unabs1 <$> bs
        tys <- traverse (\(_v, _w, val) -> synthType env val) parts
        let env' = foldl' (\e ((v, _w, _val), mty) -> case mty of Just ty -> Map.insert (Var.name v) ty e; Nothing -> e) env (zip parts tys)
        valsR <- traverse (\((_v, _w, val), mty) -> walkTyped env' mty val) (zip parts tys)
        case traverse id valsR of
          Left err -> pure (Left err)
          Right vals' -> eitherBind (walkTyped env' expected body) $ \body' ->
            pure (Right (Term.LetRec isTop (zipWith (\(v, w, orig) val' -> reabs1 (ABT.annotation orig) (v, w, val')) parts vals') body'))
      Term.Match scrut cases -> descendTypedMatch env expected scrut cases
      Term.Record fields -> do
        rs <- traverse (\(k, tm) -> (k,) <$> walkTyped env Nothing tm) (Map.toList fields)
        pure $ case traverse (\(k, r) -> (k,) <$> r) rs of
          Left err -> Left err
          Right fields' -> Right (Term.Record (Map.fromList fields'))
      Term.RecordSet fname target value -> rebuildTypedF env (Term.RecordSet fname) target value
      Term.RecordSetBlock path fields target -> do
        frs <- traverse (\(k, tm) -> (k,) <$> walkTyped env Nothing tm) fields
        case traverse (\(k, r) -> (k,) <$> r) frs of
          Left err -> pure (Left err)
          Right fields' -> eitherBind (walkTyped env Nothing target) (\target' -> pure (Right (Term.RecordSetBlock path fields' target')))
      Term.TermLink r -> pure (Right (Term.TermLink r))
      Term.TypeLink r -> pure (Right (Term.TypeLink r))
    rebuildTypedF :: Map.Map Text (Type v Ann) -> (Term v Ann -> Term v Ann -> Term.F v Ann Ann (Term v Ann)) -> Term v Ann -> Term v Ann -> IO (Either ExpansionError (Term.F v Ann Ann (Term v Ann)))
    rebuildTypedF env ctor a b =
      eitherBind (walkTyped env Nothing a) (\a' -> eitherBind (walkTyped env Nothing b) (\b' -> pure (Right (ctor a' b'))))
    descendTypedMatch :: Map.Map Text (Type v Ann) -> Maybe (Type v Ann) -> Term v Ann -> [MatchCase Ann (Term v Ann)] -> IO (Either ExpansionError (Term.F v Ann Ann (Term v Ann)))
    descendTypedMatch env expected scrut cases = do
      scrutTy <- synthType env scrut
      eitherBind (walkTyped env Nothing scrut) $ \scrut' -> do
        casesR <- traverse (descendTypedCase env expected scrutTy) cases
        pure $ case traverse id casesR of
          Left err -> Left err
          Right cases' -> Right (Term.Match scrut' cases')
    descendTypedCase :: Map.Map Text (Type v Ann) -> Maybe (Type v Ann) -> Maybe (Type v Ann) -> MatchCase Ann (Term v Ann) -> IO (Either ExpansionError (MatchCase Ann (Term v Ann)))
    descendTypedCase env expected scrutTy (MatchCase pat guard body) = do
      let (binders, body0) = ABT.unabsA body
          origNames = snd <$> binders
          guard0 = fmap (snd . ABT.unabsA) guard
      typedPatR <- case pat of
        Pattern.LiteralForm loc headText _
          | Text.null headText,
            Just sty <- scrutTy,
            Just bodyText <- sliceDocBody source loc ->
              expandTypedPatternForm loc (stripSelectionType sty) bodyText
        _ -> pure (Right Nothing)
      case typedPatR of
        Left err -> pure (Left err)
        Right typedPat -> do
          let (pat', binderNames) = case typedPat of
                Just (p', ns) -> (p', ns)
                Nothing -> (pat, origNames)
              varBinderTy = case pat' of
                Pattern.Var _ -> scrutTy
                _ -> Nothing
              envBody0 = foldl' (flip Map.delete) env (Var.name <$> binderNames)
              envBody = case (pat', varBinderTy, binderNames) of
                (Pattern.Var _, Just ty, bn : _) -> Map.insert (Var.name bn) ty envBody0
                _ -> envBody0
          guardResult <- traverse (walkTyped envBody Nothing) guard0
          case guardResult of
            Just (Left err) -> pure (Left err)
            gr -> eitherBind (walkTyped envBody expected body0) $ \body' ->
              let guard' = case gr of
                    Just (Right g) -> Just (absChain binderNames g)
                    _ -> Nothing
               in pure (Right (MatchCase pat' guard' (absChain binderNames body')))
    synthType :: Map.Map Text (Type v Ann) -> Term v Ann -> IO (Maybe (Type v Ann))
    synthType env tm = case tm of
      Term.Ann' _ ty -> pure (Just ty)
      Term.Var' v -> case Map.lookup (Var.name v) env of
        Just ty -> pure (Just ty)
        Nothing -> do
          mty <- runTermType executor (Var.name v)
          pure ((\t -> typeWithAnn t (ABT.annotation tm)) <$> mty)
      Term.Ref' r -> do
        mty <- runRefType executor r
        pure ((\t -> typeWithAnn t (ABT.annotation tm)) <$> mty)
      Term.Constructor' cr -> do
        mty <- runCtorType executor cr
        pure ((\t -> typeWithAnn t (ABT.annotation tm)) <$> mty)
      Term.App' f _x -> do
        mfty <- synthType env f
        pure (mfty >>= arrowCodomain)
      _ -> pure Nothing
    parseSplices ::
      Ann -> Text -> Text -> [((Int, Int), Type v ())] -> IO (Either ExpansionError [(v, Term v Ann)])
    parseSplices ann headName body splices = go [] (List.nub splices)
      where
        go :: [(v, Term v Ann)] -> [((Int, Int), Type v ())] -> IO (Either ExpansionError [(v, Term v Ann)])
        go acc [] = pure (Right (reverse acc))
        go acc (((start, end), expectedTy) : rest) = do
          let segmentText = Text.take (end - start) (Text.drop start body)
          parseResult <- Parsers.parseTerm (Text.unpack segmentText) penv
          case parseResult of
            Left perr ->
              pure . Left $
                segmentErr ann headName body (start, end) $
                  formDescription headName
                    <> ": could not parse spliced segment ["
                    <> tshow start <> ", " <> tshow end <> ") `"
                    <> segmentText <> "`: " <> tshow perr
            Right parsed -> do
              expandedResult <- expandLiteralsInTerm penv executor segmentText (Just (typeWithAnn expectedTy ann)) typeEnv parsed
              case expandedResult of
                Left err -> pure (Left err)
                Right expanded ->
                  go ((placeholderVar start end, Term.ann ann expanded (typeWithAnn expectedTy ann)) : acc) rest
    expandLiteralFormPattern :: Ann -> Text -> Text -> IO (Either ExpansionError (Pattern Ann, [v]))
    expandLiteralFormPattern ann headName body
      | Text.null headName =
          pure (Left (stampAnn ann (plainErr "{{...}}: bare pattern literal has no registered notation for the scrutinee type (or the scrutinee type could not be determined)")))
      | otherwise = do
      execResult <- runExpansion executor ann PatternSort headName body
      case execResult of
        Left err -> pure (Left (stampAnn ann (prefixErr (formDescription headName <> ": ") err)))
        Right (ProtoPatternExpansion handlerRef protoPat) ->
          validateAndExpandPattern ann headName body handlerRef protoPat
        Right _ ->
          pure (Left (plainErr (formDescription headName <> ": expression expansion returned for a pattern form")))
    validateAndExpandPattern :: Ann -> Text -> Text -> Reference -> ProtoPat v () -> IO (Either ExpansionError (Pattern Ann, [v]))
    validateAndExpandPattern ann headName body handlerRef protoPat = do
      case validateSegments ann headName body (protoPatSplices protoPat) of
        Left err -> pure (Left err)
        Right () -> case if handlerRef == Reference.Builtin "unison" then Right () else validateHiddenBindings headName [protoPat] of
          Left err -> pure (Left err)
          Right () -> do
            spliceResult <- parsePatternSplices ann headName body (protoPatSplices protoPat)
            case spliceResult of
              Left err -> pure (Left err)
              Right (patRepls, namesMap) -> do
                let finalPat = convertProtoPat ann patRepls protoPat
                    binderNames = collectPatBinderNames protoPat namesMap
                case dupBinderName binderNames of
                  Just dupName -> pure (Left (plainErr (formDescription headName <> ": duplicate binder `" <> Var.name dupName <> "` in spliced patterns")))
                  Nothing -> do
                    marked <- roundtripMarkerPattern ann headName handlerRef finalPat binderNames
                    pure (Right (marked, binderNames))
    roundtripMarkerPattern :: Ann -> Text -> Reference -> Pattern Ann -> [v] -> IO (Pattern Ann)
    roundtripMarkerPattern ann headName handlerRef finalPat binderNames
      | handlerRef == Reference.Builtin "unison" = pure (Pattern.Marked ann handlerRef finalPat)
      | otherwise = do
      formatResult <- runFormat executor handlerRef (Right (finalPat, binderNames))
      case formatResult of
        Right bodyPretty
          | not (Pretty.isEmpty bodyPretty), let bodyText = Pretty.render (Pretty.Width 0) bodyPretty -> do
          protoResult <- runParseBody executor handlerRef PatternSort bodyText
          case protoResult of
            Right (Right proto2) -> case validateSegments ann headName bodyText (protoPatSplices proto2) of
              Right () -> case validateHiddenBindings headName [proto2] of
                Right () -> do
                  spliceResult <- parsePatternSplices ann headName bodyText (protoPatSplices proto2)
                  case spliceResult of
                    Left _err -> pure finalPat
                    Right (patRepls2, _names2) ->
                      pure $ if convertProtoPat ann patRepls2 proto2 == finalPat then Pattern.Marked ann handlerRef finalPat else finalPat
                Left _err -> pure finalPat
              Left _err -> pure finalPat
            _ -> pure finalPat
        _ -> pure finalPat
    parsePatternSplices ::
      Ann -> Text -> Text -> [((Int, Int), Type v ())] -> IO (Either ExpansionError (Map.Map (Int, Int) (Pattern Ann), Map.Map (Int, Int) [v]))
    parsePatternSplices ann headName body splices = go Map.empty Map.empty (List.nub splices)
      where
        go :: Map.Map (Int, Int) (Pattern Ann) -> Map.Map (Int, Int) [v] -> [((Int, Int), Type v ())] -> IO (Either ExpansionError (Map.Map (Int, Int) (Pattern Ann), Map.Map (Int, Int) [v]))
        go repls names [] = pure (Right (repls, names))
        go repls names (((start, end), expectedTy) : rest) = do
          let segmentText = Text.take (end - start) (Text.drop start body)
          parsedResult <- parseSegmentPattern headName segmentText
          case parsedResult of
            Left err -> pure (Left (segmentErr ann headName body (start, end) (payload err)))
            Right (parsedPat, parsedNames) -> do
              typedPatR <- case parsedPat of
                Pattern.LiteralForm loc headText _
                  | Text.null headText,
                    Just innerBody <- bareBodyFromSegment segmentText ->
                      expandTypedPatternForm loc (typeWithAnn expectedTy loc) innerBody
                _ -> pure (Right Nothing)
              case typedPatR of
                Left err -> pure (Left err)
                Right (Just (finalPat, binderNames)) ->
                  go (Map.insert (start, end) finalPat repls) (Map.insert (start, end) binderNames names) rest
                Right Nothing -> do
                  expandedResult <- expandPatternForms parsedNames parsedPat
                  case expandedResult of
                    Left err -> pure (Left err)
                    Right (_remaining, finalPat, allNames) ->
                      go (Map.insert (start, end) finalPat repls) (Map.insert (start, end) allNames names) rest
    parseSegmentPattern :: Text -> Text -> IO (Either ExpansionError (Pattern Ann, [v]))
    parseSegmentPattern headName segmentText = do
      let wrapped = "match () with " <> Text.unpack (Text.replace "\n" " " segmentText) <> " -> ()"
      parseResult <- (Parsers.parseTerm wrapped penv :: IO (Either (Parser.Err v) (Term v Ann)))
      case parseResult of
        Left perr ->
          pure . Left . plainErr $
            formDescription headName
              <> ": could not parse spliced pattern segment `"
              <> segmentText <> "`: " <> tshow perr
        Right tm -> case tm of
          Term.Match' _ [MatchCase pat _ (ABT.AbsN' vs _)] -> pure (Right (pat, vs))
          _ -> pure . Left . plainErr $ formDescription headName <> ": internal error parsing spliced pattern segment `" <> segmentText <> "`"
    expandPatternForms :: [v] -> Pattern Ann -> IO (Either ExpansionError ([v], Pattern Ann, [v]))
    expandPatternForms queue0 pat0 = go queue0 pat0
      where
        go :: [v] -> Pattern Ann -> IO (Either ExpansionError ([v], Pattern Ann, [v]))
        go queue pat = case pat of
          Pattern.Var _ -> case queue of
            (n : qs) -> pure (Right (qs, pat, [n]))
            [] -> pure (Right ([], pat, []))
          Pattern.As loc sub -> case queue of
            (n : qs) -> do
              r <- go qs sub
              pure $ case r of
                Left err -> Left err
                Right (qs', sub', names) -> Right (qs', Pattern.As loc sub', n : names)
            [] -> do
              r <- go [] sub
              pure $ case r of
                Left err -> Left err
                Right (qs', sub', names) -> Right (qs', Pattern.As loc sub', names)
          Pattern.LiteralForm loc h b -> do
            r <- expandLiteralFormPattern loc h b
            pure $ case r of
              Left err -> Left err
              Right (finalPat, names) -> Right (queue, finalPat, names)
          Pattern.Marked loc r inner -> do
            res <- go queue inner
            pure $ case res of
              Left err -> Left err
              Right (qs, inner', names) -> Right (qs, Pattern.Marked loc r inner', names)
          Pattern.Constructor loc cr pats -> do
            r <- goMany queue pats
            pure $ case r of
              Left err -> Left err
              Right (qs, pats', names) -> Right (qs, Pattern.Constructor loc cr pats', names)
          Pattern.RecordLiteral loc fields -> do
            r <- goMany queue (Map.elems fields)
            pure $ case r of
              Left err -> Left err
              Right (qs, pats', names) -> Right (qs, Pattern.RecordLiteral loc (Map.fromList (zip (Map.keys fields) pats')), names)
          Pattern.EffectPure loc sub -> do
            r <- go queue sub
            pure $ case r of
              Left err -> Left err
              Right (qs, sub', names) -> Right (qs, Pattern.EffectPure loc sub', names)
          Pattern.EffectBind loc cr pats cont -> do
            r1 <- goMany queue pats
            case r1 of
              Left err -> pure (Left err)
              Right (qs1, pats', names1) -> do
                r2 <- go qs1 cont
                pure $ case r2 of
                  Left err -> Left err
                  Right (qs2, cont', names2) -> Right (qs2, Pattern.EffectBind loc cr pats' cont', names1 ++ names2)
          Pattern.SequenceLiteral loc pats -> do
            r <- goMany queue pats
            pure $ case r of
              Left err -> Left err
              Right (qs, pats', names) -> Right (qs, Pattern.SequenceLiteral loc pats', names)
          Pattern.SequenceOp loc l op r -> do
            r1 <- go queue l
            case r1 of
              Left err -> pure (Left err)
              Right (qs1, l', names1) -> do
                r2 <- go qs1 r
                pure $ case r2 of
                  Left err -> Left err
                  Right (qs2, r', names2) -> Right (qs2, Pattern.SequenceOp loc l' op r', names1 ++ names2)
          _ -> pure (Right (queue, pat, []))
        goMany :: [v] -> [Pattern Ann] -> IO (Either ExpansionError ([v], [Pattern Ann], [v]))
        goMany queue [] = pure (Right (queue, [], []))
        goMany queue (p : ps) = do
          r1 <- go queue p
          case r1 of
            Left err -> pure (Left err)
            Right (qs1, p', names1) -> do
              r2 <- goMany qs1 ps
              pure $ case r2 of
                Left err -> Left err
                Right (qs2, ps', names2) -> Right (qs2, p' : ps', names1 ++ names2)

-- | Wrap an expansion in the stage 2b provenance marker:
-- @literal.mark expansion handlerRef@, an identity application
-- (see the @literal.mark@ builtin) carrying the provider
-- handler's reference so provenance travels in the stored term.
markTerm :: (Ord v) => Ann -> Reference -> Term v Ann -> Term v Ann
markTerm ann handlerRef expansion =
  Term.app ann (Term.app ann (Term.ref ann (Reference.Builtin "literal.mark")) expansion) (Term.ref ann handlerRef)

formDescription :: Text -> Text
formDescription headName
  | Text.null headName = "{{...}}"
  | otherwise = "$" <> headName <> "{{...}}"


-- | Desugar a @$unison{{...}}@ form body (prototype/tlm stage 2):
-- split the body into template text and @{{...}}@ antiquotations,
-- parse both with the client parsing environment, and rewrite the
-- template into a @meta.Term meta.TermF@ construction expression
-- with the antiquoted provider terms substituted in. The returned
-- term is ordinary provider code computing the proto-expansion.
desugarUnisonBody ::
  forall v. (Var v) =>
  Parser.ParsingEnv IO ->
  Ann ->
  Text ->
  Text ->
  IO (Either ExpansionError (Term v Ann))
desugarUnisonBody penv ann headDesc body = case splitAntiquotations body of
  Left err -> pure (Left (prefixErr (headDesc <> ": ") err))
  Right (templateText, antiqSources) -> do
    parsedAntiqs <- traverse parseAntiq antiqSources
    case [err | (_, Left err) <- parsedAntiqs] of
      (err : _) -> pure (Left err)
      [] -> do
        let antiqs = [(Text.pack ph, payload) | (ph, Right payload) <- parsedAntiqs]
        templateResult <- Parsers.parseTerm (Text.unpack templateText) penv {Parser.insideQuote = True}
        case templateResult of
          Left perr ->
            pure . Left . errAt ann $ headDesc <> ": could not parse $unison template: " <> tshow perr
          Right template ->
            case desugarUnisonTemplate penv.names ann antiqs template of
            Left err -> pure (Left (plainErr (headDesc <> ": " <> Text.pack err)))
            Right construction -> pure (Right construction)
  where
    parseAntiq (placeholder, sourceText, kind) = do
      let (parseText, describe)
            | kind == AntiqKindSpliced = ("(" <> Text.unpack sourceText <> ")", "$spliced{{...}}")
            | kind == AntiqKindString = (Text.unpack sourceText, "$s{{...}}")
            | kind == AntiqKindList = (Text.unpack sourceText, "$list{{...}}")
            | otherwise = (Text.unpack sourceText, "{{...}}")
      parsed <- Parsers.parseTerm parseText penv
      pure (placeholder, case parsed of
        Left perr -> Left . errAt ann $ headDesc <> ": could not parse antiquotation " <> describe <> " (source: " <> sourceText <> "): " <> tshow perr
        Right tm -> case kind of
          AntiqKindString -> Right (AntiqString tm)
          AntiqKindList -> Right (AntiqList tm)
          AntiqKindSpliced -> case tm of
            TupleTerm' [segTm, tyTm] -> Right (AntiqSpliced segTm tyTm)
            _ -> Left (plainErr (headDesc <> ": $spliced{{...}} expects `segment, expectedType`, got: " <> sourceText))
          AntiqKindTerm -> Right (AntiqTerm tm))

-- | Pattern-position analogue of 'desugarUnisonBody' (stage 3,
-- Q71): split the body at antiquations, parse the template as a
-- syntax pattern, and desugar it into a @meta.Pattern@
-- construction expression. Ordinary antiquations and the
-- @$s{{...}}@ and @$list{{...}}@ splices are supported, with
-- the latter pair selecting quotation mode (matching a
-- @meta.Term meta.TermF@ scrutinee by inverse lifting); a
-- @$spliced{{...}}@ splice selects segment patterns in the
-- formal pattern-expansion route and is rejected here.
desugarUnisonBodyPattern ::
  forall v. (Var v) =>
  Parser.ParsingEnv IO ->
  Ann ->
  Text ->
  Text ->
  IO (Either ExpansionError (Term v Ann))
desugarUnisonBodyPattern penv ann headDesc body = case splitAntiquotations body of
  Left err -> pure (Left (prefixErr (headDesc <> ": ") err))
  Right (_, antiqSources)
    | any (\(_, _, kind) -> kind == AntiqKindSpliced) antiqSources ->
        pure (Left (plainErr (headDesc <> ": $spliced{{...}} is not supported in $unison pattern templates")))
  Right (templateText, antiqSources) -> do
    parsedAntiqs <- traverse parseAntiq antiqSources
    case [err | (_, Left err, _) <- parsedAntiqs] of
      (err : _) -> pure (Left err)
      [] -> do
        let antiqs = [(Text.pack ph, tm) | (ph, Right tm, _) <- parsedAntiqs]
        templateResult <- Parsers.parsePattern (Text.unpack templateText) penv {Parser.insideQuote = True}
        case templateResult of
          Left perr ->
            pure . Left . errAt ann $ headDesc <> ": could not parse $unison pattern template: " <> tshow perr
          Right pat ->
            case desugarUnisonPatternTemplate penv.names ann antiqs pat of
              Left err -> pure (Left (plainErr (headDesc <> ": " <> Text.pack err)))
              Right construction -> pure (Right construction)
  where
    parseAntiq (placeholder, sourceText, kind) = do
      let (parseText, describe)
            | kind == AntiqKindString = (Text.unpack sourceText, "$s{{...}}")
            | kind == AntiqKindList = (Text.unpack sourceText, "$list{{...}}")
            | otherwise = (Text.unpack sourceText, "{{...}}")
      parsed <- Parsers.parseTerm parseText penv
      pure (placeholder, case parsed of
        Left perr -> Left . errAt ann $ headDesc <> ": could not parse antiquotation " <> describe <> " (source: " <> sourceText <> "): " <> tshow perr
        Right tm -> case kind of
          AntiqKindString -> Right (AntiqString tm)
          AntiqKindList -> Right (AntiqList tm)
          _ -> Right (AntiqTerm tm), kind)

-- | Split a @$unison@ template body at its @{{...}}@ antiquotations,
-- replacing each antiquotation (delimiters included) with a unique
-- placeholder identifier and returning the substituted template
-- text plus @(placeholder, antiquotation source)@ pairs. Lexical
-- states for strings, character literals, and comments are tracked
-- both at template level and inside antiquotations, so braces in
-- literals do not count as antiquotation delimiters.
splitAntiquotations :: Text -> Either ExpansionError (Text, [(String, Text, AntiqKind)])
splitAntiquotations body
  | "literalantiq" `Text.isInfixOf` body =
      Left (plainErr "template already uses the reserved literalantiq prefix")
  | otherwise = case go MTop (Text.unpack body) [] [] [] 0 of
      Left err -> Left err
      Right (outRev, antiqsRev, _, _, _) ->
        Right (Text.pack (reverse outRev), [(ph, Text.pack (reverse src), kind) | (ph, src, kind) <- reverse antiqsRev])

-- | Which flavour of antiquotation a splitter entry came from:
-- ordinary @{{...}}@, a @$s{{...}}@ string splice, a
-- @$spliced{{...}}@ segment splice, or a @$list{{...}}@ splice
-- plugging a computed @[meta.Term meta.TermF]@ as a @TermF.List@
-- node. In pattern templates, @$s{{...}}@ and @$list{{...}}@
-- select quotation mode and bind inverse-lifted components;
-- @$spliced{{...}}@ is rejected.
data AntiqKind = AntiqKindTerm | AntiqKindString | AntiqKindSpliced | AntiqKindList
  deriving (Eq, Show)

data ScanMode
  = MTop
  | MAntiq Int
  | MStr ScanMode
  | MTriple ScanMode
  | MChar ScanMode
  | MLineComment ScanMode
  | MBlockComment Int ScanMode

inAntiq :: ScanMode -> Bool
inAntiq (MAntiq _) = True
inAntiq (MStr ret) = inAntiq ret
inAntiq (MTriple ret) = inAntiq ret
inAntiq (MChar ret) = inAntiq ret
inAntiq (MLineComment ret) = inAntiq ret
inAntiq (MBlockComment _ ret) = inAntiq ret
inAntiq MTop = False

-- go mode remaining outRev antiqBufRev antiqsRev counter
-- antiqsRev entries are (placeholder, sourceRev, kind)
go ::
  ScanMode ->
  String ->
  String ->
  String ->
  [(String, String, AntiqKind)] ->
  Int ->
  Either ExpansionError (String, [(String, String, AntiqKind)], String, String, Int)
go mode input outRev bufRev antiqsRev counter = case (mode, input) of
  (_, []) -> case mode of
    MTop -> Right (outRev, antiqsRev, bufRev, "", counter)
    _ -> Left (plainErr "unterminated antiquotation, string, character literal, or comment in $unison template")
  (_, c : rest) ->
    let emit ch = if inAntiq mode then (outRev, ch : bufRev) else (ch : outRev, bufRev)
        emitStr str = if inAntiq mode then (outRev, reverse str ++ bufRev) else (reverse str ++ outRev, bufRev)
        adv mode' out' buf' antiqs' counter' = go mode' rest out' buf' antiqs' counter'
     in case mode of
          MTop
            | startsWith "$list{{" input ->
                let placeholder = "literalantiq" <> show counter
                    separation
                      | all (== ' ') (takeWhile (/= '\n') outRev) = ""
                      | otherwise = " "
                 in go (MAntiq 1) (drop 7 input) (' ' : reverse placeholder ++ reverse separation ++ outRev) [] ((placeholder, "", AntiqKindList) : antiqsRev) (counter + 1)
            | startsWith "$spliced{{" input ->
                let placeholder = "literalantiq" <> show counter
                    separation
                      | all (== ' ') (takeWhile (/= '\n') outRev) = ""
                      | otherwise = " "
                 in go (MAntiq 1) (drop 10 input) (' ' : reverse placeholder ++ reverse separation ++ outRev) [] ((placeholder, "", AntiqKindSpliced) : antiqsRev) (counter + 1)
            | startsWith "$s{{" input ->
                let placeholder = "literalantiq" <> show counter
                    separation
                      | all (== ' ') (takeWhile (/= '\n') outRev) = ""
                      | otherwise = " "
                 in go (MAntiq 1) (drop 4 input) (' ' : reverse placeholder ++ reverse separation ++ outRev) [] ((placeholder, "", AntiqKindString) : antiqsRev) (counter + 1)
            | startsWith "{{" input ->
                let placeholder = "literalantiq" <> show counter
                    separation
                      | all (== ' ') (takeWhile (/= '\n') outRev) = ""
                      | otherwise = " "
                 in go (MAntiq 1) (drop 2 input) (' ' : reverse placeholder ++ reverse separation ++ outRev) [] ((placeholder, "", AntiqKindTerm) : antiqsRev) (counter + 1)
            | c == '?' -> case rest of
                (c2 : rest2) -> let (out', buf') = emitStr [c, c2] in go MTop rest2 out' buf' antiqsRev counter
                [] -> let (out', buf') = emit c in adv MTop out' buf' antiqsRev counter
            | startsWith "\"\"\"" input ->
                let (out', buf') = emitStr "\"\"\""
                 in go (MTriple MTop) (drop 3 input) out' buf' antiqsRev counter
            | c == '"' -> let (out', buf') = emit c in adv (MStr MTop) out' buf' antiqsRev counter
            | startsWith "--" input -> let (out', buf') = emitStr "--" in go (MLineComment MTop) (drop 2 input) out' buf' antiqsRev counter
            | startsWith "{-" input -> let (out', buf') = emitStr "{-" in go (MBlockComment 1 MTop) (drop 2 input) out' buf' antiqsRev counter
            | otherwise -> let (out', buf') = emit c in adv MTop out' buf' antiqsRev counter
          MAntiq depth
            | startsWith "{{" input ->
                let (out', buf') = emitStr "{{" in go (MAntiq (depth + 1)) (drop 2 input) out' buf' antiqsRev counter
            | startsWith "}}" input ->
                if depth <= 1
                  then
                    let ((placeholder, _, kind), antiqs') = case antiqsRev of
                          (latest : restAntiqs) -> (latest, restAntiqs)
                          [] -> (("", "", AntiqKindTerm), [])
                     in go MTop (drop 2 input) outRev [] ((placeholder, bufRev, kind) : antiqs') counter
                  else let (out', buf') = emitStr "}}" in go (MAntiq (depth - 1)) (drop 2 input) out' buf' antiqsRev counter
            | c == '?' -> case rest of
                (c2 : rest2) -> let (out', buf') = emitStr [c, c2] in go (MAntiq depth) rest2 out' buf' antiqsRev counter
                [] -> let (out', buf') = emit c in adv (MAntiq depth) out' buf' antiqsRev counter
            | startsWith "\"\"\"" input ->
                let (out', buf') = emitStr "\"\"\"" in go (MTriple (MAntiq depth)) (drop 3 input) out' buf' antiqsRev counter
            | c == '"' -> let (out', buf') = emit c in adv (MStr (MAntiq depth)) out' buf' antiqsRev counter
            | startsWith "--" input -> let (out', buf') = emitStr "--" in go (MLineComment (MAntiq depth)) (drop 2 input) out' buf' antiqsRev counter
            | startsWith "{-" input -> let (out', buf') = emitStr "{-" in go (MBlockComment 1 (MAntiq depth)) (drop 2 input) out' buf' antiqsRev counter
            | otherwise -> let (out', buf') = emit c in adv mode out' buf' antiqsRev counter
          MStr ret
            | c == '\\' -> case rest of
                (c2 : rest2) -> let (out', buf') = emitStr [c, c2] in go (MStr ret) rest2 out' buf' antiqsRev counter
                [] -> let (out', buf') = emit c in adv (MStr ret) out' buf' antiqsRev counter
            | c == '"' -> let (out', buf') = emit c in adv ret out' buf' antiqsRev counter
            | otherwise -> let (out', buf') = emit c in adv mode out' buf' antiqsRev counter
          MTriple ret
            | startsWith "\"\"\"" input -> let (out', buf') = emitStr "\"\"\"" in go ret (drop 3 input) out' buf' antiqsRev counter
            | c == '\\' -> case rest of
                (c2 : rest2) -> let (out', buf') = emitStr [c, c2] in go (MTriple ret) rest2 out' buf' antiqsRev counter
                [] -> let (out', buf') = emit c in adv (MTriple ret) out' buf' antiqsRev counter
            | otherwise -> let (out', buf') = emit c in adv mode out' buf' antiqsRev counter
          MChar ret
            | c == '\\' -> case rest of
                (c2 : rest2) -> let (out', buf') = emitStr [c, c2] in go (MChar ret) rest2 out' buf' antiqsRev counter
                [] -> let (out', buf') = emit c in adv (MChar ret) out' buf' antiqsRev counter
            | c == '\'' -> let (out', buf') = emit c in adv ret out' buf' antiqsRev counter
            | otherwise -> let (out', buf') = emit c in adv mode out' buf' antiqsRev counter
          MLineComment ret
            | c == '\n' -> let (out', buf') = emit c in adv ret out' buf' antiqsRev counter
            | otherwise -> let (out', buf') = emit c in adv mode out' buf' antiqsRev counter
          MBlockComment depth ret
            | startsWith "{-" input -> let (out', buf') = emitStr "{-" in go (MBlockComment (depth + 1) ret) (drop 2 input) out' buf' antiqsRev counter
            | startsWith "-}" input ->
                let (out', buf') = emitStr "-}"
                 in if depth <= 1 then go ret (drop 2 input) out' buf' antiqsRev counter else go (MBlockComment (depth - 1) ret) (drop 2 input) out' buf' antiqsRev counter
            | otherwise -> let (out', buf') = emit c in adv mode out' buf' antiqsRev counter
  where
    startsWith prefix str = prefix `List.isPrefixOf` str

placeholderVar :: (Var v) => Int -> Int -> v
placeholderVar start end =
  Var.nameds ("literal.splice." <> show start <> "." <> show end)

typeWithAnn :: (Ord v) => Type v () -> Ann -> Type v Ann
typeWithAnn ty ann = ABT.amap (const ann) ty

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

validateSegments :: Ann -> Text -> Text -> [((Int, Int), Type v a)] -> Either ExpansionError ()
validateSegments ann headName body allSplices =
  let bodyLen = Text.length body
      sorted = List.sortBy (\a b -> compare (fst (fst a)) (fst (fst b))) allSplices
      checkOne ((start, end), _) =
        if start < 0 || end > bodyLen
          then Left (segmentErr ann headName body (start, end) (formDescription headName <> ": segment [" <> tshow start <> ", " <> tshow end <> ") out of bounds for body of length " <> tshow bodyLen))
          else if end <= start
            then Left (segmentErr ann headName body (start, end) (formDescription headName <> ": segment [" <> tshow start <> ", " <> tshow end <> ") has non-positive length"))
            else Right ()
      ranges = map fst sorted
   in case traverse checkOne sorted of
        Left err -> Left err
        Right _ ->
          if separatedPairs ranges
            then Right ()
            else Left (plainErr (formDescription headName <> ": segments overlap or are not separated"))
  where
    separatedPairs [] = True
    separatedPairs [_] = True
    separatedPairs ((_, e1) : rest@((s2, _) : _)) = s2 > e1 && separatedPairs rest
validateClosed :: (Var v) => Text -> ProtoTerm v () -> Either ExpansionError ()
validateClosed headName proto =
  case Set.toList (protoFreeVars proto) of
    [] -> Right ()
    freeVars -> Left (plainErr (formDescription headName <> ": proto-expansion has free variables: " <> Text.intercalate ", " (map Var.name freeVars)))

sentinelParts :: (Var v) => Term v Ann -> Maybe (Text, Text)
sentinelParts tm = case tm of
  Term.App' (Term.App' (Term.Var' v) (Term.Text' headName)) (Term.Text' body)
    | Var.name v == Text.pack literalFormVarName -> Just (headName, body)
  _ -> Nothing

-- | Whether a term is a bare documentation form: an application of
-- the parser-generated @syntax.docUntitledSection@ variable (see
-- @TermParser.doc2Block@). Type-directed selection (issue #1)
-- treats such a term as a pending bare literal when an expected
-- type is known; otherwise it is left untouched as a Doc literal.
isDocLiteralTerm :: (Var v) => Parser.ParsingEnv IO -> Term v Ann -> Bool
isDocLiteralTerm penv tm = case tm of
  Term.App' (Term.Var' v) _ | Var.nameStr v == "syntax.docUntitledSection" -> True
  Term.App' (Term.Ref' r) _ -> r `elem` docUntitledRefs penv.names
  _ -> False

-- | References that the parsing names snapshot assigns to the
-- @syntax.docUntitledSection@ definition. Parsed files resolve
-- known names to references before expansion, so the head of a
-- documentation term is usually a `Ref` rather than a variable.
docUntitledRefs :: Names -> [Reference]
docUntitledRefs names =
  [ r
  | (n, Referent.Ref r) <- Relation.toList names.terms,
    (take 2 (NameSegment.toUnescapedText <$> toList (Name.reverseSegments n))) == ["docUntitledSection", "syntax"]
  ]

-- | Strip forall, annotation, and effect wrappers from an expected
-- type for handler selection: handlers are pinned at the bare
-- result type, while signatures may carry effects.
stripSelectionType :: (Var v) => Type v Ann -> Type v Ann
stripSelectionType ty = case Type.unForalls ty of
  Just (_vs, body) -> stripSelectionType body
  Nothing -> case ty of
    Type.Ann' body _ -> stripSelectionType body
    _ -> case Type.stripEffect ty of
      ([], _) -> ty
      (_, t) -> stripSelectionType t

selectionType :: (Var v) => Maybe (Type v Ann) -> Maybe (Type v Ann)
selectionType = fmap stripSelectionType

arrowParts :: (Var v) => Type v Ann -> Maybe (Type v Ann, Type v Ann)
arrowParts ty = case Type.unForalls ty of
  Just (_vs, body) -> arrowParts body
  Nothing -> case ty of
    Type.Ann' body _ -> arrowParts body
    _ -> case Type.stripEffect ty of
      ([], _) -> case ty of
        Type.Arrow' i o -> Just (i, o)
        _ -> Nothing
      (_, t) -> arrowParts t

arrowDomain :: (Var v) => Type v Ann -> Maybe (Type v Ann)
arrowDomain = fmap fst . arrowParts

arrowCodomain :: (Var v) => Type v Ann -> Maybe (Type v Ann)
arrowCodomain ty = arrowParts ty >>= \(_i, o) -> Just o

listElemType :: (Var v) => Type v Ann -> Maybe (Type v Ann)
listElemType ty = case stripSelectionType ty of
  Type.Apps' (Type.Ref' r) [a] | r == Type.listRef -> Just a
  _ -> Nothing

-- | Convert a one-based line/column position to a code-point index
-- into the source text, if it is in bounds.
posToIndex :: Text -> Pos -> Maybe Int
posToIndex source (Pos lineNo colNo)
  | lineNo < 1 || colNo < 1 = Nothing
  | otherwise =
      let ls = Text.splitOn "\n" source
       in if lineNo > length ls
            then Nothing
            else
              let off = sum ((\l -> Text.length l + 1) <$> take (lineNo - 1) ls) + (colNo - 1)
               in if off < 0 || off > Text.length source then Nothing else Just off

-- | Recover the verbatim body of a bare @{\{...}\}@ form from the
-- source text spanned by its annotation, verifying the delimiters
-- so annotations relative to some other text (for example template
-- parses) safely fail to match.
sliceDocBody :: Text -> Ann -> Maybe Text
sliceDocBody source ann = case ann of
  GeneratedFrom inner -> sliceDocBody source inner
  Ann s e -> do
    startIdx <- posToIndex source s
    endIdx <- posToIndex source e
    let seg = Text.take (endIdx - startIdx) (Text.drop startIdx source)
    if Text.length seg >= 4 && "{{" `Text.isPrefixOf` seg && "}}" `Text.isSuffixOf` seg
      then Just (Text.take (Text.length seg - 4) (Text.drop 2 seg))
      else Nothing
  _ -> Nothing

-- | Recover the inner body of a segment whose whole (trimmed)
-- content is one bare form, for spliced pattern segments.
bareBodyFromSegment :: Text -> Maybe Text
bareBodyFromSegment segmentText =
  let afterOpen = snd (Text.breakOn "{{" segmentText)
   in if not ("{{" `Text.isPrefixOf` afterOpen)
        then Nothing
        else
          let rest = Text.drop 2 afterOpen
              (beforeLast, _afterLast) = Text.breakOnEnd "}}" rest
           in if "}}" `Text.isSuffixOf` beforeLast
                then Just (Text.dropEnd 2 beforeLast)
                else Nothing

convertProto :: (Var v) => Ann -> Map.Map (Int, Int) (Pattern Ann) -> ProtoTerm v () -> Term v Ann
convertProto ann patRepls (ProtoTerm out) = case out of
  PVar v -> Term.var ann v
  PAbs v body -> ABT.abs' ann v (convertProto ann patRepls body)
  PCycle body -> ABT.cycle' ann (convertProto ann patRepls body)
  PTm f -> case f of
    PSpliced (start, end) _ty -> Term.var ann (placeholderVar start end)
    _ -> ABT.tm' ann (convertF ann patRepls f)

convertF :: (Var v) => Ann -> Map.Map (Int, Int) (Pattern Ann) -> ProtoF v () -> Term.F v Ann Ann (Term v Ann)
convertF ann patRepls = \case
  PApp f x -> Term.App (convertProto ann patRepls f) (convertProto ann patRepls x)
  PLam body -> Term.Lam (convertProto ann patRepls body)
  PLet bnd body -> Term.Let False (convertProto ann patRepls bnd) (convertProto ann patRepls body)
  PLetRec bs body -> Term.LetRec False (convertProto ann patRepls <$> bs) (convertProto ann patRepls body)
  PIf c t e -> Term.If (convertProto ann patRepls c) (convertProto ann patRepls t) (convertProto ann patRepls e)
  PMatch scrut cases ->
    Term.Match (convertProto ann patRepls scrut)
      [ MatchCase (convertProtoPat ann patRepls pat) (convertProto ann patRepls <$> guard) (convertProto ann patRepls body)
        | ProtoMatchCase pat guard body <- cases
      ]
  PHandle h body -> Term.Handle (convertProto ann patRepls h) (convertProto ann patRepls body)
  PAnn tm ty -> Term.Ann (convertProto ann patRepls tm) (typeWithAnn ty ann)
  PRef r -> Term.Ref r
  PConstructor cr -> Term.Constructor cr
  PRequest cr -> Term.Request cr
  PLit lit -> case lit of
    PNat n -> Term.Nat n
    PInt i -> Term.Int i
    PFloat f -> Term.Float f
    PBoolean b -> Term.Boolean b
    PText t -> Term.Text t
    PChar c -> Term.Char c
    PBytes bs ->
      Term.App
        (Term.builtin ann (Text.pack "Bytes.fromList"))
        (Term.list ann (Term.nat ann . fromIntegral <$> Bytes.toWord8s bs))
  PList xs -> Term.List (Seq.fromList (convertProto ann patRepls <$> xs))
  PTermLink r -> Term.TermLink r
  PTypeLink r -> Term.TypeLink r
  PSpliced _ _ -> error "LiteralExpansion.convertF: PSpliced handled by convertProto"

-- | Convert a proto-pattern to an internal pattern, substituting
-- spliced patterns from the replacement map keyed by segment.
convertProtoPat :: Ann -> Map.Map (Int, Int) (Pattern Ann) -> ProtoPat v () -> Pattern Ann
convertProtoPat ann patRepls = go
  where
    go = \case
      PPUnbound -> Pattern.Unbound ann
      PPVar _name -> Pattern.Var ann
      PPBoolean b -> Pattern.Boolean ann b
      PPInt i -> Pattern.Int ann i
      PPNat n -> Pattern.Nat ann n
      PPFloat f -> Pattern.Float ann f
      PPText t -> Pattern.Text ann t
      PPChar c -> Pattern.Char ann c
      PPBytes bs -> Pattern.Bytes ann bs
      PPConstructor cr pats -> Pattern.Constructor ann cr (go <$> pats)
      PPAs _name p -> Pattern.As ann (go p)
      PPEffectPure p -> Pattern.EffectPure ann (go p)
      PPEffectBind cr pats k -> Pattern.EffectBind ann cr (go <$> pats) (go k)
      PPRecord fields -> Pattern.RecordLiteral ann (Map.fromList [(k, go p) | (k, p) <- fields])
      PPSequenceLiteral pats -> Pattern.SequenceLiteral ann (go <$> pats)
      PPSequenceOp l op r -> Pattern.SequenceOp ann (go l) op (go r)
      PPSpliced seg _ty -> Map.findWithDefault (Pattern.Unbound ann) seg patRepls

-- | Ordered binder names contributed by a proto-pattern, given
-- per-segment binder name lists for its spliced patterns.
collectPatBinderNames :: (Var v) => ProtoPat v a -> Map.Map (Int, Int) [v] -> [v]
collectPatBinderNames protoPat namesMap = go protoPat
  where
    go = \case
      PPSpliced seg _ty -> Map.findWithDefault [] seg namesMap
      PPVar name -> [Var.named name]
      PPAs name p -> Var.named name : go p
      PPConstructor _ pats -> concatMap go pats
      PPEffectPure p -> go p
      PPEffectBind _ pats k -> concatMap go pats ++ go k
      PPRecord fields -> concatMap (go . snd) (List.sortBy (\a b -> compare (fst a) (fst b)) fields)
      PPSequenceLiteral pats -> concatMap go pats
      PPSequenceOp l _op r -> go l ++ go r
      _ -> []

-- | All proto-patterns occurring in match cases of a proto-term.
protoPatsInTerm :: ProtoTerm v a -> [ProtoPat v a]
protoPatsInTerm (ProtoTerm out) = case out of
  PVar _ -> []
  PAbs _ body -> protoPatsInTerm body
  PCycle body -> protoPatsInTerm body
  PTm f -> protoPatsInF f

protoPatsInF :: ProtoF v a -> [ProtoPat v a]
protoPatsInF = \case
  PApp f x -> protoPatsInTerm f ++ protoPatsInTerm x
  PLam body -> protoPatsInTerm body
  PLet bnd body -> protoPatsInTerm bnd ++ protoPatsInTerm body
  PLetRec bs body -> concatMap protoPatsInTerm bs ++ protoPatsInTerm body
  PIf c t e -> protoPatsInTerm c ++ protoPatsInTerm t ++ protoPatsInTerm e
  PMatch scrut cases ->
    protoPatsInTerm scrut
      ++ concatMap (\c -> c.protoCasePattern : protoPatsInTerm c.protoCaseBody ++ maybe [] protoPatsInTerm c.protoCaseGuard) cases
  PHandle h body -> protoPatsInTerm h ++ protoPatsInTerm body
  PAnn tm _ty -> protoPatsInTerm tm
  PList xs -> concatMap protoPatsInTerm xs
  _ -> []

-- | Hidden-bindings validation (Q72): variable and as-patterns
-- may occur only inside spliced patterns, never forged directly
-- in a proto-pattern.
validateHiddenBindings :: Text -> [ProtoPat v a] -> Either ExpansionError ()
validateHiddenBindings headName pats =
  if any hasBinderForm pats
    then Left (plainErr (formDescription headName <> ": proto-pattern contains a binder outside a spliced pattern"))
    else Right ()
  where
    hasBinderForm = \case
      PPVar _ -> True
      PPAs _ _ -> True
      PPConstructor _ ps -> any hasBinderForm ps
      PPEffectPure p -> hasBinderForm p
      PPEffectBind _ ps k -> any hasBinderForm ps || hasBinderForm k
      PPRecord fs -> any (hasBinderForm . snd) fs
      PPSequenceLiteral ps -> any hasBinderForm ps
      PPSequenceOp l _o r -> hasBinderForm l || hasBinderForm r
      _ -> False

dupBinderName :: (Ord v) => [v] -> Maybe v
dupBinderName = go Set.empty
  where
    go _ [] = Nothing
    go seen (x : xs)
      | Set.member x seen = Just x
      | otherwise = go (Set.insert x seen) xs

containsLiteralForm :: Pattern loc -> Bool
containsLiteralForm pat = case pat of
  Pattern.LiteralForm {} -> True
  Pattern.Marked _ _ inner -> containsLiteralForm inner
  Pattern.Constructor _ _ ps -> any containsLiteralForm ps
  Pattern.RecordLiteral _ fields -> any containsLiteralForm (Map.elems fields)
  Pattern.As _ p -> containsLiteralForm p
  Pattern.EffectPure _ p -> containsLiteralForm p
  Pattern.EffectBind _ _ ps k -> any containsLiteralForm ps || containsLiteralForm k
  Pattern.SequenceLiteral _ ps -> any containsLiteralForm ps
  Pattern.SequenceOp _ l _o r -> containsLiteralForm l || containsLiteralForm r
  _ -> False

-- | Outside-in term traversal in IO: @step@ is applied to each
-- term before descending into its children.
mapTermM ::
  forall v. (Var v) =>
  (Term v Ann -> IO (Either ExpansionError (Term v Ann))) ->
  ([v] -> Pattern Ann -> IO (Either ExpansionError ([v], Pattern Ann, [v]))) ->
  Term v Ann ->
  IO (Either ExpansionError (Term v Ann))
mapTermM step expandPatternForms tm = do
  stepped <- step tm
  case stepped of
    Left err -> pure (Left err)
    Right tm1 -> descend tm1
  where
    descend tm1 = case ABT.out tm1 of
      ABT.Var _ -> pure (Right tm1)
      ABT.Abs v body -> do
        bodyResult <- mapTermM step expandPatternForms body
        pure $ case bodyResult of
          Left err -> Left err
          Right body' -> Right (ABT.abs' (ABT.annotation tm1) v body')
      ABT.Cycle body -> do
        bodyResult <- mapTermM step expandPatternForms body
        pure $ case bodyResult of
          Left err -> Left err
          Right body' -> Right (ABT.cycle' (ABT.annotation tm1) body')
      ABT.Tm f -> do
        fResult <- descendF f
        pure $ case fResult of
          Left err -> Left err
          Right f' -> Right (ABT.tm' (ABT.annotation tm1) f')
    descendF = \case
      Term.Int n -> pure (Right (Term.Int n))
      Term.Nat n -> pure (Right (Term.Nat n))
      Term.Float f -> pure (Right (Term.Float f))
      Term.Boolean b -> pure (Right (Term.Boolean b))
      Term.Text t -> pure (Right (Term.Text t))
      Term.Char c -> pure (Right (Term.Char c))
      Term.Blank b -> pure (Right (Term.Blank b))
      Term.Ref r -> pure (Right (Term.Ref r))
      Term.Constructor cr -> pure (Right (Term.Constructor cr))
      Term.Request cr -> pure (Right (Term.Request cr))
      Term.Handle h body -> rebuild Term.Handle h body
      Term.App f x -> rebuild Term.App f x
      Term.Ann tm ty -> do
        r <- mapTermM step expandPatternForms tm
        pure $ case r of
          Left err -> Left err
          Right tm' -> Right (Term.Ann tm' ty)
      Term.List xs -> do
        results <- traverse (mapTermM step expandPatternForms) (toList xs)
        pure $ case traverse id results of
          Left err -> Left err
          Right xs' -> Right (Term.List (Seq.fromList xs'))
      Term.If c t e -> rebuild3 Term.If c t e
      Term.And a b -> rebuild Term.And a b
      Term.Or a b -> rebuild Term.Or a b
      Term.Lam body -> do
        r <- mapTermM step expandPatternForms body
        pure $ case r of
          Left err -> Left err
          Right body' -> Right (Term.Lam body')
      Term.LetRec isTop bs body -> rebuild2 (Term.LetRec isTop) bs body
      Term.Let isTop bnd body -> rebuild (Term.Let isTop) bnd body
      Term.Match scrut cases -> rebuildMatch scrut cases
      Term.Record fields -> do
        results <- traverse (\(k, tm) -> (k,) <$> mapTermM step expandPatternForms tm) (Map.toList fields)
        pure $ case traverse (\(k, r) -> (k,) <$> r) results of
          Left err -> Left err
          Right kts' -> Right (Term.Record (Map.fromList kts'))
      Term.RecordSet fname target value -> rebuild (Term.RecordSet fname) target value
      Term.RecordSetBlock path fields target -> do
        fieldResults <- traverse (\(k, tm) -> (k,) <$> mapTermM step expandPatternForms tm) fields
        targetResult <- mapTermM step expandPatternForms target
        pure $ case traverse (\(k, r) -> (k,) <$> r) fieldResults of
          Left err -> Left err
          Right fields' -> case targetResult of
            Left err -> Left err
            Right target' -> Right (Term.RecordSetBlock path fields' target')
      Term.TermLink r -> pure (Right (Term.TermLink r))
      Term.TypeLink r -> pure (Right (Term.TypeLink r))
    rebuild ::
      (Term v Ann -> Term v Ann -> Term.F v Ann Ann (Term v Ann)) ->
      Term v Ann -> Term v Ann -> IO (Either ExpansionError (Term.F v Ann Ann (Term v Ann)))
    rebuild ctor child1 child2 = do
      r1 <- mapTermM step expandPatternForms child1
      case r1 of
        Left err -> pure (Left err)
        Right child1' -> do
          r2 <- mapTermM step expandPatternForms child2
          pure $ case r2 of
            Left err -> Left err
            Right child2' -> Right (ctor child1' child2')
    rebuild2 ::
      ([Term v Ann] -> Term v Ann -> Term.F v Ann Ann (Term v Ann)) ->
      [Term v Ann] -> Term v Ann -> IO (Either ExpansionError (Term.F v Ann Ann (Term v Ann)))
    rebuild2 ctor bs body = do
      rs <- traverse (mapTermM step expandPatternForms) bs
      case traverse id rs of
        Left err -> pure (Left err)
        Right bs' -> do
          rb <- mapTermM step expandPatternForms body
          pure $ case rb of
            Left err -> Left err
            Right body' -> Right (ctor bs' body')
    rebuild3 ::
      (Term v Ann -> Term v Ann -> Term v Ann -> Term.F v Ann Ann (Term v Ann)) ->
      Term v Ann -> Term v Ann -> Term v Ann -> IO (Either ExpansionError (Term.F v Ann Ann (Term v Ann)))
    rebuild3 ctor c t e = do
      rc <- mapTermM step expandPatternForms c
      case rc of
        Left err -> pure (Left err)
        Right c' -> rebuild (ctor c') t e
    rebuildMatch scrut cases = do
      rs <- mapTermM step expandPatternForms scrut
      case rs of
        Left err -> pure (Left err)
        Right scrut' -> do
          casesResult <- traverse descendCase cases
          pure $ case traverse id casesResult of
            Left err -> Left err
            Right cases' -> Right (Term.Match scrut' cases')
    descendCase (MatchCase pat guard body)
      | not (containsLiteralForm pat) = do
          guardResult <- traverse (mapTermM step expandPatternForms) guard
          case guardResult of
            Just (Left err) -> pure (Left err)
            Just (Right guard') -> do
              bodyResult <- mapTermM step expandPatternForms body
              pure $ case bodyResult of
                Left err -> Left err
                Right body' -> Right (MatchCase pat (Just guard') body')
            Nothing -> do
              bodyResult <- mapTermM step expandPatternForms body
              pure $ case bodyResult of
                Left err -> Left err
                Right body' -> Right (MatchCase pat Nothing body')
      | otherwise = do
          let (binders, body0) = ABT.unabsA body
              existingNames = snd <$> binders
              guard0 = fmap (snd . ABT.unabsA) guard
              absChain names t = foldr (\v acc -> ABT.abs' (ABT.annotation acc) v acc) t names
          patResult <- expandPatternForms existingNames pat
          case patResult of
            Left err -> pure (Left err)
            Right (_remaining, pat', allNames) -> do
              guardResult <- traverse (mapTermM step expandPatternForms) guard0
              case guardResult of
                Just (Left err) -> pure (Left err)
                _ -> do
                  bodyResult <- mapTermM step expandPatternForms body0
                  pure $ case (guardResult, bodyResult) of
                    (_, Left err) -> Left err
                    (Just (Right guard'), Right body') -> Right (MatchCase pat' (Just (absChain allNames guard')) (absChain allNames body'))
                    (Nothing, Right body') -> Right (MatchCase pat' Nothing (absChain allNames body'))

