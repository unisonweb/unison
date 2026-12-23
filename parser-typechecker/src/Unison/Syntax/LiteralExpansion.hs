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
  ( Executor,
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
import Unison.Parser.Ann (Ann)
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.Syntax.LiteralProto (ProtoABT (..), ProtoF (..), ProtoLit (..), ProtoMatchCase (..), ProtoTerm (..), protoFreeVars, protoSplices)
import Unison.Syntax.Parser qualified as Parser
import Unison.Syntax.TermParser (literalFormVarName)
import Unison.Term (MatchCase (..), Term)
import Unison.Term qualified as Term
import Unison.Type (Type)
import Unison.UnisonFile (UnisonFile (..))
import Unison.Util.Bytes qualified as Bytes
import Unison.Var (Var)
import Unison.Var qualified as Var

-- | Invoke the notation handler named by the head text with the
-- verbatim body text; returns the decoded proto-expansion and the
-- handler's declared result type.
type Executor v = Text -> Text -> IO (Either Text (ProtoTerm v (), Type v ()))

expandLiteralsInFile ::
  (Var v) =>
  Parser.ParsingEnv IO ->
  Executor v ->
  UnisonFile v Ann ->
  IO (Either Text (UnisonFile v Ann))
expandLiteralsInFile penv executor uf = case uf of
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
    goTerms [] acc = pure (Right acc)
    goTerms ((name, (a, tm)) : rest) acc = do
      result <- expandLiteralsInTerm penv executor tm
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
      result <- expandLiteralsInTerm penv executor tm
      case result of
        Left err -> pure (Left err)
        Right tm' -> goWatchList rest ((v, a, tm') : acc)

-- | Expand all literal forms in a term, to a fixpoint.
expandLiteralsInTerm ::
  forall v. (Var v) =>
  Parser.ParsingEnv IO ->
  Executor v ->
  Term v Ann ->
  IO (Either Text (Term v Ann))
expandLiteralsInTerm penv executor tm = scanFixpoint (100 :: Int) tm
  where
    scanFixpoint remaining term = do
      expandedRef <- newIORef False
      result <- mapTermM (step expandedRef) term
      case result of
        Left err -> pure (Left err)
        Right term' -> do
          expanded <- readIORef expandedRef
          if not expanded
            then pure (Right term')
            else if remaining <= 0
              then pure (Left "literal expansion did not reach a fixpoint")
              else scanFixpoint (remaining - 1) term'
    step expandedRef tm = case sentinelParts tm of
      Just (headName, body) -> do
        writeIORef expandedRef True
        expandForm (ABT.annotation tm) headName body
      Nothing -> pure (Right tm)
    expandForm ann headName body = do
      execResult <- executor headName body
      case execResult of
        Left err -> pure (Left (formDescription headName <> ": " <> err))
        Right (proto, declaredTy) ->
          validateAndExpand ann headName body proto declaredTy
    validateAndExpand :: Ann -> Text -> Text -> ProtoTerm v () -> Type v () -> IO (Either Text (Term v Ann))
    validateAndExpand ann headName body proto declaredTy = do
      case validateSegments headName body proto of
        Left err -> pure (Left err)
        Right () -> case validateClosed headName proto of
          Left err -> pure (Left err)
          Right () -> do
            spliceResult <- parseSplices ann headName body (protoSplices proto)
            case spliceResult of
              Left err -> pure (Left err)
              Right replacements -> do
                pure (Right (Term.ann ann (ABT.substs replacements (convertProto ann proto)) (typeWithAnn declaredTy ann)))
    parseSplices ::
      Ann -> Text -> Text -> [((Int, Int), Type v ())] -> IO (Either Text [(v, Term v Ann)])
    parseSplices ann headName body splices = go [] (List.nub splices)
      where
        go :: [(v, Term v Ann)] -> [((Int, Int), Type v ())] -> IO (Either Text [(v, Term v Ann)])
        go acc [] = pure (Right (reverse acc))
        go acc (((start, end), expectedTy) : rest) = do
          let segmentText = Text.take (end - start) (Text.drop start body)
          parseResult <- Parsers.parseTerm (Text.unpack segmentText) penv
          case parseResult of
            Left perr ->
              pure . Left $
                formDescription headName
                  <> ": could not parse spliced segment ["
                  <> tshow start <> ", " <> tshow end <> ") `"
                  <> segmentText <> "`: " <> tshow perr
            Right parsed -> do
              expandedResult <- expandLiteralsInTerm penv executor parsed
              case expandedResult of
                Left err -> pure (Left err)
                Right expanded ->
                  go ((placeholderVar start end, Term.ann ann expanded (typeWithAnn expectedTy ann)) : acc) rest
formDescription :: Text -> Text
formDescription headName = "$" <> headName <> "{{...}}"

placeholderVar :: (Var v) => Int -> Int -> v
placeholderVar start end =
  Var.nameds ("literal.splice." <> show start <> "." <> show end)

typeWithAnn :: (Ord v) => Type v () -> Ann -> Type v Ann
typeWithAnn ty ann = ABT.amap (const ann) ty

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

validateSegments :: Text -> Text -> ProtoTerm v () -> Either Text ()
validateSegments headName body proto =
  let bodyLen = Text.length body
      sorted = List.sortBy (\a b -> compare (fst (fst a)) (fst (fst b))) (protoSplices proto)
      checkOne ((start, end), _) =
        if start < 0 || end > bodyLen
          then Left (formDescription headName <> ": segment [" <> tshow start <> ", " <> tshow end <> ") out of bounds for body of length " <> tshow bodyLen)
          else if end <= start
            then Left (formDescription headName <> ": segment [" <> tshow start <> ", " <> tshow end <> ") has non-positive length")
            else Right ()
      ranges = map fst sorted
   in case traverse checkOne sorted of
        Left err -> Left err
        Right _ ->
          if separatedPairs ranges
            then Right ()
            else Left (formDescription headName <> ": segments overlap or are not separated")
  where
    separatedPairs [] = True
    separatedPairs [_] = True
    separatedPairs ((_, e1) : rest@((s2, _) : _)) = s2 > e1 && separatedPairs rest
validateClosed :: (Var v) => Text -> ProtoTerm v () -> Either Text ()
validateClosed headName proto =
  case Set.toList (protoFreeVars proto) of
    [] -> Right ()
    freeVars -> Left (formDescription headName <> ": proto-expansion has free variables: " <> Text.intercalate ", " (map Var.name freeVars))

sentinelParts :: (Var v) => Term v Ann -> Maybe (Text, Text)
sentinelParts tm = case tm of
  Term.App' (Term.App' (Term.Var' v) (Term.Text' headName)) (Term.Text' body)
    | Var.name v == Text.pack literalFormVarName -> Just (headName, body)
  _ -> Nothing

convertProto :: (Var v) => Ann -> ProtoTerm v () -> Term v Ann
convertProto ann (ProtoTerm out) = case out of
  PVar v -> Term.var ann v
  PAbs v body -> ABT.abs' ann v (convertProto ann body)
  PCycle body -> ABT.cycle' ann (convertProto ann body)
  PTm f -> case f of
    PSpliced (start, end) _ty -> Term.var ann (placeholderVar start end)
    _ -> ABT.tm' ann (convertF ann f)

convertF :: (Var v) => Ann -> ProtoF v () -> Term.F v Ann Ann (Term v Ann)
convertF ann = \case
  PApp f x -> Term.App (convertProto ann f) (convertProto ann x)
  PLam body -> Term.Lam (convertProto ann body)
  PLet bnd body -> Term.Let False (convertProto ann bnd) (convertProto ann body)
  PLetRec bs body -> Term.LetRec False (convertProto ann <$> bs) (convertProto ann body)
  PIf c t e -> Term.If (convertProto ann c) (convertProto ann t) (convertProto ann e)
  PMatch scrut cases ->
    Term.Match (convertProto ann scrut)
      [ MatchCase (fmap (const ann) pat) (convertProto ann <$> guard) (convertProto ann body)
        | ProtoMatchCase pat guard body <- cases
      ]
  PHandle h body -> Term.Handle (convertProto ann h) (convertProto ann body)
  PAnn tm ty -> Term.Ann (convertProto ann tm) (typeWithAnn ty ann)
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
  PList xs -> Term.List (Seq.fromList (convertProto ann <$> xs))
  PTermLink r -> Term.TermLink r
  PTypeLink r -> Term.TypeLink r
  PSpliced _ _ -> error "LiteralExpansion.convertF: PSpliced handled by convertProto"

-- | Outside-in term traversal in IO: @step@ is applied to each
-- term before descending into its children.
mapTermM ::
  forall v. (Var v) =>
  (Term v Ann -> IO (Either Text (Term v Ann))) ->
  Term v Ann ->
  IO (Either Text (Term v Ann))
mapTermM step tm = do
  stepped <- step tm
  case stepped of
    Left err -> pure (Left err)
    Right tm1 -> descend tm1
  where
    descend tm1 = case ABT.out tm1 of
      ABT.Var _ -> pure (Right tm1)
      ABT.Abs v body -> do
        bodyResult <- mapTermM step body
        pure $ case bodyResult of
          Left err -> Left err
          Right body' -> Right (ABT.abs' (ABT.annotation tm1) v body')
      ABT.Cycle body -> do
        bodyResult <- mapTermM step body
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
        r <- mapTermM step tm
        pure $ case r of
          Left err -> Left err
          Right tm' -> Right (Term.Ann tm' ty)
      Term.List xs -> do
        results <- traverse (mapTermM step) (toList xs)
        pure $ case traverse id results of
          Left err -> Left err
          Right xs' -> Right (Term.List (Seq.fromList xs'))
      Term.If c t e -> rebuild3 Term.If c t e
      Term.And a b -> rebuild Term.And a b
      Term.Or a b -> rebuild Term.Or a b
      Term.Lam body -> do
        r <- mapTermM step body
        pure $ case r of
          Left err -> Left err
          Right body' -> Right (Term.Lam body')
      Term.LetRec isTop bs body -> rebuild2 (Term.LetRec isTop) bs body
      Term.Let isTop bnd body -> rebuild (Term.Let isTop) bnd body
      Term.Match scrut cases -> rebuildMatch scrut cases
      Term.Record fields -> do
        results <- traverse (\(k, tm) -> (k,) <$> mapTermM step tm) (Map.toList fields)
        pure $ case traverse (\(k, r) -> (k,) <$> r) results of
          Left err -> Left err
          Right kts' -> Right (Term.Record (Map.fromList kts'))
      Term.RecordSet fname target value -> rebuild (Term.RecordSet fname) target value
      Term.RecordSetBlock path fields target -> do
        fieldResults <- traverse (\(k, tm) -> (k,) <$> mapTermM step tm) fields
        targetResult <- mapTermM step target
        pure $ case traverse (\(k, r) -> (k,) <$> r) fieldResults of
          Left err -> Left err
          Right fields' -> case targetResult of
            Left err -> Left err
            Right target' -> Right (Term.RecordSetBlock path fields' target')
      Term.TermLink r -> pure (Right (Term.TermLink r))
      Term.TypeLink r -> pure (Right (Term.TypeLink r))
    rebuild ::
      (Term v Ann -> Term v Ann -> Term.F v Ann Ann (Term v Ann)) ->
      Term v Ann -> Term v Ann -> IO (Either Text (Term.F v Ann Ann (Term v Ann)))
    rebuild ctor child1 child2 = do
      r1 <- mapTermM step child1
      case r1 of
        Left err -> pure (Left err)
        Right child1' -> do
          r2 <- mapTermM step child2
          pure $ case r2 of
            Left err -> Left err
            Right child2' -> Right (ctor child1' child2')
    rebuild2 ::
      ([Term v Ann] -> Term v Ann -> Term.F v Ann Ann (Term v Ann)) ->
      [Term v Ann] -> Term v Ann -> IO (Either Text (Term.F v Ann Ann (Term v Ann)))
    rebuild2 ctor bs body = do
      rs <- traverse (mapTermM step) bs
      case traverse id rs of
        Left err -> pure (Left err)
        Right bs' -> do
          rb <- mapTermM step body
          pure $ case rb of
            Left err -> Left err
            Right body' -> Right (ctor bs' body')
    rebuild3 ::
      (Term v Ann -> Term v Ann -> Term v Ann -> Term.F v Ann Ann (Term v Ann)) ->
      Term v Ann -> Term v Ann -> Term v Ann -> IO (Either Text (Term.F v Ann Ann (Term v Ann)))
    rebuild3 ctor c t e = do
      rc <- mapTermM step c
      case rc of
        Left err -> pure (Left err)
        Right c' -> rebuild (ctor c') t e
    rebuildMatch scrut cases = do
      rs <- mapTermM step scrut
      case rs of
        Left err -> pure (Left err)
        Right scrut' -> do
          casesResult <- traverse descendCase cases
          pure $ case traverse id casesResult of
            Left err -> Left err
            Right cases' -> Right (Term.Match scrut' cases')
    descendCase (MatchCase pat guard body) = do
      guardResult <- traverse (mapTermM step) guard
      case guardResult of
        Just (Left err) -> pure (Left err)
        Just (Right guard') -> do
          bodyResult <- mapTermM step body
          pure $ case bodyResult of
            Left err -> Left err
            Right body' -> Right (MatchCase pat (Just guard') body')
        Nothing -> do
          bodyResult <- mapTermM step body
          pure $ case bodyResult of
            Left err -> Left err
            Right body' -> Right (MatchCase pat Nothing body')

