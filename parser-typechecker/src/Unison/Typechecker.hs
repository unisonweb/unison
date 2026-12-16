{-# LANGUAGE TemplateHaskell #-}

-- | This module is the primary interface to the Unison typechecker
-- module Unison.Typechecker (admissibleTypeAt, check, check', checkAdmissible', equals, locals, subtype, isSubtype, synthesize, synthesize', typeAt, wellTyped) where
module Unison.Typechecker
  ( synthesize,
    synthesizeAndResolve,
    synthesizeAndResolveWith,
    check,
    wellTyped,
    isEqual,
    isSubtype,
    isSubtypeWithTypeLookup,
    fitsScheme,
    fitsSchemeWithTypeLookup,
    isMismatchMissingDelay,
    Env (..),
    Notes (..),
    Resolution (..),
    Name,
    NamedReference (..),
    Context.PatternMatchCoverageCheckAndKindInferenceSwitch (..),
  )
where

import Control.Lens
import Control.Monad.Fail (fail)
import Control.Monad.State (State, StateT, execState, get, modify)
import Control.Monad.Writer
import Data.Foldable
import Data.Map qualified as Map
import Data.Sequence qualified as Seq
import Data.Sequence.NonEmpty qualified as NESeq (toSeq)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Tuple qualified as Tuple
import Unison.ABT qualified as ABT
import Unison.Blank qualified as B
import Unison.Builtin.Decls qualified as BuiltinDecls
import Unison.Codebase.BuiltinAnnotation (BuiltinAnnotation)
import Unison.Name qualified as Name
import Unison.Prelude
import Unison.PrettyPrintEnv (PrettyPrintEnv)
import Unison.Reference (Reference)
import Unison.Result (Result, ResultT, runResultT, pattern Result)
import Unison.Result qualified as Result
import Unison.Syntax.Name qualified as Name (unsafeParseText, unsafeParseVar)
import Unison.Term (Term)
import Unison.Term qualified as Term
import Unison.Type (Type)
import Unison.Type qualified as Type
import Unison.Typechecker.Context qualified as Context
import Unison.Typechecker.TypeLookup qualified as TL
import Unison.Typechecker.TypeVar qualified as TypeVar
import Unison.Typechecker.Variance (Variance (..))
import Unison.Util.List (uniqueBy)
import Unison.Var (Var)
import Unison.Var qualified as Var

type Name = Text

data Notes v loc = Notes
  { bugs :: Seq (Context.CompilerBug v loc),
    errors :: Seq (Context.ErrorNote v loc),
    infos :: Seq (Context.InfoNote v loc)
  }
  deriving (Show)

instance Semigroup (Notes v loc) where
  Notes bs es is <> Notes bs' es' is' = Notes (bs <> bs') (es <> es') (is <> is')

instance Monoid (Notes v loc) where
  mempty = Notes mempty mempty mempty

convertResult :: Context.Result v loc a -> Result (Notes v loc) a
convertResult = \case
  Context.Success is a -> Result (Notes mempty mempty is) (Just a)
  Context.TypeError es is -> Result (Notes mempty (NESeq.toSeq es) is) Nothing
  Context.CompilerBug bug es is -> Result (Notes (Seq.singleton bug) es is) Nothing

data NamedReference v loc = NamedReference
  { fqn :: Name.Name,
    fqnType :: Type v loc,
    replacement :: Context.Replacement v
  }
  deriving stock (Show)

data Env v loc = Env
  { ambientAbilities :: [Type v loc],
    typeLookup :: TL.TypeLookup v loc,
    -- | TDNR environment - maps short names like `+` to fully-qualified
    -- lists of named references whose full name matches the short name
    -- Example: `+` maps to [Nat.+, Float.+, Int.+]
    --
    -- This mapping is populated before typechecking with as few entries
    -- as are needed to help resolve variables needing TDNR in the file.
    --
    -- - Left means a term in the file (for which we don't have a type before typechecking)
    -- - Right means a term/constructor in the namespace, or a constructor in the file (for which we do have a type
    --   before typechecking)
    termsByShortname :: Map Name.Name [Either Name.Name (NamedReference v loc)],
    -- | This mapping is populated before typechecking with the top N fuzzy matches
    -- to provide suggestions to the user for each free name that could not be resolved
    -- with an exact match.
    --
    -- For each free name, a separate mapping with the same type as termsByShortname is provided.
    freeNameToFuzzyTermsByShortName :: Map Name.Name (Map Name.Name [Either Name.Name (NamedReference v loc)]),
    topLevelComponents :: Map Name.Name (NamedReference v loc),
    variances :: Map Reference [Variance]
  }
  deriving stock (Generic)

-- | Infer the type of a 'Unison.Term', using
-- a function to resolve the type of @Ref@ constructors
-- contained in that term.
synthesize ::
  (Monad f, Var v, BuiltinAnnotation loc, Ord loc, Show loc, Semigroup loc) =>
  PrettyPrintEnv ->
  Context.PatternMatchCoverageCheckAndKindInferenceSwitch ->
  Env v loc ->
  Term v loc ->
  ResultT (Notes v loc) f (Type v loc)
synthesize ppe pmccSwitch env t =
  let result =
        convertResult $
          Context.synthesizeClosed
            ppe
            pmccSwitch
            env.variances
            (TypeVar.liftType <$> env.ambientAbilities)
            env.typeLookup
            (TypeVar.liftTerm t)
   in Result.hoist (pure . runIdentity) $ fmap TypeVar.lowerType result

-- | @subtype a b@ is @Right b@ iff @f x@ is well-typed given
-- @x : a@ and @f : b -> t@. That is, if a value of type `a`
-- can be passed to a function expecting a `b`, then `subtype a b`
-- returns `Right b`. This function returns @Left note@ with information
-- about the reason for subtyping failure otherwise.
--
-- Example: @subtype (forall a. a -> a) (Int -> Int)@ returns @Right (Int -> Int)@.
-- subtype :: Var v => Type v -> Type v -> Either Note (Type v)
-- subtype t1 t2 = error "todo"
-- let (t1', t2') = (ABT.vmap TypeVar.Universal t1, ABT.vmap TypeVar.Universal t2)
-- in case Context.runM (Context.subtype t1' t2')
--                      (Context.MEnv Context.env0 [] Map.empty True) of
--   Left e -> Left e
--   Right _ -> Right t2

-- | Returns true if @subtype t1 t2@ returns @Right@, false otherwise
-- isSubtype :: Var v => Type v -> Type v -> Bool
-- isSubtype t1 t2 = case subtype t1 t2 of
--   Left _ -> False
--   Right _ -> True

-- | Returns true if the two type are equal, up to alpha equivalence and
-- order of quantifier introduction. Note that alpha equivalence considers:
-- `forall b a . a -> b -> a` and
-- `forall a b . a -> b -> a` to be different types
-- equals :: Var v => Type v -> Type v -> Bool
-- equals t1 t2 = isSubtype t1 t2 && isSubtype t2 t1
isSubtype :: (Var v) => Type v loc -> Type v loc -> Bool
isSubtype t1 t2 =
  handleCompilerBug (Context.isSubtype (tvar $ void t1) (tvar $ void t2))
  where
    tvar = TypeVar.liftType

-- | Compare stored types using their declarations and alias definitions.
isSubtypeWithTypeLookup :: (Var v) => TL.TypeLookup v loc -> Type v loc -> Type v loc -> Bool
isSubtypeWithTypeLookup tl t1 t2 =
  handleCompilerBug (Context.isSubtypeWithTypeLookup (TL.amap (const ()) tl) (TypeVar.liftType $ void t1) (TypeVar.liftType $ void t2))

handleCompilerBug :: (Var v) => Either (Context.CompilerBug v ()) a -> a
handleCompilerBug = \case
  Left bug -> error $ "compiler bug encountered: " ++ show bug
  Right b -> b

-- | Similar to 'isSubtype' but treats @t2@ as a scheme where the
-- outermost variables are existential rather than universal.
--
-- For example:
-- @
-- let
--   lhs = Unison.Type.ref () (Unison.Builtin.Decls.unitRef)
--   rhs = Unison.Type.forall () (Unison.Var.named "x") (Unison.Type.var () (Unison.Var.named "x"))
-- in fitsScheme @Symbol lhs rhs
-- @
-- is @True@ although the lhs is not a subtype of the rhs.
--
-- 'fitsScheme' is used to check that runnable types are a subtype of
-- @
-- exists x. '{IO, Exception} x
-- @
fitsScheme :: (Var v) => Type v loc -> Type v loc -> Bool
fitsScheme t1 t2 = handleCompilerBug (Context.fitsScheme (tvar $ void t1) (tvar $ void t2))
  where
    tvar = TypeVar.liftType

fitsSchemeWithTypeLookup :: (Var v) => TL.TypeLookup v loc -> Type v loc -> Type v loc -> Bool
fitsSchemeWithTypeLookup tl t1 t2 =
  handleCompilerBug (Context.fitsSchemeWithTypeLookup (TL.amap (const ()) tl) (TypeVar.liftType $ void t1) (TypeVar.liftType $ void t2))

isEqual :: (Var v) => Type v loc -> Type v loc -> Bool
isEqual t1 t2 = isSubtype t1 t2 && isSubtype t2 t1

type TDNR f v loc a =
  StateT (Term v loc) (ResultT (Notes v loc) f) a

data Resolution v loc = Resolution
  { resolvedName :: Text,
    inferredType :: Context.Type v loc,
    resolvedLoc :: loc,
    v :: v,
    suggestions :: [Context.Suggestion v loc]
  }

-- | Infer the type of a 'Unison.Term', using type-directed name resolution
-- to attempt to resolve unknown symbols.
synthesizeAndResolve ::
  (Monad f) =>
  (Var v) =>
  (Monoid loc) =>
  (BuiltinAnnotation loc) =>
  (Ord loc) =>
  (Show loc) =>
  PrettyPrintEnv ->
  Env v loc ->
  TDNR f v loc (Type v loc)
synthesizeAndResolve ppe = synthesizeAndResolveUsing False Just (const id) (synthesize ppe Context.PatternMatchCoverageCheckAndKindInferenceSwitch'Enabled) ppe

-- | Run a provisional checker through TDNR, retaining elaboration decisions and
-- component signatures only from the final successful pass. The state contains
-- the resolved source term; callers must still verify dictionary insertion.
synthesizeAndResolveWith ::
  (Ord key, Monad f, Var v, Monoid loc, BuiltinAnnotation loc, Ord loc, Show loc) =>
  (loc -> Maybe key) ->
  (loc -> Type v loc -> Type v loc) ->
  (Env v loc -> Term v loc -> ResultT (Notes v loc) f (Type v loc)) ->
  PrettyPrintEnv ->
  Env v loc ->
  TDNR f v loc (Type v loc)
synthesizeAndResolveWith = synthesizeAndResolveUsing True

synthesizeAndResolveUsing ::
  (Ord key, Monad f, Var v, Monoid loc, BuiltinAnnotation loc, Ord loc, Show loc) =>
  Bool ->
  (loc -> Maybe key) ->
  (loc -> Type v loc -> Type v loc) ->
  (Env v loc -> Term v loc -> ResultT (Notes v loc) f (Type v loc)) ->
  PrettyPrintEnv ->
  Env v loc ->
  TDNR f v loc (Type v loc)
synthesizeAndResolveUsing finalOnly siteKey candidateType check ppe env = do
  tm <- get
  let retain note = not (finalOnly && elaborationNote note)
      screen notes = notes {infos = Seq.filter retain (infos notes)}
  (tp, notes) <- censor screen (listen (lift (check env tm)))
  let done = do
        when finalOnly (lift (tell (mempty {infos = Seq.filter elaborationNote (infos notes)})))
        pure tp
  filterWarnings $ typeDirectedNameResolution siteKey candidateType (synthesizeAndResolveUsing finalOnly siteKey candidateType check ppe) retain done notes env

elaborationNote :: Context.InfoNote v loc -> Bool
elaborationNote = \case
  Context.ConstraintGoal {} -> True
  Context.DictionaryParameter {} -> True
  Context.GivenBinding {} -> True
  Context.TopLevelComponent {} -> True
  _ -> False

filterWarnings :: (Monad f) => TDNR f v loc a -> TDNR f v loc a
filterWarnings act = pass $ (,screen) <$> act
  where
    p (Context.Warning _) = False
    p _ = True

    screen n = n {infos = Seq.filter p $ infos n}

compilerBug :: Context.CompilerBug v loc -> Result (Notes v loc) ()
compilerBug bug = do
  tell $ Notes (Seq.singleton bug) mempty mempty
  Control.Monad.Fail.fail ""

typeError :: Context.ErrorNote v loc -> Result (Notes v loc) ()
typeError note = do
  tell $ Notes mempty (Seq.singleton note) mempty
  Control.Monad.Fail.fail ""

btw :: (Monad f) => Context.InfoNote v loc -> ResultT (Notes v loc) f ()
btw note = tell $ Notes mempty mempty (Seq.singleton note)

liftResult :: (Monad f) => Result (Notes v loc) a -> TDNR f v loc a
liftResult = lift . MaybeT . WriterT . pure . runIdentity . runResultT

-- Resolve "solved blanks". If a solved blank's type and name matches the type
-- and unqualified name of a symbol that isn't imported, provide a note
-- suggesting the import. If the blank is ambiguous and only one typechecks, use
-- that one.  Otherwise, provide an unknown symbol error to the user.
-- The cases we consider are:
-- 1. There exist names that match and their types match too. Tell the user
--    the fully qualified names of these terms, and their types.
-- 2. There's more than one name that matches,
--    but only one that typechecks. Substitute that one into the code.
-- 3. No match at all. Throw an unresolved symbol at the user.
typeDirectedNameResolution ::
  forall key v loc f.
  (Ord key, Monad f, Var v, BuiltinAnnotation loc, Ord loc, Monoid loc, Show loc) =>
  (loc -> Maybe key) ->
  (loc -> Type v loc -> Type v loc) ->
  (Env v loc -> TDNR f v loc (Type v loc)) ->
  (Context.InfoNote v loc -> Bool) ->
  TDNR f v loc (Type v loc) ->
  Notes v loc ->
  Env v loc ->
  TDNR f v loc (Type v loc)
typeDirectedNameResolution siteKey candidateType recheck retain done oldNotes env = do
  -- Add typed components (local definitions) to the TDNR environment.
  let tdnrEnv = execState (traverse_ addTypedComponent $ infos oldNotes) env
  -- Resolve blanks in the notes and generate some resolutions
  resolutions <-
    liftResult . traverse (resolveNote tdnrEnv) . toList $
      infos oldNotes
  case catMaybes resolutions of
    [] -> done
    resolutions -> do
      let solved = mapMaybe substitution resolutions
      case solved of
        [] -> do
          -- The type hasn't changed
          liftResult $ suggest resolutions
          done
        _ -> do
          modify (substBlanks [(loc, name, r) | (Resolution name _ loc _ _, r) <- solved])
          for_ solved \(Resolution name _ loc v _, r) ->
            lift . btw $ Context.Decision (suggestedVar v name) loc r
          recheck tdnrEnv
  where
    addTypedComponent :: Context.InfoNote v loc -> State (Env v loc) ()
    addTypedComponent (Context.TopLevelComponent vtts) =
      for_ vtts \(v, typ, _) ->
        let name = Name.unsafeParseVar (Var.reset v)
         in #topLevelComponents %= Map.insert name (NamedReference name typ (Context.ReplacementVar v))
    addTypedComponent _ = pure ()

    suggest :: [Resolution v loc] -> Result (Notes v loc) ()
    suggest =
      traverse_ \(Resolution name inferredType loc v suggestions) ->
        typeError $
          Context.ErrorNote
            { cause = Context.UnknownTerm loc (suggestedVar v name) (dedupe suggestions) inferredType,
              path = Seq.empty
            }

    suggestedVar :: (Var v) => v -> Text -> v
    suggestedVar v name =
      case Var.typeOf v of
        Var.MissingResult -> v
        _ -> Var.named name

    dedupe :: [Context.Suggestion v loc] -> [Context.Suggestion v loc]
    dedupe =
      uniqueBy Context.suggestionReplacement

    extractSubstitution :: [Context.Suggestion v loc] -> Maybe (Context.Replacement v)
    extractSubstitution suggestions =
      let groupedByName :: [([Name.Name], Context.Replacement v)] =
            map Tuple.swap
              . Map.toList
              . fmap Set.toList
              . foldl'
                ( \b Context.Suggestion {suggestionName, suggestionReplacement} ->
                    Map.insertWith
                      Set.union
                      suggestionReplacement
                      (Set.singleton suggestionName)
                      b
                )
                Map.empty
              $ filter Context.isExact suggestions
          matches :: Set (Context.Replacement v) = Name.preferShallowLibDepth groupedByName
       in case toList matches of
            [x] -> Just x
            _ -> Nothing

    -- The term a resolution substitutes, when its suggestions single one out
    substitution :: Resolution v loc -> Maybe (Resolution v loc, Term v loc)
    substitution res@(Resolution _ _ loc _ (extractSubstitution -> Just replacement)) =
      Just . (res,) $ case replacement of
        Context.ReplacementRef ref -> Term.fromReferent loc ref
        Context.ReplacementVar var -> Term.var loc var
    substitution _ = Nothing

    -- Resolves the blanks of a round in one pass over the term. An entry
    -- `(a, s, r)` resolves the blanks named `s` beneath every node whose
    -- annotation is `a` to `r`; the pass carries the entries of the enclosing
    -- nodes down and resolves a blank by the first entry (in list order) for
    -- its name, so it gives what one pass per entry, in order, would, and a
    -- round of thousands of resolutions (a wide expression's operators) costs
    -- one traversal rather than thousands.
    substBlanks :: [(loc, Text, Term v loc)] -> Term v loc -> Term v loc
    substBlanks entries = go Map.empty
      where
        byAnnotation :: Map key [(Int, Text, Term v loc)]
        byAnnotation =
          Map.fromListWith (flip (++)) [(key, [(i, s, r)]) | (i, (a, s, r)) <- zip [0 :: Int ..] entries, Just key <- [siteKey a]]
        go active t = case t of
          Term.Blank' (B.Recorded (B.Resolve loc name))
            | Just (_, r) <- Map.lookup (Text.pack name) active' -> loc <$ r
          _ -> case ABT.out t of
            ABT.Var _ -> t
            ABT.Cycle e -> ABT.cycle' a (go active' e)
            ABT.Abs x e -> ABT.abs' a x (go active' e)
            ABT.Tm f -> ABT.tm' a (go active' <$> f)
          where
            a = ABT.annotation t
            active' = case siteKey a >>= (`Map.lookup` byAnnotation) of
              Nothing -> active
              Just es -> foldl' (\m (i, s, r) -> Map.insertWith earlier s (i, r) m) active es
            earlier new old = if fst new < fst old then new else old

    -- Returns Nothing for irrelevant notes
    resolveNote ::
      Env v loc ->
      Context.InfoNote v loc ->
      Result (Notes v loc) (Maybe (Resolution v loc))
    resolveNote env = \case
      Context.SolvedBlank (B.Resolve loc str) v inferredType -> do
        let resolvedName = Text.pack str
        let shortname = Name.unsafeParseText resolvedName

        let matches = findExactMatches env shortname
        suggestionsExact <- wither (resolveExact loc inferredType) matches

        let fuzzyMatches = findFuzzyMatches env shortname
        suggestionsFuzzy <- wither (resolveFuzzy loc inferredType) fuzzyMatches

        let suggestions = suggestionsExact ++ suggestionsFuzzy

        pure $
          Just
            Resolution
              { resolvedName,
                inferredType,
                resolvedLoc = loc,
                v,
                suggestions
              }
      -- Solve the case where we have a placeholder for a missing result
      -- at the end of a block. This is always an error.
      Context.SolvedBlank (B.MissingResultPlaceholder loc) v it ->
        pure . Just $ Resolution "_" it loc v []
      note -> do
        when (retain note) (btw note)
        pure Nothing
      where
        findExactMatches :: Env v loc -> Name.Name -> [NamedReference v loc]
        findExactMatches env name = do
          env.termsByShortname
            & Map.findWithDefault [] name
            & lookupName

        findFuzzyMatches :: Env v loc -> Name.Name -> [NamedReference v loc]
        findFuzzyMatches env name = do
          env.freeNameToFuzzyTermsByShortName
            & Map.findWithDefault Map.empty name
            -- Keep only names that are not exact matches, assuming they are instead fuzzy matches.
            & Map.filterWithKey (\key _ -> key /= name)
            & Map.elems
            & join
            & lookupName

        lookupName = mapMaybe \case
          Left longname -> Map.lookup longname env.topLevelComponents
          Right namedRef -> Just namedRef

        resolveExact = resolve False
        resolveFuzzy = resolve True

        resolve ::
          Bool ->
          loc ->
          Context.Type v loc ->
          NamedReference v loc ->
          Result (Notes v loc) (Maybe (Context.Suggestion v loc))
        resolve fuzzyNameMatch location inferredType (NamedReference fqn foundType replace) =
          -- We found a name that matches or is similar. Check the type matches too.
          case Context.isSubtypeWithTypeLookup (typeLookup env) (TypeVar.liftType (candidateType location foundType)) (Context.relax (variances env) inferredType) of
            Left bug -> Nothing <$ compilerBug bug
            -- Create a suggestion based on name and type similarity.
            Right typeMatches ->
              pure . Just $
                Context.Suggestion
                  fqn
                  (TypeVar.liftType foundType)
                  replace
                  if not fuzzyNameMatch
                    then if typeMatches then Context.Exact else Context.RightNameWrongType
                    else if typeMatches then Context.SimilarNameRightType else Context.SimilarNameWrongType

-- | Check whether a term matches a type, using a
-- function to resolve the type of @Ref@ constructors
-- contained in the term. Returns @typ@ if successful,
-- and a note about typechecking failure otherwise.
check ::
  (Monad f, Var v, BuiltinAnnotation loc, Ord loc, Show loc, Semigroup loc) =>
  PrettyPrintEnv ->
  Env v loc ->
  Term v loc ->
  Type v loc ->
  ResultT (Notes v loc) f (Type v loc)
check ppe env term typ =
  synthesize
    ppe
    Context.PatternMatchCoverageCheckAndKindInferenceSwitch'Enabled
    env
    (Term.ann (ABT.annotation term) term typ)

-- | `checkAdmissible' e t` tests that `(f : t -> r) e` is well-typed.
-- If `t` has quantifiers, these are moved outside, so if `t : forall a . a`,
-- this will check that `(f : forall a . a -> a) e` is well typed.
-- checkAdmissible' :: Var v => Term v -> Type v -> Either Note (Type v)
-- checkAdmissible' term typ =
--   synthesize' (Term.blank() `Term.ann_` tweak typ `Term.app_` term)
--   where
--     tweak (Type.ForallNamed' v body) = Type.forall() v (tweak body)
--     tweak t = Type.arrow() t t
-- | Returns `True` if the expression is well-typed, `False` otherwise
wellTyped ::
  (Monad f) =>
  (Var v) =>
  (BuiltinAnnotation loc) =>
  (Ord loc) =>
  (Show loc) =>
  (Semigroup loc) =>
  PrettyPrintEnv ->
  Env v loc ->
  Term v loc ->
  f Bool
wellTyped ppe env term =
  go
    <$> runResultT (synthesize ppe enable env term)
  where
    go (may, _) = isJust may
    enable =
      Context.PatternMatchCoverageCheckAndKindInferenceSwitch'Enabled

-- | Checks if the mismatch between two types is due to a missing delay, if so returns a tag for which type is
-- missing the delay
isMismatchMissingDelay :: (Var v) => Type v loc -> Type v loc -> Maybe (Either (Type v loc) (Type v loc))
isMismatchMissingDelay typeA typeB
  | isSubtype (Type.arrow () (Type.ref () BuiltinDecls.unitRef) (typeA $> ())) (typeB $> ()) =
      Just (Left typeA)
  | isSubtype (ABT.tm (ABT.tm (Type.Ref BuiltinDecls.unitRef) `Type.Arrow` (typeB $> ()))) (typeA $> ()) =
      Just (Right typeB)
  | otherwise = Nothing
