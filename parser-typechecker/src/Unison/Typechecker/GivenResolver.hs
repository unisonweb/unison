-- | Bounded dictionary search for already determined goals.
module Unison.Typechecker.GivenResolver
  ( GivenName (..),
    Scope (..),
    Given (..),
    ResolveError (..),
    ResolutionTree (..),
    Limits (..),
    givenFromType,
    resolve,
    resolveWith,
    Index,
    indexGivens,
    resolveIn,
  )
where

import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.State.Strict (StateT, evalStateT, execStateT, get, put)
import Data.List (mapAccumL)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.ABT qualified as ABT
import Unison.Prelude
import Unison.Reference (TermReference, TypeReference)
import Unison.Type (Type)
import Unison.Type qualified as Type
import Unison.Var (Var)
import Unison.Var qualified as Var

-- | Local binding identities must be freshened variables, never printed names.
data GivenName v = Local v | Global TermReference
  deriving stock (Eq, Ord, Show)

-- | Larger depths are more local. Namespace candidates have the lowest priority.
data Scope = Ambient | Lexical Int | Parameter Int Word64
  deriving stock (Eq, Show)

-- | An implicit parameter belongs inside its source expression's enclosing
-- scope but outside nested source bindings. Later parameter binders are deeper.
instance Ord Scope where
  compare a b = compare (key a) (key b)
    where
      key Ambient = Nothing
      key (Lexical depth) = Just (depth, Nothing)
      key (Parameter depth order) = Just (depth, Just order)

data Given v loc = Given
  { givenName :: GivenName v,
    givenTyVars :: [v],
    givenPremises :: [Type v loc],
    givenConclusion :: Type v loc,
    givenScope :: Scope
  }
  deriving stock (Show)

data ResolveError v loc
  = NoGiven (Type v loc)
  | Ambiguous (Type v loc) (NonEmpty (GivenName v))
  | SearchLimit [Type v loc]
  deriving stock (Show)

data ResolutionTree v loc = ResolutionTree
  { resolvedGiven :: GivenName v,
    resolvedType :: Type v loc,
    resolvedPremises :: [ResolutionTree v loc]
  }
  deriving stock (Show)

data Limits = Limits {depthLimit :: Int, workLimit :: Int}

-- | Extract a candidate's quantified variables and dictionary premises.
-- Freshening preserves the identity of shadowed type variables, including
-- quantifiers between premises. Free variables remain rigid.
givenFromType :: (Var v) => GivenName v -> Scope -> Type v loc -> Given v loc
givenFromType name scope original = go (Set.fromList (ABT.allVars cleaned)) [] [] cleaned
  where
    -- An unannotated ability row on a qualified binding can be generalized
    -- before the final signature is cleaned up. Use the same purity rule.
    cleaned = case snd (Type.unforall' original) of
      Type.ImplicitArrow' {} -> Type.removePureEffects True original
      _ -> original
    go used vars premises typ = case typ of
      Type.ForallNamed' v body ->
        let fresh = Var.freshIn used v
         in go (Set.insert fresh used) (fresh : vars) premises (ABT.rename v fresh body)
      -- Inferred qualified definitions carry an empty ability row after
      -- their last dictionary. Only that pure computation can supply a value.
      Type.ImplicitArrow' premise (Type.Effect1' (Type.Effects' []) body) -> go used vars (premise : premises) body
      Type.ImplicitArrow' premise body -> go used vars (premise : premises) body
      _ -> Given name (reverse vars) (reverse premises) typ scope

-- | Only matching candidates participate in shadowing. Repeated namespace
-- aliases identify the same dictionary and do not create ambiguity.
resolve :: (Var v) => [Given v loc] -> Type v loc -> Either (ResolveError v loc) (ResolutionTree v loc)
resolve = resolveWith defaultLimits

defaultLimits :: Limits
defaultLimits = Limits 50 10000

-- | A search limit is inconclusive, so it cannot be treated as a failed
-- candidate when deciding that another candidate is the unique winner.
resolveWith :: (Var v) => Limits -> [Given v loc] -> Type v loc -> Either (ResolveError v loc) (ResolutionTree v loc)
resolveWith limits pool = searchIndex limits (indexGivens pool)

newtype Index v loc = Index (Map (Maybe TypeReference) (Map Scope (Map (GivenName v) (Given v loc))))

-- A named head survives every substitution. Variable-headed applications
-- and other shapes must still be matched structurally at every goal.
headRef :: Type v loc -> Maybe TypeReference
headRef (Type.App' f _) = headRef f
headRef (Type.Ref' r) = Just r
headRef _ = Nothing

indexGivens :: (Var v) => [Given v loc] -> Index v loc
indexGivens pool =
  Index $
    Map.fromListWith
      (Map.unionWith Map.union)
      [ (headRef (givenConclusion g), Map.singleton (givenScope g) (Map.singleton (givenName g) g))
      | g <- candidates
      ]
  where
    candidates = Map.elems (Map.fromListWith deeperGiven [(givenName g, g) | g <- pool])
    deeperGiven g h = if givenScope g >= givenScope h then g else h

-- The shared namespace contains only Global references. Source bindings
-- and parameters are Local, so identities cannot overlap across the indexes.
resolveIn :: (Var v) => Index v loc -> [Given v loc] -> Type v loc -> Either (ResolveError v loc) (ResolutionTree v loc)
resolveIn (Index ambient) lexical =
  let Index local = indexGivens lexical
   in searchIndex defaultLimits (Index (Map.unionWith (Map.unionWith Map.union) local ambient))

searchIndex :: forall v loc. (Var v) => Limits -> Index v loc -> Type v loc -> Either (ResolveError v loc) (ResolutionTree v loc)
searchIndex limits (Index index) goal = join (evalStateT (search [] goal) 0)
  where
    bucket key = Map.findWithDefault Map.empty key index
    scopes goal = map (Map.elems . snd) . Map.toDescList $ case headRef goal of
      Nothing -> bucket Nothing
      key -> Map.unionWith Map.union (bucket key) (bucket Nothing)
    search :: [Type v loc] -> Type v loc -> StateT Int (Either (ResolveError v loc)) (Either (ResolveError v loc) (ResolutionTree v loc))
    search ancestors goal
      | not (withinGoalSize 4096 goal) = throwError (SearchLimit (reverse ancestors))
      | goal `elem` ancestors = pure (Left (NoGiven goal))
      | length ancestors > depthLimit limits = throwError (SearchLimit (reverse (goal : ancestors)))
      | otherwise = searchScopes ancestors goal (scopes goal)

    searchScopes _ goal [] = pure (Left (NoGiven goal))
    searchScopes ancestors goal (scope : rest) = do
      attempts <- for scope \given -> (given,) <$> attempt (goal : ancestors) goal given
      case filter viable attempts of
        [] -> searchScopes ancestors goal rest
        candidates -> select (goal : ancestors) goal candidates

    viable (_, Left NoGiven {}) = False
    viable _ = True

    -- Stop the entire search immediately on exhaustion, including while
    -- ranking overlapping patterns. A partial result cannot prove uniqueness.
    charge :: [Type v loc] -> StateT Int (Either (ResolveError v loc)) ()
    charge ancestors = do
      work <- get
      when (work >= workLimit limits) (throwError (SearchLimit (reverse ancestors)))
      put (work + 1)

    attempt ancestors goal given = do
      charge ancestors
      case instantiate goal given of
        Nothing -> pure (Left (NoGiven goal))
        Just premises -> do
          children <- runExceptT (traverse (premise ancestors) premises)
          pure (ResolutionTree (givenName given) goal <$> (children >>= sequence))

    -- An ambiguous prerequisite keeps the candidate in contention. Continue
    -- checking its other prerequisites: a missing one rules it out entirely.
    -- Only a winning candidate can surface its prerequisite's ambiguity.
    premise ancestors goal = ExceptT do
      result <- search ancestors goal
      pure case result of
        Left e@NoGiven {} -> Left e
        _ -> Right result

    select ancestors goal candidates = do
      -- Every rigid match equals the goal. Otherwise keep just the maximal
      -- patterns, grouping equivalent ones so a large tie costs linear work.
      winners <-
        if all (null . givenTyVars . fst) candidates
          then pure candidates
          else do
            groups <- foldM (flip (insertMaximal ancestors)) [] candidates
            pure (sortOn (givenName . fst) (concatMap toList groups))
      pure case winners of
        [] -> Left (NoGiven goal)
        [(_, result)] -> result
        (g, _) : gs -> Left (Ambiguous goal (givenName g :| map (givenName . fst) gs))

    insertMaximal _ candidate [] = pure [candidate :| []]
    insertMaximal ancestors candidate@(g, _) groups@(group@((h, _) :| _) : rest) = do
      charge ancestors
      case (matches g h, matches h g) of
        (True, True) -> pure ((candidate :| toList group) : rest)
        (True, False) -> pure groups
        (False, True) -> insertMaximal ancestors candidate rest
        (False, False) -> (group :) <$> insertMaximal ancestors candidate rest

-- Compare unspecialized conclusions. A target quantifier must never collide
-- with a rigid variable in the other pattern, even when their names coincide.
matches :: (Var v) => Given v loc -> Given v loc -> Bool
matches candidate target =
  let patternType = givenConclusion candidate
      targetType = givenConclusion target
      used = ABT.freeVars patternType <> ABT.freeVars targetType
      freshen seen v = let v' = Var.freshIn seen v in (Set.insert v' seen, (v, ABT.var v'))
      (_, renaming) = mapAccumL freshen used (givenTyVars target)
   in isJust (matchType (Set.fromList (givenTyVars candidate)) patternType (ABT.substsInheritAnnotation renaming targetType))

-- | A depth bound alone does not bound goals such as C a -> C (Pair a a).
-- Stop after a bounded traversal, before matching or reporting the growing goal.
withinGoalSize :: forall v loc. Int -> Type v loc -> Bool
withinGoalSize budget goal = isJust (execStateT (walk goal) budget)
  where
    walk :: Type v loc -> StateT Int Maybe ()
    walk term = do
      remaining <- get
      guard (remaining > 0)
      put (remaining - 1)
      traverse_ walk (ABT.out term)

-- | Freshen candidate variables away from the goal before substitution.
-- Every variable needed by a premise must be determined by head matching.
instantiate :: (Var v) => Type v loc -> Given v loc -> Maybe [Type v loc]
instantiate goal Given {givenTyVars, givenPremises, givenConclusion} = do
  let used = Set.fromList (givenTyVars <> concatMap ABT.allVars (goal : givenConclusion : givenPremises))
      freshen seen v = let v' = Var.freshIn seen v in (Set.insert v' seen, v')
      (_, fresh) = mapAccumL freshen used givenTyVars
      rename = ABT.substsInheritAnnotation (zip givenTyVars (map ABT.var fresh))
      conclusion = rename givenConclusion
      premises = map rename givenPremises
  substitution <- matchType (Set.fromList fresh) conclusion goal
  let needed = Set.fromList fresh `Set.intersection` Set.unions (map ABT.freeVars premises)
  guard (needed `Set.isSubsetOf` Map.keysSet substitution)
  pure (map (ABT.substsInheritAnnotation (Map.toList substitution)) premises)

-- | Instantiate only candidate variables. Goal variables remain rigid, even
-- when they have the same names as variables quantified by the candidate.
matchType :: forall v loc. (Var v) => Set v -> Type v loc -> Type v loc -> Maybe (Map v (Type v loc))
matchType flexible = go Set.empty Map.empty
  where
    go :: Set v -> Map v (Type v loc) -> Type v loc -> Type v loc -> Maybe (Map v (Type v loc))
    go bound substitution patternType target = case (ABT.out patternType, ABT.out target) of
      (ABT.Var v, _)
        | Set.member v flexible,
          Set.disjoint bound (ABT.freeVars target) ->
            case Map.lookup v substitution of
              Nothing -> Just (Map.insert v target substitution)
              Just previous -> substitution <$ guard (previous == target)
      (ABT.Var v, ABT.Var w) -> substitution <$ guard (v == w)
      (ABT.Tm f, ABT.Tm g)
        | (() <$ f) == (() <$ g) ->
            foldM (\s (p, t) -> go bound s p t) substitution (zip (toList f) (toList g))
      (ABT.Abs v p, ABT.Abs w t) ->
        let used =
              flexible
                <> Set.fromList (ABT.allVars patternType <> ABT.allVars target)
                <> Set.unions (map ABT.freeVars (Map.elems substitution))
            fresh = Var.freshIn used v
         in go (Set.insert fresh bound) substitution (ABT.rename v fresh p) (ABT.rename w fresh t)
      _ -> Nothing
