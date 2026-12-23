module Unison.PatternMatchCoverage.NormalizedConstraints
  ( NormalizedConstraints (..),
    VarInfo (..),
    VarConstraints (..),
    EffectInfo (..),
    markDirty,
    emptyNormalizedConstraints,
    updateF,
    ConstraintUpdate (..),
    expectCanon,
    declVar,
    prettyNormalizedConstraints,
    prettyDnf,
  )
where

import Data.Functor.Compose
import Data.Map qualified as Map
import Data.Sequence (pattern Empty)
import Data.Set qualified as Set
import Unison.ConstructorReference (ConstructorReference)
import Unison.PatternMatchCoverage.Class (Pmc (..))
import Unison.PatternMatchCoverage.Constraint
import Unison.PatternMatchCoverage.EffectHandler
import Unison.PatternMatchCoverage.IntervalSet (IntervalSet)
import Unison.PatternMatchCoverage.IntervalSet qualified as IntervalSet
import Unison.PatternMatchCoverage.PmLit qualified as PmLit
import Unison.PatternMatchCoverage.Pretty
import Unison.PatternMatchCoverage.UFMap (UFMap)
import Unison.PatternMatchCoverage.UFMap qualified as UFMap
import Unison.Prelude
import Unison.PrettyPrintEnv qualified as PPE
import Unison.Syntax.TypePrinter qualified as TypePrinter
import Unison.Type (Type, booleanRef, bytesRef, charRef, effectRef, floatRef, intRef, listRef, natRef, textRef, unforall, pattern App', pattern Apps', pattern Record', pattern Ref')
import Unison.Util.Bytes (Bytes)
import Unison.Util.Pretty
import Unison.Var (Var)

-- | Normalized refinement types (fig 6)
--
-- Each variable may be associated with a number of constraints
-- represented by 'VarInfo'. A 'NormalizedConstraints' is conceptually
-- the conjunction of all constraints in the map. Disjunction is
-- represented by passing a Set of NormalizedConstraints. So, the
-- constraints are normalized into disjunctive normal form and each
-- @NormalizedConstraints@ is a DNF term.
--
-- Additionally, the following invariants are enforced (Section 3.4)
--
-- * Mutual compatibility: No two constraints should conflict with
-- each other.
--
-- * Inhabitation: There must be at least one value that inhabits each
-- refinement type. (N.B. We don't truly know if a type is inhabited,
-- see 'inhabited' in "Unison.PatternMatchCoverage.Solve" for
-- details. However, the refinement type is inhabited as far as our
-- inhabitation checker is concerned.)
--
-- These invariants ensure that each term in our DNF has at least one
-- solution, and it is easy to expand and print these solutions.
data NormalizedConstraints vt v loc = NormalizedConstraints
  { -- | Constraints keyed by the variable they constrain. Equality
    -- constraints are handled by 'UFMap'.
    constraintMap :: UFMap v (VarInfo vt v loc),
    -- | dirty variables are ones that must be checked for inhabitance
    dirtySet :: Set v,
    -- | Branch-local GADT type-index equations accumulated by the positive
    -- constructor constraints in this state: a (rigid) index variable mapped to
    -- the type a matched constructor pins it to. Two constructors pinning the
    -- same index to definitely-different types make the state uninhabited (see
    -- the DK indexed-types paper's `⊥`), which is what lets coverage drop
    -- impossible cross-argument combinations. Empty for non-GADT matches.
    typeRefinements :: Map vt (Type vt loc)
  }
  deriving stock (Eq, Ord, Show)

-- | Mark a variable as requiring a new test for inhabitation.
markDirty ::
  (Ord v) =>
  v ->
  NormalizedConstraints vt v loc ->
  NormalizedConstraints vt v loc
markDirty k nc@NormalizedConstraints {dirtySet} =
  nc {dirtySet = Set.insert k dirtySet}

emptyNormalizedConstraints :: (Ord v) => NormalizedConstraints vt v loc
emptyNormalizedConstraints =
  NormalizedConstraints
    { constraintMap = UFMap.empty,
      dirtySet = mempty,
      typeRefinements = Map.empty
    }

-- | Lookup the canonical value of @v@ from the constraint map. Throws
-- an error if the variable is not in the map.
expectCanon ::
  forall vt v loc.
  (Var v) =>
  v ->
  NormalizedConstraints vt v loc ->
  (v, VarInfo vt v loc, NormalizedConstraints vt v loc)
expectCanon k nc =
  let ((v, vi), nc') = updateF k (\v vi -> ((v, vi), Ignore)) nc
   in (v, vi, nc')

-- | Alter a constraint, marks var as dirty if updated
alterF ::
  forall vt v loc f.
  (Var v, Functor f) =>
  v ->
  f (ConstraintUpdate (VarInfo vt v loc)) ->
  (v -> VarInfo vt v loc -> f (ConstraintUpdate (VarInfo vt v loc))) ->
  NormalizedConstraints vt v loc ->
  f (NormalizedConstraints vt v loc)
alterF v nothing just nc =
  (\(f, x) -> f nc {constraintMap = x})
    <$> getCompose
      ( UFMap.alterF
          v
          nothing'
          just'
          (constraintMap nc)
      )
  where
    just' canonK eqClassSize vi =
      fmap (UFMap.Canonical eqClassSize) $
        Compose $
          just canonK vi <&> \case
            Ignore -> (id, vi)
            Update vi -> (markDirty canonK, vi)
    nothing' =
      Compose $
        nothing <&> \case
          Ignore -> (id, Nothing)
          Update x -> (markDirty v, Just x)
{-# INLINE alterF #-}

-- | Generic function to lookup or alter constraints in the constraint
-- map. Throws an error if the variable is not in the map.
updateF ::
  forall vt v loc f.
  (Var v, Functor f) =>
  -- | variable to lookup
  v ->
  -- | update function
  (v -> VarInfo vt v loc -> f (ConstraintUpdate (VarInfo vt v loc))) ->
  -- | constraint map
  NormalizedConstraints vt v loc ->
  f (NormalizedConstraints vt v loc)
updateF v just nc =
  alterF v nothing just nc
  where
    nothing = error ("expected " <> show v <> " to be in UFMap")

data ConstraintUpdate a
  = Update a
  | Ignore
  deriving stock (Functor)

-- | Install a new variable into the constraint map. Throws an error
-- if the variable already exists in the map.
declVar ::
  forall vt v loc m.
  (Pmc vt v loc m) =>
  -- | new variable to install
  v ->
  -- | type of variable
  Type vt loc ->
  -- | modifier for the default var info of the given type
  (VarInfo vt v loc -> VarInfo vt v loc) ->
  -- | Normalized constraints to install the variable into
  NormalizedConstraints vt v loc ->
  m (NormalizedConstraints vt v loc)
declVar v t f nc@NormalizedConstraints {constraintMap} = do
  -- Classification must agree with constructor lookup, including for aliases
  -- of primitives, lists, and records. Expand only this variable's type head:
  -- recursively expanding unused fields can make small alias chains enormous.
  t <- expandTypeHead t
  let nothing =
        let !vi = f (mkVarInfo v t)
         in Just vi
      just _ _ _ = error ("attempted to declare: " <> show v <> " but it already exists")
  pure nc {constraintMap = UFMap.alter v nothing just constraintMap}

mkVarInfo :: forall vt v loc. v -> Type vt loc -> VarInfo vt v loc
mkVarInfo v t =
  VarInfo
    { vi_id = v,
      vi_typ = t,
      -- Classified under any leading foralls, as 'getConstructors' sees the
      -- type: a record field can have a polymorphic type (@b@ in
      -- @{a: 0, b: []}@ is @forall a. [a]@), and a list taken for a
      -- constructor here is a list root there.
      vi_con = case unforall t of
        Apps' (Ref' r) _ | r == effectRef -> Vc'Effect Nothing mempty
        -- A record is a product with exactly one constructor, so there is no
        -- negative information to track: the only thing we can learn is which
        -- variables stand for its fields.
        Record' _fb _fields -> Vc'Record Nothing
        App' (Ref' r) t
          | r == listRef -> Vc'ListRoot t Empty Empty (IntervalSet.singleton (0, maxBound))
        Ref' r
          | r == booleanRef -> Vc'Boolean Nothing mempty
          | r == intRef -> Vc'Int Nothing mempty
          | r == natRef -> Vc'Nat Nothing mempty
          | r == floatRef -> Vc'Float Nothing mempty
          | r == textRef -> Vc'Text Nothing mempty
          | r == charRef -> Vc'Char Nothing mempty
          | r == bytesRef -> Vc'Bytes Nothing mempty
        -- this may not be a constructor, but we won't be producing
        -- any constraints for it in that case anyway
        _ -> Vc'Constructor Nothing mempty,
      vi_eff = IsNotEffectful
    }

-- | Normalized constraints on a specific variable
data VarInfo vt v loc = VarInfo
  { vi_id :: v,
    vi_typ :: Type vt loc,
    vi_con :: VarConstraints vt v loc,
    vi_eff :: EffectInfo
  }
  deriving stock (Show, Eq, Ord, Generic)

-- | The constraints are different for different types, although most
-- of them take the form of an optional positive constraint and a set
-- of negative constraints.
data VarConstraints vt v loc
  = Vc'Constructor
      (Maybe (ConstructorReference, [(v, Type vt loc)]))
      (Set ConstructorReference)
  | Vc'Effect
      (Maybe (EffectHandler, [(v, Type vt loc)]))
      (Set EffectHandler)
  | -- | Records have a single constructor, so the only constraint we can
    -- carry is the positive one naming a variable per matched field. Fields
    -- the match hasn't mentioned are simply absent from the map.
    Vc'Record
      (Maybe (Map Text (v, Type vt loc)))
  | Vc'Boolean (Maybe Bool) (Set Bool)
  | Vc'Int (Maybe Int64) (Set Int64)
  | Vc'Nat (Maybe Word64) (Set Word64)
  | Vc'Float (Maybe Double) (Set Double)
  | Vc'Text (Maybe Text) (Set Text)
  | Vc'Char (Maybe Char) (Set Char)
  | Vc'Bytes (Maybe Bytes) (Set Bytes)
  | Vc'ListRoot
      -- | type of list elems
      (Type vt loc)
      -- | Positive constraint on cons elements
      (Seq v)
      -- | Positive constraint on snoc elements
      (Seq v)
      -- | positive constraint on input list size
      IntervalSet
  deriving stock (Show, Eq, Ord, Generic)

data EffectInfo
  = IsEffectful
  | IsNotEffectful
  deriving stock (Show, Eq, Ord)

prettyNormalizedConstraints :: forall vt v loc. (Var v, Var vt) => PPE.PrettyPrintEnv -> NormalizedConstraints vt v loc -> Pretty ColorText
prettyNormalizedConstraints ppe (NormalizedConstraints {constraintMap}) = sep " " ["⟨", pconstraints, "⟩"]
  where
    cls = UFMap.toClasses constraintMap

    pconstraints = sep ", " (prettyCon <$> cls)
    prettyCon (kcanon, ks, vi) =
      let posCon = fromMaybe [] $ case vi_con vi of
            Vc'Constructor pos _neg ->
              (\(datacon, convars) -> [PosCon kcanon datacon convars]) <$> pos
            Vc'Effect pos _neg ->
              (\(effectHandler, convars) -> [PosEffect kcanon effectHandler convars]) <$> pos
            Vc'Boolean pos _neg ->
              (\x -> [PosLit kcanon (PmLit.Boolean x)]) <$> pos
            Vc'Int pos _neg ->
              (\x -> [PosLit kcanon (PmLit.Int x)]) <$> pos
            Vc'Nat pos _neg ->
              (\x -> [PosLit kcanon (PmLit.Nat x)]) <$> pos
            Vc'Float pos _neg ->
              (\x -> [PosLit kcanon (PmLit.Float x)]) <$> pos
            Vc'Text pos _neg ->
              (\x -> [PosLit kcanon (PmLit.Text x)]) <$> pos
            Vc'Char pos _neg ->
              (\x -> [PosLit kcanon (PmLit.Char x)]) <$> pos
            Vc'Bytes pos _neg ->
              (\x -> [PosLit kcanon (PmLit.Bytes x)]) <$> pos
            Vc'Record pos ->
              (\fields -> [PosRecordLiteral kcanon fields]) <$> pos
            Vc'ListRoot _typ posCons posSnoc _iset ->
              let consConstraints = fmap (\(i, x) -> PosListHead kcanon i x) (zip [0 ..] (toList posCons))
                  snocConstraints = fmap (\(i, x) -> PosListTail kcanon i x) (zip [0 ..] (toList posSnoc))
               in Just (consConstraints ++ snocConstraints)
          negConK :: forall x. Set x -> (v -> x -> Constraint vt v loc) -> [Constraint vt v loc]
          negConK s f = foldr (\a b -> f kcanon a : b) [] s
          negCon = case vi_con vi of
            Vc'Constructor _pos neg -> negConK neg NegCon
            Vc'Effect _pos neg -> negConK neg NegEffect
            Vc'Boolean _pos neg -> negConK neg (\v a -> NegLit v (PmLit.Boolean a))
            Vc'Int _pos neg -> negConK neg (\v a -> NegLit v (PmLit.Int a))
            Vc'Nat _pos neg -> negConK neg (\v a -> NegLit v (PmLit.Nat a))
            Vc'Float _pos neg -> negConK neg (\v a -> NegLit v (PmLit.Float a))
            Vc'Text _pos neg -> negConK neg (\v a -> NegLit v (PmLit.Text a))
            Vc'Char _pos neg -> negConK neg (\v a -> NegLit v (PmLit.Char a))
            Vc'Bytes _pos neg -> negConK neg (\v a -> NegLit v (PmLit.Bytes a))
            -- Records have no negative constraints.
            Vc'Record _pos -> []
            Vc'ListRoot _typ _posCons _posSnoc iset -> [NegListInterval kcanon (IntervalSet.complement iset)]
          botCon = case vi_eff vi of
            IsNotEffectful -> []
            IsEffectful -> [Effectful kcanon]
       in sep " " $
            prettyVar kcanon
              : fmap prettyVar (Set.toList $ Set.delete kcanon ks)
              ++ [":", TypePrinter.pretty ppe (vi_typ vi)]
              ++ ["|"]
              ++ case posCon ++ negCon ++ botCon of
                [] -> ["∅"]
                _ -> [sep ", " $ fmap (prettyConstraint ppe) (posCon ++ negCon ++ botCon)]

prettyDnf :: (Var v, Var vt) => PPE.PrettyPrintEnv -> Set (NormalizedConstraints vt v loc) -> Pretty ColorText
prettyDnf ppe xs = sep " " ("{" : sep ", " (prettyNormalizedConstraints ppe <$> Set.toList xs) : ["}"])
