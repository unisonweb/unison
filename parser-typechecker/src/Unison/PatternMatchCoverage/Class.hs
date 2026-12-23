{-# LANGUAGE FunctionalDependencies #-}

module Unison.PatternMatchCoverage.Class
  ( Pmc (..),
    EnumeratedConstructors (..),
    traverseConstructorTypes,
  )
where

import Control.Monad.Fix (MonadFix)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import Unison.ConstructorReference (ConstructorReference)
import Unison.PatternMatchCoverage.ListPat (ListPat)
import Unison.PrettyPrintEnv (PrettyPrintEnv)
import Unison.Type (Type)
import Unison.Var (Var)

-- | A typeclass for the queries required to perform pattern match
-- coverage checking.
class (Ord loc, Var vt, Var v, MonadFix m) => Pmc vt v loc m | m -> vt v loc where
  -- | Expand aliases at the head, including beneath leading quantifiers.
  -- Nested fields are expanded only when coverage reaches them.
  expandTypeHead :: Type vt loc -> m (Type vt loc)

  -- | Get the constructors of a type
  getConstructors :: Type vt loc -> m (EnumeratedConstructors vt v loc)

  -- | Get the types of the arguments of a specific constructor
  getConstructorVarTypes :: Type vt loc -> ConstructorReference -> m [Type vt loc]

  -- | The GADT type-index equations implied by matching the given constructor
  -- against a value of the given type — the proposition the DK indexed-types
  -- paper attaches to a constructor via the asserting type @A ∧ P@, recovered
  -- here by unifying the constructor's result with the scrutinee's type. Each
  -- pair maps a (rigid) index variable to the type the constructor pins it to.
  -- Empty for ordinary (non-index-pinning) constructors.
  getConstructorIndexRefinements :: Type vt loc -> ConstructorReference -> m [(vt, Type vt loc)]

  -- | Get a fresh variable
  fresh :: m v

  getPrettyPrintEnv :: m PrettyPrintEnv

data EnumeratedConstructors vt v loc
  = ConstructorType [(v, ConstructorReference, Type vt loc)]
  | AbilityType (Type vt loc) (Map ConstructorReference (v, Type vt loc))
  | SequenceType [(ListPat, [Type vt loc])]
  | -- | A record is a product with a single constructor, whose argument types
    -- are the field types. Carrying the field names lets us name the variables
    -- we introduce for them.
    RecordType (Map Text (Type vt loc))
  | BooleanType
  | OtherType
  deriving stock (Show)

traverseConstructorTypes ::
  (Applicative f) =>
  (v -> ConstructorReference -> Type vt loc -> f (Type vt loc)) ->
  EnumeratedConstructors vt v loc ->
  f (EnumeratedConstructors vt v loc)
traverseConstructorTypes f = \case
  ConstructorType xs -> ConstructorType <$> traverse (\(a, b, c) -> (a,b,) <$> f a b c) xs
  AbilityType resultType m ->
    AbilityType resultType
      <$> Map.foldrWithKey
        ( \cr (v, t) b ->
            let t' = f v cr t
                newValue = (v,) <$> t'
             in Map.insert cr <$> newValue <*> b
        )
        (pure mempty)
        m
  SequenceType x -> pure (SequenceType x)
  RecordType x -> pure (RecordType x)
  BooleanType -> pure BooleanType
  OtherType -> pure OtherType
