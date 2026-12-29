-- | Opt-in derived definitions for implicit elaboration. Installing these
-- definitions writes qualified types and requires readers that support them.
module Unison.Builtin.Implicits (summonDefinition, summonReference) where

import Data.Map.Strict qualified as Map
import Unison.Hashing.V2.Convert qualified as Hashing
import Unison.Reference (Id)
import Unison.Symbol (Symbol)
import Unison.Term (Term)
import Unison.Term qualified as Term
import Unison.Type (Type)
import Unison.Type qualified as Type
import Unison.Var qualified as Var

-- | Summon is ordinary identity code with a qualified signature. Its stored
-- type participates in hashing, so it differs from explicit identity without
-- adding an intrinsic runtime operation.
summonDefinition :: a -> (Symbol, a, Term Symbol a, Type Symbol a)
summonDefinition ann =
  let name = Var.named "summon"
      parameter = Var.named "dictionary"
      variable = Var.named "a"
      typ = Type.var ann variable
   in (name, ann, Term.lam ann (ann, parameter) (Term.var ann parameter), Type.forAll ann variable (Type.implicitArrow ann typ typ))

summonReference :: Id
summonReference =
  let (name, _, body, typ) = summonDefinition ()
      hashed = Hashing.crashOnHashingWarning (Hashing.hashTermComponents (Map.singleton name (body, typ, ())))
   in case Map.lookup name hashed of
        Just (ref, _, _, _) -> ref
        Nothing -> error "summon definition is missing from its hashed component"
