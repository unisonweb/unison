-- | Intermediate representation of a proto-expansion (prototype/tlm):
-- a `meta.Term meta.TermF` value decoded from a notation handler's
-- result, before splice references are replaced by the client terms
-- they denote and the result is converted to an ordinary
-- 'Unison.Term.Term'.
--
-- This mirrors the ABT structure of §5.4 of Omar & Aldrich (2018),
-- including the splice-reference form `spliced[m;n;τ]` carrying a
-- body segment (two code-point offsets, end-exclusive) and an
-- expected type.
module Unison.Syntax.LiteralProto
  ( ProtoTerm (..),
    ProtoABT (..),
    ProtoF (..),
    ProtoLit (..),
    ProtoMatchCase (..),
    ProtoPat (..),
    protoFreeVars,
    protoSplices,
    protoPatSplices,
    protoTermPatSplices,
  )
where

import Data.Int (Int64)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Word (Word64)
import Unison.ConstructorReference (GConstructorReference)
import Unison.Pattern (SeqOp)
import Unison.Reference (Reference)
import Unison.Referent (Referent)
import Unison.Type (Type)
import Unison.Util.Bytes qualified as Bytes

-- | A proto-term with annotations @a@ (unit at decode time).
data ProtoTerm v a = ProtoTerm
  { protoOut :: ProtoABT v a
  }
  deriving (Show, Eq, Ord)

data ProtoABT v a
  = PVar v
  | PAbs v (ProtoTerm v a)
  | PCycle (ProtoTerm v a)
  | PTm (ProtoF v a)
  deriving (Show, Eq, Ord)

data ProtoF v a
  = PApp (ProtoTerm v a) (ProtoTerm v a)
  | PLam (ProtoTerm v a)
  | PLet (ProtoTerm v a) (ProtoTerm v a)
  | PLetRec [ProtoTerm v a] (ProtoTerm v a)
  | PIf (ProtoTerm v a) (ProtoTerm v a) (ProtoTerm v a)
  | PMatch (ProtoTerm v a) [ProtoMatchCase v a]
  | PHandle (ProtoTerm v a) (ProtoTerm v a)
  | PAnn (ProtoTerm v a) (Type v a)
  | PRef Reference
  | PConstructor (GConstructorReference Reference)
  | PRequest (GConstructorReference Reference)
  | PLit ProtoLit
  | PList [ProtoTerm v a]
  | PTermLink Referent
  | PTypeLink Reference
  | -- | @spliced[m;n;τ]@: body segment @(start, end)@ in code points,
    -- end-exclusive, and the expected type τ.
    PSpliced (Int, Int) (Type v a)
  deriving (Show, Eq, Ord)

-- | Literal payloads, mirroring the literal constructors of
-- 'Unison.Term.F'.
data ProtoLit
  = PNat Word64
  | PInt Int64
  | PFloat Double
  | PBoolean Bool
  | PText Text
  | PChar Char
  | PBytes Bytes.Bytes
  deriving (Show, Eq, Ord)

data ProtoMatchCase v a = ProtoMatchCase
  { -- | The case pattern. `meta.Pattern` variable patterns carry no
    -- variable name (a PR #6251 limitation), so pattern-bound
    -- variables are not recognised by 'protoFreeVarsCase'.
    protoCasePattern :: ProtoPat v a,
    protoCaseGuard :: Maybe (ProtoTerm v a),
    protoCaseBody :: ProtoTerm v a
  }
  deriving (Show, Eq, Ord)

-- | A proto-pattern, mirroring `meta.Pattern` plus pattern splice
-- references `splicedp[m;n;τ]` (stage 3, Q52). Variable and
-- as-patterns carry no name, matching the pinned `meta` encoding;
-- validation rejects them outside spliced subpatterns (Q72).
data ProtoPat v a
  = PPUnbound
  | PPVar Text
  | PPBoolean Bool
  | PPInt Int64
  | PPNat Word64
  | PPFloat Double
  | PPText Text
  | PPChar Char
  | PPBytes Bytes.Bytes
  | PPConstructor (GConstructorReference Reference) [ProtoPat v a]
  | PPAs Text (ProtoPat v a)
  | PPEffectPure (ProtoPat v a)
  | PPEffectBind (GConstructorReference Reference) [ProtoPat v a] (ProtoPat v a)
  | PPRecord [(Text, ProtoPat v a)]
  | PPSequenceLiteral [ProtoPat v a]
  | PPSequenceOp (ProtoPat v a) SeqOp (ProtoPat v a)
  | PPSpliced (Int, Int) (Type v a)
  deriving (Show, Eq, Ord)

-- | Free variables of a proto-term, with `PAbs` binders and match
-- pattern variables bound in guards and bodies. `PCycle` bodies keep
-- their free variables, mirroring ABT cycle semantics where the
-- cycle is bound by an enclosing letrec outside this traversal.
protoFreeVars :: (Ord v) => ProtoTerm v a -> Set v
protoFreeVars (ProtoTerm out) = case out of
  PVar v -> Set.singleton v
  PAbs v body -> Set.delete v (protoFreeVars body)
  PCycle body -> protoFreeVars body
  PTm f -> protoFreeVarsF f

protoFreeVarsF :: (Ord v) => ProtoF v a -> Set v
protoFreeVarsF = \case
  PApp f x -> protoFreeVars f `Set.union` protoFreeVars x
  PLam body -> protoFreeVars body
  PLet bnd body -> protoFreeVars bnd `Set.union` protoFreeVars body
  PLetRec bs body -> (Set.unions (map protoFreeVars bs) `Set.union` protoFreeVars body)
  PIf c t e -> protoFreeVars c `Set.union` (protoFreeVars t `Set.union` protoFreeVars e)
  PMatch scrut cases ->
    protoFreeVars scrut `Set.union` Set.unions (map protoFreeVarsCase cases)
  PHandle h body -> protoFreeVars h `Set.union` protoFreeVars body
  PAnn tm _ty -> protoFreeVars tm
  PRef _ -> Set.empty
  PConstructor _ -> Set.empty
  PRequest _ -> Set.empty
  PLit _ -> Set.empty
  PList xs -> Set.unions (map protoFreeVars xs)
  PTermLink _ -> Set.empty
  PTypeLink _ -> Set.empty
  PSpliced _ _ty -> Set.empty

protoFreeVarsCase :: (Ord v) => ProtoMatchCase v a -> Set v
protoFreeVarsCase (ProtoMatchCase _pat guard body) =
  maybe Set.empty protoFreeVars guard `Set.union` protoFreeVars body

-- | All splice references in a proto-term, in traversal order, as
-- @(segment, expected type)@ pairs.
protoSplices :: ProtoTerm v a -> [((Int, Int), Type v a)]
protoSplices (ProtoTerm out) = case out of
  PVar _ -> []
  PAbs _ body -> protoSplices body
  PCycle body -> protoSplices body
  PTm f -> protoSplicesF f

protoSplicesF :: ProtoF v a -> [((Int, Int), Type v a)]
protoSplicesF = \case
  PApp f x -> protoSplices f ++ protoSplices x
  PLam body -> protoSplices body
  PLet bnd body -> protoSplices bnd ++ protoSplices body
  PLetRec bs body -> concatMap protoSplices bs ++ protoSplices body
  PIf c t e -> protoSplices c ++ protoSplices t ++ protoSplices e
  PMatch scrut cases ->
    protoSplices scrut
      ++ concatMap (\c -> maybe [] protoSplices c.protoCaseGuard ++ protoSplices c.protoCaseBody) cases
  PHandle h body -> protoSplices h ++ protoSplices body
  PAnn tm _ty -> protoSplices tm
  PList xs -> concatMap protoSplices xs
  PSpliced seg ty -> [(seg, ty)]
  _ -> []

-- | All splice references in a proto-pattern, in traversal order.
protoPatSplices :: ProtoPat v a -> [((Int, Int), Type v a)]
protoPatSplices = \case
  PPSpliced seg ty -> [(seg, ty)]
  PPConstructor _ pats -> concatMap protoPatSplices pats
  PPAs _ p -> protoPatSplices p
  PPEffectPure p -> protoPatSplices p
  PPEffectBind _ pats k -> concatMap protoPatSplices pats ++ protoPatSplices k
  PPRecord fields -> concatMap (protoPatSplices . snd) fields
  PPSequenceLiteral pats -> concatMap protoPatSplices pats
  PPSequenceOp l _op r -> protoPatSplices l ++ protoPatSplices r
  _ -> []

-- | Splice references occurring in the patterns of match cases
-- inside a proto-term (pattern splices, as opposed to the
-- expression splices collected by 'protoSplices').
protoTermPatSplices :: ProtoTerm v a -> [((Int, Int), Type v a)]
protoTermPatSplices (ProtoTerm out) = case out of
  PVar _ -> []
  PAbs _ body -> protoTermPatSplices body
  PCycle body -> protoTermPatSplices body
  PTm f -> protoTermPatSplicesF f

protoTermPatSplicesF :: ProtoF v a -> [((Int, Int), Type v a)]
protoTermPatSplicesF = \case
  PApp f x -> protoTermPatSplices f ++ protoTermPatSplices x
  PLam body -> protoTermPatSplices body
  PLet bnd body -> protoTermPatSplices bnd ++ protoTermPatSplices body
  PLetRec bs body -> concatMap protoTermPatSplices bs ++ protoTermPatSplices body
  PIf c t e -> protoTermPatSplices c ++ protoTermPatSplices t ++ protoTermPatSplices e
  PMatch scrut cases ->
    protoTermPatSplices scrut
      ++ concatMap (\c -> protoPatSplices c.protoCasePattern ++ maybe [] protoTermPatSplices c.protoCaseGuard ++ protoTermPatSplices c.protoCaseBody) cases
  PHandle h body -> protoTermPatSplices h ++ protoTermPatSplices body
  PAnn tm _ty -> protoTermPatSplices tm
  PList xs -> concatMap protoTermPatSplices xs
  _ -> []
