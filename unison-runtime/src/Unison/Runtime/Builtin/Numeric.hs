-- (the argument lists are fixed by each lambda's arity)
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns -Wno-incomplete-patterns #-}

-- | @Loop.run@ (unison-runtime/src/Unison/Runtime/Loop/README.md) as intermediate code: it
-- asks the runtime for the run's result, and applies the functions the
-- generic path ("Unison.Runtime.Loop") stops for.
--
-- (The higher-order operations on packed arrays, @map@ to @scatterWith@,
-- were builtins written here the same way, each a generic loop calling
-- the user's function once per element. Loops replaced them.)
--
-- The code is written with a small builder ('B'), which numbers the
-- variables and the indirect lets of a lambda as it goes.
module Unison.Runtime.Builtin.Numeric
  ( numericBuiltins,
  )
where

import Control.Monad (replicateM)
import Control.Monad.State.Strict (State, evalState, get, modify', put)
import Data.Text (Text)
import Data.Word (Word16, Word64)
import Unison.ABT.Normalized (pattern TAbs, pattern TAbss)
import Unison.Reference (Reference, pattern Builtin)
import Unison.Runtime.ANF
import Unison.Runtime.Builtin.Decls qualified as Ty
import Unison.Runtime.Foreign.Function.Type (ForeignFunc (..))
import Unison.Symbol (Symbol)
import Unison.Type qualified as Type
import Unison.Util.EnumContainers (mapFromList)
import Unison.Var qualified as Var

type T = ANormal Reference Symbol

data BS = BS
  { -- the next variable number
    bsNext :: !Word64,
    -- the next indirect let number
    bsInd :: !Word16,
    -- the lets of the current block, innermost first
    bsBinds :: [T -> T]
  }

type B = State BS

var :: B Symbol
var = do
  s <- get
  put s {bsNext = bsNext s + 1}
  pure (Var.freshenId (bsNext s) (Var.typed Var.ANFBlank))

bind :: (Symbol -> T -> T) -> B Symbol
bind f = do
  v <- var
  modify' \s -> s {bsBinds = f v : bsBinds s}
  pure v

-- | A block of lets ending in a term, in the current numbering.
block :: B T -> B T
block m = do
  saved <- bsBinds <$> get
  modify' \s -> s {bsBinds = []}
  t <- m
  bs <- bsBinds <$> get
  modify' \s -> s {bsBinds = saved}
  pure (foldl (\acc f -> f acc) t bs)

-- | A lambda of @n@ arguments.
lam :: Int -> ([Symbol] -> B T) -> SuperNormal Reference Symbol
lam n body = evalState go (BS 1 1 [])
  where
    go = do
      vs <- replicateM n var
      Lambda (replicate n BX) . TAbss vs <$> block (body vs)

-- | A comparison, which yields a (boxed) Boolean.
cmp :: POp -> [Symbol] -> B Symbol
cmp op args = bind \v -> TLetD v BX (TPrm op args)

-- | A foreign call.
fop :: ForeignFunc -> [Symbol] -> B Symbol
fop f args = bind \v -> TLetD v BX (TFOp f args)

nat :: Word64 -> B Symbol
nat w = bind \v -> TLetD v UN (TLit (N w))

-- | A call of a function value, not in tail position.
call :: Symbol -> [Symbol] -> B Symbol
call f args = do
  s <- get
  put s {bsInd = bsInd s + 1}
  bind \v -> TLet (Indirect (bsInd s)) v BX (TApp (FVar f) args)

-- | A tail call of a builtin.
tailB :: Text -> [Symbol] -> B T
tailB name args = pure (TApp (FComb (Builtin name)) args)

ret :: Symbol -> B T
ret = pure . TVar

-- | Branch on whether a Nat is zero. (Arguments arrive boxed, and an
-- integral match wants an unboxed variable, so this compares instead.)
ifZero :: Symbol -> B T -> B T -> B T
ifZero n z nz = do
  zero <- nat 0
  b <- cmp EQLN [n, zero]
  ifTrue b z nz

-- | Branch on a Boolean.
ifTrue :: Symbol -> B T -> B T -> B T
ifTrue b t f = do
  t' <- block t
  f' <- block f
  pure (TMatch b (MatchDataCover Type.booleanRef (mapFromList [(0, ([], f')), (1, ([], t'))])))

numericBuiltins :: [(Text, SuperNormal Reference Symbol)]
numericBuiltins =
  [ ("Loop.runOptional", loopRunOptionalE),
    ("Loop.Sink.run", loopRunE),
    ("Loop.internal.drive", loopDrive),
    ("Loop.flatMap", loopFlatMapE)
  ]

-- Loop.flatMap f l: f is applied here, once, to a node that stands for each
-- slot's value, and the loop it gives is what is under every slot of l
loopFlatMapE :: SuperNormal Reference Symbol
loopFlatMapE = lam 2 \[f, l] -> do
  p <- fop Loop_internal_placeholder []
  b <- call f [p]
  fop Loop_internal_flatMap [p, b, l] >>= ret

-- Loop.Sink.run l: the generic path (Unison.Runtime.Loop) runs the graph in
-- Haskell, and stops each time it needs a function applied; this code
-- applies it and resumes the run with the result.
loopRunE, loopRunOptionalE, loopDrive :: SuperNormal Reference Symbol
-- Loop.runOptional l: the run of the sink valueOptional l, whose result is
-- the scalar's slot as an Optional
loopRunOptionalE = lam 1 \[l] -> do
  s <- fop Loop_Sink_valueOptional [l]
  tailB "Loop.Sink.run" [s]
loopRunE = lam 1 \[l] -> do
  -- the commonest graphs are done in this one call
  -- (Unison.Runtime.Loop.wholeDone); the rest start a run and step it
  done <- fop Loop_internal_fast [l]
  v <- var
  steps <- block do
    r <- fop Loop_internal_start [l]
    -- the first step's argument is not used
    u <- bind \w -> TLetD w BX (TCon Ty.unitRef 0 [])
    tailB "Loop.internal.drive" [r, u]
  pure $
    TMatch done . MatchDataCover Ty.optionalRef $
      mapFromList
        [ (fromIntegral Ty.someId, ([BX], TAbs v (TVar v))),
          (fromIntegral Ty.noneId, ([], steps))
        ]
-- drive r v: steps the run with v, the last function's result
loopDrive = lam 2 \[r, v] -> do
  k <- fop Loop_internal_step [r, v]
  -- 0 when the run has finished; then this gives its result
  ifZero k (fop Loop_internal_function [r] >>= ret) do
    f <- fop Loop_internal_function [r]
    zero <- nat 0
    a <- fop Loop_internal_argument [r, zero]
    one <- nat 1
    isOne <- cmp EQLN [k, one]
    ifTrue
      isOne
      ( do
          y <- call f [a]
          tailB "Loop.internal.drive" [r, y]
      )
      ( do
          b <- fop Loop_internal_argument [r, one]
          y <- call f [a, b]
          tailB "Loop.internal.drive" [r, y]
      )
