-- (the argument lists are fixed by each lambda's arity)
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns -Wno-incomplete-patterns #-}

-- | The higher-order operations on packed numeric arrays
-- (docs/design/numeric.md), as intermediate code: each checks its
-- arguments with one foreign call, then runs its generic loop, a builtin
-- that calls the user's function once per element and calls itself.
--
-- These loops are the definition every faster path is checked against
-- (docs/design/numerics/plan.md, M2): @reduce@ and @scan@ follow the
-- orders numeric.md defines for every function, not only the ones a
-- kernel is written for.
--
-- The loops are written with a small builder ('B'), which numbers the
-- variables and the indirect lets of a lambda as it goes.
module Unison.Runtime.Builtin.Numeric
  ( numericBuiltins,
  )
where

import Control.Monad (foldM, replicateM)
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
import Unison.Util.Text qualified as Util.Text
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

-- | A primitive operation. (Bound as a value, as the ANF of ordinary code
-- binds the result of an inlined builtin; only literals are bound unboxed.)
prim :: POp -> [Symbol] -> B Symbol
prim op args = bind \v -> TLetD v BX (TPrm op args)

-- | A comparison, which yields a (boxed) Boolean.
cmp :: POp -> [Symbol] -> B Symbol
cmp op args = bind \v -> TLetD v BX (TPrm op args)

-- | A foreign call.
fop :: ForeignFunc -> [Symbol] -> B Symbol
fop f args = bind \v -> TLetD v BX (TFOp f args)

nat :: Word64 -> B Symbol
nat w = bind \v -> TLetD v UN (TLit (N w))

text :: Text -> B Symbol
text t = bind \v -> TLetD v BX (TLit (T (Util.Text.fromText t)))

-- | A call of a function value, not in tail position.
call :: Symbol -> [Symbol] -> B Symbol
call f args = do
  s <- get
  put s {bsInd = bsInd s + 1}
  bind \v -> TLet (Indirect (bsInd s)) v BX (TApp (FVar f) args)

-- | A call of a builtin, not in tail position.
callB :: Text -> [Symbol] -> B Symbol
callB name args = do
  s <- get
  put s {bsInd = bsInd s + 1}
  bind \v -> TLet (Indirect (bsInd s)) v BX (TApp (FComb (Builtin name)) args)

-- | A tail call of a builtin.
tailB :: Text -> [Symbol] -> B T
tailB name args = pure (TApp (FComb (Builtin name)) args)

-- | A tail call of a function value.
tailF :: Symbol -> [Symbol] -> B T
tailF f args = pure (TApp (FVar f) args)

ret :: Symbol -> B T
ret = pure . TVar

unit :: B T
unit = pure (TCon Ty.unitRef 0 [])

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

inc, dec :: Symbol -> B Symbol
inc x = prim INCN [x]
dec x = prim DECN [x]

add :: Symbol -> Symbol -> B Symbol
add x y = prim ADDN [x, y]

addK :: Symbol -> Word64 -> B Symbol
addK x k = nat k >>= add x

-- | Element @i@ of an array, unchecked.
rd :: Symbol -> Symbol -> B Symbol
rd arr i = fop MutablePrimitiveArray_internal_read [arr, i]

-- | Writes element @i@ of an array, unchecked.
wr :: Symbol -> Symbol -> Symbol -> B ()
wr arr i x = () <$ fop MutablePrimitiveArray_internal_write [arr, i, x]

-- | Checks the arguments of an operation, raising if they are out of range
-- or overlap wrongly; the first argument is the operation's name.
check :: ForeignFunc -> Text -> [Symbol] -> B ()
check f name args = do
  n <- text name
  () <$ fop f (n : args)

mpa :: Text -> Text
mpa = ("MutablePrimitiveArray." <>)

loopName :: Text -> Text
loopName op = mpa ("internal." <> op <> ".loop")

numericBuiltins :: [(Text, SuperNormal Reference Symbol)]
numericBuiltins =
  [ (mpa "map", mapE),
    (loopName "map", mapL),
    (mpa "zipWith", zipWithE),
    (loopName "zipWith", zipWithL),
    (mpa "zipWith3", zipWith3E),
    (loopName "zipWith3", zipWith3L),
    (mpa "filter", filterE),
    (loopName "filter", filterL),
    (mpa "filter.indices", filterIndicesE),
    (loopName "filter.indices", filterIndicesL),
    (mpa "foldLeft", foldLeftE),
    (loopName "foldLeft", foldLeftL),
    (mpa "reduce", reduceE),
    (loopName "reduce.rounds", reduceRounds),
    (loopName "reduce.down", reduceDown),
    (loopName "reduce.tree", reduceTree),
    (mpa "scan", scanE),
    (loopName "scan", scanL),
    (loopName "scan.tail", scanTail),
    (mpa "convolve", convolveE),
    (loopName "convolve", convolveL),
    (loopName "convolve.taps", convolveTaps),
    (mpa "scatterWith", scatterWithE),
    (loopName "scatterWith", scatterWithL),
    ("Loop.run", loopRunE),
    ("Loop.internal.drive", loopDrive)
  ]

-- map f dst dOff src sOff len
mapE, mapL :: SuperNormal Reference Symbol
mapE = lam 6 \[f, dst, d, src, s, n] -> do
  -- checks the arguments too
  done <- fop MutablePrimitiveArray_internal_kernel_map [f, dst, d, src, s, n]
  -- the generic loop does what the kernel didn't
  rest <- prim DRPN [n, done]
  ifZero rest unit do
    d' <- add d done
    s' <- add s done
    tailB (loopName "map") [f, dst, d', src, s', rest]
mapL = lam 6 \[f, dst, d, src, s, n] ->
  ifZero n unit do
    x <- rd src s
    y <- call f [x]
    wr dst d y
    d' <- inc d
    s' <- inc s
    n' <- dec n
    tailB (loopName "map") [f, dst, d', src, s', n']

-- zipWith f dst dOff a aOff b bOff len
zipWithE, zipWithL :: SuperNormal Reference Symbol
zipWithE = lam 8 \[f, dst, d, a, ao, b, bo, n] -> do
  -- checks the arguments too
  done <- fop MutablePrimitiveArray_internal_kernel_zipWith [f, dst, d, a, ao, b, bo, n]
  rest <- prim DRPN [n, done]
  ifZero rest unit do
    d' <- add d done
    ao' <- add ao done
    bo' <- add bo done
    tailB (loopName "zipWith") [f, dst, d', a, ao', b, bo', rest]
zipWithL = lam 8 \[f, dst, d, a, ao, b, bo, n] ->
  ifZero n unit do
    x <- rd a ao
    y <- rd b bo
    z <- call f [x, y]
    wr dst d z
    d' <- inc d
    ao' <- inc ao
    bo' <- inc bo
    n' <- dec n
    tailB (loopName "zipWith") [f, dst, d', a, ao', b, bo', n']

-- zipWith3 f dst dOff a aOff b bOff c cOff len
zipWith3E, zipWith3L :: SuperNormal Reference Symbol
zipWith3E = lam 10 \[f, dst, d, a, ao, b, bo, c, co, n] -> do
  -- checks the arguments too
  done <- fop MutablePrimitiveArray_internal_kernel_zipWith3 [f, dst, d, a, ao, b, bo, c, co, n]
  rest <- prim DRPN [n, done]
  ifZero rest unit do
    d' <- add d done
    ao' <- add ao done
    bo' <- add bo done
    co' <- add co done
    tailB (loopName "zipWith3") [f, dst, d', a, ao', b, bo', c, co', rest]
zipWith3L = lam 10 \[f, dst, d, a, ao, b, bo, c, co, n] ->
  ifZero n unit do
    x <- rd a ao
    y <- rd b bo
    z <- rd c co
    r <- call f [x, y, z]
    wr dst d r
    d' <- inc d
    ao' <- inc ao
    bo' <- inc bo
    co' <- inc co
    n' <- dec n
    tailB (loopName "zipWith3") [f, dst, d', a, ao', b, bo', c, co', n']

-- filter p dst dOff src sOff len: the count written
filterE, filterL :: SuperNormal Reference Symbol
filterE = lam 6 \[p, dst, d, src, s, n] -> do
  -- checks the arguments too
  r <- fop MutablePrimitiveArray_internal_kernel_filter [p, dst, d, src, s, n]
  v <- var
  generic <- block do
    k <- nat 0
    tailB (loopName "filter") [p, dst, d, src, s, n, k]
  pure $
    TMatch r . MatchDataCover Ty.optionalRef $
      mapFromList
        [ (fromIntegral Ty.someId, ([BX], TAbs v (TVar v))),
          (fromIntegral Ty.noneId, ([], generic))
        ]
-- loop p dst d src s n k: k written so far, the next at d
filterL = lam 7 \[p, dst, d, src, s, n, k] ->
  ifZero n (ret k) do
    x <- rd src s
    b <- call p [x]
    s' <- inc s
    n' <- dec n
    ifTrue
      b
      ( do
          wr dst d x
          d' <- inc d
          k' <- inc k
          tailB (loopName "filter") [p, dst, d', src, s', n', k']
      )
      (tailB (loopName "filter") [p, dst, d, src, s', n', k])

-- filter.indices p dst dOff src sOff len: the count written
filterIndicesE, filterIndicesL :: SuperNormal Reference Symbol
filterIndicesE = lam 6 \[p, dst, d, src, s, n] -> do
  check MutablePrimitiveArray_internal_check_filterIndices (mpa "filter.indices") [dst, d, src, s, n]
  zero <- nat 0
  tailB (loopName "filter.indices") [p, dst, d, src, s, n, zero, zero]
-- loop p dst d src s n i k: i the index of src[s] relative to sOff
filterIndicesL = lam 8 \[p, dst, d, src, s, n, i, k] ->
  ifZero n (ret k) do
    x <- rd src s
    b <- call p [x]
    s' <- inc s
    n' <- dec n
    i' <- inc i
    ifTrue
      b
      ( do
          wr dst d i
          d' <- inc d
          k' <- inc k
          tailB (loopName "filter.indices") [p, dst, d', src, s', n', i', k']
      )
      (tailB (loopName "filter.indices") [p, dst, d, src, s', n', i', k])

-- foldLeft z f src sOff len
foldLeftE, foldLeftL :: SuperNormal Reference Symbol
foldLeftE = lam 5 \[z, f, src, s, n] -> do
  check MutablePrimitiveArray_internal_check_slice (mpa "foldLeft") [src, s, n]
  tailB (loopName "foldLeft") [z, f, src, s, n]
foldLeftL = lam 5 \[acc, f, src, s, n] ->
  ifZero n (ret acc) do
    x <- rd src s
    acc' <- call f [acc, x]
    s' <- inc s
    n' <- dec n
    tailB (loopName "foldLeft") [acc', f, src, s', n']

-- reduce z f src sOff len, in the order of numeric.md's "The order of
-- reduce": eight lane accumulators, rounds of tree(16), a step-down
-- through tree(8) .. tree(1), the lanes combined in a fixed tree, then the
-- last elements one at a time. Lane j of tree(k, i) only reads elements
-- i + j + 8m, so each lane is computed on its own.
--
-- The accumulators live in a scratch array of the source's kind, not in
-- eight arguments: with eight more arguments the loops crashed under the
-- JIT's register workers (2026-11-29, see docs/design/numerics/plan.md).
reduceE, reduceRounds, reduceDown, reduceTree :: SuperNormal Reference Symbol
reduceE = lam 5 \[z, f, src, s, n] -> do
  -- checks the arguments too
  r <- fop MutablePrimitiveArray_internal_kernel_reduce [z, f, src, s, n]
  v <- var
  generic <- block do
    eight <- nat 8
    acc <- fop MutablePrimitiveArray_internal_newLike [src, eight]
    zero <- nat 0
    _ <- fop MutablePrimitiveArray_fill [acc, zero, eight, z]
    tailB (loopName "reduce.rounds") [f, acc, src, s, n]
  pure $
    TMatch r . MatchDataCover Ty.optionalRef $
      mapFromList
        [ (fromIntegral Ty.someId, ([BX], TAbs v (TVar v))),
          (fromIntegral Ty.noneId, ([], generic))
        ]
-- rounds f acc src i n: while 128 elements remain
reduceRounds = lam 5 \[f, acc, src, i, n] -> do
  c <- nat 128
  lt <- cmp LESN [n, c]
  ifTrue
    lt
    ( do
        sixteen <- nat 16
        tailB (loopName "reduce.down") [f, acc, src, i, n, sixteen]
    )
    ( do
        sixteen <- nat 16
        lanes f acc src sixteen i
        i' <- addK i 128
        n' <- prim SUBN [n, c]
        tailB (loopName "reduce.rounds") [f, acc, src, i', n']
    )
-- down f acc src i n k: for k = 8, 4, 2, 1, a round of tree(k) if 8k
-- elements remain; then the lanes, then the last elements
reduceDown = lam 6 \[f, acc, src, i, n, k0] -> do
  k <- prim SHRN =<< sequence [pure k0, nat 1]
  ifZero
    k
    ( do
        -- s = f(f(f(a0, a4), f(a2, a6)), f(f(a1, a5), f(a3, a7)))
        as <- mapM (\j -> nat j >>= rd acc) [0 .. 7]
        let [a0, a1, a2, a3, a4, a5, a6, a7] = as
        x04 <- call f [a0, a4]
        x26 <- call f [a2, a6]
        x15 <- call f [a1, a5]
        x37 <- call f [a3, a7]
        l <- call f [x04, x26]
        r <- call f [x15, x37]
        sacc <- call f [l, r]
        tailB (loopName "foldLeft") [sacc, f, src, i, n]
    )
    ( do
        three <- nat 3
        c <- prim SHLN [k, three]
        lt <- cmp LESN [n, c]
        ifTrue
          lt
          (tailB (loopName "reduce.down") [f, acc, src, i, n, k])
          ( do
              lanes f acc src k i
              i' <- add i c
              n' <- prim SUBN [n, c]
              tailB (loopName "reduce.down") [f, acc, src, i', n', k]
          )
    )
-- tree f src k p: lane value of tree(k) at element p; tree(1, p) = x[p],
-- tree(2k, p) = f(tree(k, p), tree(k, p + 8k))
reduceTree = lam 4 \[f, src, k, p] -> do
  one <- nat 1
  isOne <- cmp EQLN [k, one]
  ifTrue
    isOne
    (rd src p >>= ret)
    ( do
        h <- prim SHRN [k, one]
        two <- nat 2
        off <- prim SHLN [k, two]
        p' <- add p off
        x <- callB (loopName "reduce.tree") [f, src, h, p]
        y <- callB (loopName "reduce.tree") [f, src, h, p']
        tailF f [x, y]
    )

-- acc[j] = f(acc[j], tree(k, i + j)) for each lane j
lanes :: Symbol -> Symbol -> Symbol -> Symbol -> Symbol -> B ()
lanes f acc src k i =
  mapM_
    ( \j -> do
        p <- if j == 0 then pure i else addK i j
        t <- callB (loopName "reduce.tree") [f, src, k, p]
        jv <- nat j
        a <- rd acc jv
        a' <- call f [a, t]
        wr acc jv a'
    )
    [0 :: Word64 .. 7]

-- scan z f dst dOff src sOff len, in the order of numeric.md's "The order
-- of scan": each block of 8 scanned by a three-step tree, then joined to
-- the running value c; the last elements serially.
scanE, scanL, scanTail :: SuperNormal Reference Symbol
scanE = lam 7 \[z, f, dst, d, src, s, n] -> do
  -- checks the arguments too
  done <- fop MutablePrimitiveArray_internal_kernel_scan [z, f, dst, d, src, s, n]
  ifTrue done unit (tailB (loopName "scan") [z, f, dst, d, src, s, n])
-- loop c f dst d src s n
scanL = lam 7 \[c, f, dst, d, src, s, n] -> do
  eight <- nat 8
  lt <- cmp LESN [n, eight]
  ifTrue
    lt
    (tailB (loopName "scan.tail") [c, f, dst, d, src, s, n])
    ( do
        -- the block, read whole before anything is written
        p0 <- mapM (\j -> (if j == 0 then pure s else addK s j) >>= rd src) [0 .. 7 :: Word64]
        let step ps js from = do
              let pick j
                    | j `elem` js = call f [ps !! from j, ps !! j]
                    | otherwise = pure (ps !! j)
              mapM pick [0 .. 7]
        -- lanes 1, 3, 5, 7 combine their left neighbour
        p1 <- step p0 [1, 3, 5, 7] (subtract 1)
        -- lanes 2, 3 combine lane 1; lanes 6, 7 combine lane 5
        p2 <- step p1 [2, 3, 6, 7] (\j -> if j < 4 then 1 else 5)
        -- lanes 4 .. 7 combine lane 3
        p3 <- step p2 [4, 5, 6, 7] (const 3)
        outs <- mapM (\x -> call f [c, x]) p3
        _ <-
          foldM
            ( \j o -> do
                dj <- if j == 0 then pure d else addK d j
                wr dst dj o
                pure (j + 1)
            )
            (0 :: Word64)
            outs
        d' <- add d eight
        s' <- add s eight
        n' <- prim SUBN [n, eight]
        tailB (loopName "scan") [outs !! 7, f, dst, d', src, s', n']
    )
-- tail c f dst d src s n: c = f(c, x[s]), written at d
scanTail = lam 7 \[c, f, dst, d, src, s, n] ->
  ifZero n unit do
    x <- rd src s
    c' <- call f [c, x]
    wr dst d c'
    d' <- inc d
    s' <- inc s
    n' <- dec n
    tailB (loopName "scan.tail") [c', f, dst, d', src, s', n']

-- convolve step z dst dOff kernel kOff kLen x xOff len
convolveE, convolveL, convolveTaps :: SuperNormal Reference Symbol
convolveE = lam 10 \[st, z, dst, d, kern, ko, kl, x, xo, n] -> do
  -- checks the arguments too
  done <- fop MutablePrimitiveArray_internal_kernel_convolve [st, z, dst, d, kern, ko, kl, x, xo, n]
  rest <- prim DRPN [n, done]
  ifZero rest unit do
    d' <- add d done
    xo' <- add xo done
    tailB (loopName "convolve") [st, z, dst, d', kern, ko, kl, x, xo', rest]
-- loop: dst[d] = taps z kOff xOff kLen, for each output
convolveL = lam 10 \[st, z, dst, d, kern, ko, kl, x, xo, n] ->
  ifZero n unit do
    r <- callB (loopName "convolve.taps") [st, z, kern, ko, x, xo, kl]
    wr dst d r
    d' <- inc d
    xo' <- inc xo
    n' <- dec n
    tailB (loopName "convolve") [st, z, dst, d', kern, ko, kl, x, xo', n']
-- taps step acc kern kp x xp t: the step through the t remaining taps
convolveTaps = lam 7 \[st, acc, kern, kp, x, xp, t] ->
  ifZero t (ret acc) do
    kv <- rd kern kp
    xv <- rd x xp
    acc' <- call st [acc, kv, xv]
    kp' <- inc kp
    xp' <- inc xp
    t' <- dec t
    tailB (loopName "convolve.taps") [st, acc', kern, kp', x, xp', t']

-- scatterWith f dst dOff dLen src sOff index iOff len
scatterWithE, scatterWithL :: SuperNormal Reference Symbol
scatterWithE = lam 9 \[f, dst, d, dl, src, s, ix, io, n] -> do
  -- checks the arguments too
  done <- fop MutablePrimitiveArray_internal_kernel_scatterWith [f, dst, d, dl, src, s, ix, io, n]
  ifTrue done unit (tailB (loopName "scatterWith") [f, dst, d, src, s, ix, io, n])
-- loop f dst dOff src s index i n: dst[dOff + j] = f dst[dOff + j] src[s]
scatterWithL = lam 8 \[f, dst, d, src, s, ix, io, n] ->
  ifZero n unit do
    j <- rd ix io
    dj <- add d j
    old <- rd dst dj
    v <- rd src s
    new <- call f [old, v]
    wr dst dj new
    s' <- inc s
    io' <- inc io
    n' <- dec n
    tailB (loopName "scatterWith") [f, dst, d, src, s', ix, io', n']

-- Loop.run l: the generic path (Unison.Runtime.Loop) runs the graph in
-- Haskell, and stops each time it needs a function applied; this code
-- applies it and resumes the run with the result.
loopRunE, loopDrive :: SuperNormal Reference Symbol
loopRunE = lam 1 \[l] -> do
  -- the commonest graphs are done in this one call
  -- (Unison.Runtime.Loop.Fast); the rest start a run and step it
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
