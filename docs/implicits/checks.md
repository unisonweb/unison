# Reproducing the resolver checks

[Review results](review.md) · [Resolution rules](resolution.md)

Run these programs from a checkout containing the [shared namespace index](https://github.com/unisonweb/unison/pull/6298) and its dependencies. The guide itself branches from trunk. The programs require the compiler stack. Build with `stack build --fast --test --no-run-tests` first.

## Ranking reference

Save the following as `/tmp/Ranking.hs` and run these commands at the repository root.

```sh
stack exec -- ghc -O0 -package unison-parser-typechecker /tmp/Ranking.hs -o /tmp/ranking
/tmp/ranking
```

The program checks 23,166 ordered triples of candidate patterns against an independent relation on three-slot types. It compares all pairs to compute the maximal set and checks the actual result, including the exact list of competing identities. It stops at the first disagreement or prints the count. It covers repeated variables, constants and rigid names. It does not model prerequisites, scope or quantified subterms.

```haskell
{-# LANGUAGE OverloadedStrings #-}

import Control.Monad
import Data.Foldable (toList)
import Data.List (nub, permutations, sort)
import qualified Data.Text as T
import qualified Unison.Reference as R
import Unison.Symbol (Symbol)
import qualified Unison.Type as Ty
import Unison.Typechecker.GivenResolver
import qualified Unison.Var as V

data Slot = N | Lit | Rigid | X | Y | Z deriving (Eq, Ord, Show)

rigid s = elem s [N, Lit, Rigid]

-- Coverage requires the same constants and repeated-variable equalities.
-- This reference uses no part of the resolver to decide which patterns win.
covers p q =
  and [not (rigid a) || a == b | (a, b) <- zip p q]
    && and [a /= a' || b == b' | (a, b) <- zip p q, (a', b') <- zip p q]

beats p q = covers q p && not (covers p q)

slot s = case s of
  N -> Ty.builtin () "Nat"
  Lit -> Ty.builtin () "Text"
  Rigid -> Ty.var () (V.named "a")
  _ -> Ty.var () (var s)

var X = V.named "a"
var Y = V.named "b"
var Z = V.named "c"
var _ = error "invalid variable"

triple :: [Slot] -> Ty.Type Symbol ()
triple = foldl (Ty.app ()) (Ty.builtin () "Triple") . map slot

name i = Global (R.Builtin (T.pack (show i)))

dict i p = Given (name i) (nub [var s | s <- p, not (rigid s)]) [] (triple p) Ambient

choose 0 _ = [[]]
choose _ [] = []
choose n (h : t) = map (h :) (choose (n - 1) t) ++ choose n t

check goal patterns = do
  let entries = zip [1 :: Int ..] patterns
      expected = sort [name i | (i, p) <- entries, not (any (\(_, q) -> beats q p) entries)]
      actual = case resolve [dict i p | (i, p) <- entries] (triple goal) of
        Left (Ambiguous _ xs) -> toList xs
        Right tree -> [resolvedGiven tree]
        Left _ -> []
  unless (expected == actual) $ error (show (goal, entries, expected, actual))

-- Enumerate matching patterns up to renaming. A declaration cannot use
-- "a" as both rigid and quantified. Distinct declarations can reuse it.
main = do
  let pools =
        [ (goal, ordered)
        | goal <- sequence (replicate 3 [N, Lit, Rigid]),
          let patterns = filter (\p -> covers p goal && not (elem Rigid p && elem X p)) (sequence (replicate 3 [N, Lit, Rigid, X, Y, Z])),
          let reps = [p | p <- patterns, let vs = nub (filter (not . rigid) p), vs == take (length vs) (if elem Rigid p then [Y, Z] else [X, Y, Z])],
          ps <- choose 3 reps,
          ordered <- permutations ps
        ]
  mapM_ (uncurry check) pools
  print (length pools)
```

## Candidate pools and repeated goals

Save the following as `/tmp/Timing.hs` and run it in the same checkout.

```sh
stack exec -- ghc -O0 -package unison-parser-typechecker /tmp/Timing.hs -o /tmp/timing
/tmp/timing
```

Each pool row prints its kind, size, answer count and median CPU time. The sentinel −1 denotes a search limit. For the repeated case, each trial includes building the index. The shared case varies a nonmatching binding at every site.

```haskell
{-# LANGUAGE OverloadedStrings #-}

import Control.Exception (evaluate)
import Control.Monad
import Data.List (sort)
import qualified Data.Text as T
import System.CPUTime
import System.Mem
import Text.Printf
import qualified Unison.Reference as R
import Unison.Symbol (Symbol)
import qualified Unison.Type as Ty
import Unison.Typechecker.GivenResolver
import qualified Unison.Var as V

nat = Ty.builtin () "Nat" :: Ty.Type Symbol ()

dict i t = Given (Global (R.Builtin (T.pack (show i)))) [] [] t Ambient

{-# NOINLINE run #-}
run (family, pool) salt = case resolve (make family salt : pool) nat of
  Right _ -> 1
  Left (Ambiguous _ xs) -> length xs
  Left (SearchLimit _) -> -1
  _ -> error "unexpected result"

-- Give each candidate a distinct identity, even when the types tie.
make family i = case family of
  "poly" -> let v = V.named "a" in (dict i (Ty.var () v)) {givenTyVars = [v]}
  _ -> dict i nat

{-# NOINLINE runShared #-}
runShared ns salt = case resolveIn ns [dict salt (Ty.builtin () "Boolean")] nat of
  Right _ -> 1 :: Int
  _ -> error "unexpected repeated-goal result"

main = do
  forM_ [("unique", [100, 1000, 5000, 10000, 10001 :: Int]), ("tie", [100, 200, 400, 800, 10000]), ("poly", [100, 200, 400, 800, 5000, 5001])] $ \(s, sizes) -> forM_ sizes $ \n -> do
    let pool = (s, [if s == "unique" then dict i (Ty.builtin () "Text") else make s i | i <- [1 .. n - 1]])
    r <- evaluate (run pool (0 :: Int))
    ts <-
      forM
        [-1, -2 .. -5 :: Int]
        ( \k -> do
            performGC
            t <- getCPUTime
            z <- evaluate (run pool k)
            end <- getCPUTime
            unless (z == r) (fail "inconsistent result")
            pure (fromIntegral (end - t) / 1e9 :: Double)
        )
    printf "%s %d %d %.3f ms\n" (s :: String) n r (sort ts !! 2)

  let pool = ("unique", [dict i (Ty.builtin () "Text") | i <- [1 .. 1000 :: Int]])
  ts <-
    forM
      [1 .. 5 :: Int]
      ( \k -> do
          performGC
          t <- getCPUTime
          z <- evaluate (sum [run pool (negate (k * 20 + j)) | j <- [1 .. 20]])
          end <- getCPUTime
          unless (z == 20) (fail "repeated goals incorrect")
          pure (fromIntegral (end - t) / 1e9 :: Double)
      )
  printf "20 repeated goals with 1000 unrelated %0.3f ms\n" (sort ts !! 2)

  tsShared <-
    forM
      [1 .. 5 :: Int]
      ( \k -> do
          performGC
          t <- getCPUTime
          let ns = indexGivens (dict (-k) nat : snd pool)
          z <- evaluate (sum [runShared ns (negate (k * 20 + j)) | j <- [1 .. 20]])
          end <- getCPUTime
          unless (z == 20) (fail "repeated goals incorrect")
          pure (fromIntegral (end - t) / 1e9 :: Double)
      )
  printf "20 repeated goals sharing 1000 unrelated %0.3f ms\n" (sort tsShared !! 2)
```
