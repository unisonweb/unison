{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The functions given to loops, in the form the loops' planner reads
-- (Unison.Runtime.Machine.loopFunction, docs/design/numerics/loops-plan.md,
-- "Functions in the planner's form"): each function here doesn't plan as
-- its own code, so a loop of it ran on the generic path, and plans once
-- the partial evaluator has unfolded the functions it calls. The last
-- ones don't plan either way, and must be left as they are.
module Unison.Test.Runtime.LoopFunctions (test) where

import Data.Maybe (isJust)
import EasyTest
import Unison.Reference (Reference, Reference' (Builtin))
import Unison.Runtime.Machine (defaultKnownLimits, runKnown)
import Unison.Runtime.PrimitiveArray.Lambda (VShape (..), WTy (..), lambdaTypedR, normal)
import Unison.Runtime.Stack (Val)
import Unison.Test.Runtime.Specialize (fun, load)

h10, closureInside, powerOf5, compose, inc, dbl, factOf, textual, plain :: Reference
h10 = Builtin "test.h10"
closureInside = Builtin "test.closureInside"
powerOf5 = Builtin "test.powerOf5"
compose = Builtin "test.compose"
inc = Builtin "test.inc"
dbl = Builtin "test.dbl"
factOf = Builtin "test.factOf"
textual = Builtin "test.textual"
plain = Builtin "test.plain"

defs :: [(Reference, String)]
defs =
  [ -- helpers nested ten calls deep: the planner follows eight
    ( h10,
      "x -> let\n  h1 y = ##Nat.+ y 1\n"
        ++ concat ["  h" ++ show n ++ " y = ##Nat.+ (h" ++ show (n - 1) ++ " y) 1\n" | n <- [2 .. 10 :: Int]]
        ++ "  h10 x"
    ),
    -- a closure made for each element and given to a helper
    (closureInside, "x -> let\n  apply2 f z = f (f z)\n  apply2 (y -> ##Nat.+ y x) x"),
    -- a recursion on a number the code names: five multiplications
    ( powerOf5,
      "x -> let\n\
      \  power n y = match n with\n\
      \    0 -> 1\n\
      \    _ -> ##Nat.* y (power (##Nat.sub n 1) y)\n\
      \  power 5 x"
    ),
    (inc, "x -> ##Nat.+ x 1"),
    (dbl, "x -> ##Nat.* x 2"),
    (compose, "f g x -> g (f x)"),
    -- a recursion on the element: a loop, which no plan is
    ( factOf,
      "x -> let\n\
      \  fact n = match n with\n\
      \    0 -> 1\n\
      \    _ -> ##Nat.* n (fact (##Nat.sub n 1))\n\
      \  fact x"
    ),
    (textual, "x -> ##Text.size (##Nat.toText x)"),
    (plain, "x -> ##Nat.+ (##Nat.* x 3) 1")
  ]

test :: Test ()
test = scope "loopfunctions" $ do
  cc <- io (load defs)
  let nat = [VWord (Just WNat)]
      plans f = isJust <$> lambdaTypedR nat f
      -- whether the function plans as it is, and in the planner's form
      both :: IO Val -> IO (Bool, Bool)
      both mk = do
        f <- mk
        (,) <$> plans f <*> (normal f >>= plans)
      expectBoth name mk want =
        scope name $
          io (both mk) >>= \got ->
            if got == want then ok else crash ("plans as it is, and in the planner's form: " ++ show got ++ ", expected " ++ show want)
      composed = do
        c <- fun cc compose
        i <- fun cc inc
        d <- fun cc dbl
        runKnown cc defaultKnownLimits c [i, d] >>= maybe (fail "compose: no closure") pure
  tests
    [ expectBoth "a function of primitives plans either way" (fun cc plain) (True, True),
      expectBoth "helpers ten calls deep" (fun cc h10) (False, True),
      expectBoth "a closure made inside the function" (fun cc closureInside) (False, True),
      expectBoth "a recursion on a known number" (fun cc powerOf5) (False, True),
      expectBoth "a composition of two functions" composed (False, True),
      expectBoth "a recursion on the element is left alone" (fun cc factOf) (False, False),
      expectBoth "a function of text is left alone" (fun cc textual) (False, False)
    ]
