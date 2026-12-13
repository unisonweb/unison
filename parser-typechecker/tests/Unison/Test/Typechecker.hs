{-# LANGUAGE OverloadedStrings #-}

module Unison.Test.Typechecker where

import EasyTest
import Unison.Result qualified as Result
import Unison.Symbol (Symbol (..))
import Unison.Test.Common qualified as Common
import Unison.Type qualified as Type
import Unison.Typechecker qualified as Typechecker
import Unison.Typechecker.Context qualified as Context
import Unison.Var qualified as Var

test :: Test ()
test =
  scope "typechecker" $
    tests
      [ scope "isSubtype" isSubtypeTest,
        aliasCoverageTest,
        aliasCoverageRejectsTest,
        aliasCoverageLazyTest
      ]

isSubtypeTest :: Test ()
isSubtypeTest =
  let symbol i n = Symbol i (Var.User n)
      forAll v t = Type.forAll () v t
      var v = Type.var () v

      a = symbol 0 "a"
      a_ i = symbol i "a"
      lhs = forAll a (var a) -- ∀a. a
      rhs_ i = var (a_ i) -- a_i
   in -- check that `∀a. a <: a_i` (used to fail for i = 2, 3)
      tests [expectSubtype lhs (rhs_ i) | i <- [0 .. 5]]
  where
    expectSubtype t1 t2 =
      scope
        ("isSubtype (" <> show t1 <> ") (" <> show t2 <> ")")
        (expect $ Typechecker.isSubtype t1 t2)

-- Exercise coverage through the public file-checking path. These cases must
-- typecheck, rather than merely avoid throwing in one internal traversal.
aliasCoverageTest :: Test ()
aliasCoverageTest =
  scope "aliasCoverage" . tests $
    [ scope label $ case Common.parseAndSynthesizeAsFile [] "alias-coverage.u" (unlines source) of
        Result.Result _ (Just (Right _)) -> ok
        Result.Result notes _ -> crash (show notes)
    | (label, source) <-
        [ ( "ability-row-alias",
            [ "structural ability Read where read : Nat",
              "type alias Effects = {Read}",
              "handler : Request {Effects} Nat -> Nat",
              "handler = cases",
              "  { Read.read -> k } -> 1",
              "  { result } -> result"
            ]
          ),
          ( "boolean-alias",
            [ "type alias Flag = Boolean",
              "f : Flag -> Nat",
              "f = cases",
              "  true -> 1",
              "  false -> 0"
            ]
          ),
          ( "record-projection",
            [ "type alias Point = {x: Nat, y: Nat}",
              "getX : Point -> Nat",
              "getX p = p@x",
              "result = getX {x: 20, y: 22}"
            ]
          ),
          ( "record-pattern",
            [ "type alias Point = {x: Nat, y: Nat}",
              "sumPoint : Point -> Nat",
              "sumPoint = cases {x: x, y: y} -> x + y",
              "result = sumPoint {x: 20, y: 22}"
            ]
          ),
          ( "nested-record",
            [ "type alias Flag = {value: Boolean}",
              "type alias Outer = {inner: Flag}",
              "f : Outer -> Nat",
              "f = cases",
              "  {inner: {value: true}} -> 1",
              "  {inner: {value: false}} -> 0"
            ]
          ),
          ( "list-alias",
            [ "type alias Nats = [Nat]",
              "f : Nats -> Nat",
              "f = cases",
              "  [] -> 0",
              "  x +: _ -> x"
            ]
          ),
          ( "record-in-constructor",
            [ "type alias Flag = {value: Boolean}",
              "structural type Box = Box Flag",
              "f : Box -> Nat",
              "f = cases",
              "  Box.Box {value: true} -> 1",
              "  Box.Box {value: false} -> 0"
            ]
          ),
          ( "record-in-list",
            [ "type alias Flag = {value: Boolean}",
              "f : [Flag] -> Nat",
              "f = cases",
              "  [] -> 0",
              "  {value: true} +: _ -> 1",
              "  {value: false} +: _ -> 2"
            ]
          ),
          ( "polymorphic-record-field",
            [ "type alias Poly = {identity: forall a. a -> a}",
              "poly : Poly",
              "poly = {identity: x -> x}",
              "result = (poly@identity 42, poly@identity \"text\")"
            ]
          ),
          ( "parameterized-record-alias",
            [ "type alias Field a = {value: a}",
              "f : Field Boolean -> Nat",
              "f = cases",
              "  {value: true} -> 1",
              "  {value: false} -> 0"
            ]
          )
        ]
    ]

aliasCoverageRejectsTest :: Test ()
aliasCoverageRejectsTest =
  scope "aliasCoverageRejects" . tests $
    [ scope label $ case Common.parseAndSynthesizeAsFile [] "alias-coverage.u" (unlines source) of
        Result.Result notes (Just (Left _)) -> expect (any (expected redundant) notes)
        Result.Result notes _ -> crash (show notes)
    | (label, redundant, source) <-
        [ ( "missing-boolean-case",
            False,
            [ "type alias Flag = Boolean",
              "f : Flag -> Nat",
              "f = cases true -> 1"
            ]
          ),
          ( "missing-record-case",
            False,
            [ "type alias Flag = {value: Boolean}",
              "f : Flag -> Nat",
              "f = cases {value: true} -> 1"
            ]
          ),
          ( "redundant-record-case",
            True,
            [ "type alias Flag = {value: Boolean}",
              "f : Flag -> Nat",
              "f = cases",
              "  {value: _} -> 1",
              "  {value: false} -> 0"
            ]
          ),
          ( "missing-nested-constructor-case",
            False,
            [ "type alias Flag = {value: Boolean}",
              "structural type Box = Box Flag",
              "f : Box -> Nat",
              "f = cases Box.Box {value: true} -> 1"
            ]
          ),
          ( "missing-list-case",
            False,
            [ "type alias Nats = [Nat]",
              "f : Nats -> Nat",
              "f = cases [] -> 0"
            ]
          )
        ]
    ]
  where
    expected redundant = \case
      Result.TypeError (Context.ErrorNote (Context.RedundantPattern _) _) -> redundant
      Result.TypeError (Context.ErrorNote (Context.UncoveredPatterns _ _) _) -> not redundant
      _ -> False

-- The source and its stored types are linear in this chain. Coverage of a
-- wildcard must not first expand the exponentially large nested record tree.
aliasCoverageLazyTest :: Test ()
aliasCoverageLazyTest = scope "aliasCoverageLazy" $
  case Common.parseAndSynthesizeAsFile [] "alias-coverage-lazy.u" (unlines source) of
    Result.Result _ (Just (Right _)) -> ok
    Result.Result notes _ -> crash (show notes)
  where
    source =
      ["type alias Level0 = Boolean"]
        <> [ "type alias Level" <> show i <> " = ({left: Level" <> show (i - 1) <> ", right: Level" <> show (i - 1) <> "})"
           | i <- [1 .. 24 :: Int]
           ]
        <> ["f : Level24 -> Nat", "f = cases _ -> 1"]
