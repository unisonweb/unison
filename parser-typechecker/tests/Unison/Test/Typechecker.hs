{-# LANGUAGE OverloadedStrings #-}

module Unison.Test.Typechecker where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import EasyTest
import Unison.Reference qualified as Reference
import Unison.Result qualified as Result
import Unison.Symbol (Symbol (..))
import Unison.Test.Common qualified as Common
import Unison.Type qualified as Type
import Unison.Typechecker qualified as Typechecker
import Unison.Typechecker.Context qualified as Context
import Unison.Typechecker.Variance qualified as Variance
import Unison.UnisonFile qualified as UF
import Unison.Var qualified as Var

test :: Test ()
test =
  scope "typechecker" $
    tests
      [ scope "isSubtype" isSubtypeTest,
        aliasCoverageTest,
        aliasCoverageRejectsTest,
        aliasCoverageLazyTest,
        aliasRowTransparencyTest,
        aliasRowExpansionLimitTest,
        aliasGadtIndexTest,
        aliasVarianceTest,
        aliasVarianceRowsTest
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
        <> ["structural type Box = Box Level24", "f : Box -> Nat", "f = cases Box.Box _ -> 1"]

-- Aliases retain their source identity while record width follows the expanded
-- signature. Opposite polarities must still agree about exact record shapes.
aliasRowTransparencyTest :: Test ()
aliasRowTransparencyTest =
  scope "aliasRowTransparency" . tests $
    [ scope label $ case Common.parseAndSynthesizeAsFile [] "alias-rows.u" source of
        Result.Result _ (Just (Right file)) | succeeds -> do
          let aliases = Set.fromList [Reference.fromId ref | (ref, _) <- Map.elems (UF.typeAliasesId' file)]
              signatures = [typ | group <- UF.topLevelComponents' file, (v, _, _, typ) <- group, v == Var.named "f"]
          expect (not (null signatures))
          expect (all (not . Set.null . Set.intersection aliases . Type.dependencies) signatures)
        Result.Result notes (Just (Left _)) | not succeeds -> expect (any recordError notes)
        Result.Result notes _ -> crash (show notes)
    | (label, succeeds, source) <-
        [ ("wide-argument", True, "type alias Point = {x: Nat}\nf : Point -> Nat\nf p = p@x\nresult = f {x: 1, y: 2}"),
          ("same-shape-input-output", False, "type alias Point = {x: Nat}\nf : Point -> Point\nf p = p\nresult = f {x: 1, y: 2}"),
          ("positive-result", False, "type alias Point = {x: Nat}\nf : Nat -> Point\nf n = {x: n, y: 2}"),
          ("missing-field", False, "type alias Point = {x: Nat}\nf : Point -> Nat\nf p = p@y"),
          ("higher-order-polarity", False, "type alias Point = {x: Nat}\nf : (Point -> Nat) -> Nat\nf k = k {x: 1, y: 2}"),
          ("local-reuse", True, "type alias Point = {x: Nat}\nf : Point -> Nat\nf p = p@x\ng = f\nresult = g {x: 1, y: 2}"),
          ("recursive-signature", True, "type alias Point = {x: Nat}\nf : Point -> Nat\nf p = if true then p@x else f p\nresult = f {x: 1, y: 2}"),
          ("parameterized-alias", True, "type alias Field a = {value: a}\nf : Field Nat -> Nat\nf p = p@value\nresult = f {value: 1, extra: 2}"),
          ("nested-negative-record", True, "type alias Inner = {x: Nat}\ntype alias Outer = {inner: Inner}\nf : Outer -> Nat\nf p = p@inner@x\nresult = f {inner: {x: 1, y: 2}, extra: 3}"),
          ("alias-and-literal-same-positive-shape", False, "type alias Point = {x: Nat}\nf : Point -> {x: Nat}\nf p = p\nresult = f {x: 1, y: 2}"),
          ("effectful-signature", True, "structural ability Read where read : Nat\ntype alias Point = {x: Nat}\nf : Point -> {Read} Nat\nf p = Read.read")
        ]
    ]
  where
    recordError = \case
      Result.TypeError (Context.ErrorNote Context.UnexpectedRecordField {} _) -> True
      Result.TypeError (Context.ErrorNote Context.MissingRecordField {} _) -> True
      Result.TypeError (Context.ErrorNote Context.PatternMatchedMissingField {} _) -> True
      _ -> False

aliasRowExpansionLimitTest :: Test ()
aliasRowExpansionLimitTest = scope "aliasRowExpansionLimit" $
  case Common.parseAndSynthesizeAsFile [] "alias-expansion-limit.u" (unlines source) of
    Result.Result notes (Just (Left _)) -> expect (any expansionLimit notes)
    Result.Result notes _ -> crash (show notes)
  where
    source =
      ["type alias Level0 = Boolean"]
        <> ["type alias Level" <> show i <> " = {left: Level" <> show (i - 1) <> ", right: Level" <> show (i - 1) <> "}" | i <- [1 .. 24 :: Int]]
        <> ["f : Level24 -> Nat", "f = cases _ -> 1"]
    expansionLimit = \case
      Result.TypeError (Context.ErrorNote (Context.AliasRowExpansionLimit _ 4096) _) -> True
      _ -> False

-- An alias reference is transparent when deciding whether a GADT branch is
-- reachable. Treating its hash as a distinct rigid index skips the branch body.
aliasGadtIndexTest :: Test ()
aliasGadtIndexTest =
  scope "aliasGadtIndex" . tests $
    [ scope label $ case Common.parseAndSynthesizeAsFile [] "alias-gadt.u" (unlines source) of
        Result.Result _ (Just (Right _)) -> expect accepts
        Result.Result notes _ -> if accepts then crash (show notes) else expect (any isTypeMismatch notes)
    | (label, accepts, source) <-
        [ ("reachable-data-branch", True, dataCase "Nat" "N" "1"),
          ("reject-wrong-data-branch", False, dataCase "Nat" "N" "\"wrong\""),
          ("reject-wrong-expanded-control", False, dataCase "Nat" "Nat" "\"wrong\""),
          ("reject-wrong-nested-index", False, dataCase "[Nat]" "[N]" "\"wrong\""),
          ("reachable-ability-branch", True, abilityCase "n"),
          ("reject-wrong-ability-branch", False, abilityCase "\"wrong\""),
          ( "impossible-constructor-needs-no-branch",
            True,
            [ "type alias N = Nat",
              "type Expr a where",
              "  Lit : Nat -> Expr N",
              "  TextLit : Text -> Expr Text",
              "f : Expr Text -> Text",
              "f = cases",
              "  Expr.TextLit text -> text"
            ]
          )
        ]
    ]
  where
    isTypeMismatch = \case
      Result.TypeError (Context.ErrorNote Context.TypeMismatch {} _) -> True
      _ -> False
    dataCase goal index body =
      [ "type alias N = Nat",
        "type Expr a where",
        "  Lit : Nat -> Expr " <> index,
        "f : Expr " <> goal <> " -> Nat",
        "f = cases Expr.Lit _ -> " <> body
      ]
    abilityCase body =
      [ "type alias N = Nat",
        "unique ability Eff a where",
        "  emit : Nat ->{Eff N} ()",
        "f : Request {Eff Nat} r -> Nat",
        "f = cases",
        "  { _ } -> 0",
        "  { Eff.emit n -> _ } -> " <> body
      ]

-- Aliases in constructor fields must contribute the same parameter variance
-- as their expanded bodies, so record rows open in the same positions.
aliasVarianceTest :: Test ()
aliasVarianceTest =
  scope "aliasVariance" $
    tests
      [ scope label $ case Common.parseAndSynthesizeAsFile [] "alias-variance.u" source of
          Result.Result _ (Just (Right file)) -> do
            let refs = fmap fst (UF.typeAliasesId' file) <> fmap fst (UF.dataDeclarationsId' file)
                ref = Reference.fromId (refs Map.! Var.named name)
                inferred = Variance.fromTypeLookup (UF.typecheckedToTypeLookup file)
            expectEqual (show (Just expected)) (show (Map.lookup ref inferred))
          Result.Result notes _ -> crash (show notes)
      | (label, source, name, expected) <-
          [ ("identity", "type alias Id a = a\ntype Wrapper a = Wrap (Id a)", "Wrapper", [Variance.Pos]),
            ("contravariant", "type alias Consumer a = a -> Nat\ntype Wrapper a = Wrap (Consumer a)", "Wrapper", [Variance.Neg]),
            ("invariant", "type alias Endo a = a -> a\ntype Wrapper a = Wrap (Endo a)", "Wrapper", [Variance.Inv]),
            ("phantom", "type alias Const a = Nat\ntype Wrapper a = Wrap (Const a)", "Wrapper", [Variance.Any]),
            ("record", "type alias Rec a = {value: a}\ntype Wrapper a = Wrap (Rec a)", "Wrapper", [Variance.Pos]),
            ("recursive-data", "type alias Id a = a\ntype Chain a = End | More (Id a) (Chain a)", "Chain", [Variance.Pos]),
            ("shadowed-parameter", "type alias Shadow a a = a", "Shadow", [Variance.Any, Variance.Pos]),
            ("quantified-shadow", "type alias Shadow a = forall a. a", "Shadow", [Variance.Any]),
            ("shared-alias-graph", unlines (["type alias Layer0 a = a"] <> ["type alias Layer" <> show i <> " a = {left: Layer" <> show (i - 1) <> " a, right: Layer" <> show (i - 1) <> " a}" | i <- [1 .. 40 :: Int]]), "Layer40", [Variance.Pos])
          ]
      ]

aliasVarianceRowsTest :: Test ()
aliasVarianceRowsTest =
  scope "aliasVarianceRows" $
    tests
      [ scope label $ case Common.parseAndSynthesizeAsFile [] "alias-variance-rows.u" source of
          Result.Result _ (Just (Right _)) -> expect success
          Result.Result notes _ | not success -> expect (any (\case Result.TypeError {} -> True; _ -> False) notes)
          Result.Result notes _ -> crash (show notes)
      | (label, success, source) <-
          [ ("direct-record", True, "type Wrapper a = Wrap a\nf : Wrapper {x: Nat} -> Nat\nf w = match w with Wrap r -> r@x\nresult = f (Wrap {x: 1, y: 2})"),
            ("aliased-field", True, "type alias Id a = a\ntype Wrapper a = Wrap (Id a)\nf : Wrapper {x: Nat} -> Nat\nf w = match w with Wrap r -> r@x\nresult = f (Wrap {x: 1, y: 2})"),
            ("aliased-record-and-field", True, "type alias Id a = a\ntype alias Point = {x: Nat}\ntype Wrapper a = Wrap (Id a)\nf : Wrapper Point -> Nat\nf w = match w with Wrap r -> r@x\nresult = f (Wrap {x: 1, y: 2})"),
            ("contravariant-field", False, "type alias Consumer a = a -> Nat\ntype Wrapper a = Wrap (Consumer a)\nf : Wrapper {x: Nat} -> Nat\nf w = match w with Wrap k -> k {x: 1, y: 2}"),
            ("invariant-field", False, "type alias Endo a = a -> a\ntype Wrapper a = Wrap (Endo a)\nf : Wrapper {x: Nat} -> Nat\nf w = match w with Wrap k -> (k {x: 1, y: 2})@x")
          ]
      ]
