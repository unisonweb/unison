# Anonymous records in generated programs (literal-mtl migration of `meta-quote-records.md`)

``` ucm :hide
scratch/main> builtins.mergeio
```

Swap two fields of a nested record. Both updates read the original
record, and the other fields survive. The pattern names the fields
in reverse order. Its guard and the antiquoted variable term in its
body must agree about which variable is which (a nested template
cannot refer to the outer template's pattern binder, so the body
antiquotes an explicit `meta.ABT.Var` term).

``` unison
varTerm : Text -> meta.Term meta.TermF
varTerm nm =
  meta.Term.Term (Set.Set Map.Tip)
    (meta.ABT.Var (meta.Name.Name nm))

point x = $unison{{ { p: { x: {{x}}, y: 9 }, color: "red" } }}
swap = $unison{{ r -> r@p@{ y: @x, x: @y } }}
readSwapped = $unison{{ r -> match r with
  { p: { y: b, x: a }, color: "red" } | Nat.gt a b -> {{varTerm "b"}}
  _ -> 0 }}

result = $unison{{ {{readSwapped}} ({{swap}} {{point $unison{{ 4 }}}}) }}
setOne = $unison{{ r -> r@x.set 7 }}
getX = $unison{{ r -> r@x }}

asNat : meta.Term meta.TermF ->{IO} Either Text Nat
asNat program = match Meta.run program with
  Left e -> Left e
  Right (meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitNat n)))) -> Right n
  Right _ -> Left "Expected a Nat"

runMatch : '{IO} Either Text Nat
runMatch _ = asNat result
runSet : '{IO} Either Text Nat
runSet _ = asNat $unison{{ {{getX}} ({{setOne}} { x: 2, extra: true }) }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + asNat       : meta.Term TermF ->{IO} Either Text Nat
  + getX        : meta.Term TermF
  + point       : meta.Term TermF -> meta.Term TermF
  + readSwapped : meta.Term TermF
  + result      : meta.Term TermF
  + runMatch    : '{IO} Either Text Nat
  + runSet      : '{IO} Either Text Nat
  + setOne      : meta.Term TermF
  + swap        : meta.Term TermF
  + varTerm     : Text -> meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view point swap readSwapped getX setOne

  getX : meta.Term TermF
  getX =
    use ABT Var
    use meta.Term Term
    literal.mark
      (Term
        (Set Tip)
        (Tm
          (Lam
            (Term
              (Set Tip)
              (Abs
                (Name "r")
                (Term
                  (Set Tip)
                  (Tm
                    (Match
                      (Term (Set Tip) (Var (Name "r")))
                      [ MatchCase
                          (PRecord [("x", PVar "")])
                          None
                          (Term
                            (Set Tip)
                            (Abs
                              (Name "field")
                              (Term
                                (Set Tip) (Var (Name "field")))))
                      ]))))))))
      unison

  point : meta.Term TermF -> meta.Term TermF
  point x =
    use TermF Lit Record
    use meta.Term Term
    $unison{{{color: "red", p: {x: {{x}}, y: 9}}}}

  readSwapped : meta.Term TermF
  readSwapped =
    use ABT Var
    use TermF App
    use meta.Term Term
    literal.mark
      (Term
        (Set Tip)
        (Tm
          (Lam
            (Term
              (Set Tip)
              (Abs
                (Name "r")
                (Term
                  (Set Tip)
                  (Tm
                    (Match
                      (Term (Set Tip) (Var (Name "r")))
                      [ MatchCase
                          (PRecord
                            [ ("color", PText "red")
                            , ( "p"
                              , PRecord
                                  [ ("x", PVar "")
                                  , ("y", PVar "")
                                  ]
                              )
                            ])
                          (Some
                            (Term
                              (Set Tip)
                              (Abs
                                (Name "a")
                                (Term
                                  (Set Tip)
                                  (Abs
                                    (Name "b")
                                    (Term
                                      (Set Tip)
                                      (Tm
                                        (App
                                          (Term
                                            (Set Tip)
                                            (Tm
                                              (App
                                                (Term
                                                  (Set Tip)
                                                  (Tm
                                                    (TermF.Ref
                                                      (ReferenceBuiltin
                                                        "Nat.>"))))
                                                (Term
                                                  (Set Tip)
                                                  (Var
                                                    (Name "a"))))))
                                          (Term
                                            (Set Tip)
                                            (Var (Name "b")))))))))))
                          (Term
                            (Set Tip)
                            (Abs
                              (Name "a")
                              (Term
                                (Set Tip)
                                (Abs
                                  (Name "b")
                                  (splice (varTerm "b"))))))
                      , MatchCase
                          PUnbound
                          None
                          (Term
                            (Set Tip)
                            (Tm (TermF.Lit (LitNat 0))))
                      ]))))))))
      unison

  setOne : meta.Term TermF
  setOne =
    use meta.Term Term
    $unison{{r -> r@x.set 7}}

  swap : meta.Term TermF
  swap =
    use ABT Var
    use meta.Term Term
    literal.mark
      (Term
        (Set Tip)
        (Tm
          (Lam
            (Term
              (Set Tip)
              (Abs
                (Name "r")
                (Term
                  (Set Tip)
                  (Tm
                    (RecordSetBlock
                      ["p"]
                      [ ( "y"
                        , Term
                            (Set Tip)
                            (Abs
                              (Name "recordSetTarget")
                              (Term
                                (Set Tip)
                                (Tm
                                  (Match
                                    (Term
                                      (Set Tip)
                                      (Var
                                        (Name "recordSetTarget")))
                                    [ MatchCase
                                        (PRecord
                                          [("x", PVar "")])
                                        None
                                        (Term
                                          (Set Tip)
                                          (Abs
                                            (Name "field")
                                            (Term
                                              (Set Tip)
                                              (Var
                                                (Name "field")))))
                                    ]))))
                        )
                      , ( "x"
                        , Term
                            (Set Tip)
                            (Abs
                              (Name "recordSetTarget")
                              (Term
                                (Set Tip)
                                (Tm
                                  (Match
                                    (Term
                                      (Set Tip)
                                      (Var
                                        (Name "recordSetTarget")))
                                    [ MatchCase
                                        (PRecord
                                          [("y", PVar "")])
                                        None
                                        (Term
                                          (Set Tip)
                                          (Abs
                                            (Name "field")
                                            (Term
                                              (Set Tip)
                                              (Var
                                                (Name "field")))))
                                    ]))))
                        )
                      ]
                      (Term (Set Tip) (Var (Name "r")))))))))))
      unison

scratch/main> run runMatch

  Right 4

scratch/main> run runSet

  Right 7
```

Each block has its own old record. The inner block reads the inner
`x` and the outer block reads the outer `x`.

``` unison
nested = $unison{{ r -> r@{ p: @p@{ x: @x Nat.+ 1 }, x: @x } }}
runNested : '{IO} Either Text Nat
runNested _ = asNat $unison{{ ({{nested}} { x: 99, p: { x: 4 } })@p@x }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + nested    : meta.Term TermF
  + runNested : '{IO} Either Text Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run runNested

  Right 5
```

Record values can go through evaluation and decompilation. A record
literal has a closed type, and a getter accepts an open row.

``` unison
recordValue : '{IO} Boolean
recordValue _ =
  actual = Meta.decompile { x: 4, y: 9 }
  Meta.run $unison{{ { y: 9, x: 4 } }} == Right actual &&
    asNat $unison{{ {{getX}} {{actual}} }} == Right 4

-- Send the inferred type back through the decoder as an annotation.
roundTripType program ty =
  annotated =
    meta.Term.Term (Set.Set Map.Tip) (meta.ABT.Tm (meta.TermF.Ann program ty))
  Meta.normalize annotated == Right annotated

closedType : '{IO} Boolean
closedType _ = match Meta.typecheck $unison{{ { x: 1 } }} with
  Right ty@(meta.Term.Term _ (meta.ABT.Tm (meta.TypeF.Record None [("x", _)]))) ->
    roundTripType $unison{{ { x: 1 } }} ty
  _ -> false

hasOpenRow : meta.Term meta.TypeF -> Boolean
hasOpenRow = cases
  meta.Term.Term _ (meta.ABT.Abs _ b) -> hasOpenRow b
  meta.Term.Term _ (meta.ABT.Tm (meta.TypeF.Forall b)) -> hasOpenRow b
  meta.Term.Term _ (meta.ABT.Tm (meta.TypeF.Arrow a _)) -> hasOpenRow a
  meta.Term.Term _ (meta.ABT.Tm (meta.TypeF.Record (Some _) [("x", _)])) -> true
  _ -> false

openType : '{IO} Boolean
openType _ = match Meta.typecheck getX with
  Right t -> hasOpenRow t && roundTripType getX t
  Left _ -> false
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + closedType    : '{IO} Boolean
  + hasOpenRow    : meta.Term TypeF -> Boolean
  + openType      : '{IO} Boolean
  + recordValue   : '{IO} Boolean
  + roundTripType : meta.Term TermF
                    -> meta.Term TypeF
                    -> Boolean

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run recordValue

  true

scratch/main> run closedType

  true

scratch/main> run openType

  false
```

Storing and loading a function must keep the update block and its
binders intact. Splicing the loaded code back in gives the same result.

``` unison
roundTrip : '{IO} Either Text Nat
roundTrip _ = match Meta.store swap with
  Left e -> Left e
  Right link -> match Meta.load link with
    None -> Left "Expected stored record update"
    Some syntax -> asNat $unison{{ {{readSwapped}} ({{syntax}} {{point $unison{{ 4 }}}}) }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + roundTrip : '{IO} Either Text Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run roundTrip

  Right 4
```

Hand-built syntax and the `meta.Builder` reifier reject duplicate
fields, unsorted raw pattern fields, and update blocks missing the
old-record binder, purely, via `meta.Builder.toTerm`. The `$unison`
path has no direct equivalent: these checks now go through
`MetaCompile` decoding plus `Meta.typecheck` (an `{IO}` operation),
which rejects the same malformed shapes, but as a typecheck failure
rather than a pure structural validation.

``` unison
rejected : meta.Term meta.TermF ->{IO} Boolean
rejected b = match Meta.typecheck b with
  Left _ -> true
  Right _ -> false

litNat n =
  meta.Term.Term (Set.Set Map.Tip)
    (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitNat n)))

duplicates : '{IO} Boolean
duplicates _ =
  dup =
    meta.Term.Term (Set.Set Map.Tip)
      (meta.ABT.Tm (meta.TermF.Record [("x", litNat 1), ("x", litNat 2)]))
  rejected dup

unsorted : '{IO} Boolean
unsorted _ =
  pat = meta.Pattern.PRecord [("z", (meta.Pattern.PVar "")), ("a", (meta.Pattern.PVar ""))]
  body =
    meta.Term.Term (Set.Set Map.Tip)
      (meta.ABT.Abs (meta.Name.Name "z")
        (meta.Term.Term (Set.Set Map.Tip)
          (meta.ABT.Abs (meta.Name.Name "a") (varTerm "z"))))
  branch = meta.MatchCase.MatchCase pat None body
  scrut =
    meta.Term.Term (Set.Set Map.Tip)
      (meta.ABT.Tm (meta.TermF.Record [("a", litNat 4), ("z", litNat 3)]))
  bad =
    meta.Term.Term (Set.Set Map.Tip)
      (meta.ABT.Tm (meta.TermF.Match scrut [branch]))
  rejected bad

missingBinder : '{IO} Boolean
missingBinder _ =
  target =
    meta.Term.Term (Set.Set Map.Tip)
      (meta.ABT.Tm (meta.TermF.Record [("x", litNat 0)]))
  bad =
    meta.Term.Term (Set.Set Map.Tip)
      (meta.ABT.Tm (meta.TermF.RecordSetBlock [] [("x", litNat 1)] target))
  rejected bad
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + duplicates    : '{IO} Boolean
  + litNat        : Nat -> meta.Term TermF
  + missingBinder : '{IO} Boolean
  + rejected      : meta.Term TermF ->{IO} Boolean
  + unsorted      : '{IO} Boolean

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run duplicates

  true

scratch/main> run unsorted

  true

scratch/main> run missingBinder

  true
```
