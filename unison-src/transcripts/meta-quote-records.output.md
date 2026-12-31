# Anonymous records in generated programs

``` ucm :hide
scratch/main> builtins.mergeio
```

Swap two fields of a nested record. Both updates read the original
record, and the other fields survive. The pattern names the fields
in reverse order. Its guard and the splice in its body must agree
about which variable is which.

``` unison
point x = [| { p: { x: ${x}, y: 9 }, color: "red" } |]
swap = [| r -> r@p@{ y: @x, x: @y } |]
readSwapped = [| r -> match r with
  { p: { y: b, x: a }, color: "red" } | Nat.gt a b -> ${[| b |]}
  _ -> 0 |]

result = [| ${readSwapped} (${swap} ${point [| 4 |]}) |]
setOne = [| r -> r@x.set 7 |]
getX = [| r -> r@x |]

asNat : meta.Builder ->{IO} Either Text Nat
asNat program = match meta.Builder.run program with
  Left e -> Left e
  Right (meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitNat n)))) -> Right n
  Right _ -> Left "Expected a Nat"

runMatch : '{IO} Either Text Nat
runMatch _ = asNat result
runSet : '{IO} Either Text Nat
runSet _ = asNat [| ${getX} (${setOne} { x: 2, extra: true }) |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + asNat       : Builder ->{IO} Either Text Nat
  + getX        : Builder
  + point       : Builder -> Builder
  + readSwapped : Builder
  + result      : Builder
  + runMatch    : '{IO} Either Text Nat
  + runSet      : '{IO} Either Text Nat
  + setOne      : Builder
  + swap        : Builder

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view point swap readSwapped getX setOne

  getX : Builder
  getX = [| (@x) |]

  point : Builder -> Builder
  point x =
    use TermF Lit Record
    [| {color: "red", p: {x: ${x}, y: 9}} |]

  readSwapped : Builder
  readSwapped =
    use TermF App
    [| cases
      {color: "red", p: {x: a, y: b}} | a Nat.> b -> ${[| b |]}
      _                               -> 0 |]

  setOne : Builder
  setOne = [| r -> r@x.set 7 |]

  swap : Builder
  swap = [| r -> r@p@{y: @x, x: @y} |]

scratch/main> run runMatch

  Right 4

scratch/main> run runSet

  Right 7
```

Each block has its own old record. The inner block reads the inner
`x` and the outer block reads the outer `x`.

``` unison
nested = [| r -> r@{ p: @p@{ x: @x Nat.+ 1 }, x: @x } |]
runNested : '{IO} Either Text Nat
runNested _ = asNat [| (${nested} { x: 99, p: { x: 4 } })@p@x |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + nested    : Builder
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
  match meta.Builder.fromTerm actual with
    Left _ -> false
    Right b ->
      meta.Builder.run [| { y: 9, x: 4 } |] == Right actual &&
        asNat [| ${getX} ${b} |] == Right 4

-- Send the inferred type back through the decoder as an annotation.
roundTripType program ty = match meta.Builder.toTerm program with
  Left _ -> false
  Right term ->
    annotated = meta.Builder.raw (meta.ABT.Tm (meta.TermF.Ann term ty))
    Meta.normalize annotated == Right annotated

closedType : '{IO} Boolean
closedType _ = match meta.Builder.typecheck [| { x: 1 } |] with
  Right ty@(meta.Term.Term _ (meta.ABT.Tm (meta.TypeF.Record None [("x", _)]))) ->
    roundTripType [| { x: 1 } |] ty
  _ -> false

hasOpenRow : meta.Term meta.TypeF -> Boolean
hasOpenRow = cases
  meta.Term.Term _ (meta.ABT.Abs _ b) -> hasOpenRow b
  meta.Term.Term _ (meta.ABT.Tm (meta.TypeF.Forall b)) -> hasOpenRow b
  meta.Term.Term _ (meta.ABT.Tm (meta.TypeF.Arrow a _)) -> hasOpenRow a
  meta.Term.Term _ (meta.ABT.Tm (meta.TypeF.Record (Some _) [("x", _)])) -> true
  _ -> false

openType : '{IO} Boolean
openType _ = match meta.Builder.typecheck getX with
  Right t -> hasOpenRow t && roundTripType getX t
  Left _ -> false
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + closedType    : '{IO} Boolean
  + hasOpenRow    : meta.Term TypeF -> Boolean
  + openType      : '{IO} Boolean
  + recordValue   : '{IO} Boolean
  + roundTripType : Builder -> meta.Term TypeF -> Boolean

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run recordValue

  true

scratch/main> run closedType

  true

scratch/main> run openType

  true
```

Storing and loading a function must keep the update block and its
binders intact. Splicing the loaded code back in gives the same result.

``` unison
roundTrip : '{IO} Either Text Nat
roundTrip _ = match meta.Builder.store swap with
  Left e -> Left e
  Right link -> match Meta.load link with
    None -> Left "Expected stored record update"
    Some syntax -> match meta.Builder.fromTerm syntax with
      Left e -> Left e
      Right f -> asNat [| ${readSwapped} (${f} ${point [| 4 |]}) |]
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

Hand-built syntax cannot silently drop duplicate fields or omit the
old-record binder from a block. Fields in a raw pattern must be
sorted so the order of the binders is unambiguous.

``` unison
rejected b = match meta.Builder.toTerm b with
  Left _ -> true
  Right _ -> false

duplicates : 'Boolean
duplicates _ = rejected (meta.Builder.Node (meta.TermF.Record [("x", [| 1 |]), ("x", [| 2 |])]))
unsorted : 'Boolean
unsorted _ =
  pat = meta.Pattern.PRecord [("z", (meta.Pattern.PVar "")), ("a", (meta.Pattern.PVar ""))]
  body = meta.Builder.Bind "z" (z -> meta.Builder.Bind "a" (_ -> z))
  branch = meta.MatchCase.MatchCase pat None body
  rejected (meta.Builder.Node (meta.TermF.Match [| { z: 3, a: 4 } |] [branch]))

missingBinder : 'Boolean
missingBinder _ = rejected (meta.Builder.Node (meta.TermF.RecordSetBlock [] [("x", [| 1 |])] [| { x: 0 } |]))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + duplicates    : 'Boolean
  + missingBinder : 'Boolean
  + rejected      : Builder -> Boolean
  + unsorted      : 'Boolean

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
