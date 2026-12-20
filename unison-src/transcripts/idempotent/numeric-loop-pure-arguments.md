# The functions a loop applies are pure

The functions given to the higher-order `Loop` builtins (`transduce`, `scan`, `zipWith`,
`alignWith`, `reduce`, `fold`, `foldLeft`, `flatMap` and `Loop.Sink.scatterWith`) are pure:
a run applies them where no ability handler is. A function that needs an ability is a type
error, whether the ability is a concrete one or a variable. `Loop.Sink.map` and
`Loop.Sink.map2` are the exception: their functions may raise an `Exception`, which
`Loop.Sink.run` raises.

``` ucm :hide
scratch/main> builtins.mergeio
```

``` unison :hide
structural ability Stop where stop : a

catchE : '{Exception} a -> Either Failure a
catchE f = handle f() with cases
  { a } -> Right a
  { Exception.raise e -> _ } -> Left e

range : Nat -> Loop p (Nest One) Nat
range n = Loop.expand (Loop.scalar n)

big : Nat ->{Exception} Nat
big n = if Nat.gt n 10 then Exception.raise (Failure (typeLink Nat) "too big" (Any n)) else n
```

``` ucm :hide
scratch/main> update
```

``` unison :error
viaTransduce : Loop p (Nest One) Nat ->{Stop} Loop p (Nest One) Nat
viaTransduce l = Loop.transduce () (_ x -> if Nat.gt x 3 then stop else Loop.Step.Emit () x) l
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The expression in red needs the {Stop} ability, but this location does not have access to any abilities.

      2 | viaTransduce l = Loop.transduce () (_ x -> if Nat.gt x 3 then stop else Loop.Step.Emit () x) l
```

``` unison :error
viaScan : Loop p (Nest One) Nat ->{Stop} Loop p (Nest One) Nat
viaScan l = Loop.scan 0 (x y -> if Nat.gt x 100 then stop else x Nat.+ y) l
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The expression in red needs the {Stop} ability, but this location does not have access to any abilities.

      2 | viaScan l = Loop.scan 0 (x y -> if Nat.gt x 100 then stop else x Nat.+ y) l
```

``` unison :error
viaZipWith : Loop p (Nest One) Nat ->{Stop} Loop p (Nest One) Nat
viaZipWith l = Loop.zipWith (x y -> if Nat.gt x y then stop else x) l l
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The expression in red needs the {Stop} ability, but this location does not have access to any abilities.

      2 | viaZipWith l = Loop.zipWith (x y -> if Nat.gt x y then stop else x) l l
```

``` unison :error
viaAlignWithLeft : Loop p (Nest One) Nat ->{Stop} Loop p (Nest One) Nat
viaAlignWithLeft l = Loop.alignWith (x -> stop) (y -> y) (x y -> x) l l
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The expression in red needs the {Stop} ability, but this location does not have access to any abilities.

      2 | viaAlignWithLeft l = Loop.alignWith (x -> stop) (y -> y) (x y -> x) l l
```

``` unison :error
viaAlignWithRight : Loop p (Nest One) Nat ->{Stop} Loop p (Nest One) Nat
viaAlignWithRight l = Loop.alignWith (x -> x) (y -> stop) (x y -> x) l l
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The expression in red needs the {Stop} ability, but this location does not have access to any abilities.

      2 | viaAlignWithRight l = Loop.alignWith (x -> x) (y -> stop) (x y -> x) l l
```

``` unison :error
viaAlignWithBoth : Loop p (Nest One) Nat ->{Stop} Loop p (Nest One) Nat
viaAlignWithBoth l = Loop.alignWith (x -> x) (y -> y) (x y -> stop) l l
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The expression in red needs the {Stop} ability, but this location does not have access to any abilities.

      2 | viaAlignWithBoth l = Loop.alignWith (x -> x) (y -> y) (x y -> stop) l l
```

``` unison :error
viaReduce : Loop p (Nest One) Nat ->{Stop} Loop p One Nat
viaReduce l = Loop.reduce 0 (x y -> if Nat.gt x 100 then stop else x Nat.+ y) l
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The expression in red needs the {Stop} ability, but this location does not have access to any abilities.

      2 | viaReduce l = Loop.reduce 0 (x y -> if Nat.gt x 100 then stop else x Nat.+ y) l
```

``` unison :error
viaFold : Loop p (Nest One) Nat ->{Stop} Loop p One Nat
viaFold l = Loop.fold 0 (x y -> if Nat.gt x 100 then stop else x Nat.+ y) l
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The expression in red needs the {Stop} ability, but this location does not have access to any abilities.

      2 | viaFold l = Loop.fold 0 (x y -> if Nat.gt x 100 then stop else x Nat.+ y) l
```

``` unison :error
viaFoldLeft : Loop p (Nest One) Nat ->{Stop} Loop p One Nat
viaFoldLeft l = Loop.foldLeft 0 (x y -> if Nat.gt x 100 then stop else x Nat.+ y) l
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The expression in red needs the {Stop} ability, but this location does not have access to any abilities.

      2 | viaFoldLeft l = Loop.foldLeft 0 (x y -> if Nat.gt x 100 then stop else x Nat.+ y) l
```

``` unison :error
viaFlatMap : Loop p (Nest One) Nat ->{Stop} Loop p (Nest (Nest One)) Nat
viaFlatMap l = Loop.flatMap (x -> stop) l
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The expression in red needs the {Stop} ability, but this location does not have access to any abilities.

      2 | viaFlatMap l = Loop.flatMap (x -> stop) l
```

``` unison :error
viaScatterWith : MutablePrimitiveArray g Nat -> Loop () (Nest One) Nat ->{Stop} Loop.Sink g ()
viaScatterWith dst l = Loop.Sink.scatterWith (x y -> stop) dst l l
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The expression in red needs the {Stop} ability, but this location does not have access to any abilities.

      2 | viaScatterWith dst l = Loop.Sink.scatterWith (x y -> stop) dst l l
```

A function with an ability variable is rejected too, so a definition over these builtins
can't take an ability-polymorphic function:

``` unison :error
viaAbilityVariable : (a ->{g} Boolean) -> Loop p d a -> Loop p d a
viaAbilityVariable keep = Loop.transduce () (_ x -> if keep x then Loop.Step.Emit () x else Loop.Step.Skip ())
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The expression in red needs the {g11} ability, but this location does not have access to any abilities.

      2 | viaAbilityVariable keep = Loop.transduce () (_ x -> if keep x then Loop.Step.Emit () x else Loop.Step.Skip ())
```

It takes a pure one:

``` unison
keepIf : (a ->{} Boolean) -> Loop p d a -> Loop p d a
keepIf keep = Loop.transduce () (_ x -> if keep x then Loop.Step.Emit () x else Loop.Step.Skip ())
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + keepIf : (a -> Boolean) -> Loop p d a -> Loop p d a

  Run `update` to apply these changes to your codebase.
```

Only the last arrow of `Loop.Sink.map2`'s function may raise, so a partial application of it
is pure:

``` unison :error
viaMap2Partial : Loop.Sink g Nat ->{Stop} Loop.Sink g Nat
viaMap2Partial s = Loop.Sink.map2 (x -> if Nat.gt x 3 then stop else (y -> x)) s s
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The expression in red needs the {Stop} ability, but this location does not have access to any abilities.

      2 | viaMap2Partial s = Loop.Sink.map2 (x -> if Nat.gt x 3 then stop else (y -> x)) s s
```

The functions of `Loop.Sink.map` and `Loop.Sink.map2` may raise, and `Loop.Sink.run` raises
what they raise:

``` unison
sumOf : Nat -> Loop () One Nat
sumOf n = Loop.reduce 0 (Nat.+) (range n)

orZero : Optional Nat -> Nat
orZero = cases
  Some r -> r
  None -> 0

checked : Nat -> Loop.Sink {} Nat
checked n = Loop.Sink.map big (Loop.Sink.map orZero (Loop.Sink.valueOptional (sumOf n)))

checked2 : Nat -> Loop.Sink {} Nat
checked2 n =
  s = Loop.Sink.valueOptional (sumOf n)
  Loop.Sink.map2 (a b -> big (orZero a Nat.+ orZero b)) s s

> (catchE do Loop.Sink.run (checked 4), catchE do Loop.Sink.run (checked 6))
> (catchE do Loop.Sink.run (checked2 3), catchE do Loop.Sink.run (checked2 4))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + checked  : Nat -> Sink {} Nat
  + checked2 : Nat -> Sink {} Nat
  + orZero   : Optional Nat -> Nat
  + sumOf    : Nat -> Loop () One Nat

  Run `update` to apply these changes to your codebase.

    17 | > (catchE do Loop.Sink.run (checked 4), catchE do Loop.Sink.run (checked 6))
           ⧩
           ( Right 6
           , Left (Failure (typeLink Nat) "too big" (Any 15))
           )

    18 | > (catchE do Loop.Sink.run (checked2 3), catchE do Loop.Sink.run (checked2 4))
           ⧩
           ( Right 6
           , Left (Failure (typeLink Nat) "too big" (Any 12))
           )
```
