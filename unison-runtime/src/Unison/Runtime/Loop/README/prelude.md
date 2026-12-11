# Prelude of the Loop README

This transcript is run before [`../README.md`](../README.md), in the same codebase. It
puts the builtin `Loop`, `Nest` and `Scalar` at the top of `scratch/main`, and the
[reference implementation](../reference.u) of loops under `reference.`. So `Loop.map` is
the builtin, and `reference.Loop.map` is its definition.

The reference is written against the base library. It is loaded in a branch of its own,
after the few names of base that it uses ([`reference-base.u`](../reference-base.u)), with
the builtin boxed arrays under base's names for them.

``` ucm :hide
scratch/reference> builtins.mergeio lib.builtins

scratch/reference> alias.type lib.builtins.MutableArray mutable.Array

scratch/reference> alias.type lib.builtins.ImmutableArray data.Array

scratch/reference> alias.term lib.builtins.MutableArray.read mutable.Array.read

scratch/reference> alias.term lib.builtins.MutableArray.write mutable.Array.write

scratch/reference> alias.term lib.builtins.MutableArray.size mutable.Array.size

scratch/reference> alias.term lib.builtins.ImmutableArray.read data.Array.read

scratch/reference> alias.term lib.builtins.ImmutableArray.size data.Array.size

scratch/reference> alias.term lib.builtins.ImmutableArray.fromList data.Array.fromList

scratch/reference> load unison-runtime/src/Unison/Runtime/Loop/reference-base.u

scratch/reference> update

scratch/reference> load unison-runtime/src/Unison/Runtime/Loop/reference.u

scratch/reference> update

scratch/main> builtins.mergeio lib.builtins

scratch/main> move lib.builtins.Loop Loop

scratch/main> alias.type Loop.Nest Nest

scratch/main> alias.type Loop.Scalar Scalar

scratch/main> fork /reference: reference
```

The examples use base's pipe operator, `|>`, which is not a builtin, and `Loop.range`,
which the README defines again among its helpers:

``` unison :hide
(|>) : a -> (a ->{g} b) ->{g} b
a |> f = f a

use Nat +

Loop.range : Nat -> Nat -> Loop (Nest Scalar) Nat
Loop.range start stop =
  fromZero = Loop.expand (Loop.scalar (Nat.drop stop start))
  if start Nat.== 0 then fromZero else Loop.map (i -> i + start) fromZero
```

``` ucm :hide
scratch/main> update
```
