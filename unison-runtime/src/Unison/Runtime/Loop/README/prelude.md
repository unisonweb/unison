# Prelude of the Loop README

This transcript is run before [`../README.md`](../README.md), in the same codebase. It
puts the builtin `Loop`, `Nest`, `One` and `Var` at the top of `scratch/main`, and the
[reference implementation](../reference.u) of loops under `reference.`. So `Loop.scan` is
the builtin, and `reference.Loop.scan` is its definition. (`Loop.map`, `filter`, `somes`,
`takeThrough` and `scanLeft` come from [`library.u`](../library.u), which defines them with
`Loop.transduce`.)

The reference is written against the base library. It is loaded in a branch of its own,
after the few names of base that it uses ([`reference-base.u`](../reference-base.u)), with
the builtin boxed arrays under base's names for them.

It also defines these helpers, which the examples use. None of them is a builtin.

| Helper | What it gives |
| --- | --- |
| `noFail` | Runs a computation, treating a failure (an index out of bounds) as a bug. |
| `Loop.range start stop` | A `Loop` of numbers from `start` up to, but not including, `stop`. |
| `Loop.fromArray a` | `Loop` of the elements of an array. |
| `Loop.fromBoxedArray a` | `Loop` of the elements of a boxed array. |
| `Loop.run` | A scalar loop's value, raising if its slot is a gap. |
| `Loop.toList` | The values of a `Loop`, in order, without its gaps. |
| `Loop.optionals` | Every slot as `Some` of its value, or `None` for a gap. (How this works is under [`alignWith`](../API.md#alignwith).) |
| `Loop.toSlots` | The slots of a root, gaps included. |
| `Loop.rows` | The segments of a loop of depth 2, each as a list of its values. |
| `Loop.under v l` | A copy of the root loop `v` under every slot of `l`, as a new level. |
| `Loop.across v c` | The root loop `v` along every segment of `c`, as far as the shorter of the two. |
| `Floats.vector` | The elements of a list of floats, in a root. |
| `Floats.matrix` | A loop of depth 2 from a list of rows of floats. |

``` ucm :hide
scratch/reference> builtins.mergeio lib.builtins

scratch/reference> move lib.builtins.Nat.drop lib.builtins.Nat.-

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

scratch/main> move lib.builtins.Nat.drop lib.builtins.Nat.-

scratch/main> move lib.builtins.Loop Loop

scratch/main> alias.type Loop.Nest Nest

scratch/main> alias.type Loop.One One

scratch/main> alias.type Loop.Var Var

scratch/main> load unison-runtime/src/Unison/Runtime/Loop/library.u

scratch/main> update

scratch/main> fork /reference: reference
```

The examples use base's pipe operator, `|>`, which is not a builtin, and a few helpers
that are a line or two over the builtins. The README lists them under "Helpers for the
examples":

``` unison :hide
(|>) : a -> (a ->{g} b) ->{g} b
a |> f = f a

use Nat +

-- In these examples a failure (an index out of bounds) is a bug.
noFail : '{g, Exception} a ->{g} a
noFail f = handle f() with cases
  { a } -> a
  { Exception.raise e -> _ } -> bug e

-- The numbers from start up to, but not including, stop, in a root.
Loop.range : Nat -> Nat -> Loop p (Nest One) Nat
Loop.range start stop =
  fromZero = Loop.expand (Loop.scalar (stop Nat.- start))
  if start Nat.== 0 then fromZero else Loop.map (i -> i + start) fromZero

-- The elements of an array, in a root.
Loop.fromArray : PrimitiveArray a -> Loop p (Nest One) a
Loop.fromArray a = Loop.read a (Loop.range 0 (PrimitiveArray.size a))

-- The elements of an array of any values, in a root.
Loop.fromBoxedArray : ImmutableArray a -> Loop p (Nest One) a
Loop.fromBoxedArray a = Loop.readBoxed a (Loop.range 0 (ImmutableArray.size a))

-- A scalar loop's value, raising if its slot is a gap.
Loop.run : Loop () One r ->{Exception} r
Loop.run l = match Loop.runOptional l with
  Some r -> r
  None -> Exception.raise (Failure (typeLink Loop) "Loop.run: the result is empty" (Any ()))

-- The values of a root, in order, without its gaps.
Loop.toList : Loop () (Nest One) a -> [a]
Loop.toList l = noFail do Loop.run (Loop.foldLeft [] (acc x -> acc :+ x) l)

-- Every slot as Some of its value, or None for a gap. (How this works is under alignWith.)
Loop.optionals : Loop p d a -> Loop p d (Optional a)
Loop.optionals l = Loop.alignWith Some (_ -> None) (x _ -> Some x) l (Loop.index l)

-- The slots of a root, gaps included.
Loop.toSlots : Loop () (Nest One) a -> [Optional a]
Loop.toSlots l = Loop.toList (Loop.optionals l)

-- The segments of a loop of depth 2, each as a list of its values.
Loop.rows : Loop () (Nest (Nest One)) a -> [[a]]
Loop.rows l = Loop.toList (Loop.foldLeft [] (acc x -> acc :+ x) l)

-- A copy of a root loop under every slot, as a new level.
Loop.under : Loop q (Nest One) a -> Loop p d b -> Loop p (Nest d) a
Loop.under v l = Loop.flatMap (_ -> Loop.capture v) l

-- A root loop along every segment there is, as far as the shorter of the two.
Loop.across : Loop q (Nest One) a -> Loop p (Nest d) b -> Loop p (Nest d) a
Loop.across v c = Loop.zipWith (x _ -> x) (Loop.under v (Loop.parents c)) c

-- The elements of a list, in a root.
Floats.vector : [Float] -> Loop p (Nest One) Float
Floats.vector xs = Loop.fromArray (PrimitiveArray.Floats.fromList xs)

-- A segment for each row, holding the row's elements. The elements are in one array, row
-- after row, and each row reads its own part of it.
Floats.matrix : [[Float]] -> Loop p (Nest (Nest One)) Float
Floats.matrix rows =
  startsFrom start = cases
    [] -> []
    row +: rest -> start +: startsFrom (start + List.size row) rest
  elements = PrimitiveArray.Floats.fromList (reference.List.flatMap (row -> row) rows)
  starts = PrimitiveArray.Nats.fromList (startsFrom 0 rows)
  lengths = PrimitiveArray.Nats.fromList (reference.List.map List.size rows)
  r = Loop.range 0 (List.size rows)
  columns = Loop.expand (Loop.read lengths r)
  Loop.read elements (Loop.zipWith (+) (Loop.broadcast (Loop.read starts r) columns) columns)
```

``` ucm :hide
scratch/main> update
```
