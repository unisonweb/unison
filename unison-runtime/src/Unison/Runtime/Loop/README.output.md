This document describes the `Loop` type, for writing high performance code
that operates over [primitive arrays](../PrimitiveArray/README.md). This file acts as
a tutorial for the API and design and implementation overview. It is also a Unison transcript,
runnable with:

``` 
ucm transcript unison-runtime/src/Unison/Runtime/Loop/README/prelude.md unison-runtime/src/Unison/Runtime/Loop/README.md
```

That runs [`README/prelude.md`](README/prelude.md) first, then this file in the same codebase,
and writes to `README.output.md` beside this file. (`stack exec transcripts README` does the same and rewrites this file in place; the transcripts proof runs that.)

In the rest of this document:

  - [The model](#the-model) defines what a loop is and gives a simple, precise reference implementation.
  - [Making loops](#making-loops) through [Results and sinks](#results-and-sinks) introduces the
    operations one at a time, each with its reference definition and examples.
  - [Rules](#rules) collects what holds for every loop: orders, failures, sharing.
  - [Implementation](#implementation) is a tour of the code.

## The model

A `Loop p d a` denotes a multidimensional array whose values are of type `Optional a`. We call each value a "slot"; a `None` slot is called a "gap".

The type `d` indicates the dimensionality (or "depth") of the array:

  - A `Loop p One a` represents a single `Optional a`.
  - A `Loop p (Nest One) a` represents a `Nat -> Optional a`.
  - A `Loop p (Nest (Nest One)) a` represents a `(Nat, Nat) -> Optional a`.
  - etc

`Nest` and `One` are just marker types with no constructors. Operations in the API use the dimensionality parameter to prevent combinations that don't make sense, like zipping two `Loop` values with different dimensionality.

The type `p` is another marker, which says nothing about the array. The operations keep it, whatever it is, and the functions that run a loop want it to be `()`. Its one use is under [`flatMap`](#flatmap), whose function works on loops with the marker `Var`, which cannot be run. Until then, read `Loop p d a` as "a loop of depth `d`".

Here's the very simple reference implementation, a tree whose depth matches the dimensionality of the array. Each level of the tree is called a "segment":

``` unison :hide
type Loop p d a where
  One  : Optional a -> Loop p d a
  Nest : Loop p d (Seg a) -> Loop p (Nest d) a

type Seg a = 
  Seg { sizeIfBounded : Optional Nat,
        endedBy : Nat -> Boolean,
        at : Nat -> Optional a }
```

A `Seg` has three fields:

  - `sizeIfBounded` is the number of slots, or `None` for an unbounded segment with no last slot. Currently, only `Loop.nats` makes one of those.
  - `at i` is the value at slot `i`, or `None` for a gap.
  - `endedBy i` is `true` when the segment has no value at slot `i` or at any slot after it. For a segment of `n` slots that is `i >= n`. It matters for a segment with no size: `takeThrough` ends such a segment by making `endedBy` true for every slot after the one that matched, and that is how whatever reads the segment knows where to stop.

Notice that with this representation, a gap can exist at the leaves, or at any parent node. We'll see later that operations like `filter` create gaps, without renumbering slots after the gap, so loops created from the same source will stay lined up after a filter.

### A few simple examples

This program takes the numbers up to ten million, multiplies each by 5, keeps the ones under ten million, and sums them:

``` unison :hide
example : '{Exception} Optional Float
example = do
  Loop.range 0 10000000
    |> Loop.map Nat.toFloat
    |> Loop.map (x -> x Float.* 5.0)
    |> Loop.filter (x -> x < 10000000.0)
    |> Loop.reduce 0.0 (Float.+)
    |> Loop.runOptional
```

``` ucm
scratch/main> run example

  Some 9.999995e12
```

`Loop.runOptional` runs it as one loop with no intermediate arrays. It runs at 3.6 billion elements per second with the JIT on, and 290 million elements per second with it off (measured on an Apple M6 chip).

Here's another example, the dot product of two `Float` arrays:

``` unison
dot : Loop p (Nest One) Float -> Loop p (Nest One) Float -> Loop p One Float
dot x y =
  Loop.zipExactWith (Float.*) x y |> Loop.reduce 0.0 (Float.+)

> noFail do Loop.runOptional (dot (Floats.vector [1.0, 2.0, 3.0]) (Floats.vector [4.0, 5.0, 6.0]))
> noFail do Loop.runOptional (dot (Floats.vector [1.0, 2.0, 3.0]) (Floats.vector [4.0, 5.0]))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + dot : Loop p (Nest One) Float
          -> Loop p (Nest One) Float
          -> Loop p One Float

  Run `update` to apply these changes to your codebase.

    5 | > noFail do Loop.runOptional (dot (Floats.vector [1.0, 2.0, 3.0]) (Floats.vector [4.0, 5.0, 6.0]))
          ⧩
          Some 32.0

    6 | > noFail do Loop.runOptional (dot (Floats.vector [1.0, 2.0, 3.0]) (Floats.vector [4.0, 5.0]))
          ⧩
          None
```

``` ucm :hide
scratch/main> update
```

`Floats.vector` is a helper that gives a loop of a list's elements. `Loop.zipExactWith` pairs two loops of one length, and for two of different lengths its result is a gap, so `dot` of vectors of different lengths is `None`. ([`zipWith`](#zipwith) ends at the shorter side instead, and [`alignWith`](#alignwith) ends at the longer side.)

Over two arrays of ten million elements this `dot` definition runs at 7.7 billion elements per second with the JIT on, and 4.4 billion with it off.

A loop can have more than one level. This multiplies a matrix by a vector. The matrix is a loop of two levels, with a segment for each row, and the vector is a loop of one. It is a dot product per row:

``` unison
matrixTimes : Loop p (Nest (Nest One)) Float -> Loop q (Nest One) Float -> Loop p (Nest One) Float
matrixTimes m v =
  Loop.zipWith (Float.*) m (Loop.across v m)
    |> Loop.reduce 0.0 (Float.+)

> Loop.toList (matrixTimes (Floats.matrix [[1.0, 2.0, 3.0], [4.0, 5.0, 6.0]]) (Floats.vector [1.0, 0.0, 2.0]))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + matrixTimes : Loop p (Nest (Nest One)) Float
                  -> Loop q (Nest One) Float
                  -> Loop p (Nest One) Float

  Run `update` to apply these changes to your codebase.

    6 | > Loop.toList (matrixTimes (Floats.matrix [[1.0, 2.0, 3.0], [4.0, 5.0, 6.0]]) (Floats.vector [1.0, 0.0, 2.0]))
          ⧩
          [7.0, 16.0]
```

``` ucm :hide
scratch/main> update
```

  - `Floats.matrix` is a helper that gives a loop of two levels from a list of rows, and `Floats.vector` a loop of one level from a list.
  - `Loop.across v m` is a helper that puts the vector along every row of the matrix: a loop in the matrix's space, whose slots hold the vector's elements. It is two lines over [`flatMap`](#flatmap).
  - `Loop.reduce` sums each segment and removes the level, so the result has a slot for each row.

For a matrix of 1,000 rows and 1,000 columns it runs at 10 billion matrix elements per second with the JIT on, and 1.9 billion with it off. Nothing is copied: the vector's elements are read where they are, once for each row.

Note: there is a more specialized `Floats.matrixMultiply` function which uses BLAS where available, and is 2-5x faster for multiplying a matrix by a vector, and about 20x faster for multiplying a matrix by a matrix. It doesn't support fusion like the `Loop` API does, though.

### The full API

Here's the full set of builtins for constructing and transforming `Loop` values. We'll cover each of these in detail.

**Constructing a loop**

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.scalar`](#scalar-and-expand) | `a -> Loop p One a` | A single scalar. |
| [`Loop.expand`](#scalar-and-expand) | `Loop p d Nat -> Loop p (Nest d) Nat` | Increase dimensionality by 1. Each slot under `n` becomes a segment with the range `0` to `n - 1`. |
| [`Loop.nats`](#nats) | `Loop p (Nest One) Nat` | `0, 1, 2, ...`: infinite loop of the natural numbers. |
| [`Loop.read`](#read) | `PrimitiveArray a -> Loop p d Nat -> Loop p d a` | The array's element at each index. An index out of bounds raises. |
| [`Loop.spread`](#broadcast-and-spread) | `Loop p One a -> Loop p d b -> Loop p d a` | Gives every slot of the second loop's space the scalar's value. |

**Transforming a loop**

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.map`](#map) | `(a -> b) -> Loop p d a -> Loop p d b` | Applies the function to each value. Gaps stay gaps. |
| [`Loop.filter`](#filter) | `(a -> Boolean) -> Loop p d a -> Loop p d a` | Turns each value that fails the test into a gap. Slots keep their indices. |
| [`Loop.somes`](#somes) | `Loop p d (Optional a) -> Loop p d a` | `Some x` becomes `x`, and `None` becomes a gap. |
| [`Loop.takeThrough`](#takethrough) | `(a -> Boolean) -> Loop p d a -> Loop p d a` | Keeps each segment up to and including its first value that passes the test. |
| [`Loop.scan`](#scan) | `a -> (a -> a -> a) -> Loop p d a -> Loop p d a` | The running combination of each segment. The function must be associative, with the first argument its identity. |
| [`Loop.scanLeft`](#scanleft) | `b -> (b -> a -> b) -> Loop p d a -> Loop p d b` | The running left fold of each segment, with any function. Slower than `scan`. |
| [`Loop.zipWith`](#zipwith) | `(a -> b -> c) -> Loop p d a -> Loop p d b -> Loop p d c` | Combines two loops slot by slot. Segments of different lengths give the shorter. |
| [`Loop.alignWith`](#alignwith) | `(a -> c) -> (b -> c) -> (a -> b -> c) -> Loop p d a -> Loop p d b -> Loop p d c` | Combines two loops slot by slot, keeping slots that only one side has. Segments of different lengths give the longer. |
| [`Loop.zipExactWith`](#zipexactwith) | `(a -> b -> c) -> Loop p d a -> Loop p d b -> Loop p d c` | Like `zipWith`, but segments of different lengths give a gap in the parent slot. |
| [`Loop.index`](#index) | `Loop p d a -> Loop p d Nat` | Each slot's index in its segment, at gaps too. |
| [`Loop.searchSorted`](#searchsorted) | `PrimitiveArray a -> Loop p d a -> Loop p d Nat` | For each value, how many elements of the sorted array are less than it. |

**Reducing a level**

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.reduce`](#reduce) | `a -> (a -> a -> a) -> Loop p (Nest d) a -> Loop p d a` | Combines each segment into its parent's slot. The function must be associative and commutative, with the first argument its identity. |
| [`Loop.fold`](#fold) | `b -> (b -> a -> b) -> Loop p (Nest d) a -> Loop p d b` | Folds each segment from the left into its parent's slot, with any function. Slower than `reduce`. |

**Making and joining levels**

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.flatMap`](#flatmap) | `(Loop Var One a -> Loop Var (Nest One) b) -> Loop p d a -> Loop p (Nest d) b` | A new level: under each slot, the loop the function gives for the slot's value. |
| [`Loop.var`](#flatmap) | `Loop p d a -> Loop Var d a` | A loop from outside a function given to `flatMap`, for use inside it. |
| [`Loop.flatten`](#flatten) | `Loop p (Nest (Nest d)) a -> Loop p (Nest d) a` | The two deepest levels as one: under each slot, its segments end to end. |
| [`Loop.parents`](#parents) | `Loop p (Nest d) a -> Loop p d ()` | A slot for each segment of the deepest level. |

**Everything else**

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.broadcast`](#broadcast-and-spread) | `Loop p d a -> Loop p (Nest d) b -> Loop p (Nest d) a` | Gives each slot of the second loop's space its parent's value from the first. |
| [`Loop.collectBoxed`](#results-and-sinks) | `Loop p d a -> Loop p One (ImmutableArray a)` | A new boxed array of the loop's values, for elements of any type. |
| [`Loop.runOptional`](#results-and-sinks) | `Loop () One r ->{Exception} Optional r` | Runs the loop. Gives the scalar's value, or `None` if its slot is a gap. |

You can consume a `Loop` using a `Sink`. Here are the functions:

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.Sink.into`](#sinks) | `MutablePrimitiveArray g a -> Nat -> Loop () d a -> Sink g Nat` | Writes slot `i` to the array at the offset plus `i`, leaving the element alone at a gap. Its result is the number of slots. |
| [`Loop.Sink.collect`](#sinks) | `(Nat ->{g} MutablePrimitiveArray g a) -> Loop () d a -> Sink g (MutablePrimitiveArray g a)` | Makes a new array, with the given function, of the loop's values in order. |
| [`Loop.Sink.scatterWith`](#sinks) | `(a -> b -> a) -> MutablePrimitiveArray g a -> Loop () d Nat -> Loop () d b -> Sink g ()` | For each index `i` and value `v`, sets `dst[i]` to `f dst[i] v`. |
| [`Loop.Sink.valueOptional`](#sinks) | `Loop () One r -> Sink g (Optional r)` | Writes nothing. Its result is the scalar's value, or `None`. |
| [`Loop.Sink.pure`](#sinks) | `r -> Sink g r` | Writes nothing. Its result is the given value. |
| [`Loop.Sink.map`](#sinks) | `(a ->{Exception} b) -> Sink g a -> Sink g b` | Applies a function to a sink's result. |
| [`Loop.Sink.map2`](#sinks) | `(a -> b ->{Exception} c) -> Sink g a -> Sink g b -> Sink g c` | Combines two sinks, so that both are filled by one pass. |
| [`Loop.Sink.run`](#sinks) | `Sink g r ->{g, Exception} r` | Runs a sink: does its writes and gives its result. |

The types are `Loop p d a`, the depths `Loop.Nest` and `Loop.One`, the marker `Loop.Var`, and `Loop.Sink g r`, which describes writes into arrays of region `g` and a result `r`.

### Helpers for the examples

`Loop.runOptional` gives a scalar loop's value, or `None` if its slot is a gap. A few
operations are not builtins but a line or two over them. These are used throughout, and
are defined in [`README/prelude.md`](README/prelude.md):

| Helper | What it gives |
| --- | --- |
| `noFail` | Runs a computation, treating a failure (an index out of bounds) as a bug. |
| `Loop.range start stop` | The numbers from `start` up to, but not including, `stop`, in a root. |
| `Loop.fromArray a` | The elements of an array, in a root. |
| `Loop.run` | A scalar loop's value, raising if its slot is a gap. |
| `Loop.toList` | The values of a root, in order, without its gaps. |
| `Loop.optionals` | Every slot as `Some` of its value, or `None` for a gap. (How this works is under [`alignWith`](#alignwith).) |
| `Loop.toSlots` | The slots of a root, gaps included. |
| `Loop.rows` | The segments of a loop of depth 2, each as a list of its values. |
| `Loop.under v l` | A copy of the root loop `v` under every slot of `l`, as a new level. |
| `Loop.across v c` | The root loop `v` along every segment of `c`, as far as the shorter of the two. |
| `Floats.vector` | The elements of a list of floats, in a root. |
| `Floats.matrix` | A loop of depth 2 from a list of rows of floats: a segment for each row. |

``` unison
> Loop.toList (Loop.range 0 5)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Loop.toList (Loop.range 0 5)
          ⧩
          [0, 1, 2, 3, 4]
```

`Loop.toList` builds a list one element at a time, so it is for looking at small loops.
A `range` alone, reduced to a sum, runs at 77 billion elements per second.

## Making loops

### `scalar` and `expand`

`Loop.scalar x` is the scalar space's one slot, holding `x`. `Loop.expand` goes one level
down: under each slot holding a length `n` it puts a segment of `n` slots, holding `0` to
`n - 1`. A gap gets no segment (a parent gap). `Loop.range` above is `expand` of a scalar, with the start added to each slot when the start is not 0.

``` ucm
scratch/main> view reference.Loop.scalar reference.Loop.expand

  reference.Loop.expand :
    reference.Loop p d Nat
    -> reference.Loop p (reference.Nest d) Nat
  reference.Loop.expand l =
    Nest (mapSlots (Optional.map rangeSeg) l)

  reference.Loop.scalar : a -> reference.Loop p reference.One a
  reference.Loop.scalar x = One (Some x)
```

``` unison
-- a segment of 0, 1, 2 and 3 slots under the four slots of a range
> Loop.rows (Loop.expand (Loop.range 0 4))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    2 | > Loop.rows (Loop.expand (Loop.range 0 4))
          ⧩
          [[], [0], [0, 1], [0, 1, 2]]
```

An `expand` of rows of 16 slots, each row summed, runs at 5.3 billion elements per second.

### `read`

`Loop.read array indices` reads the array at each index. It is a gather: the indices can be
any loop of `Nat`s. An index out of bounds raises an `Exception`. Indices that are a range
plus an offset are checked once, before the loop runs, and the read is a plain sequential
load.

``` ucm
scratch/main> view reference.Loop.read

  reference.Loop.read :
    data.Array a
    -> reference.Loop p d Nat
    -> reference.Loop p d a
  reference.Loop.read xs =
    mapSlots (Optional.map (i -> orBug do data.Array.read xs i))
```

``` unison
xs = PrimitiveArray.Nats.fromList [10, 20, 30, 40]

> Loop.toList (Loop.read xs (Loop.range 0 4))
> Loop.toList (Loop.read xs (Loop.read (PrimitiveArray.Nats.fromList [3, 0, 3]) (Loop.range 0 3)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + xs : PrimitiveArray Nat

  Run `update` to apply these changes to your codebase.

    3 | > Loop.toList (Loop.read xs (Loop.range 0 4))
          ⧩
          [10, 20, 30, 40]

    4 | > Loop.toList (Loop.read xs (Loop.read (PrimitiveArray.Nats.fromList [3, 0, 3]) (Loop.range 0 3)))
          ⧩
          [40, 10, 40]
```

A sequential read, summed, runs at 10 billion elements per second. A gather through an array of indices runs
at 1.8 billion elements per second.

A loop reads immutable arrays. To read a mutable array without copying it, use
`MutablePrimitiveArray.unsafeFreeze`; see [Reads and writes](#reads-and-writes).

### `searchSorted`

`Loop.searchSorted sorted values` gives, for each value, the number of elements of the
sorted array that are less than it, which is where the value would be inserted. The order
is the one the array's sort uses: for floats, `-0.0` is before `+0.0` and every NaN is
equal and last. The reference's version takes the order as an argument.

``` ucm
scratch/main> view reference.Loop.searchSortedBy

  reference.Loop.searchSortedBy :
    (a -> a -> Boolean)
    -> data.Array a
    -> reference.Loop p d a
    -> reference.Loop p d Nat
  reference.Loop.searchSortedBy before sorted =
    place q =
      use Nat + /
      go lo m =
        if Nat.eq m 0 then lo
        else
          h = m / 2
          if before (orBug do data.Array.read sorted (lo + h)) q then
            go (lo + h + 1) (Nat.drop m (h + 1))
          else go lo h
      go 0 (data.Array.size sorted)
    mapSlots (Optional.map place)
```

``` unison
bounds = PrimitiveArray.Nats.fromList [10, 20, 30]

> Loop.toList (Loop.searchSorted bounds (Loop.fromArray (PrimitiveArray.Nats.fromList [5, 20, 25, 99])))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + bounds : PrimitiveArray Nat

  Run `update` to apply these changes to your codebase.

    3 | > Loop.toList (Loop.searchSorted bounds (Loop.fromArray (PrimitiveArray.Nats.fromList [5, 20, 25, 99])))
          ⧩
          [0, 1, 2, 3]
```

100,000 values searched in a sorted array of 1,024 run at 130 million elements per second.

### `index`

`Loop.index l` holds each slot's index in its segment. It has a value at every slot of
every segment, gaps included, so it is also how a gap is given a value.

``` ucm
scratch/main> view reference.Loop.index

  reference.Loop.index :
    reference.Loop p d a -> reference.Loop p d Nat
  reference.Loop.index = 
    mapSegments cases
      Seg (Some n) _ _ -> sized n (i -> Some i)
      Seg None ended _ ->
        Seg None ended (i -> (if ended i then None else Some i))
```

``` unison
use Universal < > <= >= ==

> Loop.toList (Loop.index (Loop.filter (x -> x > 15) (Loop.fromArray (PrimitiveArray.Nats.fromList [10, 20, 30]))))
> Loop.rows (Loop.index (Loop.expand (Loop.range 0 4)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    3 | > Loop.toList (Loop.index (Loop.filter (x -> x > 15) (Loop.fromArray (PrimitiveArray.Nats.fromList [10, 20, 30]))))
          ⧩
          [0, 1, 2]

    4 | > Loop.rows (Loop.index (Loop.expand (Loop.range 0 4)))
          ⧩
          [[], [0], [0, 1], [0, 1, 2]]
```

### `nats`

`Loop.nats` is `0, 1, 2, ...`: one segment with no last slot. Zipped with a loop that has a
length, it numbers that loop's slots. On its own it has to be cut by `takeThrough` before
anything reads it whole; reading an endless loop whole raises. Once it is cut, it is a
segment like any other, as long as the slots up to and including the first match: it can be
reduced, expanded, numbered with `Loop.index` and written with `Loop.Sink.into`.

``` ucm
scratch/main> view reference.Loop.nats

  reference.Loop.nats :
    reference.Loop p (reference.Nest reference.One) Nat
  reference.Loop.nats =
    Nest (One (Some (Seg None (_ -> false) (i -> Some i))))
```

``` unison
use Universal < > <= >= ==

> Loop.toList (Loop.zipWith (i x -> (i, x)) Loop.nats (Loop.fromArray (PrimitiveArray.Nats.fromList [7, 8, 9])))
> Loop.toList (Loop.takeThrough (i -> i >= 4) Loop.nats)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    3 | > Loop.toList (Loop.zipWith (i x -> (i, x)) Loop.nats (Loop.fromArray (PrimitiveArray.Nats.fromList [7, 8, 9])))
          ⧩
          [(0, 7), (1, 8), (2, 9)]

    4 | > Loop.toList (Loop.takeThrough (i -> i >= 4) Loop.nats)
          ⧩
          [0, 1, 2, 3, 4]
```

## Within a space

These operations give a loop in the same space as their argument: the same segments, slot
for slot.

### `map`

``` ucm
scratch/main> view reference.Loop.map

  reference.Loop.map :
    (a -> b) -> reference.Loop p d a -> reference.Loop p d b
  reference.Loop.map f = mapSlots (Optional.map f)
```

``` unison
> Loop.toList (Loop.map (x -> x Nat.* 2 + 1) (Loop.range 0 5))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Loop.toList (Loop.map (x -> x Nat.* 2 + 1) (Loop.range 0 5))
          ⧩
          [1, 3, 5, 7, 9]
```

A `map` of an array's elements, summed, runs at 10 billion elements per second. A `map` written into a new
array runs at 2.8 billion elements per second.

### `filter`

`Loop.filter` turns the slots that fail the test into gaps. It does not remove them. What
comes after sees the same slots at the same paths, so a filtered loop still lines up with
the loop it came from. Gaps are dropped only where results are produced: a `reduce` skips
them, and `collect` packs the values that remain.

``` ucm
scratch/main> view reference.Loop.filter

  reference.Loop.filter :
    (a -> Boolean)
    -> reference.Loop p d a
    -> reference.Loop p d a
  reference.Loop.filter keep = mapSlots (Optional.filter keep)
```

``` unison
use Universal < > <= >= ==

evens = Loop.filter (x -> Nat.mod x 2 == 0) (Loop.range 0 6)

> Loop.toSlots evens
> Loop.toList evens
> Loop.toSlots (Loop.zipWith (+) evens (Loop.range 0 6))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + evens : Loop p (Nest One) Nat

  Run `update` to apply these changes to your codebase.

    5 | > Loop.toSlots evens
          ⧩
          [Some 0, None, Some 2, None, Some 4, None]

    6 | > Loop.toList evens
          ⧩
          [0, 2, 4]

    7 | > Loop.toSlots (Loop.zipWith (+) evens (Loop.range 0 6))
          ⧩
          [Some 0, None, Some 4, None, Some 8, None]
```

A `filter`, then a `map`, then a sum runs at 2.3 billion elements per second.

### `somes`

`Loop.somes` takes a loop of `Optional`s: a slot holding `Some x` holds `x`, and a slot
holding `None` becomes a gap. A `map` to an `Optional` followed by `somes` is a map and a
filter in one function.

``` ucm
scratch/main> view reference.Loop.somes

  reference.Loop.somes :
    reference.Loop p d (Optional a) -> reference.Loop p d a
  reference.Loop.somes = mapSlots Optional.flatten
```

``` unison
use Universal < > <= >= ==

half x = if Nat.mod x 2 == 0 then Some (x Nat./ 2) else None

> Loop.toSlots (Loop.somes (Loop.map half (Loop.range 0 6)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + half : Nat -> Optional Nat

  Run `update` to apply these changes to your codebase.

    5 | > Loop.toSlots (Loop.somes (Loop.map half (Loop.range 0 6)))
          ⧩
          [Some 0, None, Some 1, None, Some 2, None]
```

This pipeline, summed, runs at 760 million elements per second.

### `takeThrough`

`Loop.takeThrough p` keeps each segment up to and including its first slot that passes
`p`. The slots after it are gaps. It is how a loop ends early, and the only way to end
`Loop.nats`.

``` ucm
scratch/main> view reference.Loop.takeThrough

  reference.Loop.takeThrough :
    (a -> Boolean)
    -> reference.Loop p d a
    -> reference.Loop p d a
  reference.Loop.takeThrough p =
    cutSeg : Seg a -> Seg a
    cutSeg = cases
      Seg None ended f ->
        passed i =
          go j =
            if Nat.gteq j i then false
            else
              match f j with
                Some x | p x -> true
                _      -> go (Nat.increment j)
          go 0
        Seg
          None
          (i -> ended i || passed i)
          (i -> (if passed i then None else f i))
      s ->
        step = cases
          (true, out), _   -> (true, out :+ None)
          (_, out), Some x -> (p x, out :+ Some x)
          (_, out), None   -> (false, out :+ None)
        (_, kept) = foldLeft step (false, []) (Seg.toList s)
        sized
          (Seg.size s) (j -> Optional.flatten (List.at j kept))
    mapSegments cutSeg
```

``` unison
use Universal < > <= >= ==

> Loop.toSlots (Loop.takeThrough (x -> x >= 3) (Loop.range 0 6))

-- the first power of two above 1000: nothing after it is computed
> Loop.toList (Loop.filter (x -> x > 1000) (Loop.takeThrough (x -> x > 1000) (Loop.map (Nat.pow 2) Loop.nats)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    3 | > Loop.toSlots (Loop.takeThrough (x -> x >= 3) (Loop.range 0 6))
          ⧩
          [Some 0, Some 1, Some 2, Some 3, None, None]

    6 | > Loop.toList (Loop.filter (x -> x > 1000) (Loop.takeThrough (x -> x > 1000) (Loop.map (Nat.pow 2) Loop.nats)))
          ⧩
          [1024]
```

A search for the first element above a bound, found at the last of 100,000 elements, runs
at 2.0 billion elements per second.

### `scan`

`Loop.scan z f` is the running combination of each segment: slot `i` holds the combination
of slots `0` to `i`. A gap stays a gap and contributes `z`. `f` must be associative and `z`
its identity, because the order in which elements are combined is a fixed tree, not left to
right ([Orders](#orders)). Each segment is scanned on its own.

``` ucm
scratch/main> view reference.Loop.scan

  reference.Loop.scan :
    a
    -> (a -> a -> a)
    -> reference.Loop p d a
    -> reference.Loop p d a
  reference.Loop.scan z f =
    use reference List.map
    scanSeg : Seg a -> Seg a
    scanSeg = cases
      Seg None ended h ->
        at j =
          use Nat * + / <=
          xs =
            List.map
              (i -> (if i <= j then getOrElse z (h i) else z))
              (List.range 0 ((j / 8 + 1) * 8))
          unsafeAt j (scanList z f xs)
        Seg None ended (j -> Optional.map (_ -> at j) (h j))
      s0 ->
        s = Seg.materialize s0
        sums =
          scanList z f (List.map (getOrElse z) (Seg.toList s))
        (Seg k ended h) = s
        Seg
          k
          ended
          (j -> Optional.map (_ -> unsafeAt j sums) (h j))
    mapSegments scanSeg
```

``` unison
use Universal < > <= >= ==

> Loop.toList (Loop.scan 0 (+) (Loop.range 0 6))
> Loop.toSlots (Loop.scan 0 (+) (Loop.filter (x -> Nat.mod x 3 < 2) (Loop.range 0 6)))
> Loop.rows (Loop.scan 0 (+) (Loop.expand (Loop.range 0 5)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    3 | > Loop.toList (Loop.scan 0 (+) (Loop.range 0 6))
          ⧩
          [0, 1, 3, 6, 10, 15]

    4 | > Loop.toSlots (Loop.scan 0 (+) (Loop.filter (x -> Nat.mod x 3 < 2) (Loop.range 0 6)))
          ⧩
          [Some 0, Some 1, None, Some 4, Some 8, None]

    5 | > Loop.rows (Loop.scan 0 (+) (Loop.expand (Loop.range 0 5)))
          ⧩
          [[], [0], [0, 1], [0, 1, 3], [0, 1, 3, 6]]
```

A running sum of floats written into a new array runs at 2.5 billion elements per second.

### `scanLeft`

`Loop.scanLeft z f` is the running left fold of each segment, with any function and any
accumulator type. A gap stays a gap and passes the accumulator on. It runs one slot after
another within a segment, so it is slower than `scan`.

``` ucm
scratch/main> view reference.Loop.scanLeft

  reference.Loop.scanLeft :
    b
    -> (b -> a -> b)
    -> reference.Loop p d a
    -> reference.Loop p d b
  reference.Loop.scanLeft z f =
    scanSeg : Seg a -> Seg b
    scanSeg = cases
      Seg None ended h ->
        step acc = cases
          Some x -> f acc x
          None   -> acc
        upTo j =
          foldLeft
            step
            z
            (reference.List.map
              h (List.range 0 (Nat.increment j)))
        Seg None ended (j -> Optional.map (_ -> upTo j) (h j))
      s ->
        step = cases
          (acc, out), Some x ->
            acc' = f acc x
            (acc', out :+ Some acc')
          (acc, out), None   -> (acc, out :+ None)
        (_, outs) = foldLeft step (z, []) (Seg.toList s)
        sized
          (Seg.size s) (j -> Optional.flatten (List.at j outs))
    mapSegments scanSeg
```

``` unison
-- Fibonacci numbers: the accumulator is a pair
fibs n = Loop.map (cases (a, _) -> a) (Loop.scanLeft (0, 1) (cases (a, b), _ -> (b, a + b)) (Loop.range 0 n))

> Loop.toList (fibs 12)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + fibs : Nat -> Loop p (Nest One) Nat

  Run `update` to apply these changes to your codebase.

    4 | > Loop.toList (fibs 12)
          ⧩
          [1, 1, 2, 3, 5, 8, 13, 21, 34, 55, 89, 144]
```

A `scanLeft` that carries a pair of numbers, as here, runs at 3.4 billion elements per second.

## Combining two loops

Two loops of the same depth combine slot by slot. Loops of different depths don't
combine: that is a type error. When the two loops are in the same space, the three
operations below give the same slots. They differ only where two segments under one parent
slot have different lengths.

| Operation | Where lengths differ | A gap where |
| --- | --- | --- |
| `zipWith` | the shorter segment | either side has a gap |
| `alignWith` | the longer segment | both sides have a gap |
| `zipExactWith` | no segment: a gap in the parent slot | either side has a gap |

### `zipWith`

The intersection. A slot has a value where both sides do, so a filter on either side
filters the result.

``` ucm
scratch/main> view reference.Loop.zipWith reference.Loop.zipSlots reference.Seg.zipWith

  reference.Loop.zipSlots :
    (Optional a -> Optional b -> Optional c)
    -> reference.Loop p d a
    -> reference.Loop p d b
    -> reference.Loop p d c
  reference.Loop.zipSlots f m n =
    match m with
      One o -> One (f o (scalarSlot n))
      Nest p ->
        Nest
          (reference.Loop.zipSlots
            (Optional.map2 (Seg.zipWith f)) p (parent n))

  reference.Loop.zipWith :
    (a -> b -> c)
    -> reference.Loop p d a
    -> reference.Loop p d b
    -> reference.Loop p d c
  reference.Loop.zipWith f = zipSlots (Optional.map2 f)

  reference.Seg.zipWith :
    (Optional a -> Optional b -> Optional c)
    -> Seg a
    -> Seg b
    -> Seg c
  reference.Seg.zipWith f = cases
    Seg n d g, Seg m e h ->
      shorter = match (n, m) with
        (Some a, Some b) -> Some (Nat.min a b)
        (None, b)        -> b
        (a, None)        -> a
      Seg shorter (i -> d i || e i) (i -> f (g i) (h i))
```

``` unison
> Loop.toList (Loop.zipWith (+) (Loop.range 0 3) (Loop.range 0 3))
> Loop.toList (Loop.zipWith (+) (Loop.range 0 3) (Loop.range 0 5))

-- rows of lengths 2, 1, 3 against rows of 2, 2, 3
left = Loop.expand (Loop.fromArray (PrimitiveArray.Nats.fromList [2, 1, 3]))
right = Loop.expand (Loop.fromArray (PrimitiveArray.Nats.fromList [2, 2, 3]))

> Loop.rows left
> Loop.rows right
> Loop.rows (Loop.zipWith (+) left right)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + left  : Loop p (Nest (Nest One)) Nat
  + right : Loop p (Nest (Nest One)) Nat

  Run `update` to apply these changes to your codebase.

    1 | > Loop.toList (Loop.zipWith (+) (Loop.range 0 3) (Loop.range 0 3))
          ⧩
          [0, 2, 4]

    2 | > Loop.toList (Loop.zipWith (+) (Loop.range 0 3) (Loop.range 0 5))
          ⧩
          [0, 2, 4]

    8 | > Loop.rows left
          ⧩
          [[0, 1], [0], [0, 1, 2]]

    9 | > Loop.rows right
          ⧩
          [[0, 1], [0, 1], [0, 1, 2]]

    10 | > Loop.rows (Loop.zipWith (+) left right)
           ⧩
           [[0, 2], [0], [0, 2, 4]]
```

``` ucm :hide
scratch/main> update
```

A dot product of two arrays of one length runs at 7.9 billion elements per second. With lengths `n` and
`n - 1` it runs at 7.9 billion elements per second: the loop is as long as the shorter side, and
nothing else changes. Rows of different lengths zipped and summed run at
4.6 billion elements per second.

### `alignWith`

The union. It takes three functions: for a value on the left only, on the right only, and
on both. A slot is a gap only where both sides are. Past the end of the shorter segment,
that side counts as a gap.

``` ucm
scratch/main> view reference.Loop.alignWith reference.Loop.alignSlots reference.Seg.alignWith

  reference.Loop.alignSlots :
    (Optional a -> Optional b -> Optional c)
    -> reference.Loop p d a
    -> reference.Loop p d b
    -> reference.Loop p d c
  reference.Loop.alignSlots f m n = match m with
    One o  -> One (f o (scalarSlot n))
    Nest p ->
      use Seg map
      segs = cases
        Some s, Some t -> Some (Seg.alignWith f s t)
        Some s, None   -> Some (map (x -> f x None) s)
        None, Some t   -> Some (map (y -> f None y) t)
        None, None     -> None
      Nest (reference.Loop.alignSlots segs p (parent n))

  reference.Loop.alignWith :
    (a -> c)
    -> (b -> c)
    -> (a -> b -> c)
    -> reference.Loop p d a
    -> reference.Loop p d b
    -> reference.Loop p d c
  reference.Loop.alignWith left right both = alignSlots cases
    Some x, Some y -> Some (both x y)
    Some x, None   -> Some (left x)
    None, Some y   -> Some (right y)
    None, None     -> None

  reference.Seg.alignWith :
    (Optional a -> Optional b -> Optional c)
    -> Seg a
    -> Seg b
    -> Seg c
  reference.Seg.alignWith f = cases
    Seg n d g, Seg m e h ->
      longer = match (n, m) with
        (Some a, Some b) -> Some (if Nat.gt a b then a else b)
        _                -> None
      Seg
        longer
        (i -> d i && e i)
        (i ->
          f
            (if d i then None else g i)
            (if e i then None else h i))
```

``` unison
> Loop.toList (Loop.alignWith (x -> x) (y -> y Nat.* 10) (+) (Loop.range 0 2) (Loop.range 0 4))
> Loop.rows (Loop.alignWith (x -> x) (y -> y Nat.* 10) (+) left right)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Loop.toList (Loop.alignWith (x -> x) (y -> y Nat.* 10) (+) (Loop.range 0 2) (Loop.range 0 4))
          ⧩
          [0, 2, 20, 30]

    2 | > Loop.rows (Loop.alignWith (x -> x) (y -> y Nat.* 10) (+) left right)
          ⧩
          [[0, 2], [0, 10], [0, 2, 4]]
```

`Loop.optionals` above is an `alignWith` against `Loop.index`, which has a value at every
slot: a slot with a value on both sides is `Some`, and a slot only `index` has is `None`.

Under a parent gap on one side, the other side's segment is kept whole. Two derived
operations are `alignWith`s:

``` unison
use Universal < > <= >= ==

-- The first loop's value where it has one, else the second's.
Loop.orElse : Loop p d a -> Loop p d a -> Loop p d a
Loop.orElse = Loop.alignWith (x -> x) (y -> y) (x _ -> x)

-- Every gap in a segment holds z. A parent gap has no segment, so it stays a gap.
Loop.fill : a -> Loop p d a -> Loop p d a
Loop.fill z l = Loop.orElse l (Loop.map (_ -> z) (Loop.index l))

xs = Loop.range 0 6
small = Loop.filter (x -> x < 2) xs
big = Loop.map (x -> x Nat.* 10) (Loop.filter (x -> x > 3) xs)

> Loop.toSlots (Loop.orElse small big)
> Loop.toList (Loop.fill 99 (Loop.orElse small big))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + big         : Loop p (Nest One) Nat
  + Loop.fill   : a -> Loop p d a -> Loop p d a
  + Loop.orElse : Loop p d a -> Loop p d a -> Loop p d a
  + small       : Loop p (Nest One) Nat
  + xs          : Loop p (Nest One) Nat

  Run `update` to apply these changes to your codebase.

    15 | > Loop.toSlots (Loop.orElse small big)
           ⧩
           [Some 0, Some 1, None, None, Some 40, Some 50]

    16 | > Loop.toList (Loop.fill 99 (Loop.orElse small big))
           ⧩
           [0, 1, 99, 99, 40, 50]
```

``` ucm :hide
scratch/main> update
```

An `alignWith` of two arrays of one length, summed, runs at 8.0 billion elements per second. With lengths
`n` and `n - 1` it runs at 1.1 billion elements per second, because each side is then read one element
at a time. An `orElse` of two complementary filters runs at 2.8 billion elements per second.

### `zipExactWith`

The exact intersection: where two segments under one parent slot have different lengths,
the parent slot becomes a gap and there is no segment. It is how a program says that two
shapes must match, and it finds out where they don't from the gaps. Nothing raises.

``` ucm
scratch/main> view reference.Loop.zipExactWith reference.Loop.exactSlots

  reference.Loop.exactSlots :
    (Optional a -> Optional b -> Optional c)
    -> reference.Loop p d a
    -> reference.Loop p d b
    -> reference.Loop p d c
  reference.Loop.exactSlots f m n =
    match m with
      One o -> One (f o (scalarSlot n))
      Nest p ->
        segs s t =
          match (s, t) with
            (Some s, Some t)| sameLength s t  ->
              Some (Seg.zipWith f s t)
            _ -> None
        Nest (reference.Loop.exactSlots segs p (parent n))

  reference.Loop.zipExactWith :
    (a -> b -> c)
    -> reference.Loop p d a
    -> reference.Loop p d b
    -> reference.Loop p d c
  reference.Loop.zipExactWith f = exactSlots (Optional.map2 f)
```

In a nested space only the rows that differ are dropped. A `reduce` gives a gap for each
dropped row, and `alignWith` can fill it:

``` unison
exact = Loop.zipExactWith (+) left right
sums = Loop.reduce 0 (+) exact

> Loop.rows exact
> Loop.toSlots sums
> Loop.toList (Loop.alignWith (s -> s) (_ -> 999) (s _ -> s) sums (Loop.range 0 3))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + exact : Loop p (Nest (Nest One)) Nat
  + sums  : Loop p (Nest One) Nat

  Run `update` to apply these changes to your codebase.

    4 | > Loop.rows exact
          ⧩
          [[0, 2], [0, 2, 4]]

    5 | > Loop.toSlots sums
          ⧩
          [Some 2, None, Some 6]

    6 | > Loop.toList (Loop.alignWith (s -> s) (_ -> 999) (s _ -> s) sums (Loop.range 0 3))
          ⧩
          [2, 999, 6]
```

At a root the one parent is the scalar slot, so a difference in length leaves no slots at
all, and a `reduce` of it is a gap: `Loop.runOptional` gives `None`.

``` unison
> noFail do Loop.runOptional (Loop.reduce 0 (+) (Loop.zipExactWith (+) (Loop.range 0 3) (Loop.range 0 3)))
> noFail do Loop.runOptional (Loop.reduce 0 (+) (Loop.zipExactWith (+) (Loop.range 0 3) (Loop.range 0 4)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > noFail do Loop.runOptional (Loop.reduce 0 (+) (Loop.zipExactWith (+) (Loop.range 0 3) (Loop.range 0 3)))
          ⧩
          Some 6

    2 | > noFail do Loop.runOptional (Loop.reduce 0 (+) (Loop.zipExactWith (+) (Loop.range 0 3) (Loop.range 0 4)))
          ⧩
          None
```

A `zipExactWith` of two arrays of one length, summed, runs at 7.9 billion elements per second.

## Across levels

### `reduce`

`Loop.reduce z f` combines each segment into its parent's slot, so the result is one level
up. A gap contributes `z`, an empty segment gives `z`, and a parent gap gives a gap. `f`
must be associative and commutative, and `z` its identity: the elements are combined in a
fixed tree ([Orders](#orders)), which is what lets a reduction run eight elements at a time and still
give the same bits everywhere.

``` ucm
scratch/main> view reference.Loop.reduce

  reference.Loop.reduce :
    a
    -> (a -> a -> a)
    -> reference.Loop p (reference.Nest d) a
    -> reference.Loop p d a
  reference.Loop.reduce z f l =
    group seg =
      reduceList
        z f (reference.List.map (getOrElse z) (Seg.toList seg))
    mapSlots (Optional.map group) (parent l)
```

``` unison
use Universal < > <= >= ==

> noFail do Loop.run (Loop.reduce 0 (+) (Loop.range 0 5))

-- each row's sum: an empty row gives 0
> Loop.toList (Loop.reduce 0 (+) (Loop.expand (Loop.range 0 5)))

-- a parent gap gives a gap
> Loop.toSlots (Loop.reduce 0 (+) (Loop.expand (Loop.filter (n -> Nat.mod n 3 < 2) (Loop.range 0 5))))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    3 | > noFail do Loop.run (Loop.reduce 0 (+) (Loop.range 0 5))
          ⧩
          10

    6 | > Loop.toList (Loop.reduce 0 (+) (Loop.expand (Loop.range 0 5)))
          ⧩
          [0, 0, 1, 3, 6]

    9 | > Loop.toSlots (Loop.reduce 0 (+) (Loop.expand (Loop.filter (n -> Nat.mod n 3 < 2) (Loop.range 0 5))))
          ⧩
          [Some 0, Some 0, None, Some 3, Some 6]
```

A sum of an array of floats runs at 16 billion elements per second. Sums of rows of 16 run at
5.3 billion elements per second.

### `fold`

`Loop.fold z f` folds each segment from the left, in order, skipping gaps, with any
function and any accumulator type. It needs no law of `f`. It runs one slot after another,
so where `f` is associative and commutative `reduce` is faster.

``` ucm
scratch/main> view reference.Loop.fold

  reference.Loop.fold :
    b
    -> (b -> a -> b)
    -> reference.Loop p (reference.Nest d) a
    -> reference.Loop p d b
  reference.Loop.fold z f l =
    step acc = cases
      Some x -> f acc x
      None   -> acc
    fold seg = foldLeft step z (Seg.toList seg)
    mapSlots (Optional.map fold) (parent l)
```

``` unison
use Universal < > <= >= ==

> noFail do Loop.run (Loop.fold "" (acc x -> acc Text.++ Nat.toText x) (Loop.range 0 5))

-- a count and a sum in one accumulator
> noFail do Loop.run (Loop.fold (0, 0) (cases (n, s), x -> (n + 1, s + x)) (Loop.filter (x -> x > 1) (Loop.range 0 5)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    3 | > noFail do Loop.run (Loop.fold "" (acc x -> acc Text.++ Nat.toText x) (Loop.range 0 5))
          ⧩
          "01234"

    6 | > noFail do Loop.run (Loop.fold (0, 0) (cases (n, s), x -> (n + 1, s + x)) (Loop.filter (x -> x > 1) (Loop.range 0 5)))
          ⧩
          (3, 9)
```

A `fold` whose accumulator is a pair of numbers, as in the second example, runs at
6.8 billion elements per second. A `fold` that builds `Text`, as in the first, takes the
[generic path](#what-runs-fast), at 3.1 million elements per second.

### `broadcast` and `spread`

`Loop.broadcast parent child` gives each slot of the child's space its parent's value. The
second argument only supplies the space. `Loop.spread` does the same from the scalar space
down to a loop of any depth.

``` ucm
scratch/main> view reference.Loop.broadcast reference.Loop.spread

  reference.Loop.broadcast :
    reference.Loop p d a
    -> reference.Loop p (reference.Nest d) b
    -> reference.Loop p (reference.Nest d) a
  reference.Loop.broadcast a c =
    spread x =
      Optional.map (Seg.map (y -> Optional.map2 (v _ -> v) x y))
    Nest (zipSlots spread a (parent c))

  reference.Loop.spread :
    reference.Loop p reference.One a
    -> reference.Loop p d b
    -> reference.Loop p d a
  reference.Loop.spread v t =
    x = scalarSlot v
    mapSlots (y -> Optional.map2 (a _ -> a) x y) t
```

``` unison
use Universal < > <= >= ==

lens = Loop.fromArray (PrimitiveArray.Nats.fromList [2, 0, 3])
js = Loop.expand lens

-- each row's length, on each of its slots
> Loop.rows (Loop.broadcast lens js)

-- each element less the smallest
smallest = Loop.reduce 1000 (x y -> if x < y then x else y) (Loop.fromArray (PrimitiveArray.Nats.fromList [5, 3, 8]))
> Loop.toList (Loop.zipWith Nat.drop (Loop.fromArray (PrimitiveArray.Nats.fromList [5, 3, 8])) (Loop.spread smallest (Loop.range 0 3)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + js       : Loop p (Nest (Nest One)) Nat
  + lens     : Loop p (Nest One) Nat
  + smallest : Loop p One Nat

  Run `update` to apply these changes to your codebase.

    7 | > Loop.rows (Loop.broadcast lens js)
          ⧩
          [[2, 2], [], [3, 3, 3]]

    11 | > Loop.toList (Loop.zipWith Nat.drop (Loop.fromArray (PrimitiveArray.Nats.fromList [5, 3, 8])) (Loop.spread smallest (Loop.range 0 3)))
           ⧩
           [2, 0, 5]
```

The second example reads its array twice: the smallest element must be known before the
subtraction starts, so the run makes two passes. Each element less the mean of all of
them, written into a new array, runs at 2.1 billion elements per second.

### Derived operations over levels

`expand`, `broadcast` and `reduce` are enough for the operations that change how many
elements there are. The values that pass a filter, packed, are a level of segments of one
slot each: there is no "filtered length" to know in advance.

``` unison
use Universal < > <= >= ==

-- The values that pass, one level down: a segment of one under each, none under a gap.
Loop.compact : Loop p d a -> Loop p (Nest d) a
Loop.compact l = Loop.broadcast l (Loop.expand (Loop.map (_ -> 1) l))

-- Each slot k times.
Loop.replicate : Nat -> Loop p d a -> Loop p (Nest d) a
Loop.replicate k l = Loop.broadcast l (Loop.expand (Loop.map (_ -> k) l))

-- A segment of len x slots under each x, holding elem x j.
Loop.expandWith : (a -> Nat) -> (a -> Nat -> b) -> Loop p d a -> Loop p (Nest d) b
Loop.expandWith len elem l =
  js = Loop.expand (Loop.map len l)
  Loop.zipWith elem (Loop.broadcast l js) js

> Loop.rows (Loop.replicate 2 (Loop.range 0 3))
> Loop.rows (Loop.expandWith (x -> x) (x j -> x Nat.* 10 + j) (Loop.range 0 4))
> Loop.rows (Loop.compact (Loop.filter (x -> x > 2) (Loop.range 0 5)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + Loop.compact    : Loop p d a -> Loop p (Nest d) a
  + Loop.expandWith : (a ->{g2} Nat)
                      -> (a ->{g1} Nat ->{g} b)
                      -> Loop p d a
                      -> Loop p (Nest d) b
  + Loop.replicate  : Nat -> Loop p d a -> Loop p (Nest d) a

  Run `update` to apply these changes to your codebase.

    17 | > Loop.rows (Loop.replicate 2 (Loop.range 0 3))
           ⧩
           [[0, 0], [1, 1], [2, 2]]

    18 | > Loop.rows (Loop.expandWith (x -> x) (x j -> x Nat.* 10 + j) (Loop.range 0 4))
           ⧩
           [[], [10], [20, 21], [30, 31, 32]]

    19 | > Loop.rows (Loop.compact (Loop.filter (x -> x > 2) (Loop.range 0 5)))
           ⧩
           [[3], [4]]
```

``` ucm :hide
scratch/main> update
```

An `expandWith` of three slots under each element, summed, runs at 21 billion elements per second.

### `flatMap`

`Loop.flatMap f l` makes a new level: under each slot of `l`, the root loop that `f` gives
for the slot's value. A gap gets no segment.

``` ucm
scratch/main> view reference.Loop.flatMap reference.Loop.var

  reference.Loop.flatMap :
    (reference.Loop reference.Var reference.One a
     -> reference.Loop
       reference.Var (reference.Nest reference.One) b)
    -> reference.Loop p d a
    -> reference.Loop p (reference.Nest d) b
  reference.Loop.flatMap f l =
    body = cases
      None   -> None
      Some x -> scalarSlot (parent (f (One (Some x))))
    Nest (mapSlots body l)

  reference.Loop.var :
    reference.Loop p d a -> reference.Loop reference.Var d a
  reference.Loop.var = cases
    One o  -> One o
    Nest n -> Nest (reference.Loop.var n)
```

`f` takes the slot's value as a scalar loop and gives a loop of one level, so it is written
with the same operations as everything else:

``` unison
use Universal < > <= >= ==
use Nat + *

-- under each number, the numbers below it
> Loop.rows (Loop.flatMap (x -> Loop.expand x) (Loop.range 0 4))

-- under each number, the same three numbers, each with the number added
> Loop.rows (Loop.flatMap (x -> Loop.zipWith (+) (Loop.spread x (Loop.range 0 3)) (Loop.range 10 13)) (Loop.range 0 3))

-- under each number, the naturals up to and including it, all added up: 0, 0 + 1, 0 + 1 + 2, 0 + 1 + 2 + 3
upTo x = Loop.map (cases (n, _) -> n) (Loop.takeThrough (cases (n, v) -> n == v) (Loop.zipWith (n v -> (n, v)) Loop.nats (Loop.spread x Loop.nats)))
> noFail do Loop.run (Loop.reduce 0 (+) (Loop.reduce 0 (+) (Loop.flatMap upTo (Loop.range 0 4))))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + upTo : Loop p One Nat -> Loop p (Nest One) Nat

  Run `update` to apply these changes to your codebase.

    5 | > Loop.rows (Loop.flatMap (x -> Loop.expand x) (Loop.range 0 4))
          ⧩
          [[], [0], [0, 1], [0, 1, 2]]

    8 | > Loop.rows (Loop.flatMap (x -> Loop.zipWith (+) (Loop.spread x (Loop.range 0 3)) (Loop.range 10 13)) (Loop.range 0 3))
          ⧩
          [[10, 11, 12], [11, 12, 13], [12, 13, 14]]

    12 | > noFail do Loop.run (Loop.reduce 0 (+) (Loop.reduce 0 (+) (Loop.flatMap upTo (Loop.range 0 4))))
           ⧩
           10
```

**The function is applied once.** The runtime applies `f` to a loop that stands for every
slot's value, and compiles the loop it gives under the outer loop: `flatMap (x -> Loop.expand x) l` is the same nested loop as `Loop.expand l`. That is only right if `f`
gives the same pipeline whatever the value, which it must, since it cannot find the value
out: its argument has the marker `Var`, so does everything made from it, and what runs a
loop wants the marker `()`.

``` unison :error
use Universal < > <= >= ==

peeks : Loop () (Nest One) Nat ->{Exception} Loop () (Nest (Nest One)) Nat
peeks l = Loop.flatMap (x -> match Loop.runOptional x with
  Some 0 -> Loop.range 0 1
  _ -> Loop.expand x) l
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The 1st argument to `Loop.runOptional`

            has type:  Loop Var One a
      but I expected:  Loop Unit One r

      4 | peeks l = Loop.flatMap (x -> match Loop.runOptional x with

  The mismatch is because these types differ:

    Var
    Unit
```

**A loop from outside goes in through `Loop.var`.** A definition such as `Loop.range 0 3`
has any marker, so it can be used inside a function as it is. A loop that is a parameter
has the one marker its caller gave it, and `Loop.var` gives the same loop with the marker
`Var`. Two helpers do this for the commonest cases:

``` ucm
scratch/main> view Loop.under Loop.across

  Loop.across :
    Loop q (Loop.Nest Loop.One) a
    -> Loop p (Loop.Nest d) b
    -> Loop p (Loop.Nest d) a
  Loop.across v c =
    Loop.zipWith (x _ -> x) (Loop.under v (Loop.parents c)) c

  Loop.under :
    Loop q (Loop.Nest Loop.One) a
    -> Loop p d b
    -> Loop p (Loop.Nest d) a
  Loop.under v l = Loop.flatMap (_ -> Loop.var v) l
```

``` unison
use Universal < > <= >= ==
use Nat + *

> Loop.rows (Loop.under (Loop.range 10 13) (Loop.range 0 2))
> Loop.rows (Loop.across (Loop.range 10 13) (Loop.expand (Loop.range 0 5)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    4 | > Loop.rows (Loop.under (Loop.range 10 13) (Loop.range 0 2))
          ⧩
          [[10, 11, 12], [10, 11, 12]]

    5 | > Loop.rows (Loop.across (Loop.range 10 13) (Loop.expand (Loop.range 0 5)))
          ⧩
          [[], [10], [10, 11], [10, 11, 12], [10, 11, 12]]
```

(A row with no last slot, as in the third example above, runs only where the loop
compiles: the generic path raises for one.)

A loop from outside is worked out again for each slot it is under. That costs nothing for
a range or an array's elements, and for a loop that takes work (a `scan`, a reduction of
another loop) it is the work once for each slot: collect it into an array first, and give
`Loop.fromArray` of that.

A matrix times a vector, with the matrix's rows made by a `flatMap` of their numbers, runs
at 11 billion elements per second with the JIT on and 2.0 billion with it off, as the
same loops written with `expand` and `broadcast` do.

### `flatten`

`Loop.flatten l` joins the two deepest levels: under each slot, its segments end to end. A
parent gap and an empty segment add nothing, and a gap inside a segment stays a gap.

``` ucm
scratch/main> view reference.Loop.flatten reference.Seg.join reference.Seg.locate

  reference.Loop.flatten :
    reference.Loop p (reference.Nest (reference.Nest d)) a
    -> reference.Loop p (reference.Nest d) a
  reference.Loop.flatten l =
    Nest (mapSlots (Optional.map Seg.join) (parent (parent l)))

  reference.Seg.join : Seg (Seg a) -> Seg a
  reference.Seg.join rows =
    use Nat +
    size =
      match sizeIfBounded rows with
        None -> None
        Some _ ->
          Some
            (foldLeft
              (n row ->
                n + getOrElse 0 (Optional.map Seg.size row))
              0
              (Seg.toList rows))
    at k = match locate rows k with
      Some (row, j) -> Seg.at row j
      None          -> None
    ended k = match locate rows k with
      None   -> true
      Some _ -> false
    Seg size ended at

  reference.Seg.locate :
    Seg (Seg a) -> Nat -> Optional (Seg a, Nat)
  reference.Seg.locate rows k =
    use Nat increment
    go r k =
      if endedBy rows r then None
      else
        match Seg.at rows r with
          None -> go (increment r) k
          Some row ->
            if endedBy row k then
              go (increment r) (Nat.drop k (Seg.size row))
            else Some (row, k)
    go 0 k
```

``` unison
use Universal < > <= >= ==
use Nat + *

rowsOfThree = Loop.flatMap (x -> Loop.expand x) (Loop.range 0 4)

> Loop.rows rowsOfThree
> Loop.toList (Loop.flatten rowsOfThree)
> Loop.toSlots (Loop.flatten (Loop.filter (x -> x > 0) rowsOfThree))

-- a slot's number is counted across the segments
> Loop.toList (Loop.index (Loop.flatten rowsOfThree))

-- and so is what runs along a segment
> Loop.toList (Loop.scan 0 (+) (Loop.flatten rowsOfThree))
> Loop.toList (Loop.takeThrough (x -> x == 2) (Loop.flatten rowsOfThree))

-- a loop of three levels: one flatten for each level joined
> Loop.toList (Loop.flatten (Loop.flatten (Loop.flatMap (x -> Loop.expand x) rowsOfThree)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + rowsOfThree : Loop p (Nest (Nest One)) Nat

  Run `update` to apply these changes to your codebase.

    6 | > Loop.rows rowsOfThree
          ⧩
          [[], [0], [0, 1], [0, 1, 2]]

    7 | > Loop.toList (Loop.flatten rowsOfThree)
          ⧩
          [0, 0, 1, 0, 1, 2]

    8 | > Loop.toSlots (Loop.flatten (Loop.filter (x -> x > 0) rowsOfThree))
          ⧩
          [None, None, Some 1, None, Some 1, Some 2]

    11 | > Loop.toList (Loop.index (Loop.flatten rowsOfThree))
           ⧩
           [0, 1, 2, 3, 4, 5]

    14 | > Loop.toList (Loop.scan 0 (+) (Loop.flatten rowsOfThree))
           ⧩
           [0, 0, 1, 1, 2, 4]

    15 | > Loop.toList (Loop.takeThrough (x -> x == 2) (Loop.flatten rowsOfThree))
           ⧩
           [0, 0, 1, 0, 1, 2]

    18 | > Loop.toList (Loop.flatten (Loop.flatten (Loop.flatMap (x -> Loop.expand x) rowsOfThree)))
           ⧩
           [0, 0, 0, 1]
```

``` ucm :hide
scratch/main> update
```

`flatten` is the one operation that renumbers slots: a value at slot `j` of segment `i` is
at the sizes of the segments before it, plus `j`. Two loops that lined up before a
`flatten` line up afterwards only if both are flattened the same way. A `zipWith` of a
flattened loop and any other loop pairs them by those numbers:

``` unison
use Universal < > <= >= ==
use Nat + *

> Loop.toList (Loop.zipWith (x i -> x * 100 + i) (Loop.flatten rowsOfThree) (Loop.range 0 4))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    4 | > Loop.toList (Loop.zipWith (x i -> x * 100 + i) (Loop.flatten rowsOfThree) (Loop.range 0 4))
          ⧩
          [0, 1, 102, 3]
```

Nothing is copied: a flattened loop runs as the two loops it was, and what reads it knows
its segments are one. For a loop of 1,000 segments of 1,000 slots, with the JIT on:

| Pipeline | Elements per second |
| --- | --- |
| a new array of its values (`Sink.collect`) | 2.0 billion, as a collect of the unflattened loop is |
| a sum of it, of Nats | 11 billion, as the sum of each segment's sums is |
| a sum of it, of Floats | 3.8 billion (14 billion for the sum of each segment's sums) |
| a `zipWith` with an array's elements, summed: Nats | 4.1 billion |
| the same of Floats | 1.5 billion |
| a `scan` of it by `Nat.+`, summed | 2.1 billion (4.2 billion for a `scan` of each segment) |
| a `scanLeft` of it by `Float.+`, folded | 800 million |
| a `fold` of it | 730 million |

**Orders.** `reduce` and `scan` combine in [an order of their own](#orders), which is by
an element's place in its segment, and a flattened loop's segment is all of its rows. So
`Loop.reduce z f (Loop.flatten l)` is not the same bits as `Loop.reduce z f (Loop.reduce z f l)`
for a sum of floats, and it is the slower of the two: its eight running sums and the
elements not yet in them go from each row to the next, which the JIT doesn't compile yet.
(A wrapping sum or product of Nats or Ints is the same either way, and runs as the
second.) A sum of floats that needn't be in `reduce`'s order over the whole is faster
written the second way.

A flattened loop combines with any other loop: with an array or a loop of its own (`zipWith`,
`zipExactWith`, `alignWith`), and with a loop flattened from different rows. Two flattened
loops whose rows differ run as a loop over *pieces*, a piece being the slots in which neither
changes row, so neither side is made into an array first. A `scan`, `scanLeft`, `fold`,
`reduce`, `takeThrough` or `index` runs along a loop flattened any number of times, its
running value carried from each row to the next.

Rows with no last slot that end at a `takeThrough` of their own are joined like any others:
the next row follows the slot where one ends.

``` unison
> Loop.toList (Loop.flatten (Loop.flatMap (x -> Loop.takeThrough (j -> j >= 2) Loop.nats) (Loop.range 0 3)))
```

🛑

The transcript failed due to an error in the stanza above. The error is:

``` 
I couldn't figure out what >= refers to here:

    1 | > Loop.toList (Loop.flatten (Loop.flatMap (x -> Loop.takeThrough (j -> j >= 2) Loop.nats) (Loop.range 0 3)))

The name >= is ambiguous. Its type should be: Nat -> Nat ->
Boolean

I found some terms in scope that have matching names and types.
Was any of these what you wanted?

(Nat.>=) : Nat -> Nat -> Boolean
(Universal.>=) : a -> a -> Boolean
```
