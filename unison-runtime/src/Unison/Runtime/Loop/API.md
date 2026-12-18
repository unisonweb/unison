This document describes each operation of the [`Loop`](README.md) type, one at a time: its type, what it
does, examples, its reference implementation, and how fast it runs. [`README.md`](README.md)
introduces the type and the model the operations are defined by, and gives the rules that hold for every loop.

This file is a Unison transcript, runnable with:

``` 
ucm transcript unison-runtime/src/Unison/Runtime/Loop/README/prelude.md unison-runtime/src/Unison/Runtime/Loop/API.md
```

That runs [`README/prelude.md`](README/prelude.md) first, which defines the helpers the
examples use, then this file in the same codebase.
(`stack exec transcripts API` does the same and rewrites this file in place; the transcripts proof runs that.)

## The full API

Here is the full set of builtins for constructing and transforming `Loop` values. Each links to its section below.

**Constructing a loop**

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.scalar`](#scalar-and-expand) | `a -> Loop p One a` | A single scalar. |
| [`Loop.expand`](#scalar-and-expand) | `Loop p d Nat -> Loop p (Nest d) Nat` | Increase the dimensionality of the input by 1. Each slot under `n` becomes a segment with the range `0` to `n - 1`. |
| [`Loop.nats`](#nats) | `Loop p (Nest One) Nat` | `0, 1, 2, ...`: infinite loop of the natural numbers. |
| [`Loop.read`](#read) | `PrimitiveArray a -> Loop p d Nat -> Loop p d a` | The array's element at each index. An index out of bounds raises. |
| [`Loop.readBoxed`](#readboxed) | `ImmutableArray a -> Loop p d Nat -> Loop p d a` | As `Loop.read`, for an array of any values. |
| [`Loop.spread`](#broadcast-and-spread) | `Loop p One a -> Loop p d b -> Loop p d a` | Gives every slot of the second loop's space the scalar's value. |

**Transforming a loop**

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.transduce`](#transduce) | `s -> (s -> a -> Loop.Step s b) -> Loop p d a -> Loop p d b` | Each segment left to right from a state: the function gives each slot's output and the next state (`Emit`, `Skip`, `Last`, `Stop`). The general serial operation: `map`, `filter`, `somes`, `takeThrough` and `scanLeft` are made with it. |
| [`Loop.map`](#map) (library) | `(a -> b) -> Loop p d a -> Loop p d b` | Applies the function to each value. Gaps stay gaps. |
| [`Loop.filter`](#filter) (library) | `(a -> Boolean) -> Loop p d a -> Loop p d a` | Turns each value that fails the test into a gap. |
| [`Loop.somes`](#somes) (library) | `Loop p d (Optional a) -> Loop p d a` | `Some x` becomes `x`, and `None` becomes a gap. |
| [`Loop.takeThrough`](#takethrough) (library) | `(a -> Boolean) -> Loop p d a -> Loop p d a` | Keeps each slot up to and including the first that passes the test. |
| [`Loop.scan`](#scan) | `a -> (a -> a -> a) -> Loop p d a -> Loop p d a` | The running combination of each segment. The function must be associative, with the first argument its identity. |
| [`Loop.scanLeft`](#scanleft) (library) | `b -> (b -> a -> b) -> Loop p d a -> Loop p d b` | The running left fold of each segment, with any function. Slower than `scan`. |
| [`Loop.zipWith`](#zipwith) | `(a -> b -> c) -> Loop p d a -> Loop p d b -> Loop p d c` | Combines two loops slot by slot. A gap in either side yields a gap, and segments of different lengths give the shorter.
| [`Loop.alignWith`](#alignwith) | `(a -> c) -> (b -> c) -> (a -> b -> c) -> Loop p d a -> Loop p d b -> Loop p d c` | Combines two loops slot by slot, keeping slots that either side has. Segments of different lengths give the longer. |
| [`Loop.zipExactWith`](#zipexactwith) | `(a -> b -> c) -> Loop p d a -> Loop p d b -> Loop p d c` | Like `zipWith`, but a gap on either side yields a gap, and segments of different lengths give a gap in the parent slot. |
| [`Loop.index`](#index) | `Loop p d a -> Loop p d Nat` | Each slot's index in its segment, at gaps too. |

**Reducing a level**

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.reduce`](#reduce) | `a -> (a -> a -> a) -> Loop p (Nest d) a -> Loop p d a` | Combines each segment into its parent's slot. The function must be associative and commutative, with the first argument its identity. |
| [`Loop.fold`](#fold) | `a -> (a -> a -> a) -> Loop p (Nest d) a -> Loop p d a` | Combines each segment into its parent's slot, keeping the elements' order. The function must be associative, with the first argument its identity. Slower than `reduce`. |
| [`Loop.foldLeft`](#foldleft) | `b -> (b -> a -> b) -> Loop p (Nest d) a -> Loop p d b` | Folds each segment from the left into its parent's slot, with any function. Slower than `fold`. |

**Making and joining levels**

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.flatMap`](#flatmap) | `(Loop Var One a -> Loop Var (Nest One) b) -> Loop p d a -> Loop p (Nest d) b` | A new level: under each slot, the loop the function gives for the slot's value. |
| [`Loop.capture`](#flatmap) | `Loop p d a -> Loop Var d a` | A loop from outside a function given to `flatMap`, for use inside it. |
| [`Loop.flatten`](#flatten) | `Loop p (Nest (Nest d)) a -> Loop p (Nest d) a` | The two deepest levels as one: under each slot, its segments end to end. |
| [`Loop.unflatten`](#unflatten) | `Loop p (Nest d) Nat -> Loop p (Nest d) a -> Loop p (Nest (Nest d)) a` | Rows of the given lengths, taken in order from the loop's matching segment: a new level. |
| [`Loop.parents`](#parents) | `Loop p (Nest d) a -> Loop p d ()` | A slot for each segment of the deepest level. |
| [`Loop.append`](#append) | `Loop p (Nest d) a -> Loop p (Nest d) a -> Loop p (Nest d) a` | The first's slots, then the second's: under each parent slot, the first's segment of the deepest level followed by the second's. |

**Everything else**

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.broadcast`](#broadcast-and-spread) | `Loop p d a -> Loop p (Nest d) b -> Loop p (Nest d) a` | Gives each slot of the second loop's space its parent's value from the first. |
| [`Loop.collectBoxed`](#collectboxed) | `Loop p d a -> Loop p One (ImmutableArray a)` | A new boxed array of the loop's values, for elements of any type. |
| [`Loop.runOptional`](#runoptional) | `Loop () One r ->{Exception} Optional r` | Runs the loop. Gives the scalar's value, or `None` if its slot is a gap. |
| [`Loop.searchSorted`](#searchsorted) | `PrimitiveArray a -> Loop p d a -> Loop p d Nat` | For each value, how many elements of the sorted array are less than it. |

You can consume a `Loop` using a `Sink`. Here are the functions:

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.Sink.into`](#sinkinto) | `MutablePrimitiveArray g a -> Nat -> Loop () d a -> Sink g Nat` | Writes slot `i` to the array at the offset plus `i`, leaving the element alone at a gap. Its result is the number of slots. |
| [`Loop.Sink.collect`](#sinkcollect) | `(Nat ->{g} MutablePrimitiveArray g a) -> Loop () d a -> Sink g (MutablePrimitiveArray g a)` | Makes a new array, with the given function, of the loop's values in order. |
| [`Loop.Sink.scatterWith`](#sinkscatterwith) | `(a -> b -> a) -> MutablePrimitiveArray g a -> Loop () d Nat -> Loop () d b -> Sink g ()` | For each index `i` and value `v`, sets `dst[i]` to `f dst[i] v`. |
| [`Loop.Sink.partition`](#sinkpartition) | `Nat -> MutablePrimitiveArray g a -> Loop () d (Nat, a) -> Sink g (PrimitiveArray Nat)` | Writes the values grouped by key, keys `0` to `k - 1` in order and each key's values in order. Its result is each key's count. |
| [`Loop.Sink.valueOptional`](#sinkvalueoptional-and-sinkpure) | `Loop () One r -> Sink g (Optional r)` | Writes nothing. Its result is the scalar's value, or `None`. |
| [`Loop.Sink.pure`](#sinkvalueoptional-and-sinkpure) | `r -> Sink g r` | Writes nothing. Its result is the given value. |
| [`Loop.Sink.map`](#sinkmap-and-sinkmap2) | `(a ->{Exception} b) -> Sink g a -> Sink g b` | Applies a function to a sink's result. |
| [`Loop.Sink.map2`](#sinkmap-and-sinkmap2) | `(a -> b ->{Exception} c) -> Sink g a -> Sink g b -> Sink g c` | Combines two sinks, so that both are filled by one pass. |
| [`Loop.Sink.run`](#sinkrun) | `Sink g r ->{g, Exception} r` | Runs a sink: does its writes and gives its result. |

The functions marked (library) are not builtins: base defines them with `transduce` ([`library.u`](library.u) here), and the runtime compiles them as fast as the builtins they were.

The types are `Loop p d a`, the depths `Loop.Nest` and `Loop.One`, the marker `Loop.Var`, and `Loop.Sink g r`, which describes writes into arrays of region `g` and a result `r`.

## Making loops

### `scalar` and `expand`

``` 
Loop.scalar : a -> Loop p One a
Loop.expand : Loop p d Nat -> Loop p (Nest d) Nat
```

`Loop.scalar x` is a constant value, `x`. `Loop.expand` adds a level:
under each slot holding `n` it puts a segment of the `n` slots `0` to `n - 1` (and under a
gap, no segment).

``` unison
> Loop.toList (Loop.expand (Loop.scalar 3))
-- a segment under each of the four slots of a range
> Loop.rows (Loop.expand (Loop.range 0 4))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Loop.toList (Loop.expand (Loop.scalar 3))
          ⧩
          [0, 1, 2]

    3 | > Loop.rows (Loop.expand (Loop.range 0 4))
          ⧩
          [[], [0], [0, 1], [0, 1, 2]]
```

Reference implementation: [`Loop.scalar`](reference.u#:~:text=Loop.scalar%20%3A), [`Loop.expand`](reference.u#:~:text=Loop.expand%20%3A). `Loop.range` above is an
`expand` of a scalar.

An `expand` of rows of 16 slots, each row summed, runs at 5.3 billion elements per second.

### `read`

``` 
Loop.read : PrimitiveArray a -> Loop p d Nat -> Loop p d a
```

`Loop.read array indices` reads the array at each index. The indices can be any loop of `Nat`s, so it can be used to backpermute / gather, reverse the order of an array, etc. An index out of bounds raises an `Exception` when the loop is run.

``` unison
xs = Nats.fromList [10, 20, 30, 40]

> Loop.toList (Loop.read xs (Loop.range 0 4))
> Loop.toList (Loop.read xs (Loop.read (Nats.fromList [3, 0, 3]) (Loop.range 0 3)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + xs : PrimitiveArray Nat

  Run `update` to apply these changes to your codebase.

    3 | > Loop.toList (Loop.read xs (Loop.range 0 4))
          ⧩
          [10, 20, 30, 40]

    4 | > Loop.toList (Loop.read xs (Loop.read (Nats.fromList [3, 0, 3]) (Loop.range 0 3)))
          ⧩
          [40, 10, 40]
```

Reference implementation: [`Loop.read`](reference.u#:~:text=Loop.read%20%3A).

Indices that are a range plus an offset are checked once, before the loop runs, and the read is a plain sequential load.

A sequential read, summed, runs at 10 billion elements per second. A gather through an array of indices runs
at 1.8 billion elements per second.

A loop reads immutable arrays. To read a mutable array without copying it, use
`MutablePrimitiveArray.unsafeFreeze`; see [Reads and writes](#reads-and-writes).

### `readBoxed`

``` 
Loop.readBoxed : ImmutableArray a -> Loop p d Nat -> Loop p d a
```

`Loop.readBoxed array indices` is `Loop.read` for an array of any values: it reads the array at each index, and an index out of bounds raises an `Exception`.

``` unison
pairs = ImmutableArray.fromList [(1, 2.5), (2, 0.5), (3, 1.0)]

> Loop.toList (Loop.map (cases (n, x) -> Nat.toFloat n Float.* x) (Loop.fromBoxedArray pairs))
> Loop.toList (Loop.readBoxed pairs (Loop.fromArray (PrimitiveArray.Nats.fromList [2, 2, 0])))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + pairs : ImmutableArray (Nat, Float)

  Run `update` to apply these changes to your codebase.

    3 | > Loop.toList (Loop.map (cases (n, x) -> Nat.toFloat n Float.* x) (Loop.fromBoxedArray pairs))
          ⧩
          [2.5, 1.0, 3.0]

    4 | > Loop.toList (Loop.readBoxed pairs (Loop.fromArray (PrimitiveArray.Nats.fromList [2, 2, 0])))
          ⧩
          [(3, 1.0), (3, 1.0), (1, 2.5)]
```

Reference implementation: [`Loop.readBoxed`](reference.u#:~:text=Loop.readBoxed%20%3A).

When the elements are numbers, tuples, records and constructors of these, as most are, a run lays the array out as columns of words (a constructor's tag, then its fields) and reads those. The first run that reads an array does this before its loop, which is a pass over the array's elements, wherever they are in memory: for 10 million shapes, 0.85 seconds, about 85 ns an element. The columns are kept with the array, for as long as it is alive, so the runs after the first that read it don't pay for this again. Elements of any other kind (`Text`, lists, functions) send the run to the generic path.

### `index`

``` 
Loop.index : Loop p d a -> Loop p d Nat
```

`Loop.index l` holds each slot's index in its segment. It has a value at every slot, gaps included, so it is also how a gap is given a value.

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

Reference implementation: [`Loop.index`](reference.u#:~:text=Loop.index%20%3A).

### `nats`

``` 
Loop.nats : Loop p (Nest One) Nat
```

`Loop.nats` is the endless segment `0, 1, 2, ...`. Zipped with a loop that has a length, it numbers that loop's slots; on its own it has to be cut by a `takeThrough` before anything reads it whole.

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

Reference implementation: [`Loop.nats`](reference.u#:~:text=Loop.nats%20%3A).

Reading an endless loop whole raises. Once it is cut, it is a segment like any other, as long as the slots up to and including the first match: it can be reduced, expanded, numbered with `Loop.index` and written with `Loop.Sink.into`.

## Transforming `Loop`s

### `transduce`

``` 
Loop.transduce : s -> (s -> a -> Loop.Step s b) -> Loop p d a -> Loop p d b

structural type Loop.Step s b = Emit s b | Skip s | Last b | Stop
```

`Loop.transduce z f l` runs each segment left to right from the state `z`. For each slot
that holds a value, `f` gives a `Loop.Step`:

  - `Emit s b`: the slot's output is `b`, and the state goes on as `s`;
  - `Skip s`: the slot is a gap, and the state goes on as `s`;
  - `Last b`: the slot's output is `b`, and the segment ends after it;
  - `Stop`: the segment ends before this slot.

There is one output slot for each input slot, so the output lines up with the input. A gap
in the input is passed over: `f` isn't called, the output there is a gap, and the state
passes on. `Last` and `Stop` end the segment as `takeThrough`'s cut does. Each segment starts
again from `z`. Of the scalar space, the step runs once, from `z`.

It is the general serial operation, and the next five are made with it
([`library.u`](library.u)):

``` 
Loop.map f         = Loop.transduce () (_ x -> Emit () (f x))
Loop.filter p      = Loop.transduce () (_ x -> if p x then Emit () x else Skip ())
Loop.takeThrough p = Loop.transduce () (_ x -> if p x then Last x else Emit () x)
Loop.scanLeft z f  = Loop.transduce z (s x -> let s' = f s x in Emit s' s')
```

The runtime compiles a `transduce` from the constructors its function can give: one whose
state is `()` (or that never reads its state) is a function of each slot alone, as a
`map` is; one that never gives `Last` or `Stop` is never cut; one that only gives `Emit`
or `Last` has no gaps. A `Stop` is compiled by abandoning the run for the slow path where
one happens.

Reference implementation: [`Loop.transduce`](reference.u#:~:text=Loop.transduce%20%3A).

### `map`

``` 
Loop.map : (a -> b) -> Loop p d a -> Loop p d b
```

`Loop.map f l` applies `f` to the value in each slot. A gap stays a gap.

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

Reference implementation: [`Loop.map`](reference.u#:~:text=Loop.map%20%3A).

A `map` of an array's elements, summed, runs at 10 billion elements per second. A `map` written into a new
array runs at 2.8 billion elements per second.

### `filter`

``` 
Loop.filter : (a -> Boolean) -> Loop p d a -> Loop p d a
```

`Loop.filter p l` turns the slots whose values fail `p` into gaps. It doesn't remove them, so a filtered loop still lines up with the loop it came from.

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

Reference implementation: [`Loop.filter`](reference.u#:~:text=Loop.filter%20%3A).

Gaps are dropped only where results are produced: a `reduce` skips them, and `collect` packs the values that remain.

A `filter`, then a `map`, then a sum runs at 2.3 billion elements per second.

### `somes`

``` 
Loop.somes : Loop p d (Optional a) -> Loop p d a
```

`Loop.somes l` turns a slot holding `Some x` into one holding `x`, and a slot holding `None` into a gap. A `map` to an `Optional` followed by `somes` is a map and a filter in one function.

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

Reference implementation: [`Loop.somes`](reference.u#:~:text=Loop.somes%20%3A).

This pipeline, summed, runs at 760 million elements per second.

### `takeThrough`

``` 
Loop.takeThrough : (a -> Boolean) -> Loop p d a -> Loop p d a
```

`Loop.takeThrough p l` keeps each segment up to and including its first slot that passes `p`, and ends the segment there: whatever reads it next (a `zipWith`, an `append`, a `flatten`) sees a segment that long. A segment where no slot passes keeps its length. It is how a loop ends early, and the only way to end `Loop.nats`.

``` unison
use Universal < > <= >= ==

> Loop.toSlots (Loop.takeThrough (x -> x >= 3) (Loop.range 0 6))

-- what follows an append starts at the cut
> Loop.toList (Loop.append (Loop.takeThrough (x -> x >= 1) (Loop.range 0 4)) (Loop.range 10 12))

-- the first power of two above 1000: nothing after it is computed
> Loop.toList (Loop.filter (x -> x > 1000) (Loop.takeThrough (x -> x > 1000) (Loop.map (Nat.pow 2) Loop.nats)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    3 | > Loop.toSlots (Loop.takeThrough (x -> x >= 3) (Loop.range 0 6))
          ⧩
          [Some 0, Some 1, Some 2, Some 3]

    6 | > Loop.toList (Loop.append (Loop.takeThrough (x -> x >= 1) (Loop.range 0 4)) (Loop.range 10 12))
          ⧩
          [0, 1, 10, 11]

    9 | > Loop.toList (Loop.filter (x -> x > 1000) (Loop.takeThrough (x -> x > 1000) (Loop.map (Nat.pow 2) Loop.nats)))
          ⧩
          [1024]
```

Reference implementation: [`Loop.takeThrough`](reference.u#:~:text=Loop.takeThrough%20%3A).

A search for the first element above a bound, found at the last of 100,000 elements, runs
at 2.0 billion elements per second.

### `scan`

``` 
Loop.scan : a -> (a -> a -> a) -> Loop p d a -> Loop p d a
```

`Loop.scan z f l` is the running combination of each segment: slot `i` holds the combination of slots `0` to `i`. `f` must be associative, and `z` its identity.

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

Reference implementation: [`Loop.scan`](reference.u#:~:text=Loop.scan%20%3A).

A gap stays a gap and contributes nothing, and each segment is scanned on its own. `f` must be associative, with `z` its identity: the elements keep their order, but the runtime may group them in any way ([Orders](README.md#orders)).

A running sum of floats written into a new array runs at 2.5 billion elements per second.

### `scanLeft`

``` 
Loop.scanLeft : b -> (b -> a -> b) -> Loop p d a -> Loop p d b
```

`Loop.scanLeft z f l` is the running left fold of each segment, with any function and any accumulator type. A gap stays a gap and passes the accumulator on.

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

Reference implementation: [`Loop.scanLeft`](reference.u#:~:text=Loop.scanLeft%20%3A).

When `f` is associative, `scan` is faster.

A `scanLeft` that carries a pair of numbers, as here, runs at 3.4 billion elements per second.

## Combining loops

| Operation | Where lengths differ | A gap where |
| --- | --- | --- |
| `zipWith` | the shorter segment | either side has a gap |
| `alignWith` | the longer segment | both sides have a gap |
| `zipExactWith` | no segment: a gap in the parent slot | either side has a gap |

### `zipWith`

``` 
Loop.zipWith : (a -> b -> c) -> Loop p d a -> Loop p d b -> Loop p d c
```

`Loop.zipWith f a b` combines two loops slot by slot, as an intersection: a slot has a value where both sides do, so a filter on either side filters the result. Where two segments under one parent slot differ in length, the result is as long as the shorter.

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

Reference implementation: [`Loop.zipWith`](reference.u#:~:text=Loop.zipWith%20%3A), [`Seg.zipWith`](reference.u#:~:text=Seg.zipWith%20%3A).

``` ucm :hide
scratch/main> update
```

A dot product of two arrays of one length runs at 7.9 billion elements per second. With lengths `n` and
`n - 1` it runs at 7.9 billion elements per second: the loop is as long as the shorter side, and
nothing else changes. Rows of different lengths zipped and summed run at
4.6 billion elements per second.

### `alignWith`

``` 
Loop.alignWith : (a -> c) -> (b -> c) -> (a -> b -> c) -> Loop p d a -> Loop p d b -> Loop p d c
```

`Loop.alignWith left right both a b` combines two loops slot by slot, as a union, with a function for a value on the left only, on the right only, and on both. A slot is a gap only where both sides are, and past the end of the shorter segment that side counts as a gap.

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

Reference implementation: [`Loop.alignWith`](reference.u#:~:text=Loop.alignWith%20%3A), [`Seg.alignWith`](reference.u#:~:text=Seg.alignWith%20%3A).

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

An `alignWith` of two arrays of one length, summed, runs at 8.0 billion elements per second. Of lengths
`n` and `n - 1` it runs at about three quarters of the speed of one length, as a run where both sides have
elements and then one where only the longer does. Rows under a parent, of different lengths, summed, are read the same
way, as two runs each: at about 90% of the speed of rows of one length for rows of 64 or more, and about
two thirds for rows of 4 to 32. Any `reduce` of each row takes those two runs. A `fold` or a `foldLeft` of each row
reads a row of 32 or more elements on its longer side as those two runs one after the other, at about a third
of the speed of rows of one length, and a shorter one with each side checked at every element (a third to a
fifth). An `orElse` of two complementary filters runs at 2.8 billion elements per second.

### `zipExactWith`

``` 
Loop.zipExactWith : (a -> b -> c) -> Loop p d a -> Loop p d b -> Loop p d c
```

`Loop.zipExactWith f a b` combines two loops slot by slot where their segments are the same length; where two segments under one parent slot differ in length, that parent slot becomes a gap. It is how a program says that two shapes must match, and finds out where they don't from the gaps: nothing raises.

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

Reference implementation: [`Loop.zipExactWith`](reference.u#:~:text=Loop.zipExactWith%20%3A), [`Loop.exactSlots`](reference.u#:~:text=Loop.exactSlots%20%3A).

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

## Collapsing levels

### `reduce`

``` 
Loop.reduce : a -> (a -> a -> a) -> Loop p (Nest d) a -> Loop p d a
```

`Loop.reduce z f l` combines the innermost segments into their parent's slot, so the result is one level up. `f` must be associative and commutative, and `z` its identity.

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

Reference implementation: [`Loop.reduce`](reference.u#:~:text=Loop.reduce%20%3A).

`f` must be associative and commutative, with `z` its identity: the elements may be combined in any order and grouping ([Orders](README.md#orders)), which is what lets a reduction run eight elements at a time, or split a segment as it likes. A float sum may differ in its last bits from one run to another. A gap contributes nothing, an empty segment gives `z`, and a parent gap gives a gap. For a function that is associative but not commutative, use [`fold`](#fold), and for one that is neither, [`foldLeft`](#foldleft).

A sum of an array of floats runs at 16 billion elements per second. Sums of rows of 16 run at
5.3 billion elements per second.

### `fold`

``` 
Loop.fold : a -> (a -> a -> a) -> Loop p (Nest d) a -> Loop p d a
```

`Loop.fold z f l` combines each segment into its parent's slot, keeping the elements' order. `f` must be associative, and `z` its identity, but `f` needn't be commutative.

``` unison
> noFail do Loop.run (Loop.fold "" (Text.++) (Loop.map Nat.toText (Loop.range 0 12)))

-- an exponential moving average, s = 0.99 s + 0.01 x, as a composition of the
-- steps' affine maps: (a, b) is s -> a s + b, and maps compose in order
> noFail do
    compose = cases (a1, b1), (a2, b2) -> (a1 Float.* a2, b1 Float.* a2 Float.+ b2)
    step x = (0.99, 0.01 Float.* x)
    match Loop.run (Loop.fold (1.0, 0.0) compose (Loop.map step (Floats.vector [1.0, 2.0, 3.0]))) with
      (_, b) -> b
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > noFail do Loop.run (Loop.fold "" (Text.++) (Loop.map Nat.toText (Loop.range 0 12)))
          ⧩
          "01234567891011"

    5 | > noFail do
          ⧩
          5.9601e-2
```

Reference implementation: [`Loop.fold`](reference.u#:~:text=Loop.fold%20%3A).

The elements keep their order but may be grouped in any way ([Orders](README.md#orders)), which is why `f` needn't be commutative, and what lets the runtime combine a block of elements as a tree, so the result depends on the previous block's only once per block, where `foldLeft`'s depends on the previous element's. `Loop.fold z f l` is the last slot of `Loop.scan z f l`, or `z` for an empty segment. A gap contributes nothing, and a parent gap gives a gap.

A sum of an array of floats by `fold` runs at 5.6 billion elements per second, where `reduce`'s runs at 11 billion and `foldLeft`'s at 2.2 billion. Over 10 million elements, the moving average above takes 3.1 ms as a `fold` of affine maps, and 11.4 ms as a `foldLeft` of `s -> 0.99 s + 0.01 x`.

### `foldLeft`

``` 
Loop.foldLeft : b -> (b -> a -> b) -> Loop p (Nest d) a -> Loop p d b
```

`Loop.foldLeft z f l` folds each segment from the left into its parent's slot, in order and skipping gaps, with any function and any accumulator type.

``` unison
use Universal < > <= >= ==

> noFail do Loop.run (Loop.foldLeft "" (acc x -> acc Text.++ Nat.toText x) (Loop.range 0 5))

-- a count and a sum in one accumulator
> noFail do Loop.run (Loop.foldLeft (0, 0) (cases (n, s), x -> (n + 1, s + x)) (Loop.filter (x -> x > 1) (Loop.range 0 5)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    3 | > noFail do Loop.run (Loop.foldLeft "" (acc x -> acc Text.++ Nat.toText x) (Loop.range 0 5))
          ⧩
          "01234"

    6 | > noFail do Loop.run (Loop.foldLeft (0, 0) (cases (n, s), x -> (n + 1, s + x)) (Loop.filter (x -> x > 1) (Loop.range 0 5)))
          ⧩
          (3, 9)
```

Reference implementation: [`Loop.foldLeft`](reference.u#:~:text=Loop.foldLeft%20%3A).

It needs no law of `f`, but it runs one slot after another, so where `f` is associative `fold` is faster, and where it is also commutative, `reduce`.

A `foldLeft` whose accumulator is a pair of numbers, as in the second example, runs at
6.8 billion elements per second. A `foldLeft` that builds `Text`, as in the first, takes the
[generic path](README.md#what-runs-fast), at 3.1 million elements per second.

### `broadcast` and `spread`

``` 
Loop.broadcast : Loop p d a -> Loop p (Nest d) b -> Loop p (Nest d) a
Loop.spread : Loop p One a -> Loop p d b -> Loop p d a
```

`Loop.broadcast parent child` gives each slot of the child's space its parent's value; the second argument only supplies the space. `Loop.spread` does the same from a scalar down to a loop of any depth.

``` unison
use Universal < > <= >= ==

lens = Loop.fromArray (PrimitiveArray.Nats.fromList [2, 0, 3])
js = Loop.expand lens

-- each row's length, on each of its slots
> Loop.rows (Loop.broadcast lens js)

-- each element less the smallest
smallest = Loop.reduce 1000 (x y -> if x < y then x else y) (Loop.fromArray (PrimitiveArray.Nats.fromList [5, 3, 8]))
> Loop.toList (Loop.zipWith (Nat.-) (Loop.fromArray (PrimitiveArray.Nats.fromList [5, 3, 8])) (Loop.spread smallest (Loop.range 0 3)))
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

    11 | > Loop.toList (Loop.zipWith (Nat.-) (Loop.fromArray (PrimitiveArray.Nats.fromList [5, 3, 8])) (Loop.spread smallest (Loop.range 0 3)))
           ⧩
           [2, 0, 5]
```

Reference implementation: [`Loop.broadcast`](reference.u#:~:text=Loop.broadcast%20%3A), [`Loop.spread`](reference.u#:~:text=Loop.spread%20%3A).

The second example reads its array twice: the smallest element must be known before the
subtraction starts, so the run makes two passes. Each element less the mean of all of
them, written into a new array, runs at 2.1 billion elements per second.

### Derived operations over levels

`expand`, `broadcast` and `reduce` / `fold` / `foldLeft` are enough for the operations that change how many
elements there are. Here are three of them, each a line or two over those.

#### `compact`

``` 
Loop.compact : Loop p d a -> Loop p (Nest d) a
```

`Loop.compact l` puts each value of `l` one level down: a segment of one slot under each value, and no segment under a gap.

``` unison
use Universal < > <= >= ==

Loop.compact : Loop p d a -> Loop p (Nest d) a
Loop.compact l = Loop.broadcast l (Loop.expand (Loop.map (_ -> 1) l))

> Loop.rows (Loop.compact (Loop.filter (x -> x > 2) (Loop.range 0 5)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + Loop.compact : Loop p d a -> Loop p (Nest d) a

  Run `update` to apply these changes to your codebase.

    6 | > Loop.rows (Loop.compact (Loop.filter (x -> x > 2) (Loop.range 0 5)))
          ⧩
          [[3], [4]]
```

The new level holds only the values that passed the filter, with no gaps between them. A
[`Sink.into`](#sinkinto) of it packs them into an array.

#### `replicate`

``` 
Loop.replicate : Nat -> Loop p d a -> Loop p (Nest d) a
```

`Loop.replicate k l` puts a segment of `k` slots under each value of `l`, each holding that value.

``` unison
Loop.replicate : Nat -> Loop p d a -> Loop p (Nest d) a
Loop.replicate k l = Loop.broadcast l (Loop.expand (Loop.map (_ -> k) l))

> Loop.rows (Loop.replicate 2 (Loop.range 0 3))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + Loop.replicate : Nat -> Loop p d a -> Loop p (Nest d) a

  Run `update` to apply these changes to your codebase.

    4 | > Loop.rows (Loop.replicate 2 (Loop.range 0 3))
          ⧩
          [[0, 0], [1, 1], [2, 2]]
```

#### `expandWith`

``` 
Loop.expandWith : (a -> Nat) -> (a -> Nat -> b) -> Loop p d a -> Loop p (Nest d) b
```

`Loop.expandWith len elem l` puts a segment of `len x` slots under each value `x` of `l`, with `elem x j` in slot `j`.

``` unison
use Universal < > <= >= ==

Loop.expandWith : (a -> Nat) -> (a -> Nat -> b) -> Loop p d a -> Loop p (Nest d) b
Loop.expandWith len elem l =
  js = Loop.expand (Loop.map len l)
  Loop.zipWith elem (Loop.broadcast l js) js

> Loop.rows (Loop.expandWith (x -> x) (x j -> x Nat.* 10 + j) (Loop.range 0 4))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + Loop.expandWith : (a ->{g2} Nat)
                      -> (a ->{g1} Nat ->{g} b)
                      -> Loop p d a
                      -> Loop p (Nest d) b

  Run `update` to apply these changes to your codebase.

    8 | > Loop.rows (Loop.expandWith (x -> x) (x j -> x Nat.* 10 + j) (Loop.range 0 4))
          ⧩
          [[], [10], [20, 21], [30, 31, 32]]
```

`expand` is the `expandWith` whose `len` and `elem` give back `x` and `j`. An `expandWith` of
three slots under each element, summed, runs at 21 billion elements per second.

### `flatMap`

``` 
Loop.flatMap : (Loop Var One a -> Loop Var (Nest One) b) -> Loop p d a -> Loop p (Nest d) b
Loop.capture : Loop p d a -> Loop Var d a
```

`Loop.flatMap f l` makes a new level using `f` under each slot of `l`. `Loop.capture` lets a loop from outside be used inside `f` (below).

`f` takes the slot's value as a scalar loop and gives a loop of one level, so it is written with the same operations as everything else:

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

Reference implementation: [`Loop.flatMap`](reference.u#:~:text=Loop.flatMap%20%3A), [`Loop.capture`](reference.u#:~:text=Loop.capture%20%3A).

**The function is applied once.** The runtime applies `f` to a loop that stands for every
slot's value, and compiles the loop it gives under the outer loop: `flatMap (x -> Loop.expand x) l` is the same nested loop as `Loop.expand l`. The types prevent `f` from running the input `Loop`:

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

`Loop.capture` can be used to convert the marker type to `Var`, for use within `flatMap`. It isn't usually necessary, since the `p` parameter is left free and is passed along.

A matrix times a vector, with the matrix's rows made by a `flatMap` of their numbers, runs
at 10 billion elements per second with the JIT on and 2.0 billion with it off.

### `flatten`

``` 
Loop.flatten : Loop p (Nest (Nest d)) a -> Loop p (Nest d) a
```

`Loop.flatten l` concatenates the two deepest levels. A parent gap and an empty segment add nothing, and a gap inside a segment stays a gap.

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

-- rows with no last slot, each ended by a takeThrough of its own
cutRows = Loop.flatten (Loop.flatMap (_ -> Loop.takeThrough (j -> j >= 2) Loop.nats) (Loop.range 0 3))
> Loop.toList cutRows

-- with no last slot, they are as long as a loop they are combined with as far as the shorter
> Loop.toSlots (Loop.zipWith (+) cutRows (Loop.range 0 12))

-- and a takeThrough ends them, as it ends Loop.nats
> Loop.toList (Loop.takeThrough (x -> x >= 5) (Loop.flatten (Loop.flatMap (_ -> Loop.nats) (Loop.range 0 3))))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + cutRows     : Loop p (Nest One) Nat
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

    22 | > Loop.toList cutRows
           ⧩
           [0, 1, 2, 0, 1, 2, 0, 1, 2]

    25 | > Loop.toSlots (Loop.zipWith (+) cutRows (Loop.range 0 12))
           ⧩
           [ Some 0
           , Some 2
           , Some 4
           , Some 3
           , Some 5
           , Some 7
           , Some 6
           , Some 8
           , Some 10
           , None
           , None
           , None
           ]

    28 | > Loop.toList (Loop.takeThrough (x -> x >= 5) (Loop.flatten (Loop.flatMap (_ -> Loop.nats) (Loop.range 0 3))))
           ⧩
           [0, 1, 2, 3, 4, 5]
```

Reference implementation: [`Loop.flatten`](reference.u#:~:text=Loop.flatten%20%3A), [`Seg.join`](reference.u#:~:text=Seg.join%20%3A).

The joined segment has a last slot if there are so many rows and each has one. A row with
none (a `takeThrough` of `Loop.nats`) is as long as the slots up to its cut, and the next
row follows; but the rows joined have no last slot either, so what they are combined with
decides where they end, as with `Loop.nats` itself. That is what lets a `takeThrough` end
`flatMap (_ -> Loop.nats) l`, which never gets past its first row.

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
| a sum of it, of Floats | 13 billion (14 billion for the sum of each segment's sums) |
| a `zipWith` with an array's elements, summed: Nats | 4.1 billion |
| the same of Floats | 1.5 billion |
| a `scan` of it by `Nat.+`, summed | 2.1 billion (4.2 billion for a `scan` of each segment) |
| a `scanLeft` of it by `Float.+`, folded | 800 million |
| a `foldLeft` of it | 730 million |

**Orders.** `reduce`, `scan` and `fold` may combine in [any order their function allows](README.md#orders).

### `unflatten`

``` 
Loop.unflatten : Loop p (Nest d) Nat -> Loop p (Nest d) a -> Loop p (Nest (Nest d)) a
```

`Loop.unflatten lengths xs` makes a new level: under each slot of `lengths` holding `n`, a
row of `n` slots, taken in order from `xs`'s segment under the same parent. Row `r` starts
where the rows before it end. The rows' shape comes from the lengths alone, and `xs` only
fills them in:

  - lengths that sum to less than the segment leave the rest of it out;
  - a row past the end of the segment has gaps there;
  - `xs` is taken by slot, gaps included (`dense` it first to take only its values);
  - a gap in `lengths` is a parent gap: no row, and none of `xs` is used.

``` 
Loop.unflatten [2, 0, 3] [10, 11, 12, 13, 14]  -- rows [10, 11], [], [12, 13, 14]
Loop.unflatten [2, 4] [1, 2, 3, 4]             -- rows [1, 2], [3, 4, _, _]
```

It streams, so it reads no element twice: an `xs` read from an array is each row read from
its start. The slow path takes an `xs` with a length (one with no last slot raises).

Reference implementation: [`Loop.unflatten`](reference.u#:~:text=Loop.unflatten%20%3A).

### `parents`

``` 
Loop.parents : Loop p (Nest d) a -> Loop p d ()
```

`Loop.parents l` has a slot holding `()` for each segment of `l`'s deepest level: the space one level up. A parent gap is a gap.

``` unison
use Universal < > <= >= ==
use Nat + *

> Loop.toSlots (Loop.map (_ -> 1) (Loop.parents (Loop.expand (Loop.filter (x -> x > 1) (Loop.range 0 4)))))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    4 | > Loop.toSlots (Loop.map (_ -> 1) (Loop.parents (Loop.expand (Loop.filter (x -> x > 1) (Loop.range 0 4)))))
          ⧩
          [None, None, Some 1, Some 1]
```

Reference implementation: [`Loop.parents`](reference.u#:~:text=Loop.parents%20%3A).

### `append`

``` 
Loop.append : Loop p (Nest d) a -> Loop p (Nest d) a -> Loop p (Nest d) a
```

`Loop.append a b` is `a`'s slots followed by `b`'s. For root loops, that is the elements of `a`, then those of `b`. For loops of more levels it works at the deepest level: under each parent slot, `a`'s segment, then `b`'s. The levels above line up as [`alignWith`](#alignwith)'s do, so where one side has a parent gap, or fewer rows, the other side's segment stands alone, and a parent slot is a gap only where both are. A gap inside a segment stays a gap.

``` unison
use Nat *

> Loop.toList (Loop.append (Loop.range 0 3) (Loop.range 10 12))
-- the second's gap at 1, kept where it is
> Loop.toSlots (Loop.append (Loop.range 0 2) (Loop.filter (x -> not (Nat.eq x 1)) (Loop.range 0 3)))
-- rows of 2, 0 and 1 slots, then rows of 1 and 2: the third row has nothing after it
> Loop.rows (Loop.append (Loop.expand (Loop.fromArray (PrimitiveArray.Nats.fromList [2, 0, 1]))) (Loop.map (x -> x * 10) (Loop.expand (Loop.fromArray (PrimitiveArray.Nats.fromList [1, 2])))))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    3 | > Loop.toList (Loop.append (Loop.range 0 3) (Loop.range 10 12))
          ⧩
          [0, 1, 2, 10, 11]

    5 | > Loop.toSlots (Loop.append (Loop.range 0 2) (Loop.filter (x -> not (Nat.eq x 1)) (Loop.range 0 3)))
          ⧩
          [Some 0, Some 1, Some 0, None, Some 2]

    7 | > Loop.rows (Loop.append (Loop.expand (Loop.fromArray (PrimitiveArray.Nats.fromList [2, 0, 1]))) (Loop.map (x -> x * 10) (Loop.expand (Loop.fromArray (PrimitiveArray.Nats.fromList [1, 2])))))
          ⧩
          [[0, 1, 0], [0, 10], [0]]
```

Two root loops appended run as one loop over the first's slots, then the second's, each read with no check per element: the run steps from one to the other. A sum of an array of 100,000 elements appended to one of 7 takes 140 ps an element with the JIT on, against 97 for the 100,007 elements in one array.

A `takeThrough` inside the first ends it at its cut, with a last slot or without, and the second follows from there. Of a first segment with no last slot that nothing ends, the second is never reached. A second segment with no last slot makes the result one with no last slot.

Reference implementation: [`Loop.append`](reference.u#:~:text=Loop.append%20%3A), [`Seg.append`](reference.u#:~:text=Seg.append%20%3A).

## Everything else

### `searchSorted`

``` 
Loop.searchSorted : PrimitiveArray a -> Loop p d a -> Loop p d Nat
```

`Loop.searchSorted sorted values` gives, for each value, the number of elements of the sorted array that are less than it: where the value would be inserted.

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

Reference implementation: [`Loop.searchSortedBy`](reference.u#:~:text=Loop.searchSortedBy%20%3A).

The order is the one the array's sort uses: for floats, `-0.0` is before `+0.0` and every NaN is equal and last. (The reference's version, `searchSortedBy`, takes the order as an argument.)

100,000 values searched in a sorted array of 1,024 run at 130 million elements per second.

## Results

An empty result is an ordinary outcome, so it is in the type: a run gives `None` when the
scalar's slot is a gap. An `Exception` from a run is a bug in the program: an index out of
bounds, a builtin failing inside a function (a division by zero), or an endless loop read
whole.

### `runOptional`

``` 
Loop.runOptional : Loop () One r ->{Exception} Optional r
```

`Loop.runOptional l` runs the loop. It gives the scalar's value, or `None` if its slot is a gap.

``` unison
use Universal < > <= >= ==

> noFail do Loop.runOptional (Loop.reduce 0 (Nat.+) (Loop.range 0 4))
> noFail do Loop.runOptional (Loop.filter (x -> x > 10) (Loop.scalar 3))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    3 | > noFail do Loop.runOptional (Loop.reduce 0 (Nat.+) (Loop.range 0 4))
          ⧩
          Some 6

    4 | > noFail do Loop.runOptional (Loop.filter (x -> x > 10) (Loop.scalar 3))
          ⧩
          None
```

Reference implementation: [`Loop.runOptional`](reference.u#:~:text=Loop.runOptional%20%3A).

`Loop.run`, one of the [helpers](README/prelude.md), raises at a gap instead.

### `collectBoxed`

``` 
Loop.collectBoxed : Loop p d a -> Loop p One (ImmutableArray a)
```

`Loop.collectBoxed l` is a scalar holding a new boxed array of the values of `l`, in order, for elements of any type. Gaps are left out.

``` unison
> noFail do Loop.run (Loop.collectBoxed (Loop.map (x -> (x, Nat.toText x)) (Loop.range 0 3)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > noFail do Loop.run (Loop.collectBoxed (Loop.map (x -> (x, Nat.toText x)) (Loop.range 0 3)))
          ⧩
          Array.fromList [(0, "0"), (1, "1"), (2, "2")]
```

Reference implementation: [`Loop.collectBoxed`](reference.u#:~:text=Loop.collectBoxed%20%3A).

## Sinks

Writes into packed arrays are not loops. A `Loop.Sink g r` describes writes into arrays of
region `g` and a result `r`. Sinks combine with [`Sink.map2`](#sinkmap-and-sinkmap2), and
[`Sink.run`](#sinkrun) runs the combination as one pass over the data, however many outputs
it has. What a run may read of the arrays it writes is in [Reads and writes](#reads-and-writes).

### `Sink.collect`

``` 
Loop.Sink.collect : (Nat ->{g} MutablePrimitiveArray g a) -> Loop () d a -> Loop.Sink g (MutablePrimitiveArray g a)
```

`Loop.Sink.collect new l` makes a new array with `new`, one of the array constructors, which
says what kind of array to make and where. It writes the values of `l` into it in order, and
its result is the array. The number of values need not be known first.

``` unison
use Universal < > <= >= ==

-- A new immutable array of a loop's values.
collectNats : Loop () d Nat -> PrimitiveArray Nat
collectNats l = Scope.run do
  noFail do MutablePrimitiveArray.freeze (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Nats.Scope.new l))

> PrimitiveArray.toList (collectNats (Loop.filter (x -> x > 2) (Loop.map (x -> x Nat.* 2) (Loop.range 0 5))))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + collectNats : Loop () d Nat -> PrimitiveArray Nat

  Run `update` to apply these changes to your codebase.

    8 | > PrimitiveArray.toList (collectNats (Loop.filter (x -> x > 2) (Loop.map (x -> x Nat.* 2) (Loop.range 0 5))))
          ⧩
          [4, 6, 8]
```

Reference implementation: [`Loop.Sink.collect`](reference.u#:~:text=Loop.Sink.collect%20%3A).

A `collect` of the elements that pass a filter runs at 1.3 billion elements per second.

### `Sink.into`

``` 
Loop.Sink.into : MutablePrimitiveArray g a -> Nat -> Loop () d a -> Loop.Sink g Nat
```

`Loop.Sink.into dst off l` writes slot number `i` of `l` to `dst[off + i]`. A gap leaves that
element alone, so `into` keeps positions; to pack the values that pass a filter into an
existing array, write a [`compact`](#compact) of them. Its result is the number of slots.

``` unison
use Universal < > <= >= ==

-- the gap leaves the 9 where it was
> Scope.run do
    dst = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList [9, 9, 9, 9])
    n = noFail do Loop.Sink.run (Loop.Sink.into dst 1 (Loop.filter (x -> Nat.mod x 2 == 0) (Loop.range 0 3)))
    (n, PrimitiveArray.toList (MutablePrimitiveArray.freeze dst))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    4 | > Scope.run do
          ⧩
          (3, [9, 0, 9, 2])
```

Reference implementation: [`Loop.Sink.into`](reference.u#:~:text=Loop.Sink.into%20%3A).

An `into` of a `map` over an existing array runs at 7.2 billion elements per second.

### `Sink.scatterWith`

``` 
Loop.Sink.scatterWith : (a -> b -> a) -> MutablePrimitiveArray g a -> Loop () d Nat -> Loop () d b -> Loop.Sink g ()
```

`Loop.Sink.scatterWith f dst idx vals` sets `dst[i]` to `f dst[i] v` for each index `i` of
`idx` and value `v` of `vals`, in path order. Its result is `()`.

``` unison
use Universal < > <= >= ==

-- a histogram: how many values fall on each index
> Scope.run do
    counts = MutablePrimitiveArray.Nats.Scope.new 4
    values = Loop.fromArray (PrimitiveArray.Nats.fromList [3, 0, 3, 1, 3])
    noFail do Loop.Sink.run (Loop.Sink.scatterWith (+) counts values (Loop.map (_ -> 1) values))
    PrimitiveArray.toList (MutablePrimitiveArray.freeze counts)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    4 | > Scope.run do
          ⧩
          [1, 1, 0, 3]
```

Reference implementation: [`Loop.Sink.scatterWith`](reference.u#:~:text=Loop.Sink.scatterWith%20%3A).

A histogram of 100,000 values into 1,024 counts runs at 930 million elements per second.

### `Sink.partition`

``` 
Loop.Sink.partition : Nat -> MutablePrimitiveArray g a -> Loop () d (Nat, a) -> Sink g (PrimitiveArray Nat)
```

`Loop.Sink.partition k dst l` writes the values of `l`'s pairs into `dst` from index 0,
grouped by key: key 0's first, then key 1's, up to key `k - 1`, each key's in order (a
stable counting sort). Its result is each key's count. A key of `k` or more, or more values
than `dst` holds, raises. With the counts, `unflatten` makes the groups rows; one pass of a
radix sort is a partition by a digit.

``` 
-- 5, 3, 8, 1, 4 by x mod 3: dst [3, 1, 4, 5, 8], counts [1, 2, 2]
Loop.Sink.partition 3 dst (Loop.map (x -> (Nat.mod x 3, x)) xs)
```

Reference implementation: [`Loop.Sink.partition`](reference.u#:~:text=Loop.Sink.partition%20%3A).

### `Sink.valueOptional` and `Sink.pure`

``` 
Loop.Sink.valueOptional : Loop () One r -> Loop.Sink g (Optional r)
Loop.Sink.pure : r -> Loop.Sink g r
```

`Loop.Sink.valueOptional l` writes nothing. Its result is the scalar's value, or `None` if its
slot is a gap. `Loop.Sink.pure r` writes nothing, and its result is `r`.

``` unison
> Scope.run do noFail do Loop.Sink.run (Loop.Sink.valueOptional (Loop.reduce 0 (Nat.+) (Loop.range 0 4)))
> Scope.run do noFail do Loop.Sink.run (Loop.Sink.pure "nothing written")
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do noFail do Loop.Sink.run (Loop.Sink.valueOptional (Loop.reduce 0 (Nat.+) (Loop.range 0 4)))
          ⧩
          Some 6

    2 | > Scope.run do noFail do Loop.Sink.run (Loop.Sink.pure "nothing written")
          ⧩
          "nothing written"
```

Reference implementation: [`Loop.Sink.valueOptional`](reference.u#:~:text=Loop.Sink.valueOptional%20%3A), [`Loop.Sink.pure`](reference.u#:~:text=Loop.Sink.pure%20%3A).

### `Sink.map` and `Sink.map2`

``` 
Loop.Sink.map : (a ->{Exception} b) -> Loop.Sink g a -> Loop.Sink g b
Loop.Sink.map2 : (a -> b ->{Exception} c) -> Loop.Sink g a -> Loop.Sink g b -> Loop.Sink g c
```

`Loop.Sink.map f s` applies `f` to the result of `s`. `Loop.Sink.map2 f s t` does the writes
of both sinks, in one pass, and its result is `f` of their results.

``` unison
use Universal < > <= >= ==

-- A sink's value, raising if it is a gap.
Loop.Sink.value : Loop () One r -> Loop.Sink g r
Loop.Sink.value l =
  present = cases
    Some r -> r
    None -> Exception.raise (Failure (typeLink Loop) "Loop.Sink.value: the result is empty" (Any ()))
  Loop.Sink.map present (Loop.Sink.valueOptional l)

-- two results from one pass: the values above 2, and the sum of all of them
> Scope.run do
    xs = Loop.map (x -> x Nat.* 3) (Loop.range 0 5)
    above = Loop.Sink.collect MutablePrimitiveArray.Nats.Scope.new (Loop.filter (x -> x > 2) xs)
    total = Loop.Sink.value (Loop.reduce 0 (+) xs)
    (arr, s) = noFail do Loop.Sink.run (Loop.Sink.map2 (arr s -> (arr, s)) above total)
    (PrimitiveArray.toList (MutablePrimitiveArray.freeze arr), s)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + Loop.Sink.value : Loop () One r -> Loop.Sink g r

  Run `update` to apply these changes to your codebase.

    12 | > Scope.run do
           ⧩
           ([3, 6, 9, 12], 30)
```

Reference implementation: [`Loop.Sink.map`](reference.u#:~:text=Loop.Sink.map%20%3A), [`Loop.Sink.map2`](reference.u#:~:text=Loop.Sink.map2%20%3A).

A `collect` and a sum in one run, as in the example, run at 1.6 billion elements per second.

### `Sink.run`

``` 
Loop.Sink.run : Loop.Sink g r ->{g, Exception} r
```

`Loop.Sink.run s` runs a sink: it does the writes of `s`, in one pass over the loops they
read, and gives its result. Each example above ends with one.

Reference implementation: [`Loop.Sink.run`](reference.u#:~:text=Loop.Sink.run%20%3A).

### Reads and writes

  - **Every read sees the arrays as they were before the run.** A loop may read (through
    `unsafeFreeze`) an array that a sink of the same run writes. A map written back over its
    own input runs in place. Any other read of a destination reads the old values; the
    runtime copies the input first unless it can see that each element is read before it is
    written.
  - **Two `into`s whose destinations overlap raise** before anything is written.
  - **`into` from a space whose length is known up front** checks that the destination is
    long enough before writing. From a space one level down (a `compact`), the length is only
    known by running, so it writes until the destination is full and then raises.
  - **`scatterWith` checks every index** before anything is written.

``` unison
-- the old values are read: each element becomes the one before it
> Scope.run do
    a = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList [1, 2, 3])
    old = Loop.read (MutablePrimitiveArray.unsafeFreeze a) (Loop.range 0 2)
    _ = noFail do Loop.Sink.run (Loop.Sink.into a 1 old)
    PrimitiveArray.toList (MutablePrimitiveArray.freeze a)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    2 | > Scope.run do
          ⧩
          [1, 1, 2]
```
