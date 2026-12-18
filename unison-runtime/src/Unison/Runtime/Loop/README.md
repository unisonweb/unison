This document describes the `Loop` type, for writing high performance code
that operates over [primitive arrays](../PrimitiveArray/README.md). This file acts as
a tutorial for the API and design and implementation overview. It is also a Unison transcript,
runnable with:

``` 
ucm transcript unison-runtime/src/Unison/Runtime/Loop/README/prelude.md unison-runtime/src/Unison/Runtime/Loop/README.md
```

That runs [`README/prelude.md`](README/prelude.md) first, then this file in the same codebase,
and writes to `README.output.md` beside this file. The prelude defines a few helpers that the
examples use (`Loop.range`, `Loop.fromArray`, `Loop.run`, `Loop.toList`, `Loop.rows` and
others), each a line or two over the builtins, and loads the reference implementation. (`stack exec transcripts README` does the same and rewrites this file in place; the transcripts proof runs that.)

This program takes the numbers up to ten million, multiplies each by 5, keeps the ones under ten million, and sums them:

``` unison :hide
example : '{Exception} Float
example = do
  Loop.range 0 10000000
    |> Loop.map Nat.toFloat
    |> Loop.map (x -> x Float.* 5.0)
    |> Loop.filter (x -> x < 10000000.0)
    |> Loop.reduce 0.0 (Float.+)
    |> Loop.run
```

``` ucm
scratch/main> run example

  9.999995e12
```

The `Loop.run` runs the pipeline as one loop with no intermediate arrays. It processes 3.6 billion elements per second with the JIT on, and 290 million elements per second with it off (measured on an Apple M6 chip). See
[`loop-readme-benchmarks.md`](../../../../../unison-src/transcripts-manual/loop-readme-benchmarks.md),
and runs in [benchmarks](benchmarks/README.md).

In the rest of this document:

  - [The model](#the-model) defines what a loop is and gives a simple, precise reference implementation.
  - [The full API](#the-full-api) lists every operation. Each is described, one at a time with
    its reference definition and examples, in [`API.md`](API.md).
  - [Rules](#rules) collects what holds for every loop: orders, failures, sharing.
  - [Implementation](#implementation) is a tour of the code.

The `Loop` type and its implementation draws on [Strymonas](https://arxiv.org/pdf/2211.13461) work (also see [this follow up](https://arxiv.org/abs/2412.15768)) by Kiselyov et. al, which gives an approach to highly performant and expressive fused stream processing. Our treatment is a little different and makes a few extensions:

  - We use the JIT rather than explicit staging, to allow ordinary Unison functions to be used `Loop.map`, `filter`, etc.
  - We also explicitly track the dimensionality of the streams in the types, so you can have 2D streams (a lazy matrix), 3D streams, and beyond.
  - We allow gaps in the streams, with collapsing these gaps being a separate operation (whereas traditionally, `filter` will do both filtering and collapsing in one operation). This separation turns out to be extremely useful when doing work on sum types in columnar form, so for instance, you can do a vectorized match and multiplexing within a `Loop`.

## The model

A `Loop p d a` is a lazy multidimensional array whose values are of type `Optional a`. We call each value a "slot". A `None` slot is called a "gap".

The type `d` indicates the dimensionality (or "depth") of the array:

  - A `Loop p One a` represents a single `Optional a`.
  - A `Loop p (Nest One) a` represents a `Nat -> Optional a`.
  - A `Loop p (Nest (Nest One)) a` represents a `(Nat, Nat) -> Optional a`.
  - etc

`Nest` and `One` are just marker types with no constructors. Operations in the API use the dimensionality parameter to prevent combinations that don't make sense, like zipping two `Loop` values with different dimensionality.

The type `p` is a marker which indicates whether the `Loop` is runnable. Most operations leave it alone, except [`flatMap`](API.md#flatmap), which restricts running to ensure the control flow of the `Loop` is static. We'll cover it later.

Here's the simple reference implementation, a tree whose depth matches the dimensionality of the array. Each level of the tree is called a "segment":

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
  - `endedBy i` is `true` when the segment has no value at slot `i` or at any slot after it. For a segment of `n` slots that is `i >= n`. It matters for a segment with no size: `takeThrough` ends such a segment by making `endedBy` true for every slot after the one that matched, and that is how whatever reads the segment knows where to stop. (A segment with a size that `takeThrough` cuts is one of the smaller size.)

Notice that with this representation, a gap can exist at the leaves, or at any parent node. We'll see later that operations like `filter` create gaps, without renumbering slots after the gap, so loops created from the same source will stay lined up after a filter.

### A few examples

Here's the dot product of two `Float` arrays:

``` unison
dot : Loop p (Nest One) Float -> Loop p (Nest One) Float -> Loop p One Float
dot x y =
  Loop.zipExactWith (Float.*) x y |> Loop.reduce 0.0 (Float.+)

-- Floats.vector is a helper for creating a 1D Float Loop
xs : Loop p (Nest One) Float
xs = Floats.vector [1.0, 2.0, 3.0]

ys : Loop p (Nest One) Float
ys = Floats.vector [4.0, 5.0, 6.0]

zs : Loop p (Nest One) Float
zs = Floats.vector [4.0, 5.0]

> noFail do dot xs ys |> Loop.runOptional
> noFail do dot xs zs |> Loop.runOptional
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + dot : Loop p (Nest One) Float
          -> Loop p (Nest One) Float
          -> Loop p One Float
  + xs  : Loop p (Nest One) Float
  + ys  : Loop p (Nest One) Float
  + zs  : Loop p (Nest One) Float

  Run `update` to apply these changes to your codebase.

    15 | > noFail do dot xs ys |> Loop.runOptional
           ⧩
           Some 32.0

    16 | > noFail do dot xs zs |> Loop.runOptional
           ⧩
           None
```

`Loop.zipExactWith` pairs two loops, producing a gap if the lengths differ. ([`zipWith`](API.md#zipwith) ends at the shorter side instead, and [`alignWith`](API.md#alignwith) ends at the longer side.)

Here's another example, multiplying a matrix by a vector. The matrix is a 2-level loop, and the vector is a 1-level loop, reflected in the types:

``` unison
matrixTimes : Loop p (Nest (Nest One)) Float  
           -> Loop q (Nest One) Float 
           -> Loop p (Nest One) Float
matrixTimes m v =
  -- Loop.across puts a vector along every row of a matrix
  -- It's defined using `Loop.flatMap`.
  Loop.zipWith (Float.*) m (Loop.across v m)
    |> Loop.reduce 0.0 (Float.+)

> let 
    m = 
      matrixTimes 
        (Floats.matrix [[1.0, 2.0, 3.0], [4.0, 5.0, 6.0]])
        (Floats.vector [1.0, 0.0, 2.0])
    Loop.toList m
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + matrixTimes : Loop p (Nest (Nest One)) Float
                  -> Loop q (Nest One) Float
                  -> Loop p (Nest One) Float

  Run `update` to apply these changes to your codebase.

    11 |     m = 
           ⧩
           [7.0, 16.0]
```

For a matrix of 1,000 rows and 1,000 columns this runs at 10 billion matrix elements per second with the JIT on, and 1.9 billion with it off. Nothing is copied: the vector's elements are read where they are, once for each row.

Note: there is also a more specialized `Floats.matrixMultiply` function which uses BLAS where available, and is 2-5x faster for multiplying a matrix by a vector, and about 20x faster for multiplying a matrix by a matrix. It doesn't support fusion like the `Loop` API does, though.

Values in a loop don't need to  be numbers: they can be tuples, records, or sum types, as long as these are built from numbers. Here's are a few loops over an array of shapes. For larger arrays these types of loops can process billions of elements per second, the same speed as if the values were manually unpacked into a columnar representation of the sum types. (See [`readBoxed`](API.md#readboxed) for details).

``` unison
type Shape = Circle Float | Rect Float Float | Triangle Float Float

use Float * +

area : Shape -> Float
area = cases
  Circle r -> 3.14159 * r * r
  Rect w h -> w * h
  Triangle b h -> 0.5 * b * h

totalArea : Loop p (Nest d) Shape -> Loop p d Float
totalArea shapes = Loop.reduce 0.0 (+) (Loop.map area shapes)

isCircle : Shape -> Boolean
isCircle = cases
  Circle _ -> true
  _ -> false

shapes : ImmutableArray Shape
shapes = ImmutableArray.fromList [Circle 1.0, Rect 2.0 5.0, Triangle 3.0 6.0, Rect 4.0 0.5]

> noFail do Loop.run (totalArea (Loop.fromBoxedArray shapes))
> noFail do Loop.run (totalArea (Loop.filter isCircle (Loop.fromBoxedArray shapes)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type Shape

  + area      : Shape -> Float
  + isCircle  : Shape -> Boolean
  + shapes    : ImmutableArray Shape
  + totalArea : Loop p (Nest d) Shape -> Loop p d Float

  Run `update` to apply these changes to your codebase.

    22 | > noFail do Loop.run (totalArea (Loop.fromBoxedArray shapes))
           ⧩
           24.14159

    23 | > noFail do Loop.run (totalArea (Loop.filter isCircle (Loop.fromBoxedArray shapes)))
           ⧩
           3.14159
```

`Loop.fromBoxedArray` is a helper, like `Loop.fromArray`, over [`Loop.readBoxed`](API.md#readboxed), which reads an array of any values. When the elements are made of numbers, the run lays them out as columns of numbers, one for each word of a `Shape`: which constructor it is, then its fields. The loop reads those, so it never builds or takes apart a `Shape`, and the `match` in `area` becomes a branch on the constructor.

### The full API

Here is the full set of builtins for constructing and transforming `Loop` values. Each links to its section in [`API.md`](API.md), which introduces the operations one at a time, with examples.

**Constructing a loop**

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.scalar`](API.md#scalar-and-expand) | `a -> Loop p One a` | A single scalar. |
| [`Loop.expand`](API.md#scalar-and-expand) | `Loop p d Nat -> Loop p (Nest d) Nat` | Increase the dimensionality of the input by 1. Each slot under `n` becomes a segment with the range `0` to `n - 1`. |
| [`Loop.nats`](API.md#nats) | `Loop p (Nest One) Nat` | `0, 1, 2, ...`: infinite loop of the natural numbers. |
| [`Loop.read`](API.md#read) | `PrimitiveArray a -> Loop p d Nat -> Loop p d a` | The array's element at each index. An index out of bounds raises. |
| [`Loop.readBoxed`](API.md#readboxed) | `ImmutableArray a -> Loop p d Nat -> Loop p d a` | As `Loop.read`, for an array of any values. |
| [`Loop.spread`](API.md#broadcast-and-spread) | `Loop p One a -> Loop p d b -> Loop p d a` | Gives every slot of the second loop's space the scalar's value. |

**Transforming a loop**

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.map`](API.md#map) | `(a -> b) -> Loop p d a -> Loop p d b` | Applies the function to each value. Gaps stay gaps. |
| [`Loop.filter`](API.md#filter) | `(a -> Boolean) -> Loop p d a -> Loop p d a` | Turns each value that fails the test into a gap. |
| [`Loop.somes`](API.md#somes) | `Loop p d (Optional a) -> Loop p d a` | `Some x` becomes `x`, and `None` becomes a gap. |
| [`Loop.takeThrough`](API.md#takethrough) | `(a -> Boolean) -> Loop p d a -> Loop p d a` | Keeps each slot up to and including the first that passes the test. |
| [`Loop.scan`](API.md#scan) | `a -> (a -> a -> a) -> Loop p d a -> Loop p d a` | The running combination of each segment. The function must be associative, with the first argument its identity. |
| [`Loop.scanLeft`](API.md#scanleft) | `b -> (b -> a -> b) -> Loop p d a -> Loop p d b` | The running left fold of each segment, with any function. Slower than `scan`. |
| [`Loop.zipWith`](API.md#zipwith) | `(a -> b -> c) -> Loop p d a -> Loop p d b -> Loop p d c` | Combines two loops slot by slot. A gap in either side yields a gap, and segments of different lengths give the shorter.
| [`Loop.alignWith`](API.md#alignwith) | `(a -> c) -> (b -> c) -> (a -> b -> c) -> Loop p d a -> Loop p d b -> Loop p d c` | Combines two loops slot by slot, keeping slots that either side has. Segments of different lengths give the longer. |
| [`Loop.zipExactWith`](API.md#zipexactwith) | `(a -> b -> c) -> Loop p d a -> Loop p d b -> Loop p d c` | Like `zipWith`, but a gap on either side yields a gap, and segments of different lengths give a gap in the parent slot. |
| [`Loop.index`](API.md#index) | `Loop p d a -> Loop p d Nat` | Each slot's index in its segment, at gaps too. |

**Reducing a level**

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.reduce`](API.md#reduce) | `a -> (a -> a -> a) -> Loop p (Nest d) a -> Loop p d a` | Combines each segment into its parent's slot. The function must be associative and commutative, with the first argument its identity. |
| [`Loop.fold`](API.md#fold) | `a -> (a -> a -> a) -> Loop p (Nest d) a -> Loop p d a` | Combines each segment into its parent's slot, keeping the elements' order. The function must be associative, with the first argument its identity. Slower than `reduce`. |
| [`Loop.foldLeft`](API.md#foldleft) | `b -> (b -> a -> b) -> Loop p (Nest d) a -> Loop p d b` | Folds each segment from the left into its parent's slot, with any function. Slower than `fold`. |

**Making and joining levels**

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.flatMap`](API.md#flatmap) | `(Loop Var One a -> Loop Var (Nest One) b) -> Loop p d a -> Loop p (Nest d) b` | A new level: under each slot, the loop the function gives for the slot's value. |
| [`Loop.capture`](API.md#flatmap) | `Loop p d a -> Loop Var d a` | A loop from outside a function given to `flatMap`, for use inside it. |
| [`Loop.flatten`](API.md#flatten) | `Loop p (Nest (Nest d)) a -> Loop p (Nest d) a` | The two deepest levels as one: under each slot, its segments end to end. |
| [`Loop.parents`](API.md#parents) | `Loop p (Nest d) a -> Loop p d ()` | A slot for each segment of the deepest level. |
| [`Loop.append`](API.md#append) | `Loop p (Nest d) a -> Loop p (Nest d) a -> Loop p (Nest d) a` | The first's slots, then the second's: under each parent slot, the first's segment of the deepest level followed by the second's. |

**Everything else**

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.broadcast`](API.md#broadcast-and-spread) | `Loop p d a -> Loop p (Nest d) b -> Loop p (Nest d) a` | Gives each slot of the second loop's space its parent's value from the first. |
| [`Loop.collectBoxed`](API.md#collectboxed) | `Loop p d a -> Loop p One (ImmutableArray a)` | A new boxed array of the loop's values, for elements of any type. |
| [`Loop.runOptional`](API.md#runoptional) | `Loop () One r ->{Exception} Optional r` | Runs the loop. Gives the scalar's value, or `None` if its slot is a gap. |
| [`Loop.searchSorted`](API.md#searchsorted) | `PrimitiveArray a -> Loop p d a -> Loop p d Nat` | For each value, how many elements of the sorted array are less than it. |

You can consume a `Loop` using a `Sink`. Here are the functions:

| Function | Type | Description |
| --- | --- | --- |
| [`Loop.Sink.into`](API.md#sinkinto) | `MutablePrimitiveArray g a -> Nat -> Loop () d a -> Sink g Nat` | Writes slot `i` to the array at the offset plus `i`, leaving the element alone at a gap. Its result is the number of slots. |
| [`Loop.Sink.collect`](API.md#sinkcollect) | `(Nat ->{g} MutablePrimitiveArray g a) -> Loop () d a -> Sink g (MutablePrimitiveArray g a)` | Makes a new array, with the given function, of the loop's values in order. |
| [`Loop.Sink.scatterWith`](API.md#sinkscatterwith) | `(a -> b -> a) -> MutablePrimitiveArray g a -> Loop () d Nat -> Loop () d b -> Sink g ()` | For each index `i` and value `v`, sets `dst[i]` to `f dst[i] v`. |
| [`Loop.Sink.valueOptional`](API.md#sinkvalueoptional-and-sinkpure) | `Loop () One r -> Sink g (Optional r)` | Writes nothing. Its result is the scalar's value, or `None`. |
| [`Loop.Sink.pure`](API.md#sinkvalueoptional-and-sinkpure) | `r -> Sink g r` | Writes nothing. Its result is the given value. |
| [`Loop.Sink.map`](API.md#sinkmap-and-sinkmap2) | `(a ->{Exception} b) -> Sink g a -> Sink g b` | Applies a function to a sink's result. |
| [`Loop.Sink.map2`](API.md#sinkmap-and-sinkmap2) | `(a -> b ->{Exception} c) -> Sink g a -> Sink g b -> Sink g c` | Combines two sinks, so that both are filled by one pass. |
| [`Loop.Sink.run`](API.md#sinkrun) | `Sink g r ->{g, Exception} r` | Runs a sink: does its writes and gives its result. |

The types are `Loop p d a`, the depths `Loop.Nest` and `Loop.One`, the marker `Loop.Var`, and `Loop.Sink g r`, which describes writes into arrays of region `g` and a result `r`.

## Larger examples

[`examples.u`](examples.u) has a few pipelines larger than the ones in [`API.md`](API.md),
each written with those operations and run as one loop, or as a loop nest:

  - `mean`, the mean of each segment: two reductions of one pass. Of an array, it runs at
    11 billion elements per second.
  - `slidingMean`, the mean of each window of `w` consecutive elements: a segment of `w` taps
    under each start. Of windows of 8, it runs at 2.8 billion elements per second, counting
    each tap as an element.
  - `csrTimes`, a sparse matrix in compressed sparse row form times a vector. With 8 nonzeros
    in each row, it runs at 340 million elements per second, counting nonzeros.
  - `minIndex`, the index of the first smallest value of each segment.

``` ucm :hide
scratch/main> load unison-runtime/src/Unison/Runtime/Loop/examples.u
```

More derived operations (`take`, `drop`, `unfold`, `convolve`, `positions`, a stencil) are
at the end of [reference.u](reference.u), with examples.

## Rules

### Orders

`reduce`, `scan` and `fold` combine elements in a fixed order that is not left to right. The
order is part of their meaning, so a sum of floats is the same bits whether it ran in the
interpreter, in C or in compiled vector code, on any machine. `fold`'s order is `scan`'s: it is
the last of the segment's scan. `foldLeft` and `scanLeft` go left to right.

**The order of `reduce`.** A vector is 8 consecutive elements; `f` on vectors applies `f`
lane by lane. `tree(1, i)` is the vector at index `i`, and
`tree(2k, i) = f(tree(k, i), tree(k, i + 8k))`.

1.  An accumulator vector `a` starts with `z` in every lane.
2.  While at least 128 elements remain: `a = f(a, tree(16, i))`, and `i` advances by 128.
3.  For `k` = 8, 4, 2, 1 in that order: if at least `8k` elements remain, `a = f(a, tree(k, i))`,
    and `i` advances by `8k`.
4.  `s = f(f(f(a0, a4), f(a2, a6)), f(f(a1, a5), f(a3, a7)))`.
5.  The remaining 0 to 7 elements are combined in order: `s = f(s, x[i])`.

Lane `j` holds only elements whose index is `j` mod 8, so this reorders elements as well as
regrouping them: it equals a left fold only for an `f` that is associative and commutative.
`z` enters once per lane.

**The order of `scan`** (inclusive). `f(l, r)` always has the earlier run on the left, so for
an associative `f` it equals the left scan.

1.  Within each block `p` of 8 elements, three steps, each on the values the previous step
    left: lanes 1, 3, 5, 7 become `f(p[j - 1], p[j])`; lanes 2, 3 become `f(p[1], p[j])` and
    lanes 6, 7 become `f(p[5], p[j])`; lanes 4 to 7 become `f(p[3], p[j])`.
2.  A running value `c` starts at `z`. The block's output lane `j` is `f(c, p[j])`; then `c`
    becomes output lane 7.
3.  A last block of fewer than 8 elements is the same tree as far as it goes: each lane is
    made of the lanes up to it only. So an element's output doesn't depend on how many
    elements follow it, and a `scan` of a loop that ends at a `takeThrough` is the scan of the
    slots it ran.

The reference implementation has both orders as functions over lists: [`reduceList`](reference.u#:~:text=reduceList%20%3A) and
[`scanList`](reference.u#:~:text=scanList%20%3A).

With an associative and commutative function and its identity, `reduce`'s order can't be
seen. With anything else it can:

``` unison
> noFail do Loop.run (Loop.reduce "" (Text.++) (Loop.map Nat.toText (Loop.range 0 20)))
> noFail do Loop.run (Loop.fold "" (Text.++) (Loop.map Nat.toText (Loop.range 0 20)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > noFail do Loop.run (Loop.reduce "" (Text.++) (Loop.map Nat.toText (Loop.range 0 20)))
          ⧩
          "084122106141951331171516171819"

    2 | > noFail do Loop.run (Loop.fold "" (Text.++) (Loop.map Nat.toText (Loop.range 0 20)))
          ⧩
          "012345678910111213141516171819"
```

### Failures

  - **A run raises only for a bug:** an index out of bounds, a builtin that fails inside a
    function, an endless loop read whole, overlapping `into`s. An empty result is `None`.
  - **A failure in a gap doesn't count.** A function is not applied at a gap, so a division
    by zero there raises nothing, in every runner.
  - **Which failure, when several slots fail,** is not specified: a run raises one of them.
    When one slot fails, every runner raises that failure.
  - **What was written before a failure** in the elementwise work stays written.

### Sharing

A loop is a value, and using it twice in one run computes it once: each combinator makes a
node, and a run walks the graph of nodes back from its results. Several sinks combined
into one `Loop.Sink.run` read their common inputs once. A loop used by two separate runs is
computed twice.

### What runs fast

A run takes the fast path when every function in the pipeline is one the runtime can turn
into straight-line code, and every value is made of numbers:

  - `Float`, `Int`, `Nat`, `Boolean` and `Char` values, and tuples, records and sum types
    (`Optional`, `Either`, your own) built from them. A tuple or a sum that a later function
    takes apart is never built: each field is carried on its own.
  - Functions made of arithmetic, comparisons, conversions, `if`, `match`, `let`, and calls
    to other such functions. Captured numbers are fine.

Anything else (`Text`, lists, a recursive function, an ability, a captured array) runs the
*generic path*: the same pipeline, one slot at a time through the functions' closures. It
gives the same results and still makes no intermediate arrays, but a `map` and a sum run
at 2.0 million elements per second there, in place of billions. It applies to a whole run, not to
one node.

Set `UNISON_LOOP_TRACE=1` to print each run that took the generic path and why.

## Implementation

A run goes through these stages. Each links to the module that documents it.

1.  **The graph.** Each `Loop` builtin allocates a node holding its operation and
    arguments ([`Graph.hs`](Graph.hs)). The builtins are declared in
    [`Builtin.hs`](../../../../../parser-typechecker/src/Unison/Builtin.hs) and
    [`Builtin/Numeric.hs`](../Builtin/Numeric.hs).
2.  **Inlining.** Each `Loop.flatMap` is replaced by its function's loop, built once and put
    under the loop it is a flatMap of, so the graph that is lowered has no functions of loops
    in it ([`IR/Inline.hs`](IR/Inline.hs)). The generic path keeps the flatMaps.
3.  **The survey.** A run walks the graph back from the results and splits it into
    a *shape* (the operations, how they are joined, each function's code, the kinds of the
    arrays) and *values* (numbers, offsets, the arrays themselves) ([`IR/Survey.hs`](IR/Survey.hs)).
    A compiled program is kept for each shape, so later runs of the same pipeline only bind
    values ([`IR/Walk.hs`](IR/Walk.hs)).
4.  **Lowering.** The graph becomes a program of the loop IR, a typed loop nest
    ([`IR/Producer.hs`](IR/Producer.hs); the IR itself is [`IR.hs`](IR.hs)). It is written
    as the reference implementation is: each level of a loop is a *producer* of slots, which
    gives them a run of consecutive slots at a time, and each operation is a function from
    producers to a producer. Each function becomes straight-line steps
    ([`PrimitiveArray/Lambda.hs`](../PrimitiveArray/Lambda.hs)). Lowering is the one place
    that can refuse a graph; a refused graph runs the generic path.
5.  **Rewrites.** Functions from a program to a faster program with the same meaning:
    reads whose index is affine in the slot's number (consecutive, strided, reversed)
    become runs with one bounds check, values that don't vary move out of
    loops, stores go straight to their destination ([`IR/Rewrite.hs`](IR/Rewrite.hs),
    [`IR/Pieces.hs`](IR/Pieces.hs), [`IR/Notes.hs`](IR/Notes.hs)).
6.  **Running.** An interpreter in C runs the program a batch of slots at a time
    ([`IR/C.hs`](IR/C.hs), [`plan.c`](../../../../cbits/numeric/plan.c)). With the JIT on,
    the straight-line parts of each block and its totals are compiled through LLVM to vector
    code, eight slots at a time, and the interpreter calls them
    ([`IR/Kernel.hs`](IR/Kernel.hs)). A block that runs a slot at a time (a step of loops
    of rows joined end to end) is compiled whole: one function takes a segment's steps in
    order, with each step's inner loop a call of that loop's compiled code.
7.  **Checks.** A program checks what it assumed (a bound, a length). A failed check
    abandons the program before anything it wrote is seen, and the generic path computes the
    run and raises what should be raised.

Two more runners define what the others must give: the generic path
([`Loop.hs`](../Loop.hs)), which follows the reference implementation node by node, and
the IR's evaluator ([`IR/Eval.hs`](IR/Eval.hs)), which defines what a program means.

### Where the code is

| File | What it is |
| --- | --- |
| [`reference.u`](reference.u) | The reference implementation: what each operation means, in plain Unison |
| [`examples.u`](examples.u) | The larger examples, loaded by this file's transcript |
| [`reference-base.u`](reference-base.u) | The names of the base library that `reference.u` uses, for a codebase with only builtins |
| [`../Loop.hs`](../Loop.hs) | The generic path, and the driver of a run |
| [`Graph.hs`](Graph.hs) | The graph a `Loop` or `Loop.Sink` value is |
| [`IR.hs`](IR.hs) | The loop IR: blocks, statements, expressions, types, with a worked example |
| [`IR/Inline.hs`](IR/Inline.hs) | A graph with its flatMaps inlined |
| [`IR/Survey.hs`](IR/Survey.hs) | A graph as its shape and its values |
| [`IR/Producer.hs`](IR/Producer.hs) | Lowering: from a graph to the IR, each level of a loop a producer of slots |
| [`IR/Rewrite.hs`](IR/Rewrite.hs) | Rewrites that make a program fast |
| [`IR/Pieces.hs`](IR/Pieces.hs) | Which statements compiled code takes together |
| [`IR/Notes.hs`](IR/Notes.hs) | What the interpreter can skip, noted in the program |
| [`IR/Eval.hs`](IR/Eval.hs) | The evaluator: what a program means |
| [`IR/C.hs`](IR/C.hs) | The C backend: a program encoded for the interpreter |
| [`IR/Kernel.hs`](IR/Kernel.hs) | The LLVM backend: kernels, stages, and stepping blocks |
| [`IR/Values.hs`](IR/Values.hs) | Values as words and back; boxed arrays laid out as columns for `readBoxed`, kept with the array; the refusal that sends a graph to the generic path |
| [`IR/Walk.hs`](IR/Walk.hs) | A run by the IR: survey, find or build the program, run it |
| [`../../../../cbits/numeric/plan.c`](../../../../cbits/numeric/plan.c) | The interpreter of IR programs and of functions' plans, in C |
| [`../Builtin/Numeric.hs`](../Builtin/Numeric.hs) | The builtins' intermediate code, including `Loop.runOptional` |
| [`../PrimitiveArray/Kernels.hs`](../PrimitiveArray/Kernels.hs) | The C kernels' imports, and recognizing a builtin (alone, or applied to a number) from a function's closure |
| [`../PrimitiveArray/Lambda.hs`](../PrimitiveArray/Lambda.hs) | The planner: a function's code as straight-line steps |
| [`../PrimitiveArray/Fused.hs`](../PrimitiveArray/Fused.hs) | Where compiled code is asked of the JIT and kept by shape |

### Switches

| Variable | Effect |
| --- | --- |
| `UNISON_JIT=off`, `on`, `eager` | whether, and when, compiled code is used |
| `UNISON_LOOP_IR=off` | every run takes the generic path |
| `UNISON_LOOP_IR=check` | each program is also run by the evaluator, and a difference fails |
| `UNISON_LOOP_IR=eval` | programs are run by the evaluator alone |
| `UNISON_LOOP_IR_REWRITE=off` | programs run as lowered, with no rewrites |
| `UNISON_OPTIMIZATIONS=-kernels` | no kernels and no compiled loops anywhere |
| `UNISON_LOOP_TRACE=1` | print each run that took the generic path, and why |
| `UNISON_LOOP_IR_TRACE=1` | print each program as it is lowered |
| `UNISON_PLAN_TRACE=1` | print the code at which the planner stopped on a function |
| `UNISON_LOOP_REFUSED=ignore` | a compiled loop that LLVM refuses is skipped (slower) instead of failing the run |

### Tests and benchmarks

  - **This file** and [`API.md`](API.md) run every example in them.
  - [`numeric-loops.md`](../../../../../unison-src/transcripts/idempotent/numeric-loops.md)
    checks each compiled form against a model, and builds random pipelines twice, by the
    runtime and by the reference implementation, comparing every node's slots.
  - [`numeric-arrays.md`](../../../../../unison-src/transcripts/idempotent/numeric-arrays.md)
    defines the array operations (`map`, `filter`, `convolve`, ...) as loops and checks them
    against models over lists.
  - `scripts/proofs/transcripts.sh` runs all of them with the JIT off, on and `eager`, with
    kernels off, and under `UNISON_LOOP_IR=check`. The output must be the same each way.
  - [`tests/Unison/Test/Runtime/`](../../../../tests/Unison/Test/Runtime/) has unit tests
    of the planner and the C kernels.

Benchmark runs are in [benchmarks](benchmarks/README.md). Ideas and known slow spots are in
[scratch.md](scratch.md). How to check a change, find what went wrong, and add an operation is
in [development.md](development.md).
