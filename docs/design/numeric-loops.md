# Loops: fusing pipelines over numeric arrays

A small set of combinators for describing a whole computation over arrays (maps, filters,
gathers, nested segments, reductions, several outputs) that the runtime compiles to a single
loop, or nested loops where there are nested segments, with no intermediate arrays. A few
graphs need more than one loop; [Compiling](#compiling) lists them. It builds on
[numeric arrays](numeric.md): the same types, the same recognized lambdas, the same rule
that every result is the same bits on every target.

Status: design. Nothing here is implemented.

## Why

On arrays that fit in cache, a compiled `map` already runs at the speed of loading and
storing its elements (0.12 ns per element on an Apple M6). What is left is memory traffic
between operations. `reduce` over `filter p (map f xs)` makes three passes and writes two
intermediate arrays; one loop would read `xs` once and write nothing.

Today a lambda's operations are fused inside one `map`, `zipWith`, `filter` or `convolve`.
A `Loop` lets the fusion span a pipeline, in the manner of Strymonas (Kiselyov et al.,
*Stream Fusion, to Completeness*): the combinators only build a description, and running it
is the point where the runtime sees the whole graph, compiles it once per shape and calls
the compiled loop.

## The model

### Spaces and paths

A *space* is an ordered set of positions, each named by a *path*: a list of indices.

- **A root space** has `n` positions, with paths `[0]`, `[1]`, ..., `[n - 1]`. `range n`
  makes one.
- **A child space** is made from a parent space and, for each parent path, a length or a
  hole. A parent path `p` with length `L` gets the `L` child paths `p :+ 0`, ...,
  `p :+ (L - 1)`, its *segment*; a hole gets none. `expand` makes one.

A path in a space nested `d` deep has `d + 1` indices: the root index, then the index within
each segment. Paths are ordered parent first, so a space is a flat sequence of paths, and
spaces form a tree. Over a root of 3 with lengths `1`, `4`, `2`:

```
[0, 0] | [1, 0] [1, 1] [1, 2] [1, 3] | [2, 0] [2, 1]
```

### Slots and loops

A loop puts a *slot* at each path of its space. A slot is occupied by a value, or it is a
*hole*. `filter` makes holes rather than removing slots, so a value never changes path.

A `Loop g a` denotes a space and a function from its paths to slots:

```unison
type Space = Root Nat | Child Space [Optional Nat]
type Loop g a = Loop ('{g, Exception} (Space, [Nat] ->{Exception} Optional a))
```

- **A child holds its parent,** and one entry per parent position, in order: the length of
  the segment under it, or `None` for a parent hole. A parent's paths are ordered, so its
  positions need no other name. The child's paths follow (`Space.paths` in the
  [reference](#meaning)).
- **The space depends on the arrays:** which paths an `expand` makes depends on the lengths
  it reads. So a loop is a computation that reads the arrays once, as they are when the
  `run` starts, and gives a space and a pure function. The function can still fail (an index
  out of range).

Most operations are composition with that function:

- `map f` applies `f` after it; `filter p` gives a hole where `p` fails.
- `zipWith f` takes two loops over the same space and applies `f` to their slots at the
  same path.
- `read a` looks up `a` at the index in the slot.
- `range` and `expand` make a space, with the function giving each path's last index.
- `broadcast` gives a child path its parent loop's slot at the parent path: the path
  without its last index.

Only `reduceGroups` and `scan` look at more than one path: `reduceGroups` combines a parent
path's segment into one slot of the parent space, and `scan` combines a segment up to each
path.

### Running

Running a loop walks its space's paths in order and calls its function at each: a nested
loop, one level for each level of the space. Nothing is materialized before that. A loop
built from twenty operations is one function, and running it is one walk, which is the
fusion. The compiler's work is inlining the function into the walk and running it on eight
consecutive paths at once. Sinks consume the slots as the walk produces them: a reduction,
a write, a new array.

### Equal spaces

Two roots of the same length are the same space, so two `range n` loops zip. Two children
are the same space when their parents are and their lengths are equal, so two `expand`s of
equal lengths line up. Combining loops from different spaces raises when they run. The
implementation checks node identity first, comparing lengths only where identities differ.

Because a child keeps a parent hole apart from an empty segment, `reduceGroups` gives a hole
for a parent hole and `z` for an empty segment.

## The basis

```unison
builtin type Loop g a       -- a slot at each path of a space: an `a`, or a hole
builtin type Sink g r       -- a result of running loops

-- Spaces: these make only indices
Loop.range  : Nat -> Loop g Nat
              -- a root space of n paths; slot [i] holds i
Loop.expand : Loop g Nat -> Loop g Nat
              -- a child space: a segment of L paths under each slot holding L, none
              -- under a hole; each slot holds its index in its segment

-- Reading arrays
Loop.read : MPA g a -> Loop g Nat -> Loop g a
            -- a slot holding i becomes src[i] (a gather)

-- Within a space
Loop.map     : (a -> b) -> Loop g a -> Loop g b
Loop.zipWith : (a -> b -> c) -> Loop g a -> Loop g b -> Loop g c
               -- two loops over the same space
Loop.filter  : (a -> Boolean) -> Loop g a -> Loop g a
               -- makes holes
Loop.scan    : a -> (a -> a -> a) -> Loop g a -> Loop g a
               -- inclusive, within each segment (a root is one segment)

-- Between a parent space and a child
Loop.broadcast    : Loop g a -> Loop g b -> Loop g a
                    -- the first loop's slots (parent space) spread over the second's
                    -- space (a child of it): each child slot gets its parent's
Loop.reduceGroups : a -> (a -> a -> a) -> Loop g a -> Loop g a
                    -- child space to parent space: each segment combined into one slot

-- Sinks
Sink.reduce       : a -> (a -> a -> a) -> Loop g a -> Sink g a
Sink.write        : MPA g a -> Nat -> Loop g a -> Sink g Nat
                    -- the slot at rank i goes to dst[dOff + i]; returns the number of slots
Sink.collect      : (Nat ->{g} MPA g a) -> Loop g a -> Sink g (MPA g a)
                    -- a new array of the occupied slots, in order; the argument is one of
                    -- the four constructors, e.g. MPA.Floats.new
Sink.collectBoxed : Loop g a -> Sink g (ImmutableArray a)
Sink.pure         : r -> Sink g r
Sink.map2         : (a -> b -> c) -> Sink g a -> Sink g b -> Sink g c
Sink.run          : Sink g r ->{g, Exception} r
```

Sixteen operations. The loop side has three that look at more than one path (`expand`,
`reduceGroups`, `scan`) and one that connects spaces (`broadcast`); the sink side is an
applicative of results.

- **What each loop operation means** is defined in [Meaning](#meaning), holes and orders
  included. In short, a hole stays a hole through `map`, `filter` and `read`; `zipWith` and
  `broadcast` give a hole where either side has one; `expand` puts no segment under a hole;
  `scan` passes its accumulator past a hole; `reduceGroups` gives `z` for an empty segment
  and a hole for a parent hole.
- **Orders:** `reduceGroups` and `scan` combine each segment's slots in path order, with `z`
  in the holes, in [`reduce`'s](numeric.md#the-order-of-reduce) and
  [`scan`'s](numeric.md#the-order-of-scan) orders. As for those, `z` should be an identity
  for `f`. The order is by path, so it is the same however the loop is scheduled.
- **Sinks** walk the paths in order. `Sink.reduce` combines every slot in `reduce`'s order,
  with `z` in the holes. `Sink.write` leaves the destination untouched at a hole;
  `Sink.collect` skips holes.
- **Lambdas are pure,** as in `numeric.md`, so nodes can be reordered and vectorized.
  Reading an array is effectful (`MPA.read` is `{g, Exception}`), which is why reading is a
  node, `read`, rather than something a lambda does, and why `range` and `expand` produce
  only indices.
- **Two orders for a filtered reduction,** and the user picks: `Sink.reduce` of a filtered
  loop combines over its original paths with `z` in the holes, which vectorizes with one
  select per vector; `Sink.reduce` of its compacted loop (below) combines over the occupied
  slots alone, which needs them gathered into a buffer first.
- **`zipWith` takes one space;** `broadcast` is the only way slots cross from a parent to a
  child, so replication is always visible in the code and zipping the wrong loop is an
  error rather than a silent broadcast. `broadcast` is `zipWith (x _ -> x)` across a parent
  and its child, made explicit. (A userland library could check spaces statically, the
  same way the `Scope` ability does.)
- **Element types:** `Loop g a` takes any `a`; what is compiled depends on it (see
  [What runs fast](#what-runs-fast)). `Sink.write` and `Sink.collect` need an `MPA`, so they
  take only the four primitives: `collect` takes the constructor because nothing else in the
  type could say so. Other types go to `collectBoxed`.

### `expand` and `reduceGroups`

`expand` gives each child slot its index in its segment:

```
lengths:          1    4          2
expand lengths:   0  | 0 1 2 3  | 0 1        -- 7 slots in a child space
segment:          0    1 1 1 1    2 2
```

The values alone (`[0, 0, 1, 2, 3, 0, 1]`) do not show the segments; the space does, and
`broadcast` and `reduceGroups` use it. `reduceGroups 0 (Nat.+) (expand lengths)` is
`[0, 6, 1]`, back in the parent space.

The usual pattern is a parent that describes a run of a flat array (where it starts and how
long it is), `expand` that walks the run, and `reduceGroups` that summarizes it:

```unison
-- Sparse matrix times vector, the matrix in compressed sparse row form: row r's nonzeros
-- are vals[rowPtr[r]], ..., vals[rowPtr[r + 1] - 1], in columns cols[...].
Loop.csrTimes :
  mutable.Array g Nat -> mutable.Array g Float -> mutable.Array g Nat -> mutable.Array g Float -> Nat -> Loop g Float
Loop.csrTimes rowPtr vals cols x nrows =
  r = Loop.range nrows
  starts = Loop.read rowPtr r
  lengths = Loop.zipWith (Nat.-) (Loop.read rowPtr (Loop.map Nat.increment r)) starts
  js = Loop.expand lengths                                  -- the inner loop
  k = Loop.zipWith (Nat.+) (Loop.broadcast starts js) js
  prods = Loop.zipWith (Float.*) (Loop.read vals k) (Loop.read x (Loop.read cols k))
  Loop.reduceGroups -0.0 (Float.+) prods                    -- back to rows

Sink.run (Sink.write out 0 (Loop.csrTimes rowPtr vals cols x nrows))
```

which compiles to the loop one would write by hand, with nothing materialized:

```c
for (r = 0; r < nrows; r++) {
  start = rowPtr[r]; len = rowPtr[r + 1] - start;
  acc = -0.0;
  for (j = 0; j < len; j++) { k = start + j; acc += vals[k] * x[cols[k]]; }  // tree order
  out[r] = acc;
}
```

Nesting goes deeper by `expand` of a child loop (a grandchild space) and `reduceGroups`
twice.

## Meaning

Each operation, as Unison code on the [model](#slots-and-loops)'s types. This is a reference
implementation: [numeric-loops.u](numeric-loops.u) typechecks against `@unison/base`, with the
orders of `reduce` and `scan` (`reduceList`, `scanList`) and examples whose results are noted
in the file, among them the [CSR example](#expand-and-reducegroups). Base's `mutable.Array`
stands in for `MutablePrimitiveArray`.

```unison
Loop.run : Loop g a ->{g, Exception} (Space, [Nat] ->{Exception} Optional a)
Loop.run = cases Loop l -> l()

-- Every path of a space, in order.
Space.paths : Space -> [[Nat]]
Space.paths = cases
  Root n -> List.map (i -> [i]) (List.range 0 n)
  Child parent lengths ->
    List.zipWith (p l -> segment p (Optional.getOrElse 0 l)) (Space.paths parent) lengths
      |> List.join

-- The child paths under parent path p, whose segment has length k.
segment : [Nat] -> Nat -> [[Nat]]
segment p k = List.map (j -> p :+ j) (List.range 0 k)

-- A path's place in its space's order.
Space.rank : Space -> [Nat] -> Nat
Space.rank s p = match s with
  Root _ -> Path.last p
  Child parent lengths ->
    before = List.take (Space.rank parent (Path.parent p)) lengths
    List.foldLeft (n l -> n Nat.+ Optional.getOrElse 0 l) 0 before Nat.+ Path.last p

-- The length (or hole) under parent path p.
lengthUnder : Space -> [Optional Nat] -> [Nat] -> Optional Nat
lengthUnder parent lengths p = Optional.flatten (List.at (Space.rank parent p) lengths)

Path.last : [Nat] -> Nat
Path.last p = Optional.getOrBug "empty path" (List.last p)

Path.parent : [Nat] -> [Nat]
Path.parent = List.dropLast

loopFailure : Text -> Space ->{Exception} x
loopFailure msg s = Exception.raise (Generic.failure msg s)
```

```unison
Loop.range : Nat -> Loop g Nat
Loop.range n = Loop do (Root n, p -> Some (Path.last p))

Loop.expand : Loop g Nat -> Loop g Nat
Loop.expand l =
  Loop do
    (s, f) = Loop.run l
    lengths = List.map f (Space.paths s)
    (Child s lengths, p -> Some (Path.last p))

Loop.read : mutable.Array g a -> Loop g Nat -> Loop g a
Loop.read src l =
  Loop do
    (s, f) = Loop.run l
    xs = mutable.Array.freeze src
    (s, p -> Optional.map (data.Array.read xs) (f p))

Loop.map : (a -> b) -> Loop g a -> Loop g b
Loop.map g l =
  Loop do
    (s, f) = Loop.run l
    (s, p -> Optional.map g (f p))

Loop.filter : (a -> Boolean) -> Loop g a -> Loop g a
Loop.filter keep l =
  Loop do
    (s, f) = Loop.run l
    (s, p -> Optional.filter keep (f p))

Loop.zipWith : (a -> b -> c) -> Loop g a -> Loop g b -> Loop g c
Loop.zipWith g l m =
  Loop do
    (s, f) = Loop.run l
    (t, h) = Loop.run m
    if Universal.eq s t then (s, p -> Optional.map2 g (f p) (h p))
    else loopFailure "zipWith: different spaces" t

Loop.broadcast : Loop g a -> Loop g b -> Loop g a
Loop.broadcast l m =
  Loop do
    (s, f) = Loop.run l
    (c, h) = Loop.run m
    match c with
      Child parent _ | Universal.eq parent s ->
        (c, p -> Optional.map2 (x _ -> x) (f (Path.parent p)) (h p))
      _ -> loopFailure "broadcast: not a child of the first loop's space" c

Loop.reduceGroups : a -> (a -> a -> a) -> Loop g a -> Loop g a
Loop.reduceGroups z g l =
  Loop do
    (c, f) = Loop.run l
    match c with
      Child s lengths ->
        group p =
          match lengthUnder s lengths p with
            None   -> None
            Some k -> Some (reduceList z g (List.map (q -> Optional.getOrElse z (f q)) (segment p k)))
        (s, group)
      Root _ -> loopFailure "reduceGroups: not a child space" c

Loop.scan : a -> (a -> a -> a) -> Loop g a -> Loop g a
Loop.scan z g l =
  Loop do
    (s, f) = Loop.run l
    siblings p = match s with
      Root n -> List.map (i -> [i]) (List.range 0 n)
      Child parent lengths ->
        q = Path.parent p
        segment q (Optional.getOrElse 0 (lengthUnder parent lengths q))
    slot p = match f p with
      None   -> None
      Some _ -> List.at (Path.last p) (scanList z g (List.map (q -> Optional.getOrElse z (f q)) (siblings p)))
    (s, slot)
```

- **A sink walks the paths in order** and calls the function at each. `Sink.reduce z g l`
  is `reduceList z g (List.map (p -> Optional.getOrElse z (f p)) (Space.paths s))`, where
  `(s, f) = Loop.run l`.
- **Sharing does not show:** a loop used twice is run twice against the same arrays, so it
  gives the same slots.
- **Which exception** is the one gap: the reference raises whichever failure its calls meet
  first, where the compiled loop meets failures slot by slot. See
  [Open questions](#open-questions).

## Derived operations

Most combinators one would want are a line or two over the basis, and need nothing of
their own from the compiler. These are in the [reference](numeric-loops.u), with examples:

```unison
Loop.fromArray : mutable.Array g a -> Nat -> Nat -> Loop g a
Loop.fromArray a off n = Loop.read a (Loop.map (i -> off Nat.+ i) (Loop.range n))

-- The occupied slots, renumbered from 0: one child slot under each, none under a hole.
Loop.compact : Loop g a -> Loop g a
Loop.compact l = Loop.broadcast l (Loop.expand (Loop.map (_ -> 1) l))

-- Each slot k times.
Loop.replicate : Nat -> Loop g a -> Loop g a
Loop.replicate k l = Loop.broadcast l (Loop.expand (Loop.map (_ -> k) l))

-- A segment of len x slots under each x, holding elem x j.
Loop.expandWith : (a -> Nat) -> (a -> Nat -> b) -> Loop g a -> Loop g b
Loop.expandWith len elem l =
  js = Loop.expand (Loop.map len l)
  Loop.zipWith elem (Loop.broadcast l js) js

-- The pair is taken apart by the next node, so a compiled loop never builds it.
Loop.zipWith3 : (a -> b -> c -> d) -> Loop g a -> Loop g b -> Loop g c -> Loop g d
Loop.zipWith3 f a b c = Loop.zipWith (cases (x, y), z -> f x y z) (Loop.zipWith Tuple.pair a b) c

-- A three-point stencil over a[0], ..., a[n + 1].
Loop.stencil : mutable.Array g Float -> Nat -> Loop g Float
Loop.stencil a n =
  i = Loop.range n
  at d = Loop.read a (Loop.map (j -> j Nat.+ d) i)
  Loop.zipWith3 (l c r -> l Float.+ 2.0 Float.* c Float.+ r) (at 0) (at 1) (at 2)

-- a[idx[off]], ..., a[idx[off + n - 1]]
Loop.gather : mutable.Array g a -> mutable.Array g Nat -> Nat -> Nat -> Loop g a
Loop.gather a idx off n = Loop.read a (Loop.fromArray idx off n)
```

With sinks, which the reference does not model:

```unison
-- filter into an array
Sink.write dst 0 (Loop.compact (Loop.filter p (Loop.fromArray src 0 n)))

-- several results in one pass
mean l = Sink.map2 (Float./) (Sink.reduce -0.0 (Float.+) l)
                             (Sink.reduce -0.0 (Float.+) (Loop.map (_ -> 1.0) l))
```

- **take and drop** by position are a `filter` on the index; on the occupied slots, the
  same after `compact`.
- **takeWhile, mapAccum, running state** are a `scan`, then a `map` or `filter`.
- **Segmented scans** are a `scan` in a child space, which restarts at each segment.
- **The existing operations** (`MPA.map`, `zipWith`, `zipWith3`, `filter`, `convolve`,
  `reduce`, `scan`) are each a small loop over this basis, so they could share its compiler.
  Whether to remove them is a separate decision.

## Sharing

A loop is a value, and sharing is a `let`:

```unison
y   = Loop.map (x -> x Float.* 2.0) xs                      -- used three times
pos = Loop.filter (v -> v Float.> 0.0) y
d   = Loop.zipWith (Float.-) y (Loop.map Float.sqrt pos)
Sink.run (Sink.map2 Tuple.pair (Sink.reduce -0.0 (Float.+) d) (Sink.collect MPA.Floats.new pos))
```

- **Every combinator allocates a node with an identity.** `Sink.run` walks the graph back
  from its sinks, merges nodes it reaches more than once, and orders them topologically.
  Each node is computed once per path.
- **Fan-out** is a node used more than once, including by several sinks in one `run`: the
  input is read once for all of them.
- **Fan-in** is `zipWith` (within a space) or `broadcast` (parent to child). Rejoining after a
  filter costs an `and` of the masks.
- **Diamonds** are both together, at any depth of nesting.
- **Within a lambda,** a `let` already shares: each let is one step of its plan.
- **A loop used by two `run`s is computed twice.** A loop describes work; only a sink holds
  a result.

## Reads and writes

- **Every read sees the heap as it was when `run` started,** and every write happens after.
  A read of the element being written (an in-place map) needs nothing. Any other read of a
  destination, such as a stencil written in place, reads the old values: the runtime copies
  such an input first, unless it can see that every read of an element comes before its
  write.
- **Two `write`s in one `run` whose destinations overlap raise,** before anything is
  written. The loop interleaves them, so no order of the two sinks would describe the
  result. This is `numeric.md`'s rule that a partial overlap raises.
- **`Sink` is an applicative, not a monad.** `map2` runs both sides against the same heap,
  and no sink's result feeds a loop of the same `run`. That is what makes one pass possible,
  and why `x - mean` is two `run`s.

## Lengths and bounds

`numeric.md` checks bounds before anything is written. How much of that a loop keeps
depends on what is known before it runs:

- **A root space's length is known when the loop is built,** and so is that of any space a
  `reduceGroups` returns to.
- **A child space's length is the sum of its lengths,** known only by running the part of
  the graph that computes them, which may be most of it (the lengths of a `compact` are the
  survivors of its `filter`). So nothing runs it twice:
  - **`Sink.collect`** owns its destination, so there is nothing to check. Where a bound is
    known (a compaction, or any `expand` whose lengths are 0 or 1, is at most its parent's
    length) it allocates once; otherwise it grows by doubling.
  - **`Sink.write` from a known-length space** checks the destination before the loop.
    **From a child space** it writes until the destination is full, then raises, leaving
    what it wrote, as a loop of `MPA.write` would.
- **Reads:** an index that is affine in a `range` (`off + i`, `i + d`) is checked once,
  before the loop, from the range's length. Any other index, a gather's, is checked per
  vector, and an out-of-range one raises where it occurs.
- **Failures in the elementwise work** (a `Nat` divided by zero) raise with what was already
  written left written, as in [compiled lambdas](numeric.md#compiling-lambdas) today.

## Compiling

`Sink.run` turns the graph into a *shape*: the nodes, their spaces, their edges, and each
lambda's plan (as for compiled lambdas today), with the literals and captured values taken
out as arguments. Shapes are cached, so a loop is compiled once and shared by every graph of
the same shape; under the JIT it is LLVM IR, compiled for the host CPU, as the fused loops
are now.

- **Vectors of eight with a lane mask.** A `filter` clears lanes. Nodes after it compute all
  eight lanes, which is safe because they are pure.
- **Checked operations count only live lanes:** a failure check reduces `fail & mask`, so a
  division by zero in a hole does not raise. A real failure stops at the start of its vector
  and reruns that vector one lane at a time, for the exact error and the exact writes.
- **Sinks use the mask.** `reduce` selects `z` into dead lanes. `write` is a masked store.
  `collect` is a compress-store: `vpcompressq` on AVX-512; on NEON a table lookup, or
  advancing the output by a population count.
- **A node that only moves values within a space** (`map` after `compact`) is computed
  before the compaction, on masked lanes, since `map f . compact = compact . map f`; the
  compaction becomes the compress-store at the sink.
- **Several reductions** keep one accumulator vector each. A tuple or record of primitives
  that a later node takes apart is never built: each field is its own vector.
- **Nested loops** have two vector strategies, chosen per vector of eight parent slots at run
  time, by the sum of their lengths:
  - **Long segments:** parent by parent, the inner loop over vectors of the segment. A
    segment's reduction stays in a register; output offsets are a running sum of lengths.
  - **Short segments** (0 to 3, as in filter-like or tokenizing uses): across eight parents
    at once. Inner step `k` is live in the lanes whose length exceeds `k`, and output
    positions are a prefix sum of the lengths, for a compress-store. With lengths of 0 or 1
    this is the compress-store of `collect`.

  Both give the same bits, since every order is by slot.
- **Where one loop is not enough:** a `Sink.reduce` or `reduceGroups` of a compacted loop
  (the survivors' own tree) is computed through a buffer of survivors, in chunks. A
  reduction that feeds elementwise work (`x - mean`) is two `run`s, since it is a real
  dependency.
- **Per-call cost.** Walking a graph and finding its shape on every `run` is the 0.6 µs
  per call that compiled lambdas already pay, larger. The shape is cached by the identity of
  the closures' code, so a `run` in a loop only binds arguments.

## What runs fast

- **Primitives** (`Float`, `Int`, `Nat`, `Boolean`) through recognized lambdas run in the
  vector loop.
- **Tuples and records of primitives** run there too, split into their fields, as above.
- **`Optional`** results followed by a filter on them could compile as holes. An
  optimization; the basis does not need it.
- **Everything else** (`Text`, lists, closures, other sum types), and any lambda that is not
  recognized, runs the graph one slot at a time through the closures: slow, but still with
  no intermediate arrays, and the reference for the compiled loop's results. At first the
  fallback is for a whole graph; per node, with vector nodes around a boxed one, it would
  cost a box per element at each boundary.

## Not covered

- **`flatMap` with an arbitrary inner loop,** such as one that zips two sources of different
  lengths. One whose inner loop is a `range` of a computed length, with maps and filters on
  it, is `expand` (above); an inner loop with its own `expand` is a deeper tree.
- **Unbounded producers** (`unfold` until `None`) are not data parallel. One could be a
  scalar source feeding the same graph, later.
- **Recursion and data-dependent control** beyond filters and segments.

## Open questions

- **Which exception, when several slots fail.** The compiled loop raises at the first
  failing slot in path order (topological order within a slot), with a `Sink.write`
  from a child space partly done. That could be the definition, which the
  [meaning](#meaning) would then have to model, or it could be left unspecified.
- **Names.** `Sink` may collide with an existing type, as `Stream` did.
- **A dedicated scalar source** for the unfold case, and whether a per-node fallback is
  worth its boundaries.
