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
storing its elements (0.12 ns per element on an M1). What is left is memory traffic between
operations. `reduce` over `filter p (map f xs)` makes three passes and writes two
intermediate arrays; one loop would read `xs` once and write nothing.

Today a lambda's operations are fused inside one `map`, `zipWith`, `filter` or `convolve`.
A `Loop` lets the fusion span a pipeline, in the manner of Strymonas (Kiselyov et al.,
*Stream Fusion, to Completeness*): the combinators only build a description, and running it
is the point where the runtime sees the whole graph, compiles it once per shape and calls
the compiled loop.

## The model

- **A `Loop g a` is a row of slots.** Each slot holds an `a` or a *hole*. `filter` makes
  holes rather than removing slots, so it never moves a value to another position.
- **Every loop belongs to an index space:** the positions its slots are numbered by, which
  is to say the loop it runs in. Everything derived by `map`, `zipWith`, `filter`, `read` or
  `scan` stays in its input's space, so loops in one space line up position by position, and
  combining them is free.
- **Two operations make a space.** `range n` makes a *root* space of `n` positions. `expand`
  makes a *child* of its input's space: each parent position holding a length `L` owns a
  *segment* of `L` child positions. A child space is an inner loop inside its parent's.
- **One operation leaves a child space.** `reduceGroups` combines each segment into one
  value at its parent position.
- **Spaces form a tree,** and the compiled code follows it: one loop per tree, with a
  nested loop for each child space, and each node computed in the loop of its space.
- **A child space remembers which parent slots were holes,** so that `reduceGroups` can give
  a hole for a hole and `z` for an empty segment.
- **Spaces are equal when their structure is.** Two roots of the same length are the same
  space, so two `range n` loops zip. Two children are the same space when they have the same
  parent and the same lengths, so two `expand`s of equal lengths line up. Anything else is a
  different space, and combining loops from different spaces raises. The check is made when
  the loop runs: by node identity first, comparing lengths only where the identities differ.

## The basis

```unison
builtin type Loop g a       -- slots over an index space; each holds an `a` or a hole
builtin type Sink g r       -- a result of running loops

-- Index spaces: these make only indices
Loop.range  : Nat -> Loop g Nat
              -- a root space: 0, 1, ..., n - 1
Loop.expand : Loop g Nat -> Loop g Nat
              -- a child space: a parent slot holding L becomes L slots holding
              -- 0, ..., L - 1; a hole becomes none

-- Reading arrays
Loop.read : MPA g a -> Loop g Nat -> Loop g a
            -- a slot holding i becomes src[i], in the index loop's space (a gather)

-- Elementwise: nothing moves
Loop.map     : (a -> b) -> Loop g a -> Loop g b
Loop.zipWith : (a -> b -> c) -> Loop g a -> Loop g b -> Loop g c
               -- one space; a hole if either side is a hole
Loop.filter  : (a -> Boolean) -> Loop g a -> Loop g a
               -- makes holes

-- Between a parent space and its child
Loop.broadcast    : Loop g a -> Loop g b -> Loop g a
                    -- the first loop's values (parent space), spread over the second's
                    -- space (a child of it): each child slot gets its segment's value;
                    -- a hole where either is a hole
Loop.reduceGroups : a -> (a -> a -> a) -> Loop g a -> Loop g a
                    -- child space to parent space: one slot per segment

-- Within segments (a root space is one segment)
Loop.scan : a -> (a -> a -> a) -> Loop g a -> Loop g a
            -- inclusive, per segment

-- Sinks
Sink.reduce       : a -> (a -> a -> a) -> Loop g a -> Sink g a
Sink.write        : MPA g a -> Nat -> Loop g a -> Sink g Nat
                    -- dst[dOff + i] = slot i; returns the number of slots
Sink.collect      : (Nat ->{g} MPA g a) -> Loop g a -> Sink g (MPA g a)
                    -- a new array of the non-hole values, in order; the argument is one
                    -- of the four constructors, e.g. MPA.Floats.new
Sink.collectBoxed : Loop g a -> Sink g (ImmutableArray a)
Sink.pure         : r -> Sink g r
Sink.map2         : (a -> b -> c) -> Sink g a -> Sink g b -> Sink g c
Sink.run          : Sink g r ->{g, Exception} r
```

Sixteen operations. The loop side has three that are not elementwise (`expand`,
`reduceGroups`, `scan`) and one that connects spaces (`broadcast`); the sink side is an
applicative of results.

- **Lambdas are pure,** as in `numeric.md`, so nodes can be reordered and vectorized.
  Reading an array is effectful (`MPA.read` is `{g, Exception}`), which is why reading is a
  node, `read`, rather than something a lambda does, and why `range` and `expand` produce
  only indices.
- **Holes:**
  - `map`, `filter` and `read` leave a hole a hole; `zipWith` gives a hole where either
    side has one; `broadcast` gives a hole in the whole segment of a parent hole, and
    wherever the child loop has one, so broadcasting into a filtered loop masks.
  - `expand` gives a hole no child slots.
  - `scan`: a hole yields a hole and passes the accumulator on unchanged.
  - `reduceGroups` and `Sink.reduce` use `z` for a hole; an empty segment gives `z`; a parent
    hole gives a hole.
  - `Sink.write` leaves the destination untouched at a hole. `Sink.collect` skips holes.
- **Orders:** `reduceGroups` and `Sink.reduce` combine in
  [`reduce`'s tree order](numeric.md#the-order-of-reduce), over slot positions, with `z` in
  the holes; `scan` uses [`scan`'s order](numeric.md#the-order-of-scan) over each segment.
  As for `reduce`, `z` should be an identity for `f`. The order is by slot, so it is the
  same however the loop is scheduled.
- **Two orders for a filtered reduction,** and the user picks: `Sink.reduce` of a filtered
  loop combines over the original positions with `z` in the holes, which vectorizes with one
  select per vector; `Sink.reduce` of its compacted loop (below) combines over the survivors'
  own tree, which needs them gathered into a buffer first.
- **`zipWith` takes one space;** `broadcast` is the only way values cross from a parent to a
  child, so replication is always visible in the code and zipping the wrong loop is an
  error rather than a silent broadcast. `broadcast` is `zipWith (x _ -> x)` across a parent
  and its child, made explicit.
- **No `Space` type.** An index loop (`range n`, `expand lengths`) is the space: every loop
  carries its space, and an untyped `Space` would only rename one argument of `broadcast`.
  Checking spaces in the types is a library's job; see [Typed spaces](#typed-spaces).
- **Element types:** `Loop g a` takes any `a`; what is compiled depends on it (see
  [What runs fast](#what-runs-fast)). `Sink.write` and `Sink.collect` need an `MPA`, so they
  take only the four primitives: `collect` takes the constructor because nothing else in the
  type could say so. Other types go to `collectBoxed`.

### `expand` and `reduceGroups`

`expand` gives each child slot its position within its segment:

```
lengths:          1    4          2
expand lengths:   0  | 0 1 2 3  | 0 1        -- 7 slots in a child space
segment:          0    1 1 1 1    2 2
```

The values alone (`[0, 0, 1, 2, 3, 0, 1]`) do not show the segments; the space does, and
`broadcast` and `reduceGroups` use it. `reduceGroups 0 (+) (expand lengths)` is
`[0, 6, 1]`, back in the parent space.

The usual pattern is a parent that describes a run of a flat array (where it starts and how
long it is), `expand` that walks the run, and `reduceGroups` that summarizes it:

```unison
-- sparse matrix times vector, the matrix in compressed sparse row form:
-- row r's nonzeros are vals[rowPtr[r]] ... vals[rowPtr[r+1] - 1], in columns cols[...]
y = let
      r       = Loop.range nrows
      starts  = Loop.read rowPtr r
      lengths = Loop.zipWith (-) (Loop.read rowPtr (Loop.map (i -> i + 1) r)) starts
      js      = Loop.expand lengths                          -- the inner loop
      k       = Loop.zipWith (+) (Loop.broadcast starts js) js
      prods   = Loop.zipWith (*) (Loop.read vals k) (Loop.read x (Loop.read cols k))
    Loop.reduceGroups -0.0 (+) prods                          -- back to rows
Sink.run (Sink.write out 0 y)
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

What a loop denotes, as Unison code: lists stand in for the slots, `Optional` for the holes.
A reference, not an implementation. A loop reads arrays and writes nothing, and is evaluated
against the heap at the start of the `run`.

```unison
-- An index space. A child keeps, for each parent position, a length or a hole.
type Space = Root Nat | Child Space [Optional Nat]

-- A loop's value: its space, and one slot per position, in position order.
type Slots a = Slots Space [Optional a]

type Loop g a = Loop ('{g, Exception} Slots a)

-- the orders numeric.md defines, on lists
reduceList : a -> (a -> a -> a) -> [a] -> a       -- MPA.reduce's order
scanList   : a -> (a -> a -> a) -> [a] -> [a]     -- MPA.scan's order

-- the child's slots, cut into one list per parent position
segments : [Optional Nat] -> [x] -> [[x]]
segments lengths xs = match lengths with
  []      -> []
  l +: ls -> let k = Optional.getOrElse 0 l
             List.take k xs +: segments ls (List.drop k xs)

sameSpace : Space -> Space ->{Exception} ()
sameSpace s t = if s === t then () else Exception.raise (Generic.failure "different spaces" (s, t))
```

```unison
Loop.range : Nat -> Loop g Nat
Loop.range n = Loop do Slots (Root n) (List.map Some (List.range 0 n))

Loop.expand : Loop g Nat -> Loop g Nat
Loop.expand (Loop l) = Loop do
  (Slots s lengths) = l()
  js = List.flatMap (l -> List.map Some (List.range 0 (Optional.getOrElse 0 l))) lengths
  Slots (Child s lengths) js

Loop.read : MPA g a -> Loop g Nat -> Loop g a
Loop.read src (Loop l) = Loop do
  (Slots s is) = l()
  Slots s (List.map (Optional.map (MPA.read src)) is)

Loop.map : (a -> b) -> Loop g a -> Loop g b
Loop.map f (Loop l) = Loop do
  (Slots s xs) = l()
  Slots s (List.map (Optional.map f) xs)

Loop.filter : (a -> Boolean) -> Loop g a -> Loop g a
Loop.filter p (Loop l) = Loop do
  (Slots s xs) = l()
  Slots s (List.map (Optional.flatMap (x -> if p x then Some x else None)) xs)

Loop.zipWith : (a -> b -> c) -> Loop g a -> Loop g b -> Loop g c
Loop.zipWith f (Loop l) (Loop m) = Loop do
  (Slots s xs) = l()
  (Slots t ys) = m()
  sameSpace s t
  Slots s (List.zipWith (Optional.map2 f) xs ys)

Loop.broadcast : Loop g a -> Loop g b -> Loop g a
Loop.broadcast (Loop l) (Loop m) = Loop do
  (Slots s xs) = l()
  (Slots c ys) = m()
  match c with
    Child parent lengths ->
      sameSpace s parent
      spread = List.flatMap (cases (x, l) -> List.replicate (Optional.getOrElse 0 l) x)
                            (List.zip xs lengths)
      Slots c (List.zipWith (Optional.map2 (x _ -> x)) spread ys)
    _ -> Exception.raise (Generic.failure "broadcast: not a child space" c)

Loop.reduceGroups : a -> (a -> a -> a) -> Loop g a -> Loop g a
Loop.reduceGroups z f (Loop l) = Loop do
  match l() with
    Slots (Child parent lengths) xs ->
      group = cases
        (None, _)     -> None                                   -- a parent hole
        (Some _, seg) -> Some (reduceList z f (List.map (Optional.getOrElse z) seg))
      Slots parent (List.map group (List.zip lengths (segments lengths xs)))
    Slots s _ -> Exception.raise (Generic.failure "reduceGroups: not a child space" s)

Loop.scan : a -> (a -> a -> a) -> Loop g a -> Loop g a
Loop.scan z f (Loop l) = Loop do
  (Slots s xs) = l()
  scanSeg seg = List.zipWith (x acc -> Optional.map (_ -> acc) x)
                             seg (scanList z f (List.map (Optional.getOrElse z) seg))
  segs = match s with
    Root _          -> [xs]
    Child _ lengths -> segments lengths xs
  Slots s (List.flatMap scanSeg segs)
```

- **Sharing does not show:** a loop used twice is evaluated twice, against the same heap,
  so it gives the same slots.
- **Which exception** is the one gap: this model raises the first failure of the first loop
  it evaluates, loop by loop, where the compiled loop meets failures slot by slot. See
  [Open questions](#open-questions).

## Derived operations

Most combinators one would want are a line or two over the basis, and need nothing of
their own from the compiler:

```unison
fromArray a off n = Loop.read a (Loop.map (i -> off + i) (Loop.range n))

-- the survivors, renumbered from 0: one child slot per non-hole, holes give none
compact s = Loop.broadcast s (Loop.expand (Loop.map (_ -> 1) s))

-- each element k times
replicate k s = Loop.broadcast s (Loop.expand (Loop.map (_ -> k) s))

-- the old two-lambda expand
expandWith len elem s = let js = Loop.expand (Loop.map len s)
                        Loop.zipWith elem (Loop.broadcast s js) js

zipWith3 f a b c = Loop.zipWith (cases (x, y) z -> f x y z) (Loop.zipWith (x y -> (x, y)) a b) c

-- a three-point stencil over a[0 .. n+1]
stencil a n = let i = Loop.range n
                  at d = Loop.read a (Loop.map (j -> j + d) i)
              zipWith3 (l c r -> l + 2.0 * c + r) (at 0) (at 1) (at 2)

-- gather
gather a idx iOff n = Loop.read a (fromArray idx iOff n)

-- filter into an array
filterInto p dst src n = Sink.write dst 0 (compact (Loop.filter p (fromArray src 0 n)))

-- several results in one pass
mean s = Sink.map2 (/) (Sink.reduce -0.0 (+) s)
                       (Sink.reduce -0.0 (+) (Loop.map (_ -> 1.0) s))
```

- **take and drop** by position are a `filter` on the index; on survivors, the same after
  `compact`.
- **takeWhile, mapAccum, running state** are a `scan`, then a `map` or `filter`.
- **Segmented scans** are a `scan` in a child space, which restarts at each segment.
- **The existing operations** (`MPA.map`, `zipWith`, `zipWith3`, `filter`, `convolve`,
  `reduce`, `scan`) are each a small loop over this basis, so they could share its compiler.
  Whether to remove them is a separate decision.

`zipWith3` builds a pair that the next node takes apart, so the pair is never built (see
[Compiling](#compiling)); a library would define the arities it wants.

## Typed spaces

The builtins check spaces when the loop runs. A library can check them in the types
instead, with a phantom type per space and the rank-2 pattern of
`Scope.run : (∀ s. '{g, Scope s} r) ->{g} r`:

```unison
type TLoop g s a = TLoop (Loop g a)
type TSegments g s c = TSegments (Loop g Nat)          -- an index loop of the child space

range : Nat -> (∀ s. TLoop g s Nat -> r) -> r
range n k = k (TLoop (Loop.range n))

expand : TLoop g s Nat -> (∀ c. TSegments g s c -> r) -> r
expand (TLoop l) k = k (TSegments (Loop.expand l))

index : TSegments g s c -> TLoop g c Nat
index (TSegments js) = TLoop js

zipWith : (a -> b -> c) -> TLoop g s a -> TLoop g s b -> TLoop g s c
zipWith f (TLoop a) (TLoop b) = TLoop (Loop.zipWith f a b)

broadcast : TSegments g s c -> TLoop g s a -> TLoop g c a
broadcast (TSegments js) (TLoop l) = TLoop (Loop.broadcast l js)

reduceGroups : TSegments g s c -> a -> (a -> a -> a) -> TLoop g c a -> TLoop g s a
reduceGroups _ z f (TLoop l) = TLoop (Loop.reduceGroups z f l)
-- map, filter, read, scan and the sinks: one line each
```

- **Mistakes become type errors:** zipping loops of different spaces, broadcasting into a
  space that is not a child, reducing the wrong segments.
- **The loop structure is in the code:** each `range` is a loop and each `expand` a nested
  loop, and only `expand` and `reduceGroups` change `s`. `filter` keeps it, since it only
  makes holes; `compact` does not:
  ```unison
  compact : TLoop g s a -> (∀ c. TSegments g s c -> TLoop g c a -> r) -> r
  ```
- **Sinks do not mention `s`,** so they leave the scope where the space was made, and
  `Sink.run` is called outside it.
- **The types are a convenience, not a guarantee.** Unison has no private constructors,
  so anyone can wrap a loop with any `s`, and anyone can call the builtins. The builtins
  keep their checks, which cost a comparison per node when `run` walks the graph.
- **The cost** is nesting: each `range` and `expand` opens a lambda. Most programs have one
  or two levels.

## Sharing

A loop is a value, and sharing is a `let`:

```unison
y   = Loop.map (x -> x * 2.0) xs                  -- used three times
pos = Loop.filter (v -> v > 0.0) y
d   = Loop.zipWith (a b -> a - b) y (Loop.map Float.sqrt pos)
Sink.run (Sink.map2 (a b -> (a, b)) (Sink.reduce -0.0 (+) d) (Sink.collect MPA.Floats.new pos))
```

- **Every combinator allocates a node with an identity.** `Sink.run` walks the graph back
  from its sinks, merges nodes it reaches more than once, and orders them topologically.
  Each node is computed once per slot.
- **Fan-out** is a node used more than once, including by several sinks in one `run`: the
  input is read once for all of them.
- **Fan-in** is `zipWith` (within a space) or `broadcast` (parent to child). Rejoining after a
  filter costs an `and` of the masks.
- **Diamonds** are both together, at any depth of nesting.
- **Within a lambda,** a `let` already shares: each let is one step of its plan.
- **A loop used by two `run`s is computed twice.** A loop describes work; only a sink holds
  a result.

## Running

- **Every read sees the heap as it was when `run` started,** and every write happens after.
  A read at the position being written (an in-place map) needs nothing. Any other read of a
  destination, such as a stencil written in place, reads the old values: the runtime copies
  such an input first, unless it can see that every read of a position comes before its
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
  failing slot in position order (topological order within a slot), with a `Sink.write`
  from a child space partly done. That could be the definition, which the
  [meaning](#meaning) would then have to model, or it could be left unspecified.
- **`Sink.reduce` and `reduceGroups`:** at a root, `reduceGroups` would give a one-slot loop,
  and `Sink.reduce` would be writing its slot. Keeping both reads better; merging them makes
  the basis one smaller.
- **Names.** `Sink` may collide with an existing type, as `Stream` did.
- **A dedicated scalar source** for the unfold case, and whether a per-node fallback is
  worth its boundaries.
