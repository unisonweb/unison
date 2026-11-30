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

The nested operations are standard too. Nested data as flat data plus segment lengths, with
segmented reductions and scans and a *distribute* from parents to segments, is the
flattening of nested data parallelism (Blelloch, *Vector Models for Data-Parallel
Computing*, and NESL). Futhark's `segmented` library has `expand` as `expandWith` is here,
with `expand_reduce`, `segmented_iota` and the rest; on GPUs the same pattern is moderngpu's
interval expand. What this design adds:

- **Holes keep alignment.** A filter does not renumber, so loops stay position-aligned
  across it.
- **Spaces nest by construction,** with the depth in the types: `reduceNested` returns to
  its parent's space, rather than a segment descriptor kept alongside the data by hand.
- **Every order is fixed,** so a fused loop gives the same bits on every target.

## The model

### Segments and nests

A loop's slots come in levels. One level is a *segment*: some number of slots, each a value
or a *hole*.

```unison
-- One level of slots: n of them, each a value or a hole (None).
type Seg a = Seg Nat (Nat ->{Exception} Optional a)
```

Levels nest: a loop's slots are a single segment, a root, or the slots of a space one level
shallower, each slot a segment. The type is indexed by the depth (a GADT), so `One` makes
only a root and `More` only a nested level. The depths are phantom types:

```unison
-- Depths, as phantom types: a root, and one level below a space of depth d.
type Root =
type Nest d =

-- A loop's slots, in levels of segments, indexed by their depth: One is a single level, a
-- root; More is the slots of a space one level shallower, each a segment of the deepest
-- level. A hole there (None) is a parent hole, with no segment under it.
type Slots d a where
  Slots.One : Seg a -> Slots Root a
  Slots.More : Slots d (Seg a) -> Slots (Nest d) a
```

- **A path** names a slot: its index in the root segment, then its index in each segment
  below. Paths are ordered by index, parent first.
- **The depth** is the number of levels, so every path has the same length. The
  type rules out anything else.
- **A hole in a shallower level** is a *parent hole*: there is no segment under it. An empty
  segment, `Seg 0 _`, is something else, and the two stay apart.

A root segment of three slots, holding segments of 1, 4 and 2 slots, has depth 2 and these
paths:

```
[0, 0] | [1, 0] [1, 1] [1, 2] [1, 3] | [2, 0] [2, 1]
```

### Slots and loops

A loop is a computation that gives its slots:

```unison
-- A loop of depth d reads the arrays once, as they are when the run starts, and gives its
-- slots.
type Loop g d a = Loop ('{g, Exception} Slots d a)

Loop.run : Loop g d a ->{g, Exception} Slots d a
Loop.run = cases Loop l -> l()
```

- **A loop is a computation** that reads the arrays once, as they are when the run starts,
  and gives its slots. A slot can still fail (an index out of range).
- **Its depth is in its type:** `Loop g Root a` for a root, `Loop g (Nest d) a` for a child
  of a space of depth `d`. Operations that cross levels say which, so using one at the wrong
  depth is a type error, and a function on nested slots needs no case for a root.
- **A loop's *space*** is its shape: the size of each segment, level by level, and where the
  parent holes are. Loops in the same space line up.

### The operations

Each operation is defined below, as Unison code, and the sinks after them. With the orders
of `reduce` and `scan` (`reduceList` and `scanList`) and examples, the definitions make up
[numeric-loops.u](numeric-loops.u), a reference implementation that typechecks against
`@unison/base`; the examples' results are noted in the file. Base's `mutable.Array` stands
in for `MutablePrimitiveArray`.

**`range n`** is a root segment of `n` slots, the slot at `[i]` holding `i`:

```unison
rangeSeg : Nat -> Seg Nat
rangeSeg n = Seg n (i -> if Nat.lt i n then Some i else None)

Loop.range : Nat -> Loop g Root Nat
Loop.range n = Loop do Slots.One (rangeSeg n)
```

**`map`, `filter` and `read`** change each slot of the deepest level. `filter` makes holes
rather than removing slots, so a value never changes path. `read` freezes the array first,
so it reads the array as it is when the run starts:

```unison
Seg.map : (Optional a ->{Exception} Optional b) -> Seg a -> Seg b
Seg.map f = cases Seg n g -> Seg n (i -> f (g i))

-- f applied to every slot of the deepest level.
Slots.map : (Optional a ->{Exception} Optional b) -> Slots d a -> Slots d b
Slots.map f = cases
  Slots.One s  -> Slots.One (Seg.map f s)
  Slots.More n -> Slots.More (Slots.map (Optional.map (Seg.map f)) n)

Loop.map : (a -> b) -> Loop g d a -> Loop g d b
Loop.map f l = Loop do Slots.map (Optional.map f) (Loop.run l)

Loop.filter : (a -> Boolean) -> Loop g d a -> Loop g d a
Loop.filter keep l = Loop do Slots.map (Optional.filter keep) (Loop.run l)

Loop.read : mutable.Array g a -> Loop g d Nat -> Loop g d a
Loop.read src l =
  Loop do
    n = Loop.run l
    xs = mutable.Array.freeze src
    Slots.map (Optional.map (data.Array.read xs)) n
```

**`zipWith`** takes two loops in the same [space](#equal-spaces), slot by slot, with a hole
where either has one. Matching one side's slots fixes the depth of both, so `Slots.root` and
`Slots.parent` take the other apart with no case for a mismatch:

```unison
Seg.zipWith : (Optional a ->{Exception} Optional b ->{Exception} Optional c) -> Seg a -> Seg b -> Seg c
Seg.zipWith f s t = match (s, t) with
  (Seg n g, Seg _ h) -> Seg n (i -> f (g i) (h i))

-- A root's one segment. There is no other case: only One makes a Slots Root.
Slots.root : Slots Root a -> Seg a
Slots.root = cases Slots.One s -> s

-- A child's parent, whose slots are the child's segments. Only More makes a Slots (Nest d).
Slots.parent : Slots (Nest d) a -> Slots d (Seg a)
Slots.parent = cases Slots.More p -> p

-- Two nests of the same shape, slot by slot.
Slots.zipWith : (Optional a ->{Exception} Optional b ->{Exception} Optional c) -> Slots d a -> Slots d b -> Slots d c
Slots.zipWith f m n = match m with
  Slots.One s  -> Slots.One (Seg.zipWith f s (Slots.root n))
  Slots.More p -> Slots.More (Slots.zipWith (Optional.map2 (Seg.zipWith f)) p (Slots.parent n))

Seg.size : Seg a -> Nat
Seg.size = cases Seg n _ -> n

Seg.toList : Seg a ->{Exception} [Optional a]
Seg.toList = cases Seg n f -> List.map f (List.range 0 n)

-- The slots, in path order.
Slots.toList : Slots d a ->{Exception} [Optional a]
Slots.toList = cases
  Slots.One s  -> Seg.toList s
  Slots.More n ->
    List.flatMap (cases
      Some s -> Seg.toList s
      None   -> []) (Slots.toList n)

-- The shape of a loop's slots, level by level from the root: the size of each segment, None for a
-- parent hole. Holes in the deepest level are slots, so they are not part of it.
Slots.shape : Slots d a ->{Exception} [[Optional Nat]]
Slots.shape = cases
  Slots.One s  -> [[Some (Seg.size s)]]
  Slots.More p -> Slots.shape p :+ List.map (Optional.map Seg.size) (Slots.toList p)

Slots.sameShape : Slots d a -> Slots d b ->{Exception} Boolean
Slots.sameShape m n = Universal.eq (Slots.shape m) (Slots.shape n)

loopFailure : Text ->{Exception} x
loopFailure msg = Exception.raise (Generic.failure msg ())

Loop.zipWith : (a -> b -> c) -> Loop g d a -> Loop g d b -> Loop g d c
Loop.zipWith f l m =
  Loop do
    a = Loop.run l
    b = Loop.run m
    if Slots.sameShape a b then Slots.zipWith (Optional.map2 f) a b
    else loopFailure "zipWith: different spaces"
```

**`expand`** nests. It puts a segment of `L` slots under each slot holding a length `L`, and
none under a hole, so a path `p` gains the paths `p :+ 0`, ..., `p :+ (L - 1)`, and the
depth goes up by one. The loop's slots become the segments of a new deepest level. The
example above is `expand` of a loop over `range 3` holding 1, 4 and 2. Which paths it makes
depends on the lengths, so on what the loop read:

```unison
-- A segment under each slot holding a length, none under a hole.
Loop.expand : Loop g d Nat -> Loop g (Nest d) Nat
Loop.expand l = Loop do Slots.More (Slots.map (Optional.map rangeSeg) (Loop.run l))
```

**`broadcast`** gives each slot of a child space its parent's slot, with a hole where either
has one. The child's segments are the slots of a space of the parent's depth, so the two
are zipped:

```unison
-- Each child slot gets its parent's slot; a hole where either has one.
Loop.broadcast : Loop g d a -> Loop g (Nest d) b -> Loop g (Nest d) a
Loop.broadcast l m =
  Loop do
    a = Loop.run l
    segs = Slots.parent (Loop.run m)
    if Slots.sameShape a segs then
      spread x = Optional.map (Seg.map (y -> Optional.map2 (v _ -> v) x y))
      Slots.More (Slots.zipWith spread a segs)
    else loopFailure "broadcast: not a child of the first loop's space"
```

**`reduceNested`** combines each segment of the deepest level into its parent's slot: in
`reduce`'s order with `z` in the holes, `z` for an empty segment, and a hole for a parent
hole:

```unison
-- Each segment combined into the parent's slot: in reduce's order with z in the holes,
-- z for an empty segment, a hole for a parent hole.
Loop.reduceNested : a -> (a -> a -> a) -> Loop g (Nest d) a -> Loop g d a
Loop.reduceNested z f l =
  Loop do
    group s = reduceList z f (List.map (Optional.getOrElse z) (Seg.toList s))
    Slots.map (Optional.map group) (Slots.parent (Loop.run l))
```

**`foldNested`** folds each segment left, in path order, from `z`, skipping holes; a parent
hole gives a hole. Unlike `reduceNested` its accumulator can be of another type and its
order is serial, so it gives `convolve`'s and `foldLeft`'s bits. It is serial within a
segment and parallel across segments:

```unison
-- Each segment folded left, in path order, from z, skipping holes; a parent hole gives a
-- hole.
Loop.foldNested : b -> (b -> a -> b) -> Loop g (Nest d) a -> Loop g d b
Loop.foldNested z f l =
  Loop do
    fold s = List.foldLeft (acc -> cases
      Some x -> f acc x
      None   -> acc) z (Seg.toList s)
    Slots.map (Optional.map fold) (Slots.parent (Loop.run l))
```

**`scan`** gives each slot of a segment its running value, in `scan`'s order, and leaves a
hole a hole (a root is one segment):

```unison
-- f applied to each segment of the deepest level (a root is one segment).
Slots.mapSegments : (Seg a ->{Exception} Seg b) -> Slots d a ->{Exception} Slots d b
Slots.mapSegments f = cases
  Slots.One s  -> Slots.One (f s)
  Slots.More p -> Slots.More (Slots.map (Optional.map f) p)

-- Within each segment, in scan's order (a root is one segment).
Loop.scan : a -> (a -> a -> a) -> Loop g d a -> Loop g d a
Loop.scan z f l =
  Loop do
    scanSeg : Seg a ->{Exception} Seg a
    scanSeg s =
      sums = scanList z f (List.map (Optional.getOrElse z) (Seg.toList s))
      match s with
        Seg k h -> Seg k (j -> Optional.map (_ -> List.unsafeAt j sums) (h j))
    Slots.mapSegments scanSeg (Loop.run l)
```

**`index`** gives each slot its index in its segment, holes included, so it does not depend
on which slots are holes. It is what the [indexed operations](#the-array-operations) zip
with:

```unison
-- Each slot's index in its segment, holes included.
Loop.index : Loop g d a -> Loop g d Nat
Loop.index l = Loop do Slots.mapSegments (cases Seg n _ -> Seg n (i -> Some i)) (Loop.run l)
```

### Sinks

A sink reads first, and returns its writes as a second step. `Loop.Sink.run` does every read,
then every write, which is how every read sees the arrays as they were before the run:

```unison
type Loop.Sink g r = Sink ('{g, Exception} ('{g, Exception} r))

Loop.Sink.run : Loop.Sink g r ->{g, Exception} r
Loop.Sink.run = cases Loop.Sink.Sink s -> s() ()
```

**`pure` and `map2`** make `Loop.Sink` an applicative. `map2` runs both sides' reads before either
side's writes, and no sink's result feeds a loop of the same run:

```unison
Loop.Sink.pure : r -> Loop.Sink g r
Loop.Sink.pure r = Loop.Sink.Sink do do r

-- Both sides read before either writes.
Loop.Sink.map2 : (a -> b -> c) -> Loop.Sink g a -> Loop.Sink g b -> Loop.Sink g c
Loop.Sink.map2 f a b =
  match (a, b) with
    (Loop.Sink.Sink readA, Loop.Sink.Sink readB) ->
      Loop.Sink.Sink do
        writeA = readA()
        writeB = readB()
        do f writeA() writeB()
```

**`reduce`** combines every slot in `reduce`'s order, with `z` in the holes:

```unison
-- Every slot, in reduce's order, with z in the holes.
Loop.Sink.reduce : a -> (a -> a -> a) -> Loop g d a -> Loop.Sink g a
Loop.Sink.reduce z f l =
  Loop.Sink.Sink do
    r = reduceList z f (List.map (Optional.getOrElse z) (Slots.toList (Loop.run l)))
    do r
```

**`foldLeft`** folds every slot left, in path order, from `z`, skipping holes. It is serial:

```unison
-- Every slot folded left, in path order, from z, skipping holes.
Loop.Sink.foldLeft : b -> (b -> a -> b) -> Loop g d a -> Loop.Sink g b
Loop.Sink.foldLeft z f l =
  Loop.Sink.Sink do
    r = List.foldLeft (acc -> cases
      Some x -> f acc x
      None   -> acc) z (Slots.toList (Loop.run l))
    do r
```

**`write`** puts the slot at rank `i` in `dst[off + i]`, leaves the destination alone at a
hole, and returns the number of slots. From a root space, whose length is known before the
loop, the bounds are checked before anything is written; from a child space, writes stop
where they fail (see [Lengths and bounds](#lengths-and-bounds)):

```unison
-- The slot at rank i goes to dst[off + i]; a hole leaves it alone. From a root the bounds
-- are checked before anything is written; from a child space, writes stop where they fail.
Loop.Sink.write : mutable.Array g a -> Nat -> Loop g d a -> Loop.Sink g Nat
Loop.Sink.write dst off l =
  Loop.Sink.Sink do
    nest = Loop.run l
    slots = Slots.toList nest
    n = List.size slots
    isRoot = match nest with
      Slots.One _ -> true
      _          -> false
    do
      if isRoot && Nat.gt (off Nat.+ n) (mutable.Array.size dst) then
        loopFailure "write: out of bounds"
      else
        go i = cases
          [] -> ()
          s +: rest ->
            match s with
              Some x -> mutable.Array.write dst (off Nat.+ i) x
              None   -> ()
            go (Nat.increment i) rest
        go 0 slots
        n
```

**`scatter`** writes each value to the index beside it, in path order, so a later duplicate
wins, as for `numeric.md`'s scatter. The indices are computed in the read step, so every one
is checked before anything is written:

```unison
-- dst[i] = v for each path where the indices hold i and the values hold v, in path order,
-- so a later duplicate wins. Every index is checked before anything is written.
Loop.Sink.scatter : mutable.Array g a -> Loop g d Nat -> Loop g d a -> Loop.Sink g ()
Loop.Sink.scatter dst idx vals =
  Loop.Sink.Sink do
    is = Loop.run idx
    vs = Loop.run vals
    if Slots.sameShape is vs then
      pairs = List.somes (Slots.toList (Slots.zipWith (Optional.map2 Tuple.pair) is vs))
      if List.any (cases (i, _) -> Nat.gteq i (mutable.Array.size dst)) pairs then
        loopFailure "scatter: out of bounds"
      else
        do
          go = cases
            [] -> ()
            (i, v) +: rest ->
              mutable.Array.write dst i v
              go rest
          go pairs
    else loopFailure "scatter: different spaces"
```

**`collect` and `collectBoxed`** make a new array of the occupied slots, in order. `collect`
takes one of the four constructors, since nothing else in its type could say which arrays
it can make:

```unison
-- A new array of the occupied slots, in order; new is one of the four constructors.
Loop.Sink.collect : (Nat ->{g} mutable.Array g a) -> Loop g d a -> Loop.Sink g (mutable.Array g a)
Loop.Sink.collect new l =
  Loop.Sink.Sink do
    xs = List.somes (Slots.toList (Loop.run l))
    do
      arr = new (List.size xs)
      go i = cases
        [] -> ()
        x +: rest ->
          mutable.Array.write arr i x
          go (Nat.increment i) rest
      go 0 xs
      arr

Loop.Sink.collectBoxed : Loop g d a -> Loop.Sink g (data.Array a)
Loop.Sink.collectBoxed l =
  Loop.Sink.Sink do
    xs = List.somes (Slots.toList (Loop.run l))
    do data.Array.fromList xs
```

Two things the definitions leave out: two `write`s in one run whose destinations overlap
raise (see [Reads and writes](#reads-and-writes)), and a failure in the slots raises here
before anything is written, where the compiled loop may have written some of them (see
[Open questions](#open-questions)).

### Running

Running a loop walks its slots in path order: a nested loop, one level for each level of
the slots. Nothing is materialized before that. A segment holds a function, so a loop built
from twenty operations is one structure whose functions compose, and running it is one walk,
which is the fusion. The compiler's work is inlining those functions into the walk and
running it on eight consecutive paths at once.

- **Sinks consume the slots as the walk produces them:** a reduction, a write, a new array.
- **Sharing does not show** in these definitions: a loop used twice is run twice against
  the same arrays, so it gives the same slots.
- **Which exception** is the one gap: the definitions raise whichever failure they meet
  first, where the compiled loop meets failures slot by slot. See
  [Open questions](#open-questions).

### Equal spaces

Two loops are in the same space when their shapes are equal (`Slots.sameShape`, above): the
size of each segment, level by level, and where the parent holes are. Their depths are
already equal, by their types. Equality is by shape, however the loops were computed: two
`range n` loops zip, and `expand (map (x -> x) lengths)` lines up with `expand lengths`. A
parent hole and an empty segment are different shapes, which is how `reduceNested` gives a
hole for one and `z` for the other. Combining loops from different spaces raises when they
run. The implementation compares the subgraphs that compute the lengths first (their shapes
and arguments), and compares the lengths themselves, during the loop, only where those
differ.

## The basis

```unison
builtin type Loop g d a     -- a slot at each path of a space of depth d: an `a`, or a hole
builtin type Loop.Sink g r  -- a result of running loops
builtin type Root           -- the depth of a root space (a phantom type)
builtin type Nest d         -- one level below a space of depth d

-- Spaces: these make only indices
Loop.range  : Nat -> Loop g Root Nat
              -- a root space of n paths; slot [i] holds i
Loop.expand : Loop g d Nat -> Loop g (Nest d) Nat
              -- a child space: a segment of L paths under each slot holding L, none
              -- under a hole; each slot holds its index in its segment

Loop.index  : Loop g d a -> Loop g d Nat
              -- each slot's index in its segment, holes included

-- Reading arrays
Loop.read : MPA g a -> Loop g d Nat -> Loop g d a
            -- a slot holding i becomes src[i] (a gather)

-- Within a space
Loop.map     : (a -> b) -> Loop g d a -> Loop g d b
Loop.zipWith : (a -> b -> c) -> Loop g d a -> Loop g d b -> Loop g d c
               -- two loops in the same space
Loop.filter  : (a -> Boolean) -> Loop g d a -> Loop g d a
               -- makes holes
Loop.scan    : a -> (a -> a -> a) -> Loop g d a -> Loop g d a
               -- inclusive, within each segment (a root is one segment)

-- Between a parent space and a child
Loop.broadcast    : Loop g d a -> Loop g (Nest d) b -> Loop g (Nest d) a
                    -- each child slot gets its parent's
Loop.reduceNested : a -> (a -> a -> a) -> Loop g (Nest d) a -> Loop g d a
                    -- each segment combined into its parent's slot, in reduce's order
Loop.foldNested   : b -> (b -> a -> b) -> Loop g (Nest d) a -> Loop g d b
                    -- each segment folded left into its parent's slot

-- Sinks
Loop.Sink.reduce       : a -> (a -> a -> a) -> Loop g d a -> Loop.Sink g a
Loop.Sink.foldLeft     : b -> (b -> a -> b) -> Loop g d a -> Loop.Sink g b
Loop.Sink.write        : MPA g a -> Nat -> Loop g d a -> Loop.Sink g Nat
                         -- the slot at rank i goes to dst[dOff + i]; returns the number
                         -- of slots
Loop.Sink.collect      : (Nat ->{g} MPA g a) -> Loop g d a -> Loop.Sink g (MPA g a)
                         -- a new array of the occupied slots, in order; the argument is
                         -- one of the four constructors, e.g. MPA.Floats.new
Loop.Sink.scatter      : MPA g a -> Loop g d Nat -> Loop g d a -> Loop.Sink g ()
                         -- dst[i] = v at each path, in path order; indices checked first
Loop.Sink.collectBoxed : Loop g d a -> Loop.Sink g (ImmutableArray a)
Loop.Sink.pure         : r -> Loop.Sink g r
Loop.Sink.map2         : (a -> b -> c) -> Loop.Sink g a -> Loop.Sink g b -> Loop.Sink g c
Loop.Sink.run          : Loop.Sink g r ->{g, Exception} r
```

Twenty operations. The loop side has four that look at more than one path (`expand`,
`reduceNested`, `foldNested`, `scan`) and one that connects spaces (`broadcast`); the sink side is an
applicative of results.

- **What each loop operation means** is defined in [The operations](#the-operations), holes and orders
  included. In short, a hole stays a hole through `map`, `filter` and `read`; `zipWith` and
  `broadcast` give a hole where either side has one; `expand` puts no segment under a hole;
  `scan` passes its accumulator past a hole; `reduceNested` gives `z` for an empty segment
  and a hole for a parent hole.
- **Orders:** `reduceNested` and `scan` combine each segment's slots in path order, with `z`
  in the holes, in [`reduce`'s](numeric.md#the-order-of-reduce) and
  [`scan`'s](numeric.md#the-order-of-scan) orders. As for those, `z` should be an identity
  for `f`. The order is by path, so it is the same however the loop is scheduled.
- **Sinks** walk the paths in order. `Loop.Sink.reduce` combines every slot in `reduce`'s order,
  with `z` in the holes. `Loop.Sink.write` leaves the destination untouched at a hole;
  `Loop.Sink.collect` skips holes.
- **Lambdas are pure,** as in `numeric.md`, so nodes can be reordered and vectorized.
  Reading an array is effectful (`MPA.read` is `{g, Exception}`), which is why reading is a
  node, `read`, rather than something a lambda does, and why `range` and `expand` produce
  only indices.
- **Two orders for a filtered reduction,** and the user picks: `Loop.Sink.reduce` of a filtered
  loop combines over its original paths with `z` in the holes, which vectorizes with one
  select per vector; `Loop.Sink.reduce` of its compacted loop (below) combines over the occupied
  slots alone, which needs them gathered into a buffer first.
- **The depth parameter** turns depth mistakes into type errors: `reduceNested` of a root,
  `broadcast` between levels that are not parent and child, and `zipWith` of loops of
  different depths. It rules out no program that would run: each of those raises in an
  untyped version. A depth known only at run time still works by polymorphic recursion,
  as long as the result does not mention it (a recursive function that nests until a
  condition holds and ends in a sink); a function returning a loop of run-time depth needs
  an existential, `(∀ e. Loop g e a -> r) -> r`. Two loops of the same depth whose shapes
  differ are still a run-time error.
- **`zipWith` takes one space;** `broadcast` is the only way slots cross from a parent to a
  child, so replication is always visible in the code and zipping the wrong loop is an
  error rather than a silent broadcast. `broadcast` is `zipWith (x _ -> x)` across a parent
  and its child, made explicit. (A userland library could check spaces statically, the
  same way the `Scope` ability does.)
- **Element types:** `Loop g a` takes any `a`; what is compiled depends on it (see
  [What runs fast](#what-runs-fast)). `Loop.Sink.write` and `Loop.Sink.collect` need an `MPA`, so they
  take only the four primitives: `collect` takes the constructor because nothing else in the
  type could say so. Other types go to `collectBoxed`.

### `expand` and `reduceNested`

`expand` gives each child slot its index in its segment:

```
lengths:          1    4          2
expand lengths:   0  | 0 1 2 3  | 0 1        -- 7 slots in a child space
segment:          0    1 1 1 1    2 2
```

The values alone (`[0, 0, 1, 2, 3, 0, 1]`) do not show the segments; the space does, and
`broadcast` and `reduceNested` use it. `reduceNested 0 (Nat.+) (expand lengths)` is
`[0, 6, 1]`, back in the parent space.

The usual pattern is a parent that describes a run of a flat array (where it starts and how
long it is), `expand` that walks the run, and `reduceNested` that summarizes it:

```unison
-- Sparse matrix times vector, the matrix in compressed sparse row form: row r's nonzeros
-- are vals[rowPtr[r]], ..., vals[rowPtr[r + 1] - 1], in columns cols[...].
Loop.csrTimes :
  mutable.Array g Nat -> mutable.Array g Float -> mutable.Array g Nat -> mutable.Array g Float -> Nat -> Loop g Root Float
Loop.csrTimes rowPtr vals cols x nrows =
  r = Loop.range nrows
  starts = Loop.read rowPtr r
  lengths = Loop.zipWith (Nat.-) (Loop.read rowPtr (Loop.map Nat.increment r)) starts
  js = Loop.expand lengths                                  -- the inner loop
  k = Loop.zipWith (Nat.+) (Loop.broadcast starts js) js
  prods = Loop.zipWith (Float.*) (Loop.read vals k) (Loop.read x (Loop.read cols k))
  Loop.reduceNested -0.0 (Float.+) prods                    -- back to rows

Loop.Sink.run (Loop.Sink.write out 0 (Loop.csrTimes rowPtr vals cols x nrows))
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

Nesting goes deeper by `expand` of a child loop (a grandchild space) and `reduceNested`
twice.

## Derived operations

Most combinators one would want are a line or two over the basis, and need nothing of
their own from the compiler. These are in the [reference](numeric-loops.u), with examples:

```unison
Loop.fromArray : mutable.Array g a -> Nat -> Nat -> Loop g Root a
Loop.fromArray a off n = Loop.read a (Loop.map (i -> off Nat.+ i) (Loop.range n))

-- The occupied slots, renumbered from 0: one child slot under each, none under a hole.
Loop.compact : Loop g d a -> Loop g (Nest d) a
Loop.compact l = Loop.broadcast l (Loop.expand (Loop.map (_ -> 1) l))

-- Each slot k times.
Loop.replicate : Nat -> Loop g d a -> Loop g (Nest d) a
Loop.replicate k l = Loop.broadcast l (Loop.expand (Loop.map (_ -> k) l))

-- A segment of len x slots under each x, holding elem x j.
Loop.expandWith : (a -> Nat) -> (a -> Nat -> b) -> Loop g d a -> Loop g (Nest d) b
Loop.expandWith len elem l =
  js = Loop.expand (Loop.map len l)
  Loop.zipWith elem (Loop.broadcast l js) js

-- The pair is taken apart by the next node, so a compiled loop never builds it.
Loop.zipWith3 : (a -> b -> c -> e) -> Loop g d a -> Loop g d b -> Loop g d c -> Loop g d e
Loop.zipWith3 f a b c = Loop.zipWith (cases (x, y), z -> f x y z) (Loop.zipWith Tuple.pair a b) c

-- A three-point stencil over a[0], ..., a[n + 1].
Loop.stencil : mutable.Array g Float -> Nat -> Loop g Root Float
Loop.stencil a n =
  i = Loop.range n
  at d = Loop.read a (Loop.map (j -> j Nat.+ d) i)
  Loop.zipWith3 (l c r -> l Float.+ 2.0 Float.* c Float.+ r) (at 0) (at 1) (at 2)

-- a[idx[off]], ..., a[idx[off + n - 1]]
Loop.gather : mutable.Array g a -> mutable.Array g Nat -> Nat -> Nat -> Loop g Root a
Loop.gather a idx off n = Loop.read a (Loop.fromArray idx off n)

-- numeric.md's convolve: output i is step folded over the taps, in kernel order, from z:
-- step (... (step z k[kOff] x[xOff + i]) ...) k[kOff + kLen - 1] x[xOff + i + kLen - 1].
Loop.convolve :
  (b -> k -> a -> b) -> b -> mutable.Array g k -> Nat -> Nat -> mutable.Array g a -> Nat -> Nat -> Loop g Root b
Loop.convolve step z kernel kOff kLen x xOff len =
  i = Loop.range len
  j = Loop.expand (Loop.map (_ -> kLen) i)                    -- the taps
  ks = Loop.read kernel (Loop.map (t -> kOff Nat.+ t) j)
  xs = Loop.read x (Loop.zipWith (o t -> xOff Nat.+ o Nat.+ t) (Loop.broadcast i j) j)
  Loop.foldNested z (acc -> cases (k, v) -> step acc k v) (Loop.zipWith Tuple.pair ks xs)
```

With sinks:

```unison
-- Filter into an array; returns how many were written.
filterInto : (a -> Boolean) -> mutable.Array g a -> mutable.Array g a -> Nat -> Loop.Sink g Nat
filterInto keep dst src n = Loop.Sink.write dst 0 (Loop.compact (Loop.filter keep (Loop.fromArray src 0 n)))

-- Several results in one pass.
mean : Loop g d Float -> Loop.Sink g Float
mean l = Loop.Sink.map2 (Float./) (Loop.Sink.reduce -0.0 (Float.+) l) (Loop.Sink.reduce -0.0 (Float.+) (Loop.map (_ -> 1.0) l))
```

- **take and drop** by index are a `filter` on the index; on the occupied slots, the
  same after `compact`.
- **takeWhile, mapAccum, running state** are a `scan`, then a `map` or `filter`.
- **Segmented scans** are a `scan` in a child space, which restarts at each segment.
- **The higher-order builtins** of `numeric.md` (`MPA.map`, `zipWith`, `zipWith3`, `filter`,
  `scatterWith`, `foldLeft`, `reduce`, `scan`, `convolve`) are each a small loop over this
  basis (`convolve` above, `foldLeft` a sink), and are removed in favour of loops.

## The array operations

`numeric.md`'s other operations relate to loops in three ways.

**Derived.** The index operations are a few lines each. `positions` is the indices of the
slots that pass, renumbered (`numeric.md`'s indices of the elements that pass, and of the
true bits over a `Bits` loop); `minIndex` is a reduction over pairs of a value and its index,
the smaller index winning a tie. A `Float` version uses `numeric.md`'s float order, NaNs
included:

```unison
-- The indices of the slots that pass, one child slot under each.
Loop.positions : (a -> Boolean) -> Loop g d a -> Loop g (Nest d) Nat
Loop.positions keep l = Loop.compact (Loop.zipWith (_ i -> i) (Loop.filter keep l) (Loop.index l))

-- The index of the first smallest slot, or None if every slot is a hole.
Loop.Sink.minIndex : Loop g d Nat -> Loop.Sink g (Optional Nat)
Loop.Sink.minIndex l =
  pick = cases
    None, b -> b
    a, None -> a
    Some (x, i), Some (y, j) -> if Nat.lt y x || (Nat.eq y x && Nat.lt j i) then Some (y, j) else Some (x, i)
  pairs = Loop.zipWith (x i -> Some (x, i)) l (Loop.index l)
  Loop.Sink.map2 (r _ -> Optional.map at2 r) (Loop.Sink.reduce None pick pairs) (Loop.Sink.pure ())
```

`gather` is `read` with computed indices (`Loop.gather`, above).

**A sink.** `scatter` cannot be derived, since `write` only writes by position, so it is
`Loop.Sink.scatter`, in the basis.

**Not fused.** `sort` and `search.indices` need all of their input before they give any
output, so a loop cannot run through them. They stay array operations: one run collects
into an array, the sort runs, and another run reads the result.

**The pairs are never built.** In a compiled loop a tuple that a later node takes apart is
split into one vector per field, and `minIndex` becomes two accumulator vectors and a
compare and select per lane. That needs two things from the compiler that compiled lambdas
do not do today (see [Compiling](#compiling)).

## Sharing

A loop is a value, and sharing is a `let`:

```unison
y   = Loop.map (x -> x Float.* 2.0) xs                      -- used three times
pos = Loop.filter (v -> v Float.> 0.0) y
d   = Loop.zipWith (Float.-) y (Loop.map Float.sqrt pos)
Loop.Sink.run (Loop.Sink.map2 Tuple.pair (Loop.Sink.reduce -0.0 (Float.+) d) (Loop.Sink.collect MPA.Floats.new pos))
```

- **Every combinator allocates a node with an identity.** `Loop.Sink.run` walks the graph back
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
- **`Loop.Sink` is an applicative, not a monad.** `map2` runs both sides against the same heap,
  and no sink's result feeds a loop of the same `run`. That is what makes one pass possible,
  and why `x - mean` is two `run`s.

## Lengths and bounds

`numeric.md` checks bounds before anything is written. How much of that a loop keeps
depends on what is known before it runs:

- **A root space's length is known when the loop is built,** and so is that of any space a
  `reduceNested` returns to.
- **A child space's length is the sum of its lengths,** known only by running the part of
  the graph that computes them, which may be most of it (the lengths of a `compact` are the
  survivors of its `filter`). So nothing runs it twice:
  - **`Loop.Sink.collect`** owns its destination, so there is nothing to check. Where a bound is
    known (a compaction, or any `expand` whose lengths are 0 or 1, is at most its parent's
    length) it allocates once; otherwise it grows by doubling.
  - **`Loop.Sink.write` from a known-length space** checks the destination before the loop.
    **From a child space** it writes until the destination is full, then raises, leaving
    what it wrote, as a loop of `MPA.write` would.
- **Reads:** an index that is affine in a `range` (`off + i`, `i + d`) is checked once,
  before the loop, from the range's length. Any other index, a gather's, is checked per
  vector, and an out-of-range one raises where it occurs.
- **Failures in the elementwise work** (a `Nat` divided by zero) raise with what was already
  written left written, as in [compiled lambdas](numeric.md#compiling-lambdas) today.

## Compiling

`Loop.Sink.run` turns the graph into a *shape*: the nodes, their spaces, their edges, and each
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
- **Several reductions** keep one accumulator vector each.
- **Tuples are split into their fields.** A tuple or record of primitives that a later node,
  or a reduction's combining function, takes apart is never built: each field is its own
  vector, and a reduction over pairs keeps one accumulator per field. The plan walker has to
  learn tuple construction and matching, which compiled lambdas reject today. A tuple that
  reaches a sink whole (`collectBoxed` of pairs) is built.
- **A pure `if` is a select.** Both branches are computed and the condition picks lane by
  lane, which is safe because lambdas are pure. A branch with a checked operation counts its
  failures only in the lanes that take it, as for holes. Today a branch sends the whole
  lambda to the generic loop; `minIndex`'s `pick` needs it.
- **Nested loops** have two vector strategies, chosen per vector of eight parent slots at run
  time, by the sum of their lengths:
  - **Long segments:** parent by parent, the inner loop over vectors of the segment. A
    segment's reduction stays in a register; output offsets are a running sum of lengths.
  - **Short segments** (0 to 3, as in filter-like or tokenizing uses): across eight parents
    at once. Inner step `k` is live in the lanes whose length exceeds `k`, and output
    positions are a prefix sum of the lengths, for a compress-store. With lengths of 0 or 1
    this is the compress-store of `collect`.

  Both give the same bits, since every order is by slot.
- **Where one loop is not enough:** a `Loop.Sink.reduce` or `reduceNested` of a compacted loop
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
  failing slot in path order (topological order within a slot), with a `Loop.Sink.write`
  from a child space partly done. That could be the definition, which the
  [meaning](#the-operations) would then have to model, or it could be left unspecified.
- **A dedicated scalar source** for the unfold case, and whether a per-node fallback is
  worth its boundaries.
