# Loops: fusing pipelines over numeric arrays

A small set of combinators for describing a whole computation over arrays (maps, filters,
gathers, nested segments, reductions, several outputs) that the runtime compiles to a single
loop, or nested loops where there are nested segments, with no intermediate arrays. A few
graphs need more than one loop; [Compiling](#compiling) lists them. It builds on
[numeric arrays](numeric.md): the same types, the same recognized lambdas, the same rule
that every result is the same bits on every target.

Status: implemented; [numerics/loops-plan.md](numerics/loops-plan.md) has what is built and what is left.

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

- **Gaps keep alignment.** A filter does not renumber, so loops stay position-aligned
  across it.
- **Spaces nest by construction,** with the depth in the types: `reduce` returns to
  its parent's space, rather than a segment descriptor kept alongside the data by hand.
- **Every order is fixed,** so a fused loop gives the same bits on every target.

## The model

### Segments and slots

A loop's slots come in levels. One level is a *segment*: some number of slots, each a value
or a *gap*.

```unison
-- One level of slots, each a value or a gap (None): its length, or None if it has no last
-- slot; whether it has ended by a slot (every slot from that one on is a gap); and the
-- slots. A segment with a length has ended by its length. One with no last slot
-- (Loop.nats's) has ended by a slot only if a takeThrough cut it before. What consumes a
-- segment reads the slots before its length, or, if it has none, the slots before its end.
type Seg a = Seg (Optional Nat) (Nat -> Boolean) (Nat -> Optional a)
```

Levels nest. At the top is the *scalar* space, with exactly one slot. Below any space is a
space whose slots are segments, one under each slot of the space above, or none under a gap.
A loop is these slots. Its type is indexed by the depth (a GADT), so `Scalar` makes only the
scalar and `Nest` only a nested level. The depths are phantom types:

```unison
-- Depths, as phantom types: the scalar space at the top, with one path, [], and one level
-- below a space of depth d. A root space, such as a range, is Nest Scalar.
type Scalar =
type Nest d =

-- A loop: its slots, indexed by their depth. Scalar is the one slot of the scalar space;
-- Nest is the slots of a space one level shallower, each a segment of the deepest level. A
-- gap there (None) is a parent gap, with no segment under it. A loop is pure: it reads
-- immutable arrays and gives its slots.
type Loop d a where
  Loop.Scalar : Optional a -> Loop Scalar a
  Loop.Nest : Loop d (Seg a) -> Loop (Nest d) a
```

- **A path** names a slot: its index in each segment from the top. The scalar's one path is
  `[]`; a *root* space, such as a `range`, is `Nest Scalar`, with paths `[0]`, `[1]`, ...
  Paths are ordered by index, parent first.
- **The depth** is the number of levels below the scalar, so every path has that many
  indices. The type rules out anything else.
- **A gap above the deepest level** is a *parent gap*: there is no segment under it. An
  empty segment, `Seg 0 _`, is something else, and the two stay apart.

A root of three slots holding segments of 1, 4 and 2 slots has depth 2 and these paths:

```
[0, 0] | [1, 0] [1, 1] [1, 2] [1, 3] | [2, 0] [2, 1]
```

### Loops

A loop is pure: it reads immutable arrays and gives its slots. Writes into existing arrays
are not loops but [sinks](#results-and-sinks), which `Loop.Sink.run` runs once.

- **Its depth is in its type:** `Loop Scalar a` for a single value, `Loop (Nest Scalar)
  a` for a root, `Loop (Nest d) a` for one level below depth `d`. Operations that cross
  levels say which, so using one at the wrong depth is a type error, and a function on
  nested slots needs no case for the scalar.
- **A loop's *space*** is its shape: the size of each segment, level by level, and where the
  parent gaps are. Loops in the same space line up. Two loops of one depth combine
  whatever their shapes, in one of three ways ([Combining spaces](#combining-spaces)).
- **A run's result is a scalar.** Reductions end there; `Loop.runOptional` gives its
  value, or `None` if it is a gap, and is pure. A sink gives a value too: what it wrote, or the array it made.

### The operations

Each operation is defined below, as Unison code. With the orders of `reduce` and `scan`
(`reduceList` and `scanList`) and examples, the definitions make up
[numeric-loops.u](numeric-loops.u), a reference implementation that typechecks against
`@unison/base`; the examples' results are noted in the file. Base's `data.Array` stands
in for `PrimitiveArray` and its `mutable.Array` for `MutablePrimitiveArray`. Nothing in the
definitions raises: what the runtime raises (an index out of bounds) is a bug in the
program, and here a call to `bug`.

The helpers on slots, used throughout. A segment is a function, so a level that an
operation examines twice is computed twice; `materialize` computes each level once, into an
array, for an operation that looks twice (`scan`, which reads a segment for its sums and
again for its gaps):

```unison
-- A segment of n slots: it has ended by slot n.
Seg.sized : Nat -> (Nat -> Optional a) -> Seg a
Seg.sized n f = Seg (Some n) (i -> Nat.gteq i n) f

-- The slots a consumer reads: those before the length, or, of a segment with no last
-- slot, those before its end. Of one that never ends, this doesn't end.
Seg.toList : Seg a -> [Optional a]
Seg.toList = cases
  Seg (Some n) _ f -> List.map f (List.range 0 n)
  Seg None ended f ->
    go i out = if ended i then out else go (Nat.increment i) (out :+ f i)
    go 0 []

-- f gives a gap for a gap, so the segment has ended where it had.
Seg.map : (Optional a -> Optional b) -> Seg a -> Seg b
Seg.map f = cases Seg n ended g -> Seg n ended (i -> f (g i))

-- Two segments, slot by slot, as far as the shorter: it has ended where either has. f
-- gives a gap where either slot is one.
Seg.zipWith : (Optional a -> Optional b -> Optional c) -> Seg a -> Seg b -> Seg c
Seg.zipWith f s t = match (s, t) with
  (Seg n d g, Seg m e h) ->
    shorter = match (n, m) with
      (Some a, Some b) -> Some (Nat.min a b)
      (None, b) -> b
      (a, None) -> a
    Seg shorter (i -> d i || e i) (i -> f (g i) (h i))

-- Two segments, slot by slot, as far as the longer: past the end of one, that side is a
-- gap. It has ended where both have, so one with no last slot makes one with no last
-- slot. f gives a gap only where both slots are.
Seg.alignWith : (Optional a -> Optional b -> Optional c) -> Seg a -> Seg b -> Seg c
Seg.alignWith f s t = match (s, t) with
  (Seg n d g, Seg m e h) ->
    longer = match (n, m) with
      (Some a, Some b) -> Some (if Nat.gt a b then a else b)
      _ -> None
    Seg longer (i -> d i && e i) (i -> f (if d i then None else g i) (if e i then None else h i))

-- Whether two segments have the same length. Two with no last slot count as the same: a
-- length that only running could find isn't compared.
Seg.sameLength : Seg a -> Seg b -> Boolean
Seg.sameLength s t = match (s, t) with
  (Seg n _ _, Seg m _ _) -> Universal.eq n m


-- A segment's length. One with no last slot has none: asking for it is a bug.
Seg.size : Seg a -> Nat
Seg.size = cases
  Seg (Some n) _ _ -> n
  Seg None _ _ -> bug "a segment with no last slot has no size"

-- The slots, in path order.
Loop.slots : Loop d a -> [Optional a]
Loop.slots = cases
  Loop.Scalar o -> [o]
  Loop.Nest n ->
    List.flatMap (cases
      Some s -> Seg.toList s
      None   -> []) (Loop.slots n)

-- f applied to every slot of the deepest level.
Loop.mapSlots : (Optional a -> Optional b) -> Loop d a -> Loop d b
Loop.mapSlots f = cases
  Loop.Scalar o -> Loop.Scalar (f o)
  Loop.Nest n   -> Loop.Nest (Loop.mapSlots (Optional.map (Seg.map f)) n)

-- The scalar space's one slot. Only Scalar makes a Loop Scalar.
Loop.scalarSlot : Loop Scalar a -> Optional a
Loop.scalarSlot = cases Loop.Scalar o -> o

-- A nested space's parent, whose slots are its segments. Only Nest makes a Loop (Nest d).
Loop.parent : Loop (Nest d) a -> Loop d (Seg a)
Loop.parent = cases Loop.Nest p -> p

-- Two loops' slots, slot by slot, three ways. They differ only where two segments under
-- one parent slot have different lengths, so loops in the same space give the same slots
-- each way (with f's gaps).

-- The intersection: at each level, a parent gap where either has one, and a segment the
-- length of the shorter.
Loop.zipSlots : (Optional a -> Optional b -> Optional c) -> Loop d a -> Loop d b -> Loop d c
Loop.zipSlots f m n = match m with
  Loop.Scalar o -> Loop.Scalar (f o (Loop.scalarSlot n))
  Loop.Nest p   -> Loop.Nest (Loop.zipSlots (Optional.map2 (Seg.zipWith f)) p (Loop.parent n))

-- The union: at each level, a parent gap only where both have one, and a segment the
-- length of the longer; under one side's parent gap, the other side's segment, with gaps
-- for the first. f gives a gap for two gaps.
Loop.alignSlots : (Optional a -> Optional b -> Optional c) -> Loop d a -> Loop d b -> Loop d c
Loop.alignSlots f m n = match m with
  Loop.Scalar o -> Loop.Scalar (f o (Loop.scalarSlot n))
  Loop.Nest p   ->
    segs s t = match (s, t) with
      (Some s, Some t) -> Some (Seg.alignWith f s t)
      (Some s, None)   -> Some (Seg.map (x -> f x None) s)
      (None, Some t)   -> Some (Seg.map (y -> f None y) t)
      (None, None)     -> None
    Loop.Nest (Loop.alignSlots segs p (Loop.parent n))

-- The exact intersection: at each level, a parent gap where either has one or where the
-- two segments' lengths differ; elsewhere the segments line up exactly.
Loop.exactSlots : (Optional a -> Optional b -> Optional c) -> Loop d a -> Loop d b -> Loop d c
Loop.exactSlots f m n = match m with
  Loop.Scalar o -> Loop.Scalar (f o (Loop.scalarSlot n))
  Loop.Nest p   ->
    segs s t = match (s, t) with
      (Some s, Some t) | Seg.sameLength s t -> Some (Seg.zipWith f s t)
      _ -> None
    Loop.Nest (Loop.exactSlots segs p (Loop.parent n))

-- The shape, level by level below the scalar: the size of each segment, None for a parent
-- gap. Gaps in the deepest level are slots, so they are not part of it.
Loop.shape : Loop d a -> [[Optional Nat]]
Loop.shape = cases
  Loop.Scalar _ -> []
  Loop.Nest p   -> Loop.shape p :+ List.map (Optional.map Seg.size) (Loop.slots p)

Loop.depth : Loop d a -> Nat
Loop.depth = cases
  Loop.Scalar _ -> 0
  Loop.Nest p   -> Nat.increment (Loop.depth p)

-- f applied to each segment of the deepest level; the scalar's one slot is a segment of one.
Loop.mapSegments : (Seg a -> Seg b) -> Loop d a -> Loop d b
Loop.mapSegments f = cases
  Loop.Scalar o -> Loop.Scalar (Optional.flatten (List.head (Seg.toList (f (Seg.sized 1 (_ -> o))))))
  Loop.Nest p   -> Loop.Nest (Loop.mapSlots (Optional.map f) p)

-- A read or write of an array, whose failure (an index out of bounds) is a bug.
orBug : '{g, Exception} a ->{g} a
orBug f = handle f() with cases
  { a } -> a
  { Exception.raise e -> _ } -> bug e

-- The same slots, computed once: each level's slots go into an array, and the segment
-- reads them back. For an operation that examines a level more than once.
Seg.materialize : Seg a -> Seg a
Seg.materialize s =
  xs = Seg.toList s
  n = List.size xs
  arr = data.Array.fromList xs
  match s with
    Seg len ended _ -> Seg len ended (i -> if Nat.lt i n then orBug do data.Array.read arr i else None)

Loop.materialize : Loop d a -> Loop d a
Loop.materialize = cases
  Loop.Scalar o -> Loop.Scalar o
  Loop.Nest p   -> Loop.Nest (Loop.materialize (Loop.mapSlots (Optional.map Seg.materialize) p))
```

**`scalar`** is a loop of one slot, in the scalar space:

```unison
-- A loop of one slot, in the scalar space.
Loop.scalar : a -> Loop Scalar a
Loop.scalar x = Loop.Scalar (Some x)
```

**`expand`** nests. It puts a segment of `L` slots under each slot holding a length `L`, and
none under a gap, so a path `p` gains the paths `p :+ 0`, ..., `p :+ (L - 1)`, and the
depth goes up by one. Each new slot holds its index in its segment. `range n` is `expand` of
a scalar holding `n`; the example above is `expand` of a `range 3` holding 1, 4 and 2. Which
paths it makes depends on the lengths, so on what the loop read:

```unison
rangeSeg : Nat -> Seg Nat
rangeSeg n = Seg.sized n (i -> if Nat.lt i n then Some i else None)

-- A segment under each slot holding a length, none under a gap.
Loop.expand : Loop d Nat -> Loop (Nest d) Nat
Loop.expand l = Loop.Nest (Loop.mapSlots (Optional.map rangeSeg) l)

-- 0, 1, 2 and on: one segment with no last slot, which hasn't ended by any slot.
Loop.nats : Loop (Nest Scalar) Nat
Loop.nats = Loop.Nest (Loop.Scalar (Some (Seg None (_ -> false) (i -> Some i))))
```

**`map`, `filter` and `read`** change each slot of the deepest level. `filter` makes gaps
rather than removing slots, so a value never changes path. `read` reads an immutable array;
to read a mutable one, `unsafeFreeze` it (see [Reads and writes](#reads-and-writes)):

```unison
Loop.map : (a -> b) -> Loop d a -> Loop d b
Loop.map f = Loop.mapSlots (Optional.map f)

Loop.filter : (a -> Boolean) -> Loop d a -> Loop d a
Loop.filter keep = Loop.mapSlots (Optional.filter keep)

-- To read a mutable array without copying it, unsafeFreeze it: the run reads it before any
-- of its writes, so a loop may read the array a sink writes.
Loop.read : data.Array a -> Loop d Nat -> Loop d a
Loop.read xs = Loop.mapSlots (Optional.map (i -> orBug do data.Array.read xs i))

-- Each value's place in a sorted array: the binary search of numeric.md's search.indices
-- over the whole array, which on a sorted array gives how many of its elements are before
-- the value. `before` is the array's order. (The runtime's Loop.searchSorted takes no
-- order: it uses the sort's order of the array's elements, in which -0.0 is before +0.0
-- and every NaN is equal and last.)
Loop.searchSortedBy : (a -> a -> Boolean) -> data.Array a -> Loop d a -> Loop d Nat
Loop.searchSortedBy before sorted =
  place q =
    go lo m =
      if Nat.eq m 0 then lo
      else
        h = m Nat./ 2
        if before (orBug do data.Array.read sorted (lo Nat.+ h)) q then go (lo Nat.+ h Nat.+ 1) (Nat.drop m (h Nat.+ 1)) else go lo h
    go 0 (data.Array.size sorted)
  Loop.mapSlots (Optional.map place)
```

**Combining two loops.** Two loops of one depth combine slot by slot in one of three ways.
Matching one side's slots fixes the depth of both, so `Loop.scalarSlot` and `Loop.parent`
take the other apart with no case for a mismatch: the type rules out combining loops of
different depths, which has no meaning. Their shapes may differ, and the three ways differ
only there, where two segments under one parent slot have different lengths. For loops in
the same space they agree (see [Combining spaces](#combining-spaces)).

- **`zipWith`** is the intersection: a value where both sides have one, and at each level
  a parent gap where either has one and the shorter of two segments. Zipping with
  `Loop.nats`, which has no last slot, numbers the other's slots, and a filter's gaps drop
  the other side's values the same way.
- **`alignWith`** is the union: a value where either side has one, and at each level a
  parent gap only where both have one and the longer of two segments, the shorter side
  being gaps past its end. It takes three functions, the cases of a `These`: a value on
  the left only, on the right only, and on both.
- **`zipExactWith`** is the intersection where the shapes match: where two segments'
  lengths differ, a gap in their parent slot, so no segment there. At a root the one
  parent is the scalar slot, so a difference leaves no slots at all; in a nested space it
  drops only the rows that differ. A `reduce` back to the parent gives a gap for each
  dropped row, which `alignWith` against the parent's loop can fill; at a root,
  `Loop.runOptional` gives `None`.

```unison
-- Two loops, slot by slot, where both have them: a gap where either has one, and at each
-- level the shorter segment. Zipping with Loop.nats, which has no last slot, numbers the
-- other's slots.
Loop.zipWith : (a -> b -> c) -> Loop d a -> Loop d b -> Loop d c
Loop.zipWith f = Loop.zipSlots (Optional.map2 f)

-- Two loops, slot by slot, where either has them: at each level the longer segment, and a
-- gap only where both have one. A slot with a value on one side only goes to left or
-- right, and one with values on both to both: the three cases of These.
Loop.alignWith : (a -> c) -> (b -> c) -> (a -> b -> c) -> Loop d a -> Loop d b -> Loop d c
Loop.alignWith left right both = Loop.alignSlots cases
  Some x, Some y -> Some (both x y)
  Some x, None   -> Some (left x)
  None, Some y   -> Some (right y)
  None, None     -> None

-- As zipWith, but where two segments under one parent slot have different lengths, a gap
-- in that parent slot: no segment. At a root, whose one parent is the scalar slot, a
-- difference leaves no slots at all; in a nested space it drops only the rows that differ.
-- A reduce gives a gap for each dropped row, which alignWith can fill.
Loop.zipExactWith : (a -> b -> c) -> Loop d a -> Loop d b -> Loop d c
Loop.zipExactWith f = Loop.exactSlots (Optional.map2 f)
```

**`orElse`** keeps what either side has: the first's slot where it holds a value, the
second's otherwise, and a gap only where both have one. A zip would lose a slot where either
side has a gap; this is the merge of two branches, each a filter of the same loop, as for a
`match` (see [sums](#derived-operations) below), and with a constant it fills gaps (`fill`).
It is an `alignWith`:

```unison
-- The first's slot where it holds a value, else the second's; a gap only where both have
-- one. Two complementary filters of one loop merge back into it.
Loop.orElse : Loop d a -> Loop d a -> Loop d a
Loop.orElse = Loop.alignWith (x -> x) (y -> y) (x _ -> x)
```

**`somes`** turns `None`s into gaps: a slot holding `Some x` holds `x`, one holding `None`
is a gap. `map Some` goes the other way, so a `Loop d (Optional a)` and a gappy `Loop d a`
say the same thing, but only this direction needs the basis: without it, taking the values
out of a filter of `isSome` needs an `a` for the `None`s it never sees. Compiled, a sum's tag
is a word beside its fields and a gap is a mask bit beside its value, so `somes` turns the
tag into the mask, and costs nothing:

```unison
-- A slot holding Some x holds x; one holding None is a gap. The other way, map Some, turns
-- gaps into Nones only where there are slots to hold them, so it is not derived: a gap needs
-- no value of a.
Loop.somes : Loop d (Optional a) -> Loop d a
Loop.somes = Loop.mapSlots Optional.flatten
```

**`broadcast`** gives each slot of a nested space its parent's slot, with a gap where either
has one. The child's segments are the slots of a space of the parent's depth, so the two are
zipped:

```unison
-- Each child slot gets its parent's slot; a gap where either has one.
Loop.broadcast : Loop d a -> Loop (Nest d) b -> Loop (Nest d) a
Loop.broadcast a c =
  spread x = Optional.map (Seg.map (y -> Optional.map2 (v _ -> v) x y))
  Loop.Nest (Loop.zipSlots spread a (Loop.parent c))
```

**`spread`** gives every slot of a loop of any depth the scalar's value. The scalar space is
above every space, so there is nothing to check. With `reduce` it expresses a value computed
from a whole loop and used back in it, such as subtracting the mean:

```unison
-- Every slot of a loop of any depth gets the scalar's slot; a gap where either has one.
-- The scalar space is above every space, so there is nothing to check.
Loop.spread : Loop Scalar a -> Loop d b -> Loop d a
Loop.spread v t =
  x = Loop.scalarSlot v
  Loop.mapSlots (y -> Optional.map2 (a _ -> a) x y) t
```

**`reduce`** combines each segment of the deepest level into its parent's slot: in
`reduce`'s order with `z` in the gaps, `z` for an empty segment, and a gap for a parent
gap. Reducing a root gives a scalar:

```unison
-- Each segment combined into the parent's slot: in reduce's order with z in the gaps,
-- z for an empty segment, a gap for a parent gap.
Loop.reduce : a -> (a -> a -> a) -> Loop (Nest d) a -> Loop d a
Loop.reduce z f l =
  group seg = reduceList z f (List.map (Optional.getOrElse z) (Seg.toList seg))
  Loop.mapSlots (Optional.map group) (Loop.parent l)
```

**`fold`** folds each segment left, in path order, from `z`, skipping gaps; a parent gap
gives a gap. Unlike `reduce`, its accumulator can be of another type and its order is
serial, so it gives `convolve`'s and `foldLeft`'s bits. It is serial within a segment and
parallel across segments:

```unison
-- Each segment folded left, in path order, from z, skipping gaps; a parent gap gives a
-- gap.
Loop.fold : b -> (b -> a -> b) -> Loop (Nest d) a -> Loop d b
Loop.fold z f l =
  fold seg = List.foldLeft (acc -> cases
    Some x -> f acc x
    None   -> acc) z (Seg.toList seg)
  Loop.mapSlots (Optional.map fold) (Loop.parent l)
```

A loop can end before its segment does. `takeThrough` keeps each segment's slots up to
the first that passes a test, and that one; the slots after it are gaps:

```unison
-- Each segment up to its first slot that passes p, and that slot; the slots after it are
-- gaps. (The runtime may leave those slots out: nothing that reads them can tell.)
Loop.takeThrough : (a -> Boolean) -> Loop d a -> Loop d a
Loop.takeThrough p =
  cutSeg : Seg a -> Seg a
  cutSeg = cases
    Seg None ended f ->
      -- whether a slot before slot i passes p
      passed i =
        go j =
          if Nat.gteq j i then false
          else match f j with
            Some x | p x -> true
            _ -> go (Nat.increment j)
        go 0
      -- a segment with no last slot has ended once a slot has passed
      Seg None (i -> ended i || passed i) (i -> if passed i then None else f i)
    s ->
      step = cases
        (true, out), _ -> (true, out :+ None)
        (_, out), Some x -> (p x, out :+ Some x)
        (_, out), None -> (false, out :+ None)
      (_, kept) = List.foldLeft step (false, []) (Seg.toList s)
      Seg.sized (Seg.size s) (j -> Optional.flatten (List.at j kept))
  Loop.mapSegments cutSeg
```

That is its whole meaning, and a running flag and a `filter` could say it. What it adds is
that the runtime may stop: the slots after the first that passes need not be worked out,
by anything in the loop: what feeds the cut loop, and what folds, collects or stores it.
Since a loop's functions are pure, the only way to tell is a slot after the end that
would have failed (a read out of bounds, say): whether that failure is raised is
unspecified. The rest is written with it:

```unison
Loop.takeWhile p l        = Loop.filter p (Loop.takeThrough (x -> not (p x)) l)
Loop.find p l             = Loop.fold None (_ x -> Some x) (Loop.filter p (Loop.takeThrough p l))
Loop.foldUntil z done f l = Loop.fold z (_ acc -> acc) (Loop.takeThrough done (Loop.scanLeft z f l))
```

A cut is also what lets a loop have no length up front. **`Loop.nats`** is the loop of 0, 1,
2 and on: one segment, under the scalar, with no last slot.

```unison
-- 0, 1, 2 and on: one segment with no last slot, which hasn't ended by any slot.
Loop.nats : Loop (Nest Scalar) Nat
Loop.nats = Loop.Nest (Loop.Scalar (Some (Seg None (_ -> false) (i -> Some i))))
```

This is why a segment says whether it has *ended* by a slot, beside its length. A segment
of a length has ended by its length, and nothing changes that. A segment with no last
slot starts out never ended, and the operations carry its end along as they carry its
slots:

- `takeThrough p` makes it ended by every slot after the first that passes `p`;
- `map`, `filter`, `somes`, `read`, `scan`, `scanLeft`, `broadcast` and `spread` give a gap
  for a gap, so the result has ended where their loop had; a `zipWith` or `zipExactWith`
  gives a gap where either slot is one, so it has ended where either loop had; an
  `alignWith` or `orElse` only where both had;
- `Loop.index` holds a number at every slot, so it never ends.

What consumes a segment (`reduce`, `fold`, `collect`, `collectBoxed`, `scatterWith`) reads
the slots before its length; of a segment with no last slot it reads the slots before its
end, one after another, and so doesn't finish if the segment never ends: because nothing
cut it, or because the cut's test never passes, which no one can know in advance. (Where
nothing cut it, the runtime raises a failure instead of going on for ever: that much can
be seen before the run.) A run is not worked out further than that. `Loop.fold 0 (+) (Loop.filter (x -> x < 10)
Loop.nats)` has ten values to add, and still doesn't finish: the filtered loop never ends,
though all its slots from 10 on are gaps. `into` writes by slot number and gives the
number of slots, which a segment with no last slot doesn't have.

Nothing past the end is worked out, so a slot there can't fail: a search of an array by
`Loop.read arr Loop.nats` raises only if it runs off the array's end.

An unfold is then a `scanLeft` of a state over `Loop.nats`, cut where the step function
gives `None`:

```unison
-- The values step gives from s0 on, until it gives None: a running state over Loop.nats,
-- cut at the first None.
Loop.unfold : s -> (s -> Optional (a, s)) -> Loop (Nest Scalar) a
Loop.unfold s0 step =
  next = cases
    (_, Some s), _ -> match step s with
      Some (a, s') -> (Some a, Some s')
      None -> (None, None)
    (_, None), _ -> (None, None)
  ended = cases
    (_, None) -> true
    _ -> false
  Loop.somes (Loop.map at1 (Loop.takeThrough ended (Loop.scanLeft (None, Some s0) next Loop.nats)))
```

**`scan`** gives each slot of a segment its running value, in `scan`'s order, and leaves a
gap a gap:

```unison
-- Within each segment, in scan's order.
Loop.scan : a -> (a -> a -> a) -> Loop d a -> Loop d a
Loop.scan z f =
  scanSeg : Seg a -> Seg a
  scanSeg = cases
    Seg None ended h ->
      -- each slot from the slots up to it, in scan's order over whole blocks of 8 (the
      -- slots after it in its block as z, which the order doesn't combine into it)
      at j =
        use Nat + * / <=
        xs = List.map (i -> if i <= j then Optional.getOrElse z (h i) else z) (List.range 0 ((j / 8 + 1) * 8))
        List.unsafeAt j (scanList z f xs)
      Seg None ended (j -> Optional.map (_ -> at j) (h j))
    s0 ->
      -- the segment is read for the sums and again for its gaps
      s = Seg.materialize s0
      sums = scanList z f (List.map (Optional.getOrElse z) (Seg.toList s))
      match s with
        Seg k ended h -> Seg k ended (j -> Optional.map (_ -> List.unsafeAt j sums) (h j))
  Loop.mapSegments scanSeg
```

**`scanLeft`** gives each slot of a segment its running fold, left to right from `z`, with
an accumulator of any type; a gap gives a gap and passes the accumulator on. It is to
`scan` what `fold` is to `reduce`: serial within a segment, parallel across segments, for
recurrences whose step is not associative:

```unison
-- Each segment's running fold, left to right from z, one result per slot; a gap gives a
-- gap and passes the accumulator on. Serial within a segment, parallel across segments.
Loop.scanLeft : b -> (b -> a -> b) -> Loop d a -> Loop d b
Loop.scanLeft z f =
  scanSeg : Seg a -> Seg b
  scanSeg = cases
    Seg None ended h ->
      -- each slot from the slots up to it
      upTo j = List.foldLeft (acc -> cases
        Some x -> f acc x
        None   -> acc) z (List.map h (List.range 0 (Nat.increment j)))
      Seg None ended (j -> Optional.map (_ -> upTo j) (h j))
    s ->
      step = cases
        (acc, out), Some x ->
          acc' = f acc x
          (acc', out :+ Some acc')
        (acc, out), None -> (acc, out :+ None)
      (_, outs) = List.foldLeft step (z, []) (Seg.toList s)
      Seg.sized (Seg.size s) (j -> Optional.flatten (List.at j outs))
  Loop.mapSegments scanSeg
```

**`index`** gives each slot its index in its segment, gaps included, so it does not depend
on which slots are gaps. It is what the [indexed operations](#the-array-operations) zip
with:

```unison
-- Each slot's index in its segment, gaps included.
Loop.index : Loop d a -> Loop d Nat
Loop.index = Loop.mapSegments (cases
  Seg (Some n) _ _ -> Seg.sized n (i -> Some i)
  -- (every slot holds its number, so a segment with no last slot never ends)
  Seg None _ _ -> Seg None (_ -> false) (i -> Some i))
```

### Results and sinks

**`collectBoxed`** makes a new boxed array of the occupied slots, in order, and
**`runOptional`** gives the scalar's value, or `None` where it is a gap. An empty result
is an ordinary outcome (a `zipExactWith` of roots of different lengths, a `filter` of a
scalar), so it is in the type, and a run raises only for a bug: an index out of bounds, a
builtin failing in a function, a loop with no last slot read as a whole. **`run`** is
derived: the value, raising if there is none. Both builtins are pure, and so `run` is too:

```unison
Loop.collectBoxed : Loop d a -> Loop Scalar (data.Array a)
Loop.collectBoxed l = Loop.Scalar (Some (data.Array.fromList (List.somes (Loop.slots l))))

-- The scalar's value, or None if it is a gap: a reduce of a parent gap, such as a
-- zipExactWith of two roots of different lengths gives.
Loop.runOptional : Loop Scalar r -> Optional r
Loop.runOptional l = Loop.scalarSlot l

-- Derived: the scalar's value, which must not be a gap (the runtime raises).
Loop.run : Loop Scalar r -> r
Loop.run l = match Loop.runOptional l with
  Some r -> r
  None   -> bug "run: the result is empty"
```

**Sinks** write a loop's results into existing arrays. A sink has an ability, the arrays',
and gives a value; sinks combine applicatively, with `map2`, so several outputs (writes,
scatters, new arrays, and loops' values through `value`) are one run, and one walk. Running
a sink makes the writes in the order the sinks were combined. Every read sees the arrays as
they were before the run: here because a loop reads immutable arrays, in the runtime
because every read happens before the run's first write. `map`'s and `map2`'s functions run
once, on the results, after the walk; they may raise, and have no other effect (effects on
the results can follow the run). `valueOptional` gives a loop's result as an `Optional`,
and `value`, derived from it by `map`, raises where it is empty.

```unison
-- Sinks: a loop's results written into arrays of g. Sinks combine applicatively, so a run
-- of several is one pass. Running one makes the writes in the order the sinks were
-- combined and gives the result. A loop reads only immutable arrays (here; in the runtime,
-- every read happens before the run's first write), so every read sees the arrays as they
-- were before the run. A write out of bounds is a bug.
type Loop.Sink g r = Sink ('{g} r)

Loop.Sink.pure : r -> Loop.Sink g r
Loop.Sink.pure r = Loop.Sink.Sink do r

-- A loop's result, written nowhere: None if it is a gap.
Loop.Sink.valueOptional : Loop Scalar r -> Loop.Sink g (Optional r)
Loop.Sink.valueOptional l = Loop.Sink.Sink do Loop.runOptional l

-- Derived: a loop's result, which must not be a gap (the runtime raises).
Loop.Sink.value : Loop Scalar r -> Loop.Sink g r
Loop.Sink.value l =
  present = cases
    Some r -> r
    None   -> bug "Sink.value: the result is empty"
  Loop.Sink.map present (Loop.Sink.valueOptional l)

-- map's and map2's functions run once, on the results, after the walk; in the runtime they
-- may raise (here, bug), which is how value is derived.
Loop.Sink.map : (a ->{} b) -> Loop.Sink g a -> Loop.Sink g b
Loop.Sink.map f s = Loop.Sink.Sink do f (Loop.Sink.run s)

Loop.Sink.map2 : (a ->{} b ->{} c) -> Loop.Sink g a -> Loop.Sink g b -> Loop.Sink g c
Loop.Sink.map2 f s t =
  Loop.Sink.Sink do
    x = Loop.Sink.run s
    f x (Loop.Sink.run t)
```

**`into`** puts the slot at rank `i` in `dst[off + i]`, leaves the destination alone at a
gap, and gives the number of slots. In the runtime, for a scalar or a root, whose length is
known before the loop, the bounds are checked before anything is written; from a nested
space, writes stop where they fail (see [Lengths and bounds](#lengths-and-bounds)):

```unison
-- The slot at rank i goes to dst[off + i]; a gap leaves it alone. Gives the number of
-- slots.
Loop.Sink.into : mutable.Array g a -> Nat -> Loop d a -> Loop.Sink g Nat
Loop.Sink.into dst off l =
  Loop.Sink.Sink do
    -- (a loop with no last slot has no number of slots: its segment's size is a bug)
    _ = Loop.shape l
    slots = Loop.slots l
    go i = cases
      [] -> ()
      o +: rest ->
        match o with
          Some x -> orBug do mutable.Array.write dst (off Nat.+ i) x
          None   -> ()
        go (Nat.increment i) rest
    go 0 slots
    List.size slots
```

**`scatterWith`** combines each value into the element at the index beside it,
`dst[i] = f dst[i] v`, in path order, so values that land on one index combine in that
order (a histogram is `scatterWith (Nat.+)`), as for `numeric.md`'s `scatterWith`. The
runtime checks every index before anything is written; the elements of `dst` are read as
the writes happen. **`scatter`** is the case
that keeps the value, so a later duplicate wins:

```unison
-- dst[i] = f dst[i] v for each path where the indices hold i and the values hold v, in path
-- order, so values that land on one index combine in that order.
Loop.Sink.scatterWith : (a ->{} b ->{} a) -> mutable.Array g a -> Loop d Nat -> Loop d b -> Loop.Sink g ()
Loop.Sink.scatterWith f dst idx vals =
  Loop.Sink.Sink do
    pairs = List.somes (Loop.slots (Loop.zipWith Tuple.pair idx vals))
    go ps = match ps with
      [] -> ()
      (i, v) +: rest ->
        orBug do mutable.Array.write dst i (f (mutable.Array.read dst i) v)
        go rest
    go pairs

-- dst[i] = v: a later duplicate wins.
Loop.Sink.scatter : mutable.Array g a -> Loop d Nat -> Loop d a -> Loop.Sink g ()
Loop.Sink.scatter dst idx vals = Loop.Sink.scatterWith (_ v -> v) dst idx vals
```

**`collect`** makes a new array of the occupied slots, in order. The array is new, so
making it is not one of the run's writes. It takes one of the four constructors, which is
the evidence that the elements are primitive, and allocating is an effect, which a sink
has. Without it, a caller would need the number of occupied slots before the run (a count
first, two walks) or an upper bound and a copy:

```unison
-- A new array of the occupied slots, in order; new is one of the four constructors, which
-- is also the evidence that a is primitive.
Loop.Sink.collect : (Nat ->{g} mutable.Array g a) -> Loop d a -> Loop.Sink g (mutable.Array g a)
Loop.Sink.collect new l =
  Loop.Sink.Sink do
    xs = List.somes (Loop.slots l)
    arr = new (List.size xs)
    go i = cases
      [] -> ()
      x +: rest ->
        orBug do mutable.Array.write arr i x
        go (Nat.increment i) rest
    go 0 xs
    arr
```

**`run`** runs a sink:

```unison
Loop.Sink.run : Loop.Sink g r ->{g} r
Loop.Sink.run = cases Loop.Sink.Sink s -> s()
```

The definitions leave out one rule: two `into`s in one run whose destinations overlap raise
(see [Reads and writes](#reads-and-writes)).

### Running

Running a loop walks its slots in path order: a nested loop, one level for each level of
the slots. Nothing is materialized before that. A segment holds a function, so a loop built
from twenty operations is one structure whose functions compose, and running it is one walk,
which is the fusion. The compiler's work is inlining those functions into the walk and
running it on eight consecutive paths at once.

- **A value spread back into the loop it came from** (`centered`, below) needs it finished
  first, so that run takes two walks: one to the reduction, one after. The runtime splits
  the graph there; the meaning is the same.
- **Sharing does not show** in these definitions: a loop used twice is run twice against
  the same arrays, so it gives the same slots.

### Combining spaces

Two loops are in the same space when their shapes are equal (`Loop.shape`, above): the
size of each segment, level by level, and where the parent gaps are. Their depths are
already equal, by their types, and every scalar space is the same. Equality is by shape,
however the loops were computed: two `range n` loops line up, and `expand (map (x -> x)
lengths)` lines up with `expand lengths`. A parent gap and an empty segment are different
shapes, which is how `reduce` gives a gap for one and `z` for the other.

Loops in different spaces combine too. `zipWith` takes the shorter of two segments,
`alignWith` the longer, and `zipExactWith` neither, leaving a parent gap
([Combining two loops](#the-operations)). This is the same rule a filter already follows:
its gaps drop the other side's values in a zip, and nothing raises. A program that wants
its spaces to match says so with `zipExactWith`, and finds out where they don't from the
gaps it leaves.

Rows of lengths 2, 1 and 3 against rows of 2, 2 and 3, combined by `Nat.+` (`alignWith`'s
right side alone times 10), each slot holding its index in its row; only the middle row
differs (from the reference's examples):

```
a                    = [0, 1] [0]        [0, 1, 2]
b                    = [0, 1] [0, 1]     [0, 1, 2]
zipWith (+) a b      = [0, 2] [0]        [0, 2, 4]
alignWith ... a b    = [0, 2] [0, 10]    [0, 2, 4]
zipExactWith (+) a b = [0, 2] (gap)      [0, 2, 4]
  reduce 0 (+)       =  2      gap        6
  then alignWith against range 3, a gap becoming 999
                     =  2      999        6
```

At a root, `zipExactWith (+) (range 3) (range 4)` has no slots, and its `reduce` is a gap
where `range 3` against itself gives 6.

In the same space the three agree, and that is the case the runtime makes fast: it compares
the subgraphs that compute the lengths first (their shapes and arguments), and compares the
lengths themselves, during the loop, only where those differ. Where they turn out to differ,
the two sides no longer share one flat position in a nested space: each side reads at its
own offset in each segment, as a gather does, which is slower and needed only there.

> **The runtime doesn't do this yet** (2026-12-06): combining loops whose shapes differ raises
> `different spaces`, as it did before this was decided, and there is no `alignWith` or
> `zipExactWith`. `orElse` is still the runtime's own builtin. See
> [loops-plan.md](numerics/loops-plan.md), Decisions.

## The basis

```unison
builtin type Loop d a       -- a slot at each path of a space of depth d: an `a`, or a gap
builtin type Scalar         -- the depth of the scalar space (a phantom type)
builtin type Nest d         -- one level below a space of depth d
builtin type Loop.Sink g r  -- a loop's results written into arrays of g, giving r

Loop.scalar : a -> Loop Scalar a
              -- one slot
Loop.nats   : Loop (Nest Scalar) Nat
              -- 0, 1, 2 and on, with no last slot: read only through a takeThrough
Loop.expand : Loop d Nat -> Loop (Nest d) Nat
              -- a segment of L slots under each slot holding L, none under a gap; each
              -- slot holds its index in its segment
Loop.index  : Loop d a -> Loop d Nat
              -- each slot's index in its segment, gaps included

-- Reading arrays
Loop.read : PrimitiveArray a -> Loop d Nat -> Loop d a
            -- a slot holding i becomes src[i] (a gather)
Loop.searchSorted : PrimitiveArray a -> Loop d a -> Loop d Nat
            -- a slot holding q becomes q's place in the sorted array: how many of its
            -- elements are before q in the sort's order (numeric.md's search.indices,
            -- over the whole array). With scatterWith (Nat.+) that is a histogram over
            -- any bin edges, in one pass; with read, a lookup in a table of breakpoints

-- Within a space
Loop.map     : (a -> b) -> Loop d a -> Loop d b
Loop.zipWith : (a -> b -> c) -> Loop d a -> Loop d b -> Loop d c
               -- where both have values; the shorter of two segments
Loop.alignWith : (a -> c) -> (b -> c) -> (a -> b -> c) -> Loop d a -> Loop d b -> Loop d c
               -- where either has values; the longer of two segments
Loop.zipExactWith : (a -> b -> c) -> Loop d a -> Loop d b -> Loop d c
               -- as zipWith, with a parent gap where two segments' lengths differ
Loop.filter  : (a -> Boolean) -> Loop d a -> Loop d a
               -- makes gaps
Loop.somes   : Loop d (Optional a) -> Loop d a
               -- a None becomes a gap
Loop.scan    : a -> (a -> a -> a) -> Loop d a -> Loop d a
               -- inclusive, within each segment, in scan's order
Loop.scanLeft : b -> (b -> a -> b) -> Loop d a -> Loop d b
               -- each segment's running fold, left to right

-- Between levels
Loop.broadcast : Loop d a -> Loop (Nest d) b -> Loop (Nest d) a
                 -- each child slot gets its parent's
Loop.spread    : Loop Scalar a -> Loop d b -> Loop d a
                 -- every slot gets the scalar's
Loop.takeThrough : (a -> Boolean) -> Loop d a -> Loop d a
                 -- each segment up to its first slot that passes, and that slot
Loop.reduce    : a -> (a -> a -> a) -> Loop (Nest d) a -> Loop d a
                 -- each segment combined into its parent's slot, in reduce's order
Loop.fold      : b -> (b -> a -> b) -> Loop (Nest d) a -> Loop d b
                 -- each segment folded left into its parent's slot

-- Results
Loop.collectBoxed : Loop d a -> Loop Scalar (ImmutableArray a)
Loop.runOptional  : Loop Scalar r ->{Exception} Optional r
                    -- None where the result is a gap; Exception only for a bug

-- Sinks: writes into existing arrays, combined applicatively, run once
Loop.Sink.into        : MPA g a -> Nat -> Loop d a -> Loop.Sink g Nat
                        -- the slot at rank i goes to dst[off + i]; gives the number of slots
Loop.Sink.scatterWith : (a -> b -> a) -> MPA g a -> Loop d Nat -> Loop d b -> Loop.Sink g ()
                        -- dst[i] = f dst[i] v at each path, in path order; indices checked first
Loop.Sink.collect     : (Nat ->{g} MPA g a) -> Loop d a -> Loop.Sink g (MPA g a)
                        -- a new array of the occupied slots, in order; the argument is one of
                        -- the constructors, e.g. MPA.Floats.Scope.new
Loop.Sink.valueOptional : Loop Scalar r -> Loop.Sink g (Optional r)
Loop.Sink.pure        : r -> Loop.Sink g r
Loop.Sink.map         : (a ->{Exception} b) -> Loop.Sink g a -> Loop.Sink g b
Loop.Sink.map2        : (a ->{Exception} b ->{Exception} c) -> Loop.Sink g a -> Loop.Sink g b -> Loop.Sink g c
                        -- the functions run once, on the results; they may raise
Loop.Sink.run         : Loop.Sink g r ->{g, Exception} r

-- Derived
Loop.orElse     : Loop d a -> Loop d a -> Loop d a
Loop.orElse = Loop.alignWith (x -> x) (y -> y) (x _ -> x)
                  -- the first's slot where it has a value, else the second's
Loop.run        : Loop Scalar r ->{Exception} r
Loop.run l = match Loop.runOptional l with
  Some r -> r
  None   -> Exception.raise (failure "Loop.run: the result is empty" l)
Loop.Sink.value : Loop Scalar r -> Loop.Sink g r
Loop.Sink.value l = Loop.Sink.map (cases
    Some r -> r
    None   -> Exception.raise (failure "Loop.Sink.value: the result is empty" ())) (Loop.Sink.valueOptional l)
```

Twenty-one operations on loops and eight on sinks, and two types, with `orElse`, `run` and
`Sink.value` derived from them. Six look at more than one path (`expand`, `reduce`,
`fold`, `scan`, `scanLeft`, `index`) and two connect levels (`broadcast`, `spread`). `range` is derived:
`expand (scalar n)`.

- **What each operation means** is defined in [The operations](#the-operations), gaps and
  orders included. In short, a gap stays a gap through `map`, `filter`, `read` and
  `somes` (which makes one of each `None`);
  `zipWith`, `zipExactWith`, `broadcast` and `spread` give a gap where either side has one,
  and `alignWith` and `orElse` only where both do; `expand` puts no
  segment under a gap; `scan` and `scanLeft` pass their accumulators past a gap; `reduce` gives `z` for an
  empty segment and a gap for a parent gap; `fold` skips gaps.
- **Orders:** `reduce` and `scan` combine each segment's slots in path order, with `z` in the
  gaps, in [`reduce`'s](numeric.md#the-order-of-reduce) and
  [`scan`'s](numeric.md#the-order-of-scan) orders. As for those, `z` should be an identity
  for `f`. `fold` and `scanLeft` are left to right. The order is by path, so it is the same however the loop
  is scheduled.
- **Lambdas are pure,** as in `numeric.md`, so nodes can be reordered and vectorized.
  Reading an array is a node, `read`, rather than something a lambda does, so the compiler
  sees every access; `scalar` and `expand` produce only values and indices.
- **Loops are pure, and writes are sinks.** A loop reads immutable arrays, so it has no
  ability, and `Loop.runOptional` is pure. Only a sink, which writes into existing arrays, has the
  arrays' ability.
- **A filtered reduction** combines over the loop's paths with `z` in the gaps, which
  vectorizes with one select per vector. There is no order over the occupied slots alone:
  `compact` puts each in a segment of its own, so reducing it only hands each value back up
  a level. An order over the survivors would need an operation that merges levels, which
  the basis does not have.
- **The depth parameter** turns depth mistakes into type errors: `reduce` of a scalar,
  `broadcast` between levels that are not parent and child, and `zipWith` of loops of
  different depths. It rules out no program that would run: each of those raises in an
  untyped version. A depth known only at run time still works by polymorphic recursion, as
  long as the result does not mention it (a recursive function that nests until a condition
  holds and ends in a result); a function returning a loop of run-time depth needs an
  existential, `(∀ e. Loop e a -> r) -> r`. Two loops of the same depth whose shapes differ
  are still a run-time error.
- **`zipWith` takes one space;** `broadcast` and `spread` are the only ways slots cross
  between levels, so replication is always visible in the code and zipping the wrong loop is
  an error rather than a silent broadcast. (A userland library could check spaces
  statically, the same way the `Scope` ability does.)
- **Element types:** `Loop d a` takes any `a`; what is compiled depends on it (see
  [What runs fast](#what-runs-fast)). `read`, `Sink.into` and `Sink.collect` need a
  packed array, so they take only the four primitives: `collect` takes the constructor
  because nothing else in the type could say so. Other types go to `collectBoxed`.

### `expand` and `reduce`

`expand` gives each slot of the new level its index in its segment:

```
lengths:          1    4          2
expand lengths:   0  | 0 1 2 3  | 0 1        -- 7 slots, one level down
segment:          0    1 1 1 1    2 2
```

The values alone (`[0, 0, 1, 2, 3, 0, 1]`) do not show the segments; the space does, and
`broadcast` and `reduce` use it. `reduce 0 (Nat.+) (expand lengths)` is `[0, 6, 1]`, back
one level up.

The usual pattern is a parent that describes a run of a flat array (where it starts and how
long it is), `expand` that walks the run, and `reduce` that summarizes it:

```unison
-- Sparse matrix times vector, the matrix in compressed sparse row form: row r's nonzeros
-- are vals[rowPtr[r]], ..., vals[rowPtr[r + 1] - 1], in columns cols[...].
Loop.csrTimes :
  data.Array Nat -> data.Array Float -> data.Array Nat -> data.Array Float -> Nat -> Loop (Nest Scalar) Float
Loop.csrTimes rowPtr vals cols x nrows =
  r = Loop.range nrows
  starts = Loop.read rowPtr r
  lengths = Loop.zipWith (Nat.-) (Loop.read rowPtr (Loop.map Nat.increment r)) starts
  js = Loop.expand lengths                                  -- the inner loop
  k = Loop.zipWith (Nat.+) (Loop.broadcast starts js) js
  prods = Loop.zipWith (Float.*) (Loop.read vals k) (Loop.read x (Loop.read cols k))
  Loop.reduce -0.0 (Float.+) prods                    -- back to rows

Loop.Sink.run (Loop.Sink.into out 0 (Loop.csrTimes rowPtr vals cols x nrows))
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

Nesting goes deeper by `expand` of a nested loop and `reduce` once per level.

## Derived operations

Most combinators one would want are a line or two over the basis, and need nothing of
their own from the compiler. These are in the [reference](numeric-loops.u), with examples:

```unison
-- A root space of n slots, slot [i] holding i: a segment of n under a scalar holding n.
Loop.range : Nat -> Loop (Nest Scalar) Nat
Loop.range n = Loop.expand (Loop.scalar n)

Loop.fromArray : data.Array a -> Nat -> Nat -> Loop (Nest Scalar) a
Loop.fromArray a off n = Loop.read a (Loop.map (i -> off Nat.+ i) (Loop.range n))

-- The occupied slots, one level down: a segment of one under each, none under a gap. They
-- are contiguous in path order, so written or collected they come out packed; each keeps
-- its parent's path, with index 0 in its segment.
Loop.compact : Loop d a -> Loop (Nest d) a
Loop.compact l = Loop.broadcast l (Loop.expand (Loop.map (_ -> 1) l))

-- Every gap in a segment holds z. A parent gap has no segment, so it stays a gap: index
-- holds a value at every slot of every segment.
Loop.fill : a -> Loop d a -> Loop d a
Loop.fill z l = Loop.orElse l (Loop.map (_ -> z) (Loop.index l))

-- Each slot k times.
Loop.replicate : Nat -> Loop d a -> Loop (Nest d) a
Loop.replicate k l = Loop.broadcast l (Loop.expand (Loop.map (_ -> k) l))

-- A segment of len x slots under each x, holding elem x j.
Loop.expandWith : (a -> Nat) -> (a -> Nat -> b) -> Loop d a -> Loop (Nest d) b
Loop.expandWith len elem l =
  js = Loop.expand (Loop.map len l)
  Loop.zipWith elem (Loop.broadcast l js) js

-- The pair is taken apart by the next node, so a compiled loop never builds it.
Loop.zipWith3 : (a -> b -> c -> e) -> Loop d a -> Loop d b -> Loop d c -> Loop d e
Loop.zipWith3 f a b c = Loop.zipWith (cases (x, y), z -> f x y z) (Loop.zipWith Tuple.pair a b) c

-- A three-point stencil over a[0], ..., a[n + 1].
Loop.stencil : data.Array Float -> Nat -> Loop (Nest Scalar) Float
Loop.stencil a n =
  i = Loop.range n
  at d = Loop.read a (Loop.map (j -> j Nat.+ d) i)
  Loop.zipWith3 (l c r -> l Float.+ 2.0 Float.* c Float.+ r) (at 0) (at 1) (at 2)

-- a[idx[off]], ..., a[idx[off + n - 1]]
Loop.gather : data.Array a -> data.Array Nat -> Nat -> Nat -> Loop (Nest Scalar) a
Loop.gather a idx off n = Loop.read a (Loop.fromArray idx off n)

-- The slots before index k (take) or from k on (drop) of each segment; the others become
-- gaps, so the loop stays in its space. A dropped loop is not shifted: its first value
-- keeps its path.
Loop.take : Nat -> Loop d a -> Loop d a
Loop.take k l = Loop.zipWith (x _ -> x) l (Loop.filter (i -> Nat.lt i k) (Loop.index l))

Loop.drop : Nat -> Loop d a -> Loop d a
Loop.drop k l = Loop.zipWith (x _ -> x) l (Loop.filter (i -> Nat.gteq i k) (Loop.index l))

-- The first k occupied slots of each segment: a running count of the occupied slots (scan
-- passes its accumulator over gaps), kept while it is at most k.
Loop.takeOccupied : Nat -> Loop d a -> Loop d a
Loop.takeOccupied k l =
  counts = Loop.scan 0 (Nat.+) (Loop.map (_ -> 1) l)
  Loop.zipWith (x _ -> x) l (Loop.filter (c -> Nat.lteq c k) counts)

-- numeric.md's convolve: output i is step folded over the taps, in kernel order, from z:
-- step (... (step z k[kOff] x[xOff + i]) ...) k[kOff + kLen - 1] x[xOff + i + kLen - 1].
Loop.convolve :
  (b -> k -> a -> b) -> b -> data.Array k -> Nat -> Nat -> data.Array a -> Nat -> Nat -> Loop (Nest Scalar) b
Loop.convolve step z kernel kOff kLen x xOff len =
  i = Loop.range len
  j = Loop.expand (Loop.map (_ -> kLen) i)                    -- the taps
  ks = Loop.read kernel (Loop.map (t -> kOff Nat.+ t) j)
  xs = Loop.read x (Loop.zipWith (o t -> xOff Nat.+ o Nat.+ t) (Loop.broadcast i j) j)
  Loop.fold z (acc -> cases (k, v) -> step acc k v) (Loop.zipWith Tuple.pair ks xs)

-- The mean of each window of w consecutive elements of x[off], ..., x[off + n - 1]: one
-- window per start, n - w + 1 of them, each a segment of w taps reduced in reduce's order.
Loop.slidingMean : Nat -> data.Array Float -> Nat -> Nat -> Loop (Nest Scalar) Float
Loop.slidingMean w x off n =
  i = Loop.range (n Nat.- w Nat.+ 1)                          -- the windows
  j = Loop.expand (Loop.map (_ -> w) i)                       -- the taps of each
  vs = Loop.read x (Loop.zipWith (s t -> off Nat.+ s Nat.+ t) (Loop.broadcast i j) j)
  Loop.map (sum -> sum Float./ Nat.toFloat w) (Loop.reduce -0.0 (Float.+) vs)

-- The sum of the window of w ending at each element, in one pass of O(n) work: a running
-- sum of x[k] - x[k - w], with a gap for the first w - 1. For integers it equals the direct
-- sums; for floats it does not, since it adds in another order and cancels.
Loop.slidingSum : Nat -> data.Array Int -> Nat -> Nat -> Loop (Nest Scalar) Int
Loop.slidingSum w x off n =
  k = Loop.range n
  enter = Loop.read x (Loop.map (t -> off Nat.+ t) k)
  -- x[k - w], or 0 before the first window is full (the index read there is discarded)
  leave = Loop.zipWith (t v -> if Nat.lt t w then +0 else v) k (Loop.read x (Loop.map (t -> off Nat.+ t Nat.- w) k))
  sums = Loop.scan +0 (Int.+) (Loop.zipWith (Int.-) enter leave)
  Loop.zipWith (sum _ -> sum) sums (Loop.filter (t -> Nat.gteq t (w Nat.- 1)) k)
```

With sinks and results. `mean` reduces any level; `centered` spreads a root's mean back over it, in one run of two walks:

```unison
-- Filter into an array; returns how many were written.
filterInto : (a -> Boolean) -> mutable.Array g a -> data.Array a -> Nat -> Loop.Sink g Nat
filterInto keep dst src n = Loop.Sink.into dst 0 (Loop.compact (Loop.filter keep (Loop.fromArray src 0 n)))

-- The mean of each segment, from two reductions of one pass.
mean : Loop (Nest d) Float -> Loop d Float
mean l = Loop.zipWith (Float./) (Loop.reduce -0.0 (Float.+) l) (Loop.reduce -0.0 (Float.+) (Loop.map (_ -> 1.0) l))

-- Each slot less the mean of the whole loop: the mean is a scalar, spread back over the
-- loop. It needs the mean before the subtraction, so a run makes two passes.
centered : Loop (Nest Scalar) Float -> Loop (Nest Scalar) Float
centered l = Loop.zipWith (Float.-) l (Loop.spread (mean l) l)
```

- **take and drop** (above) make gaps and keep the loop in its space, so it still zips
  with everything aligned to it; written or collected, the gaps drop out. A dropped loop
  is not shifted: its first value keeps its path, and lining it up with something that
  starts at 0 would need a shift, which the basis does not have. Dropping at the source is
  free: `fromArray a (off + k) (n - k)`. On the occupied slots (`takeOccupied`) the position
  is a running count of them, a `scan`.
- **Running state** is a `scan` when its step is associative (`takeWhile` is a running
  "and"), and a `scanLeft` otherwise (`mapAccum`, a filter with feedback, a state machine).
- **Recurrences on a loop's own earlier slots,** such as Fibonacci, are carried state: a
  `scan` of an associative form of the step (2×2 matrix products), or a `scanLeft` of the
  step as written:

```unison
-- Fibonacci numbers, F(1) to F(n), two ways. A recurrence on a loop's own earlier slots is
-- carried state. scan needs an associative step, here 2x2 matrix products ([[1, 1], [1, 0]]
-- to the k holds F(k)); scanLeft takes the serial step as written.
matMul : (Nat, Nat, Nat, Nat) -> (Nat, Nat, Nat, Nat) -> (Nat, Nat, Nat, Nat)
matMul = cases
  (a, b, c, d), (e, f, g, h) ->
    use Nat + *
    (a * e + b * g, a * f + b * h, c * e + d * g, c * f + d * h)

fibsByMatrix : Nat -> Loop (Nest Scalar) Nat
fibsByMatrix n =
  ms = Loop.map (_ -> (1, 1, 1, 0)) (Loop.range n)
  Loop.map (cases (_, f, _, _) -> f) (Loop.scan (1, 0, 0, 1) matMul ms)

fibs : Nat -> Loop (Nest Scalar) Nat
fibs n = Loop.map at1 (Loop.scanLeft (0, 1) (cases (a, b), _ -> (b, a Nat.+ b)) (Loop.range n))
```
- **Sums** are two loops in one space, each a filter of the other's complement. An
  `Either Nat Float` stored as three aligned arrays (`Bits` tags, `Nats`, `Floats`, with 0 in
  the slots of the other case) is read as a tag loop and two payload loops; filtering each
  payload by its tag gives the branches, which `map` on their own, and `orElse` merges them
  back, a `match` with no boxes. Converting a boxed `[Either Nat Float]` to that layout is a
  plain pass of `MPA.write`s, since a loop reads only packed arrays. `fill` is the
  common case of a merge with a constant: what a gap becomes when it is written as a value.
- **Segmented scans** are a `scan` in a child space, which restarts at each segment.
- **Windows** are segments: one root slot per window and a segment of its taps, reduced or
  folded back (`slidingMean`), vectorized across windows as `convolve` is. That does `w`
  steps per window, from cache. The running-sum form (`slidingSum`) does O(n) work in one
  scan, and gives the same results for integers, but not for floats, where it adds in
  another order and cancels.
- **The higher-order builtins** of `numeric.md` (`MPA.map`, `zipWith`, `zipWith3`, `filter`,
  `scatterWith`, `foldLeft`, `reduce`, `scan`, `convolve`) are each a small loop over this
  basis (`convolve` above, `foldLeft` a `fold` of a root), and are removed in favour of loops.

## The array operations

`numeric.md`'s other operations relate to loops in three ways.

**Derived.** The index operations are a few lines each. `positions` is the indices of the
slots that pass, contiguous when collected (`numeric.md`'s indices of the elements that pass, and of the
true bits over a `Bits` loop); `minIndex` is a reduction over pairs of a value and its index,
the smaller index winning a tie, for each segment. A `Float` version uses `numeric.md`'s float order, NaNs
included:

```unison
-- The indices of the slots that pass, one child slot under each.
Loop.positions : (a -> Boolean) -> Loop d a -> Loop (Nest d) Nat
Loop.positions keep l = Loop.compact (Loop.zipWith (_ i -> i) (Loop.filter keep l) (Loop.index l))

-- The index of the first smallest slot of each segment, or None if every slot is a gap.
Loop.minIndex : Loop (Nest d) Nat -> Loop d (Optional Nat)
Loop.minIndex l =
  pick = cases
    None, b -> b
    a, None -> a
    Some (x, i), Some (y, j) -> if Nat.lt y x || (Nat.eq y x && Nat.lt j i) then Some (y, j) else Some (x, i)
  pairs = Loop.zipWith (x i -> Some (x, i)) l (Loop.index l)
  Loop.map (Optional.map at2) (Loop.reduce None pick pairs)
```

`gather` is `read` with computed indices (`Loop.gather`, above).

**A write of its own.** A scatter cannot be derived, since `into` only writes by position,
so it is in the basis, as `Loop.Sink.scatterWith`: `scatter` is `scatterWith (_ v -> v)`, where
the other way round would need the values that share an index grouped first.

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
Loop.Sink.run (Loop.Sink.map2 Tuple.pair (Loop.Sink.value (Loop.reduce -0.0 (Float.+) d)) (Loop.Sink.collect MPA.Floats.Scope.new pos))
```

- **Every combinator allocates a node with an identity.** A run walks the graph back
  from its result, merges nodes it reaches more than once, and orders them topologically.
  Each node is computed once per path.
- **Fan-out** is a node used more than once, including by several results zipped into one
  `run`: the input is read once for all of them.
- **Fan-in** is `zipWith` (within a space) or `broadcast` (parent to child). Rejoining after a
  filter costs an `and` of the masks.
- **Diamonds** are both together, at any depth of nesting.
- **Within a lambda,** a `let` already shares: each let is one step of its plan.
- **A loop used by two `run`s is computed twice.** A loop describes work; only `run` gives
  a result.

## Reads and writes

- **A loop reads immutable arrays.** To read a mutable one without a copy,
  `unsafeFreeze` it; keeping that safe is the caller's job. Within one `Loop.Sink.run`, a
  view of an array the run writes is safe: every read sees the array as it was when the run
  started, and every write happens after. A read of the element being written (an in-place
  map) needs nothing; any other read of a destination, such as a stencil written in place,
  reads the old values: the runtime copies such an input first, unless it can see that
  every read of an element comes before its write. After the run the view sees the writes,
  so it should not be used as the old values; and writing an array while a view of it is
  still read by a later run changes what that run reads.
- **Two `into`s in one `run` whose destinations overlap raise,** before anything is
  written. The loop interleaves them, so no order of the two writes would describe the
  result. This is `numeric.md`'s rule that a partial overlap raises.
- **A run may make several walks.** A reduction spread back into its own loop (`centered`)
  needs the reduction finished first, so the runtime splits the graph there into walks, in
  order. The graph is still static, so the split is known when it is compiled, and every
  walk reads the arrays as they were before the run. Without such a dependency a run is one
  walk.

## Lengths and bounds

`numeric.md` checks bounds before anything is written. How much of that a loop keeps
depends on what is known before it runs:

- **A root space's length is known when the loop is built,** and so is that of any space a
  `reduce` returns to.
- **A child space's length is the sum of its lengths,** known only by running the part of
  the graph that computes them, which may be most of it (the lengths of a `compact` are the
  survivors of its `filter`). So nothing runs it twice:
  - **`Sink.collect`** owns its destination, so there is nothing to check. Where a bound is
    known (a compaction, or any `expand` whose lengths are 0 or 1, is at most its parent's
    length) it allocates once; otherwise it grows by doubling.
  - **`Sink.into` from a known-length space** checks the destination before the loop.
    **From a child space** it writes until the destination is full, then raises, leaving
    what it wrote, as a loop of `MPA.write` would.
- **Reads:** an index that is affine in a `range` (`off + i`, `i + d`) is checked once,
  before the loop, from the range's length. Any other index, a gather's, is checked per
  vector, and an out-of-range one raises where it occurs.
- **Failures in the elementwise work** (a `Nat` divided by zero) raise with what was already
  written left written, as in [compiled lambdas](numeric.md#compiling-lambdas) today.

## Compiling

A run turns the graph into a *shape*: the nodes, their spaces, their edges, and each
lambda's plan (as for compiled lambdas today), with the literals and captured values taken
out as arguments. Shapes are cached, so a loop is compiled once and shared by every graph of
the same shape; under the JIT it is LLVM IR, compiled for the host CPU, as the fused loops
are now.

- **Vectors of eight with a lane mask.** A `filter` clears lanes. Nodes after it compute all
  eight lanes, which is safe because they are pure.
- **Checked operations count only live lanes:** a failure check reduces `fail & mask`, so a
  division by zero in a gap does not raise. A real failure stops at the start of its vector
  and reruns that vector one lane at a time, for the exact error and the exact writes.
- **`orElse` is a select** on the first loop's mask, and its mask is the two or'd;
  `alignWith` is three selects, one for each of its functions, with the same mask.
- **Results use the mask.** `reduce` selects `z` into dead lanes. `into` is a masked store.
  `collect` is a compress-store: `vpcompressq` on AVX-512; on NEON a table lookup, or
  advancing the output by a population count.
- **A node that only moves values within a space** (`map` after `compact`) is computed
  before the compaction, on masked lanes, since `map f . compact = compact . map f`; the
  compaction becomes the compress-store at the `into` or `collect`.
- **Several reductions** keep one accumulator vector each.
- **Tuples are split into their fields.** A tuple or record of primitives that a later node,
  or a reduction's combining function, takes apart is never built: each field is its own
  vector, and a reduction over pairs keeps one accumulator per field. The plan walker has to
  learn tuple construction and matching, which compiled lambdas reject today. A tuple that
  reaches a result whole (`collectBoxed` of pairs) is built.
- **A pure `if` is a select.** Both branches are computed and the condition picks lane by
  lane, which is safe because lambdas are pure. A branch with a checked operation counts its
  failures only in the lanes that take it, as for gaps. Today a branch sends the whole
  lambda to the generic loop; `minIndex`'s `pick` needs it.
- **Sums are split as tuples are.** A sum of primitives, built by a lambda in the loop, is a
  tag word and its fields, field j of every constructor sharing word j (a `Float` field and
  a `Nat` field in one word are a bitcast apart, as `Float.toRepresentation` is). A `match`
  computes every arm on every lane and chooses by `tag == k`, a chain of selects, a select
  per word of the result; a checked step in an arm counts failures only in the lanes that
  take it. An arm for a constructor that no producer builds is dropped. Accumulators of a
  sum type (a state machine in a `scanLeft`) are a tag and fields carried the same way. A
  sum that reaches a result whole (`collectBoxed`) is built there: plans know each word's
  type (from literals, captured values, the builtins' results and the arguments' types),
  and a sum's shape has each constructor's fields' types, so any value a compiled loop
  computes can be built, at any node. Whether an expensive arm
  taken by few lanes is better compacted, run densely and scattered back is the compiler's
  choice, invisible to the program; at first every arm is computed.
- **Nested loops** have two vector strategies, chosen per vector of eight parent slots at run
  time, by the sum of their lengths:
  - **Long segments:** parent by parent, the inner loop over vectors of the segment. A
    segment's reduction stays in a register; output offsets are a running sum of lengths.
  - **Short segments** (0 to 3, as in filter-like or tokenizing uses): across eight parents
    at once. Inner step `k` is live in the lanes whose length exceeds `k`, and output
    positions are a prefix sum of the lengths, for a compress-store. With lengths of 0 or 1
    this is the compress-store of `collect`.

  Both give the same bits, since every order is by slot.
- **Where one loop is not enough:** a reduction spread back into work on the same loop
  (`centered`) is a second walk, since it is a real dependency; the shape records where the
  graph splits.
- **Per-call cost.** Walking a graph and finding its shape on every `run` is the 0.6 µs
  per call that compiled lambdas already pay, larger. The shape is cached by the identity of
  the closures' code, so a `run` in a loop only binds arguments.

## What runs fast

- **Primitives** (`Float`, `Int`, `Nat`, `Boolean`) through recognized lambdas run in the
  vector loop.
- **Tuples and records of primitives** run there too, split into their fields, as above.
- **Sum types** of primitives (`Optional`, `Either`, enums, records' sums) are split as
  tuples are, a tag beside the fields, so a `match` is a select (see Compiling). That is the
  layout of [sums](#derived-operations) written by hand, without writing it. `somes` of one
  is its tag turned into the mask.
- **Everything else** (`Text`, lists, closures, other sum types), and any lambda that is not
  recognized, runs the graph one slot at a time through the closures: slow, but still with
  no intermediate arrays, and the reference for the compiled loop's results. At first the
  fallback is for a whole graph; per node, with vector nodes around a boxed one, it would
  cost a box per element at each boundary.

## Not covered

- **`flatMap` with an arbitrary inner loop.** One whose inner loop is a `range` of a computed length, with maps and filters on
  it, is `expand` (above); an inner loop with its own `expand` is a deeper tree.
- **A loop with no length under each slot of another** (an unfold per row): `Loop.nats` is
  one segment under the scalar. A space expanded from its slots has a meaning (the
  reference implementation gives it), but the runtime raises a failure for one.
- **Recursion and data-dependent control** beyond filters and segments.

## Open questions

- **Which exception, when several slots fail,** is unspecified (decided in L1 of the
  [plan](numerics/loops-plan.md)): a run raises one of the failures. The generic path computes
  node by node and raises the first failing node's first failure in path order; a fused loop
  raises the first failing slot in path order. Requiring either order of every runner would
  cost the other its speed. When only one slot fails, every runner raises the same failure.
- **Whether a per-node fallback is worth its boundaries.**
