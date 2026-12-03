# One IR for loops

Status: proposed (2026-12-03). Replaces the compiled paths of
[numeric-loops.md](../numeric-loops.md) (L2 to L10 of [loops-plan.md](loops-plan.md))
with one lowering and two backends over it. The basis, the reference implementation
(`docs/design/numeric-loops.u`), the generic path and the orders of `reduce` and `scan`
don't change.

## Why

A `Loop` graph runs on one of six engines, about 10,000 lines between them:

| Engine | What it is |
| --- | --- |
| `Loop.hs` | the generic path: boxed values, node by node; right for everything |
| `Loop/Fast.hs` | "the short way": the commonest small graphs, by hand |
| `Loop/Blocks.hs` | the block walker: a pass per node over blocks, in C kernels driven from Haskell |
| `Loop/Fuse.hs` | under the JIT, one LLVM loop for a root space |
| `Loop/Nest.hs` | under the JIT, one LLVM loop for a root space and one child space |
| `Loop/Across.hs` | under the JIT, eight parents at once |

Each engine implements each operation for itself. A scan, for instance, is written as a word
scan at the root, a tuple scan at the root, a word scan within segments (by `+` only), a tuple
scan within segments (2026-12-03), and the fused loops' `DSegScan`. Whether a graph compiles
is whether its cell of operation × depth × engine × shape of value has been written. The
empty cells are what the plan lists as limitations:

- **Depth.** `Blocks` and `Nest` know a root and one child space (`depthOf nd == 2` is in the
  code), so a depth of 3 or more is the generic path's, however simple the graph.
- **Holes in one engine.** A word `scan` within segments by a function other than `+` has a
  description for `Nest` but no pass, so without the JIT, and on a shape's first run under
  it, it is the generic path's. A tuple scan within segments was the same until 2026-12-03.
- **Rules that come from an engine's structure.** The nested loop stores child slots only
  when it stores nothing of the parents.
- **Each new operation, once per engine.** `orElse` and `somes` (2026-12-03) were written
  as a generic case, a pass, a `Fuse` description and a `Nest` description, and `Nest`
  needed its dependencies told separately.

The answers are right everywhere (the generic path catches everything, and the random
pipelines check every engine against the reference), but what runs fast can't be predicted
from the program, and every fix is a cell. The engines grew one milestone at a time, each to
make a benchmark's shape fast. This document puts one representation under all of them.

## Goals

- **One lowering** from a graph to an IR, and **one place that refuses**: an operation, a
  shape of value or a lambda the IR can't express. Everything the IR expresses runs at any
  depth.
- **Two backends with the same coverage,** both over the IR: a C interpreter (without the
  JIT, and while a shape's loop compiles under it) and an LLVM emitter. Neither can accept
  what the other doesn't.
- **Strategies are schedules, not engines.** Long and short segments, eight parents at once,
  strips, reductions in registers, writes in place: each a transformation of the default
  schedule with a legality condition. The default is always valid, so a strategy changes
  only speed.
- **The same bits as today:** reduce's and scan's orders (numeric.md), the failures a run
  raises, the gaps.
- **No slower than today** on `numeric-benchmarks.md` and the timings in loops-plan.md,
  measured before each engine is deleted.

Not goals: boxed values in the compiled path (`Text`, lists, closures, recursive types: the
generic path's, as now), a change to the basis, or to what a run means.

## The IR

### Levels

A walk has levels 0 (the scalar), 1 (the root space), 2, ... down to any depth. Level `d + 1`
is the concatenation of the segments under level `d`'s slots: a slot holding a length `L`
opens a segment of `L` slots, a gap opens none (numeric-loops.md, parent gaps). A level is
described by its parent level and its lengths node; its slots are numbered in path order
within a block.

### Values

Every node has a typed shape (`VShape`, as the planner has had since 2026-12-03): a word of a
known type (Nat, Int, Float, Char, Boolean), a tuple of shapes, or a sum (a tag word and its
fields by position, each constructor's fields with their own types). A node is its leaves, a
word array each, and **one mask** (its gaps). Tuples and sums are never special cases past
this point: they are more leaves.

### Nodes

Each node is at one level.

| Kind | Nodes | At |
| --- | --- | --- |
| Sources | `Iota` (the slot's index in its segment), `Const w` | any level |
| Reads | `Gather arr idx`, `Slice arr off` (a read at an offset, never materialized) | the index's level |
| Elementwise | `Plan p args` (one leaf, a planned lambda's plan for it), `Filter p x` (the mask and'd with a plan's bit), `OrElse a b`, `Tagged tag k x` (`somes`), `Alias x masks` | its arguments' level |
| Between levels | `Up x` (a node of level `d` seen at `d + 1`: `broadcast`, and `spread` repeated) | `d + 1` |
| Opening | `Expand lens` (opens level `d + 1` under the node `lens` at `d`) | `d + 1` |
| Carried within a level | `Scan z f x`, `ScanLeft z f x` (running state along each segment, reset at its start) | `x`'s level |
| Closing | `Reduce z f x`, `Fold z f x` (each segment of level `d + 1` into its parent's slot) | `d` |
| Sinks | `Into`, `Scatter`, `Collect`, `CollectBoxed`, `Value` | any level |

`f` is planned once for the typed shapes of its accumulator and element; the accumulator's
shape for sums is found as `Blocks.accOf` does now. The meaning of each node is the
reference's; the IR adds no semantics. `Fast.hs`'s short way and `Blocks`' recognizers
(convolve, sliding windows, CSR) are not node kinds: they are subgraph patterns that a
schedule may run by a kernel (see Strategies).

### What lowers

A graph lowers when every node's lambda plans for its typed shapes and every value is a typed
shape of words. Otherwise the whole run is the generic path's, and `UNISON_LOOP_TRACE` says
which node and why (the lowering is the one place that refuses). A per-node fallback, boxed
nodes inside a compiled walk, is an open question below.

## The default schedule

The schedule says in what order slots are computed and where values live. The default is
the one `Blocks` uses for a root and one child space, generalized by recursion:

1. **The root level in blocks** of `B` slots (4,096 now; a multiple of 128, for reduce's
   rounds). A block's nodes of level 1 are computed in graph order, each a word array per
   leaf and a mask.
2. **A child level under a block.** The block's slots open segments; their child slots are
   taken in chunks that fit a budget (`childCap`, 65,536 now). Each chunk's nodes of level
   2 are computed in graph order, then recursively its level 3 under it, and so on.
3. **Carried state.** A `Scan` or `ScanLeft` keeps its running value per open segment,
   reset at each segment's start; a chunk that ends inside a segment hands the value to the
   next chunk.
4. **Closing.** A `Reduce` keeps the open segment's partial result in reduce's order (the
   accumulator vector and the pending trees of up to 16 vectors); a `Fold` keeps its
   accumulator. A segment's result is its parent's slot when the segment ends, in whatever
   chunk that is.
5. **Sinks** take a block's (or chunk's) values in path order.

Every node kind has one way to run under this schedule at every level, so every graph that
lowers runs. Nothing in it depends on the depth.

## Two backends

### The interpreter

The IR, numbered and encoded as plans are now, goes to C once per run. One C function walks
the default schedule over it and runs each node by a kernel: the plan runner and kernels of
`plan.c` for elementwise nodes, the carried and closing loops for the rest, written once
over a level's segments (as `unison_numeric_loop_seg_fold_tuple` and
`unison_numeric_loop_seg_scan_tuple` are, for one child level). Haskell builds the IR and
reads the results; it no longer drives a pass per node per block, which removes the per-node
foreign calls that cost the short segments their time.

### The emitter

The same IR and schedule, emitted as LLVM: a loop per level, nodes as vectors of 8 with a
lane mask, carried state and reduce's trees in registers, as `Fuse` and `Nest` do for their
depths. A node kind is added to the IR only with its interpreter kernel and its emitter case,
so the two can't differ in what they accept. Under the JIT the first run of a shape is
interpreted while its loop compiles, as now; the difference is that the interpreter takes
everything the loop will.

### What they share

The IR, its encoding, the table of a run's values (today's `W` and its sources), the key a
shape is cached by (the IR's), and the typed shapes that `collectBoxed` builds values from.

## Strategies

A strategy rewrites the default schedule, with a condition under which it gives the same
bits, and a choice at run time (or by shape) when it applies:

- **Long segments:** a parent at a time, the inner loop over vectors of its segment.
- **Short segments:** eight parents at once, inner step `k` live where a length exceeds `k`
  (today's `Across`).
- **Strips:** rows of equal length together.
- **Reductions in rounds or registers,** **writes in place,** **views** of arrays.
- **Kernels for patterns:** convolve, sliding windows, CSR, the short way's graphs. A
  pattern is a subgraph a kernel computes with the same results; the subgraph also lowers
  as ordinary nodes, so the kernel is only ever faster.

A strategy never decides what is supported: if its condition fails, the default runs.

## The rule that keeps it uniform

A node kind exists only with all of: its reference meaning, its lowering, an interpreter
kernel at any level, an emitter case at any level, and cases in the random pipelines at
depths 1 to 4. The Haskell types make the first four exhaustive (a new constructor fails to
compile until each is written); the generator makes the last one checked.

## Testing

- **The reference** (`numeric-loops.u`) and the random pipelines against it, extended to
  depth 4, to every node kind, and to tuples and sums of words in every position.
- **Interpreter against emitter** on the same IR, in the `verify` mode that exists for
  shapes.
- **Coverage, measured:** for every graph in the generator's domain, `UNISON_LOOP_TRACE`
  reports no refusal in any mode. A refusal inside the domain is a bug, not a limitation.
- **Speed:** the benchmark tables in loops-plan.md and `numeric-benchmarks.md`, before and
  after each phase.

## Phases

Each phase leaves the tree working, behind a switch until it replaces what it covers.

1. **The IR and its lowering.** Types, the lowering from `Graph`, a printer. Done when every
   graph the current walker accepts in `numeric-loops.md` lowers, at its depth, and graphs
   at depths 3 and 4 do too.
2. **The interpreter, default schedule.** Done when the transcripts give their answers JIT
   off with the interpreter in place of `Blocks` and `Fast`, the random pipelines (to depth
   4) agree with the reference, and the JIT-off timings are no worse than `Blocks`'.
3. **The emitter, default schedule.** Done when it agrees with the interpreter on every
   generated graph, and the JIT-on timings for what `Fuse` and `Nest` take are no worse.
4. **Strategies,** one at a time: long and short segments (`Across`), strips, rounds and
   registers, in place, the pattern kernels. Each done when its benchmark is no worse.
5. **Deletion** of `Blocks`, `Fuse`, `Nest`, `Across` and `Fast`, and of the plan's
   per-engine caveats.

The planner (`PrimArray/Lambda.hs`: typed plans, sums, guards), `plan.c`'s step runner and
kernels, the orders' C code, the reference, the generator and the shape cache are kept; the
engines' orchestration is what is replaced.

## Risks

- **Speed of tuned paths.** Today's engines have per-benchmark work in them (peeled folds,
  serial C loops, strips). Each becomes a strategy and is measured before its engine goes;
  phase 5 waits for all of them.
- **Exact orders.** Reduce's trees and scan's blocks must survive chunking at every level
  (a segment split across chunks). The default schedule hands the partial state across, and
  the generator includes segments longer than a chunk.
- **Memory at depth.** Child slots multiply by level; chunking at every level by a budget
  bounds what a block holds, at the cost of more state handed between chunks.
- **Size.** It is a rewrite of the compiled paths, comparable in size to what it replaces,
  done in phases with the old paths running until each is covered.

## Open questions

- **Per-node fallback.** A graph with one boxed node (a lambda over `Text`) is wholly the
  generic path's today. Boxed nodes inside a compiled walk would need a boundary (a box per
  element there); worth it, or later?
- **How much of the interpreter is C.** All of the schedule in C (one call per run) is the
  fastest and simplest to keep equal to the emitter; Haskell-driven levels are easier to
  debug. The proposal is C.
- **Sums of more than six fields,** which `collectBoxed` can't build yet: lift with the
  rest, or leave.
- **Failure handling** stays as now (a failing block refuses and the generic path reruns
  it); whether the interpreter should rerun a block a lane at a time itself, for the exact
  failure without the generic path.
