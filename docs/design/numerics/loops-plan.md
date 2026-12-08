# Loops: implementation plan

How to build [numeric-loops.md](../numeric-loops.md) on top of what the numeric arrays work
([plan.md](plan.md)) already built. The reference implementation,
[numeric-loops.u](../numeric-loops.u), is the specification throughout: every path below is
checked against it.

## What happens to the existing work

Loops generalize the compiled lambdas: a lambda fused inside one operation becomes a graph
fused across operations. Most of the machinery carries over; the per-operation entry points
are superseded.

**Kept as it is:**

- **The types and the basic operations** (`MPA`, `read`, `write`, `copyTo`, `freeze`, ...),
  and the operations that take no function: `compress`, `gather`, sort, the index
  operations, `Bits.count`.
- **The kernel library** (`cbits/numeric/kernels.c`, its static copies per ISA level and the
  JIT's copies). The interpreter's recognized builtins call it, and the C runner below
  builds its passes from it.
- **One list of expressions** (`ops.h`) for the kernels, `ops.c` and the vector templates, so
  every path computes the same bits.
- **The orders of `reduce` and `scan`** and their reference kernels.
- **The JIT's plumbing:** asking for a loop on first sight of a shape, compiling it on the
  compile thread under `on` and at once under `eager`, `Refused` and `Dropped`,
  `UNISON_JIT_DISABLE`, and dumping the IR.

**Generalized:**

| Today | Becomes |
| --- | --- |
| The planner: a closure's MCode to a `Plan` of steps (`Lambda.plan`) | The same, per node of a graph, with tuples and selects added (L6) |
| A plan's shape (`Elementwise n`, `Convolve`), cached in `Fused.hs` | A graph's shape: nodes, spaces, edges and each lambda's plan |
| `loopIR`: one loop over vectors of eight, one plan | One loop per space, nested, with lane masks, reductions and writes (L4, L5) |
| `plan.c`: one plan's passes over blocks of 1,024 | A graph's passes over blocks (L3) |
| The plan cache keyed by a lambda's code | Keyed by the graph's closures' code, so a `run` in a loop only binds arguments |

**Superseded:**

- **The higher-order builtins are removed:** `MPA.map`, `zipWith`, `zipWith3`, `filter`,
  `scatterWith`, `foldLeft`, `reduce`, `scan` and `convolve`. Loops express each of them;
  `foldLeft` and `convolve` through the left fold, `Loop.fold`.
- **With them go** their generic loops in `Builtin/Numeric.hs`, the per-operation entry
  points (`lambdaMap`, `lambdaZipWith`, `lambdaZipWith3`, `lambdaFilter`,
  `lambdaScatterWith`, `lambdaConvolve`) and their kernel-or-lambda dispatch in
  `Foreign/Function.hs`, the `Elementwise` and `Convolve` loops in `Lambda.hs`, and the
  call-site recognition of those operations.
- **The recognized kernels stay.** A one-stage loop whose function is a recognized builtin
  (`Loop.reduce -0.0 Float.+` of a root, a `map` by `Float.* 2.0`) runs that kernel; the kernels
  become one way a node is lowered.

## Principles

- **The reference is the specification.** Each milestone adds a path that must give the
  reference's slots, bit for bit, on its examples and on generated graphs.
- **Every graph runs.** A graph the compiler cannot take (an unrecognized lambda, a boxed
  element type, a shape not yet supported) runs the generic path. Speed comes in milestones;
  meaning does not change.
- **One graph, three runners:** generic (always), blocks in C (no JIT), one fused loop (JIT).
  The last two are the same graph walk and the same shape, lowered differently.
- **Root spaces first, nesting after.** Most of the speed is in flat pipelines; nesting is
  where the design is newest.

## Milestones

## Status

- **L0 and L1 are done** (2026-11-30). `numeric-loops.md` runs every example of the
  reference against the builtins, with the reference's results, JIT off and on. The graph
  generator is moved to L3, where there is a second runner to compare with.
- **L3 is mostly done** (2026-11-30); see its section for what is left. L2's walk and walks
  of a run are built into it; L2's shape cache is not yet (see L3, "Per-run cost").
- **L4 has begun** (2026-11-30): a walk's passes become one fused loop under the JIT
  (`Unison.Runtime.Loop.Fuse`); see L4's section.
- **The crash under `UNISON_JIT=on` is fixed** (2026-12-01). It was the JIT's, not the
  loops': on arm64, after a call to a worker that pops its own C stack arguments, LLVM could
  reload a spilled value from the wrong slot. Workers there now take their arguments past
  the third pair through the JIT's context. `unison-src/transcripts-manual/jit-loops-crash.md`
  is the reproduction, and the JIT's development.md has the story.
- **Speed, measured again** (2026-12-01). The rows before this date ran for about 3 ms each
  after one warm-up call, which under `UNISON_JIT=on` ended before the fused loop was
  compiled: they measured the blocks. With a 300 ms warm-up and 100 million elements a row,
  at 10 million elements (ps per element, builtin / loop): map 134 / 135, zipWith 186 / 187,
  reduce 87 / 95, scan 199 / 233, filter into a new array 603 / 459. What changed: a fused
  loop that only writes in place runs in blocks of 262,144 slots, not 4,096 (the 13% that
  was left on map); collect's buffer and a staged write's are not cleared first; a plan's
  key for the fused loop's cache is worked out once per lambda's code, not per run.
- **Per run** (2026-12-01): a `Loop.run` of map into an array cost about 2.1 µs before its
  first element, where the builtin costs 0.8 µs, and no one step dominated: it was the
  graph's analysis, done again each run. `Unison.Runtime.Loop.Fast` is the short way for
  the commonest graphs, tried before anything else: one `write` of `map`s and `zipWith`s
  by planned lambdas over slices (the nodes are the fused loop's description as they
  stand), a `reduce` of a slice by a function with a kernel, and a `write` of such a
  `scan` (the builtins' kernels). It checks what the general path checks and gives up on
  anything else, including everything that fails. At 1,000 elements (ps per element,
  builtin / loop, was): map 931 / 1,023 (2,666), zipWith 988 / 1,210 (3,339), reduce
  `Float.+` 259 / 356 (1,156), scan `Float.+` 400 / 608 (1,425). What is left of the
  difference is `Loop.run` itself (0.3 µs) and building the nodes (0.1 µs each).
- **Filter the short way too** (2026-12-01): a filtered slice packed into an array (the
  reference's `compact`), collected into a new one, or mapped and reduced, by the builtin
  `filter`'s kernel or compiled loop into a buffer, up to 2^20 slots (past the caches the
  walk's blocks are faster: the builtins' way makes the mask of every slot before packing
  any). With it (ps per element, builtin / loop):

  | | 1,000 | 100,000 | 10 million |
  | --- | --- | --- | --- |
  | reduce `Float.+` | 255 / 283 | 57 / 57 | 88 / 88 |
  | map | 922 / 753 | 129 / 127 | 131 / 133 |
  | zipWith | 950 / 899 | 186 / 185 | 181 / 183 |
  | scan `Float.+` | 384 / 522 | 199 / 201 | 198 / 198 |
  | filter (the loop collects a new array) | 975 / 1,368 | 304 / 325 | 547 / 397 |
  | filter, map, reduce | 1,791 / 1,629 | 315 / 327 | 544 / 517 |

  (These are after the next entry's changes. The inputs' slices are built once, outside
  the timed call; building them each time adds about 130 ns.)
- **One call for a run the short way does** (2026-12-01): `Loop.run` was three foreign
  calls and a mutable reference whatever the run (start, step, fetch the result: the
  coroutine that lets a run stop for a function to be applied), about 0.3 µs. Now it asks
  the short way first, in one call (`Loop.internal.fast`), and starts the coroutine only
  when that declines; a collect still goes through it, to call its constructor. And a
  walk's key for the fused loop's cache holds a number for each plan (equal plans, equal
  numbers) where it held the plan's words, which were long to build and compare on every
  run. A run of map into an array, with its two nodes built: 0.64 µs, was 0.87; the
  builtin 0.82. A run of reduce: 0.25 µs, was 0.32; the builtin 0.21.
- **Left per run:** scan is 0.14 µs behind (two nodes built and the same kernel); filter
  into a new array 0.4 µs behind (the constructor's call through the coroutine, and the
  copy into the new array, where the builtin writes into an array it is given); each node
  costs about 55 ns to build; a graph the short way doesn't know costs 1 to 2 µs.
- **`scatterWith` and `convolve` the short way** (2026-12-01): a scatter of one array's
  slice at the indices in another's, by a function the builtin `scatterWith` has a kernel
  for (the arithmetic ones, and `scatter`'s "keep the value"), runs that kernel once every
  index is known to be inside; the reference's `convolve` under a write runs the builtin's
  loop. A lambda that captures functions which capture nothing (`convolve`'s fold over its
  step) keeps its plan by both codes, where it was planned on every run. Picoseconds per
  element, builtin / loop (was): a histogram of 16 bins by `scatterWith (Nat.+)`, 673 / 931
  at 1,000 and 451 / 451 at a million (446,474, on the generic path); `convolve` of five
  taps, 1,069 / 2,091 at 1,000 (8,125) and 578 / 584 at a million (805). What is left at
  1,000 is the nodes: `convolve` builds twelve on each call, the histogram seven.
- **A write out of bounds, found on the way** (2026-12-01): a write that a fused loop made
  straight into its destination was not checked against the destination's bounds (the
  check was in the consumer the fused loop replaces), so under the JIT a mapped loop
  written past an array's end overran it. Fixed in `prepare`; the short way's failure
  cases in `numeric-loops.md` are the test (they crashed under `eager`).
- **Loops kept by a graph's shape** (2026-12-01, `Unison.Runtime.Loop.Shape`): when a
  run's analysis ends in one write computed by one fused loop, the loop is kept under the
  graph's shape with where each of its arrays and numbers came from in the graph, and a
  later run of a graph of the same shape fills the loop's table from its own nodes, checks
  what the analysis checked of the numbers (lengths agree, slices and the write in
  bounds), and runs it. See L2's section. A run of the sliding mean of 5 over 200
  outputs: 2.1 µs, was 4.9; CSR of 100 rows: 3.8 µs, was 8.5. A run whose result is a
  reduction of one fused loop's values is kept the same way: a dot product of 1,000
  floats is 1.6 µs a run, was 3.4, and of 100, 1.4, was 3.0. So are a fold (by a word
  accumulator), a collect and a scatter of one fused loop's values: over 100 elements, a
  filter, map and collect is 1.25 µs a run, was 2.5; a fold of a map 1.45, was 2.5; a
  histogram of computed bins 1.5, was 3.1.
- **`scatterWith` of computed indices and values, in the walks** (2026-12-01): a scatter
  whose indices or values are computed (a histogram of bins worked out from the elements)
  ran on the generic path, a call of the function per element. Now it is a result of a
  walk: each block's live pairs are packed and their indices checked, and the builtin
  `scatterWith`'s kernel runs over them all with the run's other writes, so values at one
  index combine in order and nothing is written if an index is outside. It takes the
  functions the kernels do (the arithmetic ones, and `scatter`'s "keep the value");
  others stay on the generic path. A histogram of 16 bins computed from 100,000 elements:
  1.1 ns an element, was about 450; the builtin on arrays already filled is 0.45.
- **An `if` in a fused loop** (2026-12-01): a plan with a select (a lambda with a pure
  `if`) had no form in the loops' IR, so its walk ran in blocks. It has one now (both
  branches computed, an LLVM select), in the builtins' loops too. A clamp
  (`x -> if Float.gt x 70.0 then 70.0 else x`) mapped into an array: 123 ps an element
  at 100,000, the same as a multiplication. A checked step in a branch that isn't taken
  still stops the compiled loop, and the blocks, which count failures only in the lanes
  that take the branch, carry on.
- **Writes and collects from a child space, and `positions`** (2026-12-01): a `write`,
  `collect` or `collectBoxed` whose values are in the child space under a root ran on
  the generic path. Two things now. A result that reads a root node packed (the
  reference's `compact`, which `positions` ends in: a child slot under each slot that
  isn't a gap) reads the root node itself and leaves out its gaps, so there is no
  child space and the walk is a flat one, fused under the JIT: `positions` collected is
  464 ps an element at 100,000, where a plain filter collected is 354. Any other child
  space is taken by the walk in blocks (C): each block's child slots onto the end of a
  stage that grows. A write from a child space that runs past its array's end is still
  the generic path's, which writes what fits and raises.
- **Pair accumulators, and an `if` that isn't the result** (2026-12-01): a `fold` or
  `scanLeft` whose accumulator is a pair of numbers and whose elements are numbers keeps
  a word a field, by two plans of (first, second, element): a loop of its own under the
  JIT (`Fuse.pairLoop`), a plan run a field per element without it. `fibs` written
  into an array: 0.65 ns an element; a count and a sum in one fold 0.46, a single sum's
  fold 0.45. Plans took three arguments then, so a pair and one element was what fit (eight
  and any tuple since 2026-12-02, below); a
  function that captures numbers has them in its plan. And the planner now takes a let
  whose binding plans (an `if` whose value is used further on, as in a pair of two
  ifs), which under the JIT's wide convention it refused: `x -> (if ... ) + 1` mapped
  was 295 ns an element on the generic path, and is 128 ps.
- **The benchmark file as loops, and what it showed** (2026-12-01):
  `unison-src/transcripts-manual/numeric-benchmarks.md` has each row as a loop, with
  rows for a dot product, an `if`, windows and a computed histogram. Against the builtins
  it replaced (JIT on, 100,000 elements, ps an element, builtin / loop): reduce 54 / 57,
  map by a kernel 117 / 134, by a lambda 124 / 126, `Float.truncate` 425 / 125, zipWith
  171 / 181, scan `Float.+` 196 / 195, filter 294 / 298, convolve 584 / 590, scatterWith
  432 / 434, and the builtins' generic rows (a function called through another) 4,300 to
  12,600 against 87 to 386, since the planner sees through the call. Three were behind,
  two fixed:
  - **`scan` by a function that isn't a sum with a kernel** was on the generic path, 784
    ns an element. It has a loop of its own under the JIT (`Fuse.scanLoop`: each block of
    8 by `numeric.md`'s three-step tree, as shuffles) and runs the plan a block of 8 at a
    time without: 386 ps and 6.5 ns.
  - **A map in place** was staged whole, 310 ps against the builtin's 136. A flat map or
    zip written where it is read runs straight into the array: 138.
  - **`map (x -> Nat.mod x 7 + 1)`** is 630 against 433, not looked into.
  At 1,000 elements the fixed cost of a run shows (map 331 / 950, zipWith 361 / 1,164,
  scan 375 / 647, scatterWith 641 / 980); left as it is.
- **Plans of eight words; tuples of any nesting; calls seen through** (2026-12-02). A
  plan took three word arguments, in plan.c's runner and in the parameters of a plan's
  function in a loop's IR; eight now. On that: a `fold` or `scanLeft` keeps a word for
  each number of its accumulator, a tuple nested as deep as it likes, over elements
  that may be tuples too (a plan for each word: `Fuse.tupleLoop` under the JIT,
  `unison_numeric_loop_fold_tuple` without); an argument's or result's shape is a tree
  (`Lambda.ArgShape`), and a node whose values are tuples carries its shape, so nested
  tuples flow between operations. And the planner sees through a call of a known
  function, to a depth, which a lambda calling a helper needs. Nanoseconds an element,
  100,000 elements, JIT on (was): a triple of count, sum and a mixed sum, 0.94 (276, the
  generic path, for its call of a helper); a pair in a pair with a captured number, 0.95
  (280); the greatest element and its index over pairs, 0.81; a nested accumulator over
  nested elements, 1.4 (1,388). Without the JIT these are a plan run a word per element,
  85 to 163.
- **Tuples in fused loops** (2026-12-02): a node whose values are tuples is a description
  for each leaf to a fused loop, flat or nested (a leaf that is one of the function's
  arguments an alias of it), where a walk with one ran in blocks.
- **Booleans into `Bits` arrays** (2026-12-02): a loop whose values are Booleans (a
  comparison mapped, two arrays compared) is a word a slot in the walks, written into a
  `Bits` array or collected into one packed a word of the mask at a time, and a `Bits`
  array is read by a loop the same way. A mask of a comparison over 100,000 floats: 0.32
  ns an element (the generic path since the builtin `map` went).
- **The rest of the child space, fused** (2026-12-02): within segments, elements that
  are tuples, a fold into a tuple, and `scan` and `scanLeft` (each a running value
  beside the reduction or fold that reads it; `scan` in its order, the three-step tree
  within each eight as shuffles). Per child slot, windows of 5 and 64: a fold into a
  pair 0.57 and 0.16 ns, a fold over pairs of tap and input by a word 0.45 and 0.16
  (it was 3: the passes in C).
- **`reduce` and `scan` over tuples** (2026-12-02): their values may be tuples of
  numbers, up to four words (a plan for each word, of the words of two values, so eight
  arguments), in `numeric.md`'s orders. The fused nested loop's reduction is generalized
  to values of several leaves (`DReduceLeaf`: a stack of trees a leaf), within segments
  and at a root, where the root space is the one segment of one parent
  (`Blocks.tupleReduceLoop`, one call for the whole reduction); a scan has a loop of
  its own (`Fuse.scanTupleLoop`). Without the JIT both run the plans an element at a
  time (`unison_numeric_loop_reduce_tuple`, `scan_tuple`). Nanoseconds an element at
  100,000, JIT on / off: a reduction of pairs 0.26 / 39; a scan of pairs 1.3 / 94;
  `fibsByMatrix`, a scan of 2 by 2 matrices, 4.2.
- **Child slots stored by the fused nested loop** (2026-12-02): a write or collect from
  a child space (not only the packed form) is the fused loop's under the JIT: after a
  parent's nodes, a loop over its segment stores the child nodes the results read, the
  call's slots one after another in scratch with room for 65,536 (a gap a word beside
  it, made a mask after the call). A segment that doesn't fit ends the call before it;
  one longer than the room is the generic path's. The results then take each call's
  slots as they took the blocks' passes. With scans within the segments too. Per child
  slot, windows of 5 and of 64 written flat: 0.82 and 0.49 ns (3.2 and 2.8 in blocks);
  running sums within windows written: 0.79 and 0.54 (3.7 and 3.2); filtered and
  collected: 0.93 and 0.83 (3.3 and 3.0).
- **A loop of tuples is a tuple of loops** (2026-12-02): tuples were a side structure in
  the walk compiler (a node's extra blocks, their shape, their tags, their descriptions
  for a fused loop, each in a table of its own), which each operation was taught about
  separately. Now each node of the graph is lowered once (`Blocks.Low`) to a leaf for
  each word of its values, and everything after (the passes, both fused loops, the
  results) sees leaves only: a leaf has its pass, its gaps, its tag, whether it is
  Booleans, and its description by the positions of other leaves. `map`, `zipWith` and
  `filter` are one case for any shapes of arguments and result; a fold's, scan's or
  reduction's leaves are the words of its state. Same answers and the same speeds; the
  tables are gone. With it, `scan` and `scanLeft` of tuples within segments are the
  fused nested loop's too (a segment scan's description is a leaf of several, as a
  fold's is); without the JIT those two are the generic path's.
- **L5 has begun** (2026-11-30): nested spaces in blocks, in C; see L5's section.
- **The fused nested loop** (2026-12-01): under the JIT a walk with a child space is one
  loop over the parents with each segment's loop inside it
  (`Unison.Runtime.Loop.Nest`), storing nothing the size of the child space; see L5's
  section. The sliding mean of 5: 2.0 ns an output, was 13.3. CSR times a vector, 10
  nonzeros a row: 0.57 ns a nonzero in the caches and 0.83 at a million nonzeros, was 4.1;
  the loop written by hand in Unison under the JIT is 2.3 to 2.5.
- **A write's walk compiled once** (2026-12-01): a write was compiled as a direct walk,
  and when that could fail once started (any gather, any child space) compiled again as
  a staged one. Now once, staged if it has to be (`Blocks.forWrite`). A nested run's
  fixed cost: 5.3 µs for the sliding mean, was 6.7.
- **Where a nested run's fixed cost is, timed** (2026-12-01): the sliding mean's 4.9 µs a
  run (after a loop that is already compiled stopped having its shape checked again,
  0.5 µs) is, in microseconds: the run's setup in `Loop.hs` (the graph, depths, the
  scalars, the coroutine) 1.1; the walk's analysis before its nodes (order, lengths) 0.4;
  its nodes compiled 0.7; what the results read and the scratch 0.6; the loop's
  descriptions, key and table 1.0; the nodes built and the short way's two looks, about
  0.6 outside those; and the 200 outputs themselves 0.5. No part is most of it, so the
  cache by shape has to skip all of the analysis to matter: keyed by the graph's shape,
  giving a function from a run's arrays and numbers to the bound loop.
- **L6 has begun** (2026-11-30): tuples, ifs and captured functions in plans; see L6's
  section.
- **Counts and sums in folds** (2026-12-02). A function that gives a tuple had, for each
  word, a plan with the steps of every word; each plan now keeps only the steps its own
  result needs (and any step that can fail). With that, a word of a root fold's
  accumulator that the function only adds a number to (a count) or only adds a word of
  the element to (a sum, by `Nat.+` or `Int.+`, which wrap the same in any order) takes
  no step per element when no other word reads it: the count is its number times the
  block's live slots, the sum a C sum of the block. The other words are folded together
  as before, with the peeled words passed through. So
  `Loop.fold (0, 0) (cases (k, s), x -> (k + 1, s + x)) xs` at 100,000 elements is 130
  ps an element with the JIT off (it was 35,700) and with it on (it was 309), and
  `Loop.fold 0 (+)` is 84 (it was 458 under the JIT). The pruning alone made the other
  tuple folds 2 to 4 times faster without the JIT (a triple of count, sum and a mixed
  word: 85 to 21 ns). Not done: the same within segments and for `scanLeft` (a scan
  needs each slot's value), and Float sums (their order matters).
- **No plan run per element without the JIT** (2026-12-02). Two parts.
  *Folds and `scanLeft` of a root, of a word or a tuple:* each word of the accumulator
  that no other word reads has its plan split. The part the accumulator isn't in is a
  plan of its own, run over the block as a map is, into a buffer `t` (or it is a word of
  the element, or a number). The carried part, when it is one operation `acc op t` or
  `t op acc`, or `acc * c + t`, or a comparison of `acc` and `t` that chooses one of
  them (a least or greatest), is a serial loop in C for that operation, the accumulator
  in a register of its type (`unison_numeric_loop_fold_serial`; in order, so Floats
  round as the fold does; with outs for `scanLeft`). Counts and wrapping sums stay
  closed forms, for folds. The words left (the accumulator through two operations, words
  that read each other as in `fibs`, an operand that can fail) are folded together as
  before. *Everything else that runs a plan on single words* (those joint folds, folds
  within segments, the ends of reductions and scans, reductions and scans of tuples)
  now evaluates it step by step on words from ops.h's expressions (`scalar_run`), not
  through the block kernels on arrays of one element. At 100,000 elements, JIT off,
  nanoseconds an element before and after: a count and sum 36.8 to 0.09;
  `s + x * x` on Floats 15.3 to 0.87; `acc * 31 + x` 15.0 to 0.88; a Float sum 10.7 to
  0.66; a greatest by `if` 16.0 to 0.47; `fibs` 27.5 to 9.1; a count, sum and mixed word
  86.4 to 0.95; a sum of squares and a greatest 61.9 to 1.3; `scanLeft` of `s + x * x`
  26.1 to 1.3. Under the JIT the fused loop is as it was. Not done: the serial loops
  within segments (they are on `scalar_run`, about 6 ns a plan), and a faster
  `scalar_run` (its values go through memory between steps, which is most of its 6 ns).
  Seen on the way: the JIT's fused fold of a greatest of Floats by `if` is 2.3 ns an
  element, five times the serial loop's; and `collectBoxed` of a loop of tuples kept
  only each tuple's first word in blocks (fixed; the generic path was right).
- **After that** (2026-12-02). *Folds within segments* whose words are each carried by
  one operation: the other operands for all a block's child slots at once, then a serial
  loop over the segments for each word (`unison_numeric_loop_seg_fold_serial`); a tuple
  of such words no longer goes a parent at a time, and takes gaps. *A block of parents
  in passes* (a child space without the fused loop) is sized by the block before, from
  128 parents, so that its child slots half fill their scratch: it was 1,024 parents
  whatever the segments, and a mean segment over 64 slots sent the run to the generic
  path (windows of 256: 560 ns a slot, now 2.0). Mean segments over 512 still do
  (blocks are multiples of 128). *Under the JIT,* a fold's or tuple fold's accumulator
  that is a Float is carried as a double, and a plan's body is inlined into its loop
  before the other passes (`always-inline,default<O2>`): simplified on its own, where
  every value is a word, a Float least or greatest by `if` kept its accumulator in an
  integer register and crossed to a float one for every comparison (2.34 ns an element,
  now 0.46; with a sum of squares beside it 2.38, now 0.68).
- **Against numpy** (2026-12-02; an M6, numpy 2.5.5 on Accelerate; ns an element at
  1,000,000, JIT on). What it took: *a reduction in the loop's registers*
  (`Fuse.ToRounds`): a reduce of a node only it reads has each round of 128 slots done
  in the walk's loop (sixteen vectors, pairs combined as they are ready, then into the
  eight accumulators, which a pinned array keeps between calls), the slots after a
  block's last round stored for `reduce_finish`; kept by shape (the accumulators stand
  where a scratch's mask would in the table). Sum of squares 0.19 to 0.08, dot product
  0.23 to 0.14, a filtered sum 0.32 to 0.09 (the short way's packed filter no longer
  takes it under the JIT). *The reduce kernels' rounds on vector types*
  (`TREE_REDUCE` in vector.inc; the recursion through arrays came out scalar): a
  greatest of an array 0.42 to 0.06, with and without the JIT. *The convolve loop*
  keeps each output's accumulator in a register across the taps, eight outputs at once
  (it was a pass over a block for each tap): 5 taps 0.62 to 0.34. *A window alone*
  (`recognizeWindow`: every segment the same length, read at the parent's index plus
  the child's) folded, or reduced when shorter than a vector (reduce's order is then the
  lanes' tree of z and a fold), runs on that loop: a sliding mean of 5, 1.95 to 0.63. A
  nested walk no pass of which visits the child space goes in the root's blocks. Where
  that leaves it: ahead of numpy on `a * b + c` (0.25 to 0.35), an `if` (0.12 to
  0.52), a filtered sum (0.09 to 0.71), a greatest and a sum as two runs (0.14 to
  0.17), a cumulative sum (0.20 to 0.55), a sliding mean written as a convolve (0.34 to
  0.49), row norms (0.12 to 0.15), a histogram (1.06 to 1.22), and anything with a
  carried accumulator; behind on `np.dot` (0.02 to 0.08: Accelerate, which ordinary
  vector code on this CPU doesn't reach, and which fuses the multiply and add, as
  `reduce (+) (zipWith (*))` may not), and on the sliding mean written as a reduce and
  a divide against `np.convolve` (0.63 to 0.49). Found on the way and fixed: the short
  way's filter-then-reduce without the JIT packed the elements before reducing, which
  is the reduction (z in the gaps, at their slots) only for an associative,
  commutative operation of whole numbers from its identity; it now takes only those.
  The build recompiles kernels.c only when its own text changes (not vector.inc's).
- **Eight parents at once** (2026-12-02; `Unison.Runtime.Loop.Across`, beside
  `Loop.Nest`). A nested walk whose segments are all one length (known from the graph:
  the lengths' node is a constant) can be stepped through eight or sixteen parents at
  once, a child slot of each at a time, every value of the child space a vector across
  the parents. Each parent's fold is still from the left and its reduction in reduce's
  order (the order is over a parent's own slots), so the bits are the same; a
  reduction's binary counter (four levels, eight lanes) holds vectors and is in memory.
  It suits a run whose parents read slots that lie together across them: the same slot
  for all (one load, broadcast) or eight in a row (one load of a vector), which each
  group finds once before its segments for a slice under a parent's value and for a read
  whose index is a parent's value and a stride times the child's index
  (`planScaledSum`). A matrix product is the case: under a row's outputs `a[i, k]` is
  one slot and `b[k, j]` the next along its row. The walk asks the loop about its first
  eight parents (`probeAcross`) and takes `Loop.Nest`'s loop otherwise (each parent
  reading a row of its own would be gathers here). Groups: sixteen parents (two
  vectors) or eight with every read together, eight with gathers, then one at a time;
  32 at once ran out of registers and was slower. The loop kept by shape is the first
  run's choice (`rcEither`). An n by n product, ns a multiply-add, at n = 64, 200, 500:
  written as `reduce (+) (zipWith (*))` with `b` read down its columns 0.46, 0.44, 0.43
  before and 0.17, 0.17, 0.22 now; as a fold by `Float.mulAdd` 0.09, 0.10, 0.12 (0.38,
  0.50, 0.65 on the other loop). numpy: `einsum('ik,kj->ij')` 0.10; `a @ b`
  (Accelerate) 0.004. What is left is not in the inner loop: every row of outputs
  sweeps all of `b` (the time grows with n), and the order of parents within a call is
  fixed, so there is no blocking for the cache (see the next entry); a reduction's
  stack in memory costs about as much again as its arithmetic.
- **Rows of parents in strips** (2026-12-02; `Loop.Across.runAcross`). The parents the
  loop above takes together are often in rows: along a row the first indices of what
  they read go up by one or stay the same, and at the next row those that go up start
  again (a matrix product's outputs). Taken in their own order, each row of outputs
  sweeps all of `b`. A block is now done in strips: sixteen parents of each row of the
  block before the next sixteen along, so a strip's part of `b` (sixteen columns)
  stays in the cache for every row. A parent's result is its own, so the order
  changes no answer; the loop refuses when it writes an array it also reads. The loop
  finds the rows' length itself (a call with -3: the first parent at which a read's
  first index stops going up by one, if those are back where they began), and only
  when a row's parents read at least 16,384 slots between them (less is in the first
  level cache in any order). A call still does only so many child slots: it says
  where it stopped (-2: the block's words hold the strip and the row) and is called
  again, and the block's results count when every strip is done. A row whose length
  isn't a multiple of sixteen ends with its last sixteen parents, some for the second
  time. A group that doesn't fit (lengths differ, a read not together) gives the
  block back to be done in order. Results that are only copied out (a staged write,
  a collect) now come in blocks of up to 65,536 parents (`acrossBlock`) under this
  loop, of whole rows; otherwise the rows taken make the block a multiple of 128.
  Found on the way: `copyMask` took a block's base to be a multiple of 64, which
  whole rows aren't; it goes bit by bit then. The n by n product, ns a multiply-add,
  at n = 64, 200, 500, 1000, 2000: the fold by `Float.mulAdd` 0.08, 0.10, 0.12, 0.13,
  0.16 before and 0.09, 0.07, 0.07, 0.10, 0.12 now; `reduce (+) (zipWith (*))` 0.16,
  0.17, 0.21, 0.17, 0.21 before and 0.18, 0.15, 0.18, 0.17, 0.19 now (its stack in
  memory is most of its cost, which strips don't touch). At 1000 and up a strip of
  `b` (a slot every n) was still past the first level cache and a page a step: the
  next entry.
- **Long segments a stretch at a time** (2026-12-02; `Loop.Across`, `stretchSlots`).
  Under strips, when the segments are 256 slots or longer, each strip is done 128
  slots of the segments at a time: every row of the block through one stretch before
  any goes on to the next, so the strip's part of a stretch (128 slots of sixteen
  columns) is in the cache for all of them. A row's accumulators are kept between
  its stretches in a buffer the driver gives the loop: a fold's word for each parent,
  a reduction's eight (128 is a round of `reduce`, where its trees are whole; the
  call's own copy is filled from the buffer and written back, since pointing the loop
  at the buffer cost a third in the reduction's speed: the compiler then can't tell
  what its stores touch). Each parent's order over its own slots is as it was. The
  loop tells the driver the segments' length and what a row keeps when it finds the
  rows' length. Stretches of 512 and 256 were faster below n = 1000 by a few percent
  and slower at 2000; 128 is level. The product, ns a multiply-add, at n = 64, 100,
  128, 200, 500, 1000, 2000: the fold by `Float.mulAdd` 0.088, 0.086, 0.074, 0.065,
  0.068, 0.067, 0.068 (numpy's `einsum` 0.10 to 0.13; `a @ b`, Accelerate, 0.003 to
  0.009); `reduce (+) (zipWith (*))` 0.19, 0.18, 0.18, 0.16, 0.16, 0.16, 0.16. The
  reduction at 64 was 0.16 before strips and stretches, neither of which it takes at
  that size: the loop's other paths cost it a fifth there, and why isn't known. (The
  reduction's trees in memory were taken up next: "Reductions' trees in the loop's
  values".)
- **Reductions' trees in the loop's values, parents taken together** (2026-12-02;
  `Loop.Across`). A reduction there took a slot of every lane in turn, so each lane's
  partial trees (four levels, and an accumulator) were live at once: forty vectors, in
  memory, behind a counter's branches. Now a group whose reads all lie together and
  that has no fold does its whole vectors a lane at a time: the lane's sixteen slots
  of a round (every eighth slot) are read and combined in their tree as straight-line
  code, the partial trees (four at most) the loop's own values, and the result goes
  into the lane's accumulator; then what is left of the whole vectors in trees of
  eight, four, two and one, each into the accumulators, as reduce's order has them.
  It is the same tree: only which lane's part is done first differs. The slots after
  the last whole vector go one at a time as before. One thing had to go with it: a
  read asked at every slot whether it was of a vector or of one slot for all the
  parents (a branch: 64 a lane, which held the speed where the counter had it), so
  the code is made once for each way a group's reads can lie (up to two reads: four
  ways, chosen once a group) with a version that asks for the rest (more reads, or
  the two halves of a group differing). The loop's IR is over twice the size and
  takes 290 ms to compile where it took 130. The n by n product by `reduce (+)
  (zipWith (*))`, ns a multiply-add, at n = 64, 100, 128, 200, 500, 1000, 2000: 0.19,
  0.18, 0.18, 0.16, 0.16, 0.16, 0.16 before and 0.12, 0.11, 0.13, 0.08, 0.09, 0.09, 0.09
  now (the fold by `Float.mulAdd` is 0.09 to 0.07; numpy's `einsum` 0.10 to 0.13).
  At 128 a lane's sixteen rows of `b` are 8 KB apart, which the first level cache
  takes badly. (A parent at a time, and a fold beside the reduction: the next entry.)
- **Rows a parent at a time: trees in the loop's values, Floats in folds, rows as
  slices** (2026-12-02; `Loop.Nest`). Three things, found by measuring each row of an
  array reduced and folded (1,000,000 elements, ns an element, JIT on; a flat sum of
  squares is 0.077):
  - *A fold's Float was carried as a word*, through an integer register and back each
    slot, as the flat loop's was before 2026-12-01: now as a double where the word's
    plan gives a Float (`planFloat`). The greatest of a row by a fold: 0.51, 0.99,
    1.78, 2.30 for rows of 16, 64, 250, 10,000 before; 0.32, 0.24, 0.33, 0.42 now
    (what is left is the chain of compares, a row at a time).
  - *A row read at the parent's number times a number plus the child index* (`r * len
    + t`) was a gather with its index made and checked a vector at a time; a read at a
    parent's value plus the child index was already a slice under each parent. Now
    that is one too (`rowRead`: checked once a parent, the product not to wrap; the
    index's node isn't made). A row's sum of squares read so: 0.34, 0.31, 0.29, 0.29
    before; as the slice below after.
  - *A reduction's whole vectors by trees made as the code is*, as `Loop.Across` has
    them: a round's sixteen vectors read and combined in their tree, then into the
    accumulators; what is left in trees of eight, four, two and one. No stack in
    memory, no count. (Where a scan is among the reduction's nodes its running value
    wants the vectors in turn: those keep the old way.) A row's sum of squares: 0.20,
    0.13, 0.12, 0.12 before; 0.15, 0.08, 0.07, 0.07 now, which is the flat loop's.
    Row norms of rows of 250 in the numpy table: 0.12 to 0.07 (numpy 0.15).
  Looked at and left: a fold beside a reduction where parents are taken together
  (`Loop.Across`, which then keeps its counter). The n by n product's sum over its
  greatest product is 0.195 at n = 200 where the sum alone is 0.08 and the greatest
  alone 0.10: two passes, which is what trees for the one and slots in order for the
  other would be, are no better than that.
- **Folds of rows, eight rows at once** (2026-12-02). A fold is a chain: a row at a
  time (`Loop.Nest`) goes a slot a compare, however wide the machine. Rows of one
  length now go by `Loop.Across` whenever the walk has a fold (it was only when the
  parents' reads lay together), eight rows' chains in flight; and where a group's
  parents each read slots of their own, the read is eight loads from the parents'
  first indices (words kept from the group's start) in place of a gather, which took
  each address out of a vector. The greatest of a row by a fold, rows of 16, 64, 250,
  10,000, ns an element: 0.30, 0.24, 0.33, 0.42 a row at a time; 0.18, 0.15, 0.13,
  0.20 now. A sum of squares over the greatest: 0.39, 0.29, 0.37, 0.48 to 0.29, 0.21,
  0.18, 0.24. `h * 31 + x` over rows of 250: 0.68 to 0.48. (The switch alone, with
  the gather, was 0.23 to 0.30 for the greatest.) A loop whose IR doesn't compile is
  never ready, and its walk stays in passes with the right answers: a name defined
  twice here did that to every stridden read for a while, and only the timings
  showed it. Left: rows whose lengths differ, a row at a time.
- **Lambdas of any width** (2026-12-02). A plan took eight words: a lambda's captured
  numbers and the leaves of its arguments, the parameters of every plan's function in
  a loop's IR and the size of plan.c's tables. Past that a fold or a reduction of
  tuples was the generic path's, and a lambda with many captured numbers had them in
  its plan as constants (planned each run, a loop compiled for each value). Now a
  plan's function has as many parameters as the plan reads (`planArity`; a call
  passes that many, `planFit`), under the JIT a loop's values are the function's own
  whatever their number, and captured numbers are always the plan's first arguments,
  read from the loop's table. Without the JIT plan.c's tables are as long as the plan
  (an argument is an array where its table has one, else a number: no mask of 64),
  and the entries that took eight or four arrays (the plan over a block, the folds,
  reductions and scans of tuples; the JIT's loops for those too) take a list of them:
  a `MutableArray#` of the arrays, which an unsafe foreign call gets as pointers to
  their heap objects (`PrimArray.ArrList`; the bytes are `arrPayload` in). The
  caps of four words on a reduction's or scan's value and eight on a fold's are gone
  with it. Measured at 100,000 elements, ns an element, JIT on and off: a map by a
  lambda of ten captured numbers 0.65 and 2.6; a fold of six words over elements of
  five with three captured numbers 1.7 and 45; a reduction of values of six words 1.6
  and 80 (without the JIT these go a plan run an element, as every fold whose words
  read each other does; a fold of two words over one is 0.6 and 23). What they cost
  on the generic path before wasn't measured.
- **A loop that doesn't compile fails the run** (2026-12-02). A loop LLVM refused was
  never ready and its walk stayed in passes, with the right answers: the tests passed
  and only the timings showed it. Now the refusal is kept
  (`PrimitiveArray.Fused.refusal`) and the next use of any loop fails with LLVM's message:
  at once under `eager`, as soon as the compile thread has got to it under `on` (so a
  short run under `on` can end first; the transcripts' `eager` runs are the check).
  `UNISON_LOOP_REFUSED=ignore` runs the passes for that shape, as before. Checked by
  an undefined value put into the nested loop's IR: `numeric-loops` failed under `on`
  and `eager` with the line named, and passed with the JIT off.
- **Three smaller things** (2026-12-02), from the list of what was left.
  - *A reduction over a scan, a parent at a time* (`Loop.Nest`) kept its partial trees
    in memory, by a count, because a scan's running value goes from one vector to the
    next. The trees made as the code is are written in the vectors' order, so the
    running value is handed from each leaf to the next (and through the stages of
    eight, four, two and one); the path with the stack is deleted.
  - *The loop that takes parents together* has the general way only for its group of
    eight parents (what is left over of a block after the sixteens; strips never use
    it): 8 rows of 4,096 are 0.182 ns an element with it and 0.183 with the four ways,
    and the loop compiles in 260 to 290 ms where it took 330 to 345.
  - *Without the JIT, a plan run an element* (`plan.c`: the folds whose words read
    each other, the ends of reductions and scans) read the plan's own words for every
    element: how many arguments, each operand's class and where it is. Now a plan is
    laid out once in its scratch (`scalar_ready`: one table of the arguments, the
    numbers and the steps' results, and each step's three places in it), and a run is
    one pass over the steps (`scalar_go`). At 100,000 elements, ns an element: a fold
    of two words over one 22 to 14, of six over five 45 to 28, a reduction of values
    of six words 80 to 38. Tried and not kept: the accumulator kept in the plans'
    tables between elements (the fold of two words 14 to 11, of six 28 to 31).
- **Against the reference implementation** (2026-12-02). The tests compared the runtime
  with the reference's examples (their results copied from it) and with models written for
  them over lists, one for each operation, which share their author's reading of the
  design. `numeric-loops.md`'s last section loads the reference itself,
  `docs/design/numeric-loops.u`, unchanged, into a branch of its own with the few base
  names it uses defined there, and brings it in as `lib.ref` (so there is one reference,
  and its 48 examples run too). Making it load took two changes that still typecheck
  against base: `scatterWith`'s function annotated pure, and its loop a `match`. Then 200
  random pipelines built both ways
  from one seed: a root of 0 to 300 slots or on both sides of the blocks, nodes of it, child
  spaces (expands, broadcasts, a child zipped with an expand of its own, of its shape or
  not), reductions and folds up to the root and the scalar, scalars spread back down, some
  lambdas the generic path's and some capturing values. Every node's slots, gaps
  included, must agree, and the last nodes' writes, scatter, collects and a run of several
  results together; where one side raises the other must. All agree. Checked by breaking
  the reference: the lanes' tree in another order, `scanLeft`'s accumulator reset at a
  gap, `index` a gap at a gap, `reduce` skipping gaps, `broadcast` and `spread` filling
  gaps: each made seeds disagree (rechecked on the loaded file for the tree, `scanLeft`
  and `broadcast`; a break that swaps two lanes `mix` weighs alike goes unseen). It adds
  about 13 s to the transcript without the JIT.
- **Names:** the depths are the builtin types `Loop.Scalar` and `Loop.Nest`; code can write
  `Scalar` and `Nest`, as the design does.

### What is left (2026-12-02)

L0 to L7 are built as far as the sections below say: the builtins the loops replace are
deleted (2026-12-01), and the gaps that left were taken up on 2026-12-02 (Booleans, the
planner's three arguments, tuples, the rest of the child space under the JIT).

**Before a pull request:** the full transcripts proof (`scripts/proofs/transcripts.sh`)
last passed on 2026-12-02, at the commit that added `matrixMultiply`'s transcripts
(the builtin changed the namespace's hashes and counts in 34 of them). Run it again
after anything that touches code other transcripts run.

**Not built:**

- **Threads.** Every loop runs on one core. (A matrix product is 12 to 26 times behind
  Accelerate's `a @ b`, which uses several and its own kernels: a program that wants
  that speed calls `MutablePrimitiveArray.Floats.matrixMultiply`, which is the
  library's when the machine has one, [numeric.md](../numeric.md#matrix-product).)

**Known gaps** (2026-12-02); each is correct today and slow, on the path named:

- **Folds and reductions inside segments, what is left** (L5, after 2026-12-02's
  work). Rows whose lengths differ fold a row at a time (a chain: 0.3 to 0.4 ns an
  element where rows of one length are 0.13 to 0.20). A fold beside a reduction where
  parents are taken together keeps the reduction's counter in memory (0.195 ns for the
  two where they are 0.08 and 0.10 apart; two passes would be no better). Rows of 16
  reduce at twice the flat loop's cost (0.15: what a parent costs, not the tree). A
  matrix product by `reduce` at n = 128 is 0.12 to 0.13 where its neighbours are 0.08
  to 0.11 (a column of `b` is 128 lines 1 KB apart, which is every way of the sets it
  falls in: not the loop's to mend). Looked at again on 2026-12-02 and left: none of
  these is a small change.
- **The loop that takes parents together is slow to compile**: 260 to 290 ms for a
  matrix product's, and 700 to 870 for the largest in `numeric-loops` (two reductions
  of several plans). It is the amount of code: about 1 MB of IR, which LLVM optimizes
  in 0.09 s and turns into machine code in 0.68 (measured with `opt` and `llc` on one;
  half of that is instruction selection, on vectors of eight words). The amount is the
  ways a group's reads can lie (four, and the general one) times a round's leaves (31)
  times the copies (two of sixteen parents, one of eight). The copy of eight now has
  only the general way (Status); the same for the sixteen halves the compile again and
  doubles a matrix product's time (0.08 to 0.15), so they keep theirs.
- **Without the JIT, a fold whose words read each other** runs its plan an element (a
  fold of two words over one is 14 ns an element, of six over five 28; a reduction of
  values of six words 38; they were 22, 45 and 80 before the plan was laid out once,
  Status): L6's split into passes and a carried kernel covers a word carried by one
  operation, not these. What is left of a fold's time is its words going through
  memory between one step and the next.

- **Other fixed sizes** (the eight words a plan took are gone: Status, "Lambdas of
  any width"). A fused loop takes six distinct arrays (`maxArrays`: its function's
  parameters); a walk that reads more is in passes. Without the JIT a plan of more than
  64 steps has no scratch and runs on the generic path. Scans of tuples within
  segments have no blocks in C: without the JIT they are the generic path's. A root
  reduction of tuples under the JIT is one call for the whole space.
- **Anything boxed in an accumulator** (L6): `minIndex`'s `Optional`. And a lambda that
  takes a Boolean (a fold of Booleans, `not` of an element): the planner's arguments are
  words.
- **Inside a child space** (L5). A walk with results both from the child space and
  from the root is in blocks, not the fused nested loop. A `scan` in `scan`'s order under
  a fold, within segments, is in blocks or generic. Short segments whose lengths differ go a parent at a time (those of one
  length are taken together: `Loop.Across`). Without the JIT a fold
  of segments into a tuple goes a parent at a time, and is the generic path's when the
  segments have gaps.
- **More than one child space in a walk, or a deeper one** (L5): the generic path.
- **`scatterWith` by a function with no kernel**, and a scatter into a `Bits` array: the
  generic path. (The arithmetic ones and `scatter`'s "keep the value" have kernels.)
- **The cache by shape** (L2) doesn't keep runs with more than one result, a tuple
  accumulator, Booleans, a `collectBoxed`, a result from a child space, or a computed
  scalar: they pay the analysis each run, 1 to 2 µs, and 5 to 9 when nested.
- **The fixed cost of a run** at small sizes: about 55 ns for each node built (35 to 85
  under the JIT, below), and 0.2 to 0.6 µs a run for the simple operations, so at 1,000
  elements a kernel `map` is 965 ps an element where the builtin was 331. Left as it is
  (decided 2026-12-01).
- **`map (x -> Nat.mod x 7 + 1)`** is 630 ps an element where the builtin's loop was 433;
  the other maps are level.
- **A destination the run reads** is staged whole unless it is read at the slots it is
  written at by a flat map or zip (which the short way runs in place). A write of
  Booleans is always staged.
- **x86-64:** CI checks the answers; nothing has measured the speed. SVE, and the rest of
  [plan.md](plan.md)'s list.
- **Loose ends.** One run of `numeric-loops.md` under `UNISON_JIT=on` failed when eight
  transcripts were started in the same instant, and ten after it passed (two alone, eight
  staggered): taken to be the race between `transcript.fork` runs, without the log to show
  it. (The verifier from the hunt for the JIT crash, and its `ghc-heap` dependency, are
  removed.)

Measurements behind two of these:

- **What a node costs, measured** (2026-12-01): under the JIT the first builder a function
  calls costs about 85 ns and each one after it about 35, where an operation the JIT has
  native code for costs 3 to 5 (`MutablePrimitiveArray.size`, `IO.ref`). The builders are
  foreign functions the code generator has no native version of, so each is a call-out:
  native code hands the frame back, the interpreter runs the call, native code is entered
  again. The foreign call's own work (reading its arguments, the node, its id) is the
  small part. Two ways to remove it, not chosen between yet:
  - **Native builders:** C helpers that allocate the node, as the JIT has for refs and
    arrays. The design stays as it is; the JIT has to know the layout of `Node` and of each
    of the 18 operations' constructors, and check them at startup as it does for records.
  - **Nodes as data:** each operation a constructor of a hidden data type, built by native
    code like any constructor, with no foreign call and no id. A run finds shared nodes by
    the identity of the objects. It changes what makes two nodes the same (today, the
    builder call that made them), so it is a decision about the design, not only speed:
    a compiler that copied a `write`'s construction would make it two writes.
- **Where a nested walk's time went in the C passes, measured** (2026-12-01, before the
  fused nested loop): the sliding mean of 5 cost 13 ns an output, spread evenly over five passes over the child slots (the segments'
  reduce, the gather, the select of the gaps, the child indices, the broadcast), so no
  one pass was worth a kernel of its own: the fused nested loop fixed it (2.0 ns).

### L0: Tests from the reference

- **A transcript, `numeric-loops.md`,** with the reference's examples written against the
  builtins, run with the JIT off and on, the outputs required to be the same and to equal
  the reference's (in `scripts/proofs/transcripts.sh`, as for `numeric-arrays.md`).
- **A graph generator** in the Haskell tests: random graphs over the basis (depths up to 3,
  gaps, empty segments, duplicate indices, checked operations that fail), run through every
  available runner and compared slot by slot, and by the exception raised.
- **Done when** the transcript runs against the generic path (L1). (Done; the generator
  moved to L3.)

### L1: The builtins, and the generic path

- **Types:** `Loop g d a`, and the phantom `Scalar` and `Nest d`, in
  `parser-typechecker/src/Unison/Builtin.hs`. `Loop` is an opaque runtime value.
- **Nodes:** each of the 18 operations is a foreign function that allocates a node: a fresh
  id, the operation, its arguments (closures, arrays, child nodes). Nothing runs. `range` and
  the other derived operations are library code over these.
- **The generic path materializes,** which is fine for a definition. `Loop.run` evaluates the
  graph node by node in topological order. Each node's slots are a boxed array of
  `Optional` values plus its shape (segment sizes, level by level); the structural work
  (`scalar`, `expand`, `index`, `broadcast`, `spread`, shape checks) is Haskell over those
  arrays. The nodes that call user functions (`map`, `zipWith`, `filter`, `reduce`, `fold`,
  `scan`, `scanLeft`) are generic loops written as intermediate code, the way `MPA.map`'s is
  in `Builtin/Numeric.hs`: a builtin that calls the closure once per slot and calls itself.
  Materializing node by node needs no walks: a reduction spread back into its own loop is
  just a node computed before the nodes that use it.
- **Semantics to get right here,** since every later path copies them: every read before
  any write (copy an input that a `write` destination aliases away from its position), a
  `collect`'s new array readable in the same run, overlapping `write`s raise, bounds checked
  first from a scalar or a root and partial from a nested space, `scatter`'s indices checked
  first, `run` raising on a gap, which exception is raised (decided; see Decisions).
- **How it was built** (`Unison.Runtime.Loop.Graph`, `Unison.Runtime.Loop`): a loop is a
  graph node in a foreign value. `Loop.run` is intermediate code that drives a coroutine:
  the Haskell evaluator runs until it needs a Unison function applied, returns the call, and
  is resumed with the result. Writes are queued and done after every node is computed; two
  writes whose indices meet raise first. Each node is computed once, by id, so a write
  reached twice is one write.
- **Done when** L0's transcript gives the reference's results. (Done.)

### L2: Seeing the graph

- **The walk:** from the result, merge nodes by id, order them topologically, give each node
  its space (depth and a space id: the scalar space is one; roots compare by length; other
  nested spaces by their `expand` node).
- **The walks of a run:** a node that uses a reduction of a loop together with that loop, or
  anything in its space (`spread` or `broadcast` of a `reduce` back down, as in
  `centered`), cannot run in the walk that computes the reduction. Cut the graph there:
  each walk's results are the next walk's arguments. Without such a dependency, one walk.
- **The plans:** each lambda through the planner, as compiled lambdas do now. A node whose
  lambda does not plan, or whose element type is not a primitive (after L6, a tuple of
  primitives), sends the graph to the generic path.
- **The shape:** the graph's structure and plans, with literals and captured values
  numbered out as arguments, encoded as words (as `encode` does for a plan). Cached by the
  identity of the closures' code, so a `run` in a loop skips the walk after the first time.
  This removes most of today's 0.6 µs per call.
- **Space checks:** equal ids pass at once; otherwise lengths are compared while running.

**As built** (2026-12-01, `Unison.Runtime.Loop.Shape`): the cache is filled by the analysis,
not by a second compiler. Each number in a fused loop's table carries where it came from
(`Fuse.Src`: a number of the code, a captured value of a node's function, a scalar node's
value, an array's size, a starting value, the write's offset, a sum of those, or the run's
own scratch), and so do the offsets of the slices the analysis checked. When a run was one
write by one fused loop (or one reduction, fold, collect or scatter of the values one
fused loop stores, which then takes them block by block as it does in a walk), and its
scalars were all numbers given outright, that is kept under the graph's shape:

- **The shape** is the graph in order: each operation and how the nodes are joined, each
  function's code and whether its captured values are numbers (up to the eight arguments
  a plan takes) or functions that capture nothing (their codes), each array's kind and
  which arrays are the same array, and the types of the starting values and scalars. It
  leaves out every number.
- **A hit** reads the graph once for its shape, looks the shape up, fills the table from
  the nodes, checks that the lengths agree and that each slice and the write are inside
  their arrays, and runs the loop: into the destination when the walk was direct, into
  scratch and a staged copy when it could fail. If a check fails or the loop reports a
  failure, the general path runs and raises what it should.
- **Not kept:** a graph with more than one result, a `collectBoxed`, a fold whose
  accumulator is a pair, a result from a child space, a computed scalar, a function that captures more than plans take as arguments or a function that
  itself captures, and any walk that wasn't one fused loop. (A destination the run also
  reads is kept: its write is staged whole, and which arrays are the same is part of the
  shape.)
- **`UNISON_LOOP_SHAPE=verify`** runs the analysis every time and raises if the kept loop,
  its arrays or its table differ from what the analysis finds, or if the cache refused a
  run the analysis took (`off` turns the cache off). `scripts/proofs/transcripts.sh` runs
  the loop transcripts this way; `numeric-loops.md`'s "Loops kept by shape" runs nine
  shapes 60 times each with other arrays, lengths, offsets and captured numbers, and then
  with slices and writes out of bounds.

A hit of the sliding mean (200 outputs, 2.1 µs a run) is: reading the graph for its shape
0.5 µs, the lookup 0.1, the table and checks 0.3, scratch and the loop's 200 outputs 0.6,
and 0.6 outside it (the nodes built, the call). CSR's (12 nodes, 3.8 µs for 100 rows):
1.0, 0.2, 0.25, 0.7, and 1.6 outside.

### L3: Blocks in C, root spaces

The runner without the JIT: the graph over blocks of 1,024 slots of one root space.

- **The graph generator** (moved from L0): random graphs over the basis (depths up to 3,
  gaps, empty segments, duplicate indices, checked operations that fail), run through every
  available runner and compared slot by slot, and by the exception raised.

- **Each node is a pass** over the block, from the kernel library: elementwise steps as
  today; `filter` a mask byte per slot; `read` a gather; `index` the block's offsets;
  `spread` a constant, the scalar from an earlier walk or a literal.
- **Gaps** are a mask beside each value block; elementwise passes compute every lane, and
  a checked step counts failures only in live lanes.
- **Reductions and writes:** `reduce` carries `numeric.md`'s accumulator across blocks (1,024 is a multiple
  of 128, so the rounds line up), with `z` selected into gaps; `write` a masked store;
  `collect` a compress into a growing buffer, or one allocation when bounded; `scatter`
  in order after its index check; `scan` carries its running value across blocks; `fold`
  and `scanLeft`, serial, carry their accumulator across blocks.
- **Walks** run in order, each over the arrays as they were before the run; writes wait for
  the last.
- **Done when** every root-space graph from the generator gives the generic path's results,
  and the benchmarks of today's single operations are no slower.

**As built** (`Unison.Runtime.Loop.Blocks`, the loop passes in `cbits/numeric/plan.c`):

- **The runner is Haskell over C passes**, inside the generic path's coroutine, so a result
  it can't take (a lambda that doesn't plan, values that aren't words, a deeper space, a
  step that would fail, an index out of bounds) is computed by the generic path instead, and
  the run still gives the reference's answer. Blocks are 4,096 slots.
- **A walk** computes the results over one root space whose scalars are known: reduce, fold,
  write, collect, collectBoxed. A reduction spread back into its own loop is an earlier walk.
  Only the passes whose values something reads run: a read at `i + c` is a view of the array,
  checked once, and reads no index.
- **reduce** runs `numeric.md`'s order for any planned function (the tree by levels, each a
  plan run on the even and odd vectors), with its own loop for `Float.+`, `Nat.+` and
  `Int.+`. **scan** uses the kernels of `Float.+`, `Nat.+` and `Int.+`; any other function
  goes to the generic path. **fold** and **scanLeft** are serial, one plan run per slot.
- **Writes** are done in place when the walk can't fail once started (every read a slice, no
  checked step) and the run doesn't read the array: that walk is deferred to the end of the
  run, and a gap-free `map`, `zipWith` or `scan` that only it reads writes straight into the
  destination. Other writes are staged and done with the run's other writes. Walks are off
  when an array is written twice, so the generic path checks overlaps.
- **Tests:** `numeric-loops.md` has random pipelines over a root space, checked against list
  models at lengths around the blocks; it is run with the kernels off (every loop generic)
  and with the JIT on, with the same output. The generator therefore lives in the transcript,
  not in Haskell.

**Benchmarks** (picoseconds per element, M6, JIT off, `numeric-benchmarks.md`'s method; the
builtin, then the loop):

| | 1,000 | 100,000 | 10,000,000 |
| --- | --- | --- | --- |
| reduce Float.+ | 254 / 1,127 | 64 / 83 | 81 / 84 |
| map (x -> 2.0 * x + c) into an array | 1,215 / 1,632 | 259 / 289 | 278 / 388 |
| zipWith (x y -> x * y + c) | 1,284 / 2,135 | 316 / 348 | 347 / 399 |
| scan Float.+ | 390 / 1,222 | 191 / 210 | 189 / 214 |
| filter (x -> x < c), collected | 2,320 / 2,934 | 1,471 / 1,549 | 1,671 / 1,579 |
| filter, map, reduce | 3,208 / 3,781 | 1,488 / 1,732 | 1,554 / 1,748 |

**Left:**

- **Per-run cost** and **the gap at large sizes** on `map` and `zipWith`: both taken up on
  2026-12-01, see the status above (the gap was mostly the benchmark; the per-run cost has
  the short way for the commonest graphs).
- **scan by a planned function** that isn't a recognized builtin, and Boolean values.

### L4: The fused loop, root spaces

The JIT's runner: one loop over vectors of eight, generated from the shape, as `loopIR`
does for a plan now.

- **A lane mask per vector,** cleared by `filter`, combined by `zipWith`.
- **Checked operations** reduce `fail & mask`; a real failure stops at the start of its
  vector and reruns it a lane at a time, for the exact error.
- **Reductions and writes:** `reduce` keeps the tree registers of `numeric.md`'s order (trees of up to 16
  vectors, then the step down, then the lanes); `write` a masked store; `collect` a
  compress-store (`vpcompressq` on AVX-512; on NEON a table lookup, or a popcount-advanced
  store); `scatter` scalar, in order.
- **Several results** in one loop, one accumulator each.
- **`fold` and `scanLeft` of a root** are one serial segment: a scalar loop in the fused
  code, at the speed of today's `foldLeft` (about 0.94 ns per element); they vectorize only
  across segments (L5).
- **`spread`** is a register broadcast once before the loop.
- **Walks:** a reduction spread back into its own loop (`spread`, as in `centered`) splits
  the graph into walks, in order, each reading the arrays as they were before the run. The
  split is part of the shape.
- **Done when** the generator's root-space graphs agree with L3 at every ISA level, and the
  benchmarks show a three-stage pipeline (`filter`, `map`, `reduce`) at about one stage's
  cost.

**As built so far:** each node of a walk has a description of how a fused loop computes it
(iota, a slice, a gather, a plan with its captured values, a filter, a spread). When every
pass a walk needs has one and the JIT can compile, the passes become one loop over the block
(eight lanes and a mask per node in registers, a scalar tail), storing only what the results
read, into pinned scratch or straight into a write's destination; the results run as in L3.
Its key is the walk's structure and each plan's numbered encoding; numbers come from a table. A `fold` or `scanLeft` of a root has a fused
loop of its own under the JIT (a scalar loop through the plan's one-element function, the
accumulator in a register): 1.25 ns an element against `MPA.foldLeft`'s 3.6 (JIT on; 15 against
109 without).
A walk with nothing to compute (only views of arrays) isn't fused. `numeric-loops.md` under
`eager` compiles 54 such loops, refuses none, and gives the same output. Picoseconds per
element at 10,000,000 (the builtin, then the loop, JIT on): reduce `Float.+` 84 / 86, map 129 /
181, zipWith 173 / 249, scan 190 / 229, filter then collect 567 / 499, filter, map, reduce 534 /
487. Reductions and folds in registers are next.

### L5: Nested spaces

- **In C first:** a child space is walked segment by segment under its parent's slots, the
  segment in blocks. `expand` turns lengths into segment bounds; `broadcast` holds the
  parent's value for the segment; `reduce` reduces each segment in `reduce`'s order; `fold`
  folds each segment serially; `scan` and `scanLeft` restart per segment.
- **Then the fused loop, long segments:** the parent loop scalar, the segment's loop over
  vectors; a segment's reduction in registers; output offsets a running sum of lengths.
- **Then short segments:** eight parents at once, inner step `k` live where the length
  exceeds `k`, a prefix sum of lengths for compress-stores; chosen per vector of parents by
  the sum of their lengths. Both strategies give the same bits, since the order is by path.
  `fold` and `scanLeft` always take this one: serial within a segment, eight segments at once,
  which is how `convolve`'s kernel runs now (`Loop.convolve`'s segments all have `kLen`
  slots, so no lane idles).
- **Child-space bounds:** `collect` bounded by the parent's length where lengths are 0 or 1;
  `write` from a child partial, as specified.
- **Done when** the generator's nested graphs (depth up to 3) agree across the runners, and
  the CSR example runs at about the speed of a hand-written C loop.

**As built so far** (blocks, no JIT): a walk can have one child space, from one `expand` of
a root node. For each block of 1,024 parents, the child slots under them (at most 65,536,
else the walk refuses and the generic path runs) are computed in scratch: `expand` and
`index` number each segment, `broadcast` repeats a parent's value, reads gather, plans run
elementwise, `scan` (by `Float.+`, `Nat.+`, `Int.+`) and `scanLeft` restart per segment,
and `reduce` (each segment in `reduce`'s order) and `fold` bring the segments back up to
nodes of the root. The segment loops are C, so short segments cost no call each.
`numeric-loops.md` has random nested pipelines checked against models of segments. CSR
times a vector, 10 nonzeros a row, 100,000 rows: 4.3 ns a nonzero, against 107 ns for the
loop written by hand in Unison, interpreted, and 2.5 ns for that loop under the JIT.

**The fused loop** (2026-12-01, `Unison.Runtime.Loop.Nest`): under the JIT the same walk
is one function: a loop over the block's parents, one at a time, and inside it a loop over
the parent's segment for each `reduce` or `fold` that brings the segment back up. Nothing
the size of the child space is stored, so segments have no cap; a call stops at a multiple
of 128 parents once it has done 262,144 child slots, so that the collector isn't held off,
and the walk's blocks carry on from there.

- **A reduction** runs the segment's whole vectors of 8 through `reduce`'s order with a
  small stack of trees, as a binary counter: a vector is combined with the tree on top
  while the count of vectors is even, sixteen make a round into the accumulators, and what
  is left on the stack at the end is the trees of 8, 4, 2 and 1 in order. Then the lanes'
  fixed tree and the last slots in order. A segment shorter than 8 starts from z's eight
  lanes combined, computed once a call, and is a scalar loop.
- **A fold** is a scalar loop over the segment, skipping gaps.
- **A read at the parent's number plus the child index** (`start + j`, a window or a CSR
  row) is recognized as a slice of the array under each parent: its bounds are checked once
  a parent and its slots are loads, eight at a time. Other reads are gathers.
- **Parents' gaps** (a length that is a gap) give a segment of no slots and a gap for
  the reduction; a `broadcast` of a parent node carries the parent's mask.
- **Within segments too** (2026-12-02): tuples, folds and reductions into tuples, `scan`
  and `scanLeft`; and the child slots themselves, stored for a write or collect.
- **What it doesn't take,** which the C passes still run: results from the child space
  and the root in one walk, a `scan` in `scan`'s order under a fold, the recognized
  `convolve` (which has its own loop).

Picoseconds per child slot, windows of an array reduced by `Float.+` (`reduce`) or folded:

| window | reduce | fold |
| --- | --- | --- |
| 5 | 404 | 397 |
| 64 | 137 | 115 |
| 1,000 | 107 | 371 |
| 100,000 | 109 | 448 |

A flat `reduce` by `Float.+` is 57: the long segments' stack of trees is in memory, where
the flat kernel's sixteen vectors are in registers. A long fold is bound by the latency of
its one chain of additions. `numeric-loops.md`'s "Long segments" checks windows up to 300
long against models, with gaps in the windows and in the parents, sums of floats by their
bits, more slots than one call takes, and a window out of bounds.

**Left:** short segments eight parents at once (above); the long reduction's trees in
registers; `scan` and tuples in the fused loop; depth 3; more than one child space in a
walk; writes and collects from a child space (the generic path runs them). And a nested
run's fixed cost when its loop isn't kept by shape (L2): 5 µs for the sliding mean, 8.5
for CSR. Kept, 2.1 and 3.8, so CSR of 100 rows is 3.8 ns a nonzero and of 1,000 rows 0.7.

### L6: The planner's new forms

- **Tuples split into fields:** a lambda that builds a tuple, and a later node or combining
  function that takes it apart, become one vector per field; a reduction over pairs keeps
  one accumulator per field. A tuple that reaches a result whole is built.
- **A pure `if` as a select,** both branches computed, the condition choosing per lane; a
  checked step in a branch counts failures only in the lanes that take it.
- **`Optional` results** filtered on `isSome` as gaps (optional).
- **Done when** `minIndex`, `positions`, `zipWith3`, `convolve` (its pairs of tap and
  input) and `fibs` (its pair of state in `scanLeft`) compile with no tuple built, checked
  by the generator and by the IR.

**As built so far:** the planner (`Lambda.lambdaShaped`) takes arguments that are words or
tuples of words and gives a plan per field of the result: a pair or unit `Pack` builds a
tuple, a one-armed match takes it apart, a two-armed match of a Boolean is a select of both
branches, and a tail call of a captured function plans that
function's body in place. In the walks a tuple-valued node is a block per field under one
mask: `map`, `zipWith`, `filter` and `fold` (root and per segment) take and give tuples. A
segmented fold runs step t of every segment at once (one plan run over the gathered values),
so short segments cost a plan run per step, not per slot. The walk `Loop.convolve` builds is
recognized and lowered to the convolve runner (`Lambda.convolveRunner`: the fused loop under
the JIT, the taps as passes over blocks without), with no child slots. Scratch is made when
a pass first uses it.

Picoseconds per output (the builtin `MPA.convolve`, then `Loop.convolve`; 5 taps, `mulAdd`):

| | 1,000 | 100,000 | 1,000,000 |
| --- | --- | --- | --- |
| JIT off | 2,368 / 9,886 | 1,584 / 1,916 | 1,772 / 2,602 |
| JIT on | 1,403 / ~9,000 | 613 / 1,383 | 617 / 908 |

A sliding mean of 5 (`Loop.slidingMean`, a nested reduce, not recognized) was 14 ns an
output at large sizes, each child slot going through several passes; the fused nested loop
(L5) makes it 2.0. A nested walk's analysis still costs 5 to 9 µs a run.

**Since** (2026-12-02): plans of eight words; accumulators that are tuples of any nesting,
at a root and within segments; tuples in fused loops; an `if` whose value is used; calls of
known functions; Booleans as a loop's values. See Status.

**Left:** nothing. (Lambdas that take Booleans, 2026-12-03: a loop's Booleans are words
of 0 or 1, which a match whose reference is `Boolean` tests as a bit, and `not` makes one
first; root folds and reductions of Booleans are the walk's now. `minIndex`, a reduce over `Optional` pairs:
2026-12-03, with sum accumulators (L10), a Boolean match of two arms (`&&` and `||`), a
Boolean joined from a computed one and a literal (both as words of 0 or 1), and a
primitive's result yielded within a `let`.)
(`reduce` and `scan` over tuples, `fibsByMatrix`: 2026-12-02, see Status.)

### L7: Removing the higher-order builtins

- **Rewrite their tests and benchmarks as loops:** the higher-order sections of
  `numeric-arrays.md` and the rows of `numeric-benchmarks.md`, each as the loop that replaces
  the builtin, with the same known answers.
- **Then delete** the builtins, their generic loops, the entry points and the `Elementwise`
  and `Convolve` loops (the list above).
- **Done when** the rewritten transcript gives the same answers, JIT off and on, and the
  benchmarks are no slower than the builtins were (the 2026-11-29 numbers).

**As built so far (2026-12-01):**

- **The tests, as loops:** `numeric-arrays.md` has `map`,
  `zipWith`, `zipWith3`, `filter`, `filter.indices`, `foldLeft`, `reduce`, `scan` and
  `convolve` each defined as its loop (nine one-line definitions over the reference's
  `fromArray`, `compact`, `positions` and `convolve`). Every answer is the same, in all four
  modes (interpreter, kernels off, JIT on, JIT eager): the models at every length, the
  kernels' sections, reduce's order, the floats bit for bit. The proof runs it in each mode.
- **What differs, as designed:** in "Checks before writing", a destination that partly
  overlaps an input is not an error (a run reads before it writes), and failures name
  `Loop.read` and `Loop.write`.
- **`scatterWith` is in the basis** (2026-12-01, decided with the tests in hand): a scatter
  that keeps the last value can't combine the values that land on one index, so
  `Loop.scatterWith f dst idx vals` is the operation (`dst[i] = f dst[i] v`, in path order,
  the elements read as the writes happen) and `Loop.scatter` is not a builtin any more: it
  is `scatterWith (_ v -> v)`, defined in the transcript as the reference defines it. The
  basis still has 18 operations. `numeric-arrays.md` runs `scatterWith` through it
  with the same answers.
- **The benchmarks, as loops:** `numeric-benchmarks.md`; see Status for what it showed.
- **Deleted** (2026-12-01): `MutablePrimitiveArray.map`, `zipWith`, `zipWith3`, `filter`,
  `filter.indices`, `foldLeft`, `reduce`, `scan`, `convolve` and `scatterWith`: their types
  (`parser-typechecker/src/Unison/Builtin.hs`), their generic loops in intermediate code
  (`Unison.Runtime.Builtin.Numeric`, which keeps `Loop.run`), the foreign functions that
  checked their arguments and ran their kernels, and the Haskell entry points nothing
  else called (`kernelMap`, `kernelZipWith`, `kernelZipWith3`, `lambdaZipWith`,
  `lambdaZipWith3`, `lambdaConvolve`, the argument checks). What the loops' short way
  runs stays: the kernels of reduce, scan, filter and scatterWith, `lambdaMap`,
  `lambdaFilter`, the convolve runner, and the C kernels the plans call. The transcript
  of the builtins is gone and the one through loops has its name, `numeric-arrays.md`.
  What a loop doesn't do that a builtin did: write into a `Bits` array or read one (a map
  of a comparison into a mask, `filter.indices`' mask): those run on the generic path.

### L8: Speed and the rest

- Per-call overhead on small arrays, measured against the shape cache.
- The aliasing copy, done only where a `write` destination is read away from its position.
- x86-64 runs (CI), SVE vector width, and the remaining items in [plan.md](plan.md)'s list
  that loops make easier (call-site recognition becomes recognizing graphs).

### L9: Pure loops, and Loop.Sink for the writes (built 2026-12-02)

`Loop` loses its ability parameter. A loop reads immutable arrays and is pure; its writes
into existing arrays move to a separate type, `Loop.Sink g r`, which combines
applicatively, so several outputs are still one pass. `Loop.run` becomes pure.

**Why.** The `g` was there for the writes, not the reads: a run already reads every array
as it was when the run started. Without it, loops are usable from pure code with no
`Scope.run` around them, the types are simpler, and the reference loses the list of
deferred writes every loop carried: a loop is a thunk of its slots, and only a sink
carries writes. Reading a mutable array costs an `unsafeFreeze`, free, and is the caller's
responsibility, as are in-place writes; documented patterns and helpers make the common
ones safe.

**The API** ([numeric-loops.u](../numeric-loops.u) has the meaning of each):

```
builtin type Loop d a
builtin type Loop.Sink g r

Loop.read    : PrimitiveArray a -> Loop d Nat -> Loop d a
Loop.run     : Loop Scalar r ->{Exception} r
Loop.collectBoxed : Loop d a -> Loop Scalar (ImmutableArray a)
-- scalar, expand, index, map, zipWith, filter, scan, scanLeft, broadcast, spread,
-- reduce, fold: as now, without g

Loop.Sink.into        : MutablePrimitiveArray g a -> Nat -> Loop d a -> Loop.Sink g Nat
Loop.Sink.scatterWith : (a -> b -> a) -> MutablePrimitiveArray g a -> Loop d Nat -> Loop d b -> Loop.Sink g ()
Loop.Sink.collect     : (Nat ->{g} MutablePrimitiveArray g a) -> Loop d a -> Loop.Sink g (MutablePrimitiveArray g a)
Loop.Sink.value       : Loop Scalar r -> Loop.Sink g r
Loop.Sink.pure        : r -> Loop.Sink g r
Loop.Sink.map         : (a -> b) -> Loop.Sink g a -> Loop.Sink g b
Loop.Sink.map2        : (a -> b -> c) -> Loop.Sink g a -> Loop.Sink g b -> Loop.Sink g c
Loop.Sink.run         : Loop.Sink g r ->{g, Exception} r
```

`Loop.Sink.scatter` (a later duplicate wins) is derived. `collect` is in `Sink`, not
`Loop`: it is `into` with the allocation done for you, but the occupied count of a
filtered or nested loop is known only after the run, so without it a caller counts first
(two passes) or writes into an upper bound and copies; its constructor is the evidence
that `a` is primitive, and allocating is an effect, which `Sink` has. `collectBoxed`
needs neither and stays pure. `Sink.run` has two phases: every loop evaluated and every bound it can check checked;
then the writes, in the order the sinks were combined (overlapping writes raise before
any, a runtime check: the reference cannot see array identity), and the result. `map`'s
and `map2`'s functions are pure: effects on the results can follow the run. In the
reference a sink is two nested thunks, one per phase.

**Steps.**

1. **The reference** (done, 2026-12-02): `numeric-loops.u` rewritten to this API. Its 48
   examples give the results noted (one changed: `twoWrites` also gives a sum through
   `Sink.value`), and the transcript runs it against today's runtime, whose meaning is
   the same: all 200 pipelines agree, and a broken `scanLeft` is caught.
2. **The design doc**: `numeric-loops.md`'s type, the operations' signatures and the
   embedded reference code, a section on sinks, and one on reading and writing one array
   (below).
3. **The types** (`parser-typechecker/src/Unison/Builtin.hs`): `Loop` of kind
   `Type -> Type -> Type`, a new builtin type `Loop.Sink`, the eight `Loop.Sink.*` terms,
   `Loop.read` from `PrimitiveArray`, `Loop.run` pure; `Loop.write`, `Loop.scatterWith`
   and `Loop.collect` removed. The runtime's reference constants
   (`unison-runtime/scripts/gen-builtin-decls.sh`, which the runtime test checks).
4. **The runtime**, mostly unchanged: it never saw `g`. A sink is a node of the scalar
   space, as a write is now: `into` is `Write`, `scatterWith` is `Scatter`, `collect` is
   `Collect`, `value` is the node itself, `pure` is `Scalar`, `map` is `Map`, `map2` is
   `ZipWith`, and `Sink.run` and the pure `Loop.run` are both today's `loopRunE`. New
   foreign function names for the `Sink` terms (`Foreign/Function/Type.hs`,
   `Builtin.hs`'s `declareForeign`, `Foreign/Function.hs`). `Loop.read` takes a
   `PrimArr` and holds it as an `MPrimArr` of the same `ByteArray#` (an unsafe thaw, no
   copy), so `Read` nodes, the shape cache, and the checks for an array both read and
   written (`Shape.hs`'s, `Across.hs`'s, which compare by identity) see what they see
   now. To check: that a `PrimArr` read by compiled code is addressed the way a mutable
   one is (pinned, or within an unsafe call).
5. **Reading the array a sink writes.** `Sink.into a 1 (Loop.read (unsafeFreeze a) …)`
   must read every element before the write lands, on every path (generic, blocks, the
   fused root and nested loops, across). The checks above should already route such a
   graph to the aliasing copy; tests in `numeric-loops.md`, in the five modes: shifts
   right and left by one, a scatter that reads its destination, a write over the range
   it reads. Then the doc's patterns: within one `Sink.run`, reading an `unsafeFreeze`
   view of a destination is safe; the view must not be used after the run (it sees later
   writes); writing an array while a loop of another run still reads a view of it is not.
   Helpers to consider: an in-place map over a slice, `Loop.Sink.update : MutablePrimitiveArray g a
   -> Nat -> Nat -> (Loop (Nest Scalar) a -> Loop (Nest Scalar) a) ->{g} Loop.Sink g Nat`,
   which takes the view itself.
6. **Transcripts**: `numeric-loops.md` (524 uses: arrays to read become immutable,
   most `Scope.run`s go, writes become sinks; the harness's runtime side loses its `g`),
   `numeric-arrays.md` (31), `jit-tests.md`, and the manual ones,
   `numeric-benchmarks.md` and `jit-loops-crash.md`. Then the full transcripts proof, since
   the builtins' listing and the term counts in many transcripts change.
7. **The plan and the doc's Status** brought up to date.

**Built** (2026-12-02), as above, with these notes:

- **`PrimitiveArray.read`** is new: with loops reading immutable arrays, code needs to
  read one too (`numeric-loops.md`'s strip model does). It is a foreign call; the JIT's
  inline read (`NRead`) is only for the mutable one.
- **Compiled code addresses** a read's array through `mutableByteArrayContents` of the
  view, as it addresses a mutable array; nothing new.
- **The transcripts' answers are unchanged.** `numeric-loops.md` and `numeric-arrays.md`
  give the same output in the five modes; only error messages name the new builtins
  (`Loop.Sink.into: …`, `Loop.Sink.scatterWith: …`). `numeric-arrays.md`'s operations
  keep their mutable signatures and read through `unsafeFreeze` views, so its in-place
  cases (a destination that partly overlaps an input) are step 5's tests, through
  every path, and give the answers they gave; `numeric-loops.md` has shifts both ways, a
  scatter reading its destination, a gather written over the array it reads, and the
  nested strips written into the array they read, all through views.
  - *Arrays whose elements are stored in fewer than 64 bits* (2026-12-04;
    `unison-runtime/src/Unison/Runtime/PrimitiveArray/storage-design.md`, tests in
    `numeric-array-storage.md`). A `PrimitiveArray` of Nat or Int stores each element in
    64, 32, 16 or 8 bits, one of Float in 64, 32 or 16 (IEEE binary32 and binary16). The
    width is in the array's header beside its kind (the header is now the kind in two
    bits, the width in two, the length above), and not in its type. A read gives the
    element's value (a Nat with zeros above, an Int with its sign, a Float exactly); a
    write stores the low bits of an Int or a Nat, and a Float rounded once to the nearest
    of the width.
    - *In a loop.* `Loop.read` of such an array gives the values. `into` and
      `scatterWith` store as a write does, and `collect` into the array its constructor
      makes, which is how a loop's result is stored in fewer bits. In the IR an array
      input carries its width (`InArray Kind Width`), and nothing else changes: a `Load`
      or a `LoadRun` gives words, a `StoreAt` takes them.
    - *The interpreter* widens a run of an array into a batch and narrows a batch into
      an array, each in one loop for the width (`cbits/numeric/array.h`), so no element
      is tested for what it is.
    - *Compiled stages* load such an array themselves (a load of the width and its
      widening), and a new piece, `OfStore`, is a loop whose only result is a store into
      or from such an array: one stage that loads, computes and stores each element. It
      is written an element at a time with the lambda's numbers in its code, and LLVM
      makes it a loop in lanes of the elements' width. Floats in 16 bits stay with the
      interpreter, whose conversion is the compiler's or, without the type, its own.
    - *Measured* (4 million elements, picoseconds an element, JIT on, arm64): a sum of
      Nats stored in 64, 32, 16, 8 bits: 80, 72, 68, 68; of Floats in 64, 32, 16: 75,
      54, 141. `x * 3 + 1` into an array of the same width, for 64, 32, 8 bits: 180, 84,
      18; of Floats (`x * 3.0 + 1.0`) for 64, 32, 16: 176, 132, 324. With the JIT off
      the stages aren't compiled and the same loops take 140 (the sums) and 400 to 550.
    - *Not done:* a `collect` or a `scatterWith` into such an array is stored from a
      buffer of words (480 against 390 for 64 bits); kernels (the compiled pieces that
      aren't stages) still read and write batches of words; the scatter kernels are for
      arrays of words, so a scatter into fewer bits runs on the generic path.
- **Not done:** the `Loop.Sink.update` helper (step 5), left for when a use wants it.
- **Proofs** (2026-12-03): tests and formatting pass (the runtime's builtin declarations
  were regenerated: the loop types had been missing, so `builtin-decls` failed before
  this too; `Loop.Sink.run` joined the builtins that known code refuses; eight loop and
  packed-array modules went through ormolu). The transcripts proof is not attested: every
  transcript matched its committed output, and the JIT-on reruns of `jit-tests.md` and
  `numeric-arrays.md` passed, but the JIT-on rerun of `numeric-loops.md` ran past two
  hours. Settled after: the cost was not the reference section but `products`, whose
  model rebuilt a column for every element (quadratic), and test sizes that the
  unoptimized build interprets slowly. With the model fixed and the seeds and sizes cut
  (the reference's 200 pipelines to 10; the other random sections to a few seeds; the
  largest shapes to a row or two, keeping every width and length that picks a code path),
  the `--fast` build runs the transcript in 134 s with the JIT off and 68 s with it on.
- **After L9** (2026-12-03): `PrimitiveArray.read` and `size` are inline under the JIT,
  like the mutable ones, and Bits elements are read and written inline too, so no
  element type goes to the call-out. The reference's `Loop` is its slots (the `Slots`
  type is gone), a sink is one phase, and nothing raises: what the runtime raises is a
  call to `bug`, so the harness builds only zips and broadcasts whose spaces match.
  `zipWith` is lazy (the shorter segment, parent gaps combined), and `materialize`
  computes a level once for `scan`. The nested constructor is `Loop.Nest`, and a missing
  slot is a *gap* everywhere it was a hole.
- **`orElse` added to the basis** (2026-12-03): the first loop's slot where it has a
  value, else the second's, a gap only where both have one. It merges the branches of a
  sum, and `fill z l = orElse l (map (_ -> z) (index l))` is derived. Loops of one space
  have the same parent gaps (only `expand` of a gap makes one), so it is a zip at the
  deepest level, and the reference's is `zipSlots Optional.orElse`. In the runtime: the
  builtin and a graph node (`OrElse`), the generic path (`<|>` slot by slot, raising for
  different spaces as `zipWith` does), and a pass of the block walker in either space
  (`unison_numeric_loop_or_else`, a select on the first's mask, and `mask_or`), for
  tuples a select per leaf. It had no description for the fused loop at first, so a walk
  with an `orElse` ran as passes (about 5x the generic path on a filter-map-merge-reduce
  of 200,000). Since (2026-12-03) it has one, `DOrElse`, a select on the first's mask and
  the masks or'd, in the flat loop: the same pipeline over 400 million slots takes 0.10 s
  fused against 1.44 s as passes. The nested loop takes it too (as it takes `somes`), for
  nodes of the same level. Tested in `numeric-loops` (Merges and fills, and in the random pipelines
  against the reference: random pairs of loops of one space, and a filter's two branches
  merged).

**Decided.** `Sink.map` and `Sink.map2` take pure functions: allowing `g` adds nothing,
since effects on the results can follow the run. No `into` variants that
also give a value: `map2` with `value` does it in the same pass, and anything else is
library code.

### L10: Sums in loops

A `match` in a loop lambda, on a sum of primitives, compiled to selects: the design is in
numeric-loops.md, Compiling ("Sums are split as tuples are"). Decided (2026-12-03): fields
overlap by position, field j of every constructor in word j; whether an expensive arm is
compacted and scattered back is the compiler's choice, invisible to the program, and at
first every arm is computed. The basis changes only by `somes`.

1. **`Loop.somes`** (built 2026-12-03): `Loop d (Optional a) -> Loop d a`, a `None` becomes a
   gap. The reference's is `mapSlots Optional.flatten`. Not derivable: a filter of `isSome`
   leaves the values inside `Some`, and taking them out needs an `a` for the `None`s. In the
   runtime: the builtin, a graph node (`Somes`, shape code 18) and the generic path; the
   block walker and the fused loop refuse it until step 3, so a walk with one runs on the
   generic path. (Since step 3 a pass, and since 2026-12-03 a description for the flat
   fused loop, `DTagged`: the Some field's value, masked by its tag being Some's.) Tested in `numeric-loops` (Merges and fills, and in the random pipelines
   against the reference, at the root and in child spaces).
2. **Within one lambda:** the planner's values gain a sum (a tag and the words of its
   fields). A `Pack` of a constructor whose fields plan gives one with a constant tag; a
   `match` on one plans every arm, reading the fields, and joins the results by selects
   keyed on `tag == k` (a chain for more than two arms; a select per word, the tag one of
   them); an arm with a checked step counts failures only where the arm is taken. Joins
   accept words of different types through a bitcast step, which `Float.toRepresentation`
   and its kin plan to as well. Done when helpers returning `Optional` or `Either` no longer
   send a lambda to the generic path, checked by the generator and the IR.

   **Built** (2026-12-03): the planner's sum (`SS`: the type's number, the tag word, the
   constructors it can be, the fields by position). A `Pack` of any constructor but a pair
   or the unit gives one with a constant tag; a `DMatch` of one plans the arm of each
   constructor it can be (and the default, if some constructor has no arm), and a known tag
   plans only its own arm. An `NMatch` of a number is the same, keyed on the number. The
   arms' results are joined by a chain of selects on `tag == k`, a select per word, a sum's
   tag one of them, a field only one side has taken as it is. No bitcast step was needed:
   plan steps are on words, and the fused loop's float steps already cast their operands.
   A checked step in an arm that would fail on lanes not taking it (a division by a zero
   the other arm guards against) has its operand that can fail made safe there (a divisor
   of 1, a shift of 0), by a select on the arm's guard: the conditions of every arm it is
   in, a match's computed before its arms. So a plan fails only where the code would, for
   `if`s too, where before the walk refused and the generic path ran it (2026-12-03). A lambda whose result is a sum still refuses (step 3). On 3,000,000 elements, three
   lambdas of this kind (an `Optional` helper, a three-constructor type built by a match of
   a number, `Either Nat Float`) take 0.65 s for the whole transcript, 5.3 s before.
   `UNISON_PLAN_TRACE` prints the code each refused plan stops at. Tested in
   `numeric-loops` (Sums in compiled lambdas).
3. **Across nodes:** `ArgShape` gains a sum, lowered to a tag leaf and field leaves; maps,
   zips, filters, `orElse` and results take them; `somes` makes the tag the mask;
   `collectBoxed` builds the values. The constructors a node can hold come from its
   producer's plan.

   **Built** (2026-12-03), with **types in plans** (decided: plans track types, so that a
   `collectBoxed` works at any point). The planner gives each word a type (`WTy`: Nat, Int,
   Float, Char, Boolean, or not known), from literals, captured numbers, the builtins'
   results, and the types of the arguments' words; a select of two keeps a type both
   share. A lambda's shapes are typed (`VShape`), and a sum's is its constructors, each
   with its fields' shapes, so a word shared by two constructors' fields has a type for
   each. Plans are cached by the typed shapes of their arguments. In the walks a node keeps
   its typed shape (`lowTyped`) where its leaves' tags don't say it all, and
   `collectBoxed` builds each value from its words: numbers, tuples, Booleans, and sums of
   up to six fields (a constructor by its tag). So a boxed collect of a map, which refused
   before for want of the words' tags, now runs in the walk. Sums between nodes: a map or
   zip gives one (a leaf for the tag, then the fields by position) and takes one, a filter
   or `orElse` keeps one (`orElse` joining the two's constructors), and `somes` masks the
   `Some` field's leaves by the tag (`unison_numeric_loop_tag_mask`), a pass without a
   fused description yet. A Boolean result built of literals (`cases Some _ -> true; ...`)
   becomes a computed Boolean, its tag compared with false's. Folds, scans and reductions
   of sums refuse (step 4). `UNISON_LOOP_TRACE` prints each result a walk refuses. Tested
   in `numeric-loops` (Boxed results and sums between nodes), and by the random pipelines
   against the reference, whose `somes` nodes now run in the walks.
4. **Accumulators of a sum type** in `scanLeft`, `fold`, `reduce` and `scan` (state
   machines), the constructors found by a fixpoint from `z` through the combining function.

   **Built** (2026-12-03). An accumulator is typed (`Blocks.accOf`): z's typed shape (a
   number, a tuple, a constructor, however nested), grown by the shape of what the function
   gives for it (`Lambda.resultShape`, planning without encoding) until it doesn't change,
   a word's type taken from whichever side knows it (`unifyV`: z and the result have one
   type). z's words are its tag and its fields at their positions, zeros elsewhere. Every
   tuple path (folds, scans and reductions, at the root, within segments, and the fused
   root reduction) now takes the typed accumulator, and boxes the result by its shape. Two
   fixes the JIT needed: a constructor of no fields can come unboxed (its tag in the word,
   under a witness of no fields), as z or as an `Optional` the generic `somes` reads; and
   under the wide convention a constructor is a `PackWide`, which the planner now takes
   (before, a lambda that built a constructor planned only with the JIT off). Within
   segments, a `scan` or `scanLeft` of a tuple or a sum had only the fused nested loop, so
   without the JIT, and on the first run of a shape while its loop compiled, the generic
   path ran it. Now (2026-12-03) each has a pass: `scanLeft` folds each segment of the
   block from z in C (`unison_numeric_loop_seg_fold_tuple`, the root's tuple fold with the
   accumulator reset at each segment, gaps skipped, each slot's accumulator kept), and
   `scan` runs the root's tuple scan on each segment from z, z in the gaps, every segment
   of the block in one C call (`unison_numeric_loop_seg_scan_tuple`; a segment shorter
   than 8 is scan's order's serial tail), so a short segment costs its steps, not a
   foreign call. JIT off, a sum-state `scan` over 200,000 segments of 0 to 3 slots: about
   0.08 s, 0.77 s on the generic path. `UNISON_LOOP_TRACE=where` prints where each refusal happened. Tested in
   `numeric-loops` (Accumulators of a sum type).
5. **Casts of arrays** (agreed 2026-12-03): `PrimitiveArray.Floats.toRepresentation`,
   `fromRepresentation` and the `Ints` pair, between arrays of words, sharing the buffer
   (immutable arrays only; a mutable one viewed as two types would alias its writes). From
   bytes, `PrimitiveArray.Nats.fromBytes64be` and `le` (raising when the length is not a
   multiple of 8; a copy, or a byte-swapping pass) and `Bytes.fromNats64be` and `le` back,
   named as `Bytes.decodeNat64be` is. Narrower widths, which widen each element, when a use
   wants them.

   **Built** (2026-12-03), with one change: an array's kind is in its header, so a cast
   can't share the buffer, and is a copy of the words under a new header (`P.recast`, a
   `memcpy`). `fromBytes64be`/`le` copy the bytes in and swap each word where the byte order
   isn't the host's; `Bytes.fromNats64be`/`le` the reverse. Tested in `numeric-arrays`
   (Casts and bytes).

### L11: One IR (built; the engines of L3 to L5 are deleted)

The compiled paths were six engines that each implemented each operation, so what compiled
was whichever cells of operation × depth × engine × shape had been written. The design in
[loop-ir.md](loop-ir.md) puts one IR under every loop: one lowering that is the one place
that refuses, a C interpreter and an LLVM backend over the same IR with the same coverage
at any depth, and the old strategies as rewrites of it.

**Built** (branch `numerics-loop-ir`, 2026-12-03 and 04). The IR is the only compiled
path: `Blocks`, `Fuse`, `Nest`, `Across`, `Fast` and `Shape` are deleted (about 7,600
lines of Haskell), with the C passes and the planner's forms that only they used (about
600 lines of each). A graph the lowering refuses runs on the generic path, as before.
`UNISON_LOOP_IR` chooses how programs run: unset, the C interpreter with compiled code
where the JIT is on; `check`, that and the reference evaluator, failing if they differ;
`eval`, the evaluator alone; `off`, the generic path only (as `UNISON_OPTIMIZATIONS=-kernels`).

- **What exists.** The IR as an ABT (`Loop/IR.hs`). The lowering, one rule per operation,
  at any depth (`IR/Lower.hs`). The evaluator (`IR/Eval.hs`). The C backend: an interpreter
  in `plan.c` with one case per construct, which `IR/C.hs` encodes programs for. The
  rewrites (`IR/Rewrite.hs`). The LLVM backend (`IR/Kernel.hs`). Values as words and back
  (`IR/Values.hs`). About 5,100 lines of Haskell and 1,700 of C.
- **Programs are kept by shape** (`IR/Survey.hs`, `IR/Walk.hs`). Each run walks its graph
  once and splits it into a *shape* (the operations, how they are joined, the code of each
  function, the kinds of the arrays) and *values* (scalars, captured numbers, offsets, the
  arrays). The program is lowered, rewritten and encoded once per shape and takes the
  values as parameters.
- **Rewrites.** Reads at the slot's number plus something fixed for the loop become a *run*
  (`LoadRun`) with one bounds check outside the loop; reads at the slot's number times a
  step plus something fixed become a *run by steps* (`LoadStep`, checked by `Fits`), as a
  matrix's column is. In both, "something fixed" can be any function of the enclosing
  block's values, which moves there. Values and checks that don't vary in a loop move out
  of it; a check of a bound that slides with the slot is made once for the last slot; a
  loop of a small constant length is unrolled (where loops are compiled: only if its runs
  stay runs); a one-slot loop that only stores becomes an append; a reduce's absent slots
  become a `Select` of its starting value; a store goes into the destination array itself
  when nothing can abandon the run after its first loop; a buffer that would only hold
  copies of array slices is replaced by the slices.
- **The interpreter** runs a block over a *batch*: up to 4,096 consecutive slots, which
  are whole segments of some of the enclosing batch's slots (a segment longer than a batch
  is split).
  - A block that keeps no column takes a segment whole (up to 2^20 slots): a plain map,
    zip, scan, fold or reduce of arrays is one call.
  - Segments of one length are laid out at once, in batches of a multiple of eight.
  - Where the enclosing block's values repeat with a period (a matrix product's columns,
    as the loop goes over rows and columns), and the inner block stores nothing, the
    segments are taken in *strips*: eight columns of every row, then the next eight, so
    that what the eight read stays in cache from row to row.
  - An enclosing block's value is copied to the inner batch's slots only when a statement
    reads it there.
  - Folds keep their values in registers, each word of the accumulator alone where the
    words don't read each other, by a loop of its own where the function is simple.
- **The LLVM backend** compiles two kinds of function, which the interpreter calls in
  place of the statements they are; the interpreter still makes the batches and does the
  stores into buffers (`into` a buffer, `collect`, `scatterWith`).
  - A *kernel*: a run of `Let`s that only compute, over the whole batch, eight slots at a
    time.
  - A *stage*: a total (fold, scanLeft, reduce, scan, of any number of words) together with
    the statements only it reads: `Let`s, the slot's number, reads of arrays of words
    (runs, runs by steps, reads at computed places) and checks. One function handles every
    segment of the batch, in numeric.md's orders. Where eight consecutive whole segments
    have one length, a fold (and a reduce that reads by steps or at computed places) takes
    them together, a lane for each segment; each run is looked at once for the eight
    (their starts next to each other: one load of eight; the same: one word), and a
    reduce's code is generated once for each way its runs can lie.
- **Correctness.** `numeric-loops` and `numeric-arrays` give their committed output with
  the JIT `off`, `on` and `eager`, in `check` mode with each, and with the kernels off. A
  probe of totals at lengths around every boundary of the orders, of rows of 5, 8, 13, 100
  and 300, and of matrix products of ten shapes agrees with the generic path in `check`
  mode. The full transcript suite has not been run since the engines were deleted.
- **Speed against the deleted engines** (their last measurements; picoseconds an element,
  old then new, ratio; below 1 the IR is faster).

  `numeric-benchmarks.md`, JIT on, 100,000 elements: reduce 57 / 63; dot product 141 /
  126; maps and zips 122-182 / 123-190 (0.98-1.06); scan 196 / 177; filters 297-314 /
  373-381 (1.21-1.26); convolve 284 / 222; windows summed 2,311 / 305; sliding mean 698 /
  219; scatter 447 / 460; histogram 1,077 / 1,110. JIT off: reduce 56 / 68 (1.21); maps
  and zips 0.71-0.94; scan 193 / 200; filters 1.01-1.02; convolve 2,124 / 878; windows
  summed 13,354 / 1,591. At 1,000 elements every row is 0.08-1.15 except three, which the
  old short way handled without building anything: reduce 1.77-1.98, scan 1.57-1.67,
  scatter 1.60 (0.3 to 0.5 microseconds a run).

  `numeric-benchmarks-totals.md`, JIT on, 100,000 elements: folds, reduces and scans by a
  lambda, of one word and of tuples, 0.17-0.90; row sums of 8 and of 100: 259, 76 / 310,
  93 (1.20, 1.22); row folds of 8 and of 100: 266, 169 / 307, 186 (1.15, 1.10); matrix
  product of 316 by 316: 90 / 99 (1.10). JIT off: every row 0.30-0.94 except a fold of a
  count and a sum together, 641 / 922 (1.44).

  Matrix products of other sizes, JIT on: 500 and 316: 1.00-1.04; 200: 1.24; 128, 64 and
  48: 1.30-1.38 (what each row costs outside its inner loop shows on short rows).
- **Slower than the old engines were, and why.**
  1. *A small run* (reduce, scan, scatter of plain arrays at 1,000 elements, 1.6-2.0): the
     old short way added 80-210 ns to building the graph (247 ns), the IR adds 410-680 ns:
     about 140 ns is the survey of the graph, about 100 ns the interpreter's start and its
     handful of statements, the rest spread over the run's bookkeeping.
  2. *Filters, JIT on* (1.21-1.26): the predicate is compiled, but the kept values are
     copied by the interpreter's append.
  3. *Small matrix products, JIT on* (1.3-1.4 below 200 by 200).
  4. *A fold of a count and a sum together, JIT off* (1.44): the old engine ran counts and
     sums as vectors.
- **Added after the engines were deleted** (2026-12-04, night).
  - *Several results in one pass.* The results of a run that read a loop in common
    (two totals, two writes, a write and a total: joined by a scalar `zipWith` or by
    `Loop.Sink.map2`) are lowered as one program. Totals of one kind in a loop are one
    compiled stage, their accumulators side by side; several writes of one loop go
    straight to their arrays when the program doesn't read them. Stores wait with the
    other delayed statements, so that what two stores share is worked out once, in one
    kernel. At 100,000 elements with the JIT on: a minimum and a maximum of a map as two
    reductions in one run, 193 ps an element (two compiled stages reading a shared
    column were 267; the same as one reduction of a pair is 122); a sum and a count in
    one run 81, in two runs 67 (the count alone is free); two maps of one loop into two
    arrays in one run 328, in two runs 250. So one pass is not yet faster than two runs
    for writes, and at 1,000 elements a run with two results costs about 2.5 microseconds
    (it goes through the run's general driver, not the one-result way).
  - *Any index affine in the slot's number is a run.* `lamAffine` reads a lambda's plan as
    the slot's number times a step plus a base: sums, differences and products with what
    doesn't read the number, and a `Nat.drop` where its operands and their difference
    stay at least 0 (checked once, outside the loop, by `Within`). The step is a word, so
    `n - 1 - t` is a run by steps of -1. `Within base step count bound` replaces the
    bounds test of a run by steps, with the step an Int.
  - *Early exit.* `Loop.takeThrough p l` keeps each segment's slots up to the first that
    passes `p`, and that one; the runtime may leave the slots after it. (First built as
    `Loop.foldUntil`, a fold with a test of its accumulator; replaced the same night by
    the cut, which isn't tied to folds: `takeWhile`, a search and `foldUntil` are written
    with it.) It is lowered as a mask: a count of the passes so far (a `Scan` of `Nat.+`)
    equals the slot's own pass only where none came before. A `Cut` statement, which
    means nothing, says so to the loop: where the count isn't 0 at the end of a batch that
    is one piece of a segment, and every store, inner loop and fold of the block is only
    of kept slots, the interpreter ends the segment there (the folds give their values,
    the loop goes on from the next segment). So the exit is by batches of 4,096 slots,
    and only for segments longer than a batch; a reduce doesn't exit (its absent slots
    have its starting value). First element above a bound in a million: found at once, 4
    microseconds a run with the JIT on and 16 with it off; not there, 730 ps and 1,940 ps
    an element (a plain fold is 450). A compiled fold keeps a Float accumulator as a
    Float, so that its select between the old and the new stays in the Float registers:
    a sum through a cut that never comes went from 3,200 ps to 1,430.
  - *A loop with no length up front.* `Loop.nats : Loop (Nest Scalar) Nat` is 0, 1, 2 and
    on: one segment with no last slot. In the design a segment has a length or none, and
    says whether it has *ended* by a slot (every slot from it on is a gap): a segment of
    a length at its length, one with none where a `takeThrough` cut it, carried through
    the other operations as their gaps are. What consumes a segment with no last slot
    reads the slots before its end, and never finishes if it has none. `Loop.unfold` is
    derived: a `scanLeft` of the state over `Loop.nats`, cut at the step function's first
    `None`. The reference implementation has both, and the transcript runs them beside
    the runtime.
    - *In the IR* nothing is new: `Loop.nats` is a `Nested` of 2^62 slots (`endless`),
      more than a run could take, and what ends it is the `Leave` that `leaves` makes of
      its `takeThrough`'s `Cut`. A program whose loop of that length has no `Leave`, or
      stores by slot number, or has a loop in it, is refused. The interpreter takes such
      a segment in batches that grow from 128 slots to 4,096, so a short unfold is cheap,
      and leaves at the end of the batch in which the cut came. A reduce doesn't leave
      (its starting value is at the slots after a cut), and a read of an array at the
      slots' numbers has its bounds checked for the whole loop, which fails; the generic
      path runs both. The evaluator of the IR works whole segments out, so `check` mode
      doesn't compare these programs.
    - *On the generic path* (`endlessly`, `slot` in `Loop.hs`) the nodes over the space
      are worked out a slot at a time, each when a result that hasn't ended asks for it,
      with whether it has ended by the slot. So nothing after an end is run: a
      `takeThrough` that a slot has passed doesn't ask for its loop again, and a search
      of an array reads nothing after what it finds. The slots are worked out until
      every result's loop has ended; each result is then computed as it would be from a
      segment of that length.
    - *What can't end.* Whether a cut's test ever passes can't be known, and such a run
      just goes on. Where no `takeThrough` is upstream of what a result reads (`Loop.nats`
      itself, `Loop.index`, an `orElse` with a loop that isn't cut), the run fails
      instead, as it does for `into` and for a space expanded from the slots.
    - Sum of the squares from an unfold, 4 million: 22 ns an element with the JIT off, 1
      with it on (a recursive function: 37 and 2); 1,600 on the generic path, which keeps
      a map of the slot's values (a range is 390 there).
    - (First built, the same day, as a retry: the graph run with a range of 256, 1,024
      and on in place of `Loop.nats` until every result's loop was cut. Replaced.)
- **Not done:** stores into buffers and the loop over batches as compiled code; scatters
  by a function with no kernel (done on 2026-12-05: below); the random generator
  extended to depth 4. (The full transcript suite ran on 2026-12-05, with the outputs
  that list the builtins regenerated for `Loop.takeThrough`, `Loop.nats` and the fifteen
  of arrays stored in fewer bits; the proofs are stale again since.)
- **For later** (agreed 2026-12-04, not started):
  - *Search as an expression:* built on 2026-12-05 (`Loop.searchSorted`, below), but for
    the compiled code.
  - *Reads of a byte array in another byte order.* (Narrow reads and writes themselves
    are built, as arrays whose elements are stored in fewer bits: above. A loop reads
    bytes by making such an array of them, `PrimitiveArray.Nats.fromByteArray`, which is
    for the least significant byte first.)
  - *A loop with no length under each slot of another* (an unfold per row), and a space
    expanded from the slots of `Loop.nats`. The reference implementation has the second;
    the runtime fails on it.
  - *A read of an array along `Loop.nats` in the IR:* its bounds are checked for the
    whole loop, so the program is abandoned for the generic path. A check of the batch
    would keep it.
  - *Loops that store 64-bit arrays as one stage* (measured 2026-12-05, not started). An
    `OfStore` piece, the stage that loads, computes and stores each element, is made
    only when an array the loop reads or stores is narrower than 64 bits (`storing` in
    `IR/Pieces.hs`). A loop from 64-bit arrays into a 64-bit array instead runs its
    function as a kernel over batches and stores afterwards, at about 40 to 70 ps an
    operation: six arithmetic operations on 64-bit Nats take 418 ps an element where the
    same chain at 32 bits takes 84, and a byte swap of 64-bit Nats with shifts and masks
    takes 620 to 1,440 against 170 for a copy. Dropping the narrowness condition (one
    line; the patch was tried and reverted) makes the swaps 170, the six operations 263
    and a `Float.round32` chain into 64 bits 177 (from 209), and leaves the rest of the
    width benchmarks (`nsb.md`) as they were, but for `x * 3 + 1` on 64-bit Nats, 184 to
    296: arm64 has no vector multiply of 64-bit integers, and LLVM's emulation of one in
    the stage is slower than the kernel. To do: make the stage for 64-bit arrays too,
    keeping a loop whose function multiplies 64-bit integers on the kernel path (or
    telling LLVM not to vectorize it), then run the numeric transcripts across the JIT
    and IR modes. This is what makes big-endian data cheap for arrays over borrowed
    bytes ([borrowed-arrays.md](borrowed-arrays.md), decision 6).
- **The backends decide nothing** (2026-12-04; [loop-ir.md](loop-ir.md) 9.5). What was
  decided where a program was encoded for the interpreter, and by the interpreter when it
  loaded one, is now four rewrites that write what they find into the program as
  statements that mean nothing: `leaves` (a `Cut` becomes a `Leave` where the loop can
  end at it), `pieces` (a `Piece` before each kernel and stage), `resolve` (the pieces
  whose code isn't compiled yet are dropped) and `notes` (a store that what defines its
  value writes itself, a block that needs no column, a block whose segments can go in
  any order). `IR/C.hs` lost its grouping (it follows the pieces), and `plan.c` lost its
  analyses of a loaded program (it reads flags). What the interpreter still decides
  depends on a run's numbers: how many segments fit a batch, and strips for segments of
  one small length. No benchmark row moved by more than 8%.
- **Functions in the planner's form** (2026-12-05). A function given to `map`, `filter`
  and the rest runs in a loop's program only if the planner (`bodyD` in
  `PrimitiveArray/Lambda.hs`) can turn its code into steps; when it can't, the whole result
  runs on the generic path. The planner no longer reads the function's own code. It reads
  code that the partial evaluator behind `specialize`
  (`ANF/Specialize.hs`, [its design](../../../unison-runtime/src/Unison/Runtime/ANF/Specialize/design.md))
  made of it, which `Machine.loopFunction` asks for when a graph is lowered:
  - **What is known and what isn't.** The function's code is known, and so is the
    *shape* of what its closure captured: the code of each function it captured, the
    constructor of each tuple or record, and so on inside those (`Cap` in `Lambda.hs`;
    `ArgShape` and `specializeShaped` in the specializer, a new entry point beside the one
    that takes values). The numbers inside are not known: each is a *leaf*, and the code
    made takes the leaves as its parameters, in order. So one code serves every closure
    of the function that differs only in its numbers, and the planner sees a closure
    that captured numbers and nothing else.
  - **What that removes.** Calls of known functions are unfolded, however deep; a closure
    made for each element and handed to a helper is gone; a recursion on a number the
    code names is so many steps; a constant of the program is its value; a constructor
    built and matched in the one function isn't built; a captured tuple, record or
    function is its numbers.
  - **When it runs.** Once for a function's code and the shapes of what it captured:
    the specializer remembers the code it made by a hash of those, and a graph's program
    is kept by its shape (the survey's key has the same codes and constructors, and its
    parameters are the same leaves in the same order), so a run that finds its program
    asks for nothing. Within a budget much smaller than `specialize`'s (20,000 steps):
    a function a loop can run is small. `numeric-loops.md` takes the same time with it
    off and on.
  - **When it gives up,** or the code made needs a constant that isn't a number, the
    planner gets the function as it is, and refuses it unless everything it captured is a
    number.
  - **What the planner lost:** its own handling of captured functions (a plan with a
    function's body planned in, a cache for those by the codes, plans made on every run
    for the rest), since no function reaches it with one. It still unfolds a call of a
    known function itself, to a depth of 8: the builtins that are code (`Nat.isEven`,
    `Nat.>`) are calls the partial evaluator leaves.
  - **The switch:** `UNISON_OPTIMIZATIONS=-loop_functions` gives the planner every
    function as it is. The transcripts proof runs `numeric-loops.md` that way too.
  - **Measured** (arm64, optimized build, 2 million elements, a function that calls ten
    helpers and reads a tuple it captured): 735 ns an element on the generic path, and
    too little to tell from the process's own start once specialized (under 10 ns).
  - **Tests.** `runtime-tests`, `loopfunctions`: functions that don't plan as their own
    code and do in the planner's form (helpers ten deep, a closure made inside, a
    recursion on a known number, a composition), and two that mustn't (a recursion on the
    element, text). `numeric-loops.md`, "Functions that call functions": thirteen such
    functions against the same function over a list.
  - **A bug this found** in the run, not in the functions: a walk asks the run for the
    scalars it has already, and was given any node the run had, so after the generic path
    computed one result of a run, the nodes of its loops were read as scalars by the
    walk of the next result (`walkFor'` in `Loop.hs`). The reference test's seeds 2 and 4
    gave wrong answers with the switch off. Only nodes of the scalar space are given now.
- **Scatters by any function** (2026-12-05). `Loop.Sink.scatterWith f` ran in a loop's
  program only for an `f` with a scatter kernel (`Nat.+`, `Float.max` and the rest, and
  the plain scatter), into an array of words; anything else was refused for the generic
  path. Now any `f` that plans to one word with no step that can fail is applied a pair
  at a time, in order, by its plan (`planScatterWith` in `Lambda.hs`,
  `unison_numeric_scatter_plan` in `plan.c`): a minimum of Nats written with an `if`, a
  function that captured a number, a value that is a tuple of up to three words, a
  destination whose elements are stored in fewer bits or are Booleans. The kernels are
  still taken first where they apply. Measured (arm64, JIT on, 2 million pairs into 1,024
  elements, a minimum of Nats): about 10 ns a pair, where the generic path took 770. In
  `numeric-loops.md` the scatters that fell back went from 78 to 8 (the 8: a function
  with a step that can fail, or one that doesn't plan), and in `numeric-array-storage.md`
  none falls back. Tested in `numeric-loops.md`, "Scatters by any function". Not done: the
  pairs are applied by the plan's interpreter, a word at a time, with the JIT on too.
- **`Loop.searchSorted`** (2026-12-05): `PrimitiveArray a -> Loop d a -> Loop d Nat`, each
  value's place in a sorted array by the binary search of `search.indices`, in the sort's
  order of the array's kind, over the whole array. It is an operation within a space like
  `read` (`Search` in `Graph.hs`, an expression of the IR), so it is one pass with what is
  around it: a histogram over bin edges is a search and a `scatterWith (Nat.+)`. The
  generic path, the IR's evaluator and its interpreter (`arr_search` in `array.h`) each
  have the search; compiled code doesn't yet, so a search is run by the interpreter
  between the compiled pieces of its block. The reference implementation has it as
  `Loop.searchSortedBy`, which takes the order. Tested in `numeric-loops.md`, "Search in a
  sorted array". The transcripts that list the builtins are stale until the full suite is
  run again.
- **Arithmetic of narrow Floats** (2026-12-05): `Float.round32` and `Float.round16`, each a
  step of a plan, so that a function that rounds after each operation computes in
  elements of 32 (or 16) bits; and arrays of 16-bit Floats are loaded and stored by
  compiled code on arm64. See
  [storage-design.md](../../../unison-runtime/src/Unison/Runtime/PrimitiveArray/storage-design.md),
  "As built". Tested in `numeric-array-storage.md`, "Arithmetic of 32-bit and 16-bit
  floats".
- **Arrays over borrowed bytes** (2026-12-05; [borrowed-arrays.md](borrowed-arrays.md),
  tests in `numeric-borrowed-arrays.md`). An array can be a view of bytes another value
  owns: a pinned buffer, a memory-mapped file (`IO.mmap.read`, `write`, `create`), memory
  from C (`PinnedByteArray.fromForeignPtr`) or another array (`fromRepresentation`). Loops,
  kernels and compiled code find any array's elements through one accessor, so a view goes
  wherever an array does, at the same speed (borrowed-arrays.md, "As built").
- **Functions that still fall back** (2026-12-05; about 90 small pipelines were probed):
  - `bug` or `todo` in a branch that isn't always taken (a branch never taken at all is
    gone);
  - more than 1,000 steps (it was 60: the interpreter's tables for a plan were of a
    fixed 64 steps, and are now as long as the plan, to `MAX_STEPS` in `plan.c`, each
    step having a block of 8 KB in the plan's scratch);
  - a sum type in which one constructor's field is a tuple (or a sum) where another's
    field at the same position is a number, when a value of it passes between two
    functions: fields are laid out by position, and two fields at one position must have
    one shape. Sums whose fields are numbers work, whatever their types and however many
    constructors, and so does any sum built and matched within one function;
  - a function that captured something that isn't a number, a function or a constructor
    of those (a list, text, an array);
  - expected: `Text`, lists, a recursion on the element, `Debug.trace`, abilities.

  Earlier the same day the planner learned the comparisons that take any two values
  (`Universal.==`, `<`, `<=`, `>`, `>=`, `compare`) on numbers, the casts (`Nat.toInt`,
  `Int.toRepresentation`, `Float.toRepresentation`, `Float.fromRepresentation`,
  `Char.toNat`, `Char.fromNat`), `Nat.pow`, `Int.pow`, `Float.atan2`, and `isEven` and
  `isOdd`: `numeric-loops.md`, "Comparisons of any values, casts, powers and constants in
  lambdas". `UNISON_LOOP_TRACE=1` prints each result that fell back, and
  `UNISON_PLAN_TRACE=1` the code the planner stopped at.
- **Decisions made on the way** (each differs from [loop-ir.md](loop-ir.md), which lists
  them at its top): an expression applies a planned lambda's plan rather than a primitive;
  a failed check abandons the run and the generic path redoes it; `into` stores at a
  slot's place and `collect` appends; types are a word or a Boolean; the LLVM backend
  compiles the statements of a block rather than whole programs, and the interpreter
  drives it.

## Testing summary

| Path | Checked against |
| --- | --- |
| Generic (L1) | The reference's examples, in `numeric-loops.md` |
| Blocks in C (L3, L5) | The generic path, on generated graphs |
| Fused nested loop (L5) | Models of segments, in `numeric-loops.md` under `eager` |
| Fused loop (L4, L5) | Blocks in C, on generated graphs, at every ISA level |
| Planner forms (L6) | The generic path, and the IR for tuples never built |
| The builtins' replacements (L7) | `numeric-arrays.md`, rewritten as loops with the same answers, JIT off and on |

## Risks

- **The generic path calls closures from a graph walk.** The existing generic loops are
  intermediate code, one builtin per operation; a graph needs one per node kind, driven from
  Haskell. If that is awkward, the generic path can be the reference itself, compiled into
  the runtime, at the reference's speed.
- **The fused loop's code size** grows with the graph; several results and nested spaces in one
  function may need splitting. Shapes are cached, so compile time is paid once per shape.
- **Reduce's tree order inside a fused loop** needs up to 16 vector registers per
  reduction; several reductions in one loop may spill. The order is fixed, so spilling costs
  speed, not bits.
- **Short-segment vectorization** is new code with no counterpart today; it can be left for
  last without blocking anything.

## Decisions

- **An empty result is `None`; `Exception` is for bugs** (2026-12-06; built the same day).
  `Loop.run` raised when its result was a gap, which `zipExactWith`, a `filter` of a scalar
  or `somes` make on purpose. The builtin becomes `Loop.runOptional : Loop Scalar r
  ->{Exception} Optional r`, and `Loop.Sink.value` becomes `Loop.Sink.valueOptional : Loop
  Scalar r -> Loop.Sink g (Optional r)`. `Loop.run` and `Loop.Sink.value` are derived,
  raising where there is no value; so a run raises only for a bug (an index out of bounds,
  a builtin failing in a function, a loop with no last slot read as a whole). For
  `Sink.value` to be derived, `Sink.map`'s and `Sink.map2`'s functions may raise: they run
  once, on the results, after the walk, so nothing in the fused loop depends on their being
  pure. `run` stays derived from a pure builtin rather than from `Sink.run` because the
  specializer refuses `Sink.run` by name (`stateBuiltin`, since sinks write) and would then
  refuse every `run`.

  **As built:** `valueOptional` is a node of the scalar space (`Optionally`) giving the
  slot as an `Optional`, and `runOptional l` is `Sink.run (valueOptional l)` in intermediate
  code, so it is the same driver. A run that is one result of the IR (`wholeDone`) takes an
  `Optionally` at its root too, so the derived `run` costs no more than the builtin did.
  `run` and `value` are defined in each transcript that uses them (base, later).

- **Loops of different shapes combine; three ways to do it** (2026-12-06; built the same day).
  Combining two loops whose shapes differ raised `different spaces`. The depth is in the
  type, so loops of different depths still can't be combined; but within a depth, a filter
  already drops the other side's values silently, and a zip with `Loop.nats` already takes
  the shorter length, so raising only for a difference in lengths was inconsistent. Instead,
  as numeric-loops.md's Combining spaces and the reference say:
  `zipWith` takes the intersection (the shorter of two segments), `alignWith` the union (the
  longer; three functions, the cases of a `These`, so no new type), and `zipExactWith` gives
  a parent gap where two segments' lengths differ, which `alignWith` can fill after a
  `reduce`. `orElse` becomes `alignWith (x -> x) (y -> y) (x _ -> x)`. `scatterWith`,
  `broadcast` and `spread` follow `zipWith`. A program can check lengths itself, but in a
  nested space that costs computing them, a pass the runtime avoids by comparing the
  subgraphs, so the exact form is a builtin.

  **As built:** the generic path lines two spaces up level by level (`lineUp` in
  `Loop.hs`: the shorter, the longer or neither of two segments), for `zipWith`,
  `alignWith`, `zipExactWith`, `scatterWith`'s indices and values, and `broadcast`. (The IR
  at first lowered all three in one space under a `Check`, leaving different shapes to the
  generic path; see "Different shapes in the IR" below.) `alignWith`
  in the IR runs its three functions on every slot and selects; `orElse` is
  `alignWith (x -> x) (y -> y) (x _ -> x)`, defined in the transcripts. Over `Loop.nats` a
  loop with a length is read whole and combined slot by slot (`zipWith` ends where it
  does); a `zipExactWith` of the two is a parent gap. `numeric-loops.md`'s random pipelines
  now zip, merge and broadcast nodes of any shape, with `alignWith` and `zipExactWith`, and
  agree with the reference (on 200 seeds once, 11 in the transcript). They found a node
  that needs itself: two expands zipped, one of the other's sums, so the space's lengths
  are computed from a reduction over it. Lowering went round it until the stack ran out;
  `lowerIn` now refuses a node already being lowered in the block, and the generic path
  computes it in order. (It could arise before too, where the lengths happened to match.)

  **Different shapes in the IR** (2026-12-07). A zip of two spaces is lowered as a space
  of its own (`derive` in `Lower.hs`), under the two parents' combined the same way: its
  loop is, for each parent slot, as long as the shorter of the two segments, the longer,
  or (for `zipExactWith`) theirs where they are equal, with no segment where they aren't.
  The lengths are a `Select` of the two in the enclosing block, so there is no `Check` to
  fail, and no new construct for the backends. Each side's nodes are lowered in that loop
  as in their own, which is sound because a node is a function of its slot's number and
  the slots before it; the two spaces keep loops of their own for what reads one alone (a
  `reduce`, whose order is by its segment's length). `scatterWith`'s indices and values
  are a `zipWith`.

  For `alignWith` a slot past the shorter side's end must not be read, so in the longer
  loop what makes a slot of a side (an expand's numbers, `Loop.index`'s) is present only
  before that side's end (`maskOf`). That costs an array's reads their runs, so an
  `alignWith` is first lowered as before, in one space under a `Check`, and the program
  with the masks is the second try, where the first is abandoned (`lower`'s first
  argument; `walkWith`).

  At 100,000 elements with the JIT (ps an element, before / after): `zipWith` of roots of
  n and n - 1, 709,996 / 124 (a dot product of one shape: 125); `alignWith` of the same,
  702,451 / 886; a `zipWith` of rows of different lengths, 1,155,987 / 971. Loops of one
  shape are as they were.

  **Left:** a `broadcast` of a loop that isn't in the child's parent space is still one
  space under a `Check`, and the generic path's where it fails. An `alignWith` of
  different shapes loads its arrays an element at a time (886 where the same shape is
  219): runs up to each side's end would mend that.

- **Loops are pure; writes are sinks** (2026-12-02; L9). `Loop` has no ability; reads are
  from immutable arrays (`unsafeFreeze` to read a mutable one); `Loop.Sink g r` holds
  the writes, `into`, `scatterWith` and `collect`, combined applicatively and run once.

- **Which exception** when several slots fail: unspecified (decided in L1; numeric-loops.md,
  Open questions). Each runner raises one of the failures. The generator compares exceptions
  only for graphs where one slot fails.
