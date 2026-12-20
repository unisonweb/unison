# Loops: scratch

Notes that aren't part of the [README](README.md): things that give the right answer but
are slow, and changes that might be worth making.

### Ideas

**Speed**

- **Threads.** Every loop runs on one core. A loop's segments are independent, and
  `reduce`'s order is a tree, so both could be split across cores without changing a bit of
  the result.
- **`alignWith` of rows of different lengths.** A `reduce` of each row by a function whose
  order can't be seen (a sum) runs each row as two plain loops: one where both sides have
  slots, one where only the longer does (`pSplit`). Summed, rows of 100 against 99 run at
  285 ps an element, against 250 for rows of one length; rows of 4 against 3, 1,321 against
  835 (Dec 16; 1,458 and 2,084 with each side checked at every slot). A `fold`, or a `reduce`
  in its own order, would start the second loop from the first's result: a starting value for
  each segment, which the C interpreter and the compiled stages don't take (they read a
  total's starting value once for a batch of segments). Those step a row of 32 slots or more
  (`steppedRowMin`; a stepped row costs about 35 ns more and saves about 1.2 ns a slot) and
  check each side at every slot of a shorter one, picked row by row: 698 ps for rows of 100
  against 99, 1,786 for 10 against 9 (a sum, measured when it took this path). Starting values per segment, in `plan.c` and the
  stages, would let those take two loops too. Consumers other than `reduce` and `fold` of
  each row (a scan, a collect, a flatten) take the checked form.
- **`Loop.append` of a loop with no last slot** runs on the generic path (correct, slow):
  `concatP` takes only sides with a last slot.
- **A loop used in several places is lowered once for each use** ("IR.Producer"), each
  copy with its own state. The `share` rewrite (`Rewrite.hs`) merges them again: carried
  variables that start the same and step the same are one, and statements worked out twice
  are worked out once. The run-length encoder's lengths stage went from about 1,000
  statements and 112 carried words to about 110 and 14. The encoder with loops only went from 85 ns an
  element to 7.2, against 2.2 when the packed positions are first collected into an array
  (fast build, Dec 17). Lowering each loop once, as a producer that its uses read, would
  avoid making the copies at all. (Since Dec 17 a compiled stepper also reads arrays,
  appends to buffers and runs a loop of lets, appends and running values itself: before
  that, the encoder took 3.1 µs an element, and an `append` of a `dense`, reduced, 270 ns
  where it now takes 8.)
- **A scalar made only from a loop's `parents`** (`Loop.run (Loop.map f (Loop.parents xs))`)
  is worked out on the generic path, the whole loop for its shape: about 580 ns an element.
  One that a loop result reads (an `expand` of it, say) is lowered with that loop since Dec 17
  (`scalarInputs` in `Loop.hs`); before, it cost the same, and made a sentinel `append`ed in
  front of a loop, `zipWith`ed against it, 550 ns an element instead of 1.
- **A stepped `takeThrough` counts.** Each run of a cut's stepped loop counts the slots that
  passed and the slots it ran, so the stepping loop knows where it ended: `countUntil` costs
  0.64 ns an element against 0.56 when a cut of a segment with a length had a whole form (fast
  build, Dec 17; not yet measured on an optimized one). A backend that said whether a run's
  loop left early would need neither count.
- **The cost of building a graph.** Each `Loop` builtin is a foreign call, about 35 to 85
  ns under the JIT, and a run costs a few hundred ns before its loop starts. At 1,000
  elements that is most of the time. Two ways out: builders written as native helpers, as
  the JIT has for refs and arrays; or nodes that are ordinary data constructors, found
  shared by object identity.
- **Without the JIT, a carried accumulator of several words** (a `fold` or `scanLeft` over
  a tuple, a `reduce` over an `Optional` of a pair) runs its function's plan one element at
  a time: 2 to 35 ns an element where the compiled loop takes 0.15 to 0.4.
- **Scatters are scalar:** about 1 ns an element. A scatter into a `Bits` array, and
  `scatterWith` by a function with no kernel, take the generic path.
- **Checked integer operations** (a division, a `Nat.drop`) are not vectorized in compiled
  loops.
- **`searchSorted`** has no compiled form: the interpreter runs it between the compiled
  pieces of its block.
- **The largest nested loops are slow to compile:** several hundred ms for two reductions
  of several functions over rows.
- **x86-64** has only been checked for answers, in CI. Nothing has measured its speed.
  On arm64, SVE machines run the NEON code.

**Coverage**

- **The generic path is all or nothing for a run.** One function that isn't compiled sends
  every node of the run there. A fallback for one node would cost a box for each element
  at its boundaries, and might still be worth it.
- **Functions that are not compiled:** one with `bug` or `todo` in a branch that isn't
  always taken; one of more than 1,000 steps; one that captured something other than
  numbers and constructors of numbers. (A sum type whose constructors have fields of
  different shapes, a tuple in one where another has a number, compiles: fields share a
  word of the layout only where their kinds agree, `Lambda.fieldKeys`.)
- **A loop with no length under each slot of another** (an unfold for each row) has a
  meaning in the reference implementation. The runtime raises a failure for it.
- **`flatMap` with any inner loop.** An inner loop that is a range of a computed length is
  `expand`; anything else is not expressible.

**Design**

- **Which failure is raised when several slots fail** is unspecified. The generic path
  raises the first failing node's first failure; a compiled loop raises the first failing
  slot's.
- **The base library.** `Loop.run`, `Loop.Sink.value`, `Loop.orElse`, `Loop.range` and the
  other derived operations are defined in each transcript that uses them. They belong in
  base, with `map`, `filter` and the rest over arrays as
  [`numeric-arrays.md`](../../../../../unison-src/transcripts/idempotent/numeric-arrays.md)
  writes them.
- **`Loop.toList`** in the README handles `Exception` with `bug`, so that it can be used in
  a watch expression. A version for base would keep the `Exception`.
- **Under `UNISON_JIT=eager`, an `alignWith` of rows of the same lengths** runs at about 1,000 ps
  an element, against 265 with the JIT `on` (Dec 16): something compiled eagerly is slower than
  the same compiled in the background.
