# A reduce along a flattened loop compiled

A `reduce` along a loop flattened from rows is in `reduce`'s order over the whole: rounds of
128 slots into eight accumulators, so a round that a row ends in the middle of goes on with
the next row. The JIT compiled only a `fold` or `scanLeft` carried from row to row; such a
reduce was the interpreter's. For a value of one word that was a C loop of its own (fast
only for a sum), and for a wider value (a pair, an `Optional`) the function's plan
interpreted at each slot. Now the stage compiler takes it (`IR/Kernel.hs`, `stage`, a
`KReduce` carried over its rows): whole rounds straight from the slots, a round split
between rows finished from the elements kept in the state, which is laid out as the
interpreter's (`plan.c`'s `IRJ_*`); its end, compiled too, is called by the close that ends
it.

Optimized build, Apple M6, `UNISON_JIT=on`, picoseconds an element: a run of the whole of
[loop-levels-benchmarks.md](../../../../../../unison-src/transcripts-manual/loop-levels-benchmarks.md)
before and after, the rows that changed.

| Pipeline | Before | After |
| --- | --- | --- |
| a reduce of pairs along the matrix flattened | 17,110 | 666 |
| the least element of the matrix flattened and its place (reduce of an Optional pair) | 36,386 | 419 |
| floats summed: flattened | 261 | 78 |
| the matrix flattened, times an array (`zipWith`), summed: floats | 596 | 107 |
| three levels flattened twice, summed: floats | 420 | 179 |
| two flattened loops of different rows (`zipWith`), summed: floats | 708 | 612 |

The other rows are within the runs' noise.

## Then: stepped

The pairs' row was still 666 because its two flattened loops are of two arrays, so not
known to have the same rows: a zip of them is a stepping block, and the stepper took a step's
loop only where its totals start again with each segment, and a Finish of folds only. Each
step was the interpreter's. The stepper now takes a loop whose stage carries a reduce over
the block's segments (it tells the stage the segment's number, at which it starts again) and
a Finish with that reduce's end, which the interpreter does from the stage's state when the
segment is done. (Copying the kept elements eight at a time, tried first, changed nothing.)

| Pipeline | Compiled reduce | And stepped |
| --- | --- | --- |
| a reduce of pairs along the matrix flattened | 666 | 184 |
| two flattened loops of different rows (`zipWith`), summed: floats | 612 | 107 |
