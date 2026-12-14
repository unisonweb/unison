# Stepping blocks compiled

A block that runs a slot at a time (a step of loops of rows joined end to end: two
flattened loops of different rows, an `alignWith` of a flattened loop and an array) as one
compiled function: a segment's steps in order, the carried variables and the folds' running
values in registers, each step's inner loop a call of that loop's compiled stage
(`IR/Kernel.hs`'s `stepper`). Before it, the interpreter ran such a block one slot at a time,
about 430 ns a step; with the block's `Let`s as kernels of one slot (the commit before),
about 300; compiled, about 10.

Optimized build, Apple M6, `UNISON_JIT=on`, the lower of two runs, picoseconds an element.

## A zip of two flattened loops of a million Nats, rows of different lengths, summed

| Rows | Interpreted steps | Kernels of one slot | Compiled steps |
| --- | --- | --- | --- |
| 10 and 20 | 65,253 | 44,739 | 2,008 |
| 100 and 200 | 6,708 | 4,689 | 362 |
| 1,000 and 2,000 | 892 | 673 | 237 |
| 10,000 and 20,000 | 297 | 271 | 228 |

(The old lowering, `UNISON_LOOP_PRODUCERS=off`: 35,184, 3,703, 571, 265. Its stepping
blocks aren't of the form the stepper takes.)

## [loop-levels-benchmarks.md](../../../../../../unison-src/transcripts-manual/loop-levels-benchmarks.md), the rows that changed

| Pipeline | Before | After |
| --- | --- | --- |
| two flattened loops of different rows (`zipWith`), summed: Nats | 874 | 238 |
| two flattened loops of different rows (`zipWith`), summed: floats | 855 | 703 |
| the matrix flattened and an array (`alignWith`), summed: Nats | 835 | 196 |
| Optional values of two flattened loops of different rows, `somes`, summed | 2,037 | 1,375 |
| a reduce of pairs along the matrix flattened | 17,137 | 15,360 |

Before: [2026-12-13-producers.md](2026-12-13-producers.md). The other rows of both
transcripts are within the runs' noise, JIT on and off. (With the JIT off nothing is
compiled and the blocks run as before. The `alignWith` row read 2,900 there in both runs
of the whole transcript, against 2,000 to 2,200 timed alone in either form of the code:
what the transcript does before it, not the change.)
