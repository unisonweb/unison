# Benchmark runs

One file for each run, named `<yyyy-mm-dd>-<what-it-measured>.md`: what the run was (build,
mode, how many runs), the table, then what it showed. The programs are transcripts in
[`unison-src/transcripts-manual/`](../../../../../../unison-src/transcripts-manual/); each
says at its top how to run it. Use an optimized build
(`stack build --work-dir .stack-work-opt unison-cli-main:exe:unison`), and run with
`UNISON_JIT=on` and `UNISON_JIT=off`.

| Program | What it times |
| --- | --- |
| `loop-readme-benchmarks.md` | each example of the [Loop README](../README.md), at 100,000 elements |
| `loop-levels-benchmarks.md` | `flatMap`, `flatten` and loops combined across them, over a matrix of a million elements |
| `numeric-benchmarks.md` | the array operations as loops, beside loops written by hand over `read` and `write` |
| `numeric-benchmarks-totals.md` | folds, reductions and scans, flat and within segments |

| Run | What it answered |
| --- | --- |
| [2026-11-29 numeric arrays](2026-11-29-numeric-arrays.md) | the first kernels: `reduce` at 0.066 ns an element, the generic loops at 3.6 to 12 ns under the JIT, the radix sort |
| [2026-12-02 against NumPy](2026-12-02-against-numpy.md) | ten computations beside NumPy on Accelerate: ahead wherever NumPy makes an intermediate array, four times behind `np.dot` |
| [2026-12-07 different shapes](2026-12-07-different-shapes.md) | loops of different shapes lowered to the IR: a mismatched `zipWith` from 710,000 ps an element to 124 |
| [2026-12-08 the README's examples](2026-12-08-readme-examples.md) | every example of the README, JIT on and off: 8 to 16 billion elements a second for sequential work, 2 to 3 million on the generic path |
| [2026-12-12 levels made and joined](2026-12-12-levels.md) | `flatMap` and `flatten` beside the same loops without them: a matrix times a vector as two loops at 96 ps an element (93 as an array read), a flattened loop summed or collected as its two loops are, a flattened loop beside an array at 137 |
| [2026-12-12 loops combined across levels](2026-12-12-combined.md) | two flattened loops of different rows at about 750 ps an element (a loop over pieces), a `scan` by `Float.+` of a flattened loop at 458 (1.3 million on the generic path before), loops flattened twice; what is still slow |
| [2026-12-12 after the lowering was restructured](2026-12-12-remeasured.md) | both transcripts again: no row slower from the restructuring; `takeThrough` at 217 ps (498 in the record of December 8) |
| [2026-12-13 carried totals compiled](2026-12-13-carried-totals.md) | a `scanLeft` along a flattened loop from 2,470 ps an element to 457, a `fold` from 1,038 to 846 (one chain of steps: what is left) |
| [2026-12-13 the lowering by producers](2026-12-13-producers.md) | both transcripts with the producers' lowering and the old one, JIT on and off: at parity but for rows with no last slot cut (385 ps against 679) and two flattened loops of different rows (855 against 746: steps interpreted) |
| [2026-12-14 stepping blocks compiled](2026-12-14-compiled-steps.md) | a block run a slot at a time as one function: a step from about 430 ns to 10; two flattened loops of different rows from 874 ps an element to 238, an `alignWith` of a flattened loop and an array from 835 to 196 |
| [2026-12-14 a reduce along a flattened loop compiled](2026-12-14-carried-reduce.md) | a `reduce` carried from row to row in compiled code, stepped blocks too: of pairs from 17,110 ps an element to 184, a sum of floats of two flattened loops of different rows from 708 to 107, the least element and its place from 36,386 to 419, a sum of floats from 261 to 78 |
| [2026-12-14 beside NumPy and Apache Arrow](2026-12-14-numpy-arrow.md) | eight pipelines against NumPy and Arrow: 2 to 4 times NumPy's speed where it makes arrays between steps or reads the input more than once, 19 times a `fold` of any function, 100 times a loop that stops early, 0.77 of NumPy's BLAS dot product |
| [2026-12-16 `append`, and `alignWith` split in two](2026-12-16-append-and-split-align.md) | `alignWith` of root loops of different lengths from 817 ps an element to 296 (same lengths: 221); a sum of an `append` 140, of one array 97 |

The JIT's own runs are in [JIT/benchmarks](../../JIT/benchmarks/README.md).
