# The README's examples

The speed of each example of the [Loop README](../README.md), at 100,000 elements
(`71d9c1bba`). Optimized build, Apple M6, three runs of
`unison-src/transcripts-manual/loop-readme-benchmarks.md` with `UNISON_JIT=on` and two
with `UNISON_JIT=off`; the median of each. Picoseconds per element, and the same as
elements per second. Each row runs until about 20 million elements have gone by, after
300 ms of untimed runs.

| Row | Pipeline | JIT on, ps | JIT on, per second | JIT off, ps | JIT off, per second |
| --- | --- | --- | --- | --- | --- |
| `range` | `range`, summed | 13 | 77 billion | 122 | 8.2 billion |
| `expand` | `expand` into rows of 16, each summed | 188 | 5.3 billion | 1,166 | 860 million |
| `read` | an array read in order, summed | 100 | 10 billion | 63 | 16 billion |
| `gather` | a gather through an array of indices, summed | 568 | 1.8 billion | 1,218 | 820 million |
| `search` | `searchSorted` of 100,000 values in a sorted array of 1,024 | 7,504 | 130 million | 7,644 | 130 million |
| `map` | `map`, summed | 100 | 10 billion | 328 | 3.1 billion |
| `mapCollect` | `map` into a new array | 352 | 2.8 billion | 530 | 1.9 billion |
| `filter` | `filter`, `map`, summed | 444 | 2.3 billion | 1,962 | 510 million |
| `somes` | `map` to an `Optional`, `somes`, summed | 1,320 | 760 million | 5,970 | 170 million |
| `takeThrough` | `takeThrough`, the match at the last element | 498 | 2.0 billion | 2,086 | 480 million |
| `scan` | `scan` of floats into a new array | 394 | 2.5 billion | 454 | 2.2 billion |
| `scanLeft` | `scanLeft` carrying a pair | 297 | 3.4 billion | 4,246 | 240 million |
| `dot` | dot product, lengths `n` and `n` | 126 | 7.9 billion | 250 | 4.0 billion |
| `dotShorter` | dot product, lengths `n` and `n - 1` | 127 | 7.9 billion | 240 | 4.2 billion |
| `zipRows` | `zipWith` of rows of 16 and of 15 or 16, summed | 218 | 4.6 billion | 1,419 | 700 million |
| `align` | `alignWith`, lengths `n` and `n`, summed | 125 | 8.0 billion | 249 | 4.0 billion |
| `alignLonger` | `alignWith`, lengths `n` and `n - 1`, summed | 885 | 1.1 billion | 5,446 | 180 million |
| `orElse` | `orElse` of two complementary filters, summed | 351 | 2.8 billion | 3,416 | 290 million |
| `exact` | `zipExactWith`, lengths `n` and `n`, summed | 127 | 7.9 billion | 249 | 4.0 billion |
| `reduce` | `reduce`: a sum of floats | 64 | 16 billion | 70 | 14 billion |
| `reduceRows` | `reduce` of rows of 16 floats | 188 | 5.3 billion | 1,094 | 910 million |
| `fold` | `fold` with a pair of numbers as accumulator | 147 | 6.8 billion | 2,090 | 480 million |
| `foldText` | `fold` building a `Text` (generic path) | 318,632 | 3.1 million | 299,240 | 3.3 million |
| `generic` | `map` by a function that captured a list (generic path) | 507,081 | 2.0 million | 483,438 | 2.1 million |
| `centered` | each element less the mean, into a new array (two passes) | 476 | 2.1 billion | 982 | 1.0 billion |
| `expandWith` | `expandWith` of 3 slots under each element, summed | 48 | 21 billion | 564 | 1.8 billion |
| `filterCollect` | `filter` into a new array | 762 | 1.3 billion | 1,771 | 560 million |
| `into` | `map` into an existing array | 138 | 7.2 billion | 310 | 3.2 billion |
| `histogram` | `scatterWith (+)` into 1,024 counts | 1,079 | 930 million | 1,154 | 870 million |
| `twoResults` | a `collect` and a sum in one run | 609 | 1.6 billion | 1,843 | 540 million |
| `mean` | the mean of an array | 89 | 11 billion | 574 | 1.7 billion |
| `slidingMean` | sliding mean of 8 (elements are taps) | 358 | 2.8 billion | 2,836 | 350 million |
| `csr` | sparse matrix times vector, 8 nonzeros a row (elements are nonzeros) | 2,929 | 340 million | 3,894 | 260 million |
| `minIndex` | `minIndex` of an array | 388 | 2.6 billion | 36,106 | 28 million |

What it showed:

- **Sequential work runs at 8 to 16 billion elements a second:** a sum, a `map`, a dot
  product, an `alignWith` or `zipExactWith` of one shape, a `map` into an existing array.
- **A new array costs about 0.25 ns an element** over the same pipeline with a sum (`map`
  at 100 ps, into a new array at 352).
- **Different lengths cost a `zipWith` nothing** and an `alignWith` seven times its speed.
- **Without the JIT, simple pipelines are within 2 to 3 times of compiled code,** and a sum
  or a `scan` alone is level. A carried accumulator of more than one word is 14 to 90
  times slower (`scanLeft`, `fold`, `minIndex`): the interpreter runs the function's plan
  one element at a time.
- **The slow rows with the JIT:** `searchSorted` (ten steps of a binary search for each
  value, in the interpreter), the sparse product (two gathers for each nonzero, rows of
  8), `somes`, and the scatter.
- **The generic path runs at 2 to 3 million elements a second,** JIT or not.
