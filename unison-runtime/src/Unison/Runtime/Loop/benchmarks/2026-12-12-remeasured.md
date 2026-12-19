# After the lowering was restructured

Both benchmark transcripts again at commit `5b0035f28`, to see what the lowering's
restructuring (its spaces as one record, sides of any shape in a loop over pieces, rows that
end at a `takeThrough` of their own, `scan`'s order made independent of a segment's length)
did to the speeds recorded before it. Optimized build, Apple M6, nothing else running.
Picoseconds per element; beside each figure, its change from the record named.

## Loops combined across levels

[`loop-levels-benchmarks.md`](../../../../../../unison-src/transcripts-manual/loop-levels-benchmarks.md):
the median of two runs with `UNISON_JIT=on`, one run with `UNISON_JIT=off`. Beside
[2026-12-12-combined.md](2026-12-12-combined.md) (`43a4282f2`).

| Pipeline | JIT on, ps | change | JIT off, ps | change |
| --- | --- | --- | --- | --- |
| matrix times vector, the vector read at the column | 145 | +56% | 510 | -1% |
| matrix times vector, both loops (across) | 93 | +0% | 505 | -1% |
| matrix times vector, rows a flatMap of their numbers | 92 | -4% | 497 | -3% |
| a new array of the matrix | 481 | -1% | 481 | -1% |
| a new array of the matrix flattened | 499 | -1% | 479 | -4% |
| floats summed: each row's sum, summed | 74 | +0% | 275 | +2% |
| floats summed: flattened | 257 | +0% | 259 | +0% |
| Nats summed: each row's sum, summed | 95 | +1% | 272 | -0% |
| Nats summed: flattened | 94 | -3% | 271 | -1% |
| a scan of each row, summed (Nats) | 234 | -8% | 505 | +1% |
| a scan of the matrix flattened, summed (Nats) | 482 | -2% | 502 | -1% |
| a scan by Float.+ of the matrix flattened, summed | 460 | +0% | 453 | -3% |
| a scanLeft by Float.+ of the matrix flattened, folded | 2,470 | +0% | 2,455 | -1% |
| a fold of the matrix flattened | 1,038 | -2% | 1,045 | +1% |
| index of the matrix flattened, summed | 11 | +0% | 524 | -2% |
| the matrix flattened, times an array (zipWith), summed: floats | 604 | +2% | 582 | -2% |
| the matrix flattened, times an array (zipWith), summed: Nats | 230 | -1% | 679 | -2% |
| two flattened loops of different rows (zipWith), summed: floats | 738 | -1% | 805 | +4% |
| two flattened loops of different rows (zipWith), summed: Nats | 778 | +1% | 829 | -3% |
| the matrix flattened and an array (alignWith), summed: Nats | 4,578 | -4% | 5,600 | -1% |
| a reduce of pairs of each row, reduced | 168 | -1% | 14,201 | -11% |
| a reduce of pairs along the matrix flattened | 17,453 | +7% | 15,197 | -11% |
| a takeThrough along the matrix flattened that never passes, folded | 1,303 | -3% | 2,201 | +5% |
| three levels flattened twice, summed: floats | 413 | -2% | 424 | -1% |
| three levels flattened twice, summed: Nats | 84 | +2% | 597 | -1% |
| three levels: each sum, summed: floats | 84 | +1% | 593 | -1% |
| a fold of three levels flattened twice | 1,128 | +0% | 1,133 | +1% |
| rows with no last slot, flattened, a million slots to the cut, folded | 1,178 | -2% | 2,002 | +1% |

Nothing here moved with the restructuring. The first row's 145 is the median of 198 and 92:
one run was disturbed, and the other is the record's 93. A `reduce` of pairs is the
interpreter's (the JIT doesn't compile a total carried along a flattened loop), and its two
rows with the JIT off are 11% faster in this run, with nothing changed that it runs.

## The README's examples

[`loop-readme-benchmarks.md`](../../../../../../unison-src/transcripts-manual/loop-readme-benchmarks.md):
the median of three runs with `UNISON_JIT=on` and of two with `UNISON_JIT=off`. Beside
[2026-12-08-readme-examples.md](2026-12-08-readme-examples.md) (`71d9c1bba`).

| Row | JIT on, ps | change | JIT off, ps | change |
| --- | --- | --- | --- | --- |
| `range` | 15 | +15% | 125 | +2% |
| `expand` | 198 | +5% | 1,122 | -4% |
| `read` | 98 | -2% | 64 | +2% |
| `gather` | 590 | +4% | 1,168 | -4% |
| `search` | 7,300 | -3% | 7,410 | -3% |
| `map` | 106 | +6% | 331 | +1% |
| `mapCollect` | 350 | -1% | 525 | -1% |
| `filter` | 451 | +2% | 2,051 | +5% |
| `somes` | 1,351 | +2% | 6,067 | +2% |
| `takeThrough` | 217 | -56% | 1,167 | -44% |
| `scan` | 384 | -3% | 448 | -1% |
| `scanLeft` | 298 | +0% | 4,224 | -1% |
| `dot` | 129 | +2% | 255 | +2% |
| `dotShorter` | 130 | +2% | 253 | +5% |
| `zipRows` | 225 | +3% | 1,407 | -1% |
| `align` | 131 | +5% | 254 | +2% |
| `alignLonger` | 892 | +1% | 4,664 | -14% |
| `orElse` | 354 | +1% | 3,446 | +1% |
| `exact` | 129 | +2% | 251 | +1% |
| `reduce` | 65 | +2% | 71 | +1% |
| `reduceRows` | 187 | -1% | 1,098 | +0% |
| `fold` | 149 | +1% | 2,080 | -0% |
| `foldText` | 324,091 | +2% | 301,666 | +1% |
| `generic` | 514,889 | +2% | 491,219 | +2% |
| `centered` | 480 | +1% | 987 | +1% |
| `expandWith` | 52 | +8% | 576 | +2% |
| `filterCollect` | 797 | +5% | 1,783 | +1% |
| `into` | 141 | +2% | 320 | +3% |
| `histogram` | 1,088 | +1% | 1,161 | +1% |
| `twoResults` | 624 | +2% | 1,837 | -0% |
| `simpleExample` | 282 | | 3,473 | |
| `mean` | 98 | +10% | 593 | +3% |
| `slidingMean` | 359 | +0% | 2,861 | +1% |
| `csr` | 2,825 | -4% | 3,697 | -5% |
| `minIndex` | 400 | +3% | 34,367 | -5% |

`simpleExample` wasn't in the record. What moved by more than 5%:

- **`takeThrough`, 498 to 217 ps (1,167 from 2,086 with the JIT off).** The record is of
  December 8; `takeThrough` became a search for the first match on December 10
  (`82eb05add`), which is the likely cause. It wasn't measured between.
- **`mean`, 89 to 98 ps.** It was 98 to 114 when measured at `43a4282f2` too, before the
  restructuring: not from it, and not explained.
- **`range` 13 to 15, `map` 100 to 106, `expandWith` 48 to 52.** A few picoseconds on the
  fastest rows, the same in each of the three runs.
- **`alignLonger` with the JIT off, 5,446 to 4,664:** its two runs were 4,127 and 5,201,
  so it is noise.

So the restructuring cost nothing that these programs measure. The slow rows are the ones
of the record before it: an `alignWith` of a flattened loop and an array (4,578 ps), a
`reduce` of pairs along a flattened loop (17,453), and a `scanLeft` and a `fold` along a
flattened loop (2,470 and 1,038), none of which the JIT compiles.
