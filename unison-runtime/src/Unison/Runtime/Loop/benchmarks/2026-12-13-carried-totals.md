# A `fold` and a `scanLeft` along a flattened loop, compiled

[`loop-levels-benchmarks.md`](../../../../../../unison-src/transcripts-manual/loop-levels-benchmarks.md)
with `UNISON_JIT=on`, optimized build, Apple M6, two runs (the lower of each), before and
after the JIT took a `fold` or a `scanLeft` that is carried from one row to the next: its
stage starts again only under a new segment of the loop it is carried over, and else goes
on from what the row before left. Picoseconds per element. Before:
[2026-12-12-remeasured.md](2026-12-12-remeasured.md).

| Pipeline | Before, ps | After, ps |
| --- | --- | --- |
| a `scanLeft` by `Float.+` of the matrix flattened, folded | 2,470 | 457 |
| a `fold` of the matrix flattened | 1,038 | 846 |
| a `fold` of three levels flattened twice | 1,128 | 876 |
| a `takeThrough` along the matrix flattened that never passes, folded | 1,303 | 886 |
| rows with no last slot, flattened, a million slots to the cut, folded | 1,178 | 676 |

The other 23 rows are within 4% of the record, in one run or the other.

The `scanLeft` is now at the speed of a `scan` of the same loop (465). The `fold` rows are
of `a * 3 + b`, each step waiting for the one before: about four cycles an element, which
is what is left. (A `fold` of rows that aren't flattened runs eight rows' chains side by
side, at 147 ps in the README's row; along a flattened loop there is one chain.)

Still the interpreter's: a `reduce` of pairs along a flattened loop (17,000 ps: its eight
running values and the elements not yet in them go from row to row), and the reads of an
`alignWith` of a flattened loop and an array (4,400 ps: checked at each slot, where a side
can be done, in place of a run).
