# Loops of different shapes

What it cost to combine two loops whose shapes differ, before and after such a combination
was lowered to the loop IR as a space of its own (`derive` in `IR/Lower.hs`, `9ab1323b9`).
Before, the IR handled only loops of one shape, and a run that turned out to have two took
the generic path. Optimized build, `UNISON_JIT=on`, Apple M6, 100,000 elements,
picoseconds per element.

| Pipeline | Before | After |
| --- | --- | --- |
| `zipWith` of arrays of `n` and `n - 1`, summed | 709,996 | 124 |
| `alignWith` of arrays of `n` and `n - 1`, summed | 702,451 | 886 |
| `zipWith` of rows of different lengths, summed | 1,155,987 | 971 |
| dot product of two arrays of one length | 125 | 125 |

What it showed:

- **A `zipWith` of different lengths costs what one of the same length does.** Its loop is
  as long as the shorter side, and nothing else changes.
- **An `alignWith` of different lengths is about seven times slower than one of the same
  length.** Past the shorter side's end that side must not be read, so each read is
  guarded and the reads are no longer sequential runs. An `alignWith` is first lowered
  assuming one shape, and the guarded program is the second try.
- **Loops of one shape were not slowed.**
