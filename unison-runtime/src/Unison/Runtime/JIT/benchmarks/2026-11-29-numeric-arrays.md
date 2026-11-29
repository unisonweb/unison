# Numeric arrays: the first numbers

The operations on packed numeric arrays (`docs/design/numeric.md`) after M2, the first
kernels and the JIT's inline `read` and `write` (`80f34f593`). Optimized build, one run of
`unison-src/transcripts-manual/numeric-benchmarks.md` with `UNISON_JIT=off` and with
`UNISON_JIT=on`, on Apple M6. Nanoseconds per element; each
row runs until about 20 million elements have gone by, after an untimed warm-up run.

"Kernel" is the operation given a builtin it recognizes (`reduce -0.0 Float.+`, `map
(Float.* 2.0)`); "generic" is the same function wrapped in a lambda, so the generic loop runs
and calls it once per element; "by hand" is a Unison loop over `read` and `write`.

At 100,000 elements:

| Operation | Interpreter | `jit=on` |
| --- | --- | --- |
| reduce Float.+, kernel | 0.068 | 0.066 |
| reduce Float.+, generic | 135 | 6.7 |
| foldLeft Float.+, generic (no kernel) | 85 | 3.6 |
| sum, by hand | 53 | 2.7 |
| map (2.0 *), kernel | 0.126 | 0.119 |
| map (2.0 *), generic | 122 | 3.9 |
| map (2.0 *), by hand | 83 | 1.1 |
| zipWith Float.+, kernel | 0.172 | 0.181 |
| zipWith Float.+, generic | 124 | 4.9 |
| scan Float.+, kernel | 0.200 | 0.205 |
| scan Float.+, generic | 103 | 12.2 |
| sort Floats | 339 | 348 |

At 1,000 elements the kernels are 0.31 to 0.50 ns per element, so a call costs about
300 ns before the kernel runs (the argument check and the recognition, foreign calls through
the interpreter either way); the other rows match the 100,000 ones, except the hand-written
sum under the JIT (40 ns), which had not been compiled yet when its row ran.

What it shows:

- **The kernels are at the limits numeric.md names.** `reduce` at 0.066 ns per element is
  near the doc's 0.052 on an M1 (this is an M6); `scan` at 0.20 matches the doc's
  0.22. On arm64 the baseline build already uses NEON, so dispatch by CPU would mostly help
  x86-64, where the baseline is SSE2.
- **Under the JIT the generic loops are native.** `UNISON_JIT_STATS=1` counts 23,224 exits over
  the whole run, against hundreds of millions of elements: they stay in native code, and cost
  3.6 to 6.7 ns per element, the closure call each element makes. A kernel is 30 to 100 times
  faster; the interpreter is 20 to 35 times slower than the JIT.
- **`reduce` and `scan` cost more than `foldLeft` in the generic loop** (6.7 and 12.2 against
  3.6 ns), the price of the defined trees: `reduce.tree` recurses, and `scan` makes two calls
  per element.
- **The sort is the slowest thing here by far**, 340 ns per element in both modes: it is still
  Haskell's `sortBy` over a list. The radix sort in C is the next big win.
- **Small arrays pay the call.** 300 ns per call dominates below a few thousand elements.

## The radix sort

Later the same day the sorting family for Floats, Ints and Nats moved to C: a stable LSD radix
sort over 64-bit keys, eight byte passes, a pass skipped when every key shares its byte
(`cbits/numeric/kernels.c`). `jit=on`, same build otherwise:

| Operation | Before | After |
| --- | --- | --- |
| sort Floats, 1,000 elements | 113 | 11.4 |
| sort Floats, 100,000 elements | 348 | 11.6 |

30 times faster. Random float keys use all eight bytes, so every pass runs; 11-bit digits
(six passes) would be the next step.
