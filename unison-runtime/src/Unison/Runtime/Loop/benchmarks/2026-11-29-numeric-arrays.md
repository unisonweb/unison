# Numeric arrays: the first numbers

The operations on packed numeric arrays when each was a builtin of its own (`reduce`,
`map`, `zipWith`, `scan`; they are now a few lines over `Loop`), with the first kernels and
the JIT's inline `read` and `write` (`80f34f593`). Optimized build, one run of
`unison-src/transcripts-manual/numeric-benchmarks.md` with `UNISON_JIT=off` and with
`UNISON_JIT=on`, on Apple M6. Nanoseconds per element; each row runs until about 20 million
elements have gone by, after an untimed warm-up run.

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

- **The kernels are at the speed of loading and storing.** `reduce` runs at 0.066 ns per
  element and `scan` at 0.20. On arm64 the baseline build already uses NEON, so dispatch by CPU would mostly help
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

## Compiled lambdas, more kernels, 11-bit digits

At `334b8f25f`: compiled lambdas (M6), the conversion and scatter kernels, and the radix sort
with 11-bit digits. Same machine and build settings, nanoseconds per element at 100,000
elements (1,000 in brackets). "Generic" rows now pass a lambda that calls a user function, since
a lambda like `x -> 2.0 * x` is compiled.

| Operation | `jit=off` | `jit=on` |
| --- | --- | --- |
| map `(Float.*) 2.0`, kernel | 0.12 (0.37) | 0.12 (0.43) |
| map `x -> 2.0 * x`, compiled | 0.24 (0.92) | 0.24 (1.0) |
| map `x -> 2.0 * x + c`, compiled | 0.51 (1.4) | 0.50 (1.5) |
| map, generic | 131 | 4.3 |
| map `Float.truncate`, kernel | 0.42 (0.61) | 0.43 (0.65) |
| zipWith `x y -> x * y + c`, compiled | 0.59 (1.5) | 0.59 (1.6) |
| zipWith, generic | 133 | 5.7 |
| filter `x -> x < c`, compiled | 1.7 (2.3) | 1.7 (2.6) |
| convolve `acc k x -> Float.mulAdd k x acc`, 5 taps, compiled | 1.7 (2.6) | 1.7 (2.9) |
| convolve, generic | 815 | 654 |
| scatterWith `Float.+` into 64 bins, kernel | 0.44 (0.65) | 0.45 (0.71) |
| sort Floats | 8.5 (12.0) | 8.5 (12.1) |

- **A compiled lambda costs about one pass per step.** `x -> 2.0 * x + c` is two passes and
  runs at about twice the single kernel's time; numeric.md expected 1.3 to 1.7 times in cache.
  Planning the lambda on every call is part of the 1,000-element numbers.
- **Against the generic loop** a compiled lambda is 500 times faster interpreted and 10 to 20
  times faster with the JIT; convolve, whose generic loop calls the step through `call` per
  tap, gains 400 times.
- **11-bit digits:** six passes in place of eight, 11.6 to 8.5 ns per element.

## Plans run in C; the vector kernels compiled by the JIT

Two changes. The JIT compiles the vector kernels for the host CPU (`1f298e59c`; on this
machine NEON either way, so only convolve's `Float.mulAdd` changes). And a compiled lambda's
blocks run in C (`cbits/numeric/plan.c`): one foreign call per operation where Haskell made
one per step per block, and a number broadcast into a block once per operation where it was
filled for every block. Nanoseconds per element at 100,000 elements (1,000 in brackets),
`jit=off`, before and after; `jit=on` matches except where noted.

| Operation | before | after |
| --- | --- | --- |
| map `x -> 2.0 * x`, compiled | 0.24 (0.93) | 0.16 (0.75) |
| map `x -> 2.0 * x + c`, compiled | 0.51 (1.4) | 0.27 (1.05) |
| zipWith `x y -> x * y + c`, compiled | 0.61 (1.5) | 0.32 (1.1) |
| filter `x -> x < c`, compiled | 1.7 (2.3) | 1.5 (2.1) |
| convolve `Float.mulAdd`, 5 taps, compiled | 1.7 (2.6) | 1.6 (2.4); `jit=on` 1.0 (1.9) |

A standalone C model of the same work (scratchpad `fusebench`: the kernels as separate passes
over blocks, against one fused loop, contraction off) puts the fused loop at 0.11, 0.09 and
0.17 for the three map and zipWith rows: the blocks still cost 1.5 to 3 times a fused loop
on lambdas of more than one step, which is the case for compiling a loop per lambda. Block
size hardly matters between 256 and 4,096 elements in that model; 1,024 stays.

## Fused loops

Under the JIT a compiled lambda's plan becomes one loop over the elements, vectorized by LLVM
(`Unison.Runtime.PrimitiveArray.Fused`). Nanoseconds per element at 100,000 elements (1,000 in
brackets), blocks in C against the fused loop, both `jit=on`:

| Operation | blocks | fused |
| --- | --- | --- |
| map `(Float.*) 2.0`, kernel | 0.12 (0.42) | 0.12 (0.42) |
| map `x -> 2.0 * x`, compiled | 0.16 (0.73) | 0.125 (0.70) |
| map `x -> 2.0 * x + c`, compiled | 0.28 (1.07) | 0.127 (0.96) |
| zipWith `x y -> x * y + c`, compiled | 0.32 (1.25) | 0.18 (1.0) |
| filter `x -> x < c`, compiled | 1.5 (2.3) | 0.33 (1.2) |
| convolve `Float.mulAdd`, 5 taps, compiled | 1.0 (1.9) | 0.61 (1.1) |

The 1,000-element numbers are under `eager` for the fused column: under `on` the loops are
compiled in the background while the 1,000-element rows run. What is left at 1,000 elements
is the cost of a call (about 0.6 us: the plan, its loop's lookup, the arguments). The C model
predicted 0.09 to 0.17 for the first three rows; a two-step map now costs what one kernel
does, the store and the load being the work.

## Explicit vectors in the fused loops

The fused loops are now written with explicit vectors of eight elements rather than left to
LLVM's loop vectorizer. Nanoseconds per element at 100,000 elements (1,000 in brackets),
`jit=eager`, the same binary with the loop vectorizer's version (the vector loop skipped)
against the explicit one:

| Operation | loop vectorizer | explicit |
| --- | --- | --- |
| map `x -> 2.0 * x` | 0.126 (0.69) | 0.124 (0.69) |
| map `x -> 2.0 * x + c` | 0.129 (1.14) | 0.127 (1.15) |
| map `x -> 2.0 * x + c` in place | 0.137 (0.93) | 0.137 (0.93) |
| map `x -> Nat.mod x 7 + 1` | 0.46 (1.37) | 0.44 (1.34) |
| zipWith `x y -> x * y + c` | 0.180 (1.0) | 0.180 (1.0) |

- **In place was never slow:** LLVM's runtime check is on the distance from the source to
  the destination, and an exact alias passes it.
- **The first explicit version was a third slower** (0.18 for the first two rows): with the
  instruction scheduler off (the JIT's setting, cbits/jit_llvm.c), an eight-lane store
  became one `stp` and two `str` out of order. Four ordered two-lane stores on arm64 pair.
- **A checked operation** now runs eight lanes per check, but integer division has no
  vector instruction on NEON, so `Nat.mod` stays near 0.44: eight scalar divisions per
  vector. A divisor known when the loop compiles would become a multiplication; the loop
  takes its numbers as arguments, so it isn't.
