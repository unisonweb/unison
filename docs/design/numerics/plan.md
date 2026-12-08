# Numeric arrays: implementation plan

How to build [numeric.md](../numeric.md) in steps. Each milestone ends with
something that works, is tested, and could be merged on its own. The early milestones get
the semantics right everywhere; the later ones only make things faster. Since a recognized
function must return the generic loop's bits, every speedup is checked against the slow path
that came before it.

## Status

As of 2026-11-30, every milestone has a working version; what is left is listed at the end
of this section.

- **M0 is done** (`00e0f9a1a`): numeric.md's reference kernels for `reduce` and `scan` of
  `Float.+` in `cbits/numeric`, checked bit for bit against a Haskell reference model
  (`Unison.Test.Runtime.Numeric`) at every length to 3000 and each offset.
- **M1 is done** (`33a5d3c99`, `6c9f47355`): the types, the basic operations, `Float.mulAdd`,
  values that compare, hash, print, decompile and serialize. Representation as below, in
  `Unison.Runtime.PrimitiveArray`.
- **M2 is done** (`f5fe6264e`): every operation in numeric.md, generic. The higher-order ones
  are ANF builtins (`Unison.Runtime.Builtin.Numeric`); the rest are foreign functions
  (`Unison.Runtime.PrimitiveArray.Ops`).
- **M3 is done.** Kernels (`cbits/numeric/kernels.c`, `vector.inc`) for every numeric builtin
  that has a vector or C form: `Float` arithmetic, `min`, `max`, `abs`, `sqrt`, `pow`,
  `logBase` and the libm functions; `Nat` and `Int` arithmetic, division and `mod`, shifts,
  bit operations, `negate`, `signum`, `increment`, `complement`, `popCount`, leading and
  trailing zeros, `truncate0`, `isEven`, `isOdd`; every conversion and representation;
  comparisons into `Bits`; `reduce` in the defined tree for every combining builtin; `scan`
  of `Float.+`, `Nat.+` and `Int.+`; `zipWith3 Float.mulAdd`; `filter` by a comparison with a
  scalar; `scatterWith` of the combining builtins; `compress`, `gather`, `gatherOr` and the
  index check; the sorting family as a stable radix sort with 11-bit digits. An operation
  that can fail (a division by zero, a shift by 2^63 or more) checks its operands first and
  leaves a failing call to the generic loop, which raises where it would have.
- **Dispatch by CPU is done for x86-64** (`0058cce93`): the kernels that vectorize are
  compiled for AVX-512, for AVX2 with FMA and for the baseline, and each call goes to the
  CPU's copy; `UNISON_NUMERIC_ISA=base` or `avx2` caps it. Checked by cross-compiling (each
  copy uses its own registers); run only in CI, since this machine is arm64.
- **Under the JIT the kernels are compiled for the host CPU.** `cbits/numeric/jit.c` is
  `vector.inc` as one translation unit; `gen-helpers.sh` makes it LLVM IR (`numeric/jit.ll`,
  checked in and hash-checked in CI like the JIT's other IR), which the JIT compiles at
  `default<O2>` with the host's features once LLVM is loaded: on the compile thread under
  `on` (about 100 ms, not on the startup path), at startup under `eager`. Each exported
  kernel then calls the JIT's copy through a slot, and the static copies stay for the
  interpreter alone and for a JIT that failed. So any CPU LLVM knows gets its own code:
  AVX-512 or AVX10 on x86-64, SVE on arm64 (its loops vectorize with scalable vectors;
  the explicit 8-lane operations stay NEON unless LLVM is told the vector width, not done).
  Nothing in the IR lets the backend contract or reorder (checked by compiling it with
  LLVM 20, the oldest the JIT takes, for skylake-avx512, haswell, x86-64 and neoverse-v1:
  the only FMAs are `Float.mulAdd`'s). `UNISON_JIT_DISABLE=numeric` (under
  `UNISON_JIT_DEBUG`) keeps the static copies.
- **M4 and M5:** a function is recognized from the closure when the operation is called,
  which covers literal arguments too, so there is no call-site pass: a builtin alone or
  applied to one scalar. `UNISON_OPTIMIZATIONS=-kernels` turns all of it off. One foreign
  call per operation checks the arguments and runs the kernel (about 230 ns).
- **M6 is done** (`aa41c23fb`, `334b8f25f`), in `Unison.Runtime.PrimitiveArray.Lambda`: a lambda
  given to `map`, `zipWith`, `zipWith3`, `filter`, `convolve` or `scatterWith` whose body is
  a straight line of numeric builtins (and comparisons and `Boolean.not`, giving a Boolean)
  over its arguments, literals and captured numbers runs as passes over blocks of 1,024
  elements. The plan is read from the closure's own code: a partial application carries
  its combinator's MCode, a straight line of `Prim1`, `Prim2` and `Lit` instructions ending
  in a `Yield`, so no runtime access to the code cache was needed. `scatterWith` takes plain
  scatter (`_ x -> x`) and `old x -> old op x`.
- **Compiled lambdas run as fused loops under the JIT** (`Unison.Runtime.PrimitiveArray.Fused`).
  (`a7e94715f`, `68ce78749`; blocks in C `8a801049f`.) Without it, a plan runs in blocks of 1,024 in C (`cbits/numeric/plan.c`, one foreign call
  per operation). With it, the plan becomes one loop over the elements, generated as IR in
  `Lambda.hs` with explicit vectors of eight elements and a scalar tail, not left to LLVM's
  loop vectorizer (which gives up on a loop that can stop early, as one with a checked
  operation does). In the vector body an operation that is one instruction (IEEE
  arithmetic, integer operations, comparisons, conversions) is that instruction on eight
  lanes; any other, and the scalar tail, calls its scalar function from `cbits/numeric/ops.c`,
  made from the same expression as the kernel (`ops.h` lists each once). A failing lane
  stops the loop at the start of its eight. On arm64 the eight-element store is emitted as
  four ordered stores of two: the JIT runs without LLVM's instruction scheduler, and one
  store of eight came out as one `stp` and two single stores, a third slower in L1.
  `numeric-arrays.md` runs every operation in a lambda against a hand loop (`lambdaOps`).
  A loop is keyed by the plan's shape, its numbers passed as arguments, so every closure of a lambda shares it; it compiles on the compile thread under
  `on` (about 3 to 7 ms; the blocks run meanwhile) and at first use under `eager`. Bits
  results are packed a word at a time; convolve keeps a block of accumulators in the loop.
  At 100,000 elements a two-step map runs at the speed of a single kernel (0.27 to 0.13 ns
  per element), zipWith 0.32 to 0.18, filter 1.5 to 0.33, convolve 1.0 to 0.61. The proof
  runs `numeric-arrays.md` under `eager` too, so every compiled lambda goes through a loop.
- **JIT:** packed array `size`, `read` and `write` are generated inline, so the generic loops
  run natively (4 to 6 ns per element for map and zipWith).
- **Speed** (Apple M-series, 100,000 elements, ns per element): kernels 0.06 (reduce) to 0.2
  (scan); compiled lambdas without the JIT 0.16 to 0.32 for one to two steps (blocks in C),
  with it 0.12 to 0.18 (fused loops, a two-step map as fast as one kernel), filter 0.30, a
  5-tap convolve 0.59; sort 8.5. Against 130 for the generic loop interpreted. In
  `unison-runtime/src/Unison/Runtime/JIT/benchmarks/2026-11-29-numeric-arrays.md`.
- **Float to int conversions saturate** in the interpreter too (`9632a2144`), as numeric.md
  says and as the JIT's `fptosi.sat` already did; they went through `Integer` and kept the
  low 64 bits, so interpreter and JIT disagreed out of range.
- **Testing:** `unison-src/transcripts/idempotent/numeric-arrays.md` gives the same output
  with the JIT off, with it on, with kernels off and, on x86-64, under each instruction set
  cap (all run by `scripts/proofs/transcripts.sh`). It compares every operation with a
  model over lists written in Unison from numeric.md, and every recognized builtin and
  compiled lambda with a loop written over `read` and `write`, on inputs with the hard
  values. The runtime tests check the C reduce, scan and sorting kernels against Haskell
  references.
- `foldLeft`, `reduce` and `scan` take the seed before the function (`9b4f80fc9`).

Left to do (as of 2026-11-30):

- **Small arrays pay for the plan on every call.** At 1,000 elements a compiled lambda costs
  about 0.6 us per call on top of its loop: the plan is read from the closure, encoded, and
  its loop looked up by that encoding each time. Caching the plan by the closure's code (the
  combinator and the shape of its captured values) would remove most of it.
- **Checked integer operations stay scalar inside fused loops.** NEON has no vector integer
  division, so `Nat.mod x 7` does eight scalar divisions per vector (0.44 ns per element). A
  divisor known when the loop compiles would become a multiplication, but loops take their
  numbers as arguments so that closures share them; specializing on a divisor would mean a
  loop per value.
- **SVE's vector width.** The JIT's copies (kernels and fused loops) vectorize loops with
  scalable vectors on an SVE CPU, but the explicit 8-lane operations stay NEON unless LLVM
  is told the width (`-aarch64-sve-vector-bits-min`, from `prctl(PR_SVE_GET_VL)` on Linux).
- **Scatter is scalar on every target** (numeric.md's AVX-512 conflict detection is not used),
  and `compress`, `gather` and the sort are plain C.
- **No call-site rewriting,** so `ir.optimized` doesn't show kernel calls; recognition at run
  time covers the same cases.
- **Lambdas over `Bits` inputs are not compiled** (their elements are packed); they run the
  generic loop. A lambda giving a Boolean into `Bits` is compiled.
- **A Haskell entry point for each kernel,** for tests of every kernel and fused loop at every
  length and ISA level from the runtime suite, beyond what the transcript checks. It would
  also cover what Unison can't observe: where a kernel or loop stops when a checked operation
  would fail (the generic loop then raises, uncatchably).
- **Not yet run on x86-64:** the AVX-512, AVX2 and baseline copies, the JIT's kernel copies
  and the fused loops' vector code have only been compiled for x86 here; CI is their first
  run. On Windows the JIT's IR calls `pow` and `log` from the process, as generated code
  already does.
- **Kernels look slower under `jit=on` at 1,000 elements** (map 0.42 against 0.37 ns per
  element, reduce 0.30 against 0.25; the same at 100,000). The JIT's kernel copies compile to
  the same vector code, so the call from native code is the likely cost; not measured.
- **Upstream:** the branch is on the fork only.

Additions to numeric.md's API, and deviations:

- `PrimitiveArray.Floats.fromList` (and `Ints`, `Nats`, `Bits`), `PrimitiveArray.toList` and
  `PrimitiveArray.size`. Decompiling a `PrimitiveArray` value needs a term that builds one,
  and tests need a way in and out.
- Helper builtins under `MutablePrimitiveArray.internal.*` (the loops, the unchecked element
  access, the argument checks, the kernel entries). They have no type in parser-typechecker,
  so no user code can name them. To make this possible, builtin code may now call builtins:
  the builtin combinators are emitted with the numbering of builtins (`Machine.Types`,
  `Standalone`).

Decisions:

- **The constructors fix the region** (2026-12-06, reversing an earlier decision to keep them
  polymorphic in `g`). A `g` that appears only in the result (`new`, `thaw`, `unsafeThaw`)
  lets the caller tie a new array to any ability, or to none; the typechecker solved it as
  `{}`, so the array could be written from code with no `IO` or `Scope`, and a signature
  couldn't give it a region either. Each constructor now comes in an `IO` and a `Scope`
  version, as `IO.arrayOf` and `Scope.arrayOf` do: `MutablePrimitiveArray.Nats.IO.new`,
  `MutablePrimitiveArray.Nats.Scope.new`, `MutablePrimitiveArray.IO.thaw`, and so on.
- **No chunking.** Kernels run to completion in one `unsafe` call. The delay this adds to GC and
  preemption on large arrays is accepted: the kernels are fast enough not to matter.
- **Name clashes are the user's to resolve.** Names such as `MutablePrimitiveArray.foldLeft`
  can capture an unqualified `foldLeft` by suffix; qualified names avoid it.
  (`transcripts-using-base/base.u` now says `List.foldLeft`.)

For later:

- **A crash in the JIT's register workers.** The first `reduce` kept its eight lane
  accumulators as eight more arguments of its loops (12 and 13 arguments). Under
  `UNISON_JIT=on` (not `eager`), after the `map` and `filter` sections had compiled, the
  transcript died with a segfault in generated code: a byte write to an address that was one
  of the test's random Nats, as if a write barrier ran on an unboxed word.
  `UNISON_JIT_DISABLE=worker` made it go away, and so did keeping the accumulators in a
  scratch array (what the loops do now, at most 6 arguments). A Unison function of the same
  shape and arity did not crash, so the trigger is not just the arity; the repro is the
  transcript at `f5fe6264e` with `reduce` reverted to the eight-argument loops. Worth
  finding: user code with many arguments may hit it too.

## Principles

- **Semantics first, speed second.** M1 and M2 give the whole API, correct and slow. Every
  later milestone swaps in faster code behind the same API and is tested against what it
  replaces.
- **One reference, written from the doc.** A pure Haskell model of every operation,
  translated line by line from the definitions in numeric.md (the tree order of `reduce`, the
  block order of `scan`, the search steps, the float order). It is the oracle for every test.
  It is never optimized.
- **Recognition can always be turned off.** A setting, `UNISON_OPTIMIZATIONS=-kernels`,
  in the same family as `-replacements` ([JIT/Config.hs](../../../unison-runtime/src/Unison/Runtime/JIT/Config.hs)),
  makes every operation run its generic loop. Each differential test runs a program both
  ways and compares.
- **Compare bits, not values.** Tests compare floats by their 64-bit patterns, except that
  any two NaNs are equal (numeric.md lets NaN payloads differ). `-0.0` against `+0.0` is a
  failure.
- **Every recognized builtin gets a test because it is recognized.** The conformance tests
  enumerate the recognition table itself. Adding a builtin to the table adds it to the tests
  automatically, so nothing is recognized without being checked against its scalar builtin.

## Where things live

| Piece | Location |
| --- | --- |
| Types and signatures | `parser-typechecker/src/Unison/Builtin.hs` (beside `MutableByteArray`) |
| Foreign function tags | `unison-runtime/src/Unison/Runtime/Foreign/Function/Type.hs` |
| Interpreter implementations | `Foreign/Function.hs` (leaf operations), `Builtin.hs` (operations written as ANF, the way `specialize` is) |
| Value wrapper, equality, hashing, serialization | `Foreign.hs`, `Stack.hs`, `Serialize.hs`, `ANF/Serialize.hs`, `Render.hs` |
| Kernels | new `unison-runtime/cbits/numeric/*.c`, one file per family |
| Call-site recognition | new `ANF/Kernels.hs`, run from `ANF/Optimize.hs` |
| Closure recognition and the lambda planner | new `Runtime/Numeric/Recognize.hs`, `Runtime/Numeric/Plan.hs` |
| Reference model | new `unison-runtime/tests/Unison/Test/Runtime/Numeric/Reference.hs` |
| JIT | `JIT/Codegen.hs` (its foreign-call tables), `cbits/jit_builtins_arrays.c` |

## Representation

- **One heap object for all four element types:** `WrapPrimArray !ElemKind !(MutableByteArray# RealWorld) !Int`.
  The `Int` is the length in elements. `ElemKind` is `Floats | Ints | Nats | Bits`.
  `PrimitiveArray` is the same wrapper with a different type tag, so `unsafeFreeze` and
  `unsafeThaw` only re-tag it.
- **`ElemKind` is needed at run time** because `read`, `write` and the generic loops must
  box and unbox elements, and the kernels dispatch on it.
- **Bits are packed into 64-bit words, little-endian within each word.** Bit `i` is bit
  `i mod 64` of word `i / 64`, which is the layout AVX-512 mask registers and `vcompresspd`
  use. Padding bits past the length are always zero, so `Bits.count` and equality can read
  whole words.
- **Kernels take unpinned arrays through `unsafe` FFI calls.** No GC can happen during an
  unsafe call, so the address is stable. A long call delays GC and preemption; that is
  accepted (no chunking, see Status).

## Milestones

### M0: Reference model and test harness

No user-visible change. This milestone is the oracle and the generators that everything
else is checked against.

- **`Reference.hs`:** every operation in numeric.md over Haskell lists or `Vector`s,
  following the doc's definitions literally. Includes the tree `reduce`, the block `scan`,
  the `search.indices` steps, the stable sort with the float order, and the
  conversions (saturating `truncate`, half-to-even `round`, wrapping `ceiling` and `floor`).
- **Generators** (extending `tests/Unison/Test/Gen.hs`):
  - floats biased toward the hard values: `±0.0`, `±inf`, NaNs with several payloads and
    both signs, subnormals, `±2^63` and its neighbours, values with a fractional part of
    exactly `0.5`, and values near `maxBound :: Int`;
  - lengths biased toward 0 to 17, around 127 to 129, around 1023 to 1025, and up to 3,000,
    which crosses every step of `reduce`'s step-down and every block boundary of `scan`;
  - offsets that are and aren't multiples of 8 elements, and for `Bits`, of 64 bits;
  - order-sensitive combining functions for `reduce` and `scan`, such as
    `f a b = a * 1000003 + b` (wrapping), which differ for every grouping and every order.
- **Model self-tests:** for an associative and commutative `f`, the model's `reduce` equals
  a left fold. For an associative `f`, the model's `scan` equals a left scan. The float sort
  is a permutation and is stable. These check the model against the doc's stated
  consequences.
- **Port the doc's C reference kernels** (`sum`, `prefix_sum`) into the test suite as the
  first check that C code matches the model, for every length from 0 to 3,000.

**Done when:** the model and its generators are in `unison-runtime`'s test suite, and the two
C reference kernels pass against the model on arm64 and x86 in CI.

### M1: Types, basic operations, `Float.mulAdd`

Arrays exist and work in the interpreter and the JIT. There are no higher-order operations
yet.

- **Builtin types** `MutablePrimitiveArray` and `PrimitiveArray`, with type tags in
  `TypeTags.hs`. Constructors, `size`, `read`, `write`, `copyTo`, `fill`, `freeze`, `thaw`,
  `unsafeFreeze`, `unsafeThaw`, and `Bits.count`.
- **Values:** universal equality, comparison and `murmurHash` on `PrimitiveArray`;
  serialization (a new value tag, with the element kind and the raw words written
  little-endian); `Render` and decompilation (as `PrimitiveArray.Floats.fromList [...]`, or
  similar). `MutablePrimitiveArray` is not serializable, like `MutableArray`.
- **`Float.mulAdd`:** the interpreter calls C `fma`. GHC 9.10's `fmaddDouble#` would also
  work, but using one C function in both places guarantees the interpreter and the JIT agree.
  In the JIT it is LLVM's `llvm.fma.f64`. On x86 without FMA, both lower to a software
  routine, and the test below checks that it is correctly rounded.
- **JIT:** `read`, `write` and `size` as inline native code, like the byte-array reads in
  `Codegen.hs`'s `arrayForeign`. That keeps Unison-level loops over arrays fast before any
  kernel exists. The rest are C helpers listed in `builtins.md`.

Tests:

- **Transcript `numeric-arrays.md`** in `unison-src/transcripts/idempotent`, built only from
  builtins like `jit-tests.md`, and run with the JIT off and on.
- **Bounds:** every out-of-range slice raises and leaves the destination's bits unchanged.
  Checked by snapshotting the array before the call and comparing after.
- **`unsafeFreeze` sharing** is observable (a write shows through), and `freeze` does not
  share.
- **Serialization round trip and hash stability:** a checked-in hash of a serialized
  `PrimitiveArray` of each kind, so an accidental format change fails the test.
- **`Float.mulAdd` against an exact oracle:** compare it with a computation in Haskell
  `Rational` that is rounded once, on generated triples plus known hard cases (products that
  cancel, results that are subnormal). This runs on every CI target, which matters most for
  Windows: mingw's `fma` has been incorrectly rounded in the past.

**Done when:** the transcript passes with the JIT off and on in all five CI configurations,
and the JIT does not exit on `read`, `write` or `size`.

### M2: Every operation, generic only

The full API runs through its generic loop. It is correct everywhere, and its speed is
whatever the interpreter or the JIT makes of the loop. This is the semantic baseline that
every later milestone is tested against.

- **Higher-order operations as ANF code in `Builtin.hs`.** Each operation does all of its
  checks first (bounds and overlap, through one foreign call), then runs a loop that applies
  `f` with `TApp (FVar f)`, as `specialize` does. Builtins are single `SuperNormal`s, so a
  loop needs either a self-call to a second builtin reference (for example
  `MPA.map.loop`), or the loops written as Unison source and compiled into the builtin set.
  **The first task of M2 is a short spike to pick one,** checked against the JIT: the loop
  must compile natively, and calling `f` must not exit.
- **`reduce` and `scan` follow the tree and block orders** even in the generic loop. They
  are written to mirror the C kernels, including an 8-lane accumulator kept as eight local
  variables.
- **Leaf operations without a function argument as C from the start:** `sort` and its
  family (the radix sort), `compress`, `gather`, `gatherOr`, `Bits.indices`, `Nats.range`
  and `Bits.count`. They have no recognition step and a single implementation, so there is
  nothing to make generic first. Writing them as portable scalar C now also means M3 only
  vectorizes them.
- **`filter`, `filter.indices` and `scatterWith`** are generic loops for now.

Tests:

- **Model conformance in the Haskell suite:** for every operation, generated inputs are run
  through the runtime, both interpreted and through a small Unison driver, and compared with
  `Reference.hs`. This includes the order-sensitive `f`s for `reduce` and `scan`, which pin
  down that the generic loops follow the defined trees exactly.
- **Overlap rules:** exact in-place use works where the doc allows it (`map`, `scan`,
  `compress`, `filter`, `sort`, and `gather` into its index range). Every partial overlap
  raises before writing.
- **Failure inside `f`:** a `bug` part way through leaves the elements before the failure
  written and the rest untouched. This is allowed, not required, but it should be
  deterministic in the generic loop, so the test fixes it.
- **Sort properties:** stability against `Data.List.sortBy`; NaNs last ascending and first
  descending, in original order; `-0.0` before `+0.0`; `sort.indices` composed with
  `gather` equals `sort`; a multi-key sort built from stable passes; `smallest.indices k`
  equals the first `k` entries of `sort.indices`, ties included.
- **The transcript grows** one section per operation, still run with the JIT off and on.

**Done when:** every signature in numeric.md exists and passes model conformance, and the
transcript is identical with the JIT off and on.

### M3: The kernel library, called directly

Vector C kernels for everything the recognizer will target, tested in isolation before
anything calls them automatically.

- **Elementwise kernels** for every recognizable builtin, in each operand shape
  (array-array, array-scalar, scalar-array), writing in place or out of place. The code uses
  the doc's 8-lane `v8` vector type with `-ffp-contract=off`, so each lane is one IEEE
  operation and the bits cannot depend on the target.
- **Kernels that must reproduce GHC, not the hardware.** These are each kernel's main risk,
  and each gets its own edge-case table:
  - `Float.min` and `Float.max` (GHC's `min x y = if x <= y then x else y`, which is neither
    `fmin` nor `minpd` with NaN or `±0`);
  - shifts by 64 or more (Haskell's `shiftL` against `vpsllq` and arm64's `ushl`);
  - `Nat.drop` saturating;
  - integer division by zero (the kernel stops and reports the index, and the caller raises
    as the scalar builtin does);
  - the conversions in numeric.md's list, including the x86 lane fix-ups for
    `cvttpd2qq`.
- **`reduce`, `scan` and `convolve` kernels** for the recognized builtins, starting from the
  doc's reference kernels.
- **Vectorized `compress`, `gather`, `gatherOr` and the bounds pass.** Plain and additive
  `scatterWith` kernels for the numeric builtins, scalar except under AVX-512
  (`vpconflictq`).
- **Dispatch by CPU at startup, not at build time.** The build cannot use `-mcpu=native` in
  binaries that are distributed. Each kernel family is compiled several times with
  `__attribute__((target(...)))`: SSE2, AVX2 and AVX-512 on x86, and NEON on arm64 (SVE
  later, if ever). A function-pointer table is filled from `cpuid` and `hwcap` at startup.
  `UNISON_NUMERIC_ISA=sse2|avx2|avx512|neon` forces a lower level, for tests and for
  bisecting.
- **A direct test entry point.** The kernels are reachable from the Haskell test suite by
  FFI without going through Unison, so they can be tested against the model one at a time.

Tests:

- **Kernel against model for every kernel:** every length from 0 to 3,000, offsets 0 to 7
  (0 to 63 for `Bits`), and in-place and out-of-place variants, with the special-value
  generators.
- **Every ISA level on every machine:** the x86 CI jobs run the kernel suite once per level
  the machine supports, forced with `UNISON_NUMERIC_ISA`. AVX-512 is not on every CI runner.
  Where it is missing, an optional job runs that level under Intel SDE. If SDE is not
  practical, a weekly job on a machine with AVX-512 runs it instead.
- **Golden hashes across targets.** One test runs every kernel over a fixed pseudo-random
  input, hashes all the outputs with NaNs canonicalized for hashing only, and compares the
  result with one checked-in hash. All five CI configurations and every ISA level must
  produce that same hash. This is the single most direct test of "one result everywhere".
- **Edge-case tables** for min, max, shifts, saturation, division and conversions, written
  out by hand from the scalar builtins' Haskell definitions, not computed by them.

**Done when:** every kernel matches the model at every ISA level on all five CI targets, and
the golden hash agrees everywhere.

### M4: Recognizing builtins at call sites

`MPA.map Float.+`, `MPA.reduce -0.0 Float.+`, `MPA.map (Float.* 2.0)` and similar calls
are rewritten to kernel calls in the intermediate code.

- **A pass in `ANF/Optimize.hs`** that rewrites an operation applied to a known builtin,
  or to a builtin partly applied to scalar variables or literals, into a call of the kernel
  entry for that builtin and shape. The scalars are passed through. `ir.optimized` shows the
  kernel call.
- **The recognition table** maps each builtin to its kernels, the operations that accept it
  (`reduce` and `scan` take only the associative set in numeric.md), and its operand types.
  The tests enumerate this table.
- **In the JIT,** each kernel entry is a direct C call from native code. There is no exit.
  This means adding the entries to `Codegen.hs`'s foreign-call tables and to `builtins.md`.

Tests:

- **Builtin conformance, generated from the table:** for each entry and each operation that
  accepts it, run the operation with recognition on and off (`-kernels`) on generated
  inputs, and compare bits. This also checks that every recognized builtin's kernel agrees
  with the scalar builtin in the interpreter, since the generic loop calls the scalar
  builtin.
- **`ir.optimized` transcript:** one recognized call of each shape shows its kernel call, and
  near misses do not, such as a builtin partly applied to a non-scalar or `reduce` with
  `Float.-`. Keeping this in a transcript means a regression in recognition shows up as a
  diff.
- **The M2 transcript passes unchanged,** now partly through kernels, with the JIT off and
  on.

**Done when:** builtin conformance passes for the whole table on all targets, and
`reduce -0.0 Float.+` runs within 2× of the C reference kernel under the JIT.

### M5: Recognizing closures at run time

A function value that reaches an operation at run time (a parameter, or the result of
`specialize`) is recognized when the operation is called.

- **When an operation is called,** inspect the closure. Recognize a builtin reference, a
  partial application of a builtin to scalars, or a combinator whose code is a recognizable
  lambda (M6). This reuses the code lookup that `runtime.ir` and `specialize`'s
  `specializeClosure` already do.
- **Cache the verdict by code reference.** Unrecognized is cached too, so failed recognition
  costs one map lookup per call, not one inspection. The cache is per process and never
  invalidated, since code is content-addressed.

Tests:

- **The same conformance runs as in M4,** but with the function passed through an opaque
  parameter, so only run-time recognition can find it.
- **A `specialize` transcript:** a generic function specialized on `Float.+` becomes
  recognizable, which `runtime.ir` shows.
- **Overhead on tiny arrays:** a microbenchmark with length 0 to 8 and an unrecognized `f`,
  showing that the verdict lookup does not make small calls noticeably slower than M2. This
  benchmark is recorded and gates the milestone.

### M6: Compiling lambdas

Lambdas such as `x y -> Nat.toFloat x * y + c` run as passes over blocks, as described in
numeric.md's "Compiling lambdas".

- **The planner:** convert the lambda's ANF body into a list of lets. Classify each let as
  scalar (hoisted out and computed once) or a pass. Allocate scratch buffers by liveness, and
  write the last pass straight into the destination. Bail out on any unrecognized call,
  branch or non-scalar capture.
- **The executor:** run the plan block by block with blocks of 1,024 to 2,048 elements. Hook
  it into `map`, `zipWith`, `zipWith3`, `filter` (with `compress` on each block's `Bits`) and
  `convolve` (one tap per pass round).
- **Cache plans** by code reference, and bind captured scalars on each call.
- **Recognize at both sites:** M4's call-site pass for literal lambdas, and M5's run-time
  path for closures.

Tests:

- **A random lambda generator,** in the style of `specialize-differential.md`. It generates
  typed lambda bodies over the recognized builtins: mixed `Nat`, `Int`, `Float` and `Boolean`
  operands; conversions; captured scalars; repeated use of a temporary (to exercise
  liveness); and bodies with 1 to 20 lets. Each lambda is run through `map`, `zipWith`,
  `zipWith3`, `filter` and `convolve` with recognition on and off, and the bits are
  compared. The transcript records the seed and the number of programs, so a failure
  reproduces.
- **Planner unit tests in Haskell:** the number of buffers equals the maximum number of
  temporaries live at once on hand-written examples; in-place reuse happens exactly when an
  operand dies; and lambdas that should bail out (a branch, an unrecognized call, a captured
  list) do.
- **Failure positions:** a `Nat` division by zero in pass 3 of block 5 leaves blocks 0 to 4
  fully written, and an exception is raised. Check that the planned and generic paths both
  raise; the extent of the partial write may differ, since the doc allows it.

**Done when:** the lambda generator passes a few thousand programs on all targets, and a
recognized two-operation lambda runs within 2× of the same operations hand-fused in C on
data larger than L1.

### M7: Speed

Tuning, with a benchmark record for each change in
`unison-runtime/src/Unison/Runtime/JIT/benchmarks/` (the existing convention).

- **Targets from numeric.md:**
  - `reduce -0.0 Float.+` at the load limit (0.052 ns per element in cache on an M1);
  - `scan -0.0 Float.+` at about 0.22 ns per element;
  - elementwise kernels at load and store bandwidth;
  - lambda passes 1.3 to 1.7× a fused loop in cache, and equal to it beyond cache.
- **ISA-specific work only where measurements call for it:** AVX-512 `vcompresspd` for
  `compress` and `filter`; `vpconflictq` for `scatterWith`; a NEON table-driven `compress`;
  scalar gathers on Intel parts with the Gather Data Sampling mitigation (detected at
  startup).
- **Radix sort tuning:** pass skipping when a byte is constant across all keys, and a
  smaller fallback sort below some length.
- **A benchmark suite in Unison:** sum, dot product, axpy, prefix sum, histogram (with
  `search.indices` and `scatterWith`), a 2D stencil with `convolve`, top-k, and a multi-key
  sort. Each runs at three sizes (L1, L2, DRAM) with recognition on and off, and with the
  JIT on and off, so each record shows what recognition buys.

Each ISA-specific kernel is a new implementation. It joins M3's kernel suite and the golden
hash before it is enabled.

## Testing summary

| Layer | Checks | Runs in |
| --- | --- | --- |
| Reference model | the doc's definitions, and its stated consequences | Haskell suite |
| Kernels | each kernel against the model; every length 0 to 3,000; every offset; every ISA level | Haskell suite, per CI target |
| Golden hash | all kernels produce the same bits on every target and ISA level | Haskell suite, per CI target |
| Builtin conformance | each recognized builtin's kernel against its scalar builtin, with recognition on and off | transcript, generated from the recognition table |
| Lambda fuzzing | random recognized lambdas, planned against generic | transcript, seeded |
| Semantics | bounds, overlap, sort order and stability, NaN, `-0.0`, failure | transcript, JIT off and on |
| Recognition visibility | what is and isn't recognized | `ir.optimized` and `runtime.ir` transcripts |
| `Float.mulAdd` | correctly rounded, against `Rational` | Haskell suite, per CI target |
| Speed | the numbers in numeric.md | benchmark records |

## Risks

- **The C compiler could contract or reorder floating point.** `-ffp-contract=off` must be
  set for the numeric C files (in `package.yaml`'s `cc-options`) and checked by the golden
  hash. `-ffast-math` must never be set anywhere. An `#error` guard on `__FAST_MATH__` in
  each kernel file makes that a build failure.
- **Subnormals.** Flush-to-zero must be off. GHC does not set it, but foreign code loaded
  into the same process could. The kernels' entry points can assert it in debug builds.
- **Generic loops that exit the JIT.** If calling `f` from the generic loop exits to the
  interpreter, M2 is much slower under the JIT than a hand-written Unison loop. The M2 spike
  checks this first.
- **Windows' math library.** `fma` and the rounding functions in mingw have had bugs.
  Kernels avoid libm for anything a vector instruction or a few lines of C can do exactly.
  The `Float.mulAdd` oracle test runs on Windows.

## Open questions

- **The generic loop's home** (M2's spike): settled, builtin `SuperNormal`s that call
  themselves.
- **Whether base wraps these** in a friendlier API (slices as values, for example). That
  belongs in a separate design. Nothing in this plan depends on it.
