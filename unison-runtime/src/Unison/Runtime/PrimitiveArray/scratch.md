# Packed primitive arrays: scratch

Open ideas and known gaps for the packed primitive arrays described in [README.md](README.md).

### Ideas

- **Bulk operations on narrow storage and `Bits` are slow.** Sorts, searches, `compress`,
  `gather` and `matrixMultiply` use their element-at-a-time Haskell definitions (the sorts go
  through lists) unless every array holds 64-bit elements.
- **Overlap checks compare arrays by identity,** so two views of the same bytes, or a view and
  its owner, are not detected. Comparing byte ranges of the owner would fix it.
- **`compress`, `gather` and the sort are plain C,** and scatter is scalar on every target.
  Candidates: AVX-512 `vcompresspd` and conflict detection, a NEON table-driven `compress`,
  scalar gathers on Intel parts with the Gather Data Sampling mitigation.
- **Not yet run on x86-64 outside CI:** the AVX-512, AVX2 and baseline kernel copies, the
  JIT's kernel copies and the fused loops' vector code. The Windows side of `cbits/mmap.c` has
  never been run.
- **SVE.** The JIT's copies vectorize loops with scalable vectors, but the explicit 8-lane
  operations stay NEON unless LLVM is told the vector width.
- **`matrixMultiply`** is an unsafe foreign call, so a large product without a BLAS library
  holds up other threads' garbage collections. Only `Floats`; no transposes, scaling or
  accumulation into `c`.
- **Single reads and writes under the JIT** branch on the header every time: nothing hoists
  the width test out of a loop (about 0.65 ns an element at 64 bits, 1.0 ns narrow), and a
  16-bit `Float` is converted by a call.
- **16-bit `Float`s on x86-64** are converted by the interpreter in loops; arm64 uses its
  conversion instructions.
- **Checked integer operations stay scalar inside fused loops** (`Nat.mod x 7` does eight
  scalar divisions per vector on NEON).
- **Lambdas over `Bits` inputs** are not planned.
- **Serialization writes the machine's byte order.** A big-endian machine would need a swap
  to hash and load the same.
- **Big-endian data** is swapped by a user loop; there are no byte-swap builtins.
- **A Haskell entry point for each kernel** would let the runtime suite test every kernel at
  every length and instruction set, including where a kernel stops when a checked operation
  would fail, and a golden hash of all kernels across targets.
- **`PrimitiveArray.Ints.fromByteArray` and `Floats.fromByteArray`** are redundant with
  `Nats.fromByteArray` and `fromRepresentation`.
- **Other storage and API:** bfloat16; a friendlier wrapper in base (slices as values).
