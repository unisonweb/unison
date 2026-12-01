# 2026-12-01: worker arguments through the context on arm64

The cost of passing a worker's argument pairs past the third through the context's `wargs`
instead of on the C stack (design.md, "The register entry"; the crash it fixes is in
development.md). One optimized build, the two arms on the same binary:
`UNISON_JIT_DISABLE=ctxargs` under `UNISON_JIT_DEBUG=1` is the old convention.
`jit-benchmarks.md` under `UNISON_JIT=on` on an arm64 Mac, the arms interleaved, best of two runs
each over its 44 rows.

| | context over C stack |
|---|---|
| geometric mean | 1.00x |
| lowest row | 0.97x |
| highest row | 1.02x |

Within noise on every row. A self tail call stored its stack arguments to memory and loaded them at
entry before, and does the same through the context now; a call LLVM inlines loses both.
