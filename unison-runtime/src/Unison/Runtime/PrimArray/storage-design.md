# Narrow storage for primitive arrays

Status: implemented 2026-12-04, except where "As built" below says otherwise. Tests: `unison-src/transcripts/idempotent/numeric-array-storage.md`.

## Summary

A `PrimitiveArray Nat`, `Int` or `Float` can store its elements in fewer than 64 bits. The storage width is a runtime tag on the array, not part of its type. Reads widen to the ordinary 64-bit element type, and writes narrow. No new scalar types or arithmetic are added.

## Goals

- Arrays of small values use proportionally less memory.
- Loops can run directly over bytes, images, audio samples and packed columns.
- No change to existing signatures: `PrimitiveArray a` keeps one type parameter.

## Non-goals

- Narrow scalar types (`Nat8`, `Float32` as values) and narrow arithmetic.
- Byte-order control. Wire formats stay with `ImmutableByteArray` and its `read16be`-style accessors.

## Storage kinds

| Element type | Storage widths |
|---|---|
| `Nat` | 8, 16, 32, 64 bits, zero-extended on read |
| `Int` | 8, 16, 32, 64 bits, sign-extended on read |
| `Float` | 16, 32, 64 bits, widened on read |
| `Boolean` | 1 bit (the existing `Bits` kind) |

The 16-bit float is IEEE 754 binary16 ("half precision": 1 sign bit, 5 exponent bits, 10 fraction bits; largest finite value 65,504). It is the format that image files, GPU textures, NumPy, Arrow and Parquet call float16. bfloat16, the other 16-bit float in use (machine-learning weights only), is not included; it could be added later as one more storage.

Narrow elements are stored in the machine's native byte order. The header's kind field is two bits today with all four values in use, so it is widened.

## Creating arrays

Storage is chosen when an array is allocated and never changes. There is one constructor per width, beside the existing 64-bit ones:

```
MutablePrimitiveArray.Nats.Scope.new      -- 64-bit, as today
MutablePrimitiveArray.Nats.Scope.new8
MutablePrimitiveArray.Nats.Scope.new16
MutablePrimitiveArray.Nats.Scope.new32
MutablePrimitiveArray.Ints.Scope.new8     -- likewise new16, new32
MutablePrimitiveArray.Floats.Scope.new32
MutablePrimitiveArray.Floats.Scope.new16
```

Each comes in an `IO` version too (`MutablePrimitiveArray.Nats.IO.new8` and so on), as the region is fixed by the constructor.

The 64-bit kinds remain the default, so existing code behaves as before. Each array-producing operation has a fixed rule for the storage of its result:

- `freeze`, `thaw`, slices and copies keep the source's storage.
- `fromList` and loop results are 64-bit unless a storage is given.
- `copyTo` between different storages converts each element as a write would.

The same expression must give the same storage on the interpreter, the JIT and the loop compiler.

## Reads and writes

`read` and `write` stay polymorphic and dispatch on the array's tag.

A write never fails because of the value written.

- **`Nat` and `Int` writes truncate.** The low bits of the value are stored, at the array's width. The builtin makes no check; code that wants an error when a value does not fit tests for it before writing, using the storage query below.
- **`Float` writes to 32- or 16-bit storage round to the nearest value of that width**, ties to even. A magnitude too large for the width becomes an infinity, one too small becomes a subnormal or zero, and a NaN stays a NaN. The 64-bit value is rounded once, straight to the stored width: rounding to 32 bits and then to 16 gives a different answer for some values.

Since the width is not in the type, a function given a mutable array cannot assume that a value it writes reads back unchanged.

## Equality and serialization

Storage is observable. Two arrays with the same elements and different storage are not equal. Equality, ordering, hashing and serialization include the tag and compare raw bytes. The serialized form is little-endian whatever the machine, so that an array hashes and loads the same everywhere; on x86-64 and arm64 that is the bytes as stored. The runtime never changes an array's storage on its own. A function to query an array's storage and one to convert between storages are provided: `MutablePrimitiveArray.elementBits` and `PrimitiveArray.elementBits` give the width in bits (1 for Booleans), and `PrimitiveArray.withElementBits bits a` gives the same elements stored in `bits`, each as a write would store it (it raises for a width the elements can't have).

## Conversion from bytes

The functions are `PrimitiveArray.Nats.fromByteArray bits bytes` (and `Ints`, `Floats`), and `PrimitiveArray.toByteArray` for the other direction.

An `ImmutableByteArray` converts to 8-bit `Nat` storage without copying. A cast to 16- or 32-bit storage fails with an error when the length in bytes is not a multiple of the element width. Such a cast reads the bytes as little-endian on every machine, so a program gives the same answer everywhere. On a little-endian machine (x86-64, arm64) that is the bytes as they are and nothing is copied; a big-endian machine copies and swaps them. Code that parses a big-endian format uses the `ImmutableByteArray` accessors.

## Performance

- **JIT, single-element path.** Types are erased before the JIT, so it dispatches on the header. The header is immutable, so its load is marked invariant and the existing `licm` and `simple-loop-unswitch` passes hoist the dispatch out of a loop over one array. This also removes the `Bits` branch that every read and write pays today. Unverified until tried.
- **Loop compiler.** The storage is known when a loop's code is chosen, so a read is a widening load and a write a narrowing store, with no per-element branch.
- **Narrow lanes, later.** A loop that reads narrow integers, uses only `+`, `-`, `*`, `and`, `or`, `xor` and left shift, and writes to narrow storage can compute in narrow lanes. This is a separate optimisation; without it, loops are correct and run in 64-bit lanes.

## As built

What differs from the text above, and what was measured.

- **Conversion from bytes** shares a pinned `ImmutableByteArray` (the array is a view of it, docs/design/numerics/borrowed-arrays.md) and copies any other: an array's header word is the first word of its own bytes, and an unpinned byte array can move.
- **Ordering** compares the elements first, as it did, and then the widths (the narrower array first), not the raw bytes. Equality and hashing are as written.
- **Serialization** writes the array's bytes as they are in memory, as it did before for 64-bit arrays. That is little-endian on x86-64 and arm64; nothing swaps them on a big-endian machine.
- **The casts** `toRepresentation` and `fromRepresentation` give the same bits as another kind at the same width, sharing the bytes (since 2026-12-05; before, they worked on the values and gave 64-bit storage). `Bytes.fromNats64be` and `le` work on the values.
- **`fromList`** has no variants for a storage: `withElementBits` converts its result.
- **JIT, single-element path.** A read or a write tests for 64-bit storage first, then branches on the header for the rest; a 16-bit Float is converted by a call. The header's load is not marked invariant and nothing hoists the test out of a loop: a loop of single reads costs 0.65 ns an element on 64-bit storage and about 1.0 ns on narrow storage. The `Bits` branch is still there.
- **Loop compiler.** Built: compiled reductions and folds load narrow elements directly, and a loop that only stores (`Loop.Sink.into`) into or from narrow storage is compiled as one loop.
- **Narrow lanes.** Built for those store loops, by leaving the narrowing to LLVM: the loop is emitted an element at a time with the function's constants in the code, and LLVM vectorizes it in lanes of the element width when the operations allow. Measured on arm64, 4 million elements, `x * 3 + 1`: 180 ps an element for 64-bit storage, 84 for 32-bit, 18 for 8-bit. For Floats, 176 (64-bit) and 132 (32-bit).
- **16-bit Floats in loops** are loaded and stored by compiled code where the machine has instructions to convert them (arm64, since 2026-12-05: a sum costs 65 ps an element where it cost 141, a map 143 where it cost 324). Elsewhere they are converted by the interpreter (the compiler's `_Float16` where it has one, else the runtime's own conversion), as before. Speed is what 16 bits are for, so a machine may use what conversion it has: one whose instructions convert only by way of 32 bits would round a store twice, and its results would differ from another machine's in the last bit of some values. No machine does that today (x86-64 still uses the interpreter).
- **Arithmetic of narrow Floats** (2026-12-05). A Float is 64 bits whatever it was read from, so `x * 3.0 + 1.0` over 32-bit Floats is computed in 64 bits and rounded once, at the store. That is not what a program of 32-bit floats computes (it rounds after each operation), and compiled code can't work in 32-bit elements without changing the answer, except for a single operation, which it already does (85 ps an element where 64 bits take 176). `Float.round32 : Float -> Float` gives the Float nearest its argument that 32 bits hold, and `Float.round16` the same for 16 bits. A function that rounds after each operation, `round32 (round32 (x * 3.0) + 1.0)`, is 32-bit arithmetic exactly, on every path, and a loop of it into a 32-bit array works in 32-bit elements: 87 ps an element where the function without them takes 132, and a longer one 88 against 181. With `round16` on arm64 the same in 16-bit elements takes 43.
- **Not narrowed:** `Loop.Sink.collect` and `scatterWith` into narrow storage go through a 64-bit buffer, and the bulk operations (sorts, gathers, `compress`, `matrixMultiply`) use their element-at-a-time definitions when an array is narrow.

## Stages


1. Widen the header kind field; add the storage kinds, the constructors, read, write, query and convert on the interpreter. (Done.)
2. JIT: narrow reads and writes, and the invariant header load. (The reads and writes are done; the invariant load is not.)
3. Loop compiler: widening reads and narrowing writes. (Done.)
4. Conversion from `ImmutableByteArray`. (Done, as a copy.)
5. Narrow-lane compute. (Done for loops that only store.)
