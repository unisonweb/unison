# Arrays over borrowed bytes

Status: proposal. Nothing here is built.

## The problem

A primitive array (`PrimitiveArray a`, or `MutablePrimitiveArray g a`) owns its bytes. Today it is one GHC heap byte array: a header word (length, element width, kind) followed by the elements. Because the header is inside the bytes, an array can't share bytes that something else holds, so every way of getting numbers from outside copies them:

- `PrimitiveArray.Floats.fromByteArray` (and `Nats`, `Ints`) copies the `ImmutableByteArray` after a new header.
- Data read from a file or socket into a `PinnedByteArray` has to be copied into an array before a loop or kernel can use it.
- A file can't be used as an array without reading all of it.

This proposal lets an array be a **view**: an array whose elements are bytes that another value owns. Writes through a mutable view change the owner's bytes, and writes to the owner show through the view. The array keeps its owner alive, so a view never outlives its bytes.

## The new builtins

Eleven new builtins, and a change to four existing ones. Borrowed bytes are always read first as Nats of a chosen width; conversions then give the same bytes as Ints or Floats, without copying.

### Nats from a pinned buffer

```unison
MutablePrimitiveArray.Nats.fromPinnedByteArray8  : PinnedByteArray g -> Nat -> Nat -> {Exception} MutablePrimitiveArray g Nat
MutablePrimitiveArray.Nats.fromPinnedByteArray16 : PinnedByteArray g -> Nat -> Nat -> {Exception} MutablePrimitiveArray g Nat
MutablePrimitiveArray.Nats.fromPinnedByteArray32 : PinnedByteArray g -> Nat -> Nat -> {Exception} MutablePrimitiveArray g Nat
MutablePrimitiveArray.Nats.fromPinnedByteArray   : PinnedByteArray g -> Nat -> Nat -> {Exception} MutablePrimitiveArray g Nat
```

`fromPinnedByteArray32 buffer offset count` is `count` 32-bit Nats starting `offset` bytes into `buffer`, sharing its bytes; the others are the same at 8, 16 and 64 bits. The names follow the array constructors (`MutablePrimitiveArray.Nats.new8`, `new16`, `new32`, and `new` for 64 bits). Elements are little-endian, as in `fromByteArray`, which is the machine's own order on x86-64 and arm64. It raises when the range runs past the end of the buffer or when `offset` isn't a multiple of the element's size (see the open questions).

The array has the buffer's region `g`, so an array over a `Scope.pinnedByteArray` can't escape its scope. This connects the existing buffer I/O (`IO.fillBuf`, `IO.getBufSome`, `IO.putBuf`, `IO.socketReceiveBuf`, `IO.socketSendBuf`) to arrays without copying: refilling the buffer refills the array.

### Conversions that share bytes

```unison
-- new
MutablePrimitiveArray.Ints.fromRepresentation   : MutablePrimitiveArray g Nat -> MutablePrimitiveArray g Int
MutablePrimitiveArray.Floats.fromRepresentation : MutablePrimitiveArray g Nat -> {Exception} MutablePrimitiveArray g Float

-- existing, changed to share bytes and keep the width
PrimitiveArray.Ints.fromRepresentation   : PrimitiveArray Nat -> PrimitiveArray Int
PrimitiveArray.Floats.fromRepresentation : PrimitiveArray Nat -> {Exception} PrimitiveArray Float
PrimitiveArray.Ints.toRepresentation     : PrimitiveArray Int -> PrimitiveArray Nat
PrimitiveArray.Floats.toRepresentation   : PrimitiveArray Float -> PrimitiveArray Nat
```

Each gives the same bytes as another kind, at the same width, sharing them: no value is converted. A 32-bit Nat becomes the 32-bit Float with those IEEE bits; a 16-bit Nat becomes the 16-bit Int with that two's complement. `Floats.fromRepresentation` raises for 8-bit Nats, since there are no 8-bit Floats. (`PrimitiveArray.withElementBits`, by contrast, converts each value to another width and copies.)

The existing four copy today, and for a narrow array they give a 64-bit result. Under this proposal they keep the width and share the bytes, and `Floats.fromRepresentation` gains `Exception` for the 8-bit case. Neither primitive arrays nor narrow storage have been released, so nothing depends on the current behaviour.

There are no mutable `toRepresentation`s: to write numbers into a buffer, convert the Nats array over it to Floats or Ints and write through that.

Reading a socket into 32-bit Floats:

```unison
buf = IO.pinnedByteArray 65536
floats = MutablePrimitiveArray.Nats.fromPinnedByteArray32 buf 0 16384 |> Floats.fromRepresentation
n = fillBuf.impl h buf 65536   -- floats now holds what was read
```

### Memory-mapped files

```unison
IO.mmap.read   : FilePath -> {IO, Exception} PinnedByteArray {IO}
IO.mmap.write  : FilePath -> {IO, Exception} PinnedByteArray {IO}
IO.mmap.create : FilePath -> Nat -> {IO, Exception} PinnedByteArray {IO}
PinnedByteArray.flush : PinnedByteArray g -> {IO, Exception} ()
PinnedByteArray.size  : PinnedByteArray g -> Nat
```

Each gives the whole file as a pinned buffer. Everything that takes a `PinnedByteArray` then works on the file: `fromPinnedByteArray` and the conversions give its bytes as numbers, the buffer I/O builtins read into it and write from it, and `PinnedByteArray.contents` hands its address to C. (As builtins they would follow the convention of the other IO builtins, taking `Text` and returning `Either Failure`, with the signatures above as the base wrappers.)

- `IO.mmap.read path` maps the file privately: the operating system reads pages as they're touched, so a large file costs nothing until it's used, and writes to the buffer stay in this process (copy-on-write) and never reach the file.
- `IO.mmap.write path` maps the file so that writes go to the file.
- `IO.mmap.create path n` sets the file's size to `n` bytes (creating it if needed), then maps it as `write` does.
- `PinnedByteArray.size b` is its size in bytes. (Today a buffer's size is found through `cast` and `MutableByteArray.size`, which can't work for a mapped buffer.)
- `flush b` waits until writes to `b` have reached the file (`msync`). It does nothing for a buffer that isn't a mapped file.

There is no `unmap`: the mapping is released when the collector finds that nothing refers to it (the buffer or an array over it). An explicit unmap would let a later read crash the process instead of raising.

A whole file of 32-bit Floats after a 16-byte header:

```unison
buf = IO.mmap.read path
n = (PinnedByteArray.size buf - 16) / 4
floats = MutablePrimitiveArray.Nats.fromPinnedByteArray32 buf 16 n |> Floats.fromRepresentation
```

**`PinnedByteArray.cast` and mapped buffers.** `cast : PinnedByteArray g -> MutableByteArray g` gives the same object as a `MutableByteArray`. A mapped region isn't a GHC heap byte array, so `cast` of a mapped buffer fails (as an internal error would: its type has no `Exception`). Code reads a mapped file's bytes through `fromPinnedByteArray` instead of through `MutableByteArray.read8` and the like.

## What changes in the runtime

An array becomes three things: where its first element is, its header word, and its owner. The owner is either a heap byte array (ordinary arrays, `ImmutableByteArray`s, heap pinned buffers) with a byte offset, or a mapped buffer.

A `PinnedByteArray` becomes either a heap byte array, as now, or a mapped region: an address, a size, and a finalizer that unmaps it. The buffer I/O builtins (`IO.fillBuf`, `IO.putBuf`, `IO.getBufSome`, `IO.socketSendBuf`, `IO.socketReceiveBuf`) and `PinnedByteArray.contents` already work from an address and a size, so they take either. The JIT's inline `cast` and `contents` each gain a branch.

- **Kernels and compiled loops** take the address of the first element and the header word as separate arguments, instead of a pointer whose first word is the header. Every kernel's arguments change; their arithmetic doesn't.
- **Aliasing checks and the loop shape cache** compare arrays by identity today. Two views of one buffer are different values whose bytes may overlap, so these compare byte ranges of the owner instead.
- **Equality, ordering, hashing and serialization** use the elements, as now, so a view and a copy of it are equal.
- **`freeze`, `thaw` and `toByteArray`** copy, as now. `unsafeFreeze` and `unsafeThaw` of a view share its bytes.
- **`fromByteArray`** keeps its signature and stops copying: it becomes a view of the `ImmutableByteArray`. With the conversions, `PrimitiveArray.Nats.fromByteArray` alone would be enough; the `Ints` and `Floats` versions could go before release.

## Open questions

1. **Misaligned offsets.** Should `fromPinnedByteArray16` (and the others) accept an offset that isn't a multiple of the element's size (64-bit Floats starting at byte 3, as in packed file formats)? The proposal raises. Allowing it means every load in kernels and compiled code must assume misaligned addresses: cheap on arm64 and x86-64, but it touches every load, and C code reading through typed pointers would need `memcpy`-style loads.

2. **Files that change underneath.** If another process changes a file while it's mapped, the buffer and every view of it change with it, even a view that was frozen into an immutable `PrimitiveArray`; if the file shrinks, reading past the new end crashes the process (`SIGBUS`). NumPy's `memmap` has the same problem. Proposal: document it, don't guard against it.

3. **An address for the FFI.** Should there be `MutablePrimitiveArray.contents : MutablePrimitiveArray g a -> {Exception} Ptr Nat8`, to hand an array's elements to C? It's only safe for an array whose owner doesn't move (a view of a pinned buffer, or an array allocated pinned) and would raise otherwise. Without it, FFI code uses a pinned buffer, its `contents`, and a view of it, which already works under this proposal.

4. **Memory the FFI owns.** A C library may return a buffer (a `ForeignPtr`) that we'd like to use as an array. Since a `PinnedByteArray` can already be memory outside the heap, `PinnedByteArray.fromForeignPtr : ForeignPtr a -> Nat -> {IO} PinnedByteArray {IO}` (the size in bytes) would cost little. Is it worth adding now?

5. **Windows.** Mapping uses `mmap` and `msync` on POSIX systems and `CreateFileMapping` and `FlushViewOfFile` on Windows. Do we want to support both from the start, perhaps through the `mmap` Haskell package?

6. **Big-endian data.** Arrays over buffers are little-endian, which is the host's order on every machine Unison runs on (x86-64, arm64). There is no builtin that swaps an array's bytes: the existing big-endian builtins are scalar (`ImmutableByteArray.read32be`, `MutableByteArray.write64be` and the like) or 64-bit only and copying (`PrimitiveArray.Nats.fromBytes64be`). A loop over the Nats array with shifts and masks does it, in place, and `fromRepresentation` then gives Ints or Floats. Measured (2026-12-05, arm64, JIT on, 4 million elements, picoseconds an element): at 16 and 32 bits the swap costs what a copy does (39 and 84); at 64 bits it costs 620 to 1440 against 170 for a copy, because a loop that stores into a 64-bit array from a 64-bit array isn't compiled as one stage (only loops over narrower arrays are). With that limit lifted, the 64-bit swap is 170 too; the one loop measured that got slower is `x * 3 + 1` on 64-bit Nats (184 to 296), since arm64 has no vector multiply of 64-bit integers. Proposal: no byte-swap builtins and no big-endian variants; lift the limit, keeping 64-bit integer multiplies out of the vectorized stage.
