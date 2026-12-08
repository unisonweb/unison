# Arrays over borrowed bytes

Status: built (2026-12-05), as below, with what differs listed under "As built" at the end. Tests: `unison-src/transcripts/idempotent/numeric-borrowed-arrays.md`.

## The problem

A primitive array (`PrimitiveArray a`, or `MutablePrimitiveArray g a`) owns its bytes. Today it is one GHC heap byte array: a header word (length, element width, kind) followed by the elements. Because the header is inside the bytes, an array can't share bytes that something else holds, so every way of getting numbers from outside copies them:

- `PrimitiveArray.Floats.fromByteArray` (and `Nats`, `Ints`) copies the `ImmutableByteArray` after a new header.
- Data read from a file or socket into a `PinnedByteArray` has to be copied into an array before a loop or kernel can use it.
- A file can't be used as an array without reading all of it.

This proposal lets an array be a **view**: an array whose elements are bytes that another value owns. Writes through a mutable view change the owner's bytes, and writes to the owner show through the view. The array keeps its owner alive, so a view never outlives its bytes.

## The new builtins

Thirteen new builtins, and a change to four existing ones. Borrowed bytes are always read first as Nats of a chosen width; conversions then give the same bytes as Ints or Floats, without copying.

### Nats from a pinned buffer

```unison
MutablePrimitiveArray.Nats.fromPinnedByteArray8  : PinnedByteArray g -> Nat -> Nat -> {Exception} MutablePrimitiveArray g Nat
MutablePrimitiveArray.Nats.fromPinnedByteArray16 : PinnedByteArray g -> Nat -> Nat -> {Exception} MutablePrimitiveArray g Nat
MutablePrimitiveArray.Nats.fromPinnedByteArray32 : PinnedByteArray g -> Nat -> Nat -> {Exception} MutablePrimitiveArray g Nat
MutablePrimitiveArray.Nats.fromPinnedByteArray   : PinnedByteArray g -> Nat -> Nat -> {Exception} MutablePrimitiveArray g Nat
```

`fromPinnedByteArray32 buffer offset count` is `count` 32-bit Nats starting `offset` bytes into `buffer`, sharing its bytes; the others are the same at 8, 16 and 64 bits. The names follow the array constructors (`MutablePrimitiveArray.Nats.IO.new8`, `new16`, `new32`, and `new` for 64 bits, and their `Scope` versions). Elements are little-endian, as in `fromByteArray`, which is the machine's own order on x86-64 and arm64. It raises when the range runs past the end of the buffer or when `offset` isn't a multiple of the element's size: data at a misaligned offset (64-bit Floats starting at byte 3, as in some packed formats) is copied to an aligned buffer first.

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

### Memory shared with C

```unison
MutablePrimitiveArray.contents : MutablePrimitiveArray g a -> {Exception} Ptr Nat8
PinnedByteArray.fromForeignPtr : ForeignPtr a -> Nat -> {IO} PinnedByteArray {IO}
```

- `contents a` is the address of `a`'s first element, to hand to C. It raises unless the memory under `a` can't move: an array over a pinned buffer or a mapped file, or an array GHC won't move (one allocated pinned, or a large one). Like `PinnedByteArray.contents`, the address is good only while `a` is alive (`IO.keepAlive`).
- `fromForeignPtr p n` is the `n` bytes at `p` as a pinned buffer, sharing them; the buffer keeps `p` alive, so its finalizer runs only when nothing refers to either. With `fromPinnedByteArray` this makes a C library's buffer an array. There is no way to do this today without copying: a `PinnedByteArray` is a GHC heap object, and the FFI's own access to a `Ptr` is an element at a time (`FFI.Ptr.Float.getAt` and the like). The nearest is a copy, by calling C's `memcpy` through the FFI with the buffer as an argument (`FFI.pinnedByteArray`).

## What changes in the runtime

An array becomes three things: where its first element is, its header word, and its owner. The owner is either a heap byte array (ordinary arrays, `ImmutableByteArray`s, heap pinned buffers) with a byte offset, or a mapped buffer.

A `PinnedByteArray` becomes either a heap byte array, as now, or a mapped region: an address, a size, and a finalizer that unmaps it. The buffer I/O builtins (`IO.fillBuf`, `IO.putBuf`, `IO.getBufSome`, `IO.socketSendBuf`, `IO.socketReceiveBuf`) and `PinnedByteArray.contents` already work from an address and a size, so they take either. The JIT's inline `cast` and `contents` each gain a branch.

- **Kernels and compiled loops** take the address of the first element and the header word as separate arguments, instead of a pointer whose first word is the header. Every kernel's arguments change; their arithmetic doesn't.
- **Aliasing checks and the loop shape cache** compare arrays by identity today. Two views of one buffer are different values whose bytes may overlap, so these compare byte ranges of the owner instead.
- **Equality, ordering, hashing and serialization** use the elements, as now, so a view and a copy of it are equal.
- **`freeze`, `thaw` and `toByteArray`** copy, as now. `unsafeFreeze` and `unsafeThaw` of a view share its bytes.
- **`fromByteArray`** keeps its signature and stops copying: it becomes a view of the `ImmutableByteArray`. With the conversions, `PrimitiveArray.Nats.fromByteArray` alone would be enough; the `Ints` and `Floats` versions could go before release.

## Decisions

Made 2026-12-05.

1. **Misaligned offsets raise.** `fromPinnedByteArray16` and the others raise for an offset that isn't a multiple of the element's size, so every load in kernels and compiled code can assume aligned addresses.

2. **Files that change underneath are documented, not guarded against.** If another process changes a file while it's mapped, the buffer and every array over it change with it, even one frozen into an immutable `PrimitiveArray`; if the file shrinks, reading past the new end crashes the process (`SIGBUS`). NumPy's `memmap` has the same problem.

3. **`MutablePrimitiveArray.contents` is added** (above).

4. **`PinnedByteArray.fromForeignPtr` is added** (above).

5. **Windows is supported from the start:** `mmap`, `msync` and `munmap` on POSIX systems; `CreateFileMapping`, `MapViewOfFile`, `FlushViewOfFile` and `UnmapViewOfFile` on Windows. Whether through the `mmap` Haskell package or a small C file of our own is for the implementation (the package is old; it is worth checking that it builds with our GHC and supports private mappings on both).

6. **Big-endian data: no byte-swap builtins and no big-endian variants.** Arrays over buffers are little-endian, which is the host's order on every machine Unison runs on (x86-64, arm64). A loop over the Nats array swaps the bytes with shifts and masks, in place, and `fromRepresentation` then gives Ints or Floats. Measured (arm64, JIT on, 4 million elements, picoseconds an element): at 16 and 32 bits the swap costs what a copy does (39 and 84). At 64 bits it costs 620 to 1,440 against 170 for a copy, because a loop from a 64-bit array into a 64-bit array isn't compiled as one stage; with that limit lifted it is 170. Lifting it, while keeping loops that multiply 64-bit integers on the kernel path (arm64 has no vector multiply of 64-bit integers), is in [loops-plan.md](loops-plan.md) ("Loops that store 64-bit arrays as one stage").

## As built

What differs from the text above, and what was measured (2026-12-05).

- **A view in memory.** An array that isn't a view is laid out as it was: its header word, then its elements. A view's byte array is two words: its header with bit 63 set (no length reaches it), then the address of its first element. Every reader finds the elements through one accessor: `arr_data` in C (`cbits/numeric/array.h`, used by the kernels and the plan interpreter), the compiled loops' entry (`Loop/IR/Kernel.hs`), the JIT's inline reads and writes (`Codegen.primArray`, where a view's address is on a branch of its own, so an array that isn't one pays no extra load), and `dataPtr` in `Unison.Runtime.PrimitiveArray`. The plan interpreter used to make an array of a column by stepping back one word from its elements; it now writes a view's two words on the stack instead.
- **Keeping the owner alive.** A view holds its owner (the pinned buffer's heap array, the mapping's or C's `ForeignPtr`, or the array it converts) by a GHC weak pointer whose key is the view's byte array: the owner lives as long as the view does. Nothing changed in the Haskell type of arrays or in how the JIT finds them.
- **Every array is allocated pinned**, so any array's elements stay at one address: the conversions can always share, and `contents` always has an address. An array that comes from serialized code is copied into pinned memory when it's loaded (`fromStored`).
- **`MutablePrimitiveArray.contents` has no `Exception`** in its type (`MutablePrimitiveArray g a -> Ptr Nat8`): since every array is pinned, it never fails.
- **A `PinnedByteArray` outside the heap** is a new runtime value (`Unison.Runtime.Borrowed`): an address, a size, and the `ForeignPtr` that keeps the bytes valid. `PinnedByteArray.cast` of one is a crash, as an internal error would be (the JIT's inline `cast` already sent anything but a heap byte array to the interpreter); `contents`, the buffer I/O builtins, `size`, `flush` and FFI arguments take either kind.
- **Mapping** is `cbits/mmap.c`, of our own (not the `mmap` package): `mmap`, `msync` and `munmap` on POSIX systems, `CreateFileMapping`, `MapViewOfFile`, `FlushViewOfFile` with `FlushFileBuffers`, and `UnmapViewOfFile` on Windows. Only the POSIX side has been run (macOS, arm64). An empty file is a buffer of no bytes at no address.
- **Speed** (arm64, JIT on, 4 million elements, picoseconds an element; `nsb.md` and a benchmark of views). The width benchmarks are as they were before views, apart from `PrimitiveArray.read` in a loop (661 before, 680 after). Over a view, against an array of its own: a sum of 32-bit Nats 54 against 55, of 32-bit Floats 54 against 54 (and 52 over a mapped file), `x * 3 + 1` into an array 140 against 142, a sort of 64-bit Nats 4,091 against 4,095; a sum of 64-bit Nats 86 against 76, not looked into.
- **Not done:** big-endian data is converted by a loop (decision 6), which wants the 64-bit stage in loops-plan.md. The array constructors used to be free in the region (`Nat ->{g} MutablePrimitiveArray g Nat`), which couldn't be given a particular region even with a signature; they now come in `IO` and `Scope` versions (`MutablePrimitiveArray.Nats.IO.new`, `MutablePrimitiveArray.Nats.Scope.new`), and the transcript uses the `IO` ones directly.
