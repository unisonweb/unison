# Arrays over borrowed bytes

Status: proposal. Nothing here is built.

## The problem

A primitive array (`PrimitiveArray a`, or `MutablePrimitiveArray g a`) owns its bytes. Today it is one GHC heap byte array: a header word (length, element width, kind) followed by the elements. Because the header is inside the bytes, an array can't share bytes that something else holds, so every way of getting numbers from outside copies them:

- `PrimitiveArray.Floats.fromByteArray` (and `Nats`, `Ints`) copies the `ImmutableByteArray` after a new header.
- Data read from a file or socket into a `PinnedByteArray` has to be copied into an array before a loop or kernel can use it.
- A file can't be used as an array without reading all of it.

This proposal lets an array be a **view**: an array whose elements are bytes that another value owns. Writes through a mutable view change the owner's bytes, and writes to the owner show through the view. The array keeps its owner alive, so a view never outlives its bytes.

## The new builtins

Eleven in all: six views, one conversion from pinned buffers, and four for memory-mapped files.

### Views

A view reinterprets bytes as elements of a kind and width. It never converts values: an 8-bit array of bytes viewed as 32-bit Floats gives the Floats whose IEEE bits those bytes are. (`PrimitiveArray.withElementBits`, by contrast, converts each value and copies.)

```unison
PrimitiveArray.Nats.view   : Nat -> PrimitiveArray a -> Nat -> Nat -> {Exception} PrimitiveArray Nat
PrimitiveArray.Ints.view   : Nat -> PrimitiveArray a -> Nat -> Nat -> {Exception} PrimitiveArray Int
PrimitiveArray.Floats.view : Nat -> PrimitiveArray a -> Nat -> Nat -> {Exception} PrimitiveArray Float

MutablePrimitiveArray.Nats.view   : Nat -> MutablePrimitiveArray g a -> Nat -> Nat -> {Exception} MutablePrimitiveArray g Nat
MutablePrimitiveArray.Ints.view   : Nat -> MutablePrimitiveArray g a -> Nat -> Nat -> {Exception} MutablePrimitiveArray g Int
MutablePrimitiveArray.Floats.view : Nat -> MutablePrimitiveArray g a -> Nat -> Nat -> {Exception} MutablePrimitiveArray g Float
```

`view bits source offset count` is `count` elements of `bits` bits each, starting `offset` bytes into `source`'s elements. The widths are the ones the array constructors allow: 8, 16, 32 or 64 for Nats and Ints, and 16, 32 or 64 for Floats. Elements are little-endian, as in `fromByteArray`, which is the machine's own order on x86-64 and arm64. It raises when the range runs past the end of `source`, when the width isn't allowed, or when `offset` isn't a multiple of the element's size (see the open questions). A view of a view is a view of the first owner. A view of a Booleans array (`Bits`) is allowed; its bytes are the packed bits.

Views take any array as their source, so these also cover what used to need a copy: `Floats.view 64 a 0 n` of a Nats array `a` gives the Floats with those bit patterns.

### Pinned buffers as arrays

```unison
MutablePrimitiveArray.fromPinnedByteArray : PinnedByteArray g -> MutablePrimitiveArray g Nat
```

The whole buffer as 8-bit Nats, sharing its bytes. With `view`, this connects the existing buffer I/O (`IO.fillBuf`, `IO.getBufSome`, `IO.putBuf`, `IO.socketReceiveBuf`, `IO.socketSendBuf`) to arrays without copying:

```unison
buf = IO.pinnedByteArray 65536
floats = MutablePrimitiveArray.Floats.view 32 (fromPinnedByteArray buf) 0 16384
n = fillBuf.impl h buf 65536   -- floats now holds what was read
```

Refilling the buffer refills the view. The view has the buffer's region `g`, so a view of a `Scope.pinnedByteArray` can't escape its scope.

### Memory-mapped files

```unison
IO.mmap.read   : FilePath -> {IO, Exception} PinnedByteArray {IO}
IO.mmap.write  : FilePath -> {IO, Exception} PinnedByteArray {IO}
IO.mmap.create : FilePath -> Nat -> {IO, Exception} PinnedByteArray {IO}
PinnedByteArray.flush : PinnedByteArray g -> {IO, Exception} ()
```

Each gives the whole file as a pinned buffer. Everything that takes a `PinnedByteArray` then works on the file: `fromPinnedByteArray` and `view` give its bytes as numbers, the buffer I/O builtins read into it and write from it, and `PinnedByteArray.contents` hands its address to C. (As builtins they would follow the convention of the other IO builtins, taking `Text` and returning `Either Failure`, with the signatures above as the base wrappers.)

- `IO.mmap.read path` maps the file privately: the operating system reads pages as they're touched, so a large file costs nothing until it's used, and writes to the buffer stay in this process (copy-on-write) and never reach the file.
- `IO.mmap.write path` maps the file so that writes go to the file.
- `IO.mmap.create path n` sets the file's size to `n` bytes (creating it if needed), then maps it as `write` does.
- `flush b` waits until writes to `b` have reached the file (`msync`). It does nothing for a buffer that isn't a mapped file.

There is no `unmap`: the mapping is released when the collector finds that nothing refers to it (the buffer or a view of it). An explicit unmap would let a later read crash the process instead of raising.

A whole file of 32-bit Floats after a 16-byte header:

```unison
bytes = fromPinnedByteArray (IO.mmap.read path)
floats = MutablePrimitiveArray.Floats.view 32 bytes 16 ((MutablePrimitiveArray.size bytes - 16) / 4)
```

**`PinnedByteArray.cast` and mapped buffers.** `cast : PinnedByteArray g -> MutableByteArray g` gives the same object as a `MutableByteArray`. A mapped region isn't a GHC heap byte array, so `cast` of a mapped buffer fails (as an internal error would: its type has no `Exception`). Code reads a mapped file's bytes through `fromPinnedByteArray` and `view` instead of through `MutableByteArray.read8` and the like.

## What changes in the runtime

An array becomes three things: where its first element is, its header word, and its owner. The owner is either a heap byte array (ordinary arrays, `ImmutableByteArray`s, heap pinned buffers) with a byte offset, or a mapped buffer.

A `PinnedByteArray` becomes either a heap byte array, as now, or a mapped region: an address, a size, and a finalizer that unmaps it. The buffer I/O builtins (`IO.fillBuf`, `IO.putBuf`, `IO.getBufSome`, `IO.socketSendBuf`, `IO.socketReceiveBuf`) and `PinnedByteArray.contents` already work from an address and a size, so they take either. The JIT's inline `cast` and `contents` each gain a branch.

- **Kernels and compiled loops** take the address of the first element and the header word as separate arguments, instead of a pointer whose first word is the header. Every kernel's arguments change; their arithmetic doesn't.
- **Aliasing checks and the loop shape cache** compare arrays by identity today. Two views of one buffer are different values whose bytes may overlap, so these compare byte ranges of the owner instead.
- **Equality, ordering, hashing and serialization** use the elements, as now, so a view and a copy of it are equal.
- **`freeze`, `thaw` and `toByteArray`** copy, as now. `unsafeFreeze` and `unsafeThaw` of a view share its bytes.
- **`fromByteArray`** keeps its signature and stops copying: it becomes a view of the `ImmutableByteArray`.

## Open questions

1. **Misaligned offsets.** Should `view` accept an offset that isn't a multiple of the element's size (64-bit Floats starting at byte 3, as in packed file formats)? The proposal raises. Allowing it means every load in kernels and compiled code must assume misaligned addresses: cheap on arm64 and x86-64, but it touches every load, and C code reading through typed pointers would need `memcpy`-style loads.

2. **Files that change underneath.** If another process changes a file while it's mapped, the buffer and every view of it change with it, even a view that was frozen into an immutable `PrimitiveArray`; if the file shrinks, reading past the new end crashes the process (`SIGBUS`). NumPy's `memmap` has the same problem. Proposal: document it, don't guard against it.

3. **An address for the FFI.** Should there be `MutablePrimitiveArray.contents : MutablePrimitiveArray g a -> {Exception} Ptr Nat8`, to hand an array's elements to C? It's only safe for an array whose owner doesn't move (a view of a pinned buffer, or an array allocated pinned) and would raise otherwise. Without it, FFI code uses a pinned buffer, its `contents`, and a view of it, which already works under this proposal.

4. **Memory the FFI owns.** A C library may return a buffer (a `ForeignPtr`) that we'd like to use as an array. Since a `PinnedByteArray` can already be memory outside the heap, `PinnedByteArray.fromForeignPtr : ForeignPtr a -> Nat -> {IO} PinnedByteArray {IO}` (the size in bytes) would cost little. Is it worth adding now?

5. **Windows.** Mapping uses `mmap` and `msync` on POSIX systems and `CreateFileMapping` and `FlushViewOfFile` on Windows. Do we want to support both from the start, perhaps through the `mmap` Haskell package?

6. **Big-endian files.** Views are little-endian only; data stored big-endian must be converted (a loop does it at memory speed). A byte-order flag on views would avoid that, at the cost of a byte swap in every load. Proposal: no flag.
