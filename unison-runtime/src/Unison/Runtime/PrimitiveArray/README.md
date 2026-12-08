# Packed primitive arrays

`PrimitiveArray a` and `MutablePrimitiveArray g a` are arrays of `Float`, `Int`, `Nat` or
`Boolean` stored unboxed in one block of bytes. This document describes the Unison API
first, then the implementation.

Pipelines of `map`, `zipWith`, `filter`, `reduce`, `scan` and `scatterWith` over arrays are
written with `Loop` and `Loop.Sink`, which are documented in [../Loop/README.md](../Loop/README.md).
The arrays have no higher-order builtins of their own.

## Types

| Type | What it is |
| --- | --- |
| `PrimitiveArray a` | Immutable. A value: it compares, hashes, prints and serializes. |
| `MutablePrimitiveArray g a` | Mutable. `g` is the region it lives in: `{IO}` or `Scope s`. It can be read and written only where `g` is available. |

Only the builtins below create arrays, so `a` is always one of four types. Each element type
has a set of storage widths. The width is fixed when the array is allocated and is not part
of its type.

| Element type | Namespace | Storage widths (bits) | A read gives |
| --- | --- | --- | --- |
| `Float` | `Floats` | 64, 32, 16 | the stored IEEE value widened exactly |
| `Int` | `Ints` | 64, 32, 16, 8 | the stored bits, sign-extended |
| `Nat` | `Nats` | 64, 32, 16, 8 | the stored bits, zero-extended |
| `Boolean` | `Bits` | 1 | the bit |

A program always sees 64-bit `Float`, `Int` and `Nat` values. A write narrows the value to
the array's width and never fails because of the value:

- An `Int` or `Nat` write stores the low bits.
- A `Float` write to 32 or 16 bits rounds once to the nearest value of that width, ties to
  even. Too large becomes an infinity, too small a subnormal or zero, and a NaN stays a NaN.
  The 16-bit format is IEEE binary16 (largest finite value 65,504).

Because the width is not in the type, a function given a mutable array cannot assume that a
value it writes reads back unchanged. `MutablePrimitiveArray.elementBits` and
`PrimitiveArray.elementBits` give the width (1 for `Boolean`).

## Creating arrays

A constructor fixes the region, as `IO.arrayOf` and `Scope.arrayOf` do, so each exists in an
`IO` and a `Scope` version. New arrays are filled with zero (`false` for `Bits`).

| Builtin | Result |
| --- | --- |
| `MutablePrimitiveArray.Floats.IO.new : Nat ->{IO} MutablePrimitiveArray {IO} Float` | 64-bit storage |
| `MutablePrimitiveArray.Floats.Scope.new : Nat ->{Scope s} MutablePrimitiveArray (Scope s) Float` | 64-bit storage |
| `Ints.IO.new`, `Nats.IO.new`, `Bits.IO.new` and their `Scope` versions | the same for the other types |
| `Nats.IO.new8`, `new16`, `new32`; `Ints.IO.new8`, `new16`, `new32`; `Floats.IO.new16`, `new32`; and their `Scope` versions | narrow storage |
| `PrimitiveArray.Floats.fromList : [Float] -> PrimitiveArray Float` (and `Ints`, `Nats`, `Bits`) | immutable, 64-bit storage |
| `PrimitiveArray.withElementBits : Nat -> PrimitiveArray a ->{Exception} PrimitiveArray a` | the same elements at another width, each stored as a write would store it; raises for a width the type does not have |

```unison
squares : Nat ->{Exception} PrimitiveArray Nat
squares n = Scope.run do
  a = MutablePrimitiveArray.Nats.Scope.new n
  go i = if Nat.eq i n then () else
    MutablePrimitiveArray.write a i (i Nat.* i)
    go (i Nat.+ 1)
  go 0
  MutablePrimitiveArray.unsafeFreeze a
```

## Reading, writing and copying

| Builtin | Arguments | Notes |
| --- | --- | --- |
| `MutablePrimitiveArray.size`, `PrimitiveArray.size` | array | length in elements |
| `MutablePrimitiveArray.read`, `PrimitiveArray.read` | array, index | raises out of range |
| `MutablePrimitiveArray.write` | array, index, value | raises out of range |
| `MutablePrimitiveArray.copyTo` | dst, dstOff, src, srcOff, len | any overlap is allowed, as for `memmove`; between different widths each element is converted as a write would |
| `MutablePrimitiveArray.fill` | dst, dstOff, len, value | |
| `MutablePrimitiveArray.freeze` | array | copies |
| `MutablePrimitiveArray.IO.thaw`, `Scope.thaw` | immutable array | copies |
| `MutablePrimitiveArray.unsafeFreeze` | array | shares the bytes |
| `MutablePrimitiveArray.IO.unsafeThaw`, `Scope.unsafeThaw` | immutable array | shares the bytes |
| `PrimitiveArray.toList` | immutable array | |

`freeze` and `thaw` keep the storage width. Nothing checks the unsafe versions: a write to an
array after `unsafeFreeze`, or to the result of `unsafeThaw`, changes the immutable array.

## Rules shared by the bulk operations

The operations in the next two sections follow the same conventions.

- **Slices.** Every array argument is followed by an offset, and one length covers them all.
  The destination comes first. A `Bits` offset counts bits.
- **Checks come before writes.** Each slice must lie inside its array. A failed check raises
  a `Failure` (for example `MutablePrimitiveArray.gather: array index out of bounds`) and
  leaves the destination untouched.
- **Overlap.** A destination is either exactly one of the input ranges (the operation works
  in place) or disjoint from all of them, except where the table says otherwise. A partial
  overlap raises `the destination partly overlaps an input`. The check compares arrays by
  identity: it does not detect two views of the same bytes (see
  [Arrays over borrowed bytes](#arrays-over-borrowed-bytes)).
- **Indices are `Nat`s relative to a slice.**
- **The same bits on every machine,** with two exceptions: the sign and payload of a NaN, and
  the last bits of `matrixMultiply` when a BLAS library computes it.

## Compress, gather and index builders

| Builtin (under `MutablePrimitiveArray`) | Arguments | Meaning |
| --- | --- | --- |
| `compress` | dst, dOff, mask, mOff, src, sOff, len | Writes the elements of `src` whose mask bit is true, in order. Returns how many. |
| `gather` | dst, dOff, src, sOff, sLen, index, iOff, len | `dst[dOff + i] = src[sOff + index[iOff + i]]`. Raises, before writing, if any index is not less than `sLen`. |
| `gatherOr` | default, dst, dOff, src, sOff, sLen, index, iOff, len | As `gather`, but writes `default` for an index out of range and never raises on one. |
| `Bits.count` | mask, mOff, len | How many bits are true. |
| `Bits.indices` | dst, dOff, mask, mOff, len | Writes the positions of the true bits, relative to `mOff`, in order. Returns how many. |
| `Nats.range` | dst, dOff, start, step, len | `dst[dOff + i] = start + i * step`, wrapping. |
| `Floats.matrixMultiply` | c, cOff, a, aOff, b, bOff, m, k, n | `c = a · b`, with `a` m by k, `b` k by n, `c` m by n, each row-major from its offset. |

- `compress` and `Bits.indices` need room for `len` elements at the destination; `Bits.count`
  gives the exact number first.
- `compress` may work exactly in place; its mask must be disjoint from the destination.
- The destination of `gather` and `gatherOr` is disjoint from the source and may be exactly
  the index range.
- `matrixMultiply` requires `c` to be disjoint from `a` and `b`; `a` and `b` may be the same.
  A dimension of 0 is allowed. A size that overflows a word is out of bounds.

`matrixMultiply` uses the machine's BLAS library when it finds one (`cblas_dgemm` from
Accelerate on macOS; OpenBLAS, MKL or BLIS elsewhere). The runtime links none: it loads the
library on the first product. The environment variable `UNISON_BLAS` names a library to load
(a path), or is `off`. Without a library, each output is `Float.mulAdd a[i, t] b[t, j] acc`
from `0.0` with `t` ascending, which is the same on every machine. With a library the order
of each sum is the library's, so a program that needs the same bits everywhere writes the
fold with `Loop` instead.

## Sorting and searching

Each of these exists under `MutablePrimitiveArray.Floats`, `.Ints`, `.Nats` and `.Bits`.

| Builtin | Arguments | Meaning |
| --- | --- | --- |
| `sort`, `sort.descending` | dst, dOff, src, sOff, len | Stable sort. May be exactly in place. |
| `sort.indices`, `sort.descending.indices` | dst, dOff, src, sOff, len | `dst[dOff + r]` is the index, relative to `sOff`, of the element of rank `r`. `dst` holds `Nat`s. |
| `min.index`, `max.index` | src, sOff, len | The first index of the ascending sort, or of the descending sort. Raises when `len` is 0. |
| `smallest.indices`, `largest.indices` | k, dst, dOff, src, sOff, len | The first `k` entries of `sort.indices`, or of `sort.descending.indices`, ties included. Raises if `k > len`. |
| `search.indices` | dst, dOff, sorted, sOff, sLen, queries, qOff, len | For each query, its insertion position in `sorted` (defined below). |

- **Stable.** Equal elements keep their index order, ascending and descending alike, so
  descending is not the reverse of ascending.
- **The float order** is the same on every machine: `-0.0` sorts before `+0.0`; every NaN is
  equal to every other NaN and greater than `+inf`. NaNs therefore come last ascending and
  first descending, in their original order, and `max.index` of an array with a NaN is the
  first NaN's index.
- **`Bits`:** `false` sorts before `true`.
- **`search.indices`** is this binary search for each query `q`, in the sort's order: `lo`
  starts at 0 and `n` at `sLen`; while `n > 0`, with `h = n / 2`, if
  `sorted[sOff + lo + h] < q` then `lo = lo + h + 1` and `n = n - h - 1`, else `n = h`. The
  result is `lo`. On sorted input that is the first position whose element is not less than
  `q`. The destination is disjoint from `sorted`.
- **Composition.** Gathering `src` through `sort.indices` gives `sort`'s result. A sort by
  several keys is a sort by the last key, then a sort of the next key gathered through those
  indices.

```unison
-- xs in ascending order, and the index each element came from
sorted : PrimitiveArray Float ->{Exception} (PrimitiveArray Float, PrimitiveArray Nat)
sorted xs = Scope.run do
  use MutablePrimitiveArray gather unsafeFreeze
  n = PrimitiveArray.size xs
  src = MutablePrimitiveArray.Scope.unsafeThaw xs
  order = MutablePrimitiveArray.Nats.Scope.new n
  MutablePrimitiveArray.Floats.sort.indices order 0 src 0 n
  out = MutablePrimitiveArray.Floats.Scope.new n
  gather out 0 src 0 n order 0 n
  (unsafeFreeze out, unsafeFreeze order)
```

## Map, filter, reduce and the rest

These are loops. A loop reads immutable arrays, so an operation over mutable arrays reads its
inputs through `unsafeFreeze`. This is `map` as the transcript
[numeric-arrays.md](../../../../../unison-src/transcripts/idempotent/numeric-arrays.md)
defines it, beside `zipWith`, `filter`, `reduce`, `scan`, `convolve` and `scatterWith`
(`Loop.range` and `Loop.fromArray` are definitions, not builtins):

```unison
Loop.range : Nat -> Loop (Nest Scalar) Nat
Loop.range n = Loop.expand (Loop.scalar n)

Loop.fromArray : PrimitiveArray a -> Nat -> Nat -> Loop (Nest Scalar) a
Loop.fromArray a off n = Loop.read a (Loop.map (i -> off Nat.+ i) (Loop.range n))

map : (a -> b) -> MutablePrimitiveArray g b -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat
      ->{g, Exception} ()
map f dst dOff src sOff n =
  view = MutablePrimitiveArray.unsafeFreeze src
  _ = Loop.Sink.run (Loop.Sink.into dst dOff (Loop.map f (Loop.fromArray view sOff n)))
  ()
```

`Loop.reduce z f` and `Loop.scan z f` combine in a fixed order that is part of their
definition, so a vectorized run and an element-at-a-time run give the same bits. `z` should
be an identity for `f`. For the float sum use `-0.0`, which is the identity of `Float.+`. The
orders are defined in the [Loop README](../Loop/README.md#orders).

## Scalar builtins that go with arrays

| Builtin | Meaning |
| --- | --- |
| `Float.mulAdd : Float -> Float -> Float -> Float` | `a * b + c` with one rounding, the same bits on every machine. Nothing else fuses a multiply and an add: `a * b + c` written out is two roundings. |
| `Float.round32`, `Float.round16 : Float -> Float` | The `Float` nearest the argument that 32 or 16 bits hold: what a write to an array of that width stores and a read gives back. |

A `Float` is 64 bits whatever array it was read from, so `x * 3.0 + 1.0` over 32-bit floats
is computed in 64 bits and rounded once at the store. A function that rounds after each
operation, `Float.round32 (Float.round32 (x * 3.0) + 1.0)`, is exactly 32-bit arithmetic.

## Values: equality, order, hash, print, serialize

- **Equality** of two `PrimitiveArray`s compares the storage width, then the elements. Two
  arrays with the same elements and different widths are not equal.
- **Order** compares the elements first, then the widths (the narrower array first).
- **Hashing and serialization** use the array's stored bytes: the header (kind, width and
  length), then the elements as they are in memory. That is little-endian on x86-64 and
  arm64. A view is serialized as a copy of its elements.
- **Printing** gives a term that rebuilds the value: `PrimitiveArray.Nats.fromList [3, 1, 4]`,
  wrapped in `PrimitiveArray.withElementBits 32 (...)` for narrow storage.
- **`MutablePrimitiveArray`s** are equal only when they are the same array.

## Conversions

| Builtin | Shares or copies | Notes |
| --- | --- | --- |
| `PrimitiveArray.Floats.toRepresentation`, `PrimitiveArray.Ints.toRepresentation` | shares | The same bytes as `Nat`s of the same width. |
| `PrimitiveArray.Ints.fromRepresentation`, `MutablePrimitiveArray.Ints.fromRepresentation` | shares | A 16-bit `Nat` of all ones is the 16-bit `Int` -1. |
| `PrimitiveArray.Floats.fromRepresentation`, `MutablePrimitiveArray.Floats.fromRepresentation` | shares | Raises for 8-bit `Nat`s: there are no 8-bit `Float`s. |
| `PrimitiveArray.Nats.fromByteArray bits bytes` (and `Ints`, `Floats`) | shares a pinned `ImmutableByteArray`, copies any other | Elements are little-endian. Raises for a width the type does not have, or a length that is not a multiple of the element size. |
| `PrimitiveArray.toByteArray` | copies | The elements' bytes, little-endian. |
| `PrimitiveArray.Nats.fromBytes64be`, `fromBytes64le` | copies | 8 bytes of a `Bytes` to each `Nat`. Raises unless the length is a multiple of 8. |
| `Bytes.fromNats64be`, `Bytes.fromNats64le` | copies | Works on the values, whatever the storage width. |
| `PrimitiveArray.withElementBits` | copies, unless the width is already the one asked for | Converts each value; the `Representation` functions convert none. |

There are no mutable `toRepresentation`s. To write `Float`s into bytes, convert the `Nat`
array over them with `fromRepresentation` and write through the result.

## Arrays over borrowed bytes

An array can be a *view*: its elements are bytes that another value owns. A write through
the view changes the owner's bytes, and a write to the owner shows through the view. A view
keeps its owner alive, so it never outlives its bytes. `freeze`, `thaw` and `toByteArray` of
a view copy; `unsafeFreeze`, `unsafeThaw` and the `Representation` conversions share.

Borrowed bytes are first read as `Nat`s of a chosen width, then converted without copying.

| Builtin | Meaning |
| --- | --- |
| `MutablePrimitiveArray.Nats.fromPinnedByteArray8`, `16`, `32`, and `fromPinnedByteArray` (64 bits) `: PinnedByteArray g -> Nat -> Nat ->{Exception} MutablePrimitiveArray g Nat` | `count` `Nat`s starting `offset` bytes into the buffer, sharing its bytes, little-endian. Raises if the range runs past the buffer or the offset is not a multiple of the element size. |
| `IO.mmap.read : Text ->{IO, Exception} PinnedByteArray {IO}` | The whole file, mapped privately. Pages are read as they are touched. Writes to the buffer stay in the process and never reach the file. |
| `IO.mmap.write : Text ->{IO, Exception} PinnedByteArray {IO}` | The whole file, mapped so that writes go to the file. |
| `IO.mmap.create : Text -> Nat ->{IO, Exception} PinnedByteArray {IO}` | Sets the file's size (creating it if needed), then maps it as `write` does. |
| `PinnedByteArray.flush : PinnedByteArray g ->{IO, Exception} ()` | Returns once writes have reached the file. Does nothing for a buffer that is not a mapped file. |
| `PinnedByteArray.size : PinnedByteArray g -> Nat` | Size in bytes. |
| `PinnedByteArray.fromForeignPtr : ForeignPtr a -> Nat ->{IO} PinnedByteArray {IO}` | `n` bytes of memory from C as a buffer, sharing them. The buffer keeps the `ForeignPtr` alive, so its finalizer runs only when nothing refers to either. |
| `MutablePrimitiveArray.contents : MutablePrimitiveArray g a -> Ptr Nat8` | The address of the first element, to hand to C. It is valid only while the array is alive (`IO.keepAlive`). |

The array has the buffer's region `g`, so an array over a `Scope.pinnedByteArray` cannot
escape its scope. The buffer I/O builtins (`IO.fillBuf.impl.v1`, `IO.getBufSome.impl.v1`,
`IO.putBuf.impl.v1`, `IO.socketReceiveBuf.impl.v1`, `IO.socketSendBuf.impl.v1`) work on
`PinnedByteArray`s, so refilling a buffer refills every array over it.

```unison
-- a file of 32-bit floats after a 16-byte header
floatsOfFile : Text ->{IO, Exception} MutablePrimitiveArray {IO} Float
floatsOfFile path =
  buf = IO.mmap.read path
  n = Nat.drop (PinnedByteArray.size buf) 16 Nat./ 4
  MutablePrimitiveArray.Floats.fromRepresentation
    (MutablePrimitiveArray.Nats.fromPinnedByteArray32 buf 16 n)
```

What a user must know:

- **There is no unmap.** A mapping is released when the garbage collector finds that nothing
  refers to the buffer or to an array over it.
- **A file that changes underneath changes the arrays,** even one frozen into a
  `PrimitiveArray`. If another process shrinks the file, reading past the new end crashes the
  process (`SIGBUS`).
- **`PinnedByteArray.cast` of a mapped file or of memory from C crashes,** because those
  bytes are not a heap byte array. Read them through `fromPinnedByteArray`.
- **An empty file** maps to a buffer of no bytes.
- **Misaligned data** (64-bit floats starting at byte 3) must be copied to an aligned buffer
  first.
- **Big-endian data** has no builtins. Swap the bytes of the `Nat` array with a loop of shifts
  and masks, then convert with `fromRepresentation`.

## Implementation

### How an array is represented

[`Unison.Runtime.PrimitiveArray`](../PrimitiveArray.hs) defines the representation. An array
is one pinned GHC byte array, wrapped in the newtype `MPrimArr` (mutable) or `PrimArr`
(immutable). `unsafeFreeze` and `unsafeThaw` only change the wrapper.

- **Word 0 is the header:** `length << 4 | width << 2 | kind`. `kind` is 0 `Floats`, 1 `Ints`,
  2 `Nats`, 3 `Bits`. `width` is 0 for 64 bits, 1 for 32, 2 for 16, 3 for 8.
- **Elements follow the header,** in the machine's byte order. A `Float` is its IEEE bits.
- **`Bits` are packed into 64-bit words:** element `i` is bit `i mod 64` of word `i / 64`. The
  bits of the last word past the length are always zero, so whole words can be counted and
  compared.
- **A view** is a byte array of two words: the header with bit 63 set, then the address of the
  first element. It holds its owner through a weak pointer whose key is the view's byte array.
- **Every reader finds the elements through one accessor:** `dataPtr` in Haskell, `arr_data`
  in C ([array.h](../../../../cbits/numeric/array.h)). `getElem` and `putElem` read and write
  one element at any width; `readWord` and `writeWord` are for arrays known to hold 64-bit
  elements (`wide`).
- **Arrays are always pinned,** so an element's address never changes. That is what lets the
  conversions share bytes and `contents` return an address. An array loaded from serialized
  code is copied into pinned memory (`fromStored`).

A `PinnedByteArray` is one of two things at run time ([`Unison.Runtime.Borrowed`](../Borrowed.hs)):
a pinned heap byte array, or a `Borrowed` (an address, a size, and the `ForeignPtr` that
keeps the bytes valid). File mapping is [cbits/mmap.c](../../../../cbits/mmap.c), with a POSIX
side and a Windows side.

In the runtime's value type the arrays are the `Foreign` constructors `WrapPrimArray` and
`WrapMutablePrimArray` ([Stack.hs](../Stack.hs)), where equality and ordering are defined.
Printing is in [Render.hs](../Render.hs). Serialization goes through `stored` and `fromStored`
from [Machine.hs](../Machine.hs).

### Where each operation runs

[`Unison.Runtime.PrimitiveArray.Ops`](Ops.hs) holds the argument checks (`slice`,
`exactOrDisjoint`, `disjoint`, `indicesBelow`) and an element-at-a-time definition of every
bulk operation. When every array involved holds 64-bit `Float`s, `Int`s or `Nat`s, the
operation calls a C kernel instead: a stable radix sort with 11-bit digits, `compress`,
`gather`, the binary search and `min.index`/`max.index` in
[kernels.c](../../../../cbits/numeric/kernels.c), and the matrix product in
[matmul.c](../../../../cbits/numeric/matmul.c). `Bits` arrays and narrow storage use the
definitions. The definitions are also what the kernels are tested against (`sortOpReference`).

Kernel calls are `unsafe` foreign calls that run to completion: no garbage collection happens
during one.

Under the JIT, `size`, `read` and `write` are generated inline (`primArray` in
[JIT/Codegen.hs](../JIT/Codegen.hs)); everything else is the same foreign call the interpreter
makes.

### Adding a builtin

1. Give it a type in the typechecker's
   [Builtin.hs](../../../../../parser-typechecker/src/Unison/Builtin.hs), beside the other
   `PrimitiveArray` entries. This file is the authoritative list.
2. Append a constructor to `ForeignFunc` in [Foreign/Function/Type.hs](../Foreign/Function/Type.hs)
   and its name to `foreignFuncBuiltinName`. Always append: the `Enum` values are used in
   serialized code.
3. Declare it with `declareForeign Untracked <arity> <constructor>` in [Builtin.hs](../Builtin.hs).
4. Implement it as a case of `foreignCallHelper` in [Foreign/Function.hs](../Foreign/Function.hs).
   Use `mkForeignExn` for an operation that can raise, and `mkForeignVals` with `Ops.runCheck`
   for one that takes many slices. Put the checks and the definition in [Ops.hs](Ops.hs).
5. Add it to a transcript, and to [JIT/builtins.md](../JIT/builtins.md) if the JIT should do
   more than call the interpreter's function.

A builtin with no type in step 1 cannot be named by user code; `Loop.internal.drive` in
[Builtin/Numeric.hs](../Builtin/Numeric.hs) is such a helper. The `ForeignFunc` constructors
`MutablePrimitiveArray_internal_read`, `_internal_write` and `_internal_newLike` are declared
nowhere and are unused; they stay in the enum because its positions cannot change.

### The C kernels

The files are in [cbits/numeric/](../../../../cbits/numeric/).

- **One result everywhere.** [common.h](../../../../cbits/numeric/common.h) turns float
  contraction off and refuses to build with fast math. The 8-lane vector type `v8` maps onto
  whatever registers the target has, and each lane is one IEEE operation.
- **Each elementwise operation is written once,** as an expression in
  [ops.h](../../../../cbits/numeric/ops.h). The kernels and the scalar functions in
  [ops.c](../../../../cbits/numeric/ops.c) are both made from those lists.
- **Per-CPU copies on x86-64.** [kernels.c](../../../../cbits/numeric/kernels.c) includes
  [vector.inc](../../../../cbits/numeric/vector.inc) once for AVX-512, once for AVX2 with FMA
  and once for the baseline. Each exported kernel picks the CPU's copy; `UNISON_NUMERIC_ISA`
  caps the choice. On arm64 there is one copy (NEON).
- **LLVM IR versions for the JIT.** [jit.c](../../../../cbits/numeric/jit.c) is `vector.inc`
  as one translation unit. `cbits/gen-helpers.sh` compiles it to `jit.ll` and `ops.c` to
  `ops.ll`; both are checked in, and `gen-helpers.sh --check` compares their source hashes.
  Once LLVM is loaded, [JIT.hs](../JIT.hs) compiles `jit.ll` for the host CPU and installs the
  copies (`unison_numeric_jit_install`), and every exported kernel calls the installed copy
  first. `ops.ll` is linked into each fused loop so that LLVM can inline the operations.
- **Scalar semantics a kernel must reproduce.** `Float.truncate` saturates (NaN gives 0);
  `Float.round` is round half to even, then the saturating conversion; `Float.ceiling` and
  `Float.floor` are the saturating truncation adjusted by one, wrapping; `Float.min` and
  `Float.max` are GHC's (`if x <= y then x else y`), not `fmin`; an operation that can fail
  (a division by zero, a shift of 64 or more) checks its operands first.
- **After a change to `vector.inc`,** remove the object file of `kernels.c`: the build
  recompiles `kernels.c` only when its own text changes.

### Functions given to loops

The modules below serve `Loop`; [../Loop/README.md](../Loop/README.md) describes how a loop is
planned and compiled. They live here because they work on array bytes.

- **[Kernels.hs](Kernels.hs)** imports every C kernel and recognizes a function from its
  closure: `recognize` accepts a builtin alone or applied to one unboxed argument
  (`Float.+`, `Float.* 2.0`).
- **[Lambda.hs](Lambda.hs)** reads a *plan* from a closure's machine code. A lambda whose
  body is a straight line of numeric primitives over its arguments, literals and captured
  numbers becomes a list of steps, each a kernel. Plans are cached by the lambda's code. A
  step that would fail refuses its block before writing; the caller then finishes on the
  generic path, which raises where the function would have.
- **[plan.c](../../../../cbits/numeric/plan.c)** runs a plan in blocks of 1,024 elements, one
  kernel call per step per block, in a single foreign call.
- **[Fused.hs](Fused.hs)** is the registry of plans compiled by the JIT into one loop over
  the elements. A loop is keyed by the plan's shape, with the plan's numbers passed as
  arguments. Until a loop is ready, the blocks run.

Each element goes through the same operations in the same order on every path, so which path
runs shows only in time.

### Environment switches

| Variable | Values | Effect |
| --- | --- | --- |
| `UNISON_OPTIMIZATIONS` | `-kernels` | Functions given to loops are not recognized or planned: every loop calls its function once per element. The sorts, searches and gathers still use their C kernels. |
| `UNISON_JIT` | `off` (default), `on`, `eager` | With `on`, kernels and fused loops are compiled for the host CPU on the compile thread while the other paths run. With `eager`, at startup and at first use. |
| `UNISON_NUMERIC_ISA` | `base`, `avx2`, `avx512` | Caps the per-CPU copy on x86-64, to test every copy on one machine. |
| `UNISON_BLAS` | a path, or `off` | The BLAS library `matrixMultiply` loads, or none. |
| `UNISON_JIT_DISABLE` | `numeric` | Keeps the runtime's own kernel copies under the JIT. |
| `UNISON_LOOP_REFUSED` | `ignore` | Runs the blocks for a fused loop that LLVM refused, instead of failing. |

### Tests

| Test | What it checks |
| --- | --- |
| [numeric-arrays.md](../../../../../unison-src/transcripts/idempotent/numeric-arrays.md) | Every operation against a model over lists written in Unison; bounds and overlap checks; sort order and stability; values that compare, print and serialize. |
| [numeric-array-storage.md](../../../../../unison-src/transcripts/idempotent/numeric-array-storage.md) | Narrow storage: what each width stores, copies and conversions, bulk operations and loops over narrow arrays. |
| [numeric-borrowed-arrays.md](../../../../../unison-src/transcripts/idempotent/numeric-borrowed-arrays.md) | Views over pinned buffers, mapped files and memory from C. |
| [numeric-array-regions.md](../../../../../unison-src/transcripts/idempotent/numeric-array-regions.md) | The type each constructor gets in `IO` and in a `Scope`. |
| [Numeric.hs](../../../../tests/Unison/Test/Runtime/Numeric.hs) | A Haskell model of `reduce` and `scan` written from their definitions; the C `reduce`, `scan` and sorting kernels against it at every length and offset. Floats are compared by bits, with any two NaNs equal. |
| [LoopFunctions.hs](../../../../tests/Unison/Test/Runtime/LoopFunctions.hs) | Which functions plan after the partial evaluator has unfolded the functions they call. |

[scripts/proofs/transcripts.sh](../../../../../scripts/proofs/transcripts.sh) runs
`numeric-arrays.md` with the JIT off, on and eager, with kernels off, and on x86-64 under
each `UNISON_NUMERIC_ISA` cap. The output must be identical every time.

### Speed

On an Apple M-series machine a sort of 64-bit elements costs about 4 to 9 ns an element, and
`matrixMultiply` with Accelerate about 0.003 to 0.01 ns a multiply-add (0.05 to 0.08 without a
library). Benchmark runs are in [../Loop/benchmarks/](../Loop/benchmarks/).

## Where the code is

| File | What it holds |
| --- | --- |
| [../PrimitiveArray.hs](../PrimitiveArray.hs) | The representation: header, widths, views, element access, copy, fill, freeze, conversions, bytes. |
| [Ops.hs](Ops.hs) | Argument checks and the element-at-a-time definitions of the bulk operations; calls to their C kernels. |
| [Kernels.hs](Kernels.hs) | Foreign imports of the elementwise, comparison and scatter kernels; recognizing a builtin from a closure. |
| [Lambda.hs](Lambda.hs) | Plans read from a lambda's machine code; encoding for `plan.c`; LLVM IR for fused loops. |
| [Fused.hs](Fused.hs) | Registry of JIT-compiled loops for plans, keyed by shape. |
| [../Borrowed.hs](../Borrowed.hs) | `PinnedByteArray`s outside the heap: mapped files and memory from C. |
| [../Foreign/Function.hs](../Foreign/Function.hs) | The implementation of each builtin (`foreignCallHelper`). |
| [../Foreign/Function/Type.hs](../Foreign/Function/Type.hs) | The `ForeignFunc` enum and builtin names. |
| [../Builtin.hs](../Builtin.hs) | `declareForeign` for each builtin. |
| [../Builtin/Numeric.hs](../Builtin/Numeric.hs) | `Loop.Sink.run` and `Loop.runOptional` as intermediate code. |
| [parser-typechecker/src/Unison/Builtin.hs](../../../../../parser-typechecker/src/Unison/Builtin.hs) | The type of every builtin. |
| [../Stack.hs](../Stack.hs), [../Render.hs](../Render.hs), [../Machine.hs](../Machine.hs) | The value wrappers, equality and order; printing; serialization. |
| [../JIT/Codegen.hs](../JIT/Codegen.hs), [../JIT.hs](../JIT.hs) | Inline `size`, `read` and `write`; compiling the kernels and fused loops for the host. |
| [../Optimizations.hs](../Optimizations.hs) | The `kernels` setting of `UNISON_OPTIMIZATIONS`. |
| [cbits/numeric/array.h](../../../../cbits/numeric/array.h) | The header layout and `arr_data` in C; 16-bit float conversion. |
| [cbits/numeric/common.h](../../../../cbits/numeric/common.h) | Floating-point rules, the vector type, scalar helpers. |
| [cbits/numeric/ops.h](../../../../cbits/numeric/ops.h), [ops.c](../../../../cbits/numeric/ops.c), `ops.ll` | Each elementwise operation as one expression; scalar functions for fused loops, and their LLVM IR. |
| [cbits/numeric/vector.inc](../../../../cbits/numeric/vector.inc) | The kernels that vectorize, included once per instruction set. |
| [cbits/numeric/kernels.c](../../../../cbits/numeric/kernels.c) | CPU dispatch, the exported kernels, sort, search, compress, gather, scatter. |
| [cbits/numeric/jit.c](../../../../cbits/numeric/jit.c), `jit.ll` | `vector.inc` as LLVM IR for the JIT. |
| [cbits/numeric/plan.c](../../../../cbits/numeric/plan.c) | Runs a plan in blocks. |
| [cbits/numeric/matmul.c](../../../../cbits/numeric/matmul.c) | The matrix product: BLAS lookup and the fallback loop. |
| [cbits/mmap.c](../../../../cbits/mmap.c) | Memory-mapped files on POSIX and Windows. |
| [tests/.../Numeric.hs](../../../../tests/Unison/Test/Runtime/Numeric.hs), [LoopFunctions.hs](../../../../tests/Unison/Test/Runtime/LoopFunctions.hs) | Runtime tests. |
| [unison-src/transcripts/idempotent/numeric-*.md](../../../../../unison-src/transcripts/idempotent/) | Transcripts. |
| [scratch.md](scratch.md) | Open ideas and known gaps. |
