This document describes packed primitive arrays: arrays of `Float`, `Int`, `Nat` or `Boolean`
stored unboxed in one block of bytes, for high performance numeric code. It introduces the
types and the rules the operations follow, and is a tour of the implementation. It is also a
Unison transcript, runnable with:

``` 
ucm transcript unison-runtime/src/Unison/Runtime/PrimitiveArray/README/prelude.md unison-runtime/src/Unison/Runtime/PrimitiveArray/README.md
```

That runs [`README/prelude.md`](README/prelude.md) first, then this file in the same codebase.
The prelude defines a few helpers that the examples use (`noFail`, `try`, `elements` and
`withTempDirectory`), each a line or two over the builtins. (`stack exec transcripts README`
does the same and rewrites this file in place; the transcripts proof runs that.)

Pipelines of `map`, `zipWith`, `filter`, `reduce`, `scan` and `scatterWith` over arrays are
written with [`Loop`](../Loop/README.md), which reads and writes these arrays. The arrays have
no higher-order builtins of their own.

In the rest of this document:

  - [The types](#the-types) gives the types, the element types and their storage widths.
  - [The full API](#the-full-api) lists every builtin. Each is described, one at a time with
    examples, in [`API.md`](API.md).
  - [Rules](#rules) collects what holds for every bulk operation, for arrays as values, and for
    arrays over borrowed bytes.
  - [Implementation](#implementation) is a tour of the code.

## The types

There are two types:

| Type | What it is |
| --- | --- |
| `PrimitiveArray a` | Immutable unboxed array. |
| `MutablePrimitiveArray g a` | Mutable. `g` is the region it lives in: `IO` or `Scope s`. It can be read and written only where `g` is available. |

Only the builtins create arrays, so `a` is always one of four types. Each element type has a set of storage widths. The width is fixed when the array is made, and is not part of its type.

For instance, here are the functions for making a `Float` array whose elements are stored in 64, 32 and 16 bits:

``` 
MutablePrimitiveArray.Floats.IO.new   : Nat ->{IO} MutablePrimitiveArray {IO} Float
MutablePrimitiveArray.Floats.IO.new32 : Nat ->{IO} MutablePrimitiveArray {IO} Float
MutablePrimitiveArray.Floats.IO.new16 : Nat ->{IO} MutablePrimitiveArray {IO} Float
```

All three give an array of the same type. Each also exists in a `Scope` version (`Floats.Scope.new`, `Floats.Scope.new32`, `Floats.Scope.new16`), and the other element types have the same functions for their widths: `Ints.IO.new8`, `Ints.Scope.new32`, `Nats.IO.new16`, and so on. Here are the available element types and their widths:

| Element type | Namespace | Storage widths (bits) | A read gives |
| --- | --- | --- | --- |
| `Float` | `Floats` | 64, 32, 16 | the stored IEEE value widened exactly |
| `Int` | `Ints` | 64, 32, 16, 8 | the stored bits, sign-extended |
| `Nat` | `Nats` | 64, 32, 16, 8 | the stored bits, zero-extended |
| `Boolean` | `Bits` | 1 | the bit |

A program always sees 64-bit `Float`, `Int` and `Nat` values whenever reading a scalar from an array. A write narrows the value to the array's width and never fails because of the value:

  - An `Int` or `Nat` write stores the low bits.
  - A `Float` write to 32 or 16 bits rounds once to the nearest value of that width, ties to
    even. Too large becomes an infinity, too small a subnormal or zero, and a NaN stays a NaN.
    The 16-bit format is IEEE binary16 (largest finite value 65,504).

Because the width is not in the type, a function given a mutable array cannot assume that a
value it writes reads back unchanged. [`elementBits`](API.md#elementbits) gives the width.

### Examples

Here are the squares of the numbers below `n`:

``` unison
squares : Nat -> PrimitiveArray Nat
squares n = Scope.run do
  use Nat + *
  use Universal ==
  a = MutablePrimitiveArray.Nats.Scope.new n
  -- every index written is below n, so no write raises
  go i = if i == n then () else
    noFail do MutablePrimitiveArray.write a i (i * i)
    go (i + 1)
  go 0
  MutablePrimitiveArray.unsafeFreeze a

> squares 6
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + squares : Nat -> PrimitiveArray Nat

  Run `update` to apply these changes to your codebase.

    13 | > squares 6
           ⧩
           Nats.fromList [0, 1, 4, 9, 16, 25]
```

`unsafeFreeze` shares the array's bytes rather than copying them, which is safe here because
nothing writes to `a` afterwards. A `write` can raise for an index out of range, but none of
these is, so `noFail` keeps `Exception` out of the type of `squares`.

The bulk operations take slices: each array is followed by an offset, and one length covers
them all. Here is a sort that also gives the index each element came from. `sort.indices`
writes the order, and `gather` reads the elements through it:

``` unison
sorted : PrimitiveArray Float -> (PrimitiveArray Float, PrimitiveArray Nat)
sorted xs = Scope.run do
  use MutablePrimitiveArray gather unsafeFreeze
  n = PrimitiveArray.size xs
  src = MutablePrimitiveArray.Scope.unsafeThaw xs
  order = MutablePrimitiveArray.Nats.Scope.new n
  out = MutablePrimitiveArray.Floats.Scope.new n
  -- every slice is a whole array of n elements, and every index sort.indices writes is below n
  noFail do
    MutablePrimitiveArray.Floats.sort.indices order 0 src 0 n
    gather out 0 src 0 n order 0 n
  (unsafeFreeze out, unsafeFreeze order)

> sorted (PrimitiveArray.Floats.fromList [2.5, -1.0, 7.0, 0.0])
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + sorted : PrimitiveArray Float
             -> (PrimitiveArray Float, PrimitiveArray Nat)

  Run `update` to apply these changes to your codebase.

    14 | > sorted (PrimitiveArray.Floats.fromList [2.5, -1.0, 7.0, 0.0])
           ⧩
           ( Floats.fromList [-1.0, 0.0, 2.5, 7.0]
           , Nats.fromList [1, 3, 0, 2]
           )
```

Elementwise work is a [`Loop`](../Loop/README.md), which runs as one pass with no intermediate
arrays. This is `map` from one array into another. It keeps `Exception`, since the offsets
and length it is given may not fit the arrays:

``` unison
map : (a -> b) -> MutablePrimitiveArray g b -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat
      ->{g, Exception} ()
map f dst dOff src sOff n =
  use Nat +
  view = MutablePrimitiveArray.unsafeFreeze src
  indices = Loop.map (i -> sOff + i) (Loop.expand (Loop.scalar n))
  _ = Loop.Sink.run (Loop.Sink.into dst dOff (Loop.map f (Loop.read view indices)))
  ()

> Scope.run do
    use Float *
    src = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Floats.fromList [1.0, 2.0, 3.0])
    dst = MutablePrimitiveArray.Floats.Scope.new 3
    noFail do map (x -> x * 10.0) dst 0 src 0 3
    elements dst
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + map : (a ->{h} b)
          -> MutablePrimitiveArray g b
          -> Nat
          -> MutablePrimitiveArray g a
          -> Nat
          -> Nat
          ->{g, Exception} ()

  Run `update` to apply these changes to your codebase.

    10 | > Scope.run do
           ⧩
           [10.0, 20.0, 30.0]
```

An array can also be a view of bytes it does not own, such as a memory-mapped file. Say a
file format starts with a 16-byte header, and the rest of the file is 32-bit floats. This
reads the floats where they are in the file, without copying them. The `main` below writes
such a file to a temporary directory and reads it back:

``` unison
-- the bytes before the floats
headerBytes = 16

floatsOfFile : Text ->{IO, Exception} MutablePrimitiveArray {IO} Float
floatsOfFile path =
  use Nat - /
  buf = IO.mmap.read path
  -- each float is 4 bytes
  count = (PinnedByteArray.size buf - headerBytes) / 4
  -- the floats' bits, as count 32-bit Nats starting headerBytes into the file
  bits = MutablePrimitiveArray.Nats.fromPinnedByteArray32 buf headerBytes count
  MutablePrimitiveArray.Floats.fromRepresentation bits

main : '{IO, Exception} [Float]
main = do
  use Nat + *
  writeAndRead dir =
    path = dir ++ "/floats"
    file = IO.mmap.create path (headerBytes + 3 * 4)
    bits = MutablePrimitiveArray.Nats.fromPinnedByteArray32 file headerBytes 3
    floats = MutablePrimitiveArray.Floats.fromRepresentation bits
    MutablePrimitiveArray.write floats 0 0.5
    MutablePrimitiveArray.write floats 2 -1.25
    PinnedByteArray.flush file
    elements (floatsOfFile path)
  withTempDirectory writeAndRead
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + floatsOfFile : Text
                   ->{IO, Exception} MutablePrimitiveArray
                     {IO} Float
  + headerBytes  : Nat
  + main         : '{IO, Exception} [Float]

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run main

  [0.5, 0.0, -1.25]
```

## The full API

Here is every builtin. Each links to its section in [`API.md`](API.md), which describes it,
with examples. Where a builtin is listed for `Floats`, it exists for `Ints`, `Nats` and `Bits`
too, unless its section says otherwise. Every operation on mutable arrays is in the array's
region `g`, and every operation that can raise has `Exception`; the tables leave both out.

**Making arrays**

| Builtin | Type | Description |
| --- | --- | --- |
| [`PrimitiveArray.Floats.fromList`](API.md#fromlist) | `[Float] -> PrimitiveArray Float` | An immutable array of the list's elements, 64-bit storage. |
| [`MutablePrimitiveArray.Floats.IO.new`](API.md#new) | `Nat ->{IO} MutablePrimitiveArray {IO} Float` | A new array of zeros (`false` for `Bits`), 64-bit storage. |
| [`MutablePrimitiveArray.Floats.Scope.new`](API.md#new) | `Nat ->{Scope s} MutablePrimitiveArray (Scope s) Float` | The same, in a `Scope`. |
| [`MutablePrimitiveArray.Nats.IO.new8`](API.md#new8-new16-and-new32) | `Nat ->{IO} MutablePrimitiveArray {IO} Nat` | A new array of zeros, 8-bit storage. Also `new16` and `new32`, for `Nats` and `Ints`, `new16` and `new32` for `Floats`, each in `IO` and `Scope`. |
| [`PrimitiveArray.elementBits`](API.md#elementbits) | `PrimitiveArray a -> Nat` | The storage width in bits: 64, 32, 16, 8, or 1 for `Bits`. Also `MutablePrimitiveArray.elementBits`. |
| [`PrimitiveArray.withElementBits`](API.md#withelementbits) | `Nat -> PrimitiveArray a -> PrimitiveArray a` | The same elements at another width, each stored as a write would store it. |

**Reading and writing**

| Builtin | Type | Description |
| --- | --- | --- |
| [`PrimitiveArray.size`](API.md#size) | `PrimitiveArray a -> Nat` | The number of elements. Also `MutablePrimitiveArray.size`. |
| [`PrimitiveArray.read`](API.md#read) | `PrimitiveArray a -> Nat -> a` | The element at an index. Raises out of range. |
| [`MutablePrimitiveArray.read`](API.md#read) | `MutablePrimitiveArray g a -> Nat -> a` | The same, for a mutable array. |
| [`MutablePrimitiveArray.write`](API.md#write) | `MutablePrimitiveArray g a -> Nat -> a -> ()` | Sets the element at an index. Raises out of range. |
| [`PrimitiveArray.toList`](API.md#tolist) | `PrimitiveArray a -> [a]` | The elements, in order. |
| [`MutablePrimitiveArray.freeze`](API.md#freeze-and-thaw) | `MutablePrimitiveArray g a -> PrimitiveArray a` | An immutable copy. |
| [`MutablePrimitiveArray.IO.thaw`](API.md#freeze-and-thaw) | `PrimitiveArray a ->{IO} MutablePrimitiveArray {IO} a` | A mutable copy. Also `Scope.thaw`. |
| [`MutablePrimitiveArray.unsafeFreeze`](API.md#unsafefreeze-and-unsafethaw) | `MutablePrimitiveArray g a -> PrimitiveArray a` | The same bytes, as an immutable array. |
| [`MutablePrimitiveArray.IO.unsafeThaw`](API.md#unsafefreeze-and-unsafethaw) | `PrimitiveArray a ->{IO} MutablePrimitiveArray {IO} a` | The same bytes, as a mutable array. Also `Scope.unsafeThaw`. |

**Copying and filling**

| Builtin | Type | Description |
| --- | --- | --- |
| [`MutablePrimitiveArray.copyTo`](API.md#copyto) | `MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat -> ()` | Copies a slice of one array to another, or within one. |
| [`MutablePrimitiveArray.fill`](API.md#fill) | `MutablePrimitiveArray g a -> Nat -> Nat -> a -> ()` | Sets every element of a slice to one value. |
| [`MutablePrimitiveArray.Nats.range`](API.md#natsrange) | `MutablePrimitiveArray g Nat -> Nat -> Nat -> Nat -> Nat -> ()` | Writes `start`, `start + step`, `start + 2 * step`, and so on. |

**Selecting and gathering**

| Builtin | Type | Description |
| --- | --- | --- |
| [`MutablePrimitiveArray.compress`](API.md#compress) | `MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g Boolean -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat -> Nat` | Writes the elements whose mask bit is true, in order. Gives how many. |
| [`MutablePrimitiveArray.Bits.count`](API.md#bitscount) | `MutablePrimitiveArray g Boolean -> Nat -> Nat -> Nat` | How many bits of a slice are true. |
| [`MutablePrimitiveArray.Bits.indices`](API.md#bitsindices) | `MutablePrimitiveArray g Nat -> Nat -> MutablePrimitiveArray g Boolean -> Nat -> Nat -> Nat` | Writes the positions of the true bits, in order. Gives how many. |
| [`MutablePrimitiveArray.gather`](API.md#gather) | `MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat -> MutablePrimitiveArray g Nat -> Nat -> Nat -> ()` | Writes the source's element at each index. Raises for an index out of range. |
| [`MutablePrimitiveArray.gatherOr`](API.md#gatheror) | `a -> MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat -> MutablePrimitiveArray g Nat -> Nat -> Nat -> ()` | As `gather`, with a default for an index out of range. |

**Sorting and searching**

| Builtin | Type | Description |
| --- | --- | --- |
| [`MutablePrimitiveArray.Floats.sort`](API.md#sort-and-sortdescending) | `MutablePrimitiveArray g Float -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat -> ()` | A stable sort of a slice. Also `sort.descending`. |
| [`MutablePrimitiveArray.Floats.sort.indices`](API.md#sortindices-and-sortdescendingindices) | `MutablePrimitiveArray g Nat -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat -> ()` | The index of each element of the sort, in sorted order. Also `sort.descending.indices`. |
| [`MutablePrimitiveArray.Floats.min.index`](API.md#minindex-and-maxindex) | `MutablePrimitiveArray g Float -> Nat -> Nat -> Nat` | The index of the first smallest element. Also `max.index`. |
| [`MutablePrimitiveArray.Floats.smallest.indices`](API.md#smallestindices-and-largestindices) | `Nat -> MutablePrimitiveArray g Nat -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat -> ()` | The indices of the `k` smallest elements, in sorted order. Also `largest.indices`. |
| [`MutablePrimitiveArray.Floats.search.indices`](API.md#searchindices) | `MutablePrimitiveArray g Nat -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat -> ()` | For each query, where it goes in a sorted slice. |

**Arithmetic**

| Builtin | Type | Description |
| --- | --- | --- |
| [`MutablePrimitiveArray.Floats.matrixMultiply`](API.md#floatsmatrixmultiply) | `MutablePrimitiveArray g Float -> Nat -> MutablePrimitiveArray g Float -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat -> Nat -> Nat -> ()` | The product of two row-major matrices. `Floats` only. |
| [`Float.mulAdd`](API.md#floatmuladd) | `Float -> Float -> Float -> Float` | `a * b + c`, rounded once. |
| [`Float.round32`](API.md#floatround32-and-floatround16) | `Float -> Float` | The nearest `Float` that 32 bits hold. Also `Float.round16`. |

**Conversions**

| Builtin | Type | Description |
| --- | --- | --- |
| [`PrimitiveArray.Floats.toRepresentation`](API.md#torepresentation-and-fromrepresentation) | `PrimitiveArray Float -> PrimitiveArray Nat` | The same bytes, as `Nat`s. Also for `Ints`. |
| [`PrimitiveArray.Floats.fromRepresentation`](API.md#torepresentation-and-fromrepresentation) | `PrimitiveArray Nat -> PrimitiveArray Float` | The same bytes, as `Float`s. Also for `Ints`, and for mutable arrays. |
| [`PrimitiveArray.Nats.fromByteArray`](API.md#frombytearray-and-tobytearray) | `Nat -> ImmutableByteArray -> PrimitiveArray Nat` | The bytes as elements of the given width. Also `Ints` and `Floats`. |
| [`PrimitiveArray.toByteArray`](API.md#frombytearray-and-tobytearray) | `PrimitiveArray a -> ImmutableByteArray` | The elements' bytes. |
| [`PrimitiveArray.Nats.fromBytes64be`](API.md#frombytes64be-and-fromnats64be) | `Bytes -> PrimitiveArray Nat` | Each 8 bytes as a `Nat`, big-endian. Also `fromBytes64le`. |
| [`Bytes.fromNats64be`](API.md#frombytes64be-and-fromnats64be) | `PrimitiveArray Nat -> Bytes` | Each `Nat` as 8 bytes, big-endian. Also `fromNats64le`. |

**Arrays over borrowed bytes**

| Builtin | Type | Description |
| --- | --- | --- |
| [`MutablePrimitiveArray.Nats.fromPinnedByteArray`](API.md#frompinnedbytearray) | `PinnedByteArray g -> Nat -> Nat -> MutablePrimitiveArray g Nat` | A buffer's bytes as 64-bit `Nat`s, shared. Also `fromPinnedByteArray8`, `16` and `32`. |
| [`PinnedByteArray.size`](API.md#frompinnedbytearray) | `PinnedByteArray g -> Nat` | The size of a buffer in bytes. |
| [`IO.mmap.read`](API.md#memory-mapped-files) | `Text ->{IO} PinnedByteArray {IO}` | A file, mapped privately. |
| [`IO.mmap.write`](API.md#memory-mapped-files) | `Text ->{IO} PinnedByteArray {IO}` | A file, mapped so that writes reach it. |
| [`IO.mmap.create`](API.md#memory-mapped-files) | `Text -> Nat ->{IO} PinnedByteArray {IO}` | A file of the given size, created if needed, mapped as `write` does. |
| [`PinnedByteArray.flush`](API.md#memory-mapped-files) | `PinnedByteArray g ->{IO} ()` | Returns once writes to a mapped file have reached it. |
| [`PinnedByteArray.fromForeignPtr`](API.md#memory-shared-with-c) | `ForeignPtr a -> Nat ->{IO} PinnedByteArray {IO}` | Memory from C as a buffer, shared. |
| [`MutablePrimitiveArray.contents`](API.md#memory-shared-with-c) | `MutablePrimitiveArray g a -> Ptr Nat8` | The address of the first element, to hand to C. |

## Rules

### Rules for bulk operations

The operations from [`copyTo`](API.md#copyto) on follow the same conventions.

  - **Slices.** Every array argument is followed by an offset, and one length covers them all.
    The destination comes first. A `Bits` offset counts bits.
  - **Checks come before writes.** Each slice must lie inside its array. A failed check raises
    a `Failure` (for example `MutablePrimitiveArray.gather: array index out of bounds`) and
    leaves the destination untouched.
  - **Overlap.** A destination is either exactly one of the input ranges (the operation works
    in place) or disjoint from all of them, unless the operation's section says otherwise
    (`copyTo` allows any overlap). A partial overlap raises
    `the destination partly overlaps an input`. The check compares arrays by identity: it does
    not detect two views of the same bytes (see [Arrays over borrowed bytes](#arrays-over-borrowed-bytes)).
  - **Indices are `Nat`s relative to a slice.**
  - **The same bits on every machine,** with two exceptions: the sign and payload of a NaN, and
    the last bits of `matrixMultiply` when a BLAS library computes it.

``` unison
> Scope.run do
    a = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList [3, 1, 2, 0])
    (try do MutablePrimitiveArray.Nats.sort a 1 a 0 3, elements a)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          ( Left
              "MutablePrimitiveArray.Nats.sort: the destination partly overlaps an input"
          , [3, 1, 2, 0]
          )
```

### Values

  - **Equality** of two `PrimitiveArray`s compares the storage width, then the elements. Two
    arrays with the same elements and different widths are not equal.
  - **Order** compares the elements first, then the widths (the narrower array first).
  - **Hashing and serialization** use the array's stored bytes: the header (kind, width and
    length), then the elements as they are in memory. That is little-endian on x86-64 and
    arm64. A view is serialized as a copy of its elements.
  - **Printing** gives a term that rebuilds the value: `PrimitiveArray.Nats.fromList [3, 1, 4]`,
    wrapped in `PrimitiveArray.withElementBits 32 (...)` for narrow storage.
  - **`MutablePrimitiveArray`s** are equal only when they are the same array.

``` unison
wide = PrimitiveArray.Nats.fromList [1, 2]
narrow = noFail do PrimitiveArray.withElementBits 8 wide

> (wide == narrow, PrimitiveArray.toList wide == PrimitiveArray.toList narrow)
> (Universal.compare narrow wide, Universal.compare wide (PrimitiveArray.Nats.fromList [1, 3]))
> narrow
> Scope.run do
    a = MutablePrimitiveArray.Nats.Scope.new 1
    b = MutablePrimitiveArray.Nats.Scope.new 1
    (a == a, a == b)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + narrow : PrimitiveArray Nat
  + wide   : PrimitiveArray Nat

  Run `update` to apply these changes to your codebase.

    4 | > (wide == narrow, PrimitiveArray.toList wide == PrimitiveArray.toList narrow)
          ⧩
          (false, true)

    5 | > (Universal.compare narrow wide, Universal.compare wide (PrimitiveArray.Nats.fromList [1, 3]))
          ⧩
          (-1, -1)

    6 | > narrow
          ⧩
          withElementBits 8 (Nats.fromList [1, 2])

    7 | > Scope.run do
          ⧩
          (true, false)
```

### `matrixMultiply` and BLAS

[`matrixMultiply`](API.md#floatsmatrixmultiply) uses the machine's BLAS library when it finds
one (`cblas_dgemm` from Accelerate on macOS; OpenBLAS, MKL or BLIS elsewhere). The runtime
links none: it loads the library on the first product, trying these in order and taking the
first that loads and has `cblas_dgemm` (`blas_libs` in
[matmul.c](../../../../cbits/numeric/matmul.c)):

  - **macOS:** Accelerate (`/System/Library/Frameworks/Accelerate.framework/Accelerate`), then
    `libopenblas.dylib` on the loader's path, in `/opt/homebrew/opt/openblas/lib` and in
    `/usr/local/opt/openblas/lib`.
  - **Linux and other Unix:** `libopenblas.so.0`, `libopenblas.so`, `libmkl_rt.so.2`,
    `libmkl_rt.so`, `libblis.so.4`, `libblis.so` and `libcblas.so.3`, on the loader's path.
  - **Windows:** `libopenblas.dll`, `openblas.dll` and `mkl_rt.2.dll`, on the loader's path.

The environment variable `UNISON_BLAS` replaces the list: a path loads only that library (and
if it doesn't load, there is none), and `off` loads none. Without a library, each output is
`Float.mulAdd a[i, t] b[t, j] acc` from `0.0` with `t` ascending, which is the same on every
machine. With a library the order of each sum is the library's, so a program that needs the
same bits everywhere writes the fold with `Loop` instead.

### Arrays over borrowed bytes

An array can be a *view*: its elements are bytes that another value owns. A write through
the view changes the owner's bytes, and a write to the owner shows through the view. A view
keeps its owner alive, so it never outlives its bytes. `freeze`, `thaw` and `toByteArray` of
a view copy; `unsafeFreeze`, `unsafeThaw` and the `Representation` conversions share.

Borrowed bytes are first read as `Nat`s of a chosen width with
[`fromPinnedByteArray`](API.md#frompinnedbytearray), in the machine's byte order (little-endian
on x86-64 and arm64), then converted without copying. The array
has the buffer's region `g`, so an array over a `Scope.pinnedByteArray` cannot escape its
scope. The buffer I/O builtins (`IO.fillBuf.impl.v1`, `IO.getBufSome.impl.v1`,
`IO.putBuf.impl.v1`, `IO.socketReceiveBuf.impl.v1`, `IO.socketSendBuf.impl.v1`) work on
`PinnedByteArray`s, so refilling a buffer refills every array over it.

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
  - **Data in the other byte order** (big-endian, on x86-64 and arm64) has no builtins. A view
    reads the bytes in the machine's order and can't swap them, since it doesn't copy. Swap the
    bytes of the `Nat` array with a loop of shifts and masks, then convert with
    `fromRepresentation`.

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

C never sees which of the two it is. A `PinnedByteArray` passed to a C function through the FFI
(argument type `FFI.pinnedByteArray`) arrives as a plain pointer to its first byte, with
nothing copied: the address of the heap array's contents, which stays put because the array is
pinned, or the borrowed address, with its `ForeignPtr` kept alive until the call returns
(`store DLL.MBArr` in [Machine.hs](../Machine.hs)). The size is not passed; a C function that
needs it takes it as another argument. A C function cannot return a `PinnedByteArray`: memory
from C becomes one through `PinnedByteArray.fromForeignPtr`.

In the runtime's value type the arrays are the `Foreign` constructors `WrapPrimArray` and
`WrapMutablePrimArray` ([Stack.hs](../Stack.hs)), where equality and ordering are defined.
UCM prints an array by decompiling it to the `fromList` that rebuilds it (`decompileForeign` in
[Decompile.hs](../../../../ucm/Unison/Runtime/Decompile.hs)); a program run without a codebase
prints it with [Render.hs](../Render.hs). Serialization goes through `stored` and `fromStored`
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

### Adding a new array builtin

[docs/adding-builtins.markdown](../../../../../docs/adding-builtins.markdown) is the general guide for adding builtins. For
array ops specifically, checks and the element-at-a-time definition go in [Ops.hs](Ops.hs), and an
operation over many slices is wrapped with `mkForeignVals` and `Ops.runCheck`.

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

[Kernels.hs](Kernels.hs), [Lambda.hs](Lambda.hs) and [Fused.hs](Fused.hs) have functionality for working with array bytes and are used by the [Loop API](../Loop/README.md#implementation).

### Environment switches

| Variable | Values | Effect |
| --- | --- | --- |
| `UNISON_OPTIMIZATIONS` | `-kernels` | Functions given to loops are not recognized or planned: every loop calls its function once per element. The sorts, searches and gathers still use their C kernels. |
| `UNISON_JIT` | `off` (default), `on`, `eager` | With `on`, kernels and fused loops are compiled for the host CPU on the compile thread while the other paths run. With `eager`, at startup and at first use. |
| `UNISON_NUMERIC_ISA` | `base`, `avx2`, `avx512` | x86-64 only. The C kernels are built three times, for AVX-512, for AVX2 with FMA, and for plain x86-64, and each call uses the best copy the CPU supports. This caps that choice: with `avx2`, a CPU that has AVX-512 still runs the AVX2 copy, and with `base`, the plain one. Every copy gives the same bits, so this is for testing each copy on one machine, as the transcripts proof does. |
| `UNISON_BLAS` | a path, or `off` | The BLAS library `matrixMultiply` loads, or none. Unset, it tries a list of the usual libraries ([`matrixMultiply` and BLAS](#matrixmultiply-and-blas)). |
| `UNISON_JIT_DISABLE` | `numeric` | With the JIT on, the runtime compiles its C kernels again from LLVM IR for the exact CPU it is running on, and every kernel call switches to those copies (the same bits, sometimes faster). `numeric` turns that off, so the calls keep using the copies built into the runtime: for debugging, or for comparing the two. (`UNISON_JIT_DISABLE` takes a list of JIT features to turn off; `numeric` is the one about arrays.) |
| `UNISON_LOOP_REFUSED` | `ignore` | With the JIT on, a function given to a loop is compiled into one fused loop over the elements; until that is ready, its plan runs in blocks of 1,024 elements, a kernel call per step (the same answers, slower). If LLVM rejects a fused loop the runtime wrote, that is a bug in the runtime, so by default the next run of a fused loop fails with LLVM's message, rather than leaving the bug to show only as a slowdown. With `ignore`, the blocks keep running for that loop instead. |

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

### Where the code is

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
| [../Stack.hs](../Stack.hs), [ucm/.../Decompile.hs](../../../../ucm/Unison/Runtime/Decompile.hs), [../Render.hs](../Render.hs), [../Machine.hs](../Machine.hs) | The value wrappers, equality and order; printing in UCM, and without a codebase; serialization. |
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
| [unison-src/transcripts/idempotent/numeric-\*.md](../../../../../unison-src/transcripts/idempotent/) | Transcripts. |
| [scratch.md](scratch.md) | Open ideas and known gaps. |
