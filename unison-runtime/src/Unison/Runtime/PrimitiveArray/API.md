This document describes each builtin of the [packed primitive arrays](README.md), one at a
time: its type, what it does, and examples. [`README.md`](README.md) introduces the types and
the rules every bulk operation follows, and describes the implementation.

This file is a Unison transcript, runnable with:

``` 
ucm transcript unison-runtime/src/Unison/Runtime/PrimitiveArray/README/prelude.md unison-runtime/src/Unison/Runtime/PrimitiveArray/API.md
```

That runs [`README/prelude.md`](README/prelude.md) first, which defines the few helpers the
examples use (`noFail`, `try`, `elements` and `withTempDirectory`), then this file in the same
codebase. The examples are watch expressions, or `main`s in the scratch file that `run` runs,
so nothing is added to the codebase. (`stack exec transcripts API` does the same and rewrites
this file in place; the transcripts proof runs that.)

## The full API

Each links to its section below. Where a builtin is listed for `Floats`, it exists for `Ints`,
`Nats` and `Bits` too, unless the section says otherwise. Every operation on mutable arrays is
in the array's region `g`, and every operation that can raise has `Exception`; the tables
leave both out.

**Making arrays**

| Builtin | Type | Description |
| --- | --- | --- |
| [`PrimitiveArray.Floats.fromList`](#fromlist) | `[Float] -> PrimitiveArray Float` | An immutable array of the list's elements, 64-bit storage. |
| [`MutablePrimitiveArray.Floats.IO.new`](#new) | `Nat ->{IO} MutablePrimitiveArray {IO} Float` | A new array of zeros (`false` for `Bits`), 64-bit storage. |
| [`MutablePrimitiveArray.Floats.Scope.new`](#new) | `Nat ->{Scope s} MutablePrimitiveArray (Scope s) Float` | The same, in a `Scope`. |
| [`MutablePrimitiveArray.Nats.IO.new8`](#new8-new16-and-new32) | `Nat ->{IO} MutablePrimitiveArray {IO} Nat` | A new array of zeros, 8-bit storage. Also `new16` and `new32`, for `Nats` and `Ints`, `new16` and `new32` for `Floats`, each in `IO` and `Scope`. |
| [`PrimitiveArray.elementBits`](#elementbits) | `PrimitiveArray a -> Nat` | The storage width in bits: 64, 32, 16, 8, or 1 for `Bits`. Also `MutablePrimitiveArray.elementBits`. |
| [`PrimitiveArray.withElementBits`](#withelementbits) | `Nat -> PrimitiveArray a -> PrimitiveArray a` | The same elements at another width, each stored as a write would store it. |

**Reading and writing**

| Builtin | Type | Description |
| --- | --- | --- |
| [`PrimitiveArray.size`](#size) | `PrimitiveArray a -> Nat` | The number of elements. Also `MutablePrimitiveArray.size`. |
| [`PrimitiveArray.read`](#read) | `PrimitiveArray a -> Nat -> a` | The element at an index. Raises out of range. |
| [`MutablePrimitiveArray.read`](#read) | `MutablePrimitiveArray g a -> Nat -> a` | The same, for a mutable array. |
| [`MutablePrimitiveArray.write`](#write) | `MutablePrimitiveArray g a -> Nat -> a -> ()` | Sets the element at an index. Raises out of range. |
| [`PrimitiveArray.toList`](#tolist) | `PrimitiveArray a -> [a]` | The elements, in order. |
| [`MutablePrimitiveArray.freeze`](#freeze-and-thaw) | `MutablePrimitiveArray g a -> PrimitiveArray a` | An immutable copy. |
| [`MutablePrimitiveArray.IO.thaw`](#freeze-and-thaw) | `PrimitiveArray a ->{IO} MutablePrimitiveArray {IO} a` | A mutable copy. Also `Scope.thaw`. |
| [`MutablePrimitiveArray.unsafeFreeze`](#unsafefreeze-and-unsafethaw) | `MutablePrimitiveArray g a -> PrimitiveArray a` | The same bytes, as an immutable array. |
| [`MutablePrimitiveArray.IO.unsafeThaw`](#unsafefreeze-and-unsafethaw) | `PrimitiveArray a ->{IO} MutablePrimitiveArray {IO} a` | The same bytes, as a mutable array. Also `Scope.unsafeThaw`. |

**Copying and filling**

| Builtin | Type | Description |
| --- | --- | --- |
| [`MutablePrimitiveArray.copyTo`](#copyto) | `MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat -> ()` | Copies a slice of one array to another, or within one. |
| [`MutablePrimitiveArray.fill`](#fill) | `MutablePrimitiveArray g a -> Nat -> Nat -> a -> ()` | Sets every element of a slice to one value. |
| [`MutablePrimitiveArray.Nats.range`](#natsrange) | `MutablePrimitiveArray g Nat -> Nat -> Nat -> Nat -> Nat -> ()` | Writes `start`, `start + step`, `start + 2 * step`, and so on. |

**Selecting and gathering**

| Builtin | Type | Description |
| --- | --- | --- |
| [`MutablePrimitiveArray.compress`](#compress) | `MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g Boolean -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat -> Nat` | Writes the elements whose mask bit is true, in order. Gives how many. |
| [`MutablePrimitiveArray.Bits.count`](#bitscount) | `MutablePrimitiveArray g Boolean -> Nat -> Nat -> Nat` | How many bits of a slice are true. |
| [`MutablePrimitiveArray.Bits.indices`](#bitsindices) | `MutablePrimitiveArray g Nat -> Nat -> MutablePrimitiveArray g Boolean -> Nat -> Nat -> Nat` | Writes the positions of the true bits, in order. Gives how many. |
| [`MutablePrimitiveArray.gather`](#gather) | `MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat -> MutablePrimitiveArray g Nat -> Nat -> Nat -> ()` | Writes the source's element at each index. Raises for an index out of range. |
| [`MutablePrimitiveArray.gatherOr`](#gatheror) | `a -> MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat -> MutablePrimitiveArray g Nat -> Nat -> Nat -> ()` | As `gather`, with a default for an index out of range. |

**Sorting and searching**

| Builtin | Type | Description |
| --- | --- | --- |
| [`MutablePrimitiveArray.Floats.sort`](#sort-and-sortdescending) | `MutablePrimitiveArray g Float -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat -> ()` | A stable sort of a slice. Also `sort.descending`. |
| [`MutablePrimitiveArray.Floats.sort.indices`](#sortindices-and-sortdescendingindices) | `MutablePrimitiveArray g Nat -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat -> ()` | The index of each element of the sort, in sorted order. Also `sort.descending.indices`. |
| [`MutablePrimitiveArray.Floats.min.index`](#minindex-and-maxindex) | `MutablePrimitiveArray g Float -> Nat -> Nat -> Nat` | The index of the first smallest element. Also `max.index`. |
| [`MutablePrimitiveArray.Floats.smallest.indices`](#smallestindices-and-largestindices) | `Nat -> MutablePrimitiveArray g Nat -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat -> ()` | The indices of the `k` smallest elements, in sorted order. Also `largest.indices`. |
| [`MutablePrimitiveArray.Floats.search.indices`](#searchindices) | `MutablePrimitiveArray g Nat -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat -> ()` | For each query, where it goes in a sorted slice. |

**Arithmetic**

| Builtin | Type | Description |
| --- | --- | --- |
| [`MutablePrimitiveArray.Floats.matrixMultiply`](#floatsmatrixmultiply) | `MutablePrimitiveArray g Float -> Nat -> MutablePrimitiveArray g Float -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat -> Nat -> Nat -> ()` | The product of two row-major matrices. `Floats` only. |
| [`Float.mulAdd`](#floatmuladd) | `Float -> Float -> Float -> Float` | `a * b + c`, rounded once. |
| [`Float.round32`](#floatround32-and-floatround16) | `Float -> Float` | The nearest `Float` that 32 bits hold. Also `Float.round16`. |

**Conversions**

| Builtin | Type | Description |
| --- | --- | --- |
| [`PrimitiveArray.Floats.toRepresentation`](#torepresentation-and-fromrepresentation) | `PrimitiveArray Float -> PrimitiveArray Nat` | The same bytes, as `Nat`s. Also for `Ints`. |
| [`PrimitiveArray.Floats.fromRepresentation`](#torepresentation-and-fromrepresentation) | `PrimitiveArray Nat -> PrimitiveArray Float` | The same bytes, as `Float`s. Also for `Ints`, and for mutable arrays. |
| [`PrimitiveArray.Nats.fromByteArray`](#frombytearray-and-tobytearray) | `Nat -> ImmutableByteArray -> PrimitiveArray Nat` | The bytes as elements of the given width. Also `Ints` and `Floats`. |
| [`PrimitiveArray.toByteArray`](#frombytearray-and-tobytearray) | `PrimitiveArray a -> ImmutableByteArray` | The elements' bytes. |
| [`PrimitiveArray.Nats.fromBytes64be`](#frombytes64be-and-fromnats64be) | `Bytes -> PrimitiveArray Nat` | Each 8 bytes as a `Nat`, big-endian. Also `fromBytes64le`. |
| [`Bytes.fromNats64be`](#frombytes64be-and-fromnats64be) | `PrimitiveArray Nat -> Bytes` | Each `Nat` as 8 bytes, big-endian. Also `fromNats64le`. |

**Arrays over borrowed bytes**

| Builtin | Type | Description |
| --- | --- | --- |
| [`MutablePrimitiveArray.Nats.fromPinnedByteArray`](#frompinnedbytearray) | `PinnedByteArray g -> Nat -> Nat -> MutablePrimitiveArray g Nat` | A buffer's bytes as 64-bit `Nat`s, shared. Also `fromPinnedByteArray8`, `16` and `32`. |
| [`PinnedByteArray.size`](#frompinnedbytearray) | `PinnedByteArray g -> Nat` | The size of a buffer in bytes. |
| [`IO.mmap.read`](#memory-mapped-files) | `Text ->{IO} PinnedByteArray {IO}` | A file, mapped privately. |
| [`IO.mmap.write`](#memory-mapped-files) | `Text ->{IO} PinnedByteArray {IO}` | A file, mapped so that writes reach it. |
| [`IO.mmap.create`](#memory-mapped-files) | `Text -> Nat ->{IO} PinnedByteArray {IO}` | A file of the given size, created if needed, mapped as `write` does. |
| [`PinnedByteArray.flush`](#memory-mapped-files) | `PinnedByteArray g ->{IO} ()` | Returns once writes to a mapped file have reached it. |
| [`PinnedByteArray.fromForeignPtr`](#memory-shared-with-c) | `ForeignPtr a -> Nat ->{IO} PinnedByteArray {IO}` | Memory from C as a buffer, shared. |
| [`MutablePrimitiveArray.contents`](#memory-shared-with-c) | `MutablePrimitiveArray g a -> Ptr Nat8` | The address of the first element, to hand to C. |

## Making arrays

### `fromList`

``` 
PrimitiveArray.Floats.fromList : [Float] -> PrimitiveArray Float
PrimitiveArray.Ints.fromList   : [Int] -> PrimitiveArray Int
PrimitiveArray.Nats.fromList   : [Nat] -> PrimitiveArray Nat
PrimitiveArray.Bits.fromList   : [Boolean] -> PrimitiveArray Boolean
```

An immutable array of the list's elements, with 64-bit storage (1 bit for `Bits`). An array
prints as the `fromList` that rebuilds it.

``` unison
> PrimitiveArray.Floats.fromList [1.5, -2.0, 3.25]
> PrimitiveArray.Ints.fromList [+1, -2]
> PrimitiveArray.Bits.fromList [true, false, true]
> PrimitiveArray.size (PrimitiveArray.Nats.fromList [])
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > PrimitiveArray.Floats.fromList [1.5, -2.0, 3.25]
          ⧩
          Floats.fromList [1.5, -2.0, 3.25]

    2 | > PrimitiveArray.Ints.fromList [+1, -2]
          ⧩
          Ints.fromList [+1, -2]

    3 | > PrimitiveArray.Bits.fromList [true, false, true]
          ⧩
          Bits.fromList [true, false, true]

    4 | > PrimitiveArray.size (PrimitiveArray.Nats.fromList [])
          ⧩
          0
```

### `new`

``` 
MutablePrimitiveArray.Floats.IO.new    : Nat ->{IO} MutablePrimitiveArray {IO} Float
MutablePrimitiveArray.Floats.Scope.new : Nat ->{Scope s} MutablePrimitiveArray (Scope s) Float
```

A new mutable array of `n` zeros (`false` for `Bits`), with 64-bit storage. Each element type
has one in `IO` and one in `Scope`: the constructor fixes the array's region, as
`IO.arrayOf` and `Scope.arrayOf` do. An array of a `Scope` can be used only in that scope, so
a computation that makes one and returns a frozen copy is pure.

``` unison
> Scope.run do
    a = MutablePrimitiveArray.Nats.Scope.new 4
    noFail do MutablePrimitiveArray.write a 2 7
    elements a
> Scope.run do elements (MutablePrimitiveArray.Bits.Scope.new 3)
> Scope.run do elements (MutablePrimitiveArray.Ints.Scope.new 2)

main : '{IO, Exception} [Float]
main = do
  a = MutablePrimitiveArray.Floats.IO.new 3
  MutablePrimitiveArray.write a 0 1.5
  elements a
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + main : '{IO, Exception} [Float]

  Run `update` to apply these changes to your codebase.

    1 | > Scope.run do
          ⧩
          [0, 0, 7, 0]

    5 | > Scope.run do elements (MutablePrimitiveArray.Bits.Scope.new 3)
          ⧩
          [false, false, false]

    6 | > Scope.run do elements (MutablePrimitiveArray.Ints.Scope.new 2)
          ⧩
          [+0, +0]
```

``` ucm
scratch/main> run main

  [1.5, 0.0, 0.0]
```

### `new8`, `new16` and `new32`

``` 
MutablePrimitiveArray.Nats.IO.new8    : Nat ->{IO} MutablePrimitiveArray {IO} Nat
MutablePrimitiveArray.Nats.Scope.new8 : Nat ->{Scope s} MutablePrimitiveArray (Scope s) Nat
```

A new array of zeros with narrow storage. `Nats` and `Ints` have `new8`, `new16` and
`new32`; `Floats` has `new16` and `new32`; each is in `IO` and in `Scope`. The width is not
part of the array's type.

A read always gives a 64-bit value, and a write narrows its value to the array's width and
never fails because of the value. An `Int` or `Nat` write stores the low bits, and an `Int`
read sign-extends them. A `Float` write rounds once to the nearest value of the width, ties to
even: too large becomes an infinity, too small a subnormal or zero, and a NaN stays a NaN. The
16-bit format is IEEE binary16, whose largest finite value is 65,504.

``` unison
> Scope.run do
    a = MutablePrimitiveArray.Nats.Scope.new8 3
    noFail do
      MutablePrimitiveArray.write a 0 255
      MutablePrimitiveArray.write a 1 256
      MutablePrimitiveArray.write a 2 1000
    elements a
> Scope.run do
    a = MutablePrimitiveArray.Ints.Scope.new16 2
    noFail do
      MutablePrimitiveArray.write a 0 -5
      MutablePrimitiveArray.write a 1 +40000
    elements a
> Scope.run do
    a = MutablePrimitiveArray.Floats.Scope.new16 3
    noFail do
      MutablePrimitiveArray.write a 0 0.1
      MutablePrimitiveArray.write a 1 65504.0
      MutablePrimitiveArray.write a 2 70000.0
    elements a
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          [255, 0, 232]

    8 | > Scope.run do
          ⧩
          [-5, -25536]

    14 | > Scope.run do
           ⧩
           [9.99755859375e-2, 65504.0, Infinity]
```

### `elementBits`

``` 
PrimitiveArray.elementBits        : PrimitiveArray a -> Nat
MutablePrimitiveArray.elementBits : MutablePrimitiveArray g a -> Nat
```

The storage width of an array, in bits: 64, 32, 16 or 8, or 1 for `Bits`. Since the width is
not in the type, a function given a mutable array cannot assume that a value it writes reads
back unchanged; it can ask the width.

``` unison
> PrimitiveArray.elementBits (PrimitiveArray.Floats.fromList [1.0])
> PrimitiveArray.elementBits (PrimitiveArray.Bits.fromList [true])
> Scope.run do MutablePrimitiveArray.elementBits (MutablePrimitiveArray.Ints.Scope.new32 1)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > PrimitiveArray.elementBits (PrimitiveArray.Floats.fromList [1.0])
          ⧩
          64

    2 | > PrimitiveArray.elementBits (PrimitiveArray.Bits.fromList [true])
          ⧩
          1

    3 | > Scope.run do MutablePrimitiveArray.elementBits (MutablePrimitiveArray.Ints.Scope.new32 1)
          ⧩
          32
```

### `withElementBits`

``` 
PrimitiveArray.withElementBits : Nat -> PrimitiveArray a ->{Exception} PrimitiveArray a
```

The same elements at another width, each stored as a write would store it. It copies, unless
the array already has that width. It raises for a width the element type does not have. A
narrow array prints wrapped in the `withElementBits` that rebuilds it.

``` unison
> noFail do PrimitiveArray.withElementBits 8 (PrimitiveArray.Nats.fromList [1, 2, 300])
> noFail do PrimitiveArray.withElementBits 16 (PrimitiveArray.Floats.fromList [0.1, 1.0])
> try do PrimitiveArray.withElementBits 8 (PrimitiveArray.Floats.fromList [1.0])
> try do PrimitiveArray.withElementBits 8 (PrimitiveArray.Bits.fromList [true])
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > noFail do PrimitiveArray.withElementBits 8 (PrimitiveArray.Nats.fromList [1, 2, 300])
          ⧩
          withElementBits 8 (Nats.fromList [1, 2, 44])

    2 | > noFail do PrimitiveArray.withElementBits 16 (PrimitiveArray.Floats.fromList [0.1, 1.0])
          ⧩
          withElementBits
            16 (Floats.fromList [9.99755859375e-2, 1.0])

    3 | > try do PrimitiveArray.withElementBits 8 (PrimitiveArray.Floats.fromList [1.0])
          ⧩
          Left
            "PrimitiveArray.withElementBits: the elements can't be stored in that many bits"

    4 | > try do PrimitiveArray.withElementBits 8 (PrimitiveArray.Bits.fromList [true])
          ⧩
          Left
            "PrimitiveArray.withElementBits: the elements can't be stored in that many bits"
```

## Reading and writing

### `size`

``` 
PrimitiveArray.size        : PrimitiveArray a -> Nat
MutablePrimitiveArray.size : MutablePrimitiveArray g a -> Nat
```

The number of elements.

``` unison
> PrimitiveArray.size (PrimitiveArray.Bits.fromList [true, false, true])
> Scope.run do MutablePrimitiveArray.size (MutablePrimitiveArray.Floats.Scope.new 10)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > PrimitiveArray.size (PrimitiveArray.Bits.fromList [true, false, true])
          ⧩
          3

    2 | > Scope.run do MutablePrimitiveArray.size (MutablePrimitiveArray.Floats.Scope.new 10)
          ⧩
          10
```

### `read`

``` 
PrimitiveArray.read        : PrimitiveArray a -> Nat ->{Exception} a
MutablePrimitiveArray.read : MutablePrimitiveArray g a -> Nat ->{g, Exception} a
```

The element at an index. An index out of range raises.

``` unison
> noFail do PrimitiveArray.read (PrimitiveArray.Nats.fromList [10, 20, 30]) 1
> try do PrimitiveArray.read (PrimitiveArray.Nats.fromList [10, 20, 30]) 3
> Scope.run do
    a = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Ints.fromList [-1, -2])
    try do MutablePrimitiveArray.read a 1
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > noFail do PrimitiveArray.read (PrimitiveArray.Nats.fromList [10, 20, 30]) 1
          ⧩
          20

    2 | > try do PrimitiveArray.read (PrimitiveArray.Nats.fromList [10, 20, 30]) 3
          ⧩
          Left "PrimitiveArray.read: array index out of bounds"

    3 | > Scope.run do
          ⧩
          Right -2
```

### `write`

``` 
MutablePrimitiveArray.write : MutablePrimitiveArray g a -> Nat -> a ->{g, Exception} ()
```

Sets the element at an index. An index out of range raises; the value never does (see
[`new8`](#new8-new16-and-new32) for how a narrow array stores it).

``` unison
> Scope.run do
    a = MutablePrimitiveArray.Bits.Scope.new 4
    noFail do MutablePrimitiveArray.write a 3 true
    elements a
> Scope.run do
    a = MutablePrimitiveArray.Nats.Scope.new 2
    try do MutablePrimitiveArray.write a 2 1
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          [false, false, false, true]

    5 | > Scope.run do
          ⧩
          Left
            "MutablePrimitiveArray.write: array index out of bounds"
```

### `toList`

``` 
PrimitiveArray.toList : PrimitiveArray a -> [a]
```

The elements, in order.

``` unison
> PrimitiveArray.toList (PrimitiveArray.Floats.fromList [3.0, 1.0])
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > PrimitiveArray.toList (PrimitiveArray.Floats.fromList [3.0, 1.0])
          ⧩
          [3.0, 1.0]
```

### `freeze` and `thaw`

``` 
MutablePrimitiveArray.freeze     : MutablePrimitiveArray g a ->{g} PrimitiveArray a
MutablePrimitiveArray.IO.thaw    : PrimitiveArray a ->{IO} MutablePrimitiveArray {IO} a
MutablePrimitiveArray.Scope.thaw : PrimitiveArray a ->{Scope s} MutablePrimitiveArray (Scope s) a
```

`freeze` is an immutable copy of a mutable array, and `thaw` a mutable copy of an immutable
one. Both keep the storage width. A write after `freeze`, or to the result of `thaw`, changes
only the mutable array.

``` unison
> Scope.run do
    a = MutablePrimitiveArray.Nats.Scope.new 2
    frozen = MutablePrimitiveArray.freeze a
    noFail do MutablePrimitiveArray.write a 0 5
    (PrimitiveArray.toList frozen, elements a)
> Scope.run do
    original = PrimitiveArray.Nats.fromList [1, 2]
    a = MutablePrimitiveArray.Scope.thaw original
    noFail do MutablePrimitiveArray.write a 0 9
    (PrimitiveArray.toList original, elements a)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          ([0, 0], [5, 0])

    6 | > Scope.run do
          ⧩
          ([1, 2], [9, 2])
```

### `unsafeFreeze` and `unsafeThaw`

``` 
MutablePrimitiveArray.unsafeFreeze     : MutablePrimitiveArray g a ->{g} PrimitiveArray a
MutablePrimitiveArray.IO.unsafeThaw    : PrimitiveArray a ->{IO} MutablePrimitiveArray {IO} a
MutablePrimitiveArray.Scope.unsafeThaw : PrimitiveArray a ->{Scope s} MutablePrimitiveArray (Scope s) a
```

The same bytes, as the other kind of array, without a copy. Nothing checks them: a write to
the array after `unsafeFreeze`, or to the result of `unsafeThaw`, changes the immutable array.
Use them where the mutable array is no longer written: to return an array a computation has
filled, or to give an immutable array to an operation that reads only.

``` unison
> Scope.run do
    a = MutablePrimitiveArray.Nats.Scope.new 2
    shared = MutablePrimitiveArray.unsafeFreeze a
    noFail do MutablePrimitiveArray.write a 0 5
    PrimitiveArray.toList shared
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          [5, 0]
```

## Copying and filling

The bulk operations from here on share the conventions given under
[Rules for bulk operations](README.md#rules-for-bulk-operations) in the README: each array
argument is followed by an offset, one length covers them all, the destination comes first,
and every check happens before any write.

### `copyTo`

``` 
MutablePrimitiveArray.copyTo :
  MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat ->{g, Exception} ()
```

`copyTo dst dOff src sOff len` copies `len` elements of `src` from `sOff` to `dst` at `dOff`.
Unlike the other bulk operations, any overlap is allowed, as for `memmove`. Between arrays of
different widths, each element is converted as a write would convert it.

``` unison
> Scope.run do
    a = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList [1, 2, 3, 4, 5])
    noFail do MutablePrimitiveArray.copyTo a 1 a 0 4
    elements a
> Scope.run do
    narrow = MutablePrimitiveArray.Nats.Scope.new8 2
    wide = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList [255, 256])
    noFail do MutablePrimitiveArray.copyTo narrow 0 wide 0 2
    elements narrow
> Scope.run do
    a = MutablePrimitiveArray.Nats.Scope.new 3
    try do MutablePrimitiveArray.copyTo a 2 a 0 2
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          [1, 1, 2, 3, 4]

    5 | > Scope.run do
          ⧩
          [255, 0]

    10 | > Scope.run do
           ⧩
           Left
             "MutablePrimitiveArray.copyTo: array index out of bounds"
```

### `fill`

``` 
MutablePrimitiveArray.fill : MutablePrimitiveArray g a -> Nat -> Nat -> a ->{g, Exception} ()
```

`fill dst dOff len x` sets `len` elements from `dOff` to `x`.

``` unison
> Scope.run do
    a = MutablePrimitiveArray.Floats.Scope.new 5
    noFail do MutablePrimitiveArray.fill a 1 3 2.5
    elements a
> Scope.run do
    a = MutablePrimitiveArray.Bits.Scope.new 70
    noFail do MutablePrimitiveArray.fill a 3 65 true
    noFail do MutablePrimitiveArray.Bits.count a 0 70
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          [0.0, 2.5, 2.5, 2.5, 0.0]

    5 | > Scope.run do
          ⧩
          65
```

### `Nats.range`

``` 
MutablePrimitiveArray.Nats.range :
  MutablePrimitiveArray g Nat -> Nat -> Nat -> Nat -> Nat ->{g, Exception} ()
```

`range dst dOff start step len` writes `dst[dOff + i] = start + i * step` for each `i` below
`len`, wrapping on overflow.

``` unison
> Scope.run do
    a = MutablePrimitiveArray.Nats.Scope.new 5
    noFail do MutablePrimitiveArray.Nats.range a 0 10 3 5
    elements a
> Scope.run do
    a = MutablePrimitiveArray.Nats.Scope.new 2
    noFail do MutablePrimitiveArray.Nats.range a 0 18446744073709551615 1 2
    elements a
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          [10, 13, 16, 19, 22]

    5 | > Scope.run do
          ⧩
          [18446744073709551615, 0]
```

## Selecting and gathering

### `compress`

``` 
MutablePrimitiveArray.compress :
  MutablePrimitiveArray g a -> Nat
  -> MutablePrimitiveArray g Boolean -> Nat
  -> MutablePrimitiveArray g a -> Nat
  -> Nat ->{g, Exception} Nat
```

`compress dst dOff mask mOff src sOff len` writes, in order, the elements of `src` whose bit
in `mask` is true, and gives how many it wrote. The destination needs room for `len`
elements, whatever the mask; [`Bits.count`](#bitscount) gives the exact number first. It may
work exactly in place (`dst` and `src` the same slice); the mask must not overlap the
destination.

``` unison
> Scope.run do
    xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Floats.fromList [1.0, 2.0, 3.0, 4.0])
    mask = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Bits.fromList [true, false, false, true])
    n = noFail do MutablePrimitiveArray.compress xs 0 mask 0 xs 0 4
    (n, elements xs)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          (2, [1.0, 4.0, 3.0, 4.0])
```

### `Bits.count`

``` 
MutablePrimitiveArray.Bits.count : MutablePrimitiveArray g Boolean -> Nat -> Nat ->{g, Exception} Nat
```

`count mask mOff len` is how many of the `len` bits from `mOff` are true. A `Bits` offset
counts bits.

``` unison
> Scope.run do
    mask = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Bits.fromList [true, true, false, true])
    (noFail do MutablePrimitiveArray.Bits.count mask 0 4, noFail do MutablePrimitiveArray.Bits.count mask 1 2)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          (3, 1)
```

### `Bits.indices`

``` 
MutablePrimitiveArray.Bits.indices :
  MutablePrimitiveArray g Nat -> Nat -> MutablePrimitiveArray g Boolean -> Nat -> Nat ->{g, Exception} Nat
```

`indices dst dOff mask mOff len` writes, in order, the positions of the true bits, relative to
`mOff`, and gives how many it wrote. Like `compress`, it needs room for `len` elements.

``` unison
> Scope.run do
    mask = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Bits.fromList [false, true, true, false, true])
    dst = MutablePrimitiveArray.Nats.Scope.new 4
    n = noFail do MutablePrimitiveArray.Bits.indices dst 0 mask 1 4
    (n, elements dst)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          (3, [0, 1, 3, 0])
```

### `gather`

``` 
MutablePrimitiveArray.gather :
  MutablePrimitiveArray g a -> Nat
  -> MutablePrimitiveArray g a -> Nat -> Nat
  -> MutablePrimitiveArray g Nat -> Nat
  -> Nat ->{g, Exception} ()
```

`gather dst dOff src sOff sLen index iOff len` writes `dst[dOff + i] = src[sOff + index[iOff + i]]`
for each `i` below `len`. Each index is relative to the source slice of `sLen` elements; if any
index is not less than `sLen`, it raises before writing anything. The destination must not
overlap the source, and may be exactly the index range.

``` unison
> Scope.run do
    src = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Floats.fromList [10.0, 20.0, 30.0])
    index = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList [2, 0, 2, 1])
    dst = MutablePrimitiveArray.Floats.Scope.new 4
    noFail do MutablePrimitiveArray.gather dst 0 src 0 3 index 0 4
    elements dst
> Scope.run do
    src = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList [10, 20, 30])
    index = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList [0, 2])
    dst = MutablePrimitiveArray.Nats.Scope.new 2
    (try do MutablePrimitiveArray.gather dst 0 src 0 2 index 0 2, elements dst)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          [30.0, 10.0, 30.0, 20.0]

    7 | > Scope.run do
          ⧩
          ( Left
              "MutablePrimitiveArray.gather: array index out of bounds"
          , [0, 0]
          )
```

### `gatherOr`

``` 
MutablePrimitiveArray.gatherOr :
  a -> MutablePrimitiveArray g a -> Nat
  -> MutablePrimitiveArray g a -> Nat -> Nat
  -> MutablePrimitiveArray g Nat -> Nat
  -> Nat ->{g, Exception} ()
```

As [`gather`](#gather), but it writes the default, the first argument, for an index out of
range, and never raises because of one.

``` unison
> Scope.run do
    src = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList [10, 20, 30])
    index = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList [0, 2, 1])
    dst = MutablePrimitiveArray.Nats.Scope.new 3
    noFail do MutablePrimitiveArray.gatherOr 0 dst 0 src 0 2 index 0 3
    elements dst
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          [10, 0, 20]
```

## Sorting and searching

Each of these exists for `Floats`, `Ints`, `Nats` and `Bits`.

  - **Stable.** Equal elements keep their index order, ascending and descending alike, so
    descending is not the reverse of ascending.
  - **The float order** is the same on every machine: `-0.0` sorts before `+0.0`; every NaN is
    equal to every other NaN and greater than infinity. NaNs therefore come last ascending and
    first descending, in their original order.
  - **`Bits`:** `false` sorts before `true`.

### `sort` and `sort.descending`

``` 
MutablePrimitiveArray.Floats.sort            : MutablePrimitiveArray g Float -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat ->{g, Exception} ()
MutablePrimitiveArray.Floats.sort.descending : MutablePrimitiveArray g Float -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat ->{g, Exception} ()
```

`sort dst dOff src sOff len` writes the `len` elements of `src` from `sOff`, sorted, to `dst`
at `dOff`. It may work exactly in place. On an Apple M6, a sort of 64-bit elements takes about 4
to 9 ns an element (benchmark runs are in [../Loop/benchmarks/](../Loop/benchmarks/)).

``` unison
> Scope.run do
    xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Floats.fromList [3.0, Float.fromRepresentation 9221120237041090560, -0.0, 1.0, 0.0, -2.0])
    noFail do MutablePrimitiveArray.Floats.sort xs 0 xs 0 6
    elements xs
> Scope.run do
    xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Ints.fromList [+3, -1, +2])
    dst = MutablePrimitiveArray.Ints.Scope.new 3
    noFail do MutablePrimitiveArray.Ints.sort.descending dst 0 xs 0 3
    elements dst
> Scope.run do
    xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Bits.fromList [true, false, true, false])
    noFail do MutablePrimitiveArray.Bits.sort xs 0 xs 0 4
    elements xs
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          [-2.0, -0.0, 0.0, 1.0, 3.0, NaN]

    5 | > Scope.run do
          ⧩
          [+3, +2, -1]

    10 | > Scope.run do
           ⧩
           [false, false, true, true]
```

### `sort.indices` and `sort.descending.indices`

``` 
MutablePrimitiveArray.Floats.sort.indices            : MutablePrimitiveArray g Nat -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat ->{g, Exception} ()
MutablePrimitiveArray.Floats.sort.descending.indices : MutablePrimitiveArray g Nat -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat ->{g, Exception} ()
```

`sort.indices dst dOff src sOff len` writes, for each rank `r`, the index (relative to `sOff`)
of the element of rank `r` in the stable sort. The destination holds `Nat`s. Gathering `src`
through these indices gives the sort itself, and the same indices can reorder other arrays
that go with `src`. Ties keep their index order, so descending is not ascending reversed.

``` unison
> Scope.run do
    xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList [30, 10, 20, 10])
    ascending = MutablePrimitiveArray.Nats.Scope.new 4
    descending = MutablePrimitiveArray.Nats.Scope.new 4
    noFail do
      MutablePrimitiveArray.Nats.sort.indices ascending 0 xs 0 4
      MutablePrimitiveArray.Nats.sort.descending.indices descending 0 xs 0 4
    (elements ascending, elements descending)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          ([1, 3, 2, 0], [0, 2, 1, 3])
```

A sort by several keys is a sort by the last key, then a stable sort of the next key gathered
through those indices, and so on. Here, people sorted by age, and by name within an age:

``` unison
> Scope.run do
    use MutablePrimitiveArray gather
    -- names are numbered in alphabetical order
    names = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList [2, 0, 1, 3])
    ages = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList [40, 30, 40, 30])
    byName = MutablePrimitiveArray.Nats.Scope.new 4
    agesByName = MutablePrimitiveArray.Nats.Scope.new 4
    order = MutablePrimitiveArray.Nats.Scope.new 4
    result = MutablePrimitiveArray.Nats.Scope.new 4
    noFail do
      MutablePrimitiveArray.Nats.sort.indices byName 0 names 0 4
      gather agesByName 0 ages 0 4 byName 0 4
      MutablePrimitiveArray.Nats.sort.indices order 0 agesByName 0 4
      gather result 0 byName 0 4 order 0 4
    elements result
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          [1, 3, 2, 0]
```

### `min.index` and `max.index`

``` 
MutablePrimitiveArray.Floats.min.index : MutablePrimitiveArray g Float -> Nat -> Nat ->{g, Exception} Nat
MutablePrimitiveArray.Floats.max.index : MutablePrimitiveArray g Float -> Nat -> Nat ->{g, Exception} Nat
```

`min.index src sOff len` is the first index of the ascending sort, which is the index of the
first smallest element, and `max.index` is the first index of the descending sort. Both are
relative to `sOff`, and both raise when `len` is 0. By the float order, `max.index` of an array
with a NaN is the first NaN's index.

``` unison
> Scope.run do
    xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Floats.fromList [2.0, -1.0, 5.0, -1.0, 5.0])
    noFail do (MutablePrimitiveArray.Floats.min.index xs 0 5, MutablePrimitiveArray.Floats.max.index xs 0 5)
> Scope.run do
    xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Floats.fromList [1.0, Float.fromRepresentation 9221120237041090560])
    noFail do MutablePrimitiveArray.Floats.max.index xs 0 2
> Scope.run do
    xs = MutablePrimitiveArray.Nats.Scope.new 3
    try do MutablePrimitiveArray.Nats.min.index xs 0 0
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          (1, 2)

    4 | > Scope.run do
          ⧩
          1

    7 | > Scope.run do
          ⧩
          Left
            "MutablePrimitiveArray.Nats.min.index: array index out of bounds"
```

### `smallest.indices` and `largest.indices`

``` 
MutablePrimitiveArray.Floats.smallest.indices : Nat -> MutablePrimitiveArray g Nat -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat ->{g, Exception} ()
MutablePrimitiveArray.Floats.largest.indices  : Nat -> MutablePrimitiveArray g Nat -> Nat -> MutablePrimitiveArray g Float -> Nat -> Nat ->{g, Exception} ()
```

`smallest.indices k dst dOff src sOff len` writes the first `k` entries of `sort.indices`, and
`largest.indices` the first `k` of `sort.descending.indices`, with ties in index order as
there. It raises if `k` is more than `len`.

``` unison
> Scope.run do
    xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Ints.fromList [+5, -3, +8, -3, +1])
    lows = MutablePrimitiveArray.Nats.Scope.new 3
    highs = MutablePrimitiveArray.Nats.Scope.new 2
    noFail do
      MutablePrimitiveArray.Ints.smallest.indices 3 lows 0 xs 0 5
      MutablePrimitiveArray.Ints.largest.indices 2 highs 0 xs 0 5
    (elements lows, elements highs)
> Scope.run do
    xs = MutablePrimitiveArray.Ints.Scope.new 2
    dst = MutablePrimitiveArray.Nats.Scope.new 3
    try do MutablePrimitiveArray.Ints.smallest.indices 3 dst 0 xs 0 2
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          ([1, 3, 4], [2, 0])

    9 | > Scope.run do
          ⧩
          Left
            "MutablePrimitiveArray.Ints.smallest.indices: array index out of bounds"
```

### `search.indices`

``` 
MutablePrimitiveArray.Floats.search.indices :
  MutablePrimitiveArray g Nat -> Nat
  -> MutablePrimitiveArray g Float -> Nat -> Nat
  -> MutablePrimitiveArray g Float -> Nat
  -> Nat ->{g, Exception} ()
```

`search.indices dst dOff sorted sOff sLen queries qOff len` writes, for each of the `len`
queries, its insertion position in the `sLen` elements of `sorted` from `sOff`: on sorted
input, the first position whose element is not less than the query, in the sort's order. The
destination must not overlap `sorted`.

Precisely, for each query `q`: `lo` starts at 0 and `n` at `sLen`; while `n > 0`, with
`h = n / 2`, if `sorted[sOff + lo + h] < q` then `lo = lo + h + 1` and `n = n - h - 1`, else
`n = h`. The result is `lo`. That defines the result on any input, sorted or not.

``` unison
> Scope.run do
    sorted = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Floats.fromList [1.0, 2.0, 2.0, 5.0])
    queries = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Floats.fromList [0.0, 2.0, 3.0, 9.0])
    dst = MutablePrimitiveArray.Nats.Scope.new 4
    noFail do MutablePrimitiveArray.Floats.search.indices dst 0 sorted 0 4 queries 0 4
    elements dst
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          [0, 1, 3, 4]
```

## Arithmetic

### `Floats.matrixMultiply`

``` 
MutablePrimitiveArray.Floats.matrixMultiply :
  MutablePrimitiveArray g Float -> Nat
  -> MutablePrimitiveArray g Float -> Nat
  -> MutablePrimitiveArray g Float -> Nat
  -> Nat -> Nat -> Nat ->{g, Exception} ()
```

`matrixMultiply c cOff a aOff b bOff m k n` writes `c = a · b`, where `a` is `m` by `k`, `b`
is `k` by `n` and `c` is `m` by `n`, each stored row after row from its offset. `c` must not
overlap `a` or `b`; `a` and `b` may be the same. A dimension of 0 is allowed.

It uses the machine's BLAS library when it finds one (see the
[README](README.md#matrixmultiply-and-blas)), whose order of addition is its own: a program that
needs the same bits on every machine writes the sum with `Loop` instead. The example's values
are exact in any order.

On an Apple M6, a product takes about 0.003 to 0.01 ns a multiply-add with Accelerate, and 0.05
to 0.08 ns without a library.

``` unison
> Scope.run do
    -- 2 by 3, times 3 by 2
    a = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Floats.fromList [1.0, 2.0, 3.0, 4.0, 5.0, 6.0])
    b = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Floats.fromList [1.0, 0.0, 0.0, 1.0, 1.0, 1.0])
    c = MutablePrimitiveArray.Floats.Scope.new 4
    noFail do MutablePrimitiveArray.Floats.matrixMultiply c 0 a 0 b 0 2 3 2
    elements c
> Scope.run do
    a = MutablePrimitiveArray.Floats.Scope.new 4
    try do MutablePrimitiveArray.Floats.matrixMultiply a 0 a 0 a 0 2 2 2
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          [4.0, 5.0, 10.0, 11.0]

    8 | > Scope.run do
          ⧩
          Left
            "MutablePrimitiveArray.Floats.matrixMultiply: the destination partly overlaps an input"
```

### `Float.mulAdd`

``` 
Float.mulAdd : Float -> Float -> Float -> Float
```

`mulAdd a b c` is `a * b + c` with one rounding, the same bits on every machine. Nothing else
fuses a multiply and an add: `a * b + c` written out rounds twice.

``` unison
use Float * +

-- 0.1 * 10.0 rounds to exactly 1.0, so the separate version loses the difference
> (Float.mulAdd 0.1 10.0 -1.0, 0.1 * 10.0 + -1.0)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    4 | > (Float.mulAdd 0.1 10.0 -1.0, 0.1 * 10.0 + -1.0)
          ⧩
          (5.551115123125783e-17, 0.0)
```

### `Float.round32` and `Float.round16`

``` 
Float.round32 : Float -> Float
Float.round16 : Float -> Float
```

The `Float` nearest the argument that 32 or 16 bits hold: what a write to an array of that
width stores, and a read gives back. A `Float` is 64 bits whatever array it came from, so
`x * 3.0 + 1.0` over 32-bit floats is computed in 64 bits and rounded once at the store;
rounding after each operation, as in `Float.round32 (Float.round32 (x * 3.0) + 1.0)`, is exactly
32-bit arithmetic.

``` unison
> (Float.round32 0.1, Float.round16 0.1, Float.round16 70000.0)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > (Float.round32 0.1, Float.round16 0.1, Float.round16 70000.0)
          ⧩
          (0.10000000149011612, 9.99755859375e-2, Infinity)
```

## Conversions

### `toRepresentation` and `fromRepresentation`

``` 
PrimitiveArray.Floats.toRepresentation          : PrimitiveArray Float -> PrimitiveArray Nat
PrimitiveArray.Ints.toRepresentation            : PrimitiveArray Int -> PrimitiveArray Nat
PrimitiveArray.Floats.fromRepresentation        : PrimitiveArray Nat ->{Exception} PrimitiveArray Float
PrimitiveArray.Ints.fromRepresentation          : PrimitiveArray Nat -> PrimitiveArray Int
MutablePrimitiveArray.Floats.fromRepresentation : MutablePrimitiveArray g Nat ->{Exception} MutablePrimitiveArray g Float
MutablePrimitiveArray.Ints.fromRepresentation   : MutablePrimitiveArray g Nat -> MutablePrimitiveArray g Int
```

The same bytes as another element type of the same width, shared, not copied. A float's
representation is its IEEE bits; an `Int`'s is its two's complement, so a 16-bit `Nat` of all
ones is the 16-bit `Int` -1. `Floats.fromRepresentation` raises for 8-bit `Nat`s, since there
are no 8-bit floats. There are no mutable `toRepresentation`s: to write floats into bytes, view
the `Nat` array over them with `fromRepresentation` and write through the result.

``` unison
> PrimitiveArray.Floats.toRepresentation (PrimitiveArray.Floats.fromList [1.0, -0.0])
> PrimitiveArray.Ints.fromRepresentation (noFail do PrimitiveArray.withElementBits 16 (PrimitiveArray.Nats.fromList [65535, 1]))
> try do PrimitiveArray.Floats.fromRepresentation (noFail do PrimitiveArray.withElementBits 8 (PrimitiveArray.Nats.fromList [1]))
> Scope.run do
    bits = MutablePrimitiveArray.Nats.Scope.new 2
    floats = noFail do MutablePrimitiveArray.Floats.fromRepresentation bits
    noFail do MutablePrimitiveArray.write floats 1 1.0
    elements bits
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > PrimitiveArray.Floats.toRepresentation (PrimitiveArray.Floats.fromList [1.0, -0.0])
          ⧩
          Nats.fromList
            [4607182418800017408, 9223372036854775808]

    2 | > PrimitiveArray.Ints.fromRepresentation (noFail do PrimitiveArray.withElementBits 16 (PrimitiveArray.Nats.fromList [65535, 1]))
          ⧩
          withElementBits 16 (Ints.fromList [-1, +1])

    3 | > try do PrimitiveArray.Floats.fromRepresentation (noFail do PrimitiveArray.withElementBits 8 (PrimitiveArray.Nats.fromList [1]))
          ⧩
          Left
            "PrimitiveArray.Floats.fromRepresentation: there are no 8-bit Floats"

    4 | > Scope.run do
          ⧩
          [0, 4607182418800017408]
```

### `fromByteArray` and `toByteArray`

``` 
PrimitiveArray.Nats.fromByteArray   : Nat -> ImmutableByteArray ->{Exception} PrimitiveArray Nat
PrimitiveArray.Ints.fromByteArray   : Nat -> ImmutableByteArray ->{Exception} PrimitiveArray Int
PrimitiveArray.Floats.fromByteArray : Nat -> ImmutableByteArray ->{Exception} PrimitiveArray Float
PrimitiveArray.toByteArray          : PrimitiveArray a -> ImmutableByteArray
```

`fromByteArray bits bytes` reads the bytes as little-endian elements of `bits` bits. It shares a
pinned byte array and copies any other. It raises for a width the type does not have, or a
length that is not a multiple of the element size. `toByteArray` copies the elements' bytes
out, little-endian.

``` unison
> noFail do PrimitiveArray.Nats.fromByteArray 16 (ImmutableByteArray.fromBytes 0xs01000201)
> noFail do PrimitiveArray.Ints.fromByteArray 8 (ImmutableByteArray.fromBytes 0xsff7f)
> try do PrimitiveArray.Nats.fromByteArray 16 (ImmutableByteArray.fromBytes 0xs010203)
-- the bytes of two 16-bit Nats, read back one byte at a time
> noFail do PrimitiveArray.Nats.fromByteArray 8 (PrimitiveArray.toByteArray (noFail do PrimitiveArray.withElementBits 16 (PrimitiveArray.Nats.fromList [1, 258])))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > noFail do PrimitiveArray.Nats.fromByteArray 16 (ImmutableByteArray.fromBytes 0xs01000201)
          ⧩
          withElementBits 16 (Nats.fromList [1, 258])

    2 | > noFail do PrimitiveArray.Ints.fromByteArray 8 (ImmutableByteArray.fromBytes 0xsff7f)
          ⧩
          withElementBits 8 (Ints.fromList [-1, +127])

    3 | > try do PrimitiveArray.Nats.fromByteArray 16 (ImmutableByteArray.fromBytes 0xs010203)
          ⧩
          Left
            "PrimitiveArray.Nats.fromByteArray: the length isn't a multiple of the element's bytes"

    5 | > noFail do PrimitiveArray.Nats.fromByteArray 8 (PrimitiveArray.toByteArray (noFail do PrimitiveArray.withElementBits 16 (PrimitiveArray.Nats.fromList [1, 258])))
          ⧩
          withElementBits 8 (Nats.fromList [1, 0, 2, 1])
```

### `fromBytes64be` and `fromNats64be`

``` 
PrimitiveArray.Nats.fromBytes64be : Bytes ->{Exception} PrimitiveArray Nat
PrimitiveArray.Nats.fromBytes64le : Bytes ->{Exception} PrimitiveArray Nat
Bytes.fromNats64be                : PrimitiveArray Nat -> Bytes
Bytes.fromNats64le                : PrimitiveArray Nat -> Bytes
```

Conversions between `Bytes` and 64-bit `Nat`s, 8 bytes to each, in either byte order. They
copy. `fromBytes64be` and `fromBytes64le` raise unless the length is a multiple of 8.
`fromNats64be` and `fromNats64le` work on the values, whatever the storage width.

``` unison
> noFail do PrimitiveArray.Nats.fromBytes64be 0xs00000000000001000000000000000002
> noFail do PrimitiveArray.Nats.fromBytes64le 0xs0001000000000000
> try do PrimitiveArray.Nats.fromBytes64be 0xs0102
> Bytes.fromNats64be (noFail do PrimitiveArray.withElementBits 8 (PrimitiveArray.Nats.fromList [1, 2]))
> Bytes.fromNats64le (PrimitiveArray.Nats.fromList [1])
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > noFail do PrimitiveArray.Nats.fromBytes64be 0xs00000000000001000000000000000002
          ⧩
          Nats.fromList [256, 2]

    2 | > noFail do PrimitiveArray.Nats.fromBytes64le 0xs0001000000000000
          ⧩
          Nats.fromList [256]

    3 | > try do PrimitiveArray.Nats.fromBytes64be 0xs0102
          ⧩
          Left
            "PrimitiveArray.Nats.fromBytes64be: the length isn't a multiple of 8"

    4 | > Bytes.fromNats64be (noFail do PrimitiveArray.withElementBits 8 (PrimitiveArray.Nats.fromList [1, 2]))
          ⧩
          0xs00000000000000010000000000000002

    5 | > Bytes.fromNats64le (PrimitiveArray.Nats.fromList [1])
          ⧩
          0xs0100000000000000
```

## Arrays over borrowed bytes

An array can be a *view* of bytes that another value owns: a pinned buffer, a mapped file, or
memory from C. A write through the view changes the owner's bytes, and a write to the owner
shows through the view. A view keeps its owner alive. The README's section on
[borrowed bytes](README.md#arrays-over-borrowed-bytes) gives the rules.

### `fromPinnedByteArray`

``` 
MutablePrimitiveArray.Nats.fromPinnedByteArray8  : PinnedByteArray g -> Nat -> Nat ->{Exception} MutablePrimitiveArray g Nat
MutablePrimitiveArray.Nats.fromPinnedByteArray16 : PinnedByteArray g -> Nat -> Nat ->{Exception} MutablePrimitiveArray g Nat
MutablePrimitiveArray.Nats.fromPinnedByteArray32 : PinnedByteArray g -> Nat -> Nat ->{Exception} MutablePrimitiveArray g Nat
MutablePrimitiveArray.Nats.fromPinnedByteArray   : PinnedByteArray g -> Nat -> Nat ->{Exception} MutablePrimitiveArray g Nat
PinnedByteArray.size                             : PinnedByteArray g -> Nat
```

`fromPinnedByteArray16 buf offset count` is `count` 16-bit `Nat`s starting `offset` bytes into
the buffer, sharing the buffer's bytes; `fromPinnedByteArray` is 64-bit. The bytes are read in
the machine's byte order, which is little-endian on x86-64 and arm64: a view doesn't copy, so
it can't swap. Data in the other byte order needs its bytes swapped (a loop of shifts and masks
over the `Nat` array) before it is converted with `fromRepresentation`. It raises
if the range runs past the buffer, or the offset is not a multiple of the element size. The
array has the buffer's region, so an array over a `Scope.pinnedByteArray` cannot escape its
scope. To read other types, convert with [`fromRepresentation`](#torepresentation-and-fromrepresentation).
`PinnedByteArray.size` is a buffer's size in bytes.

``` unison
> Scope.run do
    buf = Scope.pinnedByteArray 8
    bytes = PinnedByteArray.cast buf
    words = noFail do MutablePrimitiveArray.Nats.fromPinnedByteArray16 buf 2 3
    noFail do MutablePrimitiveArray.write words 0 513
    noFail do MutableByteArray.write8 bytes 7 1
    (PinnedByteArray.size buf, elements words, noFail do MutableByteArray.read8 bytes 2)
> Scope.run do
    buf = Scope.pinnedByteArray 8
    (try do MutablePrimitiveArray.size (MutablePrimitiveArray.Nats.fromPinnedByteArray32 buf 4 2),
     try do MutablePrimitiveArray.size (MutablePrimitiveArray.Nats.fromPinnedByteArray32 buf 2 1))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          (8, [513, 0, 256], 1)

    8 | > Scope.run do
          ⧩
          ( Left
              "MutablePrimitiveArray.Nats.fromPinnedByteArray32: the elements run past the end of the buffer"
          , Left
              "MutablePrimitiveArray.Nats.fromPinnedByteArray32: the offset isn't a multiple of the element's size"
          )
```

### Memory-mapped files

``` 
IO.mmap.read          : Text ->{IO, Exception} PinnedByteArray {IO}
IO.mmap.write         : Text ->{IO, Exception} PinnedByteArray {IO}
IO.mmap.create        : Text -> Nat ->{IO, Exception} PinnedByteArray {IO}
PinnedByteArray.flush : PinnedByteArray g ->{IO, Exception} ()
```

  - `IO.mmap.read path` maps the whole file privately. Pages are read as they are touched, and
    writes to the buffer stay in the process.
  - `IO.mmap.write path` maps the whole file so that writes go to the file.
  - `IO.mmap.create path size` sets the file's size, creating it if needed, then maps it as
    `write` does.
  - `PinnedByteArray.flush buf` returns once writes have reached the file. It does nothing for a
    buffer that is not a mapped file.

An empty file maps to a buffer of no bytes, and a missing file raises. There is no unmap: a
mapping is released when nothing refers to the buffer or to an array over it.

This writes the squares of 0 to 7 to a new file as 32-bit `Nat`s, reads them back through a
private mapping, writes to that mapping, and reads the file again:

``` unison
main : '{IO, Exception} ([Nat], [Nat], [Nat], Nat, Boolean)
main = do
  use Nat *
  squaresFile dir =
    path = dir ++ "/squares"
    created = IO.mmap.create path 32
    squares = MutablePrimitiveArray.Nats.fromPinnedByteArray32 created 0 8
    _ = Loop.Sink.run (Loop.Sink.into squares 0
          (Loop.map (i -> i * i) (Loop.expand (Loop.scalar 8))))
    PinnedByteArray.flush created
    private = MutablePrimitiveArray.Nats.fromPinnedByteArray32 (IO.mmap.read path) 0 8
    before = elements private
    MutablePrimitiveArray.write private 0 99
    shared = MutablePrimitiveArray.Nats.fromPinnedByteArray32 (IO.mmap.write path) 0 8
    afterPrivateWrite = elements shared
    MutablePrimitiveArray.write shared 1 42
    afterWrite = elements (MutablePrimitiveArray.Nats.fromPinnedByteArray32 (IO.mmap.read path) 0 8)
    empty = PinnedByteArray.size (IO.mmap.create (dir ++ "/empty") 0)
    missingRaises = match try do IO.mmap.read (dir ++ "/missing") with
      Left _ -> true
      Right _ -> false
    (before, afterPrivateWrite, afterWrite, empty, missingRaises)
  withTempDirectory squaresFile
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + main : '{IO, Exception} ([Nat], [Nat], [Nat], Nat, Boolean)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run main

  ( [0, 1, 4, 9, 16, 25, 36, 49]
  , [0, 1, 4, 9, 16, 25, 36, 49]
  , [0, 42, 4, 9, 16, 25, 36, 49]
  , 0
  , true
  )
```

### Memory shared with C

``` 
PinnedByteArray.fromForeignPtr : ForeignPtr a -> Nat ->{IO} PinnedByteArray {IO}
MutablePrimitiveArray.contents : MutablePrimitiveArray g a -> Ptr Nat8
```

`fromForeignPtr p n` is the `n` bytes at `p`, as a buffer that shares them. The buffer keeps
the `ForeignPtr` alive, so its finalizer runs only when nothing refers to either.
`contents` is the address of an array's first element, to hand to C. It is valid only while
the array is alive, so a use of it goes under `IO.keepAlive`.

``` unison
main : '{IO, Exception} (Nat, Nat)
main = do
  memory = FFI.ForeignPtr.Nat.allocate 4
  fromC = MutablePrimitiveArray.Nats.fromPinnedByteArray (PinnedByteArray.fromForeignPtr memory 32) 0 4
  MutablePrimitiveArray.write fromC 2 99
  seenByC = IO.keepAlive memory do
    FFI.Ptr.Nat.getAt (FFI.ForeignPtr.unsafeContents memory) 2
  a = MutablePrimitiveArray.Nats.IO.new 4
  MutablePrimitiveArray.write a 1 7
  seenThroughContents = IO.keepAlive a do
    FFI.Ptr.Nat.getAt (FFI.Ptr.cast (MutablePrimitiveArray.contents a)) 1
  (seenByC, seenThroughContents)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + main : '{IO, Exception} (Nat, Nat)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run main

  (99, 7)
```
