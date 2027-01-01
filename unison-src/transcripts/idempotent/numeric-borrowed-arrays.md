# Arrays over borrowed bytes

An array can be a view of bytes that something else owns: a pinned buffer, a memory-mapped
file, or memory from C (`unison-runtime/src/Unison/Runtime/PrimitiveArray/README.md`). Writes through the array
change those bytes, and changes to those bytes show through the array. The array keeps what
it borrows from alive.

Borrowed bytes are read first as Nats of a width, little-endian:
`MutablePrimitiveArray.Nats.fromPinnedByteArray8`, `16`, `32`, and `fromPinnedByteArray` for
64 bits, each taking the buffer, an offset in bytes and a count. The conversions
`fromRepresentation` give the same bytes as Ints or Floats, without copying.

This transcript uses only builtins, so it runs in an empty codebase.

``` ucm :hide
scratch/main> builtins.mergeio

scratch/main> load unison-runtime/src/Unison/Runtime/Loop/library.u

scratch/main> update
```

``` unison :hide
use Nat + - * == <

-- derived, as base would define it: a run's value, raising where there is none
Loop.run : Loop () Loop.One r ->{Exception} r
Loop.run l = match Loop.runOptional l with
  Some r -> r
  None -> Exception.raise (Failure (typeLink Loop) "Loop.run: the result is empty" (Any ()))

(Nat.-) : Nat -> Nat -> Nat
(Nat.-) a b = Nat.drop a b

(Nat.==) : Nat -> Nat -> Boolean
(Nat.==) a b = Nat.eq a b

try : '{g, Exception} a ->{g} Either Text a
try c = handle c() with cases
  { a } -> Right a
  { Exception.raise f -> _ } -> match f with Failure _ msg _ -> Left msg

isLeft : Either a b -> Boolean
isLeft = cases
  Left _ -> true
  Right _ -> false

orFail : Either Failure a ->{Exception} a
orFail = cases
  Left f -> Exception.raise f
  Right a -> a

upTo : Nat -> [Nat]
upTo n =
  go i acc = if i == 0 then acc else go (i - 1) ((i - 1) +: acc)
  go n []

-- a buffer of n bytes, byte i set to f i
bufferOf : Nat -> (Nat -> Nat) ->{IO, Exception} PinnedByteArray {IO}
bufferOf n f =
  buf = IO.pinnedByteArray n
  bytes = PinnedByteArray.cast buf
  go i = if i == n then () else
    MutableByteArray.write8 bytes i (f i)
    go (i + 1)
  go 0
  buf

elems : MutablePrimitiveArray g a ->{g} [a]
elems a = PrimitiveArray.toList (MutablePrimitiveArray.freeze a)

range : Nat -> Loop p (Nest One) Nat
range n = Loop.expand (Loop.scalar n)

fromArray : PrimitiveArray a -> Loop p (Nest One) a
fromArray a = Loop.read a (range (PrimitiveArray.size a))
```

``` ucm :hide
scratch/main> update
```

## Nats of each width

Sixteen bytes, 1 to 16, read as Nats of 8, 16, 32 and 64 bits, from offsets that are
multiples of the width.

``` unison
widths : '{IO, Exception} ([Nat], [Nat], [Nat], [Nat])
widths = do
  buf = bufferOf 16 (i -> i + 1)
  ( elems (MutablePrimitiveArray.Nats.fromPinnedByteArray8 buf 0 16),
    elems (MutablePrimitiveArray.Nats.fromPinnedByteArray16 buf 2 3),
    elems (MutablePrimitiveArray.Nats.fromPinnedByteArray32 buf 4 2),
    elems (MutablePrimitiveArray.Nats.fromPinnedByteArray buf 8 1) )
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + widths : '{IO, Exception} ([Nat], [Nat], [Nat], [Nat])

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run widths

  ( [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16]
  , [1027, 1541, 2055]
  , [134678021, 202050057]
  , [1157159078456920585]
  )
```

## Writes go both ways

A write through the array changes the buffer's bytes, and a write to the buffer shows
through the array.

``` unison
sharing : '{IO, Exception} ([Nat], [Nat])
sharing = do
  buf = bufferOf 8 (_ -> 0)
  bytes = PinnedByteArray.cast buf
  a = MutablePrimitiveArray.Nats.fromPinnedByteArray16 buf 0 4
  MutablePrimitiveArray.write a 1 515
  MutablePrimitiveArray.write a 3 65535
  MutableByteArray.write8 bytes 0 7
  (lmap' (MutableByteArray.read8 bytes) (upTo 8), elems a)

lmap' : (a ->{g} b) -> [a] ->{g} [b]
lmap' f = cases
  [] -> []
  x +: xs -> f x +: lmap' f xs
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + lmap'   : (a ->{g} b) -> [a] ->{g} [b]
      (also named builtin.meta.Builder.mapList)
  + sharing : '{IO, Exception} ([Nat], [Nat])

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run sharing

  ([7, 0, 3, 2, 0, 0, 255, 255], [7, 515, 0, 65535])
```

## What raises

An offset that isn't a multiple of the element's size, and elements that run past the end of
the buffer. No elements at the end is fine.

``` unison
raises : '{IO, Exception} [Either Text Nat]
raises = do
  buf = bufferOf 16 (i -> i)
  size a = MutablePrimitiveArray.size a
  [ try do size (MutablePrimitiveArray.Nats.fromPinnedByteArray32 buf 2 1),
    try do size (MutablePrimitiveArray.Nats.fromPinnedByteArray32 buf 8 3),
    try do size (MutablePrimitiveArray.Nats.fromPinnedByteArray buf 16 0),
    try do size (MutablePrimitiveArray.Nats.fromPinnedByteArray16 buf 0 8) ]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + raises : '{IO, Exception} [Either Text Nat]

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run raises

  [ Left
      "MutablePrimitiveArray.Nats.fromPinnedByteArray32: the offset isn't a multiple of the element's size"
  , Left
      "MutablePrimitiveArray.Nats.fromPinnedByteArray32: the elements run past the end of the buffer"
  , Right 0
  , Right 8
  ]
```

## The same bytes as Ints or Floats

`fromRepresentation` keeps the width and shares the bytes: a 32-bit Float written through one
array is its IEEE bits in the other, and a 16-bit Nat of all ones is the Int -1. There are no
8-bit Floats. The immutable conversions keep the width too.

``` unison
conversions : '{IO, Exception} (Nat, Nat, [Float], [Int], Either Text Nat, (Nat, Nat, [Nat]))
conversions = do
  buf = bufferOf 16 (_ -> 0)
  nats = MutablePrimitiveArray.Nats.fromPinnedByteArray32 buf 0 4
  floats = MutablePrimitiveArray.Floats.fromRepresentation nats
  MutablePrimitiveArray.write floats 0 1.5
  MutablePrimitiveArray.write nats 1 1065353216
  halves = MutablePrimitiveArray.Nats.fromPinnedByteArray16 buf 8 4
  ints = MutablePrimitiveArray.Ints.fromRepresentation halves
  MutablePrimitiveArray.write halves 0 65535
  MutablePrimitiveArray.write ints 1 -2
  eight = try do
    MutablePrimitiveArray.size (MutablePrimitiveArray.Floats.fromRepresentation (MutablePrimitiveArray.Nats.fromPinnedByteArray8 buf 0 4))
  f32 = PrimitiveArray.withElementBits 32 (PrimitiveArray.Floats.fromList [1.0, -2.0])
  bits = PrimitiveArray.Floats.toRepresentation f32
  ( MutablePrimitiveArray.read nats 0,
    MutablePrimitiveArray.elementBits floats,
    List.take 2 (elems floats),
    List.take 2 (elems ints),
    eight,
    (PrimitiveArray.elementBits bits, PrimitiveArray.elementBits (PrimitiveArray.Floats.fromRepresentation bits), PrimitiveArray.toList bits) )
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + conversions : '{IO, Exception} ( Nat,
                    Nat,
                    [Float],
                    [Int],
                    Either Text Nat,
                    (Nat, Nat, [Nat]))

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run conversions

  ( 1069547520
  , 32
  , [1.5, 1.0]
  , [-1, -2]
  , Left
      "MutablePrimitiveArray.Floats.fromRepresentation: there are no 8-bit Floats"
  , (32, 32, [1065353216, 3221225472])
  )
```

## Loops and bulk operations

Arrays over a buffer work wherever other arrays do: in loops (into them and from them), in
sorts, in copies, and as immutable arrays, which compare equal to copies of their elements.

``` unison
bulk : '{IO, Exception} (Nat, Nat, [Nat], [Nat], Boolean, [Nat])
bulk = do
  n = 1000
  buf = bufferOf (8 * n) (_ -> 0)
  words = MutablePrimitiveArray.Nats.fromPinnedByteArray buf 0 n
  _ = Loop.Sink.run (Loop.Sink.into words 0 (Loop.map (i -> Nat.mod (i * 7919) 1000) (range n)))
  frozen = MutablePrimitiveArray.unsafeFreeze words
  total = Loop.run (Loop.reduce 0 (Nat.+) (fromArray frozen))
  -- the low half of each word, as a 32-bit array over the same buffer
  halves = MutablePrimitiveArray.Nats.fromPinnedByteArray32 buf 0 (2 * n)
  halfTotal = Loop.run (Loop.reduce 0 (Nat.+) (fromArray (MutablePrimitiveArray.unsafeFreeze halves)))
  sorted = MutablePrimitiveArray.Nats.IO.new n
  MutablePrimitiveArray.Nats.sort sorted 0 words 0 n
  -- sorted into the buffer itself
  MutablePrimitiveArray.Nats.sort words 0 sorted 0 n
  copy = MutablePrimitiveArray.Nats.IO.new 4
  MutablePrimitiveArray.copyTo copy 0 words 996 4
  ( total,
    halfTotal,
    List.take 5 (elems sorted),
    elems copy,
    MutablePrimitiveArray.freeze words == PrimitiveArray.Nats.fromList (elems words),
    List.take 3 (PrimitiveArray.toList frozen) )
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + bulk : '{IO, Exception} ( Nat,
             Nat,
             [Nat],
             [Nat],
             Boolean,
             [Nat])

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run bulk

  ( 499500
  , 499500
  , [0, 1, 2, 3, 4]
  , [996, 997, 998, 999]
  , true
  , [0, 1, 2]
  )
```

## Memory-mapped files

`IO.mmap.create` sets a file's size and maps it; writes reach the file once
`PinnedByteArray.flush` returns. `IO.mmap.read` maps a file privately: writes to it stay in
the process. `IO.mmap.write` maps a file so that writes reach it. An empty file is a buffer of
no bytes, and a file that isn't there raises.

``` unison
mapped : '{IO, Exception} (Nat, [Nat], [Nat], [Nat], Nat, Boolean)
mapped = do
  dir = orFail (IO.createTempDirectory.impl "mmap")
  path = dir ++ "/squares"
  m = IO.mmap.create path 64
  squares = MutablePrimitiveArray.Nats.fromPinnedByteArray m 0 8
  _ = Loop.Sink.run (Loop.Sink.into squares 0 (Loop.map (i -> i * i) (range 8)))
  PinnedByteArray.flush m
  r = IO.mmap.read path
  private = MutablePrimitiveArray.Nats.fromPinnedByteArray r 0 8
  before = elems private
  MutablePrimitiveArray.write private 0 99
  again = elems (MutablePrimitiveArray.Nats.fromPinnedByteArray (IO.mmap.read path) 0 8)
  w = IO.mmap.write path
  MutablePrimitiveArray.write (MutablePrimitiveArray.Nats.fromPinnedByteArray w 0 8) 0 42
  PinnedByteArray.flush w
  after = elems (MutablePrimitiveArray.Nats.fromPinnedByteArray (IO.mmap.read path) 0 8)
  empty = IO.mmap.create (dir ++ "/empty") 0
  missing = try do PinnedByteArray.size (IO.mmap.read (dir ++ "/missing"))
  (PinnedByteArray.size m, before, again, after, PinnedByteArray.size empty, isLeft missing)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + mapped : '{IO, Exception} ( Nat,
               [Nat],
               [Nat],
               [Nat],
               Nat,
               Boolean)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run mapped

  ( 64
  , [0, 1, 4, 9, 16, 25, 36, 49]
  , [0, 1, 4, 9, 16, 25, 36, 49]
  , [42, 1, 4, 9, 16, 25, 36, 49]
  , 0
  , true
  )
```

## Memory shared with C

`PinnedByteArray.fromForeignPtr` makes memory from C a buffer, and
`MutablePrimitiveArray.contents` gives the address of an array's elements, to hand to C.

``` unison
withC : '{IO, Exception} (Nat, Nat, Nat)
withC = do
  fp = FFI.ForeignPtr.Nat.allocate 4
  buf = PinnedByteArray.fromForeignPtr fp 32
  a = MutablePrimitiveArray.Nats.fromPinnedByteArray buf 0 4
  MutablePrimitiveArray.write a 2 99
  fromC = IO.keepAlive fp do FFI.Ptr.Nat.getAt (FFI.ForeignPtr.unsafeContents fp) 2
  b = MutablePrimitiveArray.Nats.IO.new 4
  MutablePrimitiveArray.write b 1 7
  p = MutablePrimitiveArray.contents b
  fromArray = IO.keepAlive b do FFI.Ptr.Nat.getAt (FFI.Ptr.cast p) 1
  (fromC, fromArray, PinnedByteArray.size buf)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + withC : '{IO, Exception} (Nat, Nat, Nat)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run withC

  (99, 7, 32)
```
