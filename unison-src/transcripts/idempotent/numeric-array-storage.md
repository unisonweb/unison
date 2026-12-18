# Arrays whose elements are stored in fewer than 64 bits

A `PrimitiveArray Nat`, `Int` or `Float` can store its elements in fewer than 64 bits
(`unison-runtime/src/Unison/Runtime/PrimitiveArray/README.md`): a Nat or an Int in 32,
16 or 8, a Float in 32 or 16 (IEEE binary32 and binary16). The width is the array's, set
when it is made, and is not in its type. A read gives the 64-bit value the element stands
for; a write stores the value in the array's width, and never fails for the value written.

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

(Nat.<) : Nat -> Nat -> Boolean
(Nat.<) a b = Nat.lt a b

try : '{g, Exception} a ->{g} Either Text a
try c = handle c() with cases
  { a } -> Right a
  { Exception.raise f -> _ } -> match f with Failure _ msg _ -> Left msg

lmap : (a ->{g} b) -> [a] ->{g} [b]
lmap f = cases
  [] -> []
  x +: xs -> f x +: lmap f xs

upTo : Nat -> [Nat]
upTo n =
  go i acc = if i == 0 then acc else go (i - 1) ((i - 1) +: acc)
  go n []

-- the elements written into a new array made by the constructor, as they read back
stored : (Nat ->{g} MutablePrimitiveArray g a) -> [a] ->{g, Exception} [a]
stored new xs =
  a = new (List.size xs)
  go i = cases
    [] -> ()
    x +: rest ->
      MutablePrimitiveArray.write a i x
      go (i + 1) rest
  go 0 xs
  PrimitiveArray.toList (MutablePrimitiveArray.freeze a)

-- an array of the elements, stored in so many bits
packed : (Nat ->{g} MutablePrimitiveArray g a) -> [a] ->{g, Exception} MutablePrimitiveArray g a
packed new xs =
  a = new (List.size xs)
  go i = cases
    [] -> ()
    x +: rest ->
      MutablePrimitiveArray.write a i x
      go (i + 1) rest
  go 0 xs
  a

toList : MutablePrimitiveArray g a ->{g} [a]
toList arr = PrimitiveArray.toList (MutablePrimitiveArray.freeze arr)

bytesOf : [Nat] -> ImmutableByteArray
bytesOf bs = Scope.run do
  a = Scope.bytearray (List.size bs)
  go i = cases
    [] -> ()
    b +: rest ->
      MutableByteArray.write8 a i b
      go (i + 1) rest
  match try do go 0 bs with
    _ -> MutableByteArray.freeze! a

bytesIn : ImmutableByteArray -> [Nat]
bytesIn a =
  go i acc =
    if i == 0 then acc
    else match try do ImmutableByteArray.read8 a (i - 1) with
      Right b -> go (i - 1) (b +: acc)
      Left _ -> acc
  go (ImmutableByteArray.size a) []
```

``` ucm :hide
scratch/main> update
```

## Making one, and what it stores

Each kind has a constructor for each width beside its `new`, which stores 64 bits. A new
array holds zeros. `elementBits` gives the width (1 for an array of Booleans).

``` unison
> Scope.run do
    use MutablePrimitiveArray elementBits
    ( elementBits (Nats.Scope.new 3), elementBits (Nats.Scope.new32 3), elementBits (Nats.Scope.new16 3), elementBits (Nats.Scope.new8 3)
    , elementBits (Ints.Scope.new 3), elementBits (Ints.Scope.new32 3), elementBits (Ints.Scope.new16 3), elementBits (Ints.Scope.new8 3)
    , elementBits (Floats.Scope.new 3), elementBits (Floats.Scope.new32 3), elementBits (Floats.Scope.new16 3)
    , elementBits (Bits.Scope.new 3) )

> Scope.run do (toList (Nats.Scope.new8 3), toList (Ints.Scope.new16 2), toList (Floats.Scope.new32 2), toList (Floats.Scope.new16 2))

> Scope.run do
    a = Nats.Scope.new8 5
    (MutablePrimitiveArray.size a, PrimitiveArray.size (MutablePrimitiveArray.freeze a))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do
          ⧩
          (64, 32, 16, 8, 64, 32, 16, 8, 64, 32, 16, 1)

    8 | > Scope.run do (toList (Nats.Scope.new8 3), toList (Ints.Scope.new16 2), toList (Floats.Scope.new32 2), toList (Floats.Scope.new16 2))
          ⧩
          ([0, 0, 0], [+0, +0], [0.0, 0.0], [0.0, 0.0])

    10 | > Scope.run do
           ⧩
           (5, 5)
```

A Nat or an Int is stored as its low bits. A Nat reads back with zeros above them, an Int
with its sign.

``` unison
> Scope.run do try do stored Nats.Scope.new8 [0, 1, 255, 256, 300, 65535, 18446744073709551615]
> Scope.run do try do stored Nats.Scope.new16 [0, 255, 65535, 65536, 65537, 18446744073709551615]
> Scope.run do try do stored Nats.Scope.new32 [0, 65536, 4294967295, 4294967296, 4294967297, 18446744073709551615]
> Scope.run do try do stored Ints.Scope.new8 [+0, +127, +128, -128, -129, -1, +255, +256]
> Scope.run do try do stored Ints.Scope.new16 [+32767, +32768, -32768, -32769, -1, +65536]
> Scope.run do try do stored Ints.Scope.new32 [+2147483647, +2147483648, -2147483648, -2147483649, -1]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do try do stored Nats.Scope.new8 [0, 1, 255, 256, 300, 65535, 18446744073709551615]
          ⧩
          Right [0, 1, 255, 0, 44, 255, 255]

    2 | > Scope.run do try do stored Nats.Scope.new16 [0, 255, 65535, 65536, 65537, 18446744073709551615]
          ⧩
          Right [0, 255, 65535, 0, 1, 65535]

    3 | > Scope.run do try do stored Nats.Scope.new32 [0, 65536, 4294967295, 4294967296, 4294967297, 18446744073709551615]
          ⧩
          Right [0, 65536, 4294967295, 0, 1, 4294967295]

    4 | > Scope.run do try do stored Ints.Scope.new8 [+0, +127, +128, -128, -129, -1, +255, +256]
          ⧩
          Right [+0, +127, -128, -128, +127, -1, -1, +0]

    5 | > Scope.run do try do stored Ints.Scope.new16 [+32767, +32768, -32768, -32769, -1, +65536]
          ⧩
          Right [+32767, -32768, -32768, +32767, -1, +0]

    6 | > Scope.run do try do stored Ints.Scope.new32 [+2147483647, +2147483648, -2147483648, -2147483649, -1]
          ⧩
          Right
            [ +2147483647
            , -2147483648
            , -2147483648
            , +2147483647
            , -1
            ]
```

A Float is rounded to the nearest float of the width, ties to even. Too large is an
infinity, too small a subnormal or zero, and a NaN stays a NaN.

``` unison
nan = 0.0 Float./ 0.0
inf = 1.0 Float./ 0.0

> Scope.run do try do stored Floats.Scope.new32 [0.0, -0.0, 1.0, 0.1, 16777217.0, 3.4028234663852886e38, 3.5e38, -3.5e38, 1.0e-45, 1.0e-46, inf, nan]
> Scope.run do try do stored Floats.Scope.new16 [0.0, -0.0, 1.0, 0.1, 2049.0, 65504.0, 65519.9, 65520.0, -65520.0, 1.0e5, inf, nan]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + inf : Float
  + nan : Float

  Run `update` to apply these changes to your codebase.

    4 | > Scope.run do try do stored Floats.Scope.new32 [0.0, -0.0, 1.0, 0.1, 16777217.0, 3.4028234663852886e38, 3.5e38, -3.5e38, 1.0e-45, 1.0e-46, inf, nan]
          ⧩
          Right
            [ 0.0
            , -0.0
            , 1.0
            , 0.10000000149011612
            , 1.6777216e7
            , 3.4028234663852886e38
            , Infinity
            , -Infinity
            , 1.401298464324817e-45
            , 0.0
            , Infinity
            , NaN
            ]

    5 | > Scope.run do try do stored Floats.Scope.new16 [0.0, -0.0, 1.0, 0.1, 2049.0, 65504.0, 65519.9, 65520.0, -65520.0, 1.0e5, inf, nan]
          ⧩
          Right
            [ 0.0
            , -0.0
            , 1.0
            , 9.99755859375e-2
            , 2048.0
            , 65504.0
            , 65504.0
            , Infinity
            , -Infinity
            , Infinity
            , Infinity
            , NaN
            ]
```

The smallest 16-bit float is 2^-24. Half of it is a tie between it and zero, which goes to
zero (the even one); anything more goes up.

``` unison
> Scope.run do try do stored Floats.Scope.new16 [5.960464477539063e-8, 2.9802322387695312e-8, 2.9802322387695316e-8, 8.940696716308594e-8, 1.0e-10, -2.9802322387695316e-8]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do try do stored Floats.Scope.new16 [5.960464477539063e-8, 2.9802322387695312e-8, 2.9802322387695316e-8, 8.940696716308594e-8, 1.0e-10, -2.9802322387695316e-8]
          ⧩
          Right
            [ 5.960464477539063e-8
            , 0.0
            , 5.960464477539063e-8
            , 1.1920928955078125e-7
            , 0.0
            , -5.960464477539063e-8
            ]
```

The value is rounded once, from 64 bits to the width. 1 + 2^-11 + 2^-40 is just above the
middle of two 16-bit floats, so it goes up, to 1 + 2^-10. Rounded to 32 bits first it would
be 1 + 2^-11, exactly the middle, and go down to 1.

``` unison
> Scope.run do try do stored Floats.Scope.new16 [1.0004882812509095, 1.00048828125]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do try do stored Floats.Scope.new16 [1.0004882812509095, 1.00048828125]
          ⧩
          Right [1.0009765625, 1.0]
```

Every 16-bit pattern, read as a Float and written back, is the pattern it was, except the
signalling NaNs (1,022 of them), which come back quiet.

``` unison
allHalves : '{Exception} Nat
allHalves = do
  use Nat mod / + - * == <
  bytes = bytesOf (lmap (i -> if mod i 2 == 0 then mod (i / 2) 256 else (i / 2) / 256) (upTo 131072))
  a = PrimitiveArray.Floats.fromByteArray 16 bytes
  back = PrimitiveArray.toByteArray (PrimitiveArray.withElementBits 16 (PrimitiveArray.withElementBits 64 a))
  go i n =
    if i == 131072 then n
    else if ImmutableByteArray.read8 bytes i == ImmutableByteArray.read8 back i then go (i + 1) n
    else go (i + 1) (n + 1)
  go 0 0

> try allHalves
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + allHalves : '{Exception} Nat

  Run `update` to apply these changes to your codebase.

    13 | > try allHalves
           ⧩
           Right 1022
```

Between each two neighbouring 16-bit floats, the Float in the middle goes to the one whose
last bit is 0, the Float just below it down and the one just above it up.

``` unison
halfTies : '{Exception} Nat
halfTies = do
  use Nat mod / + - * == <
  -- every finite 16-bit float that isn't negative, in order
  n = 31744
  bytes = bytesOf (lmap (i -> if mod i 2 == 0 then mod (i / 2) 256 else (i / 2) / 256) (upTo (2 * n)))
  a = PrimitiveArray.Floats.fromByteArray 16 bytes
  one x = Scope.run do
    h = Floats.Scope.new16 1
    MutablePrimitiveArray.write h 0 x
    MutablePrimitiveArray.read h 0
  next x = Float.fromRepresentation (Float.toRepresentation x + 1)
  prev x = Float.fromRepresentation (Float.toRepresentation x - 1)
  go i bad =
    if i + 1 == n then bad
    else
      lo = PrimitiveArray.read a i
      hi = PrimitiveArray.read a (i + 1)
      mid = (lo Float.+ hi) Float./ 2.0
      even = if mod i 2 == 0 then lo else hi
      ok = Float.eq (one mid) even && Float.eq (one (prev mid)) lo && Float.eq (one (next mid)) hi && Float.eq (one lo) lo
      go (i + 1) (if ok then bad else bad + 1)
  go 0 0

> try halfTies
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + halfTies : '{Exception} Nat

  Run `update` to apply these changes to your codebase.

    25 | > try halfTies
           ⧩
           Right 0
```

## Copies, fills and immutable arrays

`freeze`, `thaw` and their unsafe versions keep the width. `copyTo` between arrays of
different widths stores each element as a write of it would; `fill` stores its value as a
write would.

``` unison
> Scope.run do try do
    use MutablePrimitiveArray elementBits
    a = packed Nats.Scope.new8 [1, 2, 3]
    f = MutablePrimitiveArray.freeze a
    ( PrimitiveArray.elementBits f, elementBits (MutablePrimitiveArray.Scope.thaw f)
    , PrimitiveArray.elementBits (MutablePrimitiveArray.unsafeFreeze a), PrimitiveArray.toList f )

> Scope.run do try do
    wide = packed Nats.Scope.new [1, 255, 256, 65537, 4294967298]
    n8 = Nats.Scope.new8 5
    n16 = Nats.Scope.new16 7
    n32 = Nats.Scope.new32 5
    back = Nats.Scope.new 5
    MutablePrimitiveArray.copyTo n8 0 wide 0 5
    MutablePrimitiveArray.copyTo n16 1 wide 0 5
    MutablePrimitiveArray.copyTo n32 0 n16 1 5
    MutablePrimitiveArray.copyTo back 0 n8 0 5
    (toList n8, toList n16, toList n32, toList back)

> Scope.run do try do
    a = packed Ints.Scope.new16 [+1, -2, +3, -4, +5, -6]
    MutablePrimitiveArray.copyTo a 1 a 0 4
    b = packed Ints.Scope.new16 [+1, -2, +3, -4, +5, -6]
    MutablePrimitiveArray.copyTo b 0 b 2 4
    (toList a, toList b)

> Scope.run do try do
    a = Nats.Scope.new8 4
    MutablePrimitiveArray.fill a 1 2 258
    f = Floats.Scope.new16 3
    MutablePrimitiveArray.fill f 0 3 0.1
    i = Ints.Scope.new32 3
    MutablePrimitiveArray.fill i 2 1 -1
    (toList a, toList f, toList i)

> Scope.run do try do
    a = Nats.Scope.new8 4
    (try do MutablePrimitiveArray.read a 4, try do MutablePrimitiveArray.write a 4 1, try do MutablePrimitiveArray.copyTo a 2 a 0 3, try do MutablePrimitiveArray.fill a 3 2 0)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Scope.run do try do
          ⧩
          Right (8, 8, 8, [1, 2, 3])

    8 | > Scope.run do try do
          ⧩
          Right
            ( [1, 255, 0, 1, 2]
            , [0, 1, 255, 256, 1, 2, 0]
            , [1, 255, 256, 1, 2]
            , [1, 255, 0, 1, 2]
            )

    20 | > Scope.run do try do
           ⧩
           Right
             ( [+1, +1, -2, +3, -4, -6]
             , [+3, -4, +5, -6, +5, -6]
             )

    27 | > Scope.run do try do
           ⧩
           Right
             ( [0, 2, 2, 0]
             , [ 9.99755859375e-2
               , 9.99755859375e-2
               , 9.99755859375e-2
               ]
             , [+0, +0, -1]
             )

    36 | > Scope.run do try do
           ⧩
           Right
             ( Left
                 "MutablePrimitiveArray.read: array index out of bounds"
             , Left
                 "MutablePrimitiveArray.write: array index out of bounds"
             , Left
                 "MutablePrimitiveArray.copyTo: array index out of bounds"
             , Left
                 "MutablePrimitiveArray.fill: array index out of bounds"
             )
```

`fromList` gives an array that stores 64 bits. `PrimitiveArray.withElementBits` gives the
same elements stored in another width, each as a write of it would be; it raises for a
width the elements can't have. An array is shown with its width when that isn't 64.

``` unison
-- the array stored in so many bits (itself, if it can't be)
inBits : Nat -> PrimitiveArray a -> PrimitiveArray a
inBits bits a = match try do PrimitiveArray.withElementBits bits a with
  Right b -> b
  Left _ -> a

bytes8 = inBits 8 (PrimitiveArray.Nats.fromList [1, 2, 300])

> try do bytes8
> try do (PrimitiveArray.elementBits (PrimitiveArray.Nats.fromList [1, 2]), PrimitiveArray.elementBits bytes8, PrimitiveArray.elementBits (PrimitiveArray.Bits.fromList [true]))
> try do PrimitiveArray.withElementBits 16 (PrimitiveArray.Floats.fromList [0.1, 1.0e9])
> try do PrimitiveArray.withElementBits 32 (PrimitiveArray.Ints.fromList [-1, +4294967296])
> try do PrimitiveArray.withElementBits 64 bytes8
> try do PrimitiveArray.withElementBits 8 (PrimitiveArray.Floats.fromList [0.1])
> try do PrimitiveArray.withElementBits 12 (PrimitiveArray.Nats.fromList [1])
> try do PrimitiveArray.withElementBits 1 (PrimitiveArray.Bits.fromList [true, false])
> try do PrimitiveArray.withElementBits 8 (PrimitiveArray.Bits.fromList [true, false])
> try do (PrimitiveArray.read bytes8 2, try do PrimitiveArray.read bytes8 3)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + bytes8 : PrimitiveArray Nat
  + inBits : Nat -> PrimitiveArray a -> PrimitiveArray a

  Run `update` to apply these changes to your codebase.

    9 | > try do bytes8
          ⧩
          Right (withElementBits 8 (Nats.fromList [1, 2, 44]))

    10 | > try do (PrimitiveArray.elementBits (PrimitiveArray.Nats.fromList [1, 2]), PrimitiveArray.elementBits bytes8, PrimitiveArray.elementBits (PrimitiveArray.Bits.fromList [true]))
           ⧩
           Right (64, 8, 1)

    11 | > try do PrimitiveArray.withElementBits 16 (PrimitiveArray.Floats.fromList [0.1, 1.0e9])
           ⧩
           Right
             (withElementBits
               16 (Floats.fromList [9.99755859375e-2, Infinity]))

    12 | > try do PrimitiveArray.withElementBits 32 (PrimitiveArray.Ints.fromList [-1, +4294967296])
           ⧩
           Right (withElementBits 32 (Ints.fromList [-1, +0]))

    13 | > try do PrimitiveArray.withElementBits 64 bytes8
           ⧩
           Right (Nats.fromList [1, 2, 44])

    14 | > try do PrimitiveArray.withElementBits 8 (PrimitiveArray.Floats.fromList [0.1])
           ⧩
           Left
             "PrimitiveArray.withElementBits: the elements can't be stored in that many bits"

    15 | > try do PrimitiveArray.withElementBits 12 (PrimitiveArray.Nats.fromList [1])
           ⧩
           Left
             "PrimitiveArray.withElementBits: the elements can't be stored in that many bits"

    16 | > try do PrimitiveArray.withElementBits 1 (PrimitiveArray.Bits.fromList [true, false])
           ⧩
           Right (Bits.fromList [true, false])

    17 | > try do PrimitiveArray.withElementBits 8 (PrimitiveArray.Bits.fromList [true, false])
           ⧩
           Left
             "PrimitiveArray.withElementBits: the elements can't be stored in that many bits"

    18 | > try do (PrimitiveArray.read bytes8 2, try do PrimitiveArray.read bytes8 3)
           ⧩
           Right
             ( 44
             , Left
                 "PrimitiveArray.read: array index out of bounds"
             )
```

``` ucm :hide
scratch/main> update
```

The width is part of the array: two arrays of the same elements stored in different
widths are not equal, don't hash alike, and are told apart when one is serialized.

``` unison
wide3 = PrimitiveArray.Nats.fromList [1, 2, 44]

roundTrips : '{IO, Exception} (Boolean, Boolean, Nat)
roundTrips = do
  back v = match Value.deserialize (Value.serialize (Value.value v)) with
    Right w -> match Value.load w with
      Right x -> x
      Left _ -> bug "missing dependencies"
    Left err -> bug err
  a = PrimitiveArray.withElementBits 16 (PrimitiveArray.Floats.fromList [0.5, -2.0])
  (back bytes8 Universal.== bytes8, back a Universal.== a, PrimitiveArray.elementBits (back bytes8))

> try do (bytes8 Universal.== wide3, bytes8 Universal.== PrimitiveArray.withElementBits 8 wide3, PrimitiveArray.toList bytes8 Universal.== PrimitiveArray.toList wide3)
> try do (Universal.compare bytes8 wide3, Universal.compare wide3 bytes8, Universal.compare bytes8 (PrimitiveArray.Nats.fromList [1, 2, 45]))
> try do (Universal.murmurHash bytes8 Universal.== Universal.murmurHash wide3, Universal.murmurHash bytes8 Universal.== Universal.murmurHash (PrimitiveArray.withElementBits 8 wide3))
> try do Value.serialize (Value.value bytes8)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + roundTrips : '{IO, Exception} (Boolean, Boolean, Nat)
  + wide3      : PrimitiveArray Nat

  Run `update` to apply these changes to your codebase.

    13 | > try do (bytes8 Universal.== wide3, bytes8 Universal.== PrimitiveArray.withElementBits 8 wide3, PrimitiveArray.toList bytes8 Universal.== PrimitiveArray.toList wide3)
           ⧩
           Right (false, true, true)

    14 | > try do (Universal.compare bytes8 wide3, Universal.compare wide3 bytes8, Universal.compare bytes8 (PrimitiveArray.Nats.fromList [1, 2, 45]))
           ⧩
           Right (-1, +1, -1)

    15 | > try do (Universal.murmurHash bytes8 Universal.== Universal.murmurHash wide3, Universal.murmurHash bytes8 Universal.== Universal.murmurHash (PrimitiveArray.withElementBits 8 wide3))
           ⧩
           Right (false, true)

    16 | > try do Value.serialize (Value.value bytes8)
           ⧩
           Right 0xs0000000403110b3e0000000000000001022c
```

``` ucm :hide
scratch/main> update
```

``` ucm
scratch/main> run roundTrips

  (true, true, 8)
```

The casts between kinds give the same bits as another kind, at the same width, sharing the
array's bytes (`numeric-borrowed-arrays.md`).

``` unison
> try do PrimitiveArray.Floats.toRepresentation (PrimitiveArray.withElementBits 32 (PrimitiveArray.Floats.fromList [0.1, 1.0]))
> try do PrimitiveArray.Ints.toRepresentation (PrimitiveArray.withElementBits 8 (PrimitiveArray.Ints.fromList [-1, +2]))
> try do PrimitiveArray.Ints.fromRepresentation (PrimitiveArray.withElementBits 8 (PrimitiveArray.Nats.fromList [255, 2]))
> try do Bytes.fromNats64be (PrimitiveArray.withElementBits 8 (PrimitiveArray.Nats.fromList [258, 3]))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do PrimitiveArray.Floats.toRepresentation (PrimitiveArray.withElementBits 32 (PrimitiveArray.Floats.fromList [0.1, 1.0]))
          ⧩
          Right
            (withElementBits
              32 (Nats.fromList [1036831949, 1065353216]))

    2 | > try do PrimitiveArray.Ints.toRepresentation (PrimitiveArray.withElementBits 8 (PrimitiveArray.Ints.fromList [-1, +2]))
          ⧩
          Right (withElementBits 8 (Nats.fromList [255, 2]))

    3 | > try do PrimitiveArray.Ints.fromRepresentation (PrimitiveArray.withElementBits 8 (PrimitiveArray.Nats.fromList [255, 2]))
          ⧩
          Right (withElementBits 8 (Ints.fromList [-1, +2]))

    4 | > try do Bytes.fromNats64be (PrimitiveArray.withElementBits 8 (PrimitiveArray.Nats.fromList [258, 3]))
          ⧩
          Right 0xs00000000000000020000000000000003
```

## Bytes

An array from an `ImmutableByteArray` of its elements' bytes, each of so many bits, the
least significant byte first on every machine; and an array's bytes. A length that isn't a
multiple of the element's raises.

``` unison
> try do PrimitiveArray.Nats.fromByteArray 8 (bytesOf [1, 2, 255])
> try do PrimitiveArray.Nats.fromByteArray 16 (bytesOf [1, 2, 255, 255])
> try do PrimitiveArray.Ints.fromByteArray 16 (bytesOf [1, 2, 255, 255])
> try do PrimitiveArray.Nats.fromByteArray 32 (bytesOf [1, 2, 3, 4, 255, 255, 255, 255])
> try do PrimitiveArray.Ints.fromByteArray 32 (bytesOf [1, 2, 3, 4, 255, 255, 255, 255])
> try do PrimitiveArray.Nats.fromByteArray 64 (bytesOf [1, 2, 3, 4, 5, 6, 7, 8])
> try do PrimitiveArray.Floats.fromByteArray 32 (bytesOf [0, 0, 128, 63, 0, 0, 0, 192])
> try do PrimitiveArray.Floats.fromByteArray 16 (bytesOf [0, 60, 0, 192, 1, 0])
> try do PrimitiveArray.Floats.fromByteArray 64 (bytesOf [0, 0, 0, 0, 0, 0, 240, 63])
> try do PrimitiveArray.Nats.fromByteArray 16 (bytesOf [1, 2, 3])
> try do PrimitiveArray.Floats.fromByteArray 8 (bytesOf [1, 2, 3])
> try do PrimitiveArray.Nats.fromByteArray 24 (bytesOf [1, 2, 3])
> try do PrimitiveArray.Nats.fromByteArray 8 (bytesOf [])
> try do bytesIn (PrimitiveArray.toByteArray (PrimitiveArray.withElementBits 16 (PrimitiveArray.Nats.fromList [258, 65535])))
> try do bytesIn (PrimitiveArray.toByteArray (PrimitiveArray.withElementBits 32 (PrimitiveArray.Floats.fromList [1.0, -2.0])))
> try do bytesIn (PrimitiveArray.toByteArray (PrimitiveArray.Nats.fromList [258]))
> try do bytesIn (PrimitiveArray.toByteArray (PrimitiveArray.Bits.fromList [true, false, true]))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do PrimitiveArray.Nats.fromByteArray 8 (bytesOf [1, 2, 255])
          ⧩
          Right (withElementBits 8 (Nats.fromList [1, 2, 255]))

    2 | > try do PrimitiveArray.Nats.fromByteArray 16 (bytesOf [1, 2, 255, 255])
          ⧩
          Right
            (withElementBits 16 (Nats.fromList [513, 65535]))

    3 | > try do PrimitiveArray.Ints.fromByteArray 16 (bytesOf [1, 2, 255, 255])
          ⧩
          Right (withElementBits 16 (Ints.fromList [+513, -1]))

    4 | > try do PrimitiveArray.Nats.fromByteArray 32 (bytesOf [1, 2, 3, 4, 255, 255, 255, 255])
          ⧩
          Right
            (withElementBits
              32 (Nats.fromList [67305985, 4294967295]))

    5 | > try do PrimitiveArray.Ints.fromByteArray 32 (bytesOf [1, 2, 3, 4, 255, 255, 255, 255])
          ⧩
          Right
            (withElementBits 32 (Ints.fromList [+67305985, -1]))

    6 | > try do PrimitiveArray.Nats.fromByteArray 64 (bytesOf [1, 2, 3, 4, 5, 6, 7, 8])
          ⧩
          Right (Nats.fromList [578437695752307201])

    7 | > try do PrimitiveArray.Floats.fromByteArray 32 (bytesOf [0, 0, 128, 63, 0, 0, 0, 192])
          ⧩
          Right
            (withElementBits 32 (Floats.fromList [1.0, -2.0]))

    8 | > try do PrimitiveArray.Floats.fromByteArray 16 (bytesOf [0, 60, 0, 192, 1, 0])
          ⧩
          Right
            (withElementBits
              16
              (Floats.fromList [1.0, -2.0, 5.960464477539063e-8]))

    9 | > try do PrimitiveArray.Floats.fromByteArray 64 (bytesOf [0, 0, 0, 0, 0, 0, 240, 63])
          ⧩
          Right (Floats.fromList [1.0])

    10 | > try do PrimitiveArray.Nats.fromByteArray 16 (bytesOf [1, 2, 3])
           ⧩
           Left
             "PrimitiveArray.Nats.fromByteArray: the length isn't a multiple of the element's bytes"

    11 | > try do PrimitiveArray.Floats.fromByteArray 8 (bytesOf [1, 2, 3])
           ⧩
           Left
             "PrimitiveArray.Floats.fromByteArray: the elements can't be stored in that many bits"

    12 | > try do PrimitiveArray.Nats.fromByteArray 24 (bytesOf [1, 2, 3])
           ⧩
           Left
             "PrimitiveArray.Nats.fromByteArray: the elements can't be stored in that many bits"

    13 | > try do PrimitiveArray.Nats.fromByteArray 8 (bytesOf [])
           ⧩
           Right (withElementBits 8 (Nats.fromList []))

    14 | > try do bytesIn (PrimitiveArray.toByteArray (PrimitiveArray.withElementBits 16 (PrimitiveArray.Nats.fromList [258, 65535])))
           ⧩
           Right [2, 1, 255, 255]

    15 | > try do bytesIn (PrimitiveArray.toByteArray (PrimitiveArray.withElementBits 32 (PrimitiveArray.Floats.fromList [1.0, -2.0])))
           ⧩
           Right [0, 0, 128, 63, 0, 0, 0, 192]

    16 | > try do bytesIn (PrimitiveArray.toByteArray (PrimitiveArray.Nats.fromList [258]))
           ⧩
           Right [2, 1, 0, 0, 0, 0, 0, 0]

    17 | > try do bytesIn (PrimitiveArray.toByteArray (PrimitiveArray.Bits.fromList [true, false, true]))
           ⧩
           Right [5, 0, 0, 0, 0, 0, 0, 0]
```

## The operations on whole arrays

Each gives what it gives for arrays that store 64 bits, whatever its arrays store, and
stores a result as a write would. Here each runs on arrays of 64 bits and on arrays of
fewer, mixed, and the results are compared.

``` unison
use Nat + - * == <

ints = [+5, -3, +7, -128, +127, +0, -3, +99, -1, +12]

sortsAgree : '{Scope s, Exception} [Boolean]
sortsAgree = do
  use MutablePrimitiveArray.Ints sort sort.descending sort.indices sort.descending.indices
  use MutablePrimitiveArray.Ints min.index max.index search.indices smallest.indices largest.indices
  n = List.size ints
  wide = packed Ints.Scope.new ints
  small = packed Ints.Scope.new8 ints
  -- an operation that fills a destination of n: on 64 bits throughout, and on fewer
  both op newWide newSmall =
    a = newWide n
    op a wide
    b = newSmall n
    op b small
    toList a Universal.== toList b
  sortedWide = Ints.Scope.new n
  sort sortedWide 0 wide 0 n
  sortedSmall = Ints.Scope.new16 n
  sort sortedSmall 0 small 0 n
  queries = packed Ints.Scope.new8 [-128, -4, +0, +6, +127]
  [ both (d s -> sort d 0 s 0 n) Ints.Scope.new Ints.Scope.new8
  , both (d s -> sort.descending d 0 s 0 n) Ints.Scope.new Ints.Scope.new16
  , both (d s -> sort.indices d 0 s 0 n) Nats.Scope.new Nats.Scope.new8
  , both (d s -> sort.descending.indices d 0 s 0 n) Nats.Scope.new Nats.Scope.new32
  , both (d s -> smallest.indices 4 d 0 s 0 n) Nats.Scope.new Nats.Scope.new8
  , both (d s -> largest.indices 4 d 0 s 0 n) Nats.Scope.new Nats.Scope.new16
  , min.index wide 0 n == min.index small 0 n
  , max.index wide 0 n == max.index small 0 n
  , toList sortedWide Universal.== toList sortedSmall
  , let
      a = Nats.Scope.new 5
      search.indices a 0 sortedWide 0 n (packed Ints.Scope.new [-128, -4, +0, +6, +127]) 0 5
      b = Nats.Scope.new8 5
      search.indices b 0 sortedSmall 0 n queries 0 5
      toList a Universal.== toList b ]

floats = [0.1, -2.5, 3.0e10, 0.0, -0.0, 7.25, 1.0e-3, 65504.0]

movesAgree : '{Scope s, Exception} [Boolean]
movesAgree = do
  n = List.size floats
  wide = packed Floats.Scope.new floats
  half = packed Floats.Scope.new16 floats
  single = packed Floats.Scope.new32 floats
  mask = packed Bits.Scope.new [true, false, true, true, false, false, true, true]
  ix = [7, 0, 3, 3, 1]
  rounded new = stored new floats
  compressed new src =
    d = new n
    k = MutablePrimitiveArray.compress d 0 mask 0 src 0 n
    (k, toList d)
  gathered new newIx src =
    d = new 5
    MutablePrimitiveArray.gather d 0 src 0 n (packed newIx ix) 0 5
    toList d
  gatheredOr new newIx src =
    d = new 5
    MutablePrimitiveArray.gatherOr 0.1 d 0 src 0 n (packed newIx [7, 100, 3, 8, 1]) 0 5
    toList d
  -- (the elements a narrow array holds are the rounded ones: an operation on it is the
  -- operation on an array of 64 bits holding those)
  wideHalves = packed Floats.Scope.new (rounded Floats.Scope.new16)
  [ compressed Floats.Scope.new16 half Universal.== compressed Floats.Scope.new wideHalves
  , compressed Floats.Scope.new half Universal.== compressed Floats.Scope.new wideHalves
  , compressed Floats.Scope.new32 wide Universal.== (match compressed Floats.Scope.new wide with (k, xs) -> (k, stored Floats.Scope.new32 xs))
  , gathered Floats.Scope.new16 Nats.Scope.new8 half Universal.== gathered Floats.Scope.new Nats.Scope.new wideHalves
  , gathered Floats.Scope.new Nats.Scope.new16 half Universal.== gathered Floats.Scope.new Nats.Scope.new wideHalves
  , gatheredOr Floats.Scope.new16 Nats.Scope.new8 half Universal.== stored Floats.Scope.new16 (gatheredOr Floats.Scope.new Nats.Scope.new wideHalves)
  , gatheredOr Floats.Scope.new32 Nats.Scope.new single Universal.== stored Floats.Scope.new32 (gatheredOr Floats.Scope.new Nats.Scope.new (packed Floats.Scope.new (rounded Floats.Scope.new32))) ]

> Scope.run do try sortsAgree
> Scope.run do try movesAgree

> Scope.run do try do
    d = Nats.Scope.new8 6
    k = MutablePrimitiveArray.Bits.indices d 1 (packed Bits.Scope.new [true, false, true, true]) 0 4
    r = Nats.Scope.new8 5
    MutablePrimitiveArray.Nats.range r 0 250 3 5
    (k, toList d, toList r)

> Scope.run do try do
    use MutablePrimitiveArray.Floats matrixMultiply
    as = [1.0, 2.5, -3.0, 0.1, 4.0, 0.5]
    bs = [0.25, -1.0, 2.0, 3.0, 0.1, 7.0]
    c = Floats.Scope.new 4
    matrixMultiply c 0 (packed Floats.Scope.new (stored Floats.Scope.new32 as)) 0 (packed Floats.Scope.new (stored Floats.Scope.new16 bs)) 0 2 3 2
    d = Floats.Scope.new32 4
    matrixMultiply d 0 (packed Floats.Scope.new32 as) 0 (packed Floats.Scope.new16 bs) 0 2 3 2
    (toList d, toList d Universal.== stored Floats.Scope.new32 (toList c))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + floats     : [Float]
  + ints       : [Int]
  + movesAgree : '{Exception, Scope s} [Boolean]
  + sortsAgree : '{Exception, Scope s} [Boolean]

  Run `update` to apply these changes to your codebase.

    74 | > Scope.run do try sortsAgree
           ⧩
           Right
             [ true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             ]

    75 | > Scope.run do try movesAgree
           ⧩
           Right [true, true, true, true, true, true, true]

    77 | > Scope.run do try do
           ⧩
           Right (3, [0, 0, 2, 3, 0, 0], [250, 253, 0, 3, 6])

    84 | > Scope.run do try do
           ⧩
           Right
             ( [ 4.9500732421875
               , -14.5
               , 8.074987411499023
               , 15.399999618530273
               ]
             , true
             )
```

``` ucm :hide
scratch/main> update
```

## Loops

A loop reads an array's elements as their values, whatever they are stored in, and a sink
stores into an array as a write does: `into` and `scatterWith` into the array given,
`collect` into the one its constructor makes, which is how a loop's result is stored in
fewer bits.

``` unison
use Nat + - * == <

Loop.range : Nat -> Loop p (Nest One) Nat
Loop.range n = Loop.expand (Loop.scalar n)

Loop.fromArray : PrimitiveArray a -> Loop p (Nest One) a
Loop.fromArray a = Loop.read a (Loop.range (PrimitiveArray.size a))

samples = lmap (i -> Nat.mod (i * 7919 + 13) 1000) (upTo 300)
sampleInts = lmap (i -> Int.fromRepresentation (Nat.mod (i * 7919 + 13) 1000) Int.- +500) (upTo 300)
sampleFloats = lmap (i -> Nat.toFloat (Nat.mod (i * 7919 + 13) 1000) Float./ 7.0) (upTo 300)

-- a loop over an array of 64 bits and over the same elements stored in fewer
loopsAgree : '{Scope s, Exception} [Boolean]
loopsAgree = do
  nats8 = stored Nats.Scope.new8 samples
  ints16 = stored Ints.Scope.new16 sampleInts
  halves = stored Floats.Scope.new16 sampleFloats
  singles = stored Floats.Scope.new32 sampleFloats
  wide new xs = MutablePrimitiveArray.unsafeFreeze (packed new xs)
  [ -- reads
    Loop.run (Loop.foldLeft 0 (+) (Loop.fromArray (wide Nats.Scope.new8 samples))) == Loop.run (Loop.foldLeft 0 (+) (Loop.fromArray (wide Nats.Scope.new nats8)))
  , Loop.run (Loop.reduce +0 (Int.+) (Loop.fromArray (wide Ints.Scope.new16 sampleInts))) Universal.== Loop.run (Loop.reduce +0 (Int.+) (Loop.fromArray (wide Ints.Scope.new ints16)))
  , Loop.run (Loop.foldLeft 0.0 (Float.+) (Loop.fromArray (wide Floats.Scope.new16 sampleFloats))) Universal.== Loop.run (Loop.foldLeft 0.0 (Float.+) (Loop.fromArray (wide Floats.Scope.new halves)))
  , Loop.run (Loop.reduce 0.0 (Float.+) (Loop.map (x -> x Float.* 2.0) (Loop.fromArray (wide Floats.Scope.new32 sampleFloats)))) Universal.== Loop.run (Loop.reduce 0.0 (Float.+) (Loop.map (x -> x Float.* 2.0) (Loop.fromArray (wide Floats.Scope.new singles))))
  , -- into
    let
      d = Nats.Scope.new8 300
      k = Loop.Sink.run (Loop.Sink.into d 0 (Loop.map (x -> x * 3) (Loop.fromArray (wide Nats.Scope.new samples))))
      (k, toList d) Universal.== (300, stored Nats.Scope.new8 (lmap (x -> x * 3) samples))
  , let
      d = Floats.Scope.new16 300
      k = Loop.Sink.run (Loop.Sink.into d 0 (Loop.map (x -> x Float./ 3.0) (Loop.fromArray (wide Floats.Scope.new32 sampleFloats))))
      (k, toList d) Universal.== (300, stored Floats.Scope.new16 (lmap (x -> x Float./ 3.0) singles))
  , let
      d = Ints.Scope.new8 300
      k = Loop.Sink.run (Loop.Sink.into d 0 (Loop.filter (x -> Int.gt x +0) (Loop.fromArray (wide Ints.Scope.new16 sampleInts))))
      k == 300
  , -- collect
    let
      d = Loop.Sink.run (Loop.Sink.collect Nats.Scope.new16 (Loop.zipWith (+) (Loop.fromArray (wide Nats.Scope.new8 samples)) (Loop.fromArray (wide Nats.Scope.new32 nats8))))
      (MutablePrimitiveArray.elementBits d, toList d) Universal.== (16, stored Nats.Scope.new16 (lmap (x -> x + x) nats8))
  , let
      d = Loop.Sink.run (Loop.Sink.collect Floats.Scope.new32 (Loop.map (x -> x Float.* x) (Loop.fromArray (wide Floats.Scope.new16 sampleFloats))))
      (MutablePrimitiveArray.elementBits d, toList d) Universal.== (32, stored Floats.Scope.new32 (lmap (x -> x Float.* x) halves))
  , -- scatterWith
    let
      d = Nats.Scope.new8 10
      Loop.Sink.run (Loop.Sink.scatterWith (+) d (Loop.map (x -> Nat.mod x 10) (Loop.fromArray (wide Nats.Scope.new16 samples))) (Loop.fromArray (wide Nats.Scope.new8 samples)))
      e = Nats.Scope.new 10
      Loop.Sink.run (Loop.Sink.scatterWith (+) e (Loop.map (x -> Nat.mod x 10) (Loop.fromArray (wide Nats.Scope.new samples))) (Loop.fromArray (wide Nats.Scope.new nats8)))
      toList d Universal.== stored Nats.Scope.new8 (toList e)
  ]

> Scope.run do try loopsAgree
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + Loop.fromArray : PrimitiveArray a -> Loop p (Nest One) a
  + Loop.range     : Nat -> Loop p (Nest One) Nat
  + loopsAgree     : '{Exception, Scope s} [Boolean]
  + sampleFloats   : [Float]
  + sampleInts     : [Int]
  + samples        : [Nat]

  Run `update` to apply these changes to your codebase.

    55 | > Scope.run do try loopsAgree
           ⧩
           Right
             [ true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             ]
```

``` ucm :hide
scratch/main> update
```

Reads at places a loop works out, by steps, and of the rows and columns of a matrix, which
compiled loops load themselves: of 64 bits and of fewer.

``` unison
use Nat + - * == <

sameOn : (PrimitiveArray a ->{e} r) -> PrimitiveArray a -> PrimitiveArray a ->{e} Boolean
sameOn f x y = f x Universal.== f y

shapesAgree : '{Scope s, Exception} [Boolean]
shapesAgree = do
  rows = 12
  cols = 25
  n = rows * cols
  wide new xs = MutablePrimitiveArray.unsafeFreeze (packed new xs)
  at a = Loop.read a
  gathered z plus a = Loop.run (Loop.reduce z plus (at a (Loop.map (i -> Nat.mod (i * 7) n) (Loop.range n))))
  stepped z plus a = Loop.run (Loop.foldLeft z plus (at a (Loop.map (i -> i * 3) (Loop.range (n Nat./ 3)))))
  rowSums z plus a =
    i = Loop.range rows
    j = Loop.expand (Loop.map (_ -> cols) i)
    Loop.run (Loop.collectBoxed (Loop.reduce z plus (at a (Loop.zipWith (r c -> r * cols + c) (Loop.broadcast i j) j))))
  colSums z plus a =
    i = Loop.range cols
    j = Loop.expand (Loop.map (_ -> rows) i)
    Loop.run (Loop.collectBoxed (Loop.foldLeft z plus (at a (Loop.zipWith (c r -> r * cols + c) (Loop.broadcast i j) j))))
  ns = lmap (i -> Nat.mod (i * 7919 + 13) 70000) (upTo n)
  is = lmap (i -> Int.fromRepresentation (Nat.mod (i * 7919 + 13) 70000) Int.- +35000) (upTo n)
  fs = lmap (i -> Nat.toFloat (Nat.mod (i * 7919 + 13) 1000) Float./ 7.0) (upTo n)
  [ sameOn (gathered 0 (+)) (wide Nats.Scope.new8 ns) (wide Nats.Scope.new (stored Nats.Scope.new8 ns)), sameOn (gathered 0 (+)) (wide Nats.Scope.new16 ns) (wide Nats.Scope.new (stored Nats.Scope.new16 ns)), sameOn (gathered 0 (+)) (wide Nats.Scope.new32 ns) (wide Nats.Scope.new (stored Nats.Scope.new32 ns))
  , sameOn (gathered +0 (Int.+)) (wide Ints.Scope.new8 is) (wide Ints.Scope.new (stored Ints.Scope.new8 is)), sameOn (gathered +0 (Int.+)) (wide Ints.Scope.new16 is) (wide Ints.Scope.new (stored Ints.Scope.new16 is)), sameOn (gathered +0 (Int.+)) (wide Ints.Scope.new32 is) (wide Ints.Scope.new (stored Ints.Scope.new32 is))
  , sameOn (gathered 0.0 (Float.+)) (wide Floats.Scope.new32 fs) (wide Floats.Scope.new (stored Floats.Scope.new32 fs)), sameOn (gathered 0.0 (Float.+)) (wide Floats.Scope.new16 fs) (wide Floats.Scope.new (stored Floats.Scope.new16 fs))
  , sameOn (stepped 0 (+)) (wide Nats.Scope.new8 ns) (wide Nats.Scope.new (stored Nats.Scope.new8 ns)), sameOn (stepped +0 (Int.+)) (wide Ints.Scope.new16 is) (wide Ints.Scope.new (stored Ints.Scope.new16 is)), sameOn (stepped 0.0 (Float.+)) (wide Floats.Scope.new32 fs) (wide Floats.Scope.new (stored Floats.Scope.new32 fs)), sameOn (stepped 0.0 (Float.+)) (wide Floats.Scope.new16 fs) (wide Floats.Scope.new (stored Floats.Scope.new16 fs))
  , sameOn (rowSums 0 (+)) (wide Nats.Scope.new16 ns) (wide Nats.Scope.new (stored Nats.Scope.new16 ns)), sameOn (rowSums +0 (Int.+)) (wide Ints.Scope.new8 is) (wide Ints.Scope.new (stored Ints.Scope.new8 is)), sameOn (rowSums 0.0 (Float.+)) (wide Floats.Scope.new32 fs) (wide Floats.Scope.new (stored Floats.Scope.new32 fs)), sameOn (rowSums 0.0 (Float.+)) (wide Floats.Scope.new16 fs) (wide Floats.Scope.new (stored Floats.Scope.new16 fs))
  , sameOn (colSums 0 (+)) (wide Nats.Scope.new8 ns) (wide Nats.Scope.new (stored Nats.Scope.new8 ns)), sameOn (colSums +0 (Int.+)) (wide Ints.Scope.new32 is) (wide Ints.Scope.new (stored Ints.Scope.new32 is)), sameOn (colSums 0.0 (Float.+)) (wide Floats.Scope.new32 fs) (wide Floats.Scope.new (stored Floats.Scope.new32 fs)), sameOn (colSums 0.0 (Float.+)) (wide Floats.Scope.new16 fs) (wide Floats.Scope.new (stored Floats.Scope.new16 fs))
  ]

> Scope.run do try shapesAgree
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + sameOn      : (PrimitiveArray a ->{e} r)
                  -> PrimitiveArray a
                  -> PrimitiveArray a
                  ->{e} Boolean
  + shapesAgree : '{Exception, Scope s} [Boolean]

  Run `update` to apply these changes to your codebase.

    34 | > Scope.run do try shapesAgree
           ⧩
           Right
             [ true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             ]
```

``` ucm :hide
scratch/main> update
```

A loop that only stores, into or from an array of fewer than 64 bits, is compiled as one
loop that loads, computes and stores each element, in lanes as wide as the elements where
the operations allow. In place, from an offset, a row at a time, and with values that
don't fit: each against the same function on lists, stored element by element.

``` unison
use Nat + - * == <

-- a map from an array into another: whether the loop stored what is expected
intoSame : MutablePrimitiveArray g a -> PrimitiveArray a -> (a -> a) -> [a] ->{g, Exception} Boolean
intoSame d src fn expected =
  k = Loop.Sink.run (Loop.Sink.into d 0 (Loop.map fn (Loop.fromArray src)))
  (k == List.size expected) && (toList d Universal.== expected)

-- (Floats by their bits: a NaN is not equal to itself)
intoSameF : MutablePrimitiveArray g Float -> PrimitiveArray Float -> (Float -> Float) -> [Float] ->{g, Exception} Boolean
intoSameF d src fn expected =
  k = Loop.Sink.run (Loop.Sink.into d 0 (Loop.map fn (Loop.fromArray src)))
  (k == List.size expected) && (lmap Float.toRepresentation (toList d) Universal.== lmap Float.toRepresentation expected)

storesAgree : '{Scope s, Exception} [Boolean]
storesAgree = do
  n = 300
  big = lmap (i -> i * 6700417 + 4294967291) (upTo n)
  bigInts = lmap (i -> Int.fromRepresentation (i * 6700417) Int.- +1000000007) (upTo n)
  fs = lmap (i -> Nat.toFloat (i * 7919 + 13) Float./ 7.0) (upTo n) List.++ [0.1, 1.0e40, -1.0e40, 1.0e-50, 16777217.0, 0.0 Float./ 0.0]
  wide new xs = MutablePrimitiveArray.unsafeFreeze (packed new xs)
  f x = x * 1000003 + 7
  g x = Int.xor (x Int.* -3) +21845
  h x = x Float.* 1.1 Float.+ 0.3
  [ intoSame (Nats.Scope.new8 (List.size big)) (wide Nats.Scope.new8 big) f (stored Nats.Scope.new8 (lmap f (stored Nats.Scope.new8 big))), intoSame (Nats.Scope.new16 (List.size big)) (wide Nats.Scope.new16 big) f (stored Nats.Scope.new16 (lmap f (stored Nats.Scope.new16 big))), intoSame (Nats.Scope.new32 (List.size big)) (wide Nats.Scope.new32 big) f (stored Nats.Scope.new32 (lmap f (stored Nats.Scope.new32 big)))
  , intoSame (Nats.Scope.new8 (List.size big)) (wide Nats.Scope.new big) f (stored Nats.Scope.new8 (lmap f (stored Nats.Scope.new big))), intoSame (Nats.Scope.new16 (List.size big)) (wide Nats.Scope.new big) f (stored Nats.Scope.new16 (lmap f (stored Nats.Scope.new big))), intoSame (Nats.Scope.new32 (List.size big)) (wide Nats.Scope.new big) f (stored Nats.Scope.new32 (lmap f (stored Nats.Scope.new big)))
  , intoSame (Nats.Scope.new (List.size big)) (wide Nats.Scope.new8 big) f (stored Nats.Scope.new (lmap f (stored Nats.Scope.new8 big))), intoSame (Nats.Scope.new (List.size big)) (wide Nats.Scope.new16 big) f (stored Nats.Scope.new (lmap f (stored Nats.Scope.new16 big))), intoSame (Nats.Scope.new (List.size big)) (wide Nats.Scope.new32 big) f (stored Nats.Scope.new (lmap f (stored Nats.Scope.new32 big)))
  , intoSame (Nats.Scope.new8 (List.size big)) (wide Nats.Scope.new32 big) f (stored Nats.Scope.new8 (lmap f (stored Nats.Scope.new32 big))), intoSame (Nats.Scope.new32 (List.size big)) (wide Nats.Scope.new16 big) f (stored Nats.Scope.new32 (lmap f (stored Nats.Scope.new16 big)))
  , intoSame (Ints.Scope.new8 (List.size bigInts)) (wide Ints.Scope.new8 bigInts) g (stored Ints.Scope.new8 (lmap g (stored Ints.Scope.new8 bigInts))), intoSame (Ints.Scope.new16 (List.size bigInts)) (wide Ints.Scope.new16 bigInts) g (stored Ints.Scope.new16 (lmap g (stored Ints.Scope.new16 bigInts))), intoSame (Ints.Scope.new32 (List.size bigInts)) (wide Ints.Scope.new32 bigInts) g (stored Ints.Scope.new32 (lmap g (stored Ints.Scope.new32 bigInts)))
  , intoSame (Ints.Scope.new16 (List.size bigInts)) (wide Ints.Scope.new bigInts) g (stored Ints.Scope.new16 (lmap g (stored Ints.Scope.new bigInts))), intoSame (Ints.Scope.new (List.size bigInts)) (wide Ints.Scope.new8 bigInts) g (stored Ints.Scope.new (lmap g (stored Ints.Scope.new8 bigInts))), intoSame (Ints.Scope.new32 (List.size bigInts)) (wide Ints.Scope.new16 bigInts) g (stored Ints.Scope.new32 (lmap g (stored Ints.Scope.new16 bigInts)))
  , intoSameF (Floats.Scope.new32 (List.size fs)) (wide Floats.Scope.new32 fs) h (stored Floats.Scope.new32 (lmap h (stored Floats.Scope.new32 fs))), intoSameF (Floats.Scope.new32 (List.size fs)) (wide Floats.Scope.new fs) h (stored Floats.Scope.new32 (lmap h (stored Floats.Scope.new fs))), intoSameF (Floats.Scope.new (List.size fs)) (wide Floats.Scope.new32 fs) h (stored Floats.Scope.new (lmap h (stored Floats.Scope.new32 fs)))
  , intoSameF (Floats.Scope.new16 (List.size fs)) (wide Floats.Scope.new16 fs) h (stored Floats.Scope.new16 (lmap h (stored Floats.Scope.new16 fs))), intoSameF (Floats.Scope.new16 (List.size fs)) (wide Floats.Scope.new fs) h (stored Floats.Scope.new16 (lmap h (stored Floats.Scope.new fs))), intoSameF (Floats.Scope.new32 (List.size fs)) (wide Floats.Scope.new16 fs) h (stored Floats.Scope.new32 (lmap h (stored Floats.Scope.new16 fs)))
  , -- in place, and from an offset
    let
      d = packed Nats.Scope.new8 big
      k = Loop.Sink.run (Loop.Sink.into d 0 (Loop.map f (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze d))))
      (k, toList d) Universal.== (n, stored Nats.Scope.new8 (lmap f (stored Nats.Scope.new8 big)))
  , let
      d = Ints.Scope.new16 (n + 10)
      MutablePrimitiveArray.fill d 0 (n + 10) -7
      k = Loop.Sink.run (Loop.Sink.into d 5 (Loop.map g (Loop.fromArray (wide Ints.Scope.new32 bigInts))))
      (k, toList d) Universal.== (n, stored Ints.Scope.new16 ([-7, -7, -7, -7, -7] List.++ lmap g (stored Ints.Scope.new32 bigInts) List.++ [-7, -7, -7, -7, -7]))
  , -- a row at a time, each element from a place the loop works out
    let
      rows = 12
      cols = 25
      a = wide Nats.Scope.new16 big
      i = Loop.range rows
      j = Loop.expand (Loop.map (_ -> cols) i)
      d = Nats.Scope.new8 n
      k = Loop.Sink.run (Loop.Sink.into d 0 (Loop.map f (Loop.read a (Loop.zipWith (r c -> r * cols + (cols - 1 - c)) (Loop.broadcast i j) j))))
      rev = lmap (t -> match List.at ((t Nat./ cols) * cols + (cols - 1 - Nat.mod t cols)) (stored Nats.Scope.new16 big) with
        Some x -> f x
        None -> 0) (upTo n)
      (k, toList d) Universal.== (n, stored Nats.Scope.new8 rev)
  ]

> Scope.run do try storesAgree
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + intoSame    : MutablePrimitiveArray g a
                  -> PrimitiveArray a
                  -> (a ->{h} a)
                  -> [a]
                  ->{g, Exception} Boolean
  + intoSameF   : MutablePrimitiveArray g Float
                  -> PrimitiveArray Float
                  -> (Float ->{h} Float)
                  -> [Float]
                  ->{g, Exception} Boolean
  + storesAgree : '{Exception, Scope s} [Boolean]

  Run `update` to apply these changes to your codebase.

    58 | > Scope.run do try storesAgree
           ⧩
           Right
             [ true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             , true
             ]
```

``` ucm :hide
scratch/main> update
```

Again, enough times for the JIT to compile what it compiles.

``` unison
use Nat + - * == <

repeated : Nat -> '{g, Exception} [Boolean] ->{g, Exception} Boolean
repeated n f =
  all = cases
    [] -> true
    b +: bs -> b && all bs
  go i ok = if i == n then ok else go (i + 1) (ok && all (f ()))
  go 0 true

-- single reads and writes, in loops the JIT compiles
narrowSums : '{Scope s, Exception} (Nat, Int, Float, Float)
narrowSums = do
  n = 2000
  a = Nats.Scope.new8 n
  b = Ints.Scope.new16 n
  c = Floats.Scope.new32 n
  d = Floats.Scope.new16 n
  fillAll i =
    if i == n then ()
    else
      MutablePrimitiveArray.write a i (i * 3)
      MutablePrimitiveArray.write b i (Int.fromRepresentation (i * 40) Int.- +30000)
      MutablePrimitiveArray.write c i (Nat.toFloat i Float./ 3.0)
      MutablePrimitiveArray.write d i (Nat.toFloat i Float./ 3.0)
      fillAll (i + 1)
  fillAll 0
  sums i w x y z =
    if i == n then (w, x, y, z)
    else sums (i + 1) (w + MutablePrimitiveArray.read a i) (x Int.+ MutablePrimitiveArray.read b i) (y Float.+ MutablePrimitiveArray.read c i) (z Float.+ MutablePrimitiveArray.read d i)
  sums 0 0 +0 0.0 0.0

> Scope.run do try do repeated 30 loopsAgree
> Scope.run do try do repeated 30 sortsAgree
> Scope.run do try do repeated 30 shapesAgree
> Scope.run do try do repeated 30 storesAgree
> Scope.run do try do
    first = narrowSums ()
    again i = if i == 40 then true else (narrowSums () Universal.== first) && again (i + 1)
    (first, again 0)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + narrowSums : '{Exception, Scope s} (Nat, Int, Float, Float)
  + repeated   : Nat
                 -> '{g, Exception} [Boolean]
                 ->{g, Exception} Boolean

  Run `update` to apply these changes to your codebase.

    33 | > Scope.run do try do repeated 30 loopsAgree
           ⧩
           Right true

    34 | > Scope.run do try do repeated 30 sortsAgree
           ⧩
           Right true

    35 | > Scope.run do try do repeated 30 shapesAgree
           ⧩
           Right true

    36 | > Scope.run do try do repeated 30 storesAgree
           ⧩
           Right true

    37 | > Scope.run do try do
           ⧩
           Right
             ( ( 252360
               , -8220480
               , 666333.3333130181
               , 666333.4997558594
               )
             , true
             )
```

``` ucm :hide
scratch/main> update
```

## Arithmetic of 32-bit and 16-bit floats

`Float.round32` gives the Float nearest its argument that 32 bits hold, which is what a
write into an array of 32-bit Floats stores and a read gives back; `Float.round16` the same
for 16 bits. An operation followed by one is that operation of 32-bit (or 16-bit) floats, so
a function written with them computes what a program of those floats would, and a loop of
it into an array of that width can work in elements of that width. Each loop is checked
against the same function over a list.

``` unison
use Nat + - * == <

roundsAgree : '{Scope s, Exception} [Boolean]
roundsAgree = do
  n = 300
  bits = Float.toRepresentation
  fs = lmap (i -> Nat.toFloat (i * 7919 + 13) Float./ 7.0) (upTo n) List.++ [0.1, 1.0e40, -1.0e40, 1.0e-50, 16777217.0, 0.0 Float./ 0.0, 0.0 Float.* -1.0, 65520.0, 65519.9, 1.0e-8, 3.0e-45]
  k = List.size fs
  wide new xs = MutablePrimitiveArray.unsafeFreeze (packed new xs)
  c32 x = Float.round32 (Float.round32 (x Float.* 1.1) Float.+ 0.3)
  c16 x = Float.round16 (Float.round16 (x Float.* 1.1) Float.+ 0.3)
  [ lmap bits (lmap Float.round32 fs) Universal.== lmap bits (stored Floats.Scope.new32 fs),
    lmap bits (lmap Float.round16 fs) Universal.== lmap bits (stored Floats.Scope.new16 fs),
    intoSameF (Floats.Scope.new32 k) (wide Floats.Scope.new32 fs) c32 (stored Floats.Scope.new32 (lmap c32 (stored Floats.Scope.new32 fs))),
    intoSameF (Floats.Scope.new k) (wide Floats.Scope.new fs) c32 (lmap c32 fs),
    intoSameF (Floats.Scope.new16 k) (wide Floats.Scope.new16 fs) c16 (stored Floats.Scope.new16 (lmap c16 (stored Floats.Scope.new16 fs))),
    intoSameF (Floats.Scope.new k) (wide Floats.Scope.new32 fs) c16 (lmap c16 (stored Floats.Scope.new32 fs)),
    intoSameF (Floats.Scope.new32 k) (wide Floats.Scope.new16 fs) c32 (stored Floats.Scope.new32 (lmap c32 (stored Floats.Scope.new16 fs))) ]

> Scope.run do try roundsAgree
> Scope.run do try do repeated 30 roundsAgree
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + roundsAgree : '{Exception, Scope s} [Boolean]

  Run `update` to apply these changes to your codebase.

    20 | > Scope.run do try roundsAgree
           ⧩
           Right [true, true, true, true, true, true, true]

    21 | > Scope.run do try do repeated 30 roundsAgree
           ⧩
           Right true
```
