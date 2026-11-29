# Numeric arrays

Packed arrays of `Float`, `Int`, `Nat` and `Boolean` (`docs/design/numeric.md`). Each
section has a known answer. The transcript is run with the JIT off and on, and the output
must be the same (`scripts/proofs/transcripts.sh`).

This transcript uses only builtins, so it runs in an empty codebase.

``` ucm :hide
scratch/main> builtins.mergeio
```

A few definitions the base library would normally provide, and a way to catch a failure.

``` unison :hide
use Nat + - == <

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

-- write f 0, f 1, ..., f (n - 1) into the first n elements
tabulate : MutablePrimitiveArray g a -> Nat -> (Nat -> a) ->{g, Exception} ()
tabulate arr n f =
  go i = if i == n then () else
    MutablePrimitiveArray.write arr i (f i)
    go (i + 1)
  go 0

toList : MutablePrimitiveArray g a ->{g} [a]
toList arr = PrimitiveArray.toList (MutablePrimitiveArray.freeze arr)
```

``` ucm :hide
scratch/main> update
```

## Creating, reading and writing

The constructors fill with zero, or `false` for `Bits`.

``` unison
use Nat == + -
use MutablePrimitiveArray read write size

zeros : '{g} ([Float], [Int], [Nat], [Boolean])
zeros = do
  ( toList (Floats.new 3), toList (Ints.new 3), toList (Nats.new 3), toList (Bits.new 3) )

> Scope.run zeros

readWrite : '{g} Either Text ([Float], [Int], [Nat], [Boolean])
readWrite = do try do
  fs = Floats.new 4
  is = Ints.new 4
  ns = Nats.new 4
  bs = Bits.new 70
  tabulate fs 4 (i -> Nat.toFloat i Float.* 1.5)
  tabulate is 4 (i -> Int.negate (Nat.toInt i))
  tabulate ns 4 (i -> Nat.pow 10 (i Nat.* 5))
  tabulate bs 70 (i -> Nat.mod i 3 == 0)
  write ns 3 18446744073709551615
  (toList fs, toList is, toList ns, [read bs 0, read bs 1, read bs 63, read bs 64, read bs 69])

> Scope.run readWrite

-- the sizes, and an empty array of each kind
sizes : '{g} [Nat]
sizes = do [size (Floats.new 0), size (Ints.new 1), size (Nats.new 1000), size (Bits.new 65)]

> Scope.run sizes
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + readWrite : 'Either Text ([Float], [Int], [Nat], [Boolean])
  + sizes     : '[Nat]
  + zeros     : '([Float], [Int], [Nat], [Boolean])

  Run `update` to apply these changes to your codebase.

    8 | > Scope.run zeros
          ⧩
          ( [0.0, 0.0, 0.0]
          , [+0, +0, +0]
          , [0, 0, 0]
          , [false, false, false]
          )

    23 | > Scope.run readWrite
           ⧩
           Right
             ( [0.0, 1.5, 3.0, 4.5]
             , [+0, -1, -2, -3]
             , [1, 100000, 10000000000, 18446744073709551615]
             , [true, false, true, false, true]
             )

    29 | > Scope.run sizes
           ⧩
           [0, 1, 1000, 65]
```

An index out of range raises.

``` unison
use Nat == + -
use MutablePrimitiveArray read write

outOfRange : '{g} [Either Text ()]
outOfRange = do
  fs = Floats.new 4
  bs = Bits.new 64
  [ try '(ignore (read fs 4)),
    try '(write fs 4 1.0),
    try '(ignore (read bs 64)),
    try '(write bs 100 true),
    try '(ignore (read (Ints.new 0) 0)) ]

ignore : a -> ()
ignore _ = ()

> Scope.run outOfRange
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + ignore     : a -> ()
  + outOfRange : '[Either Text ()]

  Run `update` to apply these changes to your codebase.

    17 | > Scope.run outOfRange
           ⧩
           [ Left
               "MutablePrimitiveArray.read: array index out of bounds"
           , Left
               "MutablePrimitiveArray.write: array index out of bounds"
           , Left
               "MutablePrimitiveArray.read: array index out of bounds"
           , Left
               "MutablePrimitiveArray.write: array index out of bounds"
           , Left
               "MutablePrimitiveArray.read: array index out of bounds"
           ]
```

## Floats are stored as their bits

`-0.0`, the infinities and NaN go in and come out unchanged.

``` unison
use Nat == + -
use MutablePrimitiveArray read write

specials : '{g} Either Text [Float]
specials = do try do
  fs = Floats.new 5
  write fs 0 -0.0
  write fs 1 (1.0 Float./ 0.0)
  write fs 2 (-1.0 Float./ 0.0)
  write fs 3 5.0e-324
  write fs 4 1.7976931348623157e308
  toList fs

> Scope.run specials

-- NaN survives: it is the only value not equal to itself
nanBack : '{g} Either Text Boolean
nanBack = do try do
  fs = Floats.new 1
  write fs 0 (0.0 Float./ 0.0)
  x = read fs 0
  Boolean.not (Float.eq x x)

> Scope.run nanBack

> Float.toRepresentation (Scope.run do
    fs = Floats.new 1
    match try '(write fs 0 -0.0) with _ -> ()
    match try '(read fs 0) with
      Right x -> x
      Left _ -> 1.0)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + nanBack  : 'Either Text Boolean
  + specials : 'Either Text [Float]

  Run `update` to apply these changes to your codebase.

    14 | > Scope.run specials
           ⧩
           Right
             [ -0.0
             , Infinity
             , -Infinity
             , 5.0e-324
             , 1.7976931348623157e308
             ]

    24 | > Scope.run nanBack
           ⧩
           Right true

    26 | > Float.toRepresentation (Scope.run do
           ⧩
           9223372036854775808
```

## copyTo and fill

`copyTo dst dOff src sOff len`; the ranges may overlap, as with `memmove`.

``` unison
use Nat == + -
use MutablePrimitiveArray copyTo fill

copies : '{g} Either Text ([Nat], [Nat], [Nat])
copies = do try do
  a = Nats.new 8
  tabulate a 8 (i -> i)
  b = Nats.new 8
  copyTo b 2 a 0 4
  -- overlapping, both directions
  c = Nats.new 8
  tabulate c 8 (i -> i)
  copyTo c 2 c 0 6
  d = Nats.new 8
  tabulate d 8 (i -> i)
  copyTo d 0 d 2 6
  (toList b, toList c, toList d)

> Scope.run copies

-- Bits at offsets that are not multiples of 64, overlapping
bitCopies : '{g} Either Text ([Boolean], [Boolean])
bitCopies = do try do
  a = Bits.new 10
  tabulate a 10 (i -> Nat.mod i 2 == 0)
  copyTo a 3 a 0 6
  b = Bits.new 200
  tabulate b 200 (i -> Nat.mod i 7 == 0)
  copyTo b 1 b 64 128
  (toList a, PrimitiveArray.toList (MutablePrimitiveArray.freeze b) |> List.take 20)

(|>) : a -> (a -> b) -> b
a |> f = f a

> Scope.run bitCopies

fills : '{g} Either Text ([Float], [Boolean])
fills = do try do
  a = Floats.new 5
  fill a 1 3 2.5
  b = Bits.new 130
  fill b 60 10 true
  (toList a, List.drop 58 (toList b) |> List.take 14)

> Scope.run fills

copyErrors : '{g} [Either Text ()]
copyErrors = do
  a = Nats.new 4
  b = Nats.new 8
  [ try '(copyTo a 0 b 0 5),
    try '(copyTo b 6 a 0 4),
    try '(copyTo a 18446744073709551615 b 0 2),
    try '(fill a 2 3 0),
    try '(copyTo a 4 b 8 0) ]

> Scope.run copyErrors
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + bitCopies  : 'Either Text ([Boolean], [Boolean])
  + copies     : 'Either Text ([Nat], [Nat], [Nat])
  + copyErrors : '[Either Text ()]
  + fills      : 'Either Text ([Float], [Boolean])
  + (|>)       : a -> (a ->{g} b) ->{g} b

  Run `update` to apply these changes to your codebase.

    19 | > Scope.run copies
           ⧩
           Right
             ( [0, 0, 0, 1, 2, 3, 0, 0]
             , [0, 1, 0, 1, 2, 3, 4, 5]
             , [2, 3, 4, 5, 6, 7, 6, 7]
             )

    35 | > Scope.run bitCopies
           ⧩
           Right
             ( [ true
               , false
               , true
               , true
               , false
               , true
               , false
               , true
               , false
               , false
               ]
             , [ true
               , false
               , false
               , false
               , false
               , false
               , false
               , true
               , false
               , false
               , false
               , false
               , false
               , false
               , true
               , false
               , false
               , false
               , false
               , false
               ]
             )

    45 | > Scope.run fills
           ⧩
           Right
             ( [0.0, 2.5, 2.5, 2.5, 0.0]
             , [ false
               , false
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
               , false
               , false
               ]
             )

    57 | > Scope.run copyErrors
           ⧩
           [ Left
               "MutablePrimitiveArray.copyTo: array index out of bounds"
           , Left
               "MutablePrimitiveArray.copyTo: array index out of bounds"
           , Left
               "MutablePrimitiveArray.copyTo: array index out of bounds"
           , Left
               "MutablePrimitiveArray.fill: array index out of bounds"
           , Right()
           ]
```

## Bits.count

``` unison
use Nat == + -
use MutablePrimitiveArray.Bits count

counts : '{g} Either Text [Nat]
counts = do try do
  b = Bits.new 300
  tabulate b 300 (i -> Nat.mod i 3 == 0)
  [count b 0 300, count b 1 2, count b 0 0, count b 63 2, count b 5 250, count b 299 1]

> Scope.run counts

> Scope.run do try '(count (Bits.new 10) 5 6)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + counts : 'Either Text [Nat]

  Run `update` to apply these changes to your codebase.

    10 | > Scope.run counts
           ⧩
           Right [100, 0, 0, 1, 83, 0]

    12 | > Scope.run do try '(count (Bits.new 10) 5 6)
           ⧩
           Left
             "MutablePrimitiveArray.Bits.count: array index out of bounds"
```

## freeze, thaw and their unsafe versions

`freeze` and `thaw` copy; `unsafeFreeze` and `unsafeThaw` share.

``` unison
use Nat == + -
use MutablePrimitiveArray freeze thaw unsafeFreeze unsafeThaw write

sharing : '{g} Either Text ([Int], [Int], [Int], [Int])
sharing = do try do
  a = Ints.new 2
  copied = freeze a
  shared = unsafeFreeze a
  write a 0 +7
  t = thaw copied
  write t 1 +8
  u = unsafeThaw copied
  write u 1 -9
  (PrimitiveArray.toList copied, PrimitiveArray.toList shared, toList t, toList u)

> Scope.run sharing
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + sharing : 'Either Text ([Int], [Int], [Int], [Int])

  Run `update` to apply these changes to your codebase.

    16 | > Scope.run sharing
           ⧩
           Right ([+0, -9], [+7, +0], [+0, +8], [+0, -9])
```

## PrimitiveArray values

Built from lists, compared, printed, hashed and serialized like other values.

``` unison
use Nat == + -
fs = PrimitiveArray.Floats.fromList [1.0, -0.0, 2.5]
ns = PrimitiveArray.Nats.fromList [3, 1, 4, 1, 5]
bs = PrimitiveArray.Bits.fromList [true, false, true, true]

> (fs, ns, bs, PrimitiveArray.Ints.fromList [+1, -2])
> (PrimitiveArray.size ns, PrimitiveArray.size (PrimitiveArray.Ints.fromList []))
> (ns === PrimitiveArray.Nats.fromList [3, 1, 4, 1, 5], ns === PrimitiveArray.Nats.fromList [3, 1, 4])
> Universal.compare ns (PrimitiveArray.Nats.fromList [3, 1, 5])
> Universal.compare (PrimitiveArray.Nats.fromList []) ns

(===) : a -> a -> Boolean
a === b = a Universal.== b

roundTrip : a ->{IO} Boolean
roundTrip x = match Value.deserialize (Value.serialize (Value.value x)) with
  Right v -> match Value.load v with
    Right y -> x Universal.== y
    Left _ -> false
  Left _ -> false

roundTrips : '{IO} (Boolean, Boolean, Boolean)
roundTrips = do (roundTrip fs, roundTrip ns, roundTrip bs)

-- a change to the serialized form changes these
> (Universal.murmurHash fs, Universal.murmurHash bs)
> Value.serialize (Value.value ns)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + (===)      : a -> a -> Boolean
  + bs         : PrimitiveArray Boolean
  + fs         : PrimitiveArray Float
  + ns         : PrimitiveArray Nat
  + roundTrip  : a ->{IO} Boolean
  + roundTrips : '{IO} (Boolean, Boolean, Boolean)

  Run `update` to apply these changes to your codebase.

    6 | > (fs, ns, bs, PrimitiveArray.Ints.fromList [+1, -2])
          ⧩
          ( Floats.fromList [1.0, -0.0, 2.5]
          , Nats.fromList [3, 1, 4, 1, 5]
          , Bits.fromList [true, false, true, true]
          , Ints.fromList [+1, -2]
          )

    7 | > (PrimitiveArray.size ns, PrimitiveArray.size (PrimitiveArray.Ints.fromList []))
          ⧩
          (5, 0)

    8 | > (ns === PrimitiveArray.Nats.fromList [3, 1, 4, 1, 5], ns === PrimitiveArray.Nats.fromList [3, 1, 4])
          ⧩
          (true, false)

    9 | > Universal.compare ns (PrimitiveArray.Nats.fromList [3, 1, 5])
          ⧩
          -1

    10 | > Universal.compare (PrimitiveArray.Nats.fromList []) ns
           ⧩
           -1

    26 | > (Universal.murmurHash fs, Universal.murmurHash bs)
           ⧩
           (17645215700537024695, 12474868999519063821)

    27 | > Value.serialize (Value.value ns)
           ⧩
           0xs00000004031130160000000000000003000000000000000100000000000000040000000000000001000000000000000500000000000000
```

``` ucm
scratch/main> run roundTrips

  (true, true, true)
```

## Float.mulAdd

`Float.mulAdd a b c` is `a * b + c` with one rounding.

``` unison
> (Float.mulAdd 0.1 10.0 -1.0, 0.1 Float.* 10.0 Float.- 1.0)
> Float.mulAdd 2.0 3.0 4.0
> Float.mulAdd 1.0e308 10.0 -1.0e308
> Float.toRepresentation (Float.mulAdd -0.0 1.0 0.0)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > (Float.mulAdd 0.1 10.0 -1.0, 0.1 Float.* 10.0 Float.- 1.0)
          ⧩
          (5.551115123125783e-17, 0.0)

    2 | > Float.mulAdd 2.0 3.0 4.0
          ⧩
          10.0

    3 | > Float.mulAdd 1.0e308 10.0 -1.0e308
          ⧩
          Infinity

    4 | > Float.toRepresentation (Float.mulAdd -0.0 1.0 0.0)
          ⧩
          0
```
