# Numeric arrays

Packed numeric arrays (`unison-runtime/src/Unison/Runtime/PrimitiveArray/README.md`): their constructors, reads and writes,
copies, sorts, searches and gathers, which are builtins, and the higher-order operations
(`map`, `zipWith`, `zipWith3`, `filter`, `filter.indices`, `foldLeft`, `reduce`, `scan`,
`convolve` and `scatterWith`), which were builtins and are each defined here as the loop
that replaced it (`L.map` and the rest, below; `unison-runtime/src/Unison/Runtime/Loop/README.md`). The answers
are the ones the builtins gave, except in "Checks before writing", where a loop's rules
differ: a destination that partly overlaps an input is not an error (a run reads
everything before it writes anything), and a failure names `Loop.read`, `Loop.Sink.into` or
`Loop.Sink.scatterWith`. A loop reads immutable arrays, so each operation reads its inputs
through `unsafeFreeze` views of them: the run reads every element before it writes any, so
a view of an array the run writes is safe within the run.

This transcript uses only builtins, so it runs in an empty codebase.

``` ucm :hide
scratch/main> builtins.mergeio

scratch/main> load unison-runtime/src/Unison/Runtime/Loop/library.u

scratch/main> update
```

A few definitions the base library would normally provide, and a way to catch a failure.

``` unison :hide
use Nat + - == <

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

-- write f 0, f 1, ..., f (n - 1) into the first n elements
tabulate : MutablePrimitiveArray g a -> Nat -> (Nat -> a) ->{g, Exception} ()
tabulate arr n f =
  go i = if i == n then () else
    MutablePrimitiveArray.write arr i (f i)
    go (i + 1)
  go 0

toList : MutablePrimitiveArray g a ->{g} [a]
toList arr = PrimitiveArray.toList (MutablePrimitiveArray.freeze arr)

ignore : a -> ()
ignore _ = ()

-- the array as an immutable one, without a copy: safe while nothing writes it but the run
-- that reads it
view : MutablePrimitiveArray g a ->{g} PrimitiveArray a
view a = MutablePrimitiveArray.unsafeFreeze a
```

``` ucm :hide
scratch/main> update
```

The higher-order builtins as loops (the derived operations are the reference's,
`unison-runtime/src/Unison/Runtime/Loop/reference.u`).

``` unison :hide
Loop.range : Nat -> Loop p (Nest One) Nat
Loop.range n = Loop.expand (Loop.scalar n)

Loop.fromArray : PrimitiveArray a -> Nat -> Nat -> Loop p (Nest One) a
Loop.fromArray a off n = Loop.read a (Loop.map (i -> off Nat.+ i) (Loop.range n))

Loop.compact : Loop p d a -> Loop p (Nest d) a
Loop.compact l = Loop.broadcast l (Loop.expand (Loop.map (_ -> 1) l))

Loop.positions : (a -> Boolean) -> Loop p d a -> Loop p (Nest d) Nat
Loop.positions keep l = Loop.compact (Loop.zipWith (_ i -> i) (Loop.filter keep l) (Loop.index l))

Loop.convolve :
  (b -> k -> a -> b) -> b -> PrimitiveArray k -> Nat -> Nat -> PrimitiveArray a -> Nat -> Nat -> Loop p (Nest One) b
Loop.convolve step z kernel kOff kLen x xOff len =
  i = Loop.range len
  j = Loop.expand (Loop.map (_ -> kLen) i)
  ks = Loop.read kernel (Loop.map (t -> kOff Nat.+ t) j)
  xs = Loop.read x (Loop.zipWith (o t -> xOff Nat.+ o Nat.+ t) (Loop.broadcast i j) j)
  Loop.foldLeft z (acc -> cases (k, v) -> step acc k v) (Loop.zipWith (x y -> (x, y)) ks xs)

L.map : (a -> b) -> MutablePrimitiveArray g b -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat ->{g, Exception} ()
L.map f d dOff a aOff n = ignore (Loop.Sink.run (Loop.Sink.into d dOff (Loop.map f (Loop.fromArray (view a) aOff n))))

L.zipWith : (a -> b -> c) -> MutablePrimitiveArray g c -> Nat -> MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g b -> Nat -> Nat ->{g, Exception} ()
L.zipWith f d dOff a aOff b bOff n =
  ignore (Loop.Sink.run (Loop.Sink.into d dOff (Loop.zipWith f (Loop.fromArray (view a) aOff n) (Loop.fromArray (view b) bOff n))))

L.zipWith3 : (a -> b -> c -> e) -> MutablePrimitiveArray g e -> Nat -> MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g b -> Nat -> MutablePrimitiveArray g c -> Nat -> Nat ->{g, Exception} ()
L.zipWith3 f d dOff a aOff b bOff c cOff n =
  ab = Loop.zipWith (x y -> (x, y)) (Loop.fromArray (view a) aOff n) (Loop.fromArray (view b) bOff n)
  ignore (Loop.Sink.run (Loop.Sink.into d dOff (Loop.zipWith (cases (x, y) -> z -> f x y z) ab (Loop.fromArray (view c) cOff n))))

L.filter : (a -> Boolean) -> MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat ->{g, Exception} Nat
L.filter p d dOff a aOff n = Loop.Sink.run (Loop.Sink.into d dOff (Loop.compact (Loop.filter p (Loop.fromArray (view a) aOff n))))

L.filter.indices : (a -> Boolean) -> MutablePrimitiveArray g Nat -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat ->{g, Exception} Nat
L.filter.indices p d dOff a aOff n = Loop.Sink.run (Loop.Sink.into d dOff (Loop.positions p (Loop.fromArray (view a) aOff n)))

L.foldLeft : b -> (b -> a -> b) -> MutablePrimitiveArray g a -> Nat -> Nat ->{g, Exception} b
L.foldLeft z f a off n = Loop.run (Loop.foldLeft z f (Loop.fromArray (view a) off n))

L.reduce : a -> (a -> a -> a) -> MutablePrimitiveArray g a -> Nat -> Nat ->{g, Exception} a
L.reduce z f a off n = Loop.run (Loop.reduce z f (Loop.fromArray (view a) off n))

L.scan : a -> (a -> a -> a) -> MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat ->{g, Exception} ()
L.scan z f d dOff a aOff n = ignore (Loop.Sink.run (Loop.Sink.into d dOff (Loop.scan z f (Loop.fromArray (view a) aOff n))))

-- the builtin checks each index against the window's length
L.scatterWith : (a -> b -> a) -> MutablePrimitiveArray g a -> Nat -> Nat -> MutablePrimitiveArray g b -> Nat -> MutablePrimitiveArray g Nat -> Nat -> Nat ->{g, Exception} ()
L.scatterWith f dst dOff dLen src sOff idx iOff n =
  at i = if Nat.lt i dLen then dOff Nat.+ i else MutablePrimitiveArray.size dst
  Loop.Sink.run (Loop.Sink.scatterWith f dst (Loop.map at (Loop.fromArray (view idx) iOff n)) (Loop.fromArray (view src) sOff n))

L.convolve : (b -> k -> a -> b) -> b -> MutablePrimitiveArray g b -> Nat -> MutablePrimitiveArray g k -> Nat -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat ->{g, Exception} ()
L.convolve step z d dOff kernel kOff kLen x xOff len =
  ignore (Loop.Sink.run (Loop.Sink.into d dOff (Loop.convolve step z (view kernel) kOff kLen (view x) xOff len)))
```

``` ucm :hide
scratch/main> update
```

## Creating, reading and writing

The constructors fill with zero, or `false` for `Bits`.

``` unison
use Nat == + -
use MutablePrimitiveArray read write size

zeros : '{Scope s} ([Float], [Int], [Nat], [Boolean])
zeros = do
  ( toList (Floats.Scope.new 3), toList (Ints.Scope.new 3), toList (Nats.Scope.new 3), toList (Bits.Scope.new 3) )

> Scope.run zeros

readWrite : '{Scope s} Either Text ([Float], [Int], [Nat], [Boolean])
readWrite = do try do
  fs = Floats.Scope.new 4
  is = Ints.Scope.new 4
  ns = Nats.Scope.new 4
  bs = Bits.Scope.new 70
  tabulate fs 4 (i -> Nat.toFloat i Float.* 1.5)
  tabulate is 4 (i -> Int.negate (Nat.toInt i))
  tabulate ns 4 (i -> Nat.pow 10 (i Nat.* 5))
  tabulate bs 70 (i -> Nat.mod i 3 == 0)
  write ns 3 18446744073709551615
  (toList fs, toList is, toList ns, [read bs 0, read bs 1, read bs 63, read bs 64, read bs 69])

> Scope.run readWrite

-- the sizes, and an empty array of each kind
sizes : '{Scope s} [Nat]
sizes = do [size (Floats.Scope.new 0), size (Ints.Scope.new 1), size (Nats.Scope.new 1000), size (Bits.Scope.new 65)]

> Scope.run sizes
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + readWrite : '{Scope s} Either
                  Text ([Float], [Int], [Nat], [Boolean])
  + sizes     : '{Scope s} [Nat]
  + zeros     : '{Scope s} ([Float], [Int], [Nat], [Boolean])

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

outOfRange : '{Scope s} [Either Text ()]
outOfRange = do
  fs = Floats.Scope.new 4
  bs = Bits.Scope.new 64
  [ try '(ignore (read fs 4)),
    try '(write fs 4 1.0),
    try '(ignore (read bs 64)),
    try '(write bs 100 true),
    try '(ignore (read (Ints.Scope.new 0) 0)) ]

> Scope.run outOfRange
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + outOfRange : '{Scope s} [Either Text ()]

  Run `update` to apply these changes to your codebase.

    14 | > Scope.run outOfRange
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

specials : '{Scope s} Either Text [Float]
specials = do try do
  fs = Floats.Scope.new 5
  write fs 0 -0.0
  write fs 1 (1.0 Float./ 0.0)
  write fs 2 (-1.0 Float./ 0.0)
  write fs 3 5.0e-324
  write fs 4 1.7976931348623157e308
  toList fs

> Scope.run specials

-- NaN survives: it is the only value not equal to itself
nanBack : '{Scope s} Either Text Boolean
nanBack = do try do
  fs = Floats.Scope.new 1
  write fs 0 (0.0 Float./ 0.0)
  x = read fs 0
  Boolean.not (Float.eq x x)

> Scope.run nanBack

> Float.toRepresentation (Scope.run do
    fs = Floats.Scope.new 1
    match try '(write fs 0 -0.0) with _ -> ()
    match try '(read fs 0) with
      Right x -> x
      Left _ -> 1.0)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + nanBack  : '{Scope s} Either Text Boolean
  + specials : '{Scope s} Either Text [Float]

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

copies : '{Scope s} Either Text ([Nat], [Nat], [Nat])
copies = do try do
  a = Nats.Scope.new 8
  tabulate a 8 (i -> i)
  b = Nats.Scope.new 8
  copyTo b 2 a 0 4
  -- overlapping, both directions
  c = Nats.Scope.new 8
  tabulate c 8 (i -> i)
  copyTo c 2 c 0 6
  d = Nats.Scope.new 8
  tabulate d 8 (i -> i)
  copyTo d 0 d 2 6
  (toList b, toList c, toList d)

> Scope.run copies

-- Bits at offsets that are not multiples of 64, overlapping
bitCopies : '{Scope s} Either Text ([Boolean], [Boolean])
bitCopies = do try do
  a = Bits.Scope.new 10
  tabulate a 10 (i -> Nat.mod i 2 == 0)
  copyTo a 3 a 0 6
  b = Bits.Scope.new 200
  tabulate b 200 (i -> Nat.mod i 7 == 0)
  copyTo b 1 b 64 128
  (toList a, PrimitiveArray.toList (MutablePrimitiveArray.freeze b) |> List.take 20)

(|>) : a -> (a -> b) -> b
a |> f = f a

> Scope.run bitCopies

fills : '{Scope s} Either Text ([Float], [Boolean])
fills = do try do
  a = Floats.Scope.new 5
  fill a 1 3 2.5
  b = Bits.Scope.new 130
  fill b 60 10 true
  (toList a, List.drop 58 (toList b) |> List.take 14)

> Scope.run fills

copyErrors : '{Scope s} [Either Text ()]
copyErrors = do
  a = Nats.Scope.new 4
  b = Nats.Scope.new 8
  [ try '(copyTo a 0 b 0 5),
    try '(copyTo b 6 a 0 4),
    try '(copyTo a 18446744073709551615 b 0 2),
    try '(fill a 2 3 0),
    try '(copyTo a 4 b 8 0) ]

> Scope.run copyErrors
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + bitCopies  : '{Scope s} Either Text ([Boolean], [Boolean])
  + copies     : '{Scope s} Either Text ([Nat], [Nat], [Nat])
  + copyErrors : '{Scope s} [Either Text ()]
  + fills      : '{Scope s} Either Text ([Float], [Boolean])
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

counts : '{Scope s} Either Text [Nat]
counts = do try do
  b = Bits.Scope.new 300
  tabulate b 300 (i -> Nat.mod i 3 == 0)
  [count b 0 300, count b 1 2, count b 0 0, count b 63 2, count b 5 250, count b 299 1]

> Scope.run counts

> Scope.run do try '(count (Bits.Scope.new 10) 5 6)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + counts : '{Scope s} Either Text [Nat]

  Run `update` to apply these changes to your codebase.

    10 | > Scope.run counts
           ⧩
           Right [100, 0, 0, 1, 83, 0]

    12 | > Scope.run do try '(count (Bits.Scope.new 10) 5 6)
           ⧩
           Left
             "MutablePrimitiveArray.Bits.count: array index out of bounds"
```

## freeze, thaw and their unsafe versions

`freeze` and `thaw` copy; `unsafeFreeze` and `unsafeThaw` share.

``` unison
use Nat == + -
use MutablePrimitiveArray freeze unsafeFreeze write
use MutablePrimitiveArray.Scope thaw unsafeThaw

sharing : '{Scope s} Either Text ([Int], [Int], [Int], [Int])
sharing = do try do
  a = Ints.Scope.new 2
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

  + sharing : '{Scope s} Either
                Text ([Int], [Int], [Int], [Int])

  Run `update` to apply these changes to your codebase.

    17 | > Scope.run sharing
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
           (11161955011526277880, 2153556228763403940)

    27 | > Value.serialize (Value.value ns)
           ⧩
           0xs00000004031130520000000000000003000000000000000100000000000000040000000000000001000000000000000500000000000000
```

``` ucm
scratch/main> run roundTrips

  (true, true, true)
```

`PrimitiveArray.read` reads one element; out of range, it raises. The loops below run often
enough for the JIT to compile them, which reads Floats, Ints and Nats inline (and Bits through
the call-out).

``` unison
use Nat + -
pSum : PrimitiveArray Nat ->{Exception} Nat
pSum a =
  go i acc = if Nat.lt i (PrimitiveArray.size a) then go (i + 1) (acc + PrimitiveArray.read a i) else acc
  go 0 0

pFSum : PrimitiveArray Float ->{Exception} Float
pFSum a =
  go i acc = if Nat.lt i (PrimitiveArray.size a) then go (i + 1) (acc Float.+ PrimitiveArray.read a i) else acc
  go 0 0.0

pISum : PrimitiveArray Int ->{Exception} Int
pISum a =
  go i acc = if Nat.lt i (PrimitiveArray.size a) then go (i + 1) (acc Int.+ PrimitiveArray.read a i) else acc
  go 0 +0

pCount : PrimitiveArray Boolean ->{Exception} Nat
pCount a =
  go i acc = if Nat.lt i (PrimitiveArray.size a) then go (i + 1) (if PrimitiveArray.read a i then acc + 1 else acc) else acc
  go 0 0

repeatSum : Nat -> (Nat ->{g} Nat) ->{g} Nat
repeatSum n f = repeatFold n 0 (Nat.+) f

repeatFold : Nat -> z -> (z -> z -> z) -> (Nat ->{g} z) ->{g} z
repeatFold n z op f =
  go k acc = if Nat.lt k n then go (k + 1) (op acc (f k)) else acc
  go 0 z

> try do repeatSum 300 (k -> pSum (PrimitiveArray.Nats.fromList [k, 1, 2, 3]))
> try do repeatFold 300 0.0 (Float.+) (k -> pFSum (PrimitiveArray.Floats.fromList [Nat.toFloat k, 0.5, 0.25]))
> try do repeatFold 300 +0 (Int.+) (k -> pISum (PrimitiveArray.Ints.fromList [Int.negate (Nat.toInt k), +1]))
> try do repeatSum 300 (k -> pCount (PrimitiveArray.Bits.fromList [Nat.eq (Nat.mod k 2) 0, true, false]))
> repeatSum 300 (k -> match try do PrimitiveArray.read (PrimitiveArray.Nats.fromList [k]) (Nat.mod k 3) with
    Left msg -> if Text.eq msg "PrimitiveArray.read: array index out of bounds" then 1000 else 0
    Right x -> x)

-- writes of each kind in a compiled loop, across a Bits word boundary, read back
bitsWritten : Nat ->{Exception} Nat
bitsWritten k = Scope.run do
  bs = MutablePrimitiveArray.Bits.Scope.new 130
  ns = MutablePrimitiveArray.Nats.Scope.new 130
  go i = if Nat.lt i 130 then
           MutablePrimitiveArray.write bs i (Nat.eq (Nat.mod (i + k) 3) 0)
           MutablePrimitiveArray.write ns i (i + k)
           go (i + 1)
         else ()
  go 0
  -- an element set, then cleared
  MutablePrimitiveArray.write bs 64 true
  MutablePrimitiveArray.write bs 64 false
  count i acc = if Nat.lt i 130 then
                  count (i + 1) (if MutablePrimitiveArray.read bs i then acc + MutablePrimitiveArray.read ns i else acc)
                else acc
  count 0 0

> try do repeatSum 300 bitsWritten
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + bitsWritten : Nat ->{Exception} Nat
  + pCount      : PrimitiveArray Boolean ->{Exception} Nat
  + pFSum       : PrimitiveArray Float ->{Exception} Float
  + pISum       : PrimitiveArray Int ->{Exception} Int
  + pSum        : PrimitiveArray Nat ->{Exception} Nat
  + repeatFold  : Nat
                  -> z
                  -> (z -> z -> z)
                  -> (Nat ->{g} z)
                  ->{g} z
  + repeatSum   : Nat -> (Nat ->{g} Nat) ->{g} Nat

  Run `update` to apply these changes to your codebase.

    30 | > try do repeatSum 300 (k -> pSum (PrimitiveArray.Nats.fromList [k, 1, 2, 3]))
           ⧩
           Right 46650

    31 | > try do repeatFold 300 0.0 (Float.+) (k -> pFSum (PrimitiveArray.Floats.fromList [Nat.toFloat k, 0.5, 0.25]))
           ⧩
           Right 45075.0

    32 | > try do repeatFold 300 +0 (Int.+) (k -> pISum (PrimitiveArray.Ints.fromList [Int.negate (Nat.toInt k), +1]))
           ⧩
           Right -44550

    33 | > try do repeatSum 300 (k -> pCount (PrimitiveArray.Bits.fromList [Nat.eq (Nat.mod k 2) 0, true, false]))
           ⧩
           Right 450

    34 | > repeatSum 300 (k -> match try do PrimitiveArray.read (PrimitiveArray.Nats.fromList [k]) (Nat.mod k 3) with
           ⧩
           214850

    57 | > try do repeatSum 300 bitsWritten
           ⧩
           Right 2760450
```

## Casts and bytes

`Floats.toRepresentation` and the rest give an array's words as another kind (the bits of
each `Float`, `Int` or `Nat`), as `Float.toRepresentation` does for one, sharing the array's
bytes (`numeric-borrowed-arrays.md`). `Floats.fromRepresentation` raises for Nats stored in 8
bits, since there are no 8-bit Floats. `Nats.fromBytes64be` and `le` read 8 bytes to a `Nat`, the
most significant first or last, as `Bytes.decodeNat64be` does, and fail on a length that
isn't a multiple of 8; `Bytes.fromNats64be` and `le` go back.

``` unison
fs2 = PrimitiveArray.Floats.fromList [1.0, -2.5, 0.0]
is2 = PrimitiveArray.Ints.fromList [+1, -1]
raw = Bytes.fromList [0, 0, 0, 0, 0, 0, 1, 2, 255, 0, 0, 0, 0, 0, 0, 0]

> PrimitiveArray.Floats.toRepresentation fs2
> PrimitiveArray.toList (PrimitiveArray.Floats.toRepresentation fs2) Universal.== [Float.toRepresentation 1.0, Float.toRepresentation -2.5, Float.toRepresentation 0.0]
> try do PrimitiveArray.Floats.fromRepresentation (PrimitiveArray.Floats.toRepresentation fs2) Universal.== fs2
> PrimitiveArray.Ints.toRepresentation is2
> PrimitiveArray.Ints.fromRepresentation (PrimitiveArray.Ints.toRepresentation is2) Universal.== is2
> try do PrimitiveArray.Nats.fromBytes64be raw
> try do PrimitiveArray.Nats.fromBytes64le raw
> try do Bytes.fromNats64be (PrimitiveArray.Nats.fromBytes64be raw) Universal.== raw
> try do Bytes.fromNats64le (PrimitiveArray.Nats.fromBytes64le raw) Universal.== raw
> Bytes.fromNats64be (PrimitiveArray.Nats.fromList [258, 7]) Universal.== (Bytes.encodeNat64be 258 Bytes.++ Bytes.encodeNat64be 7)
> Bytes.fromNats64le (PrimitiveArray.Nats.fromList [258, 7]) Universal.== (Bytes.encodeNat64le 258 Bytes.++ Bytes.encodeNat64le 7)
> try do PrimitiveArray.Nats.fromBytes64be (Bytes.fromList [1, 2, 3])
> try do PrimitiveArray.Nats.fromBytes64le Bytes.empty
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + fs2 : PrimitiveArray Float
  + is2 : PrimitiveArray Int
  + raw : Bytes

  Run `update` to apply these changes to your codebase.

    5 | > PrimitiveArray.Floats.toRepresentation fs2
          ⧩
          Nats.fromList
            [4607182418800017408, 13836183955189006336, 0]

    6 | > PrimitiveArray.toList (PrimitiveArray.Floats.toRepresentation fs2) Universal.== [Float.toRepresentation 1.0, Float.toRepresentation -2.5, Float.toRepresentation 0.0]
          ⧩
          true

    7 | > try do PrimitiveArray.Floats.fromRepresentation (PrimitiveArray.Floats.toRepresentation fs2) Universal.== fs2
          ⧩
          Right true

    8 | > PrimitiveArray.Ints.toRepresentation is2
          ⧩
          Nats.fromList [1, 18446744073709551615]

    9 | > PrimitiveArray.Ints.fromRepresentation (PrimitiveArray.Ints.toRepresentation is2) Universal.== is2
          ⧩
          true

    10 | > try do PrimitiveArray.Nats.fromBytes64be raw
           ⧩
           Right (Nats.fromList [258, 18374686479671623680])

    11 | > try do PrimitiveArray.Nats.fromBytes64le raw
           ⧩
           Right (Nats.fromList [144396663052566528, 255])

    12 | > try do Bytes.fromNats64be (PrimitiveArray.Nats.fromBytes64be raw) Universal.== raw
           ⧩
           Right true

    13 | > try do Bytes.fromNats64le (PrimitiveArray.Nats.fromBytes64le raw) Universal.== raw
           ⧩
           Right true

    14 | > Bytes.fromNats64be (PrimitiveArray.Nats.fromList [258, 7]) Universal.== (Bytes.encodeNat64be 258 Bytes.++ Bytes.encodeNat64be 7)
           ⧩
           true

    15 | > Bytes.fromNats64le (PrimitiveArray.Nats.fromList [258, 7]) Universal.== (Bytes.encodeNat64le 258 Bytes.++ Bytes.encodeNat64le 7)
           ⧩
           true

    16 | > try do PrimitiveArray.Nats.fromBytes64be (Bytes.fromList [1, 2, 3])
           ⧩
           Left
             "PrimitiveArray.Nats.fromBytes64be: the length isn't a multiple of 8"

    17 | > try do PrimitiveArray.Nats.fromBytes64le Bytes.empty
           ⧩
           Right (Nats.fromList [])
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

# The operations

Each operation runs its generic loop, which calls the function once per element (no function
is recognized yet). The loops are compared against models over lists, written from the
definitions in `unison-runtime/src/Unison/Runtime/PrimitiveArray/README.md`, on pseudo-random inputs of many lengths and offsets.

``` unison :hide
use Nat + - * == <
use List ++

at : Nat -> [a] -> a
at i xs = match List.at i xs with
  Some x -> x
  None -> bug ("at", i)

-- [a, a + 1, ..., b - 1]
range : Nat -> Nat -> [Nat]
range a b =
  go acc i = if i == a then acc else go (List.cons (i - 1) acc) (i - 1)
  if b < a then [] else go [] b

lmap : (a -> b) -> [a] -> [b]
lmap f xs =
  go acc i = if i == List.size xs then acc else go (List.snoc acc (f (at i xs))) (i + 1)
  go [] 0

lfoldl : b -> (b -> a -> b) -> [a] -> b
lfoldl z f xs =
  go acc i = if i == List.size xs then acc else go (f acc (at i xs)) (i + 1)
  go z 0

lfilter : (a -> Boolean) -> [a] -> [a]
lfilter p xs = lfoldl [] (acc x -> if p x then List.snoc acc x else acc) xs

lall : (a -> Boolean) -> [a] -> Boolean
lall p xs = lfoldl true (acc x -> if acc then p x else false) xs

setAt : Nat -> a -> [a] -> [a]
setAt i v xs = List.take i xs ++ [v] ++ List.drop (i + 1) xs

-- n pseudo-random Nats below 2^31 from a seed
rand : Nat -> Nat -> [Nat]
rand seed n =
  go acc s i = if i == n then acc else
    s' = s * 6364136223846793005 + 1442695040888963407
    go (List.snoc acc (Nat.shiftRight s' 33)) s' (i + 1)
  go [] seed 0

randFloats : Nat -> Nat -> [Float]
randFloats seed n = lmap (x -> Nat.toFloat x Float./ 1000.0 Float.- 1000000.0) (rand seed n)

natsOf xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList xs)

intsOf xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Ints.fromList xs)

floatsOf xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Floats.fromList xs)

bitsOf xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Bits.fromList xs)

-- reduce, as the Loop README defines it: eight lanes, rounds of tree(16), a step-down, the lanes
-- combined in a fixed tree, then the last elements in order
reduceModel : a -> (a -> a -> a) -> [a] -> a
reduceModel z f xs =
  n = List.size xs
  lanes2 as bs = lmap (j -> f (at j as) (at j bs)) (range 0 8)
  tree k i =
    if k == 1 then lmap (j -> at (i + j) xs) (range 0 8)
    else lanes2 (tree (Nat.shiftRight k 1) i) (tree (Nat.shiftRight k 1) (i + 4 * k))
  finish acc i =
    a j = at j acc
    s = f (f (f (a 0) (a 4)) (f (a 2) (a 6))) (f (f (a 1) (a 5)) (f (a 3) (a 7)))
    lfoldl s f (List.drop i xs)
  down acc i k =
    if k == 0 then finish acc i
    else if n - i < 8 * k then down acc i (Nat.shiftRight k 1)
    else down (lanes2 acc (tree k i)) (i + 8 * k) (Nat.shiftRight k 1)
  rounds acc i = if n - i < 128 then down acc i 8 else rounds (lanes2 acc (tree 16 i)) (i + 128)
  rounds (lmap (_ -> z) (range 0 8)) 0

-- scan, as the Loop README defines it: each block of 8 by a three-step tree, joined to the running
-- value; a last block of fewer than 8 the same tree as far as it goes
scanModel : a -> (a -> a -> a) -> [a] -> [a]
scanModel z f xs =
  n = List.size xs
  blocks c i out =
    if i == n then out
    else
      m = if n - i < 8 then n - i else 8
      lanes = range 0 m
      p0 = lmap (j -> at (i + j) xs) lanes
      p1 = lmap (j -> if Nat.mod j 2 == 1 then f (at (j - 1) p0) (at j p0) else at j p0) lanes
      p2 = lmap (j ->
             if (j == 2) || (j == 3) then f (at 1 p1) (at j p1)
             else if (j == 6) || (j == 7) then f (at 5 p1) (at j p1)
             else at j p1) lanes
      p3 = lmap (j -> if 3 < j then f (at 3 p2) (at j p2) else at j p2) lanes
      outs = lmap (x -> f c x) p3
      blocks (at (m - 1) outs) (i + m) (out ++ outs)
  blocks z 0 []

convolveModel : (b -> k -> a -> b) -> b -> [k] -> [a] -> Nat -> [b]
convolveModel step z ks xs len =
  lmap (i -> lfoldl z (acc t -> step acc (at t ks) (at (i + t) xs)) (range 0 (List.size ks))) (range 0 len)

scatterModel : (a -> b -> a) -> [a] -> [Nat] -> [b] -> [a]
scatterModel f dst idx src =
  lfoldl dst (d i -> setAt (at i idx) (f (at (at i idx) d) (at i src)) d) (range 0 (List.size idx))

-- a stable insertion sort by a strict order
sortModel : (a -> a -> Boolean) -> [a] -> [a]
sortModel lt xs =
  insert sorted x =
    go i = if i == List.size sorted then List.snoc sorted x
           else if lt x (at i sorted) then List.take i sorted ++ [x] ++ List.drop i sorted
           else go (i + 1)
    go 0
  lfoldl [] insert xs

-- the PrimitiveArray README's float order: -0.0 before +0.0, every NaN equal and after +inf
isNaN : Float -> Boolean
isNaN x = Boolean.not (Float.eq x x)

floatLt : Float -> Float -> Boolean
floatLt a b =
  if isNaN a then false
  else if isNaN b then true
  else if Float.eq a b then (Float.toRepresentation a == 9223372036854775808) && (Float.toRepresentation b == 0)
  else Float.lt a b

-- neither associative nor commutative: every grouping and order gives a different answer
mix : Nat -> Nat -> Nat
mix a b = a * 1000003 + b

(===) : a -> a -> Boolean
a === b = a Universal.== b

-- the operations written as loops over read and write, never compiled or recognized
handFilter : (a -> Boolean) -> MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat ->{g, Exception} Nat
handFilter p dst d src s n =
  go i k = if i == n then k else
    x = MutablePrimitiveArray.read src (s + i)
    if p x then
      MutablePrimitiveArray.write dst (d + k) x
      go (i + 1) (k + 1)
    else go (i + 1) k
  go 0 0

handMap : (a -> b) -> MutablePrimitiveArray g b -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat ->{g, Exception} ()
handMap f dst d src s n =
  go i = if i == n then () else
    MutablePrimitiveArray.write dst (d + i) (f (MutablePrimitiveArray.read src (s + i)))
    go (i + 1)
  go 0

handZip : (a -> b -> c) -> MutablePrimitiveArray g c -> Nat -> MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g b -> Nat -> Nat ->{g, Exception} ()
handZip f dst d a ao b bo n =
  go i = if i == n then () else
    MutablePrimitiveArray.write dst (d + i) (f (MutablePrimitiveArray.read a (ao + i)) (MutablePrimitiveArray.read b (bo + i)))
    go (i + 1)
  go 0

handZip3 : (a -> b -> c -> e) -> MutablePrimitiveArray g e -> Nat -> MutablePrimitiveArray g a -> Nat -> MutablePrimitiveArray g b -> Nat -> MutablePrimitiveArray g c -> Nat -> Nat ->{g, Exception} ()
handZip3 f dst d a ao b bo c co n =
  go i = if i == n then () else
    MutablePrimitiveArray.write dst (d + i) (f (MutablePrimitiveArray.read a (ao + i)) (MutablePrimitiveArray.read b (bo + i)) (MutablePrimitiveArray.read c (co + i)))
    go (i + 1)
  go 0
```

``` ucm :hide
scratch/main> update
```

## map, zipWith and zipWith3

``` unison
use Nat + - * == <
use L map zipWith zipWith3 filter foldLeft reduce scan convolve scatterWith

maps : '{Scope s} Either Text ([Nat], [Float], [Nat], [Int])
maps = do try do
  a = natsOf [1, 2, 3, 4, 5]
  b = natsOf [0, 0, 0, 0, 0, 0]
  map (x -> x * 10) b 1 a 0 5
  -- a different element type out
  fs = Floats.Scope.new 3
  map Nat.toFloat fs 0 a 2 3
  -- exactly in place
  map (x -> x + 100) a 0 a 0 5
  c = intsOf [+1, +2, +3]
  zipWith (x y -> Int.fromRepresentation x Int.+ y) c 0 a 1 c 0 3
  (toList b, toList fs, toList a, toList c)

> Scope.run maps

-- against the model, at every length up to 40 and some offsets
mapsAgree : '{Scope s} Either Text Boolean
mapsAgree = do try do
  check n =
    xs = rand n (n + 8)
    ys = rand (n + 100) (n + 8)
    zs = rand (n + 200) (n + 8)
    a = natsOf xs
    b = natsOf ys
    c = natsOf zs
    d = Nats.Scope.new (n + 9)
    map (x -> x * 3 + 1) d 2 a 3 n
    m1 = List.take n (List.drop 2 (toList d)) === lmap (x -> x * 3 + 1) (List.take n (List.drop 3 xs))
    zipWith (x y -> x * 7 - y) d 1 a 5 b 2 n
    m2 = List.take n (List.drop 1 (toList d)) === lmap (i -> at (i + 5) xs * 7 - at (i + 2) ys) (range 0 n)
    zipWith3 (x y z -> x * y + z) d 0 a 0 b 1 c 7 n
    m3 = List.take n (toList d) === lmap (i -> at i xs * at (i + 1) ys + at (i + 7) zs) (range 0 n)
    m1 && m2 && m3
  lall check (range 0 41)

> Scope.run mapsAgree
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + maps      : '{Scope s} Either
                  Text ([Nat], [Float], [Nat], [Int])
  + mapsAgree : '{Scope s} Either Text Boolean

  Run `update` to apply these changes to your codebase.

    18 | > Scope.run maps
           ⧩
           Right
             ( [0, 10, 20, 30, 40, 50]
             , [3.0, 4.0, 5.0]
             , [101, 102, 103, 104, 105]
             , [+103, +105, +107]
             )

    40 | > Scope.run mapsAgree
           ⧩
           Right true
```

## filter and L.filter.indices

``` unison
use Nat + - * == <
use L map zipWith zipWith3 filter foldLeft reduce scan convolve scatterWith

filters : '{Scope s} Either Text (Nat, [Nat], Nat, [Nat], Nat, [Nat])
filters = do try do
  a = natsOf [3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5]
  d = Nats.Scope.new 11
  k = filter (x -> Nat.mod x 2 == 1) d 0 a 0 11
  ix = Nats.Scope.new 11
  j = L.filter.indices (x -> 4 < x) ix 0 a 0 11
  -- exactly in place
  k2 = filter (x -> x < 5) a 2 a 2 9
  (k, List.take k (toList d), j, List.take j (toList ix), k2, toList a)

> Scope.run filters

filtersAgree : '{Scope s} Either Text Boolean
filtersAgree = do try do
  check n =
    xs = rand (n * 3) n
    p x = Nat.mod x 3 == 0
    d = Nats.Scope.new n
    k = filter p d 0 (natsOf xs) 0 n
    ix = Nats.Scope.new n
    j = L.filter.indices p ix 0 (natsOf xs) 0 n
    (List.take k (toList d) === lfilter p xs)
      && (List.take j (toList ix) === lfilter (i -> p (at i xs)) (range 0 n))
  lall check (range 0 70)

> Scope.run filtersAgree
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + filters      : '{Scope s} Either
                     Text (Nat, [Nat], Nat, [Nat], Nat, [Nat])
  + filtersAgree : '{Scope s} Either Text Boolean

  Run `update` to apply these changes to your codebase.

    15 | > Scope.run filters
           ⧩
           Right
             ( 8
             , [3, 1, 1, 5, 9, 5, 3, 5]
             , 5
             , [4, 5, 7, 8, 10]
             , 4
             , [3, 1, 4, 1, 2, 3, 2, 6, 5, 3, 5]
             )

    30 | > Scope.run filtersAgree
           ⧩
           Right true
```

## foldLeft and reduce

`foldLeft` is left to right. `reduce` combines in the tree order the Loop README defines, for any
function: with a function that is neither associative nor commutative, every grouping and every
order gives a different answer, so agreeing with the model at every length shows the order is
the defined one.

``` unison
use Nat + - * == <
use L map zipWith zipWith3 filter foldLeft reduce scan convolve scatterWith

folds : '{Scope s} Either Text (Nat, Nat, Nat)
folds = do try do
  a = natsOf [1, 2, 3, 4, 5]
  (foldLeft 7 mix a 0 5, foldLeft 7 mix a 2 0, reduce 0 (Nat.+) a 1 4)

> Scope.run folds

-- the lengths that cross every step: the tail, each step of the step-down, the rounds
reduceAgrees : '{Scope s} Either Text [Nat]
reduceAgrees = do try do
  lens = range 0 300 ++ [383, 384, 511, 512, 1000, 1027, 2047]
  xs = rand 42 2060
  a = natsOf xs
  lfilter (n ->
    Boolean.not ((reduce 7 mix a 5 n == reduceModel 7 mix (List.take n (List.drop 5 xs)))
                 && (foldLeft 7 mix a 5 n == lfoldl 7 mix (List.take n (List.drop 5 xs))))) lens

> Scope.run reduceAgrees

-- the float sum; the sum of nothing is -0.0, the identity of Float.+
floatSums : '{Scope s} Either Text (Boolean, Nat, Nat)
floatSums = do try do
  xs = randFloats 7 1000
  a = floatsOf xs
  ( Float.eq (reduce -0.0 (Float.+) a 0 1000) (reduceModel -0.0 (Float.+) xs),
    Float.toRepresentation (reduce -0.0 (Float.+) a 0 0),
    Float.toRepresentation (reduce -0.0 (Float.+) (floatsOf [-0.0, -0.0]) 0 2) )

> Scope.run floatSums
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + floatSums    : '{Scope s} Either Text (Boolean, Nat, Nat)
  + folds        : '{Scope s} Either Text (Nat, Nat, Nat)
  + reduceAgrees : '{Scope s} Either Text [Nat]

  Run `update` to apply these changes to your codebase.

    9 | > Scope.run folds
          ⧩
          Right (6495865109028413464, 7, 14)

    21 | > Scope.run reduceAgrees
           ⧩
           Right []

    32 | > Scope.run floatSums
           ⧩
           Right
             (true, 9223372036854775808, 9223372036854775808)
```

## scan

Inclusive, in the block order the Loop README defines.

``` unison
use Nat + - * == <
use L map zipWith zipWith3 filter foldLeft reduce scan convolve scatterWith

scans : '{Scope s} Either Text ([Nat], [Nat])
scans = do try do
  a = natsOf (range 1 11)
  d = Nats.Scope.new 10
  scan 0 (Nat.+) d 0 a 0 10
  -- exactly in place
  scan 100 (Nat.+) a 0 a 0 10
  (toList d, toList a)

> Scope.run scans

scanAgrees : '{Scope s} Either Text [Nat]
scanAgrees = do try do
  xs = rand 9 300
  bad n =
    d = Nats.Scope.new n
    scan 7 mix d 0 (natsOf xs) 3 n
    Boolean.not (toList d === scanModel 7 mix (List.take n (List.drop 3 xs)))
  lfilter bad (range 0 120 ++ [255, 256, 290])

> Scope.run scanAgrees
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + scanAgrees : '{Scope s} Either Text [Nat]
  + scans      : '{Scope s} Either Text ([Nat], [Nat])

  Run `update` to apply these changes to your codebase.

    13 | > Scope.run scans
           ⧩
           Right
             ( [1, 3, 6, 10, 15, 21, 28, 36, 45, 55]
             , [ 101
               , 103
               , 106
               , 110
               , 115
               , 121
               , 128
               , 136
               , 145
               , 155
               ]
             )

    24 | > Scope.run scanAgrees
           ⧩
           Right []
```

## convolve

``` unison
use Nat + - * == <
use L map zipWith zipWith3 filter foldLeft reduce scan convolve scatterWith

convolutions : '{Scope s} Either Text ([Float], [Float], Boolean)
convolutions = do try do
  k = floatsOf [0.25, 0.5, 0.25]
  x = floatsOf [0.0, 4.0, 8.0, 4.0, 0.0, 0.0]
  d = Floats.Scope.new 4
  convolve (acc k x -> Float.mulAdd k x acc) 0.0 d 0 k 0 3 x 0 4
  e = Floats.Scope.new 4
  convolve (acc k x -> acc Float.+ k Float.* x) 0.0 e 0 k 0 3 x 0 4
  -- an order-sensitive step, against the model
  ks = rand 1 5
  xs = rand 2 40
  out = Nats.Scope.new 30
  step acc k x = mix (mix acc k) x
  convolve step 3 out 0 (natsOf ks) 0 5 (natsOf xs) 4 30
  (toList d, toList e, toList out === convolveModel step 3 ks (List.drop 4 xs) 30)

> Scope.run convolutions
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + convolutions : '{Scope s} Either
                     Text ([Float], [Float], Boolean)

  Run `update` to apply these changes to your codebase.

    20 | > Scope.run convolutions
           ⧩
           Right
             ([4.0, 6.0, 4.0, 1.0], [4.0, 6.0, 4.0, 1.0], true)
```

## compress, gather, gatherOr, scatterWith

``` unison
use Nat + - * == <
use MutablePrimitiveArray compress gather gatherOr
use L scatterWith

gathers : '{Scope s} Either Text (Nat, [Nat], [Float], [Float], [Nat], [Nat])
gathers = do try do
  src = natsOf [10, 11, 12, 13, 14, 15]
  m = bitsOf [true, false, false, true, true, false]
  d = Nats.Scope.new 6
  k = compress d 0 m 0 src 0 6
  fs = floatsOf [0.5, 1.5, 2.5, 3.5]
  ix = natsOf [3, 0, 3, 1]
  g1 = Floats.Scope.new 4
  gather g1 0 fs 0 4 ix 0 4
  -- out of range in the slice (sLen 2): the default
  g2 = Floats.Scope.new 4
  gatherOr -1.0 g2 0 fs 1 2 ix 0 4
  -- scatter-add, a histogram of bins
  hist = Nats.Scope.new 4
  bins = natsOf [0, 2, 2, 3, 2, 0]
  scatterWith (Nat.+) hist 0 4 (natsOf [1, 1, 1, 1, 1, 1]) 0 bins 0 6
  -- duplicates apply in index order
  ord = natsOf [0, 0]
  scatterWith (acc x -> acc * 10 + x) ord 0 2 (natsOf [1, 2, 3, 4]) 0 (natsOf [1, 1, 0, 1]) 0 4
  (k, List.take k (toList d), toList g1, toList g2, toList hist, toList ord)

> Scope.run gathers

scatterAgrees : '{Scope s} Either Text Boolean
scatterAgrees = do try do
  check n =
    idx = lmap (x -> Nat.mod x 7) (rand n n)
    src = rand (n + 1) n
    dst = rand (n + 2) 7
    d = natsOf dst
    scatterWith mix d 0 7 (natsOf src) 0 (natsOf idx) 0 n
    toList d === scatterModel mix dst idx src
  lall check (range 0 50)

> Scope.run scatterAgrees

indices : '{Scope s} Either Text (Nat, [Nat], [Nat])
indices = do try do
  m = bitsOf (lmap (i -> Nat.mod i 5 == 0) (range 0 70))
  ix = Nats.Scope.new 70
  k = Bits.indices ix 0 m 3 67
  r = Nats.Scope.new 5
  Nats.range r 0 7 3 5
  (k, List.take k (toList ix), toList r)

> Scope.run indices
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + gathers       : '{Scope s} Either
                      Text
                      ( Nat,
                        [Nat],
                        [Float],
                        [Float],
                        [Nat],
                        [Nat])
  + indices       : '{Scope s} Either Text (Nat, [Nat], [Nat])
  + scatterAgrees : '{Scope s} Either Text Boolean

  Run `update` to apply these changes to your codebase.

    27 | > Scope.run gathers
           ⧩
           Right
             ( 3
             , [10, 13, 14]
             , [3.5, 0.5, 3.5, 1.5]
             , [-1.0, 1.5, -1.0, 2.5]
             , [2, 0, 3, 1]
             , [3, 124]
             )

    40 | > Scope.run scatterAgrees
           ⧩
           Right true

    51 | > Scope.run indices
           ⧩
           Right
             ( 13
             , [ 2
               , 7
               , 12
               , 17
               , 22
               , 27
               , 32
               , 37
               , 42
               , 47
               , 52
               , 57
               , 62
               ]
             , [7, 10, 13, 16, 19]
             )
```

## Sorting

Stable, ascending or descending, in the PrimitiveArray README's float order: `-0.0` before `+0.0`, every
NaN equal to every other and after `+inf`.

``` unison
use Nat + - * == <
use MutablePrimitiveArray.Floats sort sort.descending sort.indices sort.descending.indices
use MutablePrimitiveArray.Floats min.index max.index search.indices smallest.indices largest.indices

nan = 0.0 Float./ 0.0
inf = 1.0 Float./ 0.0

specials = [3.0, nan, -0.0, inf, 0.0, -1.0, (-1.0 Float./ 0.0), -0.0, 3.0, nan]

-- NaNs print alike, so their positions show the order
floatSorts : '{Scope s} Either Text ([Float], [Float], [Nat], [Nat], (Nat, Nat), Boolean)
floatSorts = do try do
  n = List.size specials
  a = floatsOf specials
  s = Floats.Scope.new n
  sort s 0 a 0 n
  sd = Floats.Scope.new n
  sort.descending sd 0 a 0 n
  i = Nats.Scope.new n
  sort.indices i 0 a 0 n
  j = Nats.Scope.new n
  sort.descending.indices j 0 a 0 n
  bits xs = lmap Float.toRepresentation xs
  ( toList s, toList sd, toList i, toList j, (min.index a 0 n, max.index a 0 n),
    bits (toList s) === bits (sortModel floatLt specials) )

> Scope.run floatSorts

-- -0.0 before +0.0, shown by their bits
> Scope.run do try do
    s = Floats.Scope.new 2
    sort s 0 (floatsOf [0.0, -0.0]) 0 2
    lmap Float.toRepresentation (toList s)

searches : '{Scope s} Either Text ([Nat], [Nat], [Nat])
searches = do try do
  sorted = floatsOf [1.0, 2.0, 2.0, 3.0, inf, nan]
  qs = floatsOf [0.0, 2.0, 2.5, 3.0, 100.0, nan, (-1.0 Float./ 0.0)]
  r = Nats.Scope.new 7
  search.indices r 0 sorted 0 6 qs 0 7
  sm = Nats.Scope.new 3
  smallest.indices 3 sm 0 (floatsOf specials) 0 10
  lg = Nats.Scope.new 3
  largest.indices 3 lg 0 (floatsOf specials) 0 10
  (toList r, toList sm, toList lg)

> Scope.run searches

-- the other element types, against the model
otherSorts : '{Scope s} Either Text (Boolean, Boolean, [Int], [Boolean], [Nat])
otherSorts = do try do
  xs = rand 5 200
  s = Nats.Scope.new 200
  MutablePrimitiveArray.Nats.sort s 0 (natsOf xs) 0 200
  ok1 = toList s === sortModel (<) xs
  -- stable by key: sort indices by the low byte only, via gather
  keys = lmap (x -> Nat.mod x 16) xs
  ix = Nats.Scope.new 200
  MutablePrimitiveArray.Nats.sort.indices ix 0 (natsOf keys) 0 200
  ok2 = toList ix === sortModel (i j -> at i keys < at j keys) (range 0 200)
  is = intsOf [+5, -3, +0, -9223372036854775808, +9223372036854775807, -3]
  si = Ints.Scope.new 6
  MutablePrimitiveArray.Ints.sort.descending si 0 is 0 6
  bs = bitsOf [true, false, true, false, false]
  sb = Bits.Scope.new 5
  MutablePrimitiveArray.Bits.sort sb 0 bs 0 5
  bi = Nats.Scope.new 5
  MutablePrimitiveArray.Bits.sort.indices bi 0 bs 0 5
  (ok1, ok2, toList si, toList sb, toList bi)

> Scope.run otherSorts
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + floatSorts : '{Scope s} Either
                   Text
                   ( [Float],
                     [Float],
                     [Nat],
                     [Nat],
                     (Nat, Nat),
                     Boolean)
  + inf        : Float
  + nan        : Float
  + otherSorts : '{Scope s} Either
                   Text
                   (Boolean, Boolean, [Int], [Boolean], [Nat])
  + searches   : '{Scope s} Either Text ([Nat], [Nat], [Nat])
  + specials   : [Float]

  Run `update` to apply these changes to your codebase.

    27 | > Scope.run floatSorts
           ⧩
           Right
             ( [ -Infinity
               , -1.0
               , -0.0
               , -0.0
               , 0.0
               , 3.0
               , 3.0
               , Infinity
               , NaN
               , NaN
               ]
             , [ NaN
               , NaN
               , Infinity
               , 3.0
               , 3.0
               , 0.0
               , -0.0
               , -0.0
               , -1.0
               , -Infinity
               ]
             , [6, 5, 2, 7, 4, 0, 8, 3, 1, 9]
             , [1, 9, 3, 0, 8, 4, 2, 7, 5, 6]
             , (6, 1)
             , true
             )

    30 | > Scope.run do try do
           ⧩
           Right [9223372036854775808, 0]

    47 | > Scope.run searches
           ⧩
           Right ([0, 1, 3, 3, 4, 5, 0], [6, 5, 2], [1, 9, 3])

    71 | > Scope.run otherSorts
           ⧩
           Right
             ( true
             , true
             , [ +9223372036854775807
               , +5
               , +0
               , -3
               , -3
               , -9223372036854775808
               ]
             , [false, false, false, true, true]
             , [1, 3, 4, 0, 2]
             )
```

## Matrix product

`Floats.matrixMultiply c cOff a aOff b bOff m k n` writes the m by n product of `a` (m by k)
and `b` (k by n), each row-major from its offset. A BLAS library does it when the machine has
one, and a loop when it has none, so the last bits of a result can differ from one machine to
the next: the numbers here are whole, which every order of summing gives exactly.

``` unison
use Nat + - * / == <
use MutablePrimitiveArray read write
use MutablePrimitiveArray.Floats matrixMultiply

products : '{Scope s} Either Text ([Float], [Float], [Float], [Float])
products = do try do
  a = floatsOf [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]
  b = floatsOf [7.0, 8.0, 9.0, 10.0, 11.0, 12.0]
  -- 2 by 3 times 3 by 2, and 3 by 2 times 2 by 3
  c = Floats.Scope.new 4
  matrixMultiply c 0 a 0 b 0 2 3 2
  d = Floats.Scope.new 9
  matrixMultiply d 0 b 0 a 0 3 2 3
  -- from offsets: [2, 3] times [9, 10] as a column
  e = floatsOf [-1.0, -1.0, -1.0]
  matrixMultiply e 1 a 1 b 2 1 2 1
  -- nothing to sum: zeros
  z = floatsOf [5.0, 5.0, 5.0, 5.0]
  matrixMultiply z 0 a 0 b 0 2 0 2
  (toList c, toList d, toList e, toList z)

> Scope.run products

-- each output summed in order, from the definition
productModel : MutablePrimitiveArray g Float -> MutablePrimitiveArray g Float -> MutablePrimitiveArray g Float -> Nat -> Nat -> Nat ->{g, Exception} [Float]
productModel out a b m k n =
  cell i j t acc = if t == k then acc else cell i j (t + 1) (acc Float.+ read a (i * k + t) Float.* read b (t * n + j))
  go p = if p == m * n then () else
    write out p (cell (p / n) (Nat.mod p n) 0 0.0)
    go (p + 1)
  go 0
  toList out

-- larger ones, of several shapes, against the model; a matrix times itself
larger : '{Scope s} Either Text [Boolean]
larger = do try do
  one m k n =
    a = Floats.Scope.new (m * k)
    b = Floats.Scope.new (k * n)
    tabulate a (m * k) (i -> Nat.toFloat (Nat.mod (i * 7919) 10))
    tabulate b (k * n) (i -> 5.0 Float.- Nat.toFloat (Nat.mod (i * 104729) 13))
    c = Floats.Scope.new (m * n)
    matrixMultiply c 0 a 0 b 0 m k n
    toList c Universal.== productModel (Floats.Scope.new (m * n)) a b m k n
  sq =
    a = Floats.Scope.new 144
    tabulate a 144 (i -> Nat.toFloat (Nat.mod (i * 7919) 10))
    c = Floats.Scope.new 144
    matrixMultiply c 0 a 0 a 0 12 12 12
    toList c Universal.== productModel (Floats.Scope.new 144) a a 12 12 12
  [one 37 29 41, one 1 100 1, one 100 1 100, one 5 67 3, one 64 64 64, sq]

> Scope.run larger

-- a range outside its array (three), the destination over an input, the destination beside
-- an input in one array (allowed), a size past every array, and one that is fine
productRefusals : '{Scope s} [Either Text ()]
productRefusals = do
  a = floatsOf [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]
  b = floatsOf [7.0, 8.0, 9.0, 10.0, 11.0, 12.0]
  c = Floats.Scope.new 4
  [ try '(matrixMultiply c 0 a 0 b 0 2 3 3),
    try '(matrixMultiply c 1 a 0 b 0 2 3 2),
    try '(matrixMultiply c 0 a 0 b 1 2 3 2),
    try '(matrixMultiply a 0 a 2 b 0 2 2 2),
    try '(matrixMultiply b 4 a 0 b 0 1 2 2),
    try '(matrixMultiply c 0 a 0 b 0 9223372036854775808 2 2),
    try '(matrixMultiply c 0 a 0 b 0 2 3 2) ]

> Scope.run productRefusals
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + larger          : '{Scope s} Either Text [Boolean]
  + productModel    : MutablePrimitiveArray g Float
                      -> MutablePrimitiveArray g Float
                      -> MutablePrimitiveArray g Float
                      -> Nat
                      -> Nat
                      -> Nat
                      ->{g, Exception} [Float]
  + productRefusals : '{Scope s} [Either Text ()]
  + products        : '{Scope s} Either
                        Text
                        ([Float], [Float], [Float], [Float])

  Run `update` to apply these changes to your codebase.

    22 | > Scope.run products
           ⧩
           Right
             ( [58.0, 64.0, 139.0, 154.0]
             , [ 39.0
               , 54.0
               , 69.0
               , 49.0
               , 68.0
               , 87.0
               , 59.0
               , 82.0
               , 105.0
               ]
             , [-1.0, 48.0, -1.0]
             , [0.0, 0.0, 0.0, 0.0]
             )

    53 | > Scope.run larger
           ⧩
           Right [true, true, true, true, true, true]

    70 | > Scope.run productRefusals
           ⧩
           [ Left
               "MutablePrimitiveArray.Floats.matrixMultiply: array index out of bounds"
           , Left
               "MutablePrimitiveArray.Floats.matrixMultiply: array index out of bounds"
           , Left
               "MutablePrimitiveArray.Floats.matrixMultiply: array index out of bounds"
           , Left
               "MutablePrimitiveArray.Floats.matrixMultiply: the destination partly overlaps an input"
           , Right()
           , Left
               "MutablePrimitiveArray.Floats.matrixMultiply: array index out of bounds"
           , Right()
           ]
```

## Checks before writing

Every operation checks its slices before it writes anything, and a loop reads everything
before it writes anything, so its destination may overlap its inputs.

``` unison
use Nat + - * == <
use MutablePrimitiveArray gather compress
use L map zipWith zipWith3 filter foldLeft reduce scan convolve scatterWith

refusals : '{Scope s} [Either Text [Nat]]
refusals = do
  run : (MutablePrimitiveArray (Scope s) Nat ->{Scope s, Exception} ()) ->{Scope s} Either Text [Nat]
  run op =
    a = natsOf [1, 2, 3, 4, 5, 6]
    match try '(op a) with
      Left e -> Left e
      Right _ -> Right (toList a)
  [ -- a partial overlap
    run (a -> map (x -> x) a 1 a 0 4),
    -- exactly in place is allowed
    run (a -> map (x -> x * 2) a 0 a 0 6),
    run (a -> scan 0 (Nat.+) a 2 a 0 3),
    -- out of range
    run (a -> map (x -> x) a 4 a 0 3),
    run (a -> ignore (reduce 0 (Nat.+) a 2 5)),
    -- an index out of range: nothing is written
    run (a -> scatterWith (Nat.+) a 0 3 (natsOf [9, 9]) 0 (natsOf [0, 3]) 0 2),
    run (a -> gather a 0 (natsOf [7, 8]) 0 2 (natsOf [1, 0, 2]) 0 3),
    -- the destination of a scatter is disjoint from its source
    run (a -> scatterWith (Nat.+) a 0 3 a 2 (natsOf [0, 1]) 0 2),
    -- but may sit beside it
    run (a -> scatterWith (Nat.+) a 0 3 a 3 (natsOf [0, 1]) 0 2),
    -- compress may work exactly in place
    run (a -> ignore (compress a 0 (bitsOf [true, false, true]) 0 a 0 3)),
    run (a -> ignore (compress a 1 (bitsOf [true, false, true]) 0 a 0 3)),
    run (a -> ignore (MutablePrimitiveArray.Nats.min.index a 3 0)),
    run (a -> MutablePrimitiveArray.Nats.smallest.indices 4 a 0 (natsOf [1, 2]) 0 2) ]

> Scope.run refusals
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + refusals : '{Scope s} [Either Text [Nat]]

  Run `update` to apply these changes to your codebase.

    34 | > Scope.run refusals
           ⧩
           [ Right [1, 1, 2, 3, 4, 6]
           , Right [2, 4, 6, 8, 10, 12]
           , Right [1, 2, 1, 3, 6, 6]
           , Left "Loop.Sink.into: array index out of bounds"
           , Left "Loop.read: array index out of bounds"
           , Left
               "Loop.Sink.scatterWith: array index out of bounds"
           , Left
               "MutablePrimitiveArray.gather: array index out of bounds"
           , Right [4, 6, 3, 4, 5, 6]
           , Right [5, 7, 3, 4, 5, 6]
           , Right [1, 3, 3, 4, 5, 6]
           , Left
               "MutablePrimitiveArray.compress: the destination partly overlaps an input"
           , Left
               "MutablePrimitiveArray.Nats.min.index: array index out of bounds"
           , Left
               "MutablePrimitiveArray.Nats.smallest.indices: array index out of bounds"
           ]
```

# Recognized functions

An operation given a builtin it recognizes, such as `Float.+` or `Float.* 2.0`, runs a kernel
in place of its generic loop, with the same result. Each recognized builtin is compared here
with the same function wrapped in a lambda, which is not recognized, on inputs that include the
hard values: signed zeros, infinities, NaNs, subnormals, and the extremes of `Int` and `Nat`.
(NaNs print alike, so results are compared by their bits, where any two NaNs count as equal.)

``` unison
use Nat + - * == <
use L map zipWith zipWith3 filter foldLeft reduce scan convolve scatterWith

ok : Either Text a -> a
ok = cases
  Right a -> a
  Left e -> bug e

hardFloats : [Float]
hardFloats = specialFloats ++ randFloats 3 39

specialFloats : [Float]
specialFloats =
  [ 0.0, -0.0, 1.0, -1.0, 0.5, 1.5, 2.5, -2.5, 3.0, 1.0e300, -1.0e300, 1.0e-300, 5.0e-324,
    -5.0e-324, 2.2250738585072014e-308, 1.7976931348623157e308, 1.0 Float./ 0.0, -1.0 Float./ 0.0,
    0.0 Float./ 0.0, 9.007199254740993e15, 0.1, 0.2, 0.3, 123.456, -7.25 ]

hardNats : [Nat]
hardNats = [0, 1, 2, 3, 18446744073709551615, 18446744073709551614, 9223372036854775808, 9007199254740993, 4294967296] ++ rand 4 55

hardInts : [Int]
hardInts = lmap Int.fromRepresentation hardNats

-- the bits, NaNs made equal
fbits : [Float] -> [Nat]
fbits xs = lmap (x -> if isNaN x then 0 else Float.toRepresentation x) xs

-- every pair of the hard values, as two lists
pairs : [a] -> ([a], [a])
pairs xs = (lfoldl [] (acc x -> acc ++ lmap (_ -> x) xs) xs, lfoldl [] (acc _ -> acc ++ xs) xs)

floatZips : [Text]
floatZips =
  (as, bs) = pairs hardFloats
  n = List.size as
  run f = ok (Scope.run do try do
    d = Floats.Scope.new n
    zipWith f d 0 (floatsOf as) 0 (floatsOf bs) 0 n
    fbits (toList d))
  runH f = ok (Scope.run do try do
    d = Floats.Scope.new n
    handZip f d 0 (floatsOf as) 0 (floatsOf bs) 0 n
    fbits (toList d))
  check name f g = if run f === runH g then [] else [name]
  check "Float.+" (Float.+) (x y -> x Float.+ y)
    ++ check "Float.-" (Float.-) (x y -> x Float.- y)
    ++ check "Float.*" (Float.*) (x y -> x Float.* y)
    ++ check "Float./" (Float./) (x y -> x Float./ y)
    ++ check "Float.min" Float.min (x y -> Float.min x y)
    ++ check "Float.max" Float.max (x y -> Float.max x y)

> floatZips

natZips : [Text]
natZips =
  (as, bs) = pairs hardNats
  n = List.size as
  run f = ok (Scope.run do try do
    d = Nats.Scope.new n
    zipWith f d 0 (natsOf as) 0 (natsOf bs) 0 n
    toList d)
  runH f = ok (Scope.run do try do
    d = Nats.Scope.new n
    handZip f d 0 (natsOf as) 0 (natsOf bs) 0 n
    toList d)
  check name f g = if run f === runH g then [] else [name]
  check "Nat.+" (Nat.+) (x y -> x Nat.+ y)
    ++ check "Nat.*" (Nat.*) (x y -> x Nat.* y)
    ++ check "Nat.drop" Nat.drop (x y -> Nat.drop x y)
    ++ check "Nat.and" Nat.and (x y -> Nat.and x y)
    ++ check "Nat.or" Nat.or (x y -> Nat.or x y)
    ++ check "Nat.xor" Nat.xor (x y -> Nat.xor x y)

> natZips

intZips : [Text]
intZips =
  (as, bs) = pairs hardInts
  n = List.size as
  run f = ok (Scope.run do try do
    d = Ints.Scope.new n
    zipWith f d 0 (intsOf as) 0 (intsOf bs) 0 n
    toList d)
  runH f = ok (Scope.run do try do
    d = Ints.Scope.new n
    handZip f d 0 (intsOf as) 0 (intsOf bs) 0 n
    toList d)
  check name f g = if run f === runH g then [] else [name]
  check "Int.+" (Int.+) (x y -> x Int.+ y)
    ++ check "Int.-" (Int.-) (x y -> x Int.- y)
    ++ check "Int.*" (Int.*) (x y -> x Int.* y)
    ++ check "Int.and" Int.and (x y -> Int.and x y)
    ++ check "Int.or" Int.or (x y -> Int.or x y)
    ++ check "Int.xor" Int.xor (x y -> Int.xor x y)

> intZips

-- a builtin applied to a scalar: the scalar is its first argument
scalarMaps : [Text]
scalarMaps =
  n = List.size hardFloats
  runF f = ok (Scope.run do try do
    d = Floats.Scope.new n
    map f d 0 (floatsOf hardFloats) 0 n
    fbits (toList d))
  runFH f = ok (Scope.run do try do
    d = Floats.Scope.new n
    handMap f d 0 (floatsOf hardFloats) 0 n
    fbits (toList d))
  m = List.size hardNats
  runN f = ok (Scope.run do try do
    d = Nats.Scope.new m
    map f d 0 (natsOf hardNats) 0 m
    toList d)
  runNH f = ok (Scope.run do try do
    d = Nats.Scope.new m
    handMap f d 0 (natsOf hardNats) 0 m
    toList d)
  checkF name f g = if runF f === runFH g then [] else [name]
  checkN name f g = if runN f === runNH g then [] else [name]
  forF k =
    checkF "Float.- k" ((Float.-) k) (x -> k Float.- x)
      ++ checkF "Float./ k" ((Float./) k) (x -> k Float./ x)
      ++ checkF "Float.* k" ((Float.*) k) (x -> k Float.* x)
      ++ checkF "Float.min k" (Float.min k) (x -> Float.min k x)
      ++ checkF "Float.max k" (Float.max k) (x -> Float.max k x)
  forN k = checkN "Nat.drop k" (Nat.drop k) (x -> Nat.drop k x) ++ checkN "Nat.* k" ((Nat.*) k) (x -> k * x)
  ks = [0.0, -0.0, 2.0, 0.0 Float./ 0.0, 1.0 Float./ 0.0, 5.0e-324]
  lfoldl [] (acc k -> acc ++ forF k) ks ++ lfoldl [] (acc k -> acc ++ forN k) [0, 1, 7, 18446744073709551615]

> scalarMaps

conversions : [Text]
conversions =
  n = List.size hardNats
  run f = ok (Scope.run do try do
    d = Floats.Scope.new n
    map f d 0 (natsOf hardNats) 0 n
    fbits (toList d))
  runH f = ok (Scope.run do try do
    d = Floats.Scope.new n
    handMap f d 0 (natsOf hardNats) 0 n
    fbits (toList d))
  runI f = ok (Scope.run do try do
    d = Floats.Scope.new n
    map f d 0 (intsOf hardInts) 0 n
    fbits (toList d))
  runIH f = ok (Scope.run do try do
    d = Floats.Scope.new n
    handMap f d 0 (intsOf hardInts) 0 n
    fbits (toList d))
  runS f = ok (Scope.run do try do
    m = List.size hardFloats
    d = Floats.Scope.new m
    map f d 0 (floatsOf hardFloats) 0 m
    fbits (toList d))
  runSH f = ok (Scope.run do try do
    m = List.size hardFloats
    d = Floats.Scope.new m
    handMap f d 0 (floatsOf hardFloats) 0 m
    fbits (toList d))
  (if run Nat.toFloat === runH Nat.toFloat then [] else ["Nat.toFloat"])
    ++ (if runI Int.toFloat === runIH Int.toFloat then [] else ["Int.toFloat"])
    ++ (if runS Float.sqrt === runSH Float.sqrt then [] else ["Float.sqrt"])

> conversions

-- reduce and scan at the lengths that cross every step
foldsAndScans : [Nat]
foldsAndScans =
  lens = range 0 140 ++ [255, 256, 1000, 1027]
  xs = randFloats 77 1100 ++ hardFloats
  ns = rand 78 1100
  sumF n f = ok (Scope.run do try do Float.toRepresentation (reduce 0.25 f (floatsOf xs) 3 n))
  sumN n f = ok (Scope.run do try do reduce 9 f (natsOf ns) 2 n)
  scanF n f = ok (Scope.run do try do
    d = Floats.Scope.new n
    scan -0.0 f d 0 (floatsOf xs) 5 n
    fbits (toList d))
  scanN n f = ok (Scope.run do try do
    d = Nats.Scope.new n
    scan 3 f d 0 (natsOf ns) 1 n
    toList d)
  bad n =
    ok1 = sumF n (Float.+) == sumF n (x y -> x Float.+ y)
    ok2 = sumN n (Nat.+) == sumN n (x y -> x Nat.+ y)
    ok3 = sumN n (Nat.*) == sumN n (x y -> x Nat.* y)
    ok4 = scanF n (Float.+) === scanF n (x y -> x Float.+ y)
    ok5 = scanN n (Nat.+) === scanN n (x y -> x Nat.+ y)
    Boolean.not (ok1 && ok2 && ok3 && ok4 && ok5)
  lfilter bad lens

> foldsAndScans
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + conversions   : [Text]
  + fbits         : [Float] -> [Nat]
  + floatZips     : [Text]
  + foldsAndScans : [Nat]
  + hardFloats    : [Float]
  + hardInts      : [Int]
  + hardNats      : [Nat]
  + intZips       : [Text]
  + natZips       : [Text]
  + ok            : Either Text a -> a
  + pairs         : [a] -> ([a], [a])
  + scalarMaps    : [Text]
  + specialFloats : [Float]

  Run `update` to apply these changes to your codebase.

    52 | > floatZips
           ⧩
           []

    74 | > natZips
           ⧩
           []

    96 | > intZips
           ⧩
           []

    131 | > scalarMaps
            ⧩
            []

    166 | > conversions
            ⧩
            []

    193 | > foldsAndScans
            ⧩
            []
```

``` ucm :hide
scratch/main> update
```

More recognized functions: comparisons into `Bits`, `reduce` with any recognized combining
function (in the defined tree, which `Float.min` and `Float.max` need, since with NaN they are
not associative), `zipWith3 Float.mulAdd`, and `filter` by a comparison with a scalar.

``` unison
use Nat + - * == <
use L map zipWith zipWith3 filter foldLeft reduce scan convolve scatterWith

comparisons : [Text]
comparisons =
  (fa, fb) = pairs (List.take 30 hardFloats)
  (na, nb) = pairs (List.take 30 hardNats)
  (ia, ib) = pairs (List.take 30 hardInts)
  runF f = ok (Scope.run do try do
    n = List.size fa
    d = Bits.Scope.new (n + 3)
    zipWith f d 3 (floatsOf fa) 0 (floatsOf fb) 0 n
    toList d)
  runFH f = ok (Scope.run do try do
    n = List.size fa
    d = Bits.Scope.new (n + 3)
    handZip f d 3 (floatsOf fa) 0 (floatsOf fb) 0 n
    toList d)
  runN f = ok (Scope.run do try do
    n = List.size na
    d = Bits.Scope.new n
    zipWith f d 0 (natsOf na) 0 (natsOf nb) 0 n
    toList d)
  runNH f = ok (Scope.run do try do
    n = List.size na
    d = Bits.Scope.new n
    handZip f d 0 (natsOf na) 0 (natsOf nb) 0 n
    toList d)
  runI f = ok (Scope.run do try do
    n = List.size ia
    d = Bits.Scope.new n
    zipWith f d 0 (intsOf ia) 0 (intsOf ib) 0 n
    toList d)
  runIH f = ok (Scope.run do try do
    n = List.size ia
    d = Bits.Scope.new n
    handZip f d 0 (intsOf ia) 0 (intsOf ib) 0 n
    toList d)
  checkF name f g = if runF f === runFH g then [] else [name]
  checkN name f g = if runN f === runNH g then [] else [name]
  checkI name f g = if runI f === runIH g then [] else [name]
  checkF "Float.lt" Float.lt (x y -> Float.lt x y)
    ++ checkF "Float.gt" Float.gt (x y -> Float.gt x y)
    ++ checkF "Float.lteq" Float.lteq (x y -> Float.lteq x y)
    ++ checkF "Float.gteq" Float.gteq (x y -> Float.gteq x y)
    ++ checkF "Float.eq" Float.eq (x y -> Float.eq x y)
    ++ checkN "Nat.lt" Nat.lt (x y -> Nat.lt x y)
    ++ checkN "Nat.gt" Nat.gt (x y -> Nat.gt x y)
    ++ checkN "Nat.lteq" Nat.lteq (x y -> Nat.lteq x y)
    ++ checkN "Nat.gteq" Nat.gteq (x y -> Nat.gteq x y)
    ++ checkN "Nat.eq" Nat.eq (x y -> Nat.eq x y)
    ++ checkI "Int.lt" Int.lt (x y -> Int.lt x y)
    ++ checkI "Int.gt" Int.gt (x y -> Int.gt x y)
    ++ checkI "Int.lteq" Int.lteq (x y -> Int.lteq x y)
    ++ checkI "Int.gteq" Int.gteq (x y -> Int.gteq x y)
    ++ checkI "Int.eq" Int.eq (x y -> Int.eq x y)

> comparisons

-- a comparison with a scalar: into Bits, and as filter's predicate
scalarComparisons : [Text]
scalarComparisons =
  n = List.size hardFloats
  m = List.size hardNats
  bitsF f = ok (Scope.run do try do
    d = Bits.Scope.new n
    map f d 0 (floatsOf hardFloats) 0 n
    toList d)
  bitsFH f = ok (Scope.run do try do
    d = Bits.Scope.new n
    handMap f d 0 (floatsOf hardFloats) 0 n
    toList d)
  filterF f = ok (Scope.run do try do
    d = Floats.Scope.new n
    k = filter f d 0 (floatsOf hardFloats) 0 n
    fbits (List.take k (toList d)))
  filterFH f = ok (Scope.run do try do
    d = Floats.Scope.new n
    k = handFilter f d 0 (floatsOf hardFloats) 0 n
    fbits (List.take k (toList d)))
  filterN f = ok (Scope.run do try do
    d = Nats.Scope.new m
    k = filter f d 0 (natsOf hardNats) 0 m
    List.take k (toList d))
  filterNH f = ok (Scope.run do try do
    d = Nats.Scope.new m
    k = handFilter f d 0 (natsOf hardNats) 0 m
    List.take k (toList d))
  forF k =
    (if bitsF (Float.lt k) === bitsFH (Float.lt k) then [] else ["map Float.lt k"])
      ++ (if filterF (Float.lt k) === filterFH (Float.lt k) then [] else ["filter Float.lt k"])
      ++ (if filterF (Float.gteq k) === filterFH (Float.gteq k) then [] else ["filter Float.gteq k"])
  forN k =
    (if filterN (Nat.lt k) === filterNH (Nat.lt k) then [] else ["filter Nat.lt k"])
      ++ (if filterN (Nat.eq k) === filterNH (Nat.eq k) then [] else ["filter Nat.eq k"])
  lfoldl [] (acc k -> acc ++ forF k) [0.0, -0.0, 1.5, 0.0 Float./ 0.0, 1.0 Float./ 0.0]
    ++ lfoldl [] (acc k -> acc ++ forN k) [0, 3, 18446744073709551615]

> scalarComparisons

-- reduce with the other combining builtins, at the lengths that cross every step
moreReduces : [Nat]
moreReduces =
  lens = range 0 140 ++ [255, 256, 1000, 1027]
  xs = randFloats 5 1100 ++ hardFloats ++ randFloats 6 30
  ns = rand 6 1100
  redF n z f = ok (Scope.run do try do
    r = reduce z f (floatsOf xs) 3 n
    if isNaN r then 0 else Float.toRepresentation r)
  redN n z f = ok (Scope.run do try do reduce z f (natsOf ns) 2 n)
  redI n z f = ok (Scope.run do try do reduce z f (intsOf (lmap Int.fromRepresentation ns)) 2 n)
  bad n =
    ok1 = redF n 0.5 Float.min == redF n 0.5 (x y -> Float.min x y)
    ok2 = redF n -0.0 Float.max == redF n -0.0 (x y -> Float.max x y)
    ok3 = redN n 18446744073709551615 Nat.and == redN n 18446744073709551615 (x y -> Nat.and x y)
    ok4 = redN n 5 Nat.or == redN n 5 (x y -> Nat.or x y)
    ok5 = redN n 7 Nat.xor == redN n 7 (x y -> Nat.xor x y)
    ok6 = Int.eq (redI n +3 (Int.*)) (redI n +3 (x y -> x Int.* y))
    ok7 = Int.eq (redI n -2 (Int.+)) (redI n -2 (x y -> x Int.+ y))
    Boolean.not (ok1 && ok2 && ok3 && ok4 && ok5 && ok6 && ok7)
  lfilter bad lens

> moreReduces

mulAdds : Boolean
mulAdds =
  (as, bs) = pairs (List.take 20 hardFloats)
  n = List.size as
  cs = lmap (x -> x Float.* 0.375) bs
  run f = ok (Scope.run do try do
    d = Floats.Scope.new n
    zipWith3 f d 0 (floatsOf as) 0 (floatsOf bs) 0 (floatsOf cs) 0 n
    fbits (toList d))
  runH f = ok (Scope.run do try do
    d = Floats.Scope.new n
    handZip3 f d 0 (floatsOf as) 0 (floatsOf bs) 0 (floatsOf cs) 0 n
    fbits (toList d))
  run Float.mulAdd === runH Float.mulAdd

> mulAdds
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + comparisons       : [Text]
  + moreReduces       : [Nat]
  + mulAdds           : Boolean
  + scalarComparisons : [Text]

  Run `update` to apply these changes to your codebase.

    58 | > comparisons
           ⧩
           []

    99 | > scalarComparisons
           ⧩
           []

    123 | > moreReduces
            ⧩
            []

    140 | > mulAdds
            ⧩
            true
```

``` ucm :hide
scratch/main> update
```

The other unary builtins and conversions, the integer divisions and shifts, `Float.pow` and
`Float.logBase`. A division by zero, an `Int` division that overflows, or a shift by a `Nat`
of 2^63 or more makes the kernel refuse before writing anything, so the generic loop runs and
fails as it would have (a failure the transcript can't catch, so it isn't shown here).

``` unison
use Nat + - * == <
use L map zipWith zipWith3 filter foldLeft reduce scan convolve scatterWith

convFloats : [Float]
convFloats =
  hardFloats
    ++ [ 9.223372036854775808e18, -9.223372036854775808e18, 9.2233720368547748e18,
         -9.2233720368547748e18, 0.49999999999999994, -0.49999999999999994, 4503599627370497.0,
         -0.5, -1.5, 3.5, -3.5, 2.000000000000001, -2.000000000000001, 4.0e18, -4.0e18 ]

unaries : [Text]
unaries =
  n = List.size convFloats
  m = List.size hardNats
  fToF f = ok (Scope.run do try do
    d = Floats.Scope.new n
    map f d 0 (floatsOf convFloats) 0 n
    fbits (toList d))
  fToFH f = ok (Scope.run do try do
    d = Floats.Scope.new n
    handMap f d 0 (floatsOf convFloats) 0 n
    fbits (toList d))
  fToI f = ok (Scope.run do try do
    d = Ints.Scope.new n
    map f d 0 (floatsOf convFloats) 0 n
    toList d)
  fToIH f = ok (Scope.run do try do
    d = Ints.Scope.new n
    handMap f d 0 (floatsOf convFloats) 0 n
    toList d)
  fToN f = ok (Scope.run do try do
    d = Nats.Scope.new n
    map f d 0 (floatsOf convFloats) 0 n
    toList d)
  fToNH f = ok (Scope.run do try do
    d = Nats.Scope.new n
    handMap f d 0 (floatsOf convFloats) 0 n
    toList d)
  nToF f = ok (Scope.run do try do
    d = Floats.Scope.new m
    map f d 0 (natsOf hardNats) 0 m
    fbits (toList d))
  nToFH f = ok (Scope.run do try do
    d = Floats.Scope.new m
    handMap f d 0 (natsOf hardNats) 0 m
    fbits (toList d))
  iToI f = ok (Scope.run do try do
    d = Ints.Scope.new m
    map f d 0 (intsOf hardInts) 0 m
    toList d)
  iToIH f = ok (Scope.run do try do
    d = Ints.Scope.new m
    handMap f d 0 (intsOf hardInts) 0 m
    toList d)
  iToN f = ok (Scope.run do try do
    d = Nats.Scope.new m
    map f d 0 (intsOf hardInts) 0 m
    toList d)
  iToNH f = ok (Scope.run do try do
    d = Nats.Scope.new m
    handMap f d 0 (intsOf hardInts) 0 m
    toList d)
  nToN f = ok (Scope.run do try do
    d = Nats.Scope.new m
    map f d 0 (natsOf hardNats) 0 m
    toList d)
  nToNH f = ok (Scope.run do try do
    d = Nats.Scope.new m
    handMap f d 0 (natsOf hardNats) 0 m
    toList d)
  nToI f = ok (Scope.run do try do
    d = Ints.Scope.new m
    map f d 0 (natsOf hardNats) 0 m
    toList d)
  nToIH f = ok (Scope.run do try do
    d = Ints.Scope.new m
    handMap f d 0 (natsOf hardNats) 0 m
    toList d)
  iToB f = ok (Scope.run do try do
    d = Bits.Scope.new (m + 5)
    map f d 5 (intsOf hardInts) 0 m
    toList d)
  iToBH f = ok (Scope.run do try do
    d = Bits.Scope.new (m + 5)
    handMap f d 5 (intsOf hardInts) 0 m
    toList d)
  nToB f = ok (Scope.run do try do
    d = Bits.Scope.new m
    map f d 0 (natsOf hardNats) 0 m
    toList d)
  nToBH f = ok (Scope.run do try do
    d = Bits.Scope.new m
    handMap f d 0 (natsOf hardNats) 0 m
    toList d)
  c name a b = if a === b then [] else [name]
  c "Float.truncate" (fToI Float.truncate) (fToIH Float.truncate)
    ++ c "Float.round" (fToI Float.round) (fToIH Float.round)
    ++ c "Float.ceiling" (fToI Float.ceiling) (fToIH Float.ceiling)
    ++ c "Float.floor" (fToI Float.floor) (fToIH Float.floor)
    ++ c "Float.abs" (fToF Float.abs) (fToFH Float.abs)
    ++ c "Float.exp" (fToF Float.exp) (fToFH Float.exp)
    ++ c "Float.log" (fToF Float.log) (fToFH Float.log)
    ++ c "Float.sin" (fToF Float.sin) (fToFH Float.sin)
    ++ c "Float.cos" (fToF Float.cos) (fToFH Float.cos)
    ++ c "Float.tan" (fToF Float.tan) (fToFH Float.tan)
    ++ c "Float.asin" (fToF Float.asin) (fToFH Float.asin)
    ++ c "Float.acos" (fToF Float.acos) (fToFH Float.acos)
    ++ c "Float.atan" (fToF Float.atan) (fToFH Float.atan)
    ++ c "Float.sinh" (fToF Float.sinh) (fToFH Float.sinh)
    ++ c "Float.cosh" (fToF Float.cosh) (fToFH Float.cosh)
    ++ c "Float.tanh" (fToF Float.tanh) (fToFH Float.tanh)
    ++ c "Float.asinh" (fToF Float.asinh) (fToFH Float.asinh)
    ++ c "Float.acosh" (fToF Float.acosh) (fToFH Float.acosh)
    ++ c "Float.atanh" (fToF Float.atanh) (fToFH Float.atanh)
    ++ c "Float.toRepresentation" (fToN Float.toRepresentation) (fToNH Float.toRepresentation)
    ++ c "Float.fromRepresentation" (nToF Float.fromRepresentation) (nToFH Float.fromRepresentation)
    ++ c "Int.negate" (iToI Int.negate) (iToIH Int.negate)
    ++ c "Int.signum" (iToI Int.signum) (iToIH Int.signum)
    ++ c "Int.increment" (iToI Int.increment) (iToIH Int.increment)
    ++ c "Int.complement" (iToI Int.complement) (iToIH Int.complement)
    ++ c "Int.truncate0" (iToN Int.truncate0) (iToNH Int.truncate0)
    ++ c "Int.popCount" (iToN Int.popCount) (iToNH Int.popCount)
    ++ c "Int.leadingZeros" (iToN Int.leadingZeros) (iToNH Int.leadingZeros)
    ++ c "Int.trailingZeros" (iToN Int.trailingZeros) (iToNH Int.trailingZeros)
    ++ c "Int.toRepresentation" (iToN Int.toRepresentation) (iToNH Int.toRepresentation)
    ++ c "Int.fromRepresentation" (nToI Int.fromRepresentation) (nToIH Int.fromRepresentation)
    ++ c "Int.isEven" (iToB Int.isEven) (iToBH Int.isEven)
    ++ c "Int.isOdd" (iToB Int.isOdd) (iToBH Int.isOdd)
    ++ c "Nat.increment" (nToN Nat.increment) (nToNH Nat.increment)
    ++ c "Nat.complement" (nToN Nat.complement) (nToNH Nat.complement)
    ++ c "Nat.popCount" (nToN Nat.popCount) (nToNH Nat.popCount)
    ++ c "Nat.leadingZeros" (nToN Nat.leadingZeros) (nToNH Nat.leadingZeros)
    ++ c "Nat.trailingZeros" (nToN Nat.trailingZeros) (nToNH Nat.trailingZeros)
    ++ c "Nat.toInt" (nToI Nat.toInt) (nToIH Nat.toInt)
    ++ c "Nat.isEven" (nToB Nat.isEven) (nToBH Nat.isEven)
    ++ c "Nat.isOdd" (nToB Nat.isOdd) (nToBH Nat.isOdd)

> unaries

-- the binaries that can fail, and Float.pow and Float.logBase; on two arrays, and with a
-- scalar first
binaries : [Text]
binaries =
  amounts = [0, 1, 2, 31, 63, 64, 65, 100, 9223372036854775807]
  nz = lfilter (x -> Boolean.not (x == 0)) hardNats
  izs = lmap Int.fromRepresentation nz
  izsNoMin = lfilter (x -> Boolean.not (Int.eq x -9223372036854775808)) izs
  (na, nb) = pairs (List.take 25 nz)
  (ia, ib) = pairs (List.take 25 izsNoMin)
  (sa, sb) = pairs (List.take 12 hardNats)
  (fa, fb) = pairs (List.take 30 convFloats)
  zipN f xs ys = Scope.run do try do
    n = List.size xs
    d = Nats.Scope.new n
    zipWith f d 0 (natsOf xs) 0 (natsOf ys) 0 n
    toList d
  zipNH f xs ys = Scope.run do try do
    n = List.size xs
    d = Nats.Scope.new n
    handZip f d 0 (natsOf xs) 0 (natsOf ys) 0 n
    toList d
  zipI f xs ys = Scope.run do try do
    n = List.size xs
    d = Ints.Scope.new n
    zipWith f d 0 (intsOf xs) 0 (intsOf ys) 0 n
    toList d
  zipIH f xs ys = Scope.run do try do
    n = List.size xs
    d = Ints.Scope.new n
    handZip f d 0 (intsOf xs) 0 (intsOf ys) 0 n
    toList d
  zipSubN f xs ys = Scope.run do try do
    n = List.size xs
    d = Ints.Scope.new n
    zipWith f d 0 (natsOf xs) 0 (natsOf ys) 0 n
    toList d
  zipSubNH f xs ys = Scope.run do try do
    n = List.size xs
    d = Ints.Scope.new n
    handZip f d 0 (natsOf xs) 0 (natsOf ys) 0 n
    toList d
  shN f xs ys = Scope.run do try do
    n = List.size xs
    d = Nats.Scope.new n
    zipWith f d 0 (natsOf xs) 0 (natsOf ys) 0 n
    toList d
  shNH f xs ys = Scope.run do try do
    n = List.size xs
    d = Nats.Scope.new n
    handZip f d 0 (natsOf xs) 0 (natsOf ys) 0 n
    toList d
  shI f xs ys = Scope.run do try do
    n = List.size xs
    d = Ints.Scope.new n
    zipWith f d 0 (intsOf xs) 0 (natsOf ys) 0 n
    toList d
  shIH f xs ys = Scope.run do try do
    n = List.size xs
    d = Ints.Scope.new n
    handZip f d 0 (intsOf xs) 0 (natsOf ys) 0 n
    toList d
  zipF f xs ys = Scope.run do try do
    n = List.size xs
    d = Floats.Scope.new n
    zipWith f d 0 (floatsOf xs) 0 (floatsOf ys) 0 n
    fbits (toList d)
  zipFH f xs ys = Scope.run do try do
    n = List.size xs
    d = Floats.Scope.new n
    handZip f d 0 (floatsOf xs) 0 (floatsOf ys) 0 n
    fbits (toList d)
  mapN f xs = Scope.run do try do
    n = List.size xs
    d = Nats.Scope.new n
    map f d 0 (natsOf xs) 0 n
    toList d
  mapNH f xs = Scope.run do try do
    n = List.size xs
    d = Nats.Scope.new n
    handMap f d 0 (natsOf xs) 0 n
    toList d
  c name a b = if a === b then [] else [name]
  shiftAmts = lfoldl [] (acc _ -> acc ++ amounts) (List.take 9 hardNats)
  shiftVals = lfoldl [] (acc x -> acc ++ lmap (_ -> x) amounts) (List.take 9 hardNats)
  c "Nat./" (zipN (Nat./) na nb) (zipNH (Nat./) na nb)
    ++ c "Nat.mod" (zipN Nat.mod na nb) (zipNH Nat.mod na nb)
    ++ c "Int./" (zipI (Int./) ia ib) (zipIH (Int./) ia ib)
    ++ c "Int.mod" (zipI Int.mod ia ib) (zipIH Int.mod ia ib)
    ++ c "Int.mod min" (zipI Int.mod [-9223372036854775808, -9223372036854775808] [-1, +7]) (zipIH Int.mod [-9223372036854775808, -9223372036854775808] [-1, +7])
    ++ c "Nat.sub" (zipSubN Nat.sub sa sb) (zipSubNH Nat.sub sa sb)
    ++ c "Nat.shiftLeft" (shN Nat.shiftLeft shiftVals shiftAmts) (shNH Nat.shiftLeft shiftVals shiftAmts)
    ++ c "Nat.shiftRight" (shN Nat.shiftRight shiftVals shiftAmts) (shNH Nat.shiftRight shiftVals shiftAmts)
    ++ c "Int.shiftLeft" (shI Int.shiftLeft (lmap Int.fromRepresentation shiftVals) shiftAmts) (shIH Int.shiftLeft (lmap Int.fromRepresentation shiftVals) shiftAmts)
    ++ c "Int.shiftRight" (shI Int.shiftRight (lmap Int.fromRepresentation shiftVals) shiftAmts) (shIH Int.shiftRight (lmap Int.fromRepresentation shiftVals) shiftAmts)
    ++ c "Float.pow" (zipF Float.pow fa fb) (zipFH Float.pow fa fb)
    ++ c "Float.logBase" (zipF Float.logBase fa fb) (zipFH Float.logBase fa fb)
    ++ c "Nat./ k" (mapN ((Nat./) 1000000) nz) (mapNH ((Nat./) 1000000) nz)
    ++ c "Nat.shiftLeft k" (mapN (Nat.shiftLeft 3) amounts) (mapNH (Nat.shiftLeft 3) amounts)

> binaries

-- the scalar conversions saturate, NaN gives 0, and ceiling 1e300 wraps to the minimum
edgeConversions : [(Int, Int, Int, Int)]
edgeConversions =
  lmap (x -> (Float.truncate x, Float.round x, Float.ceiling x, Float.floor x))
    [1.0e300, -1.0e300, 0.0 Float./ 0.0, 1.0 Float./ 0.0, 9.223372036854775808e18, -2.5, 2.5]

> edgeConversions

```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + binaries        : [Text]
  + convFloats      : [Float]
  + edgeConversions : [(Int, Int, Int, Int)]
  + unaries         : [Text]

  Run `update` to apply these changes to your codebase.

    138 | > unaries
            ⧩
            []

    240 | > binaries
            ⧩
            []

    248 | > edgeConversions
            ⧩
            [ ( +9223372036854775807
              , +9223372036854775807
              , -9223372036854775808
              , +9223372036854775807
              )
            , ( -9223372036854775808
              , -9223372036854775808
              , -9223372036854775808
              , +9223372036854775807
              )
            , (+0, +0, +0, +0)
            , ( +9223372036854775807
              , +9223372036854775807
              , -9223372036854775808
              , +9223372036854775807
              )
            , ( +9223372036854775807
              , +9223372036854775807
              , +9223372036854775807
              , +9223372036854775807
              )
            , (-2, -2, -2, -3)
            , (+2, +2, +3, +2)
            ]
```

``` ucm :hide
scratch/main> update
```

# Compiled lambdas

A lambda whose body is a straight line of numeric builtins, over its arguments, literals and
captured numbers, runs as passes over blocks of 1,024 elements, each pass a builtin's kernel
(the PrimitiveArray README). Each is compared here with a loop written over `read` and
`write`, which is never compiled, at lengths that cross the blocks. Lambdas outside the forms,
such as one calling a user function, run the generic loop.

``` unison
use Nat + - * == <
use MutablePrimitiveArray read write
use L map zipWith zipWith3 filter foldLeft reduce scan convolve scatterWith

notCompiled : Float -> Float
notCompiled x = x Float.* 3.0

lambdaMaps : [Text]
lambdaMaps =
  n = 2600
  xs = randFloats 11 n ++ hardFloats
  ns = rand 12 n ++ hardNats
  m = List.size xs
  mn = List.size ns
  c = 3.25
  a = -0.5
  b = 7.0
  k = 5
  fl f h = ok (Scope.run do try do
    d1 = Floats.Scope.new (m + 2)
    d2 = Floats.Scope.new (m + 2)
    map f d1 2 (floatsOf xs) 0 m
    handMap h d2 2 (floatsOf xs) 0 m
    fbits (toList d1) === fbits (toList d2))
  nn f h = ok (Scope.run do try do
    d1 = Nats.Scope.new mn
    d2 = Nats.Scope.new mn
    map f d1 0 (natsOf ns) 0 mn
    handMap h d2 0 (natsOf ns) 0 mn
    toList d1 === toList d2)
  nf f h = ok (Scope.run do try do
    d1 = Floats.Scope.new mn
    d2 = Floats.Scope.new mn
    map f d1 0 (natsOf ns) 0 mn
    handMap h d2 0 (natsOf ns) 0 mn
    fbits (toList d1) === fbits (toList d2))
  fi f h = ok (Scope.run do try do
    d1 = Ints.Scope.new m
    d2 = Ints.Scope.new m
    map f d1 0 (floatsOf xs) 0 m
    handMap h d2 0 (floatsOf xs) 0 m
    toList d1 === toList d2)
  -- in place: the destination is the source
  inPlace f h = ok (Scope.run do try do
    d1 = floatsOf xs
    d2 = floatsOf xs
    map f d1 0 d1 0 m
    handMap h d2 0 d2 0 m
    fbits (toList d1) === fbits (toList d2))
  c1 name r = if r then [] else [name]
  c1 "2x+c" (fl (x -> 2.0 Float.* x Float.+ c) (x -> 2.0 Float.* x Float.+ c))
    ++ c1 "ax+b" (fl (x -> a Float.* x Float.+ b) (x -> a Float.* x Float.+ b))
    ++ c1 "c-x" (fl (x -> c Float.- x) (x -> c Float.- x))
    ++ c1 "x-c" (fl (x -> x Float.- c) (x -> x Float.- c))
    ++ c1 "x/c" (fl (x -> x Float./ c) (x -> x Float./ c))
    ++ c1 "sqrt" (fl (x -> Float.sqrt (x Float.* x Float.+ 1.0)) (x -> Float.sqrt (x Float.* x Float.+ 1.0)))
    ++ c1 "mulAdd" (fl (x -> Float.mulAdd x x c) (x -> Float.mulAdd x x c))
    ++ c1 "mulAdd k" (fl (x -> Float.mulAdd c x b) (x -> Float.mulAdd c x b))
    ++ c1 "min max" (fl (x -> Float.max a (Float.min x c)) (x -> Float.max a (Float.min x c)))
    ++ c1 "identity" (fl (x -> x) (x -> x))
    ++ c1 "constant" (fl (_ -> c) (_ -> c))
    ++ c1 "constant expression" (fl (_ -> c Float.* b) (_ -> c Float.* b))
    ++ c1 "user function" (fl (x -> notCompiled x Float.+ 1.0) (x -> notCompiled x Float.+ 1.0))
    ++ c1 "in place" (inPlace (x -> x Float.* 2.0 Float.+ 1.0) (x -> x Float.* 2.0 Float.+ 1.0))
    ++ c1 "nat drop" (nn (x -> Nat.drop x k * 3) (x -> Nat.drop x k * 3))
    ++ c1 "nat shifts" (nn (x -> Nat.shiftLeft x 3 Nat.+ Nat.shiftRight x k) (x -> Nat.shiftLeft x 3 Nat.+ Nat.shiftRight x k))
    ++ c1 "nat div" (nn (x -> x Nat./ (k Nat.+ 2) Nat.+ Nat.mod x 7) (x -> x Nat./ (k Nat.+ 2) Nat.+ Nat.mod x 7))
    ++ c1 "nat bits" (nn (x -> Nat.xor (Nat.and x 255) (Nat.popCount x)) (x -> Nat.xor (Nat.and x 255) (Nat.popCount x)))
    ++ c1 "toFloat" (nf (x -> Nat.toFloat x Float.* c) (x -> Nat.toFloat x Float.* c))
    ++ c1 "truncate" (fi (x -> Float.truncate x Int.+ +1) (x -> Float.truncate x Int.+ +1))
    ++ c1 "round" (fi (x -> Float.round (x Float.* 0.5)) (x -> Float.round (x Float.* 0.5)))

> lambdaMaps

lambdaZips : [Text]
lambdaZips =
  n = 2100
  xs = randFloats 21 n ++ hardFloats
  ys = randFloats 22 n ++ List.drop 3 hardFloats ++ List.take 3 hardFloats
  zs = randFloats 23 (List.size xs)
  ns = lmap (x -> Nat.mod x 100000) (rand 24 (List.size xs))
  m = List.size xs
  c = 1.5
  zf f h = ok (Scope.run do try do
    d1 = Floats.Scope.new m
    d2 = Floats.Scope.new m
    zipWith f d1 0 (floatsOf xs) 0 (floatsOf ys) 0 m
    handZip h d2 0 (floatsOf xs) 0 (floatsOf ys) 0 m
    fbits (toList d1) === fbits (toList d2))
  znf f h = ok (Scope.run do try do
    d1 = Floats.Scope.new m
    d2 = Floats.Scope.new m
    zipWith f d1 0 (natsOf ns) 0 (floatsOf ys) 0 m
    handZip h d2 0 (natsOf ns) 0 (floatsOf ys) 0 m
    fbits (toList d1) === fbits (toList d2))
  z3 f h = ok (Scope.run do try do
    d1 = Floats.Scope.new m
    d2 = Floats.Scope.new m
    zipWith3 f d1 0 (floatsOf xs) 0 (floatsOf ys) 0 (floatsOf zs) 0 m
    handZip3 h d2 0 (floatsOf xs) 0 (floatsOf ys) 0 (floatsOf zs) 0 m
    fbits (toList d1) === fbits (toList d2))
  c1 name r = if r then [] else [name]
  c1 "x/y-1" (zf (x y -> x Float./ y Float.- 1.0) (x y -> x Float./ y Float.- 1.0))
    ++ c1 "second" (zf (_ y -> y) (_ y -> y))
    ++ c1 "first" (zf (x _ -> x) (x _ -> x))
    ++ c1 "x*x+y*c" (zf (x y -> x Float.* x Float.+ y Float.* c) (x y -> x Float.* x Float.+ y Float.* c))
    ++ c1 "toFloat x * y + c" (znf (x y -> Nat.toFloat x Float.* y Float.+ c) (x y -> Nat.toFloat x Float.* y Float.+ c))
    ++ c1 "x*y+z" (z3 (x y z -> x Float.* y Float.+ z) (x y z -> x Float.* y Float.+ z))
    ++ c1 "mulAdd z y x" (z3 (x y z -> Float.mulAdd z y x) (x y z -> Float.mulAdd z y x))

> lambdaZips

-- convolve with a lambda step, against the list model
lambdaConvolves : [Text]
lambdaConvolves =
  n = 2500
  xs = randFloats 31 (n + 8)
  ks = [0.25, -0.5, 1.0, 0.125, 2.0]
  kl = List.size ks
  model step z = convolveModel step z ks xs n
  run step z = ok (Scope.run do try do
    d = Floats.Scope.new n
    convolve step z d 0 (floatsOf ks) 0 kl (floatsOf xs) 0 n
    fbits (toList d))
  c1 name r = if r then [] else [name]
  c1 "mulAdd" (run (acc k x -> Float.mulAdd k x acc) 0.0 === fbits (model (acc k x -> Float.mulAdd k x acc) 0.0))
    ++ c1 "acc + k*x" (run (acc k x -> acc Float.+ k Float.* x) -0.0 === fbits (model (acc k x -> acc Float.+ k Float.* x) -0.0))
    ++ c1 "max" (run (acc k x -> Float.max acc (k Float.* x)) 0.0 === fbits (model (acc k x -> Float.max acc (k Float.* x)) 0.0))

> lambdaConvolves

-- scatterWith with plain scatter and with a combining lambda, duplicate indices included
lambdaScatters : [Text]
lambdaScatters =
  n = 3000
  dl = 50
  idx = lmap (x -> Nat.mod x dl) (rand 41 n)
  xs = randFloats 42 n
  ns = rand 43 n
  sf f = ok (Scope.run do try do
    d = Floats.Scope.new dl
    MutablePrimitiveArray.fill d 0 dl 0.5
    scatterWith f d 0 dl (floatsOf xs) 0 (natsOf idx) 0 n
    fbits (toList d))
  sn f = ok (Scope.run do try do
    d = Nats.Scope.new dl
    scatterWith f d 0 dl (natsOf ns) 0 (natsOf idx) 0 n
    toList d)
  modelF f = fbits (scatterModel f (lmap (_ -> 0.5) (range 0 dl)) idx xs)
  modelN f = scatterModel f (lmap (_ -> 0) (range 0 dl)) idx ns
  c1 name r = if r then [] else [name]
  c1 "plain" (sf (_ x -> x) === modelF (_ x -> x))
    ++ c1 "old + x" (sf (old x -> old Float.+ x) === modelF (old x -> old Float.+ x))
    ++ c1 "Float.+" (sf (Float.+) === modelF (Float.+))
    ++ c1 "Float.max" (sf Float.max === modelF Float.max)
    ++ c1 "Nat.+" (sn (Nat.+) === modelN (Nat.+))
    ++ c1 "nat plain" (sn (_ x -> x) === modelN (_ x -> x))
    ++ c1 "nat lambda" (sn (old x -> old Nat.* 3 Nat.+ x) === modelN (old x -> old Nat.* 3 Nat.+ x))

> lambdaScatters

-- predicates: filter, and map into Bits
lambdaPredicates : [Text]
lambdaPredicates =
  n = 2300
  xs = randFloats 51 n ++ hardFloats
  ns = rand 52 n ++ hardNats
  m = List.size xs
  mn = List.size ns
  c = 1.0e5
  k = 3
  ff p = ok (Scope.run do try do
    d1 = Floats.Scope.new m
    d2 = Floats.Scope.new m
    c1 = filter p d1 0 (floatsOf xs) 0 m
    c2 = handFilter p d2 0 (floatsOf xs) 0 m
    (c1, fbits (List.take c1 (toList d1))) === (c2, fbits (List.take c2 (toList d2))))
  fn p = ok (Scope.run do try do
    d1 = Nats.Scope.new mn
    d2 = Nats.Scope.new mn
    c1 = filter p d1 0 (natsOf ns) 0 mn
    c2 = handFilter p d2 0 (natsOf ns) 0 mn
    (c1, List.take c1 (toList d1)) === (c2, List.take c2 (toList d2)))
  inPlace p = ok (Scope.run do try do
    a1 = natsOf ns
    a2 = natsOf ns
    c1 = filter p a1 0 a1 0 mn
    c2 = handFilter p a2 0 a2 0 mn
    (c1, List.take c1 (toList a1)) === (c2, List.take c2 (toList a2)))
  bf p = ok (Scope.run do try do
    d1 = Bits.Scope.new (m + 3)
    d2 = Bits.Scope.new (m + 3)
    map p d1 3 (floatsOf xs) 0 m
    handMap p d2 3 (floatsOf xs) 0 m
    toList d1 === toList d2)
  c1 name r = if r then [] else [name]
  c1 "x < c" (ff (x -> Float.lt x c))
    ++ c1 "x > c" (ff (x -> Float.gt x c))
    ++ c1 "abs x >= 1" (ff (x -> Float.gteq (Float.abs x) 1.0))
    ++ c1 "x != c" (ff (x -> Boolean.not (Float.eq x c)))
    ++ c1 "x * x <= c" (ff (x -> Float.lteq (x Float.* x) c))
    ++ c1 "mod x k == 0" (fn (x -> Nat.eq (Nat.mod x k) 0))
    ++ c1 "x > k" (fn (x -> Nat.gt x k))
    ++ c1 "not (x <= k)" (fn (x -> Boolean.not (Nat.lteq x k)))
    ++ c1 "int x < 0" (fn (x -> Int.lt (Int.fromRepresentation x) +0))
    ++ c1 "in place" (inPlace (x -> Nat.eq (Nat.and x 1) 0))
    ++ c1 "map into Bits" (bf (x -> Float.lt (Float.abs x) c))
    ++ c1 "map into Bits, not" (bf (x -> Boolean.not (Float.lt x 0.0)))

> lambdaPredicates

-- every operation a compiled lambda can contain, on the hard values: under
-- the JIT each is a vector instruction or a call per lane in a fused loop
lambdaOps : [Text]
lambdaOps =
  xs = randFloats 61 300 ++ hardFloats
  ys = randFloats 62 (List.size xs)
  is = lmap Int.fromRepresentation (rand 63 300) ++ hardInts
  js = lmap Int.fromRepresentation (rand 64 (List.size is))
  ns = rand 65 300 ++ hardNats
  ms = rand 66 (List.size ns)
  m = List.size xs
  mi = List.size is
  mn = List.size ns
  c = 2.5
  ff f = ok (Scope.run do try do
    d1 = Floats.Scope.new m
    d2 = Floats.Scope.new m
    map f d1 0 (floatsOf xs) 0 m
    handMap f d2 0 (floatsOf xs) 0 m
    fbits (toList d1) === fbits (toList d2))
  fi f = ok (Scope.run do try do
    d1 = Ints.Scope.new m
    d2 = Ints.Scope.new m
    map f d1 0 (floatsOf xs) 0 m
    handMap f d2 0 (floatsOf xs) 0 m
    toList d1 === toList d2)
  fb f = ok (Scope.run do try do
    d1 = Bits.Scope.new (m + 5)
    d2 = Bits.Scope.new (m + 5)
    map f d1 5 (floatsOf xs) 0 m
    handMap f d2 5 (floatsOf xs) 0 m
    toList d1 === toList d2)
  ii f = ok (Scope.run do try do
    d1 = Ints.Scope.new mi
    d2 = Ints.Scope.new mi
    map f d1 0 (intsOf is) 0 mi
    handMap f d2 0 (intsOf is) 0 mi
    toList d1 === toList d2)
  ifl f = ok (Scope.run do try do
    d1 = Floats.Scope.new mi
    d2 = Floats.Scope.new mi
    map f d1 0 (intsOf is) 0 mi
    handMap f d2 0 (intsOf is) 0 mi
    fbits (toList d1) === fbits (toList d2))
  inn f = ok (Scope.run do try do
    d1 = Nats.Scope.new mi
    d2 = Nats.Scope.new mi
    map f d1 0 (intsOf is) 0 mi
    handMap f d2 0 (intsOf is) 0 mi
    toList d1 === toList d2)
  ib f = ok (Scope.run do try do
    d1 = Bits.Scope.new mi
    d2 = Bits.Scope.new mi
    map f d1 0 (intsOf is) 0 mi
    handMap f d2 0 (intsOf is) 0 mi
    toList d1 === toList d2)
  nn f = ok (Scope.run do try do
    d1 = Nats.Scope.new mn
    d2 = Nats.Scope.new mn
    map f d1 0 (natsOf ns) 0 mn
    handMap f d2 0 (natsOf ns) 0 mn
    toList d1 === toList d2)
  nb f = ok (Scope.run do try do
    d1 = Bits.Scope.new mn
    d2 = Bits.Scope.new mn
    map f d1 0 (natsOf ns) 0 mn
    handMap f d2 0 (natsOf ns) 0 mn
    toList d1 === toList d2)
  zf f = ok (Scope.run do try do
    d1 = Floats.Scope.new m
    d2 = Floats.Scope.new m
    zipWith f d1 0 (floatsOf xs) 0 (floatsOf ys) 0 m
    handZip f d2 0 (floatsOf xs) 0 (floatsOf ys) 0 m
    fbits (toList d1) === fbits (toList d2))
  zfb f = ok (Scope.run do try do
    d1 = Bits.Scope.new m
    d2 = Bits.Scope.new m
    zipWith f d1 0 (floatsOf xs) 0 (floatsOf ys) 0 m
    handZip f d2 0 (floatsOf xs) 0 (floatsOf ys) 0 m
    toList d1 === toList d2)
  zi f = ok (Scope.run do try do
    d1 = Ints.Scope.new mi
    d2 = Ints.Scope.new mi
    zipWith f d1 0 (intsOf is) 0 (intsOf js) 0 mi
    handZip f d2 0 (intsOf is) 0 (intsOf js) 0 mi
    toList d1 === toList d2)
  zn f = ok (Scope.run do try do
    d1 = Nats.Scope.new mn
    d2 = Nats.Scope.new mn
    zipWith f d1 0 (natsOf ns) 0 (natsOf ms) 0 mn
    handZip f d2 0 (natsOf ns) 0 (natsOf ms) 0 mn
    toList d1 === toList d2)
  c1 name r = if r then [] else [name]
  c1 "+ - * /" (ff (x -> (x Float.+ c) Float.* (c Float.- x) Float./ c))
    ++ c1 "c / x" (ff (x -> c Float./ x))
    ++ c1 "min max" (ff (x -> Float.max (Float.min x c) (Float.min c (Float.max c x))))
    ++ c1 "sqrt abs" (ff (x -> Float.sqrt (Float.abs x)))
    ++ c1 "exp log" (ff (x -> Float.log (Float.abs x) Float.+ Float.exp (x Float./ 1.0e6)))
    ++ c1 "trig" (ff (x -> Float.sin x Float.+ Float.atan x))
    ++ c1 "pow logBase" (ff (x -> Float.pow (Float.abs x) 0.5 Float.+ Float.logBase 2.0 (Float.abs x)))
    ++ c1 "mulAdd" (ff (x -> Float.mulAdd x c x))
    ++ c1 "truncate" (fi (x -> Float.truncate x))
    ++ c1 "round" (fi (x -> Float.round x))
    ++ c1 "ceiling" (fi (x -> Float.ceiling x))
    ++ c1 "floor" (fi (x -> Float.floor x))
    ++ c1 "float <" (fb (x -> Float.lt x c))
    ++ c1 "float >" (fb (x -> Float.gt x c))
    ++ c1 "float <=" (fb (x -> Float.lteq c x))
    ++ c1 "float >=" (fb (x -> Float.gteq x c))
    ++ c1 "float ==" (fb (x -> Float.eq x x))
    ++ c1 "int negate signum" (ii (x -> Int.negate x Int.+ Int.signum x))
    ++ c1 "int increment complement" (ii (x -> Int.complement (Int.increment x)))
    ++ c1 "int + - *" (ii (x -> (x Int.+ +3) Int.* (x Int.- -5)))
    ++ c1 "int / mod" (ii (x -> x Int./ +7 Int.+ Int.mod x -3))
    ++ c1 "int shifts" (ii (x -> Int.shiftRight x 5 Int.+ Int.shiftLeft x 3 Int.+ Int.shiftRight x 70))
    ++ c1 "int and or xor" (ii (x -> Int.xor (Int.and x +255) (Int.or x +1)))
    ++ c1 "int toFloat" (ifl (x -> Int.toFloat x))
    ++ c1 "int truncate0" (inn (x -> Int.truncate0 x))
    ++ c1 "int <" (ib (x -> Int.lt x +0))
    ++ c1 "int >" (ib (x -> Int.gt x -5))
    ++ c1 "int <=" (ib (x -> Int.lteq x +7))
    ++ c1 "int >=" (ib (x -> Int.gteq x +7))
    ++ c1 "int ==" (ib (x -> Int.eq x +3))
    ++ c1 "nat bits" (nn (x -> Nat.leadingZeros x Nat.+ Nat.trailingZeros x Nat.+ Nat.popCount x))
    ++ c1 "nat increment complement" (nn (x -> Nat.complement (Nat.increment x)))
    ++ c1 "nat drop" (nn (x -> Nat.drop x 1000 Nat.+ Nat.drop 1000 x))
    ++ c1 "nat / mod" (nn (x -> x Nat./ 13 Nat.+ Nat.mod x 13))
    ++ c1 "nat shifts" (nn (x -> Nat.shiftRight x 3 Nat.+ Nat.shiftLeft x 64 Nat.+ Nat.shiftLeft 5 (Nat.and x 63)))
    ++ c1 "nat or" (nn (x -> Nat.or x 5))
    ++ c1 "nat <" (nb (x -> Nat.lt x 1000))
    ++ c1 "nat >" (nb (x -> Nat.gt x 1000))
    ++ c1 "nat <=" (nb (x -> Nat.lteq 1000 x))
    ++ c1 "nat >=" (nb (x -> Nat.gteq x 3))
    ++ c1 "nat ==" (nb (x -> Nat.eq x 0))
    ++ c1 "zip float" (zf (x y -> Float.min x y Float.- x Float./ y))
    ++ c1 "zip mulAdd" (zf (x y -> Float.mulAdd x y y))
    ++ c1 "zip float !=" (zfb (x y -> Boolean.not (Float.eq x y)))
    ++ c1 "zip int / mod" (zi (x y -> Int.mod x (Int.or y +1) Int.+ Int.shiftRight x (Nat.mod (Int.toRepresentation y) 80)))
    ++ c1 "zip nat / mod" (zn (x y -> x Nat./ (Nat.or y 1) Nat.+ Nat.mod y (Nat.or x 1)))

> lambdaOps
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + lambdaConvolves  : [Text]
  + lambdaMaps       : [Text]
  + lambdaOps        : [Text]
  + lambdaPredicates : [Text]
  + lambdaScatters   : [Text]
  + lambdaZips       : [Text]
  + notCompiled      : Float -> Float

  Run `update` to apply these changes to your codebase.

    73 | > lambdaMaps
           ⧩
           []

    111 | > lambdaZips
            ⧩
            []

    130 | > lambdaConvolves
            ⧩
            []

    160 | > lambdaScatters
            ⧩
            []

    210 | > lambdaPredicates
            ⧩
            []

    352 | > lambdaOps
            ⧩
            []
```
