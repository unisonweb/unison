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
  use Nat - +
  n = List.size xs
  at = List.at!
  blocks c i out =
    if i == n then out
    else
      m = if n - i < 8 then n - i else 8
      lanes = List.range 0 m
      p0 = List.map (j -> at (i + j) xs) lanes
      p1 = List.map (j -> if Nat.mod j 2 == 1 then f (at (j - 1) p0) (at j p0) else at j p0) lanes
      p2 = List.map (j ->
             if (j == 2) || (j == 3) then f (at 1 p1) (at j p1)
             else if (j == 6) || (j == 7) then f (at 5 p1) (at j p1)
             else at j p1) lanes
      p3 = List.map (j -> if 3 < j then f (at 3 p2) (at j p2) else at j p2) lanes
      outs = List.map (x -> f c x) p3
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

🛑

The transcript failed due to an error in the stanza above. The error is:

``` 
I couldn't figure out what List.at! refers to here:

   79 |   at = List.at!

I think its type should be:

    Nat -> [a] -> a

I found some terms in scope with similar names but different 
types. Was any of these what you wanted?

(List.++) : [a] -> [a] -> [a]
(+:) : a -> [a] -> [a]
List.at : Nat -> [a] -> Optional a
```
