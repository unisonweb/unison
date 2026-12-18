# Loops

Loops over packed arrays (`unison-runtime/src/Unison/Runtime/Loop/README.md`). Each example is one of the
reference implementation's (`unison-runtime/src/Unison/Runtime/Loop/reference.u`), with the result the reference
gives, and a few more; the last section runs the reference itself, beside the runtime, on
random pipelines. The transcript is run with the JIT off and on, and the output must be
the same (`scripts/proofs/transcripts.sh`).

This transcript uses only builtins, so it runs in an empty codebase.

``` ucm :hide
scratch/main> builtins.mergeio
```

A few definitions the base library would normally provide, under the names the reference
uses, and a way to catch a failure.

``` unison :hide
use Nat + == <

-- derived, as base would define them: a run's value or a sink's, raising where there
-- is none (a gap), and the merge of two loops
Loop.run : Loop () Loop.One r ->{Exception} r
Loop.run l = match Loop.runOptional l with
  Some r -> r
  None -> Exception.raise (Failure (typeLink Loop) "Loop.run: the result is empty" (Any ()))

Loop.Sink.value : Loop () Loop.One r -> Loop.Sink g r
Loop.Sink.value l =
  present = cases
    Some r -> r
    None -> Exception.raise (Failure (typeLink Loop) "Loop.Sink.value: the result is empty" (Any ()))
  Loop.Sink.map present (Loop.Sink.valueOptional l)

Loop.orElse : Loop p d a -> Loop p d a -> Loop p d a
Loop.orElse = Loop.alignWith (x -> x) (y -> y) (x _ -> x)

(Nat.-) : Nat -> Nat -> Nat
(Nat.-) a b = Nat.drop a b

(Nat.==) : Nat -> Nat -> Boolean
(Nat.==) a b = Nat.eq a b

(Nat.<) : Nat -> Nat -> Boolean
(Nat.<) a b = Nat.lt a b

Nat.neq : Nat -> Nat -> Boolean
Nat.neq a b = Boolean.not (Nat.eq a b)

Text.neq : Text -> Text -> Boolean
Text.neq a b = Boolean.not (a Universal.== b)

Universal.eq : a -> a -> Boolean
Universal.eq a b = a Universal.== b

Tuple.pair : a -> b -> (a, b)
Tuple.pair a b = (a, b)

at1 : (a, b) -> a
at1 = cases (a, _) -> a

at2 : (a, b) -> b
at2 = cases (_, b) -> b

Optional.map : (a ->{g} b) -> Optional a ->{g} Optional b
Optional.map f = cases
  None -> None
  Some a -> Some (f a)

try : '{g, Exception} a ->{g} Either Text a
try c = handle c() with cases
  { a } -> Right a
  { Exception.raise f -> _ } -> match f with Failure _ msg _ -> Left msg

List.range : Nat -> Nat -> [Nat]
List.range lo hi =
  go acc i = if i < hi then go (acc :+ i) (i + 1) else acc
  go [] lo

List.foldLeft : (b -> a ->{g} b) -> b -> [a] ->{g} b
List.foldLeft f z = cases
  [] -> z
  x +: rest -> List.foldLeft f (f z x) rest

List.all : (a ->{g} Boolean) -> [a] ->{g} Boolean
List.all p = cases
  [] -> true
  x +: rest -> if p x then List.all p rest else false

List.map : (a ->{g} b) -> [a] ->{g} [b]
List.map f xs = List.foldLeft (acc x -> acc :+ f x) [] xs

List.at! : Nat -> [a] -> a
List.at! i xs = match List.at i xs with
  Some x -> x
  None -> bug "List.at!"

-- reduce, scan and fold may group in any order (their functions are associative, the start an
-- identity; reduce's commutative too), so a model is left to right
reduceModel : a -> (a -> a -> a) -> [a] -> a
reduceModel z f xs = List.foldLeft f z xs

scanModel : a -> (a -> a -> a) -> [a] -> [a]
scanModel z f xs =
  step = cases (acc, out), x ->
    acc' = f acc x
    (acc', out :+ acc')
  at2 (List.foldLeft step (z, []) xs)

-- lawful versions of mix, which still tell elements apart: mixC, associative and commutative
-- with identity 0 (it is (1 + 2a)(1 + 2b), odd numbers multiplied, which never collapses);
-- mixA, associative with identity mixZ but not commutative: affine maps of 32 bits composed,
-- scale then offset, each word read as one through a bijection that gives a small word an odd
-- scale (so a word's map is never constant)
mixC : Nat -> Nat -> Nat
mixC a b = a Nat.+ b Nat.+ 2 Nat.* a Nat.* b

mixZ : Nat
mixZ = 0

mixA : Nat -> Nat -> Nat
mixA x y =
  use Nat * + mod xor
  m = 4294967296
  odd t = mod (2 * t + 1) m
  scaleOf w = xor (Nat.shiftRight w 32) (odd (mod w m))
  s = mod (scaleOf x * scaleOf y) m
  t = mod (mod x m * scaleOf y + mod y m) m
  xor s (odd t) * m + t

-- two Floats equal to within rounding (a total grouped another way), or both NaN
closeTo : Float -> Float -> Boolean
closeTo a b =
  if Float.eq a a then Float.lteq (Float.abs (a Float.- b)) (0.000001 Float.* (1.0 Float.+ Float.abs a))
  else not (Float.eq b b)

closeL : [Float] -> [Float] -> Boolean
closeL as bs = match (as, bs) with
  ([], []) -> true
  (a +: as', b +: bs') -> closeTo a b && closeL as' bs'
  _ -> false

-- neither associative nor commutative: every grouping and order gives a different answer
mix : Nat -> Nat -> Nat
mix a b = a Nat.* 1000003 Nat.+ b

ImmutableArray.toList : ImmutableArray a ->{Exception} [a]
ImmutableArray.toList arr =
  n = ImmutableArray.size arr
  go acc i = if i < n then go (acc :+ ImmutableArray.read arr i) (i + 1) else acc
  go [] 0

MutablePrimitiveArray.toList : MutablePrimitiveArray g a ->{g} [a]
MutablePrimitiveArray.toList arr = PrimitiveArray.toList (MutablePrimitiveArray.freeze arr)

-- The slots of a loop, in path order, a gap as None. A loop's gaps can't be seen from
-- outside, so this asks the loop itself: a segment of one under every slot (index has no
-- gaps), each holding the slot's value or a gap, reduced back up with None for the gap.
toSlots : Loop () d a ->{Exception} [Optional a]
toSlots l =
  one = Loop.expand (Loop.map (_ -> 1) (Loop.index l))
  pick a b = match b with
    None -> a
    _ -> b
  opts = Loop.reduce None pick (Loop.broadcast (Loop.map Some l) one)
  ImmutableArray.toList (Loop.run (Loop.collectBoxed opts))

nats xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList xs)

-- arrays to read
natsI xs = PrimitiveArray.Nats.fromList xs

floatsI xs = PrimitiveArray.Floats.fromList xs

intsI xs = PrimitiveArray.Ints.fromList xs

floats xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Floats.fromList xs)

ints xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Ints.fromList xs)
```

``` ucm :hide
scratch/main> update
```

The derived operations, as the reference defines them, with `PrimitiveArray` and
`MutablePrimitiveArray` in place of the reference's boxed arrays.

``` unison :hide
Loop.range : Nat -> Loop p (Nest One) Nat
Loop.range n = Loop.expand (Loop.scalar n)

Loop.fromArray : PrimitiveArray a -> Nat -> Nat -> Loop p (Nest One) a
Loop.fromArray a off n = Loop.read a (Loop.map (i -> off Nat.+ i) (Loop.range n))

Loop.compact : Loop p d a -> Loop p (Nest d) a
Loop.compact l = Loop.broadcast l (Loop.expand (Loop.map (_ -> 1) l))

Loop.replicate : Nat -> Loop p d a -> Loop p (Nest d) a
Loop.replicate k l = Loop.broadcast l (Loop.expand (Loop.map (_ -> k) l))

Loop.expandWith : (a -> Nat) -> (a -> Nat -> b) -> Loop p d a -> Loop p (Nest d) b
Loop.expandWith len elem l =
  js = Loop.expand (Loop.map len l)
  Loop.zipWith elem (Loop.broadcast l js) js

Loop.zipWith3 : (a -> b -> c -> e) -> Loop p d a -> Loop p d b -> Loop p d c -> Loop p d e
Loop.zipWith3 f a b c = Loop.zipWith (cases (x, y), z -> f x y z) (Loop.zipWith Tuple.pair a b) c

Loop.stencil : PrimitiveArray Float -> Nat -> Loop p (Nest One) Float
Loop.stencil a n =
  i = Loop.range n
  at d = Loop.read a (Loop.map (j -> j Nat.+ d) i)
  Loop.zipWith3 (l c r -> l Float.+ 2.0 Float.* c Float.+ r) (at 0) (at 1) (at 2)

Loop.gather : PrimitiveArray a -> PrimitiveArray Nat -> Nat -> Nat -> Loop p (Nest One) a
Loop.gather a idx off n = Loop.read a (Loop.fromArray idx off n)

Loop.Sink.scatter : MutablePrimitiveArray g a -> Loop () d Nat -> Loop () d a -> Loop.Sink g ()
Loop.Sink.scatter dst idx vals = Loop.Sink.scatterWith (_ v -> v) dst idx vals

Loop.csrTimes :
  PrimitiveArray Nat -> PrimitiveArray Float -> PrimitiveArray Nat -> PrimitiveArray Float -> Nat -> Loop p (Nest One) Float
Loop.csrTimes rowPtr vals cols x nrows =
  r = Loop.range nrows
  starts = Loop.read rowPtr r
  lengths = Loop.zipWith (Nat.-) (Loop.read rowPtr (Loop.map Nat.increment r)) starts
  js = Loop.expand lengths
  k = Loop.zipWith (Nat.+) (Loop.broadcast starts js) js
  prods = Loop.zipWith (Float.*) (Loop.read vals k) (Loop.read x (Loop.read cols k))
  Loop.reduce -0.0 (Float.+) prods

filterInto : (a -> Boolean) -> MutablePrimitiveArray g a -> PrimitiveArray a -> Nat -> Loop.Sink g Nat
filterInto keep dst src n = Loop.Sink.into dst 0 (Loop.compact (Loop.filter keep (Loop.fromArray src 0 n)))

mean : Loop p (Nest d) Float -> Loop p d Float
mean l = Loop.zipWith (Float./) (Loop.reduce -0.0 (Float.+) l) (Loop.reduce -0.0 (Float.+) (Loop.map (_ -> 1.0) l))

centered : Loop p (Nest One) Float -> Loop p (Nest One) Float
centered l = Loop.zipWith (Float.-) l (Loop.spread (mean l) l)

Loop.convolve :
  (b -> k -> a -> b) -> b -> PrimitiveArray k -> Nat -> Nat -> PrimitiveArray a -> Nat -> Nat -> Loop p (Nest One) b
Loop.convolve step z kernel kOff kLen x xOff len =
  i = Loop.range len
  j = Loop.expand (Loop.map (_ -> kLen) i)
  ks = Loop.read kernel (Loop.map (t -> kOff Nat.+ t) j)
  xs = Loop.read x (Loop.zipWith (o t -> xOff Nat.+ o Nat.+ t) (Loop.broadcast i j) j)
  Loop.foldLeft z (acc -> cases (k, v) -> step acc k v) (Loop.zipWith Tuple.pair ks xs)

Loop.slidingMean : Nat -> PrimitiveArray Float -> Nat -> Nat -> Loop p (Nest One) Float
Loop.slidingMean w x off n =
  i = Loop.range (n Nat.- w Nat.+ 1)
  j = Loop.expand (Loop.map (_ -> w) i)
  vs = Loop.read x (Loop.zipWith (s t -> off Nat.+ s Nat.+ t) (Loop.broadcast i j) j)
  Loop.map (sum -> sum Float./ Nat.toFloat w) (Loop.reduce -0.0 (Float.+) vs)

Loop.slidingSum : Nat -> PrimitiveArray Int -> Nat -> Nat -> Loop p (Nest One) Int
Loop.slidingSum w x off n =
  k = Loop.range n
  enter = Loop.read x (Loop.map (t -> off Nat.+ t) k)
  leave = Loop.zipWith (t v -> if Nat.lt t w then +0 else v) k (Loop.read x (Loop.map (t -> off Nat.+ t Nat.- w) k))
  sums = Loop.scan +0 (Int.+) (Loop.zipWith (Int.-) enter leave)
  Loop.zipWith (sum _ -> sum) sums (Loop.filter (t -> Nat.gteq t (w Nat.- 1)) k)

Loop.take : Nat -> Loop p d a -> Loop p d a
Loop.take k l = Loop.zipWith (x _ -> x) l (Loop.filter (i -> Nat.lt i k) (Loop.index l))

Loop.drop : Nat -> Loop p d a -> Loop p d a
Loop.drop k l = Loop.zipWith (x _ -> x) l (Loop.filter (i -> Nat.gteq i k) (Loop.index l))

Loop.takeOccupied : Nat -> Loop p d a -> Loop p d a
Loop.takeOccupied k l =
  counts = Loop.scan 0 (Nat.+) (Loop.map (_ -> 1) l)
  Loop.zipWith (x _ -> x) l (Loop.filter (c -> Nat.lteq c k) counts)

Loop.fill : a -> Loop p d a -> Loop p d a
Loop.fill z l = Loop.orElse l (Loop.map (_ -> z) (Loop.index l))

matMul : (Nat, Nat, Nat, Nat) -> (Nat, Nat, Nat, Nat) -> (Nat, Nat, Nat, Nat)
matMul = cases
  (a, b, c, d), (e, f, g, h) ->
    use Nat + *
    (a * e + b * g, a * f + b * h, c * e + d * g, c * f + d * h)

fibsByMatrix : Nat -> Loop p (Nest One) Nat
fibsByMatrix n =
  ms = Loop.map (_ -> (1, 1, 1, 0)) (Loop.range n)
  Loop.map (cases (_, f, _, _) -> f) (Loop.scan (1, 0, 0, 1) matMul ms)

fibs : Nat -> Loop p (Nest One) Nat
fibs n = Loop.map at1 (Loop.scanLeft (0, 1) (cases (a, b), _ -> (b, a Nat.+ b)) (Loop.range n))

Loop.positions : (a -> Boolean) -> Loop p d a -> Loop p (Nest d) Nat
Loop.positions keep l = Loop.compact (Loop.zipWith (_ i -> i) (Loop.filter keep l) (Loop.index l))

Loop.minIndex : Loop p (Nest d) Nat -> Loop p d (Optional Nat)
Loop.minIndex l =
  pick = cases
    None, b -> b
    a, None -> a
    Some (x, i), Some (y, j) -> if Nat.lt y x || (Nat.eq y x && Nat.lt j i) then Some (y, j) else Some (x, i)
  pairs = Loop.zipWith (x i -> Some (x, i)) l (Loop.index l)
  Loop.map (Optional.map at2) (Loop.reduce None pick pairs)

fromNats xs = Loop.fromArray (natsI xs) 0 (List.size xs)

fromFloats xs = Loop.fromArray (floatsI xs) 0 (List.size xs)

-- A root loop of any values: the elements of a list, by index. (An array holds only the
-- four primitives.)
fromValues : [a] -> Loop p (Nest One) a
fromValues xs =
  at i = match List.at i xs with
    Some x -> x
    None -> bug "fromValues"
  Loop.map at (Loop.range (List.size xs))
```

``` ucm :hide
scratch/main> update
```

## Segments

`expand` puts a segment under each slot holding a length; `reduce` brings each segment back
up. A gap has no segment under it, and its reduction is a gap; an empty segment reduces to
`z`.

``` unison
> try do Scope.run do toSlots (Loop.expand (fromNats [1, 4, 2]))
> try do Scope.run do toSlots (Loop.reduce 0 (Nat.+) (Loop.expand (fromNats [1, 4, 2])))
> try do Scope.run do
    lens = Loop.filter (k -> Nat.neq k 3) (fromNats [1, 0, 3, 2])
    toSlots (Loop.reduce 0 (Nat.+) (Loop.expand lens))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do toSlots (Loop.expand (fromNats [1, 4, 2]))
          ⧩
          Right
            [ Some 0
            , Some 0
            , Some 1
            , Some 2
            , Some 3
            , Some 0
            , Some 1
            ]

    2 | > try do Scope.run do toSlots (Loop.reduce 0 (Nat.+) (Loop.expand (fromNats [1, 4, 2])))
          ⧩
          Right [Some 0, Some 6, Some 1]

    3 | > try do Scope.run do
          ⧩
          Right [Some 0, Some 0, None, Some 1]
```

A sparse matrix, `[5 0 0 2; 0 0 0 0; 0 3 0 0]`, times `[1, 2, 3, 4]`: the empty row's sum is
`-0.0`, the `z` of the reduction.

``` unison
> try do Scope.run do
    rowPtr = natsI [0, 2, 2, 3]
    vals = floatsI [5.0, 2.0, 3.0]
    cols = natsI [0, 3, 1]
    x = floatsI [1.0, 2.0, 3.0, 4.0]
    toSlots (Loop.csrTimes rowPtr vals cols x 3)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do
          ⧩
          Right [Some 13.0, Some -0.0, Some 6.0]
```

`compact`, `replicate` and `expandWith`, each a broadcast into an expand.

``` unison
> try do Scope.run do toSlots (Loop.compact (Loop.filter (x -> Nat.gt x 2) (fromNats [1, 5, 2, 7])))
> try do Scope.run do toSlots (Loop.replicate 3 (fromNats [1, 2]))
> try do Scope.run do toSlots (Loop.expandWith (x -> x) (x j -> x Nat.* 10 Nat.+ j) (fromNats [2, 1]))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do toSlots (Loop.compact (Loop.filter (x -> Nat.gt x 2) (fromNats [1, 5, 2, 7])))
          ⧩
          Right [Some 5, Some 7]

    2 | > try do Scope.run do toSlots (Loop.replicate 3 (fromNats [1, 2]))
          ⧩
          Right [Some 1, Some 1, Some 1, Some 2, Some 2, Some 2]

    3 | > try do Scope.run do toSlots (Loop.expandWith (x -> x) (x j -> x Nat.* 10 Nat.+ j) (fromNats [2, 1]))
          ⧩
          Right [Some 20, Some 21, Some 10]
```

## Within a space

``` unison
> try do Scope.run do toSlots (Loop.stencil (floatsI [1.0, 2.0, 3.0, 4.0, 5.0]) 3)
> try do Scope.run do toSlots (Loop.gather (natsI [10, 20, 30]) (natsI [2, 0, 2]) 0 3)
> try do Scope.run do toSlots (Loop.zipWith3 (x y z -> x Nat.+ y Nat.* z) (fromNats [1, 2]) (fromNats [3, 4]) (fromNats [5, 6]))
> try do Scope.run do toSlots (Loop.scan 0 (Nat.+) (Loop.expand (fromNats [3, 2])))
> try do Scope.run do toSlots (Loop.scan 0 (Nat.+) (Loop.filter (x -> Nat.neq x 2) (fromNats [1, 2, 3, 4])))
> try do Scope.run do toSlots (Loop.index (Loop.filter (x -> Nat.gt x 2) (fromNats [1, 5, 2, 7])))
> try do Scope.run do toSlots (Loop.positions (x -> Nat.gt x 2) (fromNats [1, 5, 2, 7]))
> try do Scope.run do Loop.run (Loop.minIndex (fromNats [5, 2, 7, 2]))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do toSlots (Loop.stencil (floatsI [1.0, 2.0, 3.0, 4.0, 5.0]) 3)
          ⧩
          Right [Some 8.0, Some 12.0, Some 16.0]

    2 | > try do Scope.run do toSlots (Loop.gather (natsI [10, 20, 30]) (natsI [2, 0, 2]) 0 3)
          ⧩
          Right [Some 30, Some 10, Some 30]

    3 | > try do Scope.run do toSlots (Loop.zipWith3 (x y z -> x Nat.+ y Nat.* z) (fromNats [1, 2]) (fromNats [3, 4]) (fromNats [5, 6]))
          ⧩
          Right [Some 16, Some 26]

    4 | > try do Scope.run do toSlots (Loop.scan 0 (Nat.+) (Loop.expand (fromNats [3, 2])))
          ⧩
          Right [Some 0, Some 1, Some 3, Some 0, Some 1]

    5 | > try do Scope.run do toSlots (Loop.scan 0 (Nat.+) (Loop.filter (x -> Nat.neq x 2) (fromNats [1, 2, 3, 4])))
          ⧩
          Right [Some 1, None, Some 4, Some 8]

    6 | > try do Scope.run do toSlots (Loop.index (Loop.filter (x -> Nat.gt x 2) (fromNats [1, 5, 2, 7])))
          ⧩
          Right [Some 0, Some 1, Some 2, Some 3]

    7 | > try do Scope.run do toSlots (Loop.positions (x -> Nat.gt x 2) (fromNats [1, 5, 2, 7]))
          ⧩
          Right [Some 1, Some 3]

    8 | > try do Scope.run do Loop.run (Loop.minIndex (fromNats [5, 2, 7, 2]))
          ⧩
          Right (Some 1)
```

## Combining spaces

Spaces are equal by shape, however they were computed: two ranges of one length, two
expands of the same lengths, a reduction and its parent. Loops of different shapes combine
too: `zipWith` takes the shorter of two segments, `alignWith` the longer (with a function
for a value on the left only, on the right only, and on both), and `zipExactWith` neither,
leaving a gap in the parent slot, which `Loop.runOptional` gives as `None` at a root. Rows
of lengths 2, 1 and 3 against 2, 2 and 3 differ only in the middle row.

``` unison
> try do Scope.run do toSlots (Loop.zipWith (Nat.+) (Loop.range 3) (Loop.range 4))
> try do Scope.run do toSlots (Loop.alignWith (x -> x) (y -> y Nat.* 10) (Nat.+) (Loop.range 2) (Loop.range 4))
> try do Loop.runOptional (Loop.reduce 0 (Nat.+) (Loop.zipExactWith (Nat.+) (Loop.range 3) (Loop.range 4)))
> try do Loop.runOptional (Loop.reduce 0 (Nat.+) (Loop.zipExactWith (Nat.+) (Loop.range 3) (Loop.range 3)))
> try do Scope.run do
    a = Loop.expand (fromNats [2, 1, 3])
    b = Loop.expand (fromNats [2, 2, 3])
    sums = Loop.reduce 0 (Nat.+) (Loop.zipExactWith (Nat.+) a b)
    ( toSlots (Loop.zipWith (Nat.+) a b),
      toSlots (Loop.alignWith (x -> x) (y -> y Nat.* 10) (Nat.+) a b),
      toSlots sums,
      toSlots (Loop.alignWith (s -> s) (_ -> 999) (s _ -> s) sums (Loop.range 3)) )
> try do Scope.run do toSlots (Loop.zipWith (Nat.+) (Loop.range 3) (Loop.range 3))
> try do Scope.run do
    lens = fromNats [1, 2]
    toSlots (Loop.zipWith (Nat.+) (Loop.expand lens) (Loop.expand lens))
> try do Scope.run do
    child = Loop.expand (Loop.map (_ -> 0) (Loop.range 2))
    grandchild = Loop.expand child
    (toSlots (Loop.reduce 0 (Nat.+) grandchild),
     toSlots (Loop.reduce 0 (Nat.+) (Loop.reduce 0 (Nat.+) grandchild)))
> try do Scope.run do
    lens = fromNats [2, 3]
    toSlots (Loop.zipWith (Nat.+) lens (Loop.reduce 0 (Nat.+) (Loop.expand lens)))
> try do Scope.run do
    lens = fromNats [1, 2]
    toSlots (Loop.zipWith (Nat.+) (Loop.expand lens) (Loop.expand (Loop.map (x -> x) lens)))
> try do Scope.run do
    js = Loop.expand (fromNats [2, 1])
    ks = Loop.expand (Loop.map Nat.increment js)
    toSlots (Loop.reduce 0 (Nat.+) (Loop.reduce 0 (Nat.+) ks))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do toSlots (Loop.zipWith (Nat.+) (Loop.range 3) (Loop.range 4))
          ⧩
          Right [Some 0, Some 2, Some 4]

    2 | > try do Scope.run do toSlots (Loop.alignWith (x -> x) (y -> y Nat.* 10) (Nat.+) (Loop.range 2) (Loop.range 4))
          ⧩
          Right [Some 0, Some 2, Some 20, Some 30]

    3 | > try do Loop.runOptional (Loop.reduce 0 (Nat.+) (Loop.zipExactWith (Nat.+) (Loop.range 3) (Loop.range 4)))
          ⧩
          Right None

    4 | > try do Loop.runOptional (Loop.reduce 0 (Nat.+) (Loop.zipExactWith (Nat.+) (Loop.range 3) (Loop.range 3)))
          ⧩
          Right (Some 6)

    5 | > try do Scope.run do
          ⧩
          Right
            ( [Some 0, Some 2, Some 0, Some 0, Some 2, Some 4]
            , [ Some 0
              , Some 2
              , Some 0
              , Some 10
              , Some 0
              , Some 2
              , Some 4
              ]
            , [Some 2, None, Some 6]
            , [Some 2, Some 999, Some 6]
            )

    13 | > try do Scope.run do toSlots (Loop.zipWith (Nat.+) (Loop.range 3) (Loop.range 3))
           ⧩
           Right [Some 0, Some 2, Some 4]

    14 | > try do Scope.run do
           ⧩
           Right [Some 0, Some 0, Some 2]

    17 | > try do Scope.run do
           ⧩
           Right ([], [Some 0, Some 0])

    22 | > try do Scope.run do
           ⧩
           Right [Some 3, Some 6]

    25 | > try do Scope.run do
           ⧩
           Right [Some 0, Some 0, Some 2]

    28 | > try do Scope.run do
           ⧩
           Right [Some 1, Some 0]
```

## Merges and fills

`orElse` keeps the first loop's slot where it holds a value, else the second's: a gap only
where both have one. Two complementary filters of one loop merge back into it. `fill` is
derived, an `orElse` with a constant at every slot of each segment; a parent gap has no
segment, so it stays. `orElse` is an `alignWith`, so of loops of different shapes it keeps
the longer segment. `somes` makes a
`None` a gap and a `Some x` its `x`, the way back from `map Some`.

``` unison
> try do Scope.run do
    xs = fromNats [1, 5, 2, 4]
    small = Loop.filter (x -> Nat.lt x 3) xs
    big = Loop.map (x -> x Nat.* 10) (Loop.filter (x -> Nat.gt x 4) xs)
    toSlots (Loop.orElse small big)
> try do Scope.run do
    lens = fromNats [1, 2]
    js = Loop.expand lens
    firstOnly = Loop.broadcast (Loop.filter (k -> Nat.neq k 2) lens) js
    toSlots (Loop.orElse firstOnly (Loop.map (j -> j Nat.+ 10) js))
> try do Scope.run do
    lens = Loop.filter (k -> Nat.neq k 2) (fromNats [3, 2])
    toSlots (Loop.fill 9 (Loop.filter (j -> Nat.eq j 0) (Loop.expand lens)))
> try do Scope.run do toSlots (Loop.orElse (Loop.range 3) (Loop.range 4))
> try do Scope.run do
    half x = if Nat.eq (Nat.mod x 2) 0 then Some (x Nat.* 10) else None
    toSlots (Loop.somes (Loop.map half (Loop.filter (x -> Nat.neq x 3) (fromNats [0, 1, 2, 3, 4]))))
> try do Scope.run do
    MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect Nats.Scope.new (Loop.somes (Loop.map Some (Loop.filter (x -> Nat.gt x 1) (fromNats [3, 1, 2]))))))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do
          ⧩
          Right [Some 1, Some 50, Some 2, None]

    6 | > try do Scope.run do
          ⧩
          Right [Some 1, Some 10, Some 11]

    11 | > try do Scope.run do
           ⧩
           Right [Some 0, Some 9, Some 9]

    14 | > try do Scope.run do toSlots (Loop.orElse (Loop.range 3) (Loop.range 4))
           ⧩
           Right [Some 0, Some 1, Some 2, Some 3]

    15 | > try do Scope.run do
           ⧩
           Right [Some 0, None, Some 20, None, Some 40]

    18 | > try do Scope.run do
           ⧩
           Right [3, 2]
```

A list of `Either Nat Float` as three aligned arrays: the tags as `Bits`, the `Nat`s and the
`Float`s, each with 0 in the slots of the other case. Each branch is its payload filtered by
the tag and mapped on its own, and `orElse` merges them: a `match` over the whole list, with
no boxes. Checked against the `match` itself, at lengths around the loop's blocks, through
`toSlots` and through a `collect` (where a gap would drop out). `filled` is `fill` over a
filter, collected.

``` unison :hide
sumLayout : [Either Nat Float] -> (PrimitiveArray Boolean, PrimitiveArray Nat, PrimitiveArray Float)
sumLayout es =
  isLeft = cases
    Left _ -> true
    Right _ -> false
  nat = cases
    Left n -> n
    Right _ -> 0
  float = cases
    Left _ -> 0.0
    Right f -> f
  (PrimitiveArray.Bits.fromList (List.map isLeft es), natsI (List.map nat es), floatsI (List.map float es))

sumBranches : [Either Nat Float] -> Loop p (Nest One) Float
sumBranches es = match sumLayout es with
  (tags, ns, fs) ->
    i = Loop.range (List.size es)
    t = Loop.read tags i
    lefts = Loop.map (p -> Nat.toFloat (at2 p) Float.* 2.0) (Loop.filter at1 (Loop.zipWith Tuple.pair t (Loop.read ns i)))
    rights = Loop.map (p -> at2 p Float.+ 0.5) (Loop.filter (p -> Boolean.not (at1 p)) (Loop.zipWith Tuple.pair t (Loop.read fs i)))
    Loop.orElse lefts rights

sumsAgree : Nat -> Boolean
sumsAgree n =
  es = List.map (i -> if Nat.eq (Nat.mod (i Nat.* 7) 3) 0 then Left i else Right (Nat.toFloat i Float./ 4.0)) (List.range 0 n)
  model = List.map (cases
    Left k -> Nat.toFloat k Float.* 2.0
    Right f -> f Float.+ 0.5) es
  slots = try do toSlots (sumBranches es)
  collected = try do Scope.run do MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Floats.Scope.new (sumBranches es)))
  (slots Universal.== Right (List.map Some model)) && (collected Universal.== Right model)

filled : Nat -> Boolean
filled n =
  xs = List.map (i -> Nat.mod (i Nat.* 5) 11) (List.range 0 n)
  model = List.map (x -> if Nat.lt x 4 then x else 99) xs
  got = try do Scope.run do MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Nats.Scope.new (Loop.fill 99 (Loop.filter (x -> Nat.lt x 4) (fromNats xs)))))
  got Universal.== Right model
```

``` ucm :hide
scratch/main> update
```

``` unison
> List.all (n -> sumsAgree n && filled n) [0, 1, 7, 8, 9, 63, 64, 65, 1023, 1024, 1025, 4097]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > List.all (n -> sumsAgree n && filled n) [0, 1, 7, 8, 9, 63, 64, 65, 1023, 1024, 1025, 4097]
          ⧩
          true
```

## Folds, spreads and windows

`fold` goes left to right from `z`, skipping gaps. `spread` puts the scalar's value in every
slot; `centered` spreads a reduction back over its own loop.

``` unison
> try do Scope.run do Loop.run (mean (fromFloats [1.0, 2.0, 6.0]))
> try do Scope.run do
    toSlots (Loop.convolve (acc k v -> acc Nat.+ k Nat.* v) 0 (natsI [1, 2]) 0 2 (natsI [1, 2, 3, 4]) 0 3)
> try do Scope.run do
    ts = Loop.filter (t -> Text.neq t "x") (fromValues ["a", "x", "b", "c"])
    toSlots (Loop.foldLeft ">" (Text.++) (Loop.expandWith (_ -> 2) (t j -> t Text.++ Nat.toText j) ts))
> try do Scope.run do
    Loop.run (Loop.foldLeft ">" (Text.++) (Loop.filter (t -> Text.neq t "x") (fromValues ["a", "x", "b"])))
> try do Scope.run do toSlots (centered (fromFloats [1.0, 2.0, 6.0]))
> try do Scope.run do
    toSlots (Loop.zipWith (Nat.+) (Loop.expand (fromNats [2, 1])) (Loop.spread (Loop.scalar 10) (Loop.expand (fromNats [2, 1]))))
> try do Scope.run do toSlots (Loop.slidingMean 3 (floatsI [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]) 0 6)
> try do Scope.run do toSlots (Loop.slidingSum 3 (intsI [+1, +2, +3, +4, +5, +6]) 0 6)
> try do Scope.run do toSlots (Loop.take 2 (fromNats [5, 6, 7, 8]))
> try do Scope.run do toSlots (Loop.drop 2 (fromNats [5, 6, 7, 8]))
> try do Scope.run do toSlots (Loop.takeOccupied 2 (Loop.filter (x -> Nat.gt x 5) (fromNats [5, 6, 2, 7, 8])))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do Loop.run (mean (fromFloats [1.0, 2.0, 6.0]))
          ⧩
          Right 3.0

    2 | > try do Scope.run do
          ⧩
          Right [Some 5, Some 8, Some 11]

    4 | > try do Scope.run do
          ⧩
          Right [Some ">a0a1", None, Some ">b0b1", Some ">c0c1"]

    7 | > try do Scope.run do
          ⧩
          Right ">ab"

    9 | > try do Scope.run do toSlots (centered (fromFloats [1.0, 2.0, 6.0]))
          ⧩
          Right [Some -2.0, Some -1.0, Some 3.0]

    10 | > try do Scope.run do
           ⧩
           Right [Some 10, Some 11, Some 10]

    12 | > try do Scope.run do toSlots (Loop.slidingMean 3 (floatsI [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]) 0 6)
           ⧩
           Right [Some 2.0, Some 3.0, Some 4.0, Some 5.0]

    13 | > try do Scope.run do toSlots (Loop.slidingSum 3 (intsI [+1, +2, +3, +4, +5, +6]) 0 6)
           ⧩
           Right
             [None, None, Some +6, Some +9, Some +12, Some +15]

    14 | > try do Scope.run do toSlots (Loop.take 2 (fromNats [5, 6, 7, 8]))
           ⧩
           Right [Some 5, Some 6, None, None]

    15 | > try do Scope.run do toSlots (Loop.drop 2 (fromNats [5, 6, 7, 8]))
           ⧩
           Right [None, None, Some 7, Some 8]

    16 | > try do Scope.run do toSlots (Loop.takeOccupied 2 (Loop.filter (x -> Nat.gt x 5) (fromNats [5, 6, 2, 7, 8])))
           ⧩
           Right [None, Some 6, None, Some 7, None]
```

Fibonacci, by `scanLeft`'s serial step and by `scan` of matrix products; they agree.

``` unison
> try do Scope.run do toSlots (fibs 12)
> try do Scope.run do Universal.eq (toSlots (fibs 40)) (toSlots (fibsByMatrix 40))
> try do Scope.run do
    toSlots (Loop.scanLeft ">" (Text.++) (Loop.filter (t -> Text.neq t "x") (fromValues ["a", "x", "b"])))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do toSlots (fibs 12)
          ⧩
          Right
            [ Some 1
            , Some 1
            , Some 2
            , Some 3
            , Some 5
            , Some 8
            , Some 13
            , Some 21
            , Some 34
            , Some 55
            , Some 89
            , Some 144
            ]

    2 | > try do Scope.run do Universal.eq (toSlots (fibs 40)) (toSlots (fibsByMatrix 40))
          ⧩
          Right true

    3 | > try do Scope.run do
          ⧩
          Right [Some ">a", None, Some ">ab"]
```

## Writes and results

A gap leaves its element alone; a root's bounds are checked before anything is written;
`scatter` (which is `scatterWith` keeping the value) checks every index first.

``` unison
> try do Scope.run do
    dst = nats [0, 0, 0, 0]
    n = Loop.Sink.run (filterInto (x -> Nat.gt x 2) dst (natsI [1, 5, 2, 7]) 4)
    (n, MutablePrimitiveArray.toList dst)
> try do Scope.run do
    dst = nats [9, 9, 9]
    n = Loop.Sink.run (Loop.Sink.into dst 0 (Loop.filter (x -> Nat.neq x 2) (fromNats [1, 2, 3])))
    (n, MutablePrimitiveArray.toList dst)
> try do Scope.run do
    dst = nats [9, 9]
    Loop.Sink.run (Loop.Sink.into dst 0 (fromNats [1, 2, 3]))
> try do Scope.run do
    arr = Loop.Sink.run (Loop.Sink.collect Nats.Scope.new (Loop.filter (x -> Nat.gt x 2) (fromNats [1, 5, 2, 7])))
    MutablePrimitiveArray.toList arr
> try do Scope.run do
    arr = Loop.Sink.run (Loop.Sink.collect Nats.Scope.new (Loop.take 2 (fromNats [5, 6, 7, 8])))
    MutablePrimitiveArray.toList arr
> try do Scope.run do
    dst = nats [0, 0, 0]
    Loop.Sink.run (Loop.Sink.scatter dst (fromNats [2, 0, 2]) (fromNats [10, 20, 30]))
    MutablePrimitiveArray.toList dst
> try do Scope.run do
    dst = nats [0, 0, 0]
    r = try do Loop.Sink.run (Loop.Sink.scatter dst (fromNats [1, 5]) (fromNats [10, 20]))
    (r, MutablePrimitiveArray.toList dst)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do
          ⧩
          Right (2, [5, 7, 0, 0])

    5 | > try do Scope.run do
          ⧩
          Right (3, [1, 9, 3])

    9 | > try do Scope.run do
          ⧩
          Left "Loop.Sink.into: array index out of bounds"

    12 | > try do Scope.run do
           ⧩
           Right [5, 7]

    15 | > try do Scope.run do
           ⧩
           Right [5, 6]

    18 | > try do Scope.run do
           ⧩
           Right [20, 0, 30]

    22 | > try do Scope.run do
           ⧩
           Right
             ( Left
                 "Loop.Sink.scatterWith: array index out of bounds"
             , [0, 0, 0]
             )
```

A loop reads immutable arrays; to read the array a sink writes, read an `unsafeFreeze` view
of it. Every read sees the arrays as they were before the run, and the writes happen after.
Two sinks in one run are joined by `Loop.Sink.map2`; two whose destinations overlap raise,
before anything is written. A sink reached twice is one write.

``` unison
> try do Scope.run do
    a = nats [1, 2, 3]
    _ = Loop.Sink.run (Loop.Sink.into a 1 (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 0 2))
    MutablePrimitiveArray.toList a
> try do Scope.run do
    a = nats [0, 0]
    b = nats [0, 0]
    n = Loop.Sink.run (Loop.Sink.map2 (Nat.+) (Loop.Sink.into a 0 (fromNats [1, 2])) (Loop.Sink.into b 0 (fromNats [3, 4])))
    (n, MutablePrimitiveArray.toList a, MutablePrimitiveArray.toList b)
> try do Scope.run do
    a = nats [0, 0, 0]
    r = try do Loop.Sink.run (Loop.Sink.map2 (Nat.+) (Loop.Sink.into a 0 (fromNats [1, 2])) (Loop.Sink.into a 1 (fromNats [3, 4])))
    (r, MutablePrimitiveArray.toList a)
> try do Scope.run do
    a = nats [0, 0]
    w = Loop.Sink.into a 0 (fromNats [1, 2])
    n = Loop.Sink.run (Loop.Sink.map2 (Nat.+) w w)
    (n, MutablePrimitiveArray.toList a)
> try do Loop.run (Loop.filter (_ -> false) (Loop.scalar 1))
> try do Loop.runOptional (Loop.filter (_ -> false) (Loop.scalar 1))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do
          ⧩
          Right [1, 1, 2]

    5 | > try do Scope.run do
          ⧩
          Right (4, [1, 2], [3, 4])

    10 | > try do Scope.run do
           ⧩
           Right
             (Left "Loop.run: two writes overlap", [0, 0, 0])

    14 | > try do Scope.run do
           ⧩
           Right (4, [1, 2])

    19 | > try do Loop.run (Loop.filter (_ -> false) (Loop.scalar 1))
           ⧩
           Left "Loop.run: the result is empty"

    20 | > try do Loop.runOptional (Loop.filter (_ -> false) (Loop.scalar 1))
           ⧩
           Right None
```

`scatterWith` combines each value into the element at its index, in path order: a histogram,
an order that shows (`acc * 10 + x`), a gap in the indices or the values skipped, an index
checked before anything is written, and the destination read by the same run, through a
view (the reads see it as it was).

``` unison
> try do Scope.run do
    hist = nats [0, 0, 0, 0]
    Loop.Sink.run (Loop.Sink.scatterWith (Nat.+) hist (fromNats [1, 3, 1, 1, 0, 3]) (Loop.map (_ -> 1) (Loop.range 6)))
    MutablePrimitiveArray.toList hist
> try do Scope.run do
    dst = nats [7, 8]
    Loop.Sink.run (Loop.Sink.scatterWith (acc x -> acc Nat.* 10 Nat.+ x) dst (fromNats [1, 1, 0, 1]) (fromNats [1, 2, 3, 4]))
    MutablePrimitiveArray.toList dst
> try do Scope.run do
    dst = nats [0, 0, 0]
    is = Loop.filter (i -> Nat.neq i 1) (fromNats [0, 1, 2, 2])
    vs = Loop.filter (x -> Nat.neq x 30) (fromNats [10, 20, 30, 40])
    Loop.Sink.run (Loop.Sink.scatterWith (Nat.+) dst is vs)
    MutablePrimitiveArray.toList dst
> try do Scope.run do
    dst = nats [1, 1, 1]
    r = try do Loop.Sink.run (Loop.Sink.scatterWith (Nat.+) dst (fromNats [0, 3]) (fromNats [10, 20]))
    (r, MutablePrimitiveArray.toList dst)
> try do Scope.run do
    dst = nats [1, 2, 3]
    Loop.Sink.run (Loop.Sink.scatterWith (Nat.+) dst (fromNats [2, 1, 0]) (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze dst) 0 3))
    MutablePrimitiveArray.toList dst
> try do Scope.run do
    counts = nats [0, 0]
    Loop.Sink.run (Loop.Sink.scatterWith (acc s -> acc Nat.+ Text.size s) counts (fromNats [0, 1, 0]) (Loop.map (i -> Text.repeat i "x") (fromNats [1, 2, 3])))
    MutablePrimitiveArray.toList counts
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do
          ⧩
          Right [1, 3, 0, 2]

    5 | > try do Scope.run do
          ⧩
          Right [73, 8124]

    9 | > try do Scope.run do
          ⧩
          Right [10, 0, 40]

    15 | > try do Scope.run do
           ⧩
           Right
             ( Left
                 "Loop.Sink.scatterWith: array index out of bounds"
             , [1, 1, 1]
             )

    19 | > try do Scope.run do
           ⧩
           Right [4, 4, 4]

    23 | > try do Scope.run do
           ⧩
           Right [4, 2]
```

## The orders of `reduce`, `scan` and `fold`

`reduce`, `scan` and `fold` may group their elements in any order: their functions are
associative with the start an identity, and `reduce`'s is commutative too, so the grouping
can't be seen. `scan` and `fold` keep the elements' order. Each segment's result is the
models' (left to right), at every length up to 300 for `reduce` and `fold` and 60 for
`scan`, as roots and as segments of one loop: by `mixC` for `reduce`, and by `mixA`, which
is not commutative, for `scan` and `fold`, whose order of elements would show. Text
concatenation by `fold` gives the numbers in order.

``` unison
> try do
    n = 300
    roots = List.all (k -> Nat.eq (Loop.run (Loop.reduce 0 mixC (Loop.range k))) (reduceModel 0 mixC (List.range 0 k))) (List.range 0 n)
    segs = Loop.run (Loop.collectBoxed (Loop.reduce 0 mixC (Loop.expand (Loop.range n))))
    (roots, ImmutableArray.toList segs Universal.== List.map (k -> reduceModel 0 mixC (List.range 0 k)) (List.range 0 n))
> try do
    n = 60
    expected = List.foldLeft (acc k -> acc ++ scanModel mixZ mixA (List.range 0 k)) [] (List.range 0 n)
    segs = Loop.run (Loop.collectBoxed (Loop.scan mixZ mixA (Loop.expand (Loop.range n))))
    ImmutableArray.toList segs Universal.== expected
> try do
    n = 300
    model k = match scanModel mixZ mixA (List.range 0 k) with
      [] -> mixZ
      xs -> List.at! (Nat.drop (List.size xs) 1) xs
    roots = List.all (k -> Nat.eq (Loop.run (Loop.fold mixZ mixA (Loop.range k))) (model k)) (List.range 0 n)
    segs = Loop.run (Loop.collectBoxed (Loop.fold mixZ mixA (Loop.expand (Loop.range n))))
    (roots, ImmutableArray.toList segs Universal.== List.map model (List.range 0 n))
> try do Loop.run (Loop.fold "" (Text.++) (Loop.map Nat.toText (Loop.range 20)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do
          ⧩
          Right (true, true)

    6 | > try do
          ⧩
          Right true

    11 | > try do
           ⧩
           Right (true, true)

    19 | > try do Loop.run (Loop.fold "" (Text.++) (Loop.map Nat.toText (Loop.range 20)))
           ⧩
           Right "012345678910111213141516171819"
```

`reduce` by `Float.+`, which has a loop of its own in the runner, gives the sum to within
rounding (its grouping is the runner's), at lengths on both sides of the blocks.

``` unison
> try do Scope.run do
    xs = List.map (i -> Nat.toFloat (Nat.mod (i Nat.* 7919) 1000) Float./ 7.0) (List.range 0 9000)
    a = floatsI xs
    same n =
      loop = Loop.run (Loop.reduce -0.0 (Float.+) (Loop.fromArray a 0 n))
      Float.lteq (Float.abs (loop Float.- reduceModel -0.0 (Float.+) (List.take n xs))) 0.000001
    List.all same [0, 1, 127, 128, 4095, 4096, 4097, 8320, 9000]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do
          ⧩
          Right true
```

## Scans by any function

`scan` by a function that isn't one of the sums with a loop of their own, in the Loop README's
order (the model above): by `mixA`, which tells elements' orders apart, over an
array at every length to 70 and on both sides of the blocks, with a captured number, and
over a filtered loop (a gap takes the starting value, and stays a gap).

``` unison :hide
scanned : Nat -> Boolean
scanned n = Scope.run do
  use Nat + *
  xs = List.map (i -> Nat.mod (i * 7919 + n) 1000) (List.range 0 n)
  arr = natsI xs
  src = Loop.fromArray arr 0 n
  k = n + 3
  -- (associative and commutative, 0 its identity, with a captured number)
  f a b = a + b + 2 * k * a * b
  keep x = Nat.neq (Nat.mod x 3) 0
  d = MutablePrimitiveArray.Nats.Scope.new n
  c = Loop.Sink.run (Loop.Sink.into d 0 (Loop.scan mixZ mixA src))
  withK = ImmutableArray.toList (Loop.run (Loop.collectBoxed (Loop.scan 0 f src)))
  gaps = ImmutableArray.toList (Loop.run (Loop.collectBoxed (Loop.scan mixZ mixA (Loop.filter keep src))))
  sm = scanModel mixZ mixA (List.map (x -> if keep x then x else mixZ) xs)
  mgaps = List.foldLeft (acc i -> if keep (List.at! i xs) then acc :+ List.at! i sm else acc) [] (List.range 0 n)
  (MutablePrimitiveArray.toList d Universal.== scanModel mixZ mixA xs)
    && Nat.eq c n
    && (withK Universal.== scanModel 0 f xs)
    && (gaps Universal.== mgaps)
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad n -> if scanned n then bad else bad :+ n) [] (List.range 0 70 List.++ [4095, 4096, 4097])
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad n -> if scanned n then bad else bad :+ n) [] (List.range 0 70 List.++ [4095, 4096, 4097])
          ⧩
          Right []
```

## Random pipelines

Pipelines over a root space chosen at random, each built together with a model of its slots
(a list, a gap as `None`), at lengths on both sides of the runner's blocks of 4096 slots.
Each pipeline's results, all from one run, must equal the model's: a reduction, a fold, a
write (a gap leaves its element alone), a collect and a collectBoxed. Some lambdas call a
function, which a walk can't compile, so those results come from the generic path; some
capture values.

``` unison :hide
-- a loop of a root space, and the model of its slots
type P = P (Loop () (Nest One) Nat) [Optional Nat]

List.zipWith : (a -> b ->{g} c) -> [a] -> [b] ->{g} [c]
List.zipWith f xs ys =
  go acc i = match (List.at i xs, List.at i ys) with
    (Some x, Some y) -> go (acc :+ f x y) (i Nat.+ 1)
    _ -> acc
  go [] 0

List.somes : [Optional a] -> [a]
List.somes = List.foldLeft (acc -> cases
  Some x -> acc :+ x
  None -> acc) []

getOrElse : a -> Optional a -> a
getOrElse z = cases
  Some x -> x
  None -> z

-- a running fold over the slots, the gap's slot a gap
runningModel : b -> (b -> a -> b) -> [Optional a] -> [Optional b]
runningModel z f xs =
  step = cases
    (acc, out), Some x ->
      acc' = f acc x
      (acc', out :+ Some acc')
    (acc, out), None -> (acc, out :+ None)
  at2 (List.foldLeft step (z, []) xs)

-- a function a walk can't compile: a call
slowly : Nat -> Nat
slowly x = x Nat.* 5

pRange : Nat -> P
pRange n = P (Loop.range n) (List.map Some (List.range 0 n))

pMap : (Nat -> Nat) -> P -> P
pMap f = cases P l xs -> P (Loop.map f l) (List.map (Optional.map f) xs)

pFilter : (Nat -> Boolean) -> P -> P
pFilter p = cases
  P l xs ->
    keep = cases
      Some x | p x -> Some x
      _ -> None
    P (Loop.filter p l) (List.map keep xs)

pThrough : (Nat -> Boolean) -> P -> P
pThrough p = cases
  P l xs ->
    -- (the segment ends with the slot that passes)
    step = cases
      (true, out), _ -> (true, out)
      (_, out), Some x -> (p x, out :+ Some x)
      (_, out), None -> (false, out :+ None)
    P (Loop.takeThrough p l) (at2 (List.foldLeft step (false, []) xs))

pZip : (Nat -> Nat -> Nat) -> P -> P -> P
pZip f a b = match (a, b) with
  (P l xs, P m ys) ->
    both = cases
      Some x, Some y -> Some (f x y)
      _, _ -> None
    P (Loop.zipWith f l m) (List.zipWith both xs ys)

pIndex : P -> P
pIndex = cases P l xs -> P (Loop.index l) (List.map Some (List.range 0 (List.size xs)))

pScan : P -> P
pScan = cases
  P l xs ->
    sums = runningModel 0 (Nat.+) (List.map (o -> Some (getOrElse 0 o)) xs)
    P (Loop.scan 0 (Nat.+) l) (List.zipWith (o s -> Optional.map (_ -> getOrElse 0 s) o) xs sums)

pScanLeft : (Nat -> Nat -> Nat) -> P -> P
pScanLeft f = cases P l xs -> P (Loop.scanLeft 1 f l) (runningModel 1 f xs)

pSpread : Nat -> P -> P
pSpread c = cases P l xs -> P (Loop.spread (Loop.scalar c) l) (List.map (Optional.map (_ -> c)) xs)

-- a gather from an array of k elements, each index taken mod k
pGather : Nat -> PrimitiveArray Nat -> [Nat] -> P -> P
pGather k arr elems p = match pMap (i -> Nat.mod i k) p with
  P l xs -> P (Loop.read arr l) (List.map (Optional.map (i -> List.at! i elems)) xs)

-- the next random number, and a random number below k
rnd : Nat -> Nat
rnd s = s Nat.* 6364136223846793005 Nat.+ 1442695040888963407

below : Nat -> Nat -> Nat
below s k = Nat.mod (Nat.shiftRight s 33) k

maps : [Nat -> Nat]
maps = [x -> x Nat.* 3 Nat.+ 1, x -> Nat.xor x 21845, x -> Nat.shiftRight x 1, x -> Nat.drop x 7, x -> slowly x]

filters : [Nat -> Boolean]
filters = [x -> Nat.lt (Nat.mod x 5) 3, x -> Nat.lt x 1500, x -> Nat.eq (Nat.mod x 2) 0, x -> Nat.lt (slowly x) 4000]

zips : [Nat -> Nat -> Nat]
zips = [x y -> x Nat.+ y, x y -> x Nat.* 7 Nat.+ y, x y -> Nat.xor x y, x y -> slowly x Nat.+ y]

lengths : [Nat]
lengths = [0, 1, 7, 8, 127, 128, 129, 1023, 1024, 1025, 4095, 4096, 4097, 8192, 8193, 9000]

-- A random pipeline from the seed: a root of some length, a few nodes each reading earlier
-- ones, and its last node's results. Whether they equal the model's.
pipeline : Nat -> Boolean
pipeline seed = Scope.run do
  s0 = rnd seed
  n = if Nat.lt (below s0 3) 2 then List.at! (below (rnd s0) (List.size lengths)) lengths else below (rnd s0) 9000
  k = Nat.increment (below (rnd (rnd s0)) 2000)
  elems = List.map (i -> i Nat.* 7 Nat.+ 3) (List.range 0 k)
  arr = natsI elems
  grow s steps ps =
    if steps Nat.== 0 then ps
    else
      s1 = rnd s
      s2 = rnd s1
      s3 = rnd s2
      any s = List.at! (below s (List.size ps)) ps
      at xs s = List.at! (below s (List.size xs)) xs
      c1 = below s2 1000
      c2 = below s3 7
      p = match below s1 12 with
        0 -> pMap (at maps s2) (any s3)
        1 -> pFilter (at filters s2) (any s3)
        2 -> pZip (at zips s2) (any s3) (any (rnd s3))
        3 -> pIndex (any s3)
        4 -> pScan (any s3)
        5 -> pScanLeft (at zips s2) (any s3)
        6 -> pSpread (below s2 100) (any s3)
        7 -> pGather k arr elems (any s3)
        -- lambdas that capture values: one plan for each, the values its
        -- first arguments, or with more than fit, the values in the plan
        8 -> pMap (x -> x Nat.* c2 Nat.+ c1) (any s3)
        9 -> pZip (x y -> Nat.xor (x Nat.+ c1) y) (any s3) (any (rnd s3))
        11 -> pThrough (at filters s2) (any s3)
        _ -> pZip (x y -> x Nat.* c2 Nat.+ y Nat.+ c1) (any s3) (any (rnd s3))
      grow s3 (steps Nat.- 1) (ps :+ p)
  ps = grow (rnd (rnd (rnd s0))) (Nat.increment (below (rnd seed) 6)) [pRange n]
  match List.at! (List.size ps Nat.- 1) ps with
    P l xs ->
      dst = nats (List.map (_ -> 0) xs)
      use Loop.Sink map2 value
      results =
        map2 Tuple.pair (value (Loop.zipWith Tuple.pair (Loop.reduce 0 mixC l) (Loop.reduce 0 (Nat.+) l)))
          (map2 Tuple.pair (value (Loop.foldLeft 1 mix l)) (Loop.Sink.into dst 0 l))
      ((r, sum), (f, c)) = Loop.Sink.run results
      collected = MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect Nats.Scope.new l))
      boxed = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
      Nat.eq r (reduceModel 0 mixC (List.map (getOrElse 0) xs))
        && Nat.eq sum (List.foldLeft (Nat.+) 0 (List.somes xs))
        && Nat.eq f (List.foldLeft mix 1 (List.somes xs))
        && Nat.eq c (List.size xs)
        && (MutablePrimitiveArray.toList dst Universal.== List.map (getOrElse 0) xs)
        && (collected Universal.== List.somes xs)
        && (boxed Universal.== List.somes xs)
```

``` ucm :hide
scratch/main> update
```

The seeds whose pipelines disagree with their models: none.

``` unison
> try do List.foldLeft (bad s -> if pipeline s then bad else bad :+ s) [] (List.range 0 10)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad s -> if pipeline s then bad else bad :+ s) [] (List.range 0 10)
          ⧩
          Right []
```

## Tuples and ifs

A lambda that builds a tuple, and one that takes it apart, run without the tuple being
built: a block per field. A pure `if` computes both branches and picks one per slot. Each
result equals its model, at lengths on both sides of the blocks; `convolve` is a fold over
pairs of tap and input, in a child space.

``` unison
> try do
    sizes = [0, 1, 7, 4095, 4096, 4097, 9000]
    pick c x = if Nat.lt x c then x Nat.* 2 else x Nat.+ 100
    ifs n = ImmutableArray.toList (Loop.run (Loop.collectBoxed (Loop.map (x -> if Nat.lt x 5000 then x Nat.* 2 else x Nat.+ 100) (Loop.range n))))
    tuples n =
      pairs = Loop.map (x -> (x, x Nat.* 2 Nat.+ 1)) (Loop.range n)
      Loop.run (Loop.foldLeft 7 (acc -> cases (a, b) -> mix (mix acc a) b) pairs)
    zipped n =
      l = Loop.range n
      Loop.run (Loop.reduce 0 (Nat.+) (Loop.zipWith3 (a b c -> a Nat.* b Nat.+ c) l (Loop.map (x -> x Nat.+ 1) l) l))
    model1 n = List.map (pick 5000) (List.range 0 n)
    model2 n = List.foldLeft (acc x -> mix (mix acc x) (x Nat.* 2 Nat.+ 1)) 7 (List.range 0 n)
    model3 n = List.foldLeft (Nat.+) 0 (List.map (x -> x Nat.* (x Nat.+ 1) Nat.+ x) (List.range 0 n))
    List.all (n -> (ifs n Universal.== model1 n) && Nat.eq (tuples n) (model2 n) && Nat.eq (zipped n) (model3 n)) sizes
> try do Scope.run do
    xs = List.map (i -> Nat.mod (i Nat.* 7919) 1000) (List.range 0 9005)
    ks = [3, 1, 4, 1, 5]
    conv = Loop.convolve (acc k x -> acc Nat.* 3 Nat.+ k Nat.* x) 1 (natsI ks) 0 5 (natsI xs) 0 9000
    model = List.map (i -> List.foldLeft (acc t -> acc Nat.* 3 Nat.+ List.at! t ks Nat.* List.at! (i Nat.+ t) xs) 1 (List.range 0 5)) (List.range 0 9000)
    ImmutableArray.toList (Loop.run (Loop.collectBoxed conv)) Universal.== model
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do
          ⧩
          Right true

    15 | > try do Scope.run do
           ⧩
           Right true
```

## Ifs in compiled loops

A lambda with an `if` computes both branches and chooses: in a loop the JIT compiles, as in
the blocks, whether the `if` is the lambda's result or a value it goes on to use. A branch
that would fail where it isn't taken (a division by an element that is zero only where the
other branch is chosen) must not fail the run.

``` unison
> try do Scope.run do
    use Nat + *
    ok n =
      xs = List.map (i -> Nat.mod (i * 7919) 13) (List.range 0 n)
      a = natsI xs
      d = MutablePrimitiveArray.Nats.Scope.new n
      f x = if Nat.eq x 0 then 5 else Nat.mod 1000 x
      g x = (if Nat.lt x 6 then x * 3 else x + 100) + 1
      c = Loop.Sink.run (Loop.Sink.into d 0 (Loop.map f (Loop.fromArray a 0 n)))
      s = Loop.run (Loop.reduce 0 (Nat.+) (Loop.map g (Loop.fromArray a 0 n)))
      (MutablePrimitiveArray.toList d Universal.== List.map f xs) && Nat.eq c n && Nat.eq s (List.foldLeft (Nat.+) 0 (List.map g xs))
    List.all ok [0, 1, 7, 8, 9, 100, 4096, 5000]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do
          ⧩
          Right true
```

## Sums in compiled lambdas

A lambda that builds a sum and matches on it, through helpers that return `Optional`,
`Either` or a type of its own, computes every arm and chooses by the tag, in the blocks and
in a loop the JIT compiles. An arm that would fail where it isn't taken (a division by an
element that is zero only where the other constructor is built) must not fail the run, and a
match of a number is a select too. Each is checked against the same function over a list.

``` unison
type Shape = Circle Float | Rect Float Float | Blank

> try do Scope.run do
    use Nat + *
    half x = if Nat.eq (Nat.mod x 2) 0 then Some (x * 10) else None
    orZero = cases
      Some y -> y
      None -> 0
    safeDiv x = if Nat.eq x 0 then None else Some (1000 Nat./ x)
    shapeOf x = match Nat.mod x 3 with
      0 -> Shape.Circle (Nat.toFloat x)
      1 -> Shape.Rect (Nat.toFloat x) 2.0
      _ -> Shape.Blank
    area = cases
      Shape.Circle r -> 3.0 Float.* r Float.* r
      Shape.Rect w h -> w Float.* h
      Shape.Blank -> 0.5
    eith x = if Nat.lt x 6 then Left x else Right (Nat.toFloat x Float.* 0.25)
    fromE = cases
      Left n -> Nat.toFloat n Float.* 2.0
      Right f -> f Float.+ 0.5
    pairs x = match (if Nat.lt x 5 then Some (x, x + 1) else None) with
      Some (a, b) -> a * b
      None -> 7
    wild x = match shapeOf x with
      Shape.Circle r -> r
      _ -> 1.0
    digits x = match x with
      0 -> 100
      3 -> 300
      7 -> 700
      _ -> x
    ok n =
      xs = List.map (i -> Nat.mod (i * 7919) 13) (List.range 0 n)
      src = Loop.fromArray (natsI xs) 0 n
      nats f = MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Nats.Scope.new (Loop.map f src))) Universal.== List.map f xs
      floats f = MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Floats.Scope.new (Loop.map f src))) Universal.== List.map f xs
      nats (x -> orZero (half x))
        && nats (x -> orZero (safeDiv x))
        && floats (x -> area (shapeOf x))
        && floats (x -> fromE (eith x))
        && nats pairs
        && floats wild
        && nats digits
    List.all ok [0, 1, 7, 8, 9, 100, 4096, 5000]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type Shape

  Run `update` to apply these changes to your codebase.

    3 | > try do Scope.run do
          ⧩
          Right true
```

## Comparisons of any values, casts, powers and constants in lambdas

A lambda may compare numbers with the comparisons that take any two values
(`Universal.==`, `Universal.<` and the rest, `Universal.compare`), whose order of Floats is
not `Float.<`'s (a NaN has a place in it, and equality is of the bits); cast a number to
another type (`Nat.toInt`, `Float.toRepresentation`, `Char.toNat`); use `Nat.pow`, `Int.pow`,
`Float.atan2`, `Nat.isEven` and the like; and name a constant of the program that was
computed. Each is checked on every pair of some awkward numbers against the same function
over a list.

``` unison
tau : Float
tau = 2.0 Float.* Float.sqrt 9.8696

pairsAgree : PrimitiveArray e -> [e] -> (e -> e -> r) ->{Exception} Boolean
pairsAgree arr xs f =
  n = List.size xs
  i = Loop.range (n Nat.* n)
  l = Loop.zipWith f (Loop.read arr (Loop.map (k -> k Nat./ n) i)) (Loop.read arr (Loop.map (k -> Nat.mod k n) i))
  model = List.map (k -> f (List.at! (k Nat./ n) xs) (List.at! (Nat.mod k n) xs)) (List.range 0 (n Nat.* n))
  ImmutableArray.toList (Loop.run (Loop.collectBoxed l)) Universal.== model

> try do
    bits = Float.toRepresentation
    fl = [0.0, 0.0 Float.* -1.0, 1.0, -1.0, 2.5, -2.5, 1.0e300, -1.0e300, 5.0e-324, 1.0 Float./ 0.0, -1.0 Float./ 0.0, 0.0 Float./ 0.0, 3.0, 0.1]
    fa = floatsI fl
    nl = [0, 1, 2, 3, 63, 64, 65, 1000, 9223372036854775807, 9223372036854775808, 18446744073709551615, 7]
    na = natsI nl
    il = [+0, +1, -1, +2, -2, +63, -64, +9223372036854775807, -9223372036854775808, +1000, -1000]
    ia = intsI il
    [ pairsAgree fa fl (x y -> bits (Float.atan2 x y)),
      pairsAgree fa fl (x y -> x Universal.== y),
      pairsAgree fa fl (x y -> x Universal.< y),
      pairsAgree fa fl (x y -> x Universal.<= y),
      pairsAgree fa fl (x y -> x Universal.> y),
      pairsAgree fa fl (x y -> x Universal.>= y),
      pairsAgree fa fl (x y -> Universal.compare x y),
      pairsAgree fa fl (x y -> bits (x Float.* tau Float.+ y)),
      pairsAgree fa fl (x y -> bits x Nat.+ Int.toRepresentation (Float.truncate y)),
      pairsAgree fa fl (x y -> if x Universal.< y then bits x else bits (Float.fromRepresentation (bits y Nat.+ 1))),
      pairsAgree na nl (x y -> x Universal.== y),
      pairsAgree na nl (x y -> x Universal.< y),
      pairsAgree na nl (x y -> x Universal.>= y),
      pairsAgree na nl (x y -> Universal.compare x y),
      pairsAgree na nl (x y -> Nat.pow x (Nat.mod y 70)),
      pairsAgree na nl (x y -> Nat.isEven x),
      pairsAgree na nl (x y -> Boolean.not (Nat.isOdd y) && Nat.isEven x),
      pairsAgree na nl (x y -> Nat.toInt x Int.+ Nat.toInt y),
      pairsAgree na nl (x y -> Char.toNat (Char.fromNat (Nat.mod x 1000)) Nat.+ y),
      pairsAgree na nl (x y -> bits (Float.fromRepresentation x) Nat.+ y),
      pairsAgree ia il (x y -> x Universal.== y),
      pairsAgree ia il (x y -> x Universal.< y),
      pairsAgree ia il (x y -> x Universal.<= y),
      pairsAgree ia il (x y -> Universal.compare x y),
      pairsAgree ia il (x y -> Int.pow x (Nat.mod (Int.toRepresentation y) 70)),
      pairsAgree ia il (x y -> Int.isEven x),
      pairsAgree ia il (x y -> if Int.isOdd y then Int.toRepresentation x else 3) ]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + pairsAgree : PrimitiveArray e
                 -> [e]
                 -> (e -> e -> r)
                 ->{Exception} Boolean
  + tau        : Float

  Run `update` to apply these changes to your codebase.

    12 | > try do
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
             , true
             ]
```

## Functions that call functions

A function given to a loop is partially evaluated before the loop's program is made
(`Unison.Runtime.Machine.loopFunction`), once for its code: the functions it calls are
unfolded into it, however deep; a closure it makes and hands to a helper is gone; a
recursion on a number the code names is so many steps; a constant of the program that is
a tuple is its numbers; and a constructor built and matched in the one function is not
built. What the function captured is known by its shape: a tuple or a record it captured is
its numbers, and a function it captured is unfolded like any other, whatever that one
captured in turn. Each of these ran on the generic path before. A function may be long
(the one before last is some hundreds of operations); the last is more than a loop's
program takes, and runs on the generic path. Each is checked against the same
function over a list.

``` unison
d1 x = x Nat.+ 1
d2 x = d1 x Nat.* 3
d3 x = d2 x Nat.+ 5
d4 x = Nat.xor (d3 x) 9
d5 x = d4 x Nat.+ 1
d6 x = d5 x Nat.* 7
d7 x = d6 x Nat.+ 2
d8 x = Nat.drop (d7 x) 4
d9 x = d8 x Nat.* 3
d10 x = d9 x Nat.+ d1 x
d11 x = d10 x Nat.+ 11
d12 x = d11 x Nat.* d2 x

twice : (Nat -> Nat) -> Nat -> Nat
twice f x = f (f x)

power : Nat -> Float -> Float
power n x = if Nat.eq n 0 then 1.0 else x Float.* power (Nat.drop n 1) x

corner : (Nat, Nat)
corner = (3, 40)

type Tok = Num Nat | Span (Nat, Nat) | Stop

tokOf : Nat -> Tok
tokOf x = match Nat.mod x 3 with
  0 -> Tok.Num x
  1 -> Tok.Span (x, x Nat.* 2)
  _ -> Tok.Stop

valOf : Tok -> Nat
valOf = cases
  Tok.Num n -> n
  Tok.Span (a, b) -> a Nat.+ b
  Tok.Stop -> 7

andThen : (a -> b) -> (b -> c) -> a -> c
andThen f g = x -> g (f x)

mapAgree : [Nat] -> (Nat -> r) ->{Exception} Boolean
mapAgree xs f =
  l = Loop.map f (Loop.fromArray (natsI xs) 0 (List.size xs))
  ImmutableArray.toList (Loop.run (Loop.collectBoxed l)) Universal.== List.map f xs

> try do
    xs = List.map (i -> Nat.mod (i Nat.* 7919) 1013) (List.range 0 700) ++ [0, 1, 18446744073709551615, 9223372036854775808]
    k = 17
    p = (k, 40)
    rec = Tok.Span (k, 9)
    g y = y Nat.+ at2 p
    [ mapAgree xs d12,
      mapAgree xs (x -> x Nat.* at1 p Nat.+ at2 p),
      mapAgree xs (x -> valOf rec Nat.+ x),
      mapAgree xs (x -> g (g x) Nat.* 3),
      mapAgree xs (andThen g (andThen (Nat.xor k) d2)),
      mapAgree xs (x -> d12 x Nat.+ k),
      mapAgree xs (x -> twice (y -> y Nat.* 3 Nat.+ x) x),
      mapAgree xs (x -> twice (twice d3) x),
      mapAgree xs (x -> Float.toRepresentation (power 7 (Nat.toFloat x))),
      mapAgree xs (x -> x Nat.* at1 corner Nat.+ at2 corner),
      mapAgree xs (x -> valOf (tokOf x)),
      mapAgree xs (andThen d5 (andThen (Nat.xor 5) d2)),
      mapAgree xs (x -> if Nat.lt (d6 x) 20000 then d12 x else twice d1 x),
      mapAgree xs (twice (twice (twice d12))),
      mapAgree xs (twice (twice (twice (twice (twice (twice (twice d12))))))) ]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type Tok

  + andThen  : (a ->{g1} b) -> (b ->{g} c) -> a ->{g, g1} c
  + corner   : (Nat, Nat)
  + d1       : Nat -> Nat
  + d10      : Nat -> Nat
  + d11      : Nat -> Nat
  + d12      : Nat -> Nat
  + d2       : Nat -> Nat
  + d3       : Nat -> Nat
  + d4       : Nat -> Nat
  + d5       : Nat -> Nat
  + d6       : Nat -> Nat
  + d7       : Nat -> Nat
  + d8       : Nat -> Nat
  + d9       : Nat -> Nat
  + mapAgree : [Nat] -> (Nat -> r) ->{Exception} Boolean
  + power    : Nat -> Float -> Float
  + tokOf    : Nat -> Tok
  + twice    : (Nat ->{g} Nat) -> Nat ->{g} Nat
  + valOf    : Tok -> Nat

  Run `update` to apply these changes to your codebase.

    45 | > try do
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
             ]
```

## Boxed results and sums between nodes

Plans know the type of each word they compute, so a compiled loop builds any result whole:
a `collectBoxed` of computed numbers, tuples, Booleans, and sums, a sum's constructor by its
tag and each field by its constructor's type. A node's values can be a sum, which the next
node matches, filters or merges, and `somes` turns an `Optional`'s tag into the gaps. Each is
checked against the same functions over a list, with gaps from a filter first.

``` unison
type Shape = Circle Float | Rect Float Float | Blank

> try do Scope.run do
    use Nat + *
    half x = if Nat.eq (Nat.mod x 2) 0 then Some (x * 10) else None
    eith x = if Nat.lt x 6 then Left x else Right (Nat.toFloat x Float.* 0.25)
    shapeOf x = match Nat.mod x 3 with
      0 -> Shape.Circle (Nat.toFloat x)
      1 -> Shape.Rect (Nat.toFloat x) 2.0
      _ -> Shape.Blank
    bump = cases
      Some y -> y + 1
      None -> 0
    isSome = cases
      Some _ -> true
      None -> false
    keep x = Nat.neq (Nat.mod x 5) 4
    addSome acc = cases
      Some y -> acc :+ y
      None -> acc
    List.somes xs = List.foldLeft addSome [] xs
    List.filter p xs = List.foldLeft (acc x -> if p x then acc :+ x else acc) [] xs
    ok n =
      xs = List.map (i -> Nat.mod (i * 7919) 13) (List.range 0 n)
      kept = List.filter keep xs
      src = Loop.filter keep (Loop.fromArray (natsI xs) 0 n)
      boxed l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
      same l ys = boxed l Universal.== ys
      same (Loop.map (x -> x * 3) src) (List.map (x -> x * 3) kept)
        && same (Loop.map (x -> Nat.sub x 6) src) (List.map (x -> Nat.sub x 6) kept)
        && same (Loop.map (x -> (x, Nat.toFloat x Float.* 0.5)) src) (List.map (x -> (x, Nat.toFloat x Float.* 0.5)) kept)
        && same (Loop.map (x -> Nat.gt x 6) src) (List.map (x -> Nat.gt x 6) kept)
        && same (Loop.map half src) (List.map half kept)
        && same (Loop.map eith src) (List.map eith kept)
        && same (Loop.map shapeOf src) (List.map shapeOf kept)
        && same (Loop.somes (Loop.map half src)) (List.somes (List.map half kept))
        && same (Loop.map bump (Loop.map half src)) (List.map (x -> bump (half x)) kept)
        && same (Loop.filter isSome (Loop.map half src)) (List.filter isSome (List.map half kept))
        && same (Loop.orElse (Loop.map half (Loop.filter (x -> Nat.lt x 7) src)) (Loop.map (x -> Some x) src))
             (List.map (x -> if Nat.lt x 7 then half x else Some x) kept)
    List.all ok [0, 1, 7, 8, 9, 100, 4096, 5000]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type Shape

  Run `update` to apply these changes to your codebase.

    3 | > try do Scope.run do
          ⧩
          Right true
```

## Accumulators of a sum type

A fold, scan or reduce whose accumulator is a sum (a state machine's state, an `Optional`
best so far) runs as one of tuples does: the accumulator is its tag and its fields, and its
constructors are z's and the ones the function gives, found by planning the function until
they don't grow. Checked against the same functions over lists, at the root and within
segments, with gaps.

``` unison
type St = Idle | Run Nat

> try do Scope.run do
    use Nat + *
    step st x = if Nat.eq x 0 then St.Idle else match st with
      St.Idle -> St.Run 1
      St.Run n -> St.Run (n + 1)
    maxO acc x = match acc with
      None -> Some x
      Some m -> Some (if Nat.lt m x then x else m)
    bothMax a b = match a with
      None -> b
      Some x -> match b with
        None -> a
        Some y -> Some (if Nat.lt x y then y else x)
    keep x = Nat.neq (Nat.mod x 5) 4
    -- each running value, after z
    scanSt xs = at2 (List.foldLeft (acc x -> match acc with (st, out) -> (step st x, out :+ step st x)) (St.Idle, []) xs)
    scanO xs = at2 (List.foldLeft (acc x -> match acc with (o, out) -> (maxO o x, out :+ maxO o x)) (None, []) xs)
    List.flatMap f xs = List.foldLeft (acc x -> acc List.++ f x) [] xs
    List.filter p xs = List.foldLeft (acc x -> if p x then acc :+ x else acc) [] xs
    ok n =
      xs = List.map (i -> Nat.mod (i * 7919) 13) (List.range 0 n)
      kept = List.filter keep xs
      src = Loop.filter keep (Loop.fromArray (natsI xs) 0 n)
      boxed l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
      lens = List.map (x -> Nat.mod x 4) kept
      segs = List.map (k -> List.range 0 k) lens
      boxed (Loop.scanLeft St.Idle step src) Universal.== scanSt kept
        && Loop.run (Loop.foldLeft None maxO src) Universal.== List.foldLeft maxO None kept
        && Loop.run (Loop.reduce None bothMax (Loop.map Some src)) Universal.== List.foldLeft maxO None kept
        && boxed (Loop.scan None bothMax (Loop.map Some src)) Universal.== scanO kept
        && boxed (Loop.foldLeft None maxO (Loop.expand (Loop.map (x -> Nat.mod x 4) src))) Universal.== List.map (List.foldLeft maxO None) segs
        && boxed (Loop.scanLeft St.Idle step (Loop.expand (Loop.map (x -> Nat.mod x 4) src))) Universal.== List.flatMap scanSt segs
    List.all ok [0, 1, 7, 8, 9, 100, 4096, 5000]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type St

  Run `update` to apply these changes to your codebase.

    3 | > try do Scope.run do
          ⧩
          Right true
```

## Lambdas that take Booleans

A loop's Booleans are words of 0 or 1, which a lambda takes as Booleans: matched (an `if`,
`&&`, `||`), negated, or chosen between, and folded over. Checked against the same functions
over lists.

``` unison
> try do Scope.run do
    use Nat + *
    List.filter p xs = List.foldLeft (acc x -> if p x then acc :+ x else acc) [] xs
    keep x = Nat.neq (Nat.mod x 5) 4
    ok n =
      xs = List.map (i -> Nat.mod (i * 7919) 13) (List.range 0 n)
      kept = List.filter keep xs
      src = Loop.filter keep (Loop.fromArray (natsI xs) 0 n)
      bs = Loop.map (x -> Nat.lt x 5) src
      lbs = List.map (x -> Nat.lt x 5) kept
      boxed l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
      boxed (Loop.map (b -> if b then 1 else 0) bs) Universal.== List.map (b -> if b then 1 else 0) lbs
        && boxed (Loop.map Boolean.not bs) Universal.== List.map Boolean.not lbs
        && boxed (Loop.zipWith (b x -> if b then x else 99) bs src) Universal.== List.map (x -> if Nat.lt x 5 then x else 99) kept
        && boxed (Loop.filter (b -> b) bs) Universal.== List.filter (b -> b) lbs
        && boxed (Loop.zipWith (a b -> a && b) bs (Loop.map (x -> Nat.gt x 1) src)) Universal.== List.map (x -> Nat.lt x 5 && Nat.gt x 1) kept
        && boxed (Loop.zipWith (a b -> a || b) bs (Loop.map (x -> Nat.gt x 10) src)) Universal.== List.map (x -> Nat.lt x 5 || Nat.gt x 10) kept
        && Loop.run (Loop.foldLeft 0 (acc b -> if b then acc + 1 else acc) bs) Universal.== List.size (List.filter (b -> b) lbs)
    List.all ok [0, 1, 7, 8, 9, 100, 4096, 5000]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do
          ⧩
          Right true
```

## Folds and scans whose accumulator is a tuple

A `fold` or `scanLeft` whose accumulator is a tuple of numbers, nested as deep as it likes,
keeps a word for each number, with no tuple built; its elements may be tuples too. Against
their models, at lengths on both sides of the blocks: `fibs` (its state the last two
numbers); the least and greatest of a loop in one pass; a running pair over a filtered
loop; a triple; a pair inside a pair, with a captured number; the greatest element and
where it is, over pairs of value and index; and nested tuples for both the accumulator and
the elements.

``` unison :hide
tupled : Nat -> Boolean
tupled n = Scope.run do
  use Nat + *
  xs = List.map (i -> Nat.mod (i * 7919 + n) 1000) (List.range 0 n)
  arr = natsI xs
  src = Loop.fromArray arr 0 n
  keep x = Nat.neq (Nat.mod x 3) 0
  k = n + 5
  -- fibs, wrapping past 2^64
  fs = ImmutableArray.toList (Loop.run (Loop.collectBoxed (fibs n)))
  d = MutablePrimitiveArray.Nats.Scope.new n
  c = Loop.Sink.run (Loop.Sink.into d 0 (fibs n))
  mf = at2 (List.foldLeft (acc _ -> match acc with ((a, b), out) -> ((b, a + b), out :+ b)) ((0, 1), []) (List.range 0 n))
  -- the least and the greatest
  lohi = cases (lo, hi), x -> (if Nat.lt x lo then x else lo, if Nat.lt hi x then x else hi)
  -- a running count and mixed sum of the elements that pass
  step = cases (j, s), x -> (j + 1, mix s x)
  seconds = ImmutableArray.toList (Loop.run (Loop.collectBoxed (Loop.map at2 (Loop.scanLeft (0, 7) step (Loop.filter keep src)))))
  mseconds = at2 (List.foldLeft (acc x -> match acc with (st, out) -> if keep x then (step st x, out :+ at2 (step st x)) else (st, out)) ((0, 7), []) xs)
  -- a triple: count, sum, mixed
  three = cases (j, s, m), x -> (j + 1, s + x, mix m x)
  -- a pair inside a pair, and a captured number
  inner = cases ((a, b), m), x -> ((b + k, a + x), mix m (a + b))
  -- the greatest and where it is: the elements pairs of value and index
  best = cases (v, i), (x, j) -> (if Nat.lt v x then x else v, if Nat.lt v x then j else i)
  pairs = Loop.zipWith (x j -> (x, j)) src (Loop.index src)
  mpairs = List.map (j -> (List.at! j xs, j)) (List.range 0 n)
  -- nested both ways: the elements ((value, index), value + 1)
  deep = cases ((a, b), (m, q)), ((x, j), y) -> ((a + x, mix b j), (mix m y, q + a))
  nest = Loop.zipWith (p y -> (p, y)) pairs (Loop.map (x -> x + 1) src)
  mnest = List.map (j -> ((List.at! j xs, j), List.at! j xs + 1)) (List.range 0 n)
  scanned = ImmutableArray.toList (Loop.run (Loop.collectBoxed (Loop.map (cases ((a, _), (_, q)) -> a + q) (Loop.scanLeft ((1, 2), (3, 4)) deep nest))))
  mscanned = at2 (List.foldLeft (acc e -> match acc with (st, out) -> match deep st e with ((a, b), (m, q)) -> (((a, b), (m, q)), out :+ (a + q))) (((1, 2), (3, 4)), []) mnest)
  (fs Universal.== mf)
    && (MutablePrimitiveArray.toList d Universal.== mf)
    && Nat.eq c n
    && (Loop.run (Loop.foldLeft (1000, 0) lohi src) Universal.== List.foldLeft lohi (1000, 0) xs)
    && (Loop.run (Loop.foldLeft (0, 7) step (Loop.filter keep src)) Universal.== List.foldLeft (acc x -> if keep x then step acc x else acc) (0, 7) xs)
    && (seconds Universal.== mseconds)
    && (Loop.run (Loop.foldLeft (0, 0, 7) three src) Universal.== List.foldLeft three (0, 0, 7) xs)
    && (Loop.run (Loop.foldLeft ((0, 1), 7) inner src) Universal.== List.foldLeft inner ((0, 1), 7) xs)
    && (Loop.run (Loop.foldLeft (0, 0) best pairs) Universal.== List.foldLeft best (0, 0) mpairs)
    && (Loop.run (Loop.foldLeft ((1, 2), (3, 4)) deep nest) Universal.== List.foldLeft deep ((1, 2), (3, 4)) mnest)
    && (scanned Universal.== mscanned)
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad n -> if tupled n then bad else bad :+ n) [] [0, 1, 2, 7, 100, 4095, 4096, 4097, 9000]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad n -> if tupled n then bad else bad :+ n) [] [0, 1, 2, 7, 100, 4095, 4096, 4097, 9000]
          ⧩
          Right []
```

## Counts and sums in folds

A word of a `fold`'s accumulator that the function only adds a number to is a count, and
one it only adds a word of the element to is a sum; neither takes a step for each element
when no other word reads it (the count comes from the number of elements, the sum from a
sum of each block, which wraps the same in any order). The other words are folded
together as before. Against the models, at lengths on both sides of the blocks, with
numbers that wrap past 2^64, and over loops with gaps: a count and a sum; a count by a
captured number; both beside a word that depends on the elements' order; a sum that
another word reads (so it is not split off); nested tuples with elements that are pairs;
and folds of one word, of Nats and of Ints.

``` unison :hide
counted : Nat -> Boolean
counted n = Scope.run do
  use Nat + *
  big = 18446744073709551000
  xs = List.map (i -> Nat.mod (i * 7919 + n) 1000 + (if Nat.eq (Nat.mod i 5) 0 then big else 0)) (List.range 0 n)
  arr = natsI xs
  src = Loop.fromArray arr 0 n
  keep x = Nat.neq (Nat.mod x 3) 0
  kept = List.foldLeft (acc x -> if keep x then acc :+ x else acc) [] xs
  c = n + 3
  both l ys f z = Loop.run (Loop.foldLeft z f l) Universal.== List.foldLeft f z ys
  -- a count and a sum
  cs = cases (k, s), x -> (k + 1, s + x)
  -- a count by a captured number, the sum the other way round, a word kept
  caps = cases (k, s, q), x -> (c + k, x + s, q)
  -- beside a word that depends on the order
  mixed = cases (k, m, s), x -> (k + 2, mix m x, s + x)
  -- a sum that another word reads, and a count that one reads
  read = cases (s, m), x -> (s + x, mix m s)
  readK = cases (k, m), x -> (k + 1, mix m (k + x))
  -- the state swapped: neither a count nor a sum
  swap = cases (a, b), x -> (b + 1, a + x)
  -- nested, the elements pairs of value and index
  pairs = Loop.zipWith (x j -> (x, j)) src (Loop.index src)
  mpairs = List.map (j -> (List.at! j xs, j)) (List.range 0 n)
  deep = cases ((k, sx), (m, sj)), (x, j) -> ((k + 1, sx + x), (mix m j, j + sj))
  -- one word
  is = List.map (i -> Nat.toInt (Nat.mod (i * 7919 + n) 1000) Int.- +500) (List.range 0 n)
  iarr = intsI is
  both src xs cs (5, 7)
    && both (Loop.filter keep src) kept cs (5, 7)
    && both src xs caps (1, 2, 3)
    && both (Loop.filter keep src) kept caps (1, 2, 3)
    && both src xs mixed (0, 7, big)
    && both (Loop.filter keep src) kept mixed (0, 7, big)
    && both src xs read (3, 4)
    && both src xs readK (3, 4)
    && both src xs swap (3, 4)
    && both pairs mpairs deep ((1, 2), (3, 4))
    && both (Loop.filter (cases (x, _) -> keep x) pairs) (List.foldLeft (acc p -> if keep (at1 p) then acc :+ p else acc) [] mpairs) deep ((1, 2), (3, 4))
    && both src xs (+) 11
    && both (Loop.filter keep src) kept (+) 11
    && both src xs (k _ -> k + 3) 11
    && both (Loop.filter keep src) kept (k _ -> c + k) 11
    && both (Loop.fromArray iarr 0 n) is (Int.+) -7
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad n -> if counted n then bad else bad :+ n) [] [0, 1, 7, 127, 128, 129, 1000, 4097, 20000]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad n -> if counted n then bad else bad :+ n) [] [0, 1, 7, 127, 128, 129, 1000, 4097, 20000]
          ⧩
          Right []
```

## Folds carried by one operation

Without the JIT, a word of a `fold`'s or `scanLeft`'s accumulator that goes through one
operation with a value the accumulator isn't in (`s + x * x`) has that value worked out
for each block as a map is, and is then carried through the block in order by a loop for
the operation; so are `acc * c + t` and a comparison that chooses between the accumulator
and the value (a least or greatest). Words that don't read each other each have their
own. The answers are the fold's, to the bit, in every mode. Against the models, at
lengths on both sides of the blocks and over loops with gaps: each form with its
operands both ways round, on Nats, Ints and Floats (a NaN among them); captured numbers;
elements that are pairs; tuples of several such words beside one that isn't; the same as
`scanLeft`; and the forms that are not carried (the accumulator through two operations,
or twice in one).

``` unison :hide
carried : Nat -> Boolean
carried n = Scope.run do
  use Nat + *
  xs = List.map (i -> Nat.mod (i * 7919 + n) 1000 + 1) (List.range 0 n)
  fs = List.map (i -> if Nat.eq i 300 then 0.0 Float./ 0.0 else Nat.toFloat (Nat.mod (i * 7919 + n) 1000) Float./ 7.0 Float.- 60.0) (List.range 0 n)
  is = List.map (i -> Nat.toInt (Nat.mod (i * 7919 + n) 1000) Int.- +500) (List.range 0 n)
  src = Loop.fromArray (natsI xs) 0 n
  fsrc = Loop.fromArray (floatsI fs) 0 n
  isrc = Loop.fromArray (intsI is) 0 n
  keep x = Nat.neq (Nat.mod x 3) 0
  kept = List.foldLeft (acc x -> if keep x then acc :+ x else acc) [] xs
  fkeep x = Float.gt x 3.0
  fkept = List.foldLeft (acc x -> if fkeep x then acc :+ x else acc) [] fs
  c = n + 3
  k = 1.5
  bits = Float.toRepresentation
  running z f ys = at2 (List.foldLeft (acc y -> match acc with (s, out) -> (f s y, out :+ f s y)) (z, []) ys)
  scans l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
  -- a fold and a scanLeft of Nats (or of tuples of them) against the lists'
  nat l ys f z =
    (Loop.run (Loop.foldLeft z f l) Universal.== List.foldLeft f z ys)
      && (scans (Loop.scanLeft z f l) Universal.== running z f ys)
  -- of Floats, by their bits
  flt l ys f z =
    (bits (Loop.run (Loop.foldLeft z f l)) Universal.== bits (List.foldLeft f z ys))
      && (List.map bits (scans (Loop.scanLeft z f l)) Universal.== List.map bits (running z f ys))
  both f z = nat src xs f z && nat (Loop.filter keep src) kept f z
  fboth f z = flt fsrc fs f z && flt (Loop.filter fkeep fsrc) fkept f z
  pairs = Loop.zipWith (x j -> (x, j)) src (Loop.index src)
  mpairs = List.map (j -> (List.at! j xs, j)) (List.range 0 n)
  -- several words, each carried, beside one that reads another
  many = cases (s, lo, h, d), x -> (s + x * x, if Nat.lt x lo then x else lo, h * 31 + x, mix d (s + x))
  fmany = cases (s, hi), x -> (s Float.+ x Float.* x, if Float.gt x hi then x else hi)
  fmanyOk = match (Loop.run (Loop.foldLeft (0.0, -1000.0) fmany fsrc), List.foldLeft fmany (0.0, -1000.0) fs) with
    ((a, b), (a', b')) -> (bits a Universal.== bits a') && (bits b Universal.== bits b')
  fboth (s x -> s Float.+ x Float.* x) 0.5
    && fboth (s x -> x Float.* x Float.+ s) 0.5
    && fboth (Float.+) 0.5
    && fboth (s x -> s Float.- x) 0.5
    && fboth (s x -> x Float.- s) 0.5
    && fboth (s x -> s Float.* (x Float./ 100.0)) 1.5
    && fboth (s x -> (x Float./ 100.0) Float./ (s Float.+ 2.0)) 1.5
    && fboth (s x -> s Float./ (Float.abs x Float.+ 1.0)) 1.5
    && fboth (s x -> Float.max s (x Float.* k)) 0.5
    && fboth (s x -> Float.min (x Float.* k) s) 0.5
    && fboth (s x -> s Float.* k Float.+ x) 0.5
    && fboth (s x -> k Float.* s Float.+ x) 0.5
    && fboth (s x -> x Float.+ s Float.* 0.5) 0.5
    && fboth (s x -> x Float.* x Float.+ 0.25 Float.* s) 0.5
    && fboth (m x -> if Float.gt x m then x else m) 0.5
    && fboth (m x -> if Float.lt m x then x else m) 0.5
    && fboth (m x -> if Float.lteq m x then m else x) 0.5
    && fboth (m x -> if Float.gteq x m then m else x) 0.5
    && fboth (m x -> if Float.lt (x Float.* k) m then x Float.* k else m) 0.5
    && both (h x -> h * 31 + x) 7
    && both (h x -> x + 31 * h) 7
    && both (h x -> c * h + (x + c)) 7
    && both (h x -> h * 31 + h) 7
    && both (h x -> (h + x) * 31) 7
    && both (s x -> s + x * x) 5
    && both (s x -> x * c + s) 5
    && both (s x -> s * x) 5
    && both (s x -> Nat.drop s x) 100000
    && both (s x -> Nat.drop x s) 5
    && both (s x -> Nat.xor s (x * c)) 5
    && both (s x -> Nat.and (Nat.or s x) 1023) 5
    && both (s x -> s Nat./ x + x) 1000000
    && both (s x -> Nat.mod (s + 1000) x) 5
    && both (s x -> Nat.mod x (s + 1)) 5
    && both (m x -> if Nat.lt x m then x else m) 5000
    && both (m x -> if Nat.gt x m then x else m) 5
    && both (m x -> if Nat.lteq m x then m else x) 5000
    && both (m x -> if Nat.gteq m (x * 3) then m else x * 3) 5
    && both (m x -> if Nat.eq m x then m else x) 5
    && both (m x -> if Nat.lt x m then m else m) 5
    && nat isrc is (m x -> if Int.lt x m then x else m) +5
    && nat isrc is (m x -> if Int.gt x m then x else m) -5
    && nat isrc is (s x -> s Int.- x) +5
    && nat isrc is (s x -> x Int.* x Int.- s) +5
    && nat pairs mpairs (cases s, (x, j) -> s + x * j) 5
    && nat pairs mpairs (cases (s, m), (x, j) -> (s + x * j, if Nat.lt m j then j else m)) (5, 0)
    && both many (0, 5000, 7, 1)
    && fmanyOk
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad n -> if carried n then bad else bad :+ n) [] [0, 1, 7, 127, 128, 4097]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad n -> if carried n then bad else bad :+ n) [] [0, 1, 7, 127, 128, 4097]
          ⧩
          Right []
```

## Folds within segments carried by one operation

The same within segments: a fold of each window of an array (up to 300 long, some of no
slots) whose accumulator's words are each carried by one operation has the other
operands worked out for all the child slots of a block at once, then a serial loop over
the segments for each word. Against the models, with slots filtered out: sums of
squares of Floats (to the bit), `acc * 31 + x`, a least and a greatest, a captured
number, tuples of such words, and a tuple with a word that isn't carried (which goes as
before).

``` unison :hide
segCarried : Nat -> Boolean
segCarried seed = Scope.run do
  use Nat + *
  xs = List.map (i -> Nat.mod (i * 7919 + seed) 1000 + 1) (List.range 0 700)
  fs = List.map (x -> Nat.toFloat x Float./ 7.0 Float.- 60.0) xs
  arr = natsI xs
  farr = floatsI fs
  n = 50
  len i = if Nat.eq (Nat.mod i 7) 3 then 0 else Nat.mod (i * 37 + seed) 300
  keep x = Nat.neq (Nat.mod x 3) 0
  fkeep x = Float.gt x 3.0
  c = seed + 3
  i = Loop.range n
  j = Loop.expand (Loop.map len i)
  at = Loop.zipWith (s t -> s + t) (Loop.broadcast i j) j
  vs = Loop.read arr at
  fvs = Loop.read farr at
  run l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
  window ys p = List.take (len p) (List.drop p ys)
  only ok ys = List.foldLeft (acc x -> if ok x then acc :+ x else acc) [] ys
  ps = List.range 0 n
  bits = Float.toRepresentation
  -- a fold of each window of Nats (or into tuples of them), all its slots and
  -- those that pass
  nat f z =
    (run (Loop.foldLeft z f vs) Universal.== List.map (p -> List.foldLeft f z (window xs p)) ps)
      && (run (Loop.foldLeft z f (Loop.filter keep vs)) Universal.== List.map (p -> List.foldLeft f z (only keep (window xs p))) ps)
  flt f z =
    (List.map bits (run (Loop.foldLeft z f fvs)) Universal.== List.map (p -> bits (List.foldLeft f z (window fs p))) ps)
      && (List.map bits (run (Loop.foldLeft z f (Loop.filter fkeep fvs))) Universal.== List.map (p -> bits (List.foldLeft f z (only fkeep (window fs p)))) ps)
  two = cases (s, hi), x -> (s Float.+ x Float.* x, if Float.gt x hi then x else hi)
  twoOk =
    List.map (cases (a, b) -> (bits a, bits b)) (run (Loop.foldLeft (0.5, -1000.0) two fvs))
      Universal.== List.map (p -> match List.foldLeft two (0.5, -1000.0) (window fs p) with (a, b) -> (bits a, bits b)) ps
  flt (s x -> s Float.+ x Float.* x) 0.5
    && flt (s x -> x Float.- s) 0.5
    && flt (s x -> s Float.* 0.5 Float.+ x) 0.5
    && flt (m x -> if Float.gt x m then x else m) 0.5
    && flt (m x -> Float.min m (x Float.* 1.5)) 0.5
    && nat (h x -> h * 31 + x) 7
    && nat (s x -> s + x * c) 5
    && nat (m x -> if Nat.lt x m then x else m) 5000
    && nat (s x -> Nat.drop x s) 5
    && nat (s x -> Nat.mod (s + 1000) x) 5
    && nat (cases (s, lo, h), x -> (s + x * x, if Nat.lt x lo then x else lo, h * 31 + x)) (0, 5000, 7)
    && nat (cases (s, d), x -> (s + x * x, mix d (s + x))) (0, 1)
    && nat (cases (a, b), x -> (b + 1, a + x)) (3, 4)
    && twoOk
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad s -> if segCarried s then bad else bad :+ s) [] (List.range 0 2)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad s -> if segCarried s then bad else bad :+ s) [] (List.range 0 2)
          ⧩
          Right []
```

## Reductions in a loop's registers, and windows

Under the JIT a reduction of a node that only it reads is done by the walk's loop, each
round of 128 slots in registers, with no block of the node's values stored; the kernels'
rounds are on vectors too. And a fold of each window of an array (every segment the same
length, read at the parent's index plus the child's), or a reduction of windows shorter
than a vector, keeps each output's accumulator in a register across its window, eight
outputs at once. All in `reduce`'s order and the fold's: against the models, by
functions that aren't associative and by Floats' least and greatest with a NaN among
them, at lengths on both sides of the rounds, over arrays as they are, computed nodes
and nodes with gaps; two reductions in one run; and windows of several lengths.

``` unison :hide
rounded : Nat -> Boolean
rounded n = Scope.run do
  use Nat + *
  xs = List.map (i -> Nat.mod (i * 7919 + n) 1000 + 1) (List.range 0 n)
  fs = List.map (i -> if Nat.eq i 300 then 0.0 Float./ 0.0 else Nat.toFloat (Nat.mod (i * 7919 + n) 1000) Float./ 7.0 Float.- 60.0) (List.range 0 n)
  src = Loop.fromArray (natsI xs) 0 n
  fsrc = Loop.fromArray (floatsI fs) 0 n
  keep x = Nat.neq (Nat.mod x 3) 0
  c = n + 3
  bits = Float.toRepresentation
  gaps z ys = List.map (x -> if keep x then x else z) ys
  nat f z =
    (Loop.run (Loop.reduce z f src) Universal.== reduceModel z f xs)
      && (Loop.run (Loop.reduce z f (Loop.map (x -> x * c + 1) src)) Universal.== reduceModel z f (List.map (x -> x * c + 1) xs))
      && (Loop.run (Loop.reduce z f (Loop.filter keep src)) Universal.== reduceModel z f (gaps z xs))
      && (Loop.run (Loop.reduce z f (Loop.zipWith (x i -> x + i) (Loop.filter keep src) (Loop.index src))) Universal.== reduceModel z f (List.map (i -> if keep (List.at! i xs) then List.at! i xs + i else z) (List.range 0 n)))
  flt f z =
    closeTo (Loop.run (Loop.reduce z f fsrc)) (reduceModel z f fs)
      && closeTo (Loop.run (Loop.reduce z f (Loop.map (x -> x Float.* 1.5) fsrc))) (reduceModel z f (List.map (x -> x Float.* 1.5) fs))
  both = Loop.run (Loop.zipWith (a b -> (a, b)) (Loop.reduce 0 mixC (Loop.map (x -> x + 1) src)) (Loop.reduce 0.5 Float.max (Loop.map (x -> x Float.* 1.5) fsrc)))
  bothOk = match both with (a, b) -> (a Universal.== reduceModel 0 mixC (List.map (x -> x + 1) xs)) && (bits b Universal.== bits (reduceModel 0.5 Float.max (List.map (x -> x Float.* 1.5) fs)))
  nat mixC 0
    && nat (a b -> a + b + 2 * c * a * b) 0
    && nat (Nat.+) 0
    && nat (Nat.*) 1
    && nat (Nat.xor) 0
    && nat (a b -> if Nat.lt a b then b else a) 0
    && flt (Float.+) -0.0
    && flt (Float.max) 0.5
    && flt (Float.min) 0.5
    && flt (a b -> if Float.gt b a then b else a) 0.5
    && bothOk

windowed : Nat -> Boolean
windowed w = Scope.run do
  use Nat + *
  n = 300
  xs = List.map (i -> Nat.mod (i * 7919 + w) 1000 + 1) (List.range 0 (n + w + 3))
  fs = List.map (x -> Nat.toFloat x Float./ 7.0 Float.- 60.0) xs
  arr = natsI xs
  farr = floatsI fs
  i = Loop.range n
  j = Loop.expand (Loop.map (_ -> w) i)
  at = Loop.zipWith (s t -> s + t) (Loop.broadcast i j) j
  at3 = Loop.zipWith (s t -> s + t + 3) (Loop.broadcast i j) j
  run l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
  window off ys p = List.take w (List.drop (p + off) ys)
  ps = List.range 0 n
  bits = Float.toRepresentation
  (run (Loop.foldLeft 7 mix (Loop.read arr at)) Universal.== List.map (p -> List.foldLeft mix 7 (window 0 xs p)) ps)
    && (run (Loop.foldLeft 7 (h x -> h * 31 + x) (Loop.read arr at3)) Universal.== List.map (p -> List.foldLeft (h x -> h * 31 + x) 7 (window 3 xs p)) ps)
    && (run (Loop.reduce 0 mixC (Loop.read arr at)) Universal.== List.map (p -> reduceModel 0 mixC (window 0 xs p)) ps)
    && closeL (run (Loop.reduce -0.0 (Float.+) (Loop.read farr at))) (List.map (p -> reduceModel -0.0 (Float.+) (window 0 fs p)) ps)
    && (List.map bits (run (Loop.map (s -> s Float./ 5.0) (Loop.foldLeft 0.5 (s x -> s Float.+ x Float.* x) (Loop.read farr at)))) Universal.== List.map (p -> bits (List.foldLeft (s x -> s Float.+ x Float.* x) 0.5 (window 0 fs p) Float./ 5.0)) ps)
    && (run (Loop.foldLeft 1 (m x -> if Nat.lt m x then x else m) (Loop.read arr at)) Universal.== List.map (p -> List.foldLeft (m x -> if Nat.lt m x then x else m) 1 (window 0 xs p)) ps)
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad n -> if rounded n then bad else bad :+ n) [] [0, 1, 7, 127, 128, 129, 256, 257]
> try do List.foldLeft (bad w -> if windowed w then bad else bad :+ w) [] [0, 1, 7, 8, 9, 20]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad n -> if rounded n then bad else bad :+ n) [] [0, 1, 7, 127, 128, 129, 256, 257]
          ⧩
          Right []

    2 | > try do List.foldLeft (bad w -> if windowed w then bad else bad :+ w) [] [0, 1, 7, 8, 9, 20]
          ⧩
          Right []
```

## Eight parents at once

Under the JIT, a walk whose segments are all one length, and whose parents read slots
that lie together across the parents (the same slot for all of them, or the next along a
row), is stepped through eight or sixteen parents at once, a child slot of each at a
time: a matrix product's shape, each output a reduction or a fold over `k` of
`a[i, k]` and `b[k, j]`. Each parent's fold is still from the left and its reduction in
`reduce`'s order, so the answers are the same to the bit. Against the models: products
of matrices of several shapes (rows shorter and longer than a group of parents, inner
lengths on both sides of a reduction's rounds, and none), by a reduction of a function
that isn't associative, by a sum of Floats' products, by a fold with `Float.mulAdd`, by
a fold into a pair, and with a captured number; `b` read down its columns and along a
transposed copy's rows; and of three reads. A reduction's whole vectors go a lane at a
time, each lane's slots combined in their tree as they are read (a round's sixteen, then
what is left in trees of eight, four, two and one), which is the same tree: the inner
lengths have every one of those.

``` unison :hide
products : (Nat, Nat, Nat) -> Boolean
products = cases (r, c, len) -> Scope.run do
  use Nat + *
  xa = List.map (i -> Nat.mod (i * 7919 + r) 1000 + 1) (List.range 0 (r * len))
  xb = List.map (i -> Nat.mod (i * 104729 + c) 1000 + 1) (List.range 0 (len * c))
  fa = List.map (x -> Nat.toFloat x Float./ 7.0 Float.- 60.0) xa
  fb = List.map (x -> Nat.toFloat x Float./ 3.0 Float.- 100.0) xb
  -- b transposed: c rows of len
  xbt = List.map (q -> List.at! (Nat.mod q len * c + q / len) xb) (List.range 0 (c * len))
  a = natsI xa
  b = natsI xb
  bt = natsI xbt
  af = floatsI fa
  bf = floatsI fb
  cap = r + 3
  p = Loop.range (r * c)
  k = Loop.expand (Loop.map (_ -> len) p)
  row = Loop.broadcast (Loop.map (q -> q / c * len) p) k
  col = Loop.broadcast (Loop.map (q -> Nat.mod q c) p) k
  ia = Loop.zipWith (s t -> s + t) row k
  ib = Loop.zipWith (j t -> t * c + j) col k
  ibt = Loop.zipWith (s t -> s + t) (Loop.broadcast (Loop.map (q -> Nat.mod q c * len) p) k) k
  as = Loop.read a ia
  bs = Loop.read b ib
  bts = Loop.read bt ibt
  run l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
  outs = List.range 0 (r * c)
  rowOf ys q = List.take len (List.drop (q / c * len) ys)
  colOf ys q = List.map (t -> List.at! (t * c + Nat.mod q c) ys) (List.range 0 len)
  pairsOf ya yb q =
    ra = rowOf ya q
    cb = colOf yb q
    List.map (t -> (List.at! t ra, List.at! t cb)) (List.range 0 len)
  bits = Float.toRepresentation
  d = MutablePrimitiveArray.Nats.Scope.new (r * c)
  written = Loop.Sink.run (Loop.Sink.into d 0 (Loop.reduce 0 mixC (Loop.zipWith (x y -> x * y + cap) as bs)))
  dl = List.map (i -> MutablePrimitiveArray.read d i) outs
  -- each output's pairs, once
  pq = List.map (pairsOf xa xb) outs
  fq = List.map (pairsOf fa fb) outs
  mixes = List.map (ps -> reduceModel 0 mixC (List.map (cases (x, y) -> x * y + cap) ps)) pq
  pairStep = cases (n, m), (x, y) -> (n + 1, mix m (x * y))
  -- a third read (of a again, by an index of its own)
  as2 = Loop.read a (Loop.zipWith (s t -> s + t) (Loop.broadcast (Loop.map (q -> q / c * len) p) k) k)
  (run (Loop.reduce 0 mixC (Loop.zipWith (x y -> x * y + cap) as bs)) Universal.== mixes)
    && (run (Loop.reduce 0 mixC (Loop.zipWith (x y -> x * y + cap) as bts)) Universal.== mixes)
    && (written Universal.== r * c)
    && (dl Universal.== mixes)
    && (run (Loop.reduce 0 mixC (Loop.zipWith (xy z -> xy + z) (Loop.zipWith (x y -> x * y + cap) as bs) as2)) Universal.== List.map (ps -> reduceModel 0 mixC (List.map (cases (x, y) -> x * y + cap + x) ps)) pq)
    && closeL (run (Loop.reduce -0.0 (Float.+) (Loop.zipWith (Float.*) (Loop.read af ia) (Loop.read bf ib))))
          (List.map (ps -> reduceModel -0.0 (Float.+) (List.map (cases (x, y) -> x Float.* y) ps)) fq)
    && (List.map bits (run (Loop.foldLeft 0.5 (acc -> cases (x, y) -> Float.mulAdd x y acc) (Loop.zipWith (x y -> (x, y)) (Loop.read af ia) (Loop.read bf ib))))
          Universal.== List.map (ps -> bits (List.foldLeft (acc -> cases (x, y) -> Float.mulAdd x y acc) 0.5 ps)) fq)
    && (run (Loop.foldLeft (0, 7) pairStep (Loop.zipWith (x y -> (x, y)) as bs)) Universal.== List.map (ps -> List.foldLeft pairStep (0, 7) ps) pq)
    && (run (Loop.foldLeft 7 (h x -> h * 31 + x) bs) Universal.== List.map (q -> List.foldLeft (h x -> h * 31 + x) 7 (colOf xb q)) outs)
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad s -> if products s then bad else bad :+ s) [] [(3, 5, 4), (9, 17, 1), (1, 40, 130), (1, 9, 300), (4, 16, 0), (20, 20, 20), (1, 64, 260), (2, 17, 100), (3, 24, 61)]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad s -> if products s then bad else bad :+ s) [] [(3, 5, 4), (9, 17, 1), (1, 40, 130), (1, 9, 300), (4, 16, 0), (20, 20, 20), (1, 64, 260), (2, 17, 100), (3, 24, 61)]
          ⧩
          Right []
```

## Rows of parents in strips

Parents that are taken together are often in rows: along a row what they read moves on a
slot at a time, and at the next row it starts again (a matrix product's outputs, row by
row). Then a block of them is done in strips, sixteen parents of each row before the next
sixteen along, so that a strip's reads stay in the cache; a row whose length isn't a
multiple of sixteen ends with its last sixteen. The order parents are done in changes no
answer. That is for rows whose parents read more between them than the first level cache
holds. When the segments are long as well (256 slots and up), a strip is done a
stretch of 128 slots at a time, every row through one stretch before the next, a row's
accumulators kept in between; the product above whose rows are 64 parents of 260 slots goes that way, as do the longer segments here. Against a loop written out over `read`: rows shorter and longer than sixteen and
not multiples of it, more parents than one block holds, collected and written (to a fresh
array, and to the array the loop reads, which sees its old values throughout), a
reduction of the results, and a read past the end in each row's last parent, which fails
with nothing written.

``` unison :hide
stripsModel a b c len q =
  use Nat + * /
  go h t = if Nat.eq t len then h else
    go (h * 31 + PrimitiveArray.read a (q / c * len + t) * PrimitiveArray.read b (t * c + Nat.mod q c)) (t + 1)
  go 7 0

stripsLoop a b r c len =
  use Nat + * /
  p = Loop.range (r * c)
  k = Loop.expand (Loop.map (_ -> len) p)
  as = Loop.read a (Loop.zipWith (s t -> s + t) (Loop.broadcast (Loop.map (q -> q / c * len) p) k) k)
  bs = Loop.read b (Loop.zipWith (j t -> t * c + j) (Loop.broadcast (Loop.map (q -> Nat.mod q c) p) k) k)
  Loop.foldLeft 7 (h -> cases (x, y) -> h * 31 + x * y) (Loop.zipWith (x y -> (x, y)) as bs)

strips : (Nat, Nat, Nat) -> Boolean
strips = cases (r, c, len) -> Scope.run do
  use Nat + * -
  xa = List.map (i -> Nat.mod (i * 7919 + r) 1000 + 1) (List.range 0 (r * len))
  xb = List.map (i -> Nat.mod (i * 104729 + c) 1000 + 1) (List.range 0 (len * c))
  a = natsI xa
  b = natsI xb
  outs = List.range 0 (r * c)
  model = List.map (stripsModel a b c len) outs
  collected = MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Nats.Scope.new (stripsLoop a b r c len)))
  d = MutablePrimitiveArray.Nats.Scope.new (r * c)
  written = Loop.Sink.run (Loop.Sink.into d 0 (stripsLoop a b r c len))
  -- into the array it reads, which has room for the results after what is read
  both = nats (xa List.++ List.map (_ -> 0) outs)
  written2 = Loop.Sink.run (Loop.Sink.into both 0 (stripsLoop (MutablePrimitiveArray.unsafeFreeze both) b r c len))
  reduced =
    if Nat.lt (r * c) 3000 then Loop.run (Loop.reduce 0 mixC (stripsLoop a b r c len)) Universal.== reduceModel 0 mixC model
    else true
  -- b one slot short: the last parent of every row reads past its end
  short = natsI (List.take (len * c - 1) xb)
  e = MutablePrimitiveArray.Nats.Scope.new (r * c)
  failed = handle Loop.Sink.run (Loop.Sink.into e 0 (stripsLoop a short r c len)) with cases
    { _ } -> false
    { Exception.raise _ -> _ } -> true
  (collected Universal.== model)
    && (written Universal.== r * c)
    && (MutablePrimitiveArray.toList d Universal.== model)
    && (written2 Universal.== r * c)
    && (List.take (r * c) (MutablePrimitiveArray.toList both) Universal.== model)
    && reduced
    && failed
    && (MutablePrimitiveArray.toList e Universal.== List.map (_ -> 0) outs)
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad s -> if strips s then bad else bad :+ s) [] [(4, 16, 5), (2, 17, 1000), (40, 64, 9), (1, 64, 260), (1, 100, 170), (1, 40, 420), (1, 16400, 1), (1, 16401, 1), (1, 8200, 2), (1, 33000, 1)]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad s -> if strips s then bad else bad :+ s) [] [(4, 16, 5), (2, 17, 1000), (40, 64, 9), (1, 64, 260), (1, 100, 170), (1, 40, 420), (1, 16400, 1), (1, 16401, 1), (1, 8200, 2), (1, 33000, 1)]
          ⧩
          Right []
```

## Lambdas of any width

A lambda's numbers (the ones it captures, and the words of its arguments) are as many as
it has: nothing about a loop is a fixed size. Against the models, at lengths on both
sides of the vectors, the rounds and the blocks: a map by a lambda that captures ten
numbers; a fold whose accumulator is six words over elements of five, with three
captured numbers, at the root and of each window of an array; its `scanLeft`; and
`reduce` and `scan` by a function of two values of six words, at the root and (`reduce`)
of each window.

``` unison :hide
wide : Nat -> Boolean
wide n = Scope.run do
  use Nat + *
  w = Nat.mod n 5 + 1
  xs = List.map (i -> Nat.mod (i * 7919 + n) 1000) (List.range 0 (n + w))
  arr = natsI xs
  src = Loop.fromArray arr 0 n
  mxs = List.take n xs
  c1 = n + 1
  c2 = n * 3 + 2
  c3 = 77
  c4 = n + 11
  c5 = 5
  c6 = n * n
  c7 = 13
  c8 = n + 8
  c9 = 99
  c10 = n + 10
  f10 x = mix (mix (mix (x + c1) (c2 * x)) (c3 + c4 * x)) (mix (c5 + c6) (mix (c7 * x) (mix (c8 + c9) (c10 + x))))
  -- elements of five words
  el x j = ((x, j), (x + 1, (x * 3, j * j)))
  five = Loop.zipWith el src (Loop.index src)
  mfive = List.map (j -> el (List.at! j xs) j) (List.range 0 n)
  -- an accumulator of six words over them, with three captured numbers
  step = cases ((a, b), (c, d), (e, f)), ((x, j), (y, (v, q))) -> ((b + x, mix a j), (mix c (y + c1), d + v * c2), (mix e q, mix f (a + c3)))
  z6 = ((0, 0), (0, 0), (0, 0))
  -- a function of two values of six words, and such values
  -- (associative and commutative, with z6 its identity, one part with a captured number)
  join = cases ((a, b), (c, d), (e, f)), ((a', b'), (c', d'), (e', f')) -> ((mixC a a', mixC b' b), (mixC c c', d + d' + 2 * c1 * d * d'), (mixC e' e, mixC f f'))
  val6 x = ((x, x + 1), (x * 2, x + c1), (mix x c2, x * x))
  six = Loop.map val6 src
  msix = List.map val6 mxs
  boxed l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
  mscanLeft = at2 (List.foldLeft (acc e -> match acc with (st, out) -> (step st e, out :+ step st e)) (z6, []) mfive)
  -- each window of w: its elements with their place in it
  i = Loop.range n
  j = Loop.expand (Loop.map (_ -> w) i)
  vs = Loop.read arr (Loop.zipWith (s t -> s + t) (Loop.broadcast i j) j)
  wfive = Loop.zipWith el vs j
  mwfive p = List.map (t -> el (List.at! (p + t) xs) t) (List.range 0 w)
  wsix = Loop.map val6 vs
  mwsix p = List.map (t -> val6 (List.at! (p + t) xs)) (List.range 0 w)
  ps = List.range 0 n
  (boxed (Loop.map f10 src) Universal.== List.map f10 mxs)
    && (Loop.run (Loop.foldLeft z6 step five) Universal.== List.foldLeft step z6 mfive)
    && (boxed (Loop.scanLeft z6 step five) Universal.== mscanLeft)
    && (Loop.run (Loop.reduce z6 join six) Universal.== reduceModel z6 join msix)
    && (boxed (Loop.scan z6 join six) Universal.== scanModel z6 join msix)
    && (boxed (Loop.foldLeft z6 step wfive) Universal.== List.map (p -> List.foldLeft step z6 (mwfive p)) ps)
    && (boxed (Loop.reduce z6 join wsix) Universal.== List.map (p -> reduceModel z6 join (mwsix p)) ps)
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad n -> if wide n then bad else bad :+ n) [] [0, 1, 7, 100, 129, 1025, 3000]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad n -> if wide n then bad else bad :+ n) [] [0, 1, 7, 100, 129, 1025, 3000]
          ⧩
          Right []
```

## Rows reduced and folded

Each row of an array reduced or folded, a parent at a time. The row is read at the
parent's number times the rows' length plus the child index (as a slice under each
parent: its index is never made), or at a parent's value plus the child index. A
reduction's whole vectors go by trees made as the code is (a round's sixteen, then what
is left in eight, four, two and one), and a fold's Float is carried as a Float. Against
the models, at rows' lengths with every one of those trees: a reduction by a function
that is neither associative nor commutative, the same with some slots filtered out and
of pairs, a sum of Floats and their greatest by a fold (to the bit), and a row that runs
past the end of its array, which fails. Folds of rows that are all one length go eight
rows at once when there are that many (each row's fold is a chain of its own, so eight
are in flight together), each row's slots read from where the row starts: folds of
Floats, of whole numbers, and into a pair.

``` unison :hide
rowsOf : (Nat, Nat) -> Boolean
rowsOf = cases (rows, len) -> Scope.run do
  use Nat + *
  xs = List.map (i -> Nat.mod (i * 7919 + len) 1000 + 1) (List.range 0 (rows * len))
  fs = List.map (x -> Nat.toFloat x Float./ 7.0 Float.- 60.0) xs
  a = natsI xs
  af = floatsI fs
  p = Loop.range rows
  k = Loop.expand (Loop.map (_ -> len) p)
  scaled = Loop.zipWith (r t -> r * len + t) (Loop.broadcast p k) k
  based = Loop.zipWith (r t -> r + t) (Loop.broadcast (Loop.map (q -> q * len) p) k) k
  row ys q = List.take len (List.drop (q * len) ys)
  keep x = Nat.neq (Nat.mod x 3) 0
  pairMix = cases (a1, b1), (a2, b2) -> (mixC a1 a2, mixC b2 b1)
  greater acc x = if Float.gt x acc then x else acc
  bits = Float.toRepresentation
  run l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
  qs = List.range 0 rows
  short = natsI (List.take (rows * len - 1) xs)
  failed = handle Loop.run (Loop.collectBoxed (Loop.reduce 0 mixC (Loop.read short scaled))) with cases
    { _ } -> Nat.eq (rows * len) 0
    { Exception.raise _ -> _ } -> true
  (run (Loop.reduce 0 mixC (Loop.read a scaled)) Universal.== List.map (q -> reduceModel 0 mixC (row xs q)) qs)
    && (run (Loop.reduce 0 mixC (Loop.read a based)) Universal.== List.map (q -> reduceModel 0 mixC (row xs q)) qs)
    && (run (Loop.reduce 0 mixC (Loop.filter keep (Loop.read a scaled))) Universal.== List.map (q -> reduceModel 0 mixC (List.map (x -> if keep x then x else 0) (row xs q))) qs)
    && (run (Loop.reduce (0, 0) pairMix (Loop.map (x -> (x, x + 1)) (Loop.read a scaled))) Universal.== List.map (q -> reduceModel (0, 0) pairMix (List.map (x -> (x, x + 1)) (row xs q))) qs)
    && closeL (run (Loop.reduce -0.0 (Float.+) (Loop.map (x -> x Float.* x) (Loop.read af scaled)))) (List.map (q -> reduceModel -0.0 (Float.+) (List.map (x -> x Float.* x) (row fs q))) qs)
    && (List.map bits (run (Loop.foldLeft -1000.0 greater (Loop.read af scaled))) Universal.== List.map (q -> bits (List.foldLeft greater -1000.0 (row fs q))) qs)
    && (List.map bits (run (Loop.foldLeft -1000.0 greater (Loop.read af based))) Universal.== List.map (q -> bits (List.foldLeft greater -1000.0 (row fs q))) qs)
    && (run (Loop.foldLeft 7 (h x -> h * 31 + x) (Loop.read a scaled)) Universal.== List.map (q -> List.foldLeft (h x -> h * 31 + x) 7 (row xs q)) qs)
    && (run (Loop.foldLeft (0, 7) (cases (c, h), x -> (c + 1, mix h x)) (Loop.read a based)) Universal.== List.map (q -> List.foldLeft (cases (c, h), x -> (c + 1, mix h x)) (0, 7) (row xs q)) qs)
    && failed
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad s -> if rowsOf s then bad else bad :+ s) [] [(3, 0), (3, 1), (5, 7), (3, 8), (3, 9), (3, 17), (2, 63), (2, 64), (2, 65), (2, 127), (2, 128), (2, 129), (2, 250), (2, 300), (40, 33), (8, 1), (9, 17), (17, 64), (25, 130)]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad s -> if rowsOf s then bad else bad :+ s) [] [(3, 0), (3, 1), (5, 7), (3, 8), (3, 9), (3, 17), (2, 63), (2, 64), (2, 65), (2, 127), (2, 128), (2, 129), (2, 250), (2, 300), (40, 33), (8, 1), (9, 17), (17, 64), (25, 130)]
          ⧩
          Right []
```

## Random nested pipelines

The same, one level down: a random root pipeline, a child space under it (`expand` of
lengths taken from a root node), random nodes of the child space (elementwise, a `broadcast`
of a root node, segment by segment `scan` and `scanLeft`, a gather), and the child space
reduced and folded back up, each segment in its order. The model of a child node is, for
each parent, its segment (a list of slots) or nothing for a parent gap.

``` unison :hide
-- a loop of a child space, and the model of its slots: a segment per parent, or None
type C = C (Loop () (Nest (Nest One)) Nat) [Optional [Optional Nat]]

segMap : ([Optional Nat] -> [Optional Nat]) -> [Optional [Optional Nat]] -> [Optional [Optional Nat]]
segMap f = List.map (Optional.map f)

cExpand : P -> C
cExpand = cases
  P l xs ->
    C (Loop.expand (Loop.map (i -> Nat.mod i 9) l))
      (List.map (Optional.map (v -> List.map Some (List.range 0 (Nat.mod v 9)))) xs)

cMap : (Nat -> Nat) -> C -> C
cMap f = cases C l ss -> C (Loop.map f l) (segMap (List.map (Optional.map f)) ss)

cFilter : (Nat -> Boolean) -> C -> C
cFilter p = cases
  C l ss ->
    keep = cases
      Some x | p x -> Some x
      _ -> None
    C (Loop.filter p l) (segMap (List.map keep) ss)

cZip : (Nat -> Nat -> Nat) -> C -> C -> C
cZip f a b = match (a, b) with
  (C l ss, C m ts) ->
    both = cases
      Some x, Some y -> Some (f x y)
      _, _ -> None
    seg = cases
      Some s, Some t -> Some (List.zipWith both s t)
      _, _ -> None
    C (Loop.zipWith f l m) (List.zipWith seg ss ts)

cBroadcast : P -> C -> C
cBroadcast p c = match (p, c) with
  (P l xs, C m ss) ->
    seg = cases
      x, Some s -> Some (List.map (o -> match (x, o) with
        (Some v, Some _) -> Some v
        _ -> None) s)
      _, None -> None
    C (Loop.broadcast l m) (List.zipWith seg xs ss)

cScan : C -> C
cScan = cases
  C l ss ->
    scanSeg s =
      sums = runningModel 0 (Nat.+) (List.map (o -> Some (getOrElse 0 o)) s)
      List.zipWith (o t -> Optional.map (_ -> getOrElse 0 t) o) s sums
    C (Loop.scan 0 (Nat.+) l) (segMap scanSeg ss)

cScanLeft : (Nat -> Nat -> Nat) -> C -> C
cScanLeft f = cases C l ss -> C (Loop.scanLeft 1 f l) (segMap (runningModel 1 f) ss)

cGather : Nat -> PrimitiveArray Nat -> [Nat] -> C -> C
cGather k arr elems c = match cMap (i -> Nat.mod i k) c with
  C l ss -> C (Loop.read arr l) (segMap (List.map (Optional.map (i -> List.at! i elems))) ss)

-- A random pipeline with a child space: whether its results equal the model's.
nested : Nat -> Boolean
nested seed = Scope.run do
  s0 = rnd (seed Nat.+ 1000)
  n = if Nat.lt (below s0 3) 2 then List.at! (below (rnd s0) (List.size lengths)) lengths else below (rnd s0) 9000
  k = Nat.increment (below (rnd (rnd s0)) 2000)
  elems = List.map (i -> i Nat.* 7 Nat.+ 3) (List.range 0 k)
  arr = natsI elems
  -- the root: a range, maybe filtered or mapped
  r0 = pRange n
  r1 = match below (rnd s0) 3 with
    0 -> r0
    1 -> pFilter (x -> Nat.lt (Nat.mod x 5) 3) r0
    _ -> pMap (x -> x Nat.* 3 Nat.+ 1) r0
  grow s steps cs =
    if steps Nat.== 0 then cs
    else
      s1 = rnd s
      s2 = rnd s1
      s3 = rnd s2
      c1 = below s2 1000
      any s = List.at! (below s (List.size cs)) cs
      at xs s = List.at! (below s (List.size xs)) xs
      c = match below s1 8 with
        0 -> cMap (at maps s2) (any s3)
        1 -> cFilter (at filters s2) (any s3)
        2 -> cZip (at zips s2) (any s3) (any (rnd s3))
        3 -> cBroadcast r1 (any s3)
        4 -> cScan (any s3)
        5 -> cScanLeft (at zips s2) (any s3)
        6 -> cGather k arr elems (any s3)
        _ -> cMap (x -> x Nat.+ c1) (any s3)
      grow s3 (steps Nat.- 1) (cs :+ c)
  cs = grow (rnd (rnd (rnd s0))) (Nat.increment (below (rnd seed) 5)) [cExpand r1]
  match List.at! (List.size cs Nat.- 1) cs with
    C l ss ->
      sums = Loop.reduce 0 mixC l
      folds = Loop.foldLeft 1 mix l
      plus = Loop.reduce 0 (Nat.+) l
      rs = ImmutableArray.toList (Loop.run (Loop.collectBoxed sums))
      fs = ImmutableArray.toList (Loop.run (Loop.collectBoxed folds))
      ps = ImmutableArray.toList (Loop.run (Loop.collectBoxed plus))
      total = Loop.run (Loop.reduce 0 (Nat.+) plus)
      present = List.somes ss
      (rs Universal.== List.map (seg -> reduceModel 0 mixC (List.map (getOrElse 0) seg)) present)
        && (fs Universal.== List.map (seg -> List.foldLeft mix 1 (List.somes seg)) present)
        && (ps Universal.== List.map (seg -> List.foldLeft (Nat.+) 0 (List.somes seg)) present)
        && Nat.eq total (List.foldLeft (Nat.+) 0 (List.map (seg -> List.foldLeft (Nat.+) 0 (List.somes seg)) present))
```

``` ucm :hide
scratch/main> update
```

The seeds whose nested pipelines disagree with their models: none.

``` unison
> try do List.foldLeft (bad s -> if nested s then bad else bad :+ s) [] (List.range 0 4)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad s -> if nested s then bad else bad :+ s) [] (List.range 0 4)
          ⧩
          Right []
```

## Long segments

Segments up to 300 slots long, on both sides of `reduce`'s vectors of 8 and rounds of 128,
each a window of an array: a read at the parent's number plus the child index. The windows
are reduced and folded as they are and with some slots filtered out, under parents that are
all present (even seeds) or filtered themselves (odd ones), and each result must equal its
model.

``` unison :hide
windows : Nat -> Boolean
windows seed = Scope.run do
  use Nat + *
  xs = List.map (i -> Nat.mod (i * 7919 + seed) 1000) (List.range 0 700)
  arr = natsI xs
  n = 150
  len i = Nat.mod (i * 37 + seed) 300
  start i = Nat.mod (i * 11) 50
  present i = (Nat.eq (Nat.mod seed 2) 0) || (Nat.lt (Nat.mod i 5) 3)
  keep x = Nat.neq (Nat.mod x 3) 0
  i = if Nat.eq (Nat.mod seed 2) 0 then Loop.range n else Loop.filter (x -> Nat.lt (Nat.mod x 5) 3) (Loop.range n)
  j = Loop.expand (Loop.map len i)
  vs = Loop.read arr (Loop.zipWith (s t -> s + t + 3) (Loop.broadcast (Loop.map start i) j) j)
  kept = Loop.filter keep vs
  sums = Loop.reduce 0 (Nat.+) vs
  run l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
  segs = List.map (p -> List.map (t -> List.at! (start p + t + 3) xs) (List.range 0 (len p)))
           (List.foldLeft (acc p -> if present p then acc :+ p else acc) [] (List.range 0 n))
  (run (Loop.reduce 0 mixC vs) Universal.== List.map (reduceModel 0 mixC) segs)
    && (run (Loop.foldLeft 1 mix vs) Universal.== List.map (List.foldLeft mix 1) segs)
    && (run (Loop.reduce 0 mixC kept) Universal.== List.map (seg -> reduceModel 0 mixC (List.map (x -> if keep x then x else 0) seg)) segs)
    && (run (Loop.foldLeft 1 mix kept) Universal.== List.map (List.foldLeft (acc x -> if keep x then mix acc x else acc) 1) segs)
    && Nat.eq (Loop.run (Loop.reduce 0 (Nat.+) sums)) (List.foldLeft (Nat.+) 0 (List.map (List.foldLeft (Nat.+) 0) segs))
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad s -> if windows s then bad else bad :+ s) [] (List.range 0 2)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad s -> if windows s then bad else bad :+ s) [] (List.range 0 2)
          ⧩
          Right []
```

Windows of floats summed: the bits of the Loop README's order, at lengths on both sides of the
vectors and the rounds.

``` unison
> try do Scope.run do
    xs = List.map (i -> Nat.toFloat (Nat.mod (i Nat.* 7919) 1000) Float./ 7.0) (List.range 0 1100)
    a = floatsI xs
    lengths = [0, 1, 7, 8, 9, 15, 16, 17, 63, 64, 65, 127, 128, 129, 255, 256, 257, 1000]
    lens = natsI lengths
    i = Loop.range (List.size lengths)
    j = Loop.expand (Loop.read lens i)
    vs = Loop.read a (Loop.zipWith (Nat.+) (Loop.broadcast i j) j)
    sums = ImmutableArray.toList (Loop.run (Loop.collectBoxed (Loop.reduce -0.0 (Float.+) vs)))
    model = List.map (p -> reduceModel -0.0 (Float.+) (List.take (List.at! p lengths) (List.drop p xs))) (List.range 0 (List.size lengths))
    closeL sums model
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do
          ⧩
          Right true
```

More slots than one call of a compiled loop takes (1,200 windows of 500), written into an
array and summed; then a window that runs past the end of its array, which fails as a read
there does, and writes nothing.

``` unison
> try do Scope.run do
    use Nat + *
    xs = List.map (i -> Nat.mod (i * 7919) 1000) (List.range 0 1700)
    a = natsI xs
    dst = MutablePrimitiveArray.Nats.Scope.new 1200
    i = Loop.range 1200
    j = Loop.expand (Loop.map (_ -> 500) i)
    sums = Loop.reduce 0 (Nat.+) (Loop.read a (Loop.zipWith (Nat.+) (Loop.broadcast i j) j))
    total = Loop.run (Loop.reduce 0 (Nat.+) sums)
    written = Loop.Sink.run (Loop.Sink.into dst 0 sums)
    first = List.foldLeft (Nat.+) 0 (List.take 500 xs)
    step acc p = match acc with
      (s, out) ->
        s' = s + List.at! (p + 500) xs Nat.- List.at! p xs
        (s', out :+ s')
    model = at2 (List.foldLeft step (first, [first]) (List.range 0 1199))
    (written, MutablePrimitiveArray.toList dst Universal.== model, Nat.eq total (List.foldLeft (Nat.+) 0 model))
> try do Scope.run do
    a = natsI (List.range 0 100)
    dst = MutablePrimitiveArray.Nats.Scope.new 60
    i = Loop.range 60
    j = Loop.expand (Loop.map (_ -> 50) i)
    sums = Loop.reduce 0 (Nat.+) (Loop.read a (Loop.zipWith (Nat.+) (Loop.broadcast i j) j))
    r = try do Loop.Sink.run (Loop.Sink.into dst 0 sums)
    (r, MutablePrimitiveArray.toList dst Universal.== List.map (_ -> 0) (List.range 0 60))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do
          ⧩
          Right (1200, true, true)

    18 | > try do Scope.run do
           ⧩
           Right
             (Left "Loop.read: array index out of bounds", true)
```

## Tuples reduced and scanned

`reduce` and `scan` over values that are tuples of numbers, in the Loop README's orders (the
models above, which combine whatever they are given): by a function that is neither
associative nor commutative, so that every order gives a different answer; `fibsByMatrix`,
a scan of 2 by 2 matrices; and each window of an array reduced as pairs. With some slots
filtered out, at lengths on both sides of the vectors, the rounds and the blocks.

``` unison :hide
tupleSums : Nat -> Boolean
tupleSums n = Scope.run do
  use Nat + *
  xs = List.map (i -> Nat.mod (i * 7919 + n) 1000) (List.range 0 n)
  arr = natsI xs
  src = Loop.fromArray arr 0 n
  keep x = Nat.neq (Nat.mod x 3) 0
  mixes = cases (a, b), (c, d) -> (mixC a c, mixC d b)
  pairs = Loop.map (x -> (x, x + 1)) src
  mpairs = List.map (x -> (x, x + 1)) xs
  kept = Loop.map (x -> (x, x + 1)) (Loop.filter keep src)
  mkept = List.map (x -> if keep x then (x, x + 1) else (0, 0)) xs
  boxed l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
  seconds l = boxed (Loop.map at2 l)
  mfibs = List.map (cases (_, f, _, _) -> f) (scanModel (1, 0, 0, 1) matMul (List.map (_ -> (1, 1, 1, 0)) (List.range 0 n)))
  (Loop.run (Loop.reduce (0, 0) mixes pairs) Universal.== reduceModel (0, 0) mixes mpairs)
    && (Loop.run (Loop.reduce (0, 0) mixes kept) Universal.== reduceModel (0, 0) mixes mkept)
    && (seconds (Loop.scan (0, 0) mixes pairs) Universal.== List.map at2 (scanModel (0, 0) mixes mpairs))
    && (boxed (fibsByMatrix n) Universal.== mfibs)
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad n -> if tupleSums n then bad else bad :+ n) [] (List.range 0 20 List.++ [127, 128, 129, 255, 256, 300, 4095, 4096, 4100])
> try do Scope.run do
    use Nat + *
    -- each window of an array reduced as pairs
    xs = List.map (i -> Nat.mod (i * 7919) 1000) (List.range 0 700)
    arr = natsI xs
    n = 40
    len i = Nat.mod (i * 37) 300
    mixes = cases (a, b), (c, d) -> (mixC a c, mixC d b)
    i = Loop.range n
    j = Loop.expand (Loop.map len i)
    vs = Loop.map (x -> (x, x + 1)) (Loop.read arr (Loop.zipWith (s t -> s + t) (Loop.broadcast i j) j))
    got = ImmutableArray.toList (Loop.run (Loop.collectBoxed (Loop.map (cases (a, b) -> mix a b) (Loop.reduce (0, 0) mixes vs))))
    model = List.map (p -> match reduceModel (0, 0) mixes (List.map (x -> (x, x + 1)) (List.take (len p) (List.drop p xs))) with (a, b) -> mix a b) (List.range 0 n)
    got Universal.== model
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad n -> if tupleSums n then bad else bad :+ n) [] (List.range 0 20 List.++ [127, 128, 129, 255, 256, 300, 4095, 4096, 4100])
          ⧩
          Right []

    2 | > try do Scope.run do
          ⧩
          Right true
```

## Scans within long segments

`scan` and `scanLeft` restart in each segment. Windows of an array up to 300 long, scanned
and then reduced or folded, against the models: `scanLeft` by `mix` (each slot from the one
before, skipping gaps), and `scan` by `Float.+`, whose order within a segment shows in the
bits of the sums.

``` unison :hide
segScans : Nat -> Boolean
segScans seed = Scope.run do
  use Nat + *
  xs = List.map (i -> Nat.mod (i * 7919 + seed) 1000) (List.range 0 700)
  fxs = List.map (x -> Nat.toFloat x Float./ 7.0) xs
  arr = natsI xs
  farr = floatsI fxs
  n = 60
  len i = Nat.mod (i * 37 + seed) 300
  keep x = Nat.neq (Nat.mod x 3) 0
  i = Loop.range n
  j = Loop.expand (Loop.map len i)
  ix = Loop.zipWith (s t -> s + t) (Loop.broadcast i j) j
  vs = Loop.read arr ix
  fvs = Loop.read farr ix
  run l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
  window ys p = List.take (len p) (List.drop p ys)
  running z f ys = at2 (List.foldLeft (acc y -> match acc with (s, out) -> (f s y, out :+ f s y)) (z, []) ys)
  ps = List.range 0 n
  -- scanLeft, all slots and with some filtered out, reduced and folded
  lefts = Loop.scanLeft 5 mix vs
  mlefts p = running 5 mix (window xs p)
  keptL = Loop.scanLeft 5 mix (Loop.filter keep vs)
  mkept p = running 5 mix (List.foldLeft (acc x -> if keep x then acc :+ x else acc) [] (window xs p))
  -- scan by Float.+, reduced by Float.+: to within rounding
  sums = Loop.reduce -0.0 (Float.+) (Loop.scan -0.0 (Float.+) fvs)
  msums p = reduceModel -0.0 (Float.+) (scanModel -0.0 (Float.+) (window fxs p))
  (run (Loop.reduce 0 mixC lefts) Universal.== List.map (p -> reduceModel 0 mixC (mlefts p)) ps)
    && (run (Loop.foldLeft 1 mix lefts) Universal.== List.map (p -> List.foldLeft mix 1 (mlefts p)) ps)
    && (run (Loop.foldLeft 1 mix keptL) Universal.== List.map (p -> List.foldLeft mix 1 (mkept p)) ps)
    && closeL (run sums) (List.map msums ps)
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad s -> if segScans s then bad else bad :+ s) [] (List.range 0 2)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad s -> if segScans s then bad else bad :+ s) [] (List.range 0 2)
          ⧩
          Right []
```

## Scans of tuples within segments

Within each window of an array (up to 300 long), running values that are tuples: `scanLeft`
with a pair for its state, and `scan` over pairs in `scan`'s order, each then brought back
up to its parent, with some slots filtered out. Against the models.

``` unison :hide
segTupleScans : Nat -> Boolean
segTupleScans seed = Scope.run do
  use Nat + *
  xs = List.map (i -> Nat.mod (i * 7919 + seed) 1000) (List.range 0 700)
  arr = natsI xs
  n = 50
  len i = Nat.mod (i * 37 + seed) 300
  keep x = Nat.neq (Nat.mod x 3) 0
  i = Loop.range n
  j = Loop.expand (Loop.map len i)
  vs = Loop.read arr (Loop.zipWith (s t -> s + t) (Loop.broadcast i j) j)
  run l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
  window p = List.take (len p) (List.drop p xs)
  ps = List.range 0 n
  running z f ys = at2 (List.foldLeft (acc y -> match acc with (s, out) -> (f s y, out :+ f s y)) (z, []) ys)
  -- scanLeft, its state a pair: a count and a mixed sum of the slots that pass
  step = cases (k, s), x -> (k + 1, mix s x)
  lefts = Loop.map (cases (k, s) -> mix k s) (Loop.scanLeft (0, 7) step (Loop.filter keep vs))
  mlefts p = List.map (cases (k, s) -> mix k s) (running (0, 7) step (List.foldLeft (acc x -> if keep x then acc :+ x else acc) [] (window p)))
  -- (a reduction has its starting value where a slot is a gap)
  mleftsZ p = at2 (List.foldLeft (acc x -> match acc with (st, out) -> if keep x then (step st x, out :+ (match step st x with (k, s) -> mix k s)) else (st, out :+ 0)) ((0, 7), []) (window p))
  -- scan over pairs, in scan's order
  mixes = cases (a, b), (c, d) -> (mixC a c, mixC d b)
  scans = Loop.map (cases (a, b) -> mix a b) (Loop.scan (0, 0) mixes (Loop.map (x -> (x, x + 1)) vs))
  mscans p = List.map (cases (a, b) -> mix a b) (scanModel (0, 0) mixes (List.map (x -> (x, x + 1)) (window p)))
  (run (Loop.foldLeft 1 mix lefts) Universal.== List.map (p -> List.foldLeft mix 1 (mlefts p)) ps)
    && (run (Loop.reduce 0 mixC lefts) Universal.== List.map (p -> reduceModel 0 mixC (mleftsZ p)) ps)
    && (run (Loop.reduce 0 mixC scans) Universal.== List.map (p -> reduceModel 0 mixC (mscans p)) ps)
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad s -> if segTupleScans s then bad else bad :+ s) [] (List.range 0 2)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad s -> if segTupleScans s then bad else bad :+ s) [] (List.range 0 2)
          ⧩
          Right []
```

## Tuples in segments

Within a child space: elements that are tuples, and folds of each segment into a tuple.
Windows of an array, each folded: its least and greatest in one pass; its greatest element
and where in the window it is (the elements pairs of value and index); a fold of pairs of
tap and input by a word; and a nested accumulator. Against their models.

``` unison :hide
segmented : Nat -> Boolean
segmented n = Scope.run do
  use Nat + *
  w = Nat.mod n 7 + 1
  xs = List.map (i -> Nat.mod (i * 7919 + n) 1000) (List.range 0 (n + w))
  arr = natsI xs
  taps = natsI (List.map (t -> t * 3 + 1) (List.range 0 w))
  i = Loop.range n
  j = Loop.expand (Loop.map (_ -> w) i)
  vs = Loop.read arr (Loop.zipWith (s t -> s + t) (Loop.broadcast i j) j)
  window p = List.take w (List.drop p xs)
  run l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
  lohi = cases (lo, hi), x -> (if Nat.lt x lo then x else lo, if Nat.lt hi x then x else hi)
  best = cases (v, at), (x, t) -> (if Nat.lt v x then x else v, if Nat.lt v x then t else at)
  tap = cases acc, (k, x) -> mix acc (k * x)
  deep = cases ((a, b), c), (x, t) -> ((b + x, a + t), mix c x)
  pairs = Loop.zipWith (x t -> (x, t)) vs j
  mpairs p = List.map (t -> (List.at! (p + t) xs, t)) (List.range 0 w)
  tapped = Loop.zipWith (k x -> (k, x)) (Loop.read taps j) vs
  mtapped p = List.map (t -> (t * 3 + 1, List.at! (p + t) xs)) (List.range 0 w)
  ps = List.range 0 n
  (run (Loop.map (cases (lo, hi) -> hi Nat.- lo) (Loop.foldLeft (1000, 0) lohi vs)) Universal.== List.map (p -> match List.foldLeft lohi (1000, 0) (window p) with (lo, hi) -> hi Nat.- lo) ps)
    && (run (Loop.map at2 (Loop.foldLeft (0, 0) best pairs)) Universal.== List.map (p -> at2 (List.foldLeft best (0, 0) (mpairs p))) ps)
    && (run (Loop.foldLeft 7 tap tapped) Universal.== List.map (p -> List.foldLeft tap 7 (mtapped p)) ps)
    && (run (Loop.map (cases ((a, b), c) -> a + b + c) (Loop.foldLeft ((1, 2), 3) deep pairs)) Universal.== List.map (p -> match List.foldLeft deep ((1, 2), 3) (mpairs p) with ((a, b), c) -> a + b + c) ps)
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad n -> if segmented n then bad else bad :+ n) [] [0, 1, 7, 100, 1023, 1024, 1025, 3000]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad n -> if segmented n then bad else bad :+ n) [] [0, 1, 7, 100, 1023, 1024, 1025, 3000]
          ⧩
          Right []
```

## Loops kept by shape

Under the JIT a write computed by one compiled loop is kept by the shape of its graph, and
a later run of a graph of the same shape skips the analysis; so are a reduction, a fold,
a collect and a scatter of one. Nine shapes, each run many times with other arrays, lengths, offsets and captured numbers,
against their models: a gather, mapped; a filter, whose write leaves the slots that didn't
pass as they were; windows of an array summed (a child space); and reductions of two
arrays zipped, of those filtered, and of the windows' sums; and a fold, a collect and a
scatter of computed values.

``` unison :hide
shaped : Nat -> Boolean
shaped seed = Scope.run do
  use Nat + *
  n = Nat.mod (seed * 37) 150
  k = seed + 3
  off = Nat.mod seed 5
  w = Nat.mod seed 12
  xs = List.map (i -> Nat.mod (i * 7919 + seed) 1000) (List.range 0 (n + 40))
  arr = natsI xs
  is = List.map (i -> Nat.mod (i * 7 + seed) (n + 40)) (List.range 0 n)
  ixs = natsI is
  old = List.map (i -> i + 5000) (List.range 0 (n + 10))
  placed vals = List.take off old List.++ vals List.++ List.drop (off + List.size vals) old
  -- a gather, mapped
  d1 = nats old
  c1 = Loop.Sink.run (Loop.Sink.into d1 off (Loop.map (x -> x * k) (Loop.read arr (Loop.fromArray ixs 0 n))))
  m1 = placed (List.map (i -> List.at! i xs * k) is)
  -- a filter: the slots that pass are written, the others left
  d2 = nats old
  keep x = Nat.neq (Nat.mod x k) 0
  c2 = Loop.Sink.run (Loop.Sink.into d2 off (Loop.filter keep (Loop.map (x -> x + k) (Loop.fromArray arr off n))))
  vals2 = List.map (i -> List.at! (off + i) xs + k) (List.range 0 n)
  m2 = placed (List.map (i -> if keep (List.at! i vals2) then List.at! i vals2 else List.at! (off + i) old) (List.range 0 n))
  -- windows summed
  d3 = nats old
  i = Loop.range n
  j = Loop.expand (Loop.map (_ -> w) i)
  c3 = Loop.Sink.run (Loop.Sink.into d3 off (Loop.reduce 0 (Nat.+) (Loop.read arr (Loop.zipWith (s t -> s + t + off) (Loop.broadcast i j) j))))
  m3 = placed (List.map (p -> List.foldLeft (Nat.+) 0 (List.take w (List.drop (p + off) xs))) (List.range 0 n))
  -- reductions: of two arrays zipped, of those filtered, and of the windows' sums
  zipped = Loop.zipWith (a b -> a * k + b) (Loop.fromArray arr off n) (Loop.fromArray ixs 0 n)
  vals4 = List.map (p -> List.at! (off + p) xs * k + List.at! p is) (List.range 0 n)
  r4 = Loop.run (Loop.reduce 0 mixC zipped)
  r5 = Loop.run (Loop.reduce 0 mixC (Loop.filter keep zipped))
  r6 = Loop.run (Loop.reduce 0 (Nat.+) (Loop.reduce 0 (Nat.+) (Loop.read arr (Loop.zipWith (s t -> s + t + off) (Loop.broadcast i j) j))))
  -- a fold, a collect and a scatter of computed values
  r7 = Loop.run (Loop.foldLeft 3 mix (Loop.filter keep zipped))
  c8 = PrimitiveArray.toList (MutablePrimitiveArray.freeze (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Nats.Scope.new (Loop.map (x -> x + off) (Loop.filter keep zipped)))))
  bins = List.map (i -> i * 2) (List.range 0 8)
  h9 = nats bins
  _ = Loop.Sink.run (Loop.Sink.scatterWith (Nat.+) h9 (Loop.map (x -> Nat.mod x 8) zipped) (Loop.map (x -> x + k) zipped))
  m9 = List.foldLeft (acc x -> List.take (Nat.mod x 8) acc List.++ [List.at! (Nat.mod x 8) acc + x + k] List.++ List.drop (Nat.mod x 8 + 1) acc) bins vals4
  (MutablePrimitiveArray.toList d1 Universal.== m1)
    && (MutablePrimitiveArray.toList d2 Universal.== m2)
    && (MutablePrimitiveArray.toList d3 Universal.== m3)
    && ((c1, c2, c3) Universal.== (n, n, n))
    && Nat.eq r4 (reduceModel 0 mixC vals4)
    && Nat.eq r5 (reduceModel 0 mixC (List.map (x -> if keep x then x else 0) vals4))
    && Nat.eq r6 (List.foldLeft (Nat.+) 0 (List.drop off (List.take (off + n) m3)))
    && Nat.eq r7 (List.foldLeft mix 3 (List.foldLeft (acc x -> if keep x then acc :+ x else acc) [] vals4))
    && (c8 Universal.== List.foldLeft (acc x -> if keep x then acc :+ (x + off) else acc) [] vals4)
    && (MutablePrimitiveArray.toList h9 Universal.== m9)
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad s -> if shaped s then bad else bad :+ s) [] (List.range 0 30)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad s -> if shaped s then bad else bad :+ s) [] (List.range 0 30)
          ⧩
          Right []
```

The same shapes where the analysis would have stopped the run: a slice past the end of
its array, a destination too short, and windows past the end, each raising as on its first
run and writing nothing; then the destination as the array read, which is another shape
(the write is staged whole).

``` unison
> try do Scope.run do
    use Nat + *
    xs = List.range 0 50
    arr = natsI xs
    old = List.map (i -> i + 5000) (List.range 0 60)
    attempt : Nat -> Nat -> Nat -> (Either Text Nat, Boolean)
    attempt size from n =
      d = nats (List.take size old)
      r = try do Loop.Sink.run (Loop.Sink.into d 2 (Loop.filter (x -> Nat.neq (Nat.mod x 4) 0) (Loop.map (x -> x + 4) (Loop.fromArray arr from n))))
      (r, MutablePrimitiveArray.toList d Universal.== List.take size old)
    window : Nat -> Nat -> (Either Text Nat, Boolean)
    window w n =
      d = nats old
      i = Loop.range n
      j = Loop.expand (Loop.map (_ -> w) i)
      r = try do Loop.Sink.run (Loop.Sink.into d 2 (Loop.reduce 0 (Nat.+) (Loop.read arr (Loop.zipWith (s t -> s + t + 2) (Loop.broadcast i j) j))))
      (r, MutablePrimitiveArray.toList d Universal.== old)
    [attempt 60 0 20, attempt 60 40 20, attempt 10 0 20, attempt 60 0 0, window 5 20, window 5 50, window 0 50]
> try do Scope.run do
    use Nat + *
    k = 3
    run : Nat ->{Scope s, Exception} Boolean
    run n =
      xs = List.map (i -> Nat.mod (i * 7919) 1000) (List.range 0 (n + 8))
      arr = nats xs
      is = List.map (i -> Nat.mod (i * 7) n) (List.range 0 n)
      ixs = natsI is
      c = Loop.Sink.run (Loop.Sink.into arr 1 (Loop.map (x -> x * k) (Loop.read (MutablePrimitiveArray.unsafeFreeze arr) (Loop.fromArray ixs 0 n))))
      model = List.take 1 xs List.++ List.map (i -> List.at! i xs * k) is List.++ List.drop (n + 1) xs
      (MutablePrimitiveArray.toList arr Universal.== model) && Nat.eq c n
    List.all run [5, 40, 40, 300]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do
          ⧩
          Right
            [ (Right 20, false)
            , ( Left "Loop.read: array index out of bounds"
              , true
              )
            , ( Left "Loop.Sink.into: array index out of bounds"
              , true
              )
            , (Right 0, true)
            , (Right 20, false)
            , ( Left "Loop.read: array index out of bounds"
              , true
              )
            , (Right 50, false)
            ]

    19 | > try do Scope.run do
           ⧩
           Right true
```

## Maps in place

A loop written into an array it reads at the same slots (a map in place, a zip with
another array) runs straight into the array; read at other slots (shifted by one), every
read still comes before any write.

``` unison
> try do Scope.run do
    use Nat + *
    ok n =
      xs = List.map (i -> Nat.mod (i * 7919 + n) 1000) (List.range 0 (n + 1))
      ys = List.map (i -> i * 3) (List.range 0 (n + 1))
      a = nats xs
      b = natsI ys
      c1 = Loop.Sink.run (Loop.Sink.into a 0 (Loop.map (x -> x * 2 + 1) (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 0 n)))
      m1 = List.map (x -> x * 2 + 1) (List.take n xs) List.++ List.drop n xs
      r1 = MutablePrimitiveArray.toList a Universal.== m1
      c2 = Loop.Sink.run (Loop.Sink.into a 0 (Loop.zipWith (x y -> x + y) (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 0 n) (Loop.fromArray b 0 n)))
      m2 = List.map (i -> List.at! i m1 + List.at! i ys) (List.range 0 n) List.++ List.drop n m1
      r2 = MutablePrimitiveArray.toList a Universal.== m2
      c3 = Loop.Sink.run (Loop.Sink.into a 0 (Loop.map (x -> x + 5) (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 1 n)))
      m3 = List.map (i -> List.at! (i + 1) m2 + 5) (List.range 0 n) List.++ List.drop n m2
      r1 && r2 && (MutablePrimitiveArray.toList a Universal.== m3) && ((c1, c2, c3) Universal.== (n, n, n))
    List.all ok [0, 1, 7, 8, 9, 100, 4096, 5000]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do
          ⧩
          Right true
```

## Booleans into Bits arrays

A loop of Booleans (a comparison mapped over an array, two arrays compared) written into a
`Bits` array or collected into one, and a `Bits` array read by a loop: against their models,
at lengths and offsets on both sides of the words of a mask and of the blocks. A slot that
is a gap leaves the array's bit as it was.

``` unison :hide
masked : Nat -> Boolean
masked n = Scope.run do
  use Nat + *
  xs = List.map (i -> Nat.mod (i * 7919 + n) 1000) (List.range 0 n)
  ys = List.map (i -> Nat.mod (i * 104729 + 7) 1000) (List.range 0 n)
  a = natsI xs
  b = natsI ys
  off = Nat.mod n 70
  old = List.map (i -> Nat.eq (Nat.mod i 3) 0) (List.range 0 (n + 80))
  placed vals = List.take off old List.++ vals List.++ List.drop (off + List.size vals) old
  bits bs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Bits.fromList bs)
  big x = Nat.lt 500 x
  keep x = Nat.neq (Nat.mod x 3) 0
  -- a comparison, mapped
  d1 = bits old
  c1 = Loop.Sink.run (Loop.Sink.into d1 off (Loop.map big (Loop.fromArray a 0 n)))
  m1 = placed (List.map big xs)
  -- two arrays compared, some slots filtered out
  d2 = bits old
  _ = Loop.Sink.run (Loop.Sink.into d2 off (Loop.zipWith (x y -> Nat.lt x y) (Loop.filter keep (Loop.fromArray a 0 n)) (Loop.fromArray b 0 n)))
  m2 = placed (List.map (i -> if keep (List.at! i xs) then Nat.lt (List.at! i xs) (List.at! i ys) else List.at! (off + i) old) (List.range 0 n))
  -- collected
  c3 = MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Bits.Scope.new (Loop.map big (Loop.filter keep (Loop.fromArray a 0 n)))))
  m3 = List.foldLeft (acc x -> if keep x then acc :+ big x else acc) [] xs
  -- a Bits array read, and written at another offset
  d4 = bits old
  _ = Loop.Sink.run (Loop.Sink.into d4 3 (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze d1) off n))
  m4 = List.take 3 old List.++ List.map big xs List.++ List.drop (3 + n) old
  (MutablePrimitiveArray.toList d1 Universal.== m1)
    && Nat.eq c1 n
    && (MutablePrimitiveArray.toList d2 Universal.== m2)
    && (c3 Universal.== m3)
    && (MutablePrimitiveArray.toList d4 Universal.== m4)
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad n -> if masked n then bad else bad :+ n) [] [0, 1, 7, 63, 64, 65, 127, 128, 1000, 4095, 4096, 4100, 9000]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad n -> if masked n then bad else bad :+ n) [] [0, 1, 7, 63, 64, 65, 127, 128, 1000, 4095, 4096, 4100, 9000]
          ⧩
          Right []
```

## Scatters of computed indices and values

A `scatterWith` whose indices and values are computed (a histogram of bins worked out from
the elements) against its model, at lengths on both sides of the blocks: by `Nat.+`, and
plain `scatter` (the last value at an index stays), with some pairs filtered out. Then the
destination as the array the bins are read from, and an index out of bounds, which raises
and writes nothing.

``` unison :hide
scattered : Nat -> Boolean
scattered n = Scope.run do
  use Nat + *
  xs = List.map (i -> Nat.mod (i * 7919 + n) 1000) (List.range 0 n)
  arr = natsI xs
  old = List.map (i -> i * 3) (List.range 0 16)
  bin x = Nat.mod x 16
  keep x = Nat.neq (Nat.mod x 5) 0
  put f acc p = match p with
    (i, v) -> List.take i acc List.++ [f (List.at! i acc) v] List.++ List.drop (i + 1) acc
  -- a histogram
  h1 = nats old
  src = Loop.fromArray arr 0 n
  _ = Loop.Sink.run (Loop.Sink.scatterWith (Nat.+) h1 (Loop.map bin src) (Loop.map (x -> x * 2) src))
  m1 = List.foldLeft (put (Nat.+)) old (List.map (x -> (bin x, x * 2)) xs)
  -- some pairs left out
  h2 = nats old
  kept = Loop.filter keep src
  _ = Loop.Sink.run (Loop.Sink.scatterWith (Nat.+) h2 (Loop.map bin kept) (Loop.map (x -> x + 1) src))
  m2 = List.foldLeft (acc x -> if keep x then put (Nat.+) acc (bin x, x + 1) else acc) old xs
  -- plain scatter: the last value at an index stays
  h3 = nats old
  _ = Loop.Sink.run (Loop.Sink.scatter h3 (Loop.map bin src) (Loop.map (x -> x + 7) src))
  m3 = List.foldLeft (put (_ v -> v)) old (List.map (x -> (bin x, x + 7)) xs)
  (MutablePrimitiveArray.toList h1 Universal.== m1)
    && (MutablePrimitiveArray.toList h2 Universal.== m2)
    && (MutablePrimitiveArray.toList h3 Universal.== m3)
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad n -> if scattered n then bad else bad :+ n) [] [0, 1, 7, 64, 127, 128, 1000, 4095, 4096, 4100, 9000]
> try do Scope.run do
    use Nat + *
    -- the bins are read from the array the counts go into: every read comes first
    a = nats [3, 1, 3, 0, 2, 3]
    _ = Loop.Sink.run (Loop.Sink.scatterWith (Nat.+) a (Loop.map (x -> Nat.mod x 4) (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 0 6)) (Loop.map (_ -> 10) (Loop.range 6)))
    -- an index past the end: nothing is written
    b = nats [1, 2, 3, 4]
    r = try do Loop.Sink.run (Loop.Sink.scatterWith (Nat.+) b (Loop.map (x -> x * 2) (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze b) 0 4)) (Loop.map (_ -> 1) (Loop.range 4)))
    (MutablePrimitiveArray.toList a, r, MutablePrimitiveArray.toList b)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad n -> if scattered n then bad else bad :+ n) [] [0, 1, 7, 64, 127, 128, 1000, 4095, 4096, 4100, 9000]
          ⧩
          Right []

    2 | > try do Scope.run do
          ⧩
          Right
            ( [13, 11, 13, 30, 2, 3]
            , Left
                "Loop.Sink.scatterWith: array index out of bounds"
            , [1, 2, 3, 4]
            )
```

## Search in a sorted array

`Loop.searchSorted` gives each value's place in a sorted array, by the binary search of
`search.indices` in the sort's order of the array's elements: Nats, Ints, Floats (`-0.0`
before `+0.0`, every NaN equal and last), arrays whose elements are stored in fewer bits,
an empty array. It is an operation within a space like `read`, so the values searched for
may be computed and the places used by what follows, in one pass: a histogram over bin
edges is a search and a scatter. Each is checked against the same search over a list.

``` unison
-- the search of the PrimitiveArray README, over a list, by a function that says
-- whether one element is before another in the sort's order
searchModel : (a -> a -> Boolean) -> [a] -> a -> Nat
searchModel before sorted q =
  go lo m =
    if Nat.eq m 0 then lo
    else
      h = m Nat./ 2
      if before (List.at! (lo Nat.+ h) sorted) q then go (lo Nat.+ h Nat.+ 1) (Nat.drop m (h Nat.+ 1)) else go lo h
  go 0 (List.size sorted)

-- the sort's order of Floats: -0.0 before +0.0, every NaN equal and last
floatBefore : Float -> Float -> Boolean
floatBefore a b =
  nan x = Boolean.not (Float.eq x x)
  if nan a then false
  else if nan b then true
  else if Float.eq a b then Nat.gt (Float.toRepresentation a) (Float.toRepresentation b) && Float.eq a 0.0
  else Float.lt a b

keep : (a -> Boolean) -> [a] -> [a]
keep p xs = List.foldLeft (acc x -> if p x then acc :+ x else acc) [] xs

searchAgree : (a -> a -> Boolean) -> PrimitiveArray a -> [a] -> PrimitiveArray a -> [a] ->{Exception} Boolean
searchAgree before sorted sl queries ql =
  l = Loop.searchSorted sorted (Loop.fromArray queries 0 (List.size ql))
  ImmutableArray.toList (Loop.run (Loop.collectBoxed l)) Universal.== List.map (searchModel before sl) ql

> try do
    ns = [0, 3, 3, 3, 7, 20, 20, 255, 255]
    nq = [0, 1, 3, 4, 7, 19, 20, 21, 255, 256, 18446744073709551615]
    is = [-9223372036854775808, -5, -5, -1, +0, +3, +3, +9223372036854775807]
    iq = [-9223372036854775808, -6, -5, -4, -1, +0, +1, +3, +4, +9223372036854775807]
    nan = 0.0 Float./ 0.0
    inf = 1.0 Float./ 0.0
    fs = [0.0 Float.- inf, -2.5, 0.0 Float.* -1.0, 0.0, 0.0, 1.5, inf, nan, nan]
    fq = [0.0 Float.- inf, -3.0, -2.5, 0.0 Float.* -1.0, 0.0, 1.0, 1.5, 2.0, inf, nan]
    n = 300
    big = List.map (i -> i Nat.* 3) (List.range 0 n)
    bq = List.map (i -> Nat.mod (i Nat.* 7919) 1000) (List.range 0 700)
    ba = natsI big
    qa = natsI bq
    model = List.map (searchModel Nat.lt big)
    [ searchAgree Nat.lt (natsI ns) ns (natsI nq) nq,
      searchAgree Nat.lt (PrimitiveArray.withElementBits 8 (natsI ns)) ns (natsI nq) nq,
      searchAgree Nat.lt (natsI ns) ns (PrimitiveArray.withElementBits 16 (natsI [0, 1, 3, 4, 7, 19, 20, 21, 255, 256])) [0, 1, 3, 4, 7, 19, 20, 21, 255, 256],
      searchAgree Int.lt (intsI is) is (intsI iq) iq,
      searchAgree floatBefore (floatsI fs) fs (floatsI fq) fq,
      searchAgree floatBefore (PrimitiveArray.withElementBits 32 (floatsI fs)) fs (floatsI fq) fq,
      searchAgree Nat.lt (natsI []) [] (natsI nq) nq,
      searchAgree Nat.lt ba big qa bq,
      -- between other operations: the queries computed, the places used
      ImmutableArray.toList (Loop.run (Loop.collectBoxed (Loop.map (p -> p Nat.* 2 Nat.+ 1) (Loop.searchSorted ba (Loop.map (x -> x Nat.+ 5) (Loop.fromArray qa 0 700)))))) Universal.== List.map (p -> p Nat.* 2 Nat.+ 1) (model (List.map (x -> x Nat.+ 5) bq)),
      -- with gaps, and reduced
      Loop.run (Loop.reduce 0 (Nat.+) (Loop.searchSorted ba (Loop.filter (x -> Nat.eq (Nat.mod x 3) 1) (Loop.fromArray qa 0 700)))) Universal.== List.foldLeft (Nat.+) 0 (model (keep (x -> Nat.eq (Nat.mod x 3) 1) bq)),
      -- a histogram over bin edges: one pass
      (Scope.run do
        h = MutablePrimitiveArray.Nats.Scope.new (n Nat.+ 1)
        Loop.Sink.run (Loop.Sink.scatterWith (Nat.+) h (Loop.searchSorted ba (Loop.fromArray qa 0 700)) (Loop.map (_ -> 1) (Loop.range 700)))
        MutablePrimitiveArray.toList h) Universal.== List.map (b -> List.size (keep (p -> Nat.eq p b) (model bq))) (List.range 0 (n Nat.+ 1)) ]

```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + floatBefore : Float -> Float -> Boolean
  + keep        : (a ->{g} Boolean) -> [a] ->{g} [a]
  + searchAgree : (a -> a -> Boolean)
                  -> PrimitiveArray a
                  -> [a]
                  -> PrimitiveArray a
                  -> [a]
                  ->{Exception} Boolean
  + searchModel : (a ->{g1} a ->{g} Boolean)
                  -> [a]
                  -> a
                  ->{g, g1} Nat

  Run `update` to apply these changes to your codebase.

    29 | > try do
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
             ]
```

## Reads of an array of any values

`Loop.readBoxed` reads an `ImmutableArray` at each index, as `Loop.read` reads a
`PrimitiveArray`. Elements made of numbers, tuples and constructors are laid out as
columns of words, which the loop reads: constructors with different fields, and fields
of different types at one position, Booleans and `Optional`s. Elements of another kind
(`Text`) and an empty array run on the generic path. Each is checked against the same
computation over a list.

``` unison
type Shape = Circle Float | Rect Float Float | Triangle Float Float

area : Shape -> Float
area = cases
  Circle r -> 3.0 Float.* r Float.* r
  Rect w h -> w Float.* h
  Triangle b h -> 0.5 Float.* b Float.* h

type Mixed = MixedNat Nat | MixedFloat Float

> try do
    sl = List.map (i -> match Nat.mod i 3 with
                          0 -> Circle (Nat.toFloat i)
                          1 -> Rect (Nat.toFloat i) 2.0
                          _ -> Triangle 1.0 (Nat.toFloat i)) (List.range 0 1000)
    sa = ImmutableArray.fromList sl
    all = Loop.readBoxed sa (Loop.range 1000)
    sumOf = List.foldLeft (Float.+) 0.0
    circles = List.foldLeft (acc x -> match x with
                                        Circle _ -> acc :+ x
                                        _ -> acc) []
    isCircle = cases
      Circle _ -> true
      _ -> false
    ix = List.map (i -> Nat.mod (i Nat.* 7919) 1000) (List.range 0 500)
    ps = [(1, true, Some 2.5), (2, false, None), (3, true, Some 1.0), (4, true, None)]
    pf = cases
      (n, true, Some x) -> x Float.* Nat.toFloat n
      (_, true, None) -> 100.0
      _ -> 0.0
    ms = [MixedNat 3, MixedFloat 2.5, MixedNat 4]
    mf = cases
      MixedNat n -> Nat.toFloat n
      MixedFloat x -> x
    [ Loop.run (Loop.reduce 0.0 (Float.+) (Loop.map area all)) Universal.== sumOf (List.map area sl),
      Loop.run (Loop.reduce 0.0 (Float.+) (Loop.map area (Loop.filter isCircle all))) Universal.== sumOf (List.map area (circles sl)),
      -- a gather, out of order and repeating, collected
      ImmutableArray.toList (Loop.run (Loop.collectBoxed (Loop.map area (Loop.readBoxed sa (Loop.fromArray (natsI ix) 0 500))))) Universal.== List.map (i -> area (List.at! i sl)) ix,
      -- rows of 0 to 4 elements
      ImmutableArray.toList (Loop.run (Loop.collectBoxed (Loop.reduce 0.0 (Float.+) (Loop.map area (Loop.readBoxed sa (Loop.expand (Loop.map (i -> Nat.mod i 5) (Loop.range 100)))))))) Universal.== List.map (i -> sumOf (List.map area (List.take (Nat.mod i 5) sl))) (List.range 0 100),
      Loop.run (Loop.reduce 0.0 (Float.+) (Loop.map pf (Loop.readBoxed (ImmutableArray.fromList ps) (Loop.range 4)))) Universal.== sumOf (List.map pf ps),
      Loop.run (Loop.reduce 0.0 (Float.+) (Loop.map mf (Loop.readBoxed (ImmutableArray.fromList ms) (Loop.range 3)))) Universal.== sumOf (List.map mf ms),
      -- not numbers, and empty: the generic path
      Loop.run (Loop.reduce 0 (Nat.+) (Loop.map Text.size (Loop.readBoxed (ImmutableArray.fromList ["a", "bb", "ccc"]) (Loop.range 3)))) Universal.== 6,
      Loop.runOptional (Loop.reduce 0.0 (Float.+) (Loop.map area (Loop.readBoxed (ImmutableArray.fromList []) (Loop.range 0)))) Universal.== Some 0.0,
      -- an index out of bounds
      (match try do Loop.run (Loop.reduce 0.0 (Float.+) (Loop.map area (Loop.readBoxed sa (Loop.fromArray (natsI [5, 1000]) 0 2)))) with
        Left _ -> true
        Right _ -> false) ]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type Mixed
  + type Shape

  + area : Shape -> Float

  Run `update` to apply these changes to your codebase.

    11 | > try do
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
             ]
```

## Scatters by any function

A scatter combines by any function that plans to one word with no step that can fail, a
pair at a time in order: a minimum written with an `if`, a function that captured a
number, a destination whose elements are stored in 8 bits, a value that is a tuple, of two
words and of four and five. (The
builtins that have a kernel, `Nat.+` and the rest, keep it; a function with a step that
can fail, the division here, runs on the generic path.) Each is checked against a fold
over the pairs. An index out of bounds raises before anything is written.

``` unison
natMin : Nat -> Nat -> Nat
natMin a b = if Nat.lt b a then b else a

-- a scatter by f into a copy of the list, and the same by a fold over the pairs
scatterAgree : (a -> b -> a) -> [a] -> MutablePrimitiveArray g a -> [Nat] -> Loop () (Nest One) b -> [b] ->{g, Exception} Boolean
scatterAgree f init dst idx vals vs =
  Loop.Sink.run (Loop.Sink.scatterWith f dst (Loop.fromArray (natsI idx) 0 (List.size idx)) vals)
  model = List.foldLeft (acc p -> match p with (j, v) -> List.map (q -> match q with (k, old) -> if Nat.eq k j then (k, f old v) else (k, old)) acc) (List.map (k -> (k, List.at! k init)) (List.range 0 (List.size init))) (List.map (k -> (List.at! k idx, List.at! k vs)) (List.range 0 (List.size idx)))
  MutablePrimitiveArray.toList dst Universal.== List.map at2 model

> try do Scope.run do
    n = 200
    idx = List.map (i -> Nat.mod (i Nat.* 7919) 13) (List.range 0 n)
    vs = List.map (i -> Nat.mod (i Nat.* 104729) 1000) (List.range 0 n)
    vl = Loop.fromArray (natsI vs) 0 n
    k = 3
    init = List.map (i -> 500 Nat.+ i) (List.range 0 13)
    narrow xs =
      a = MutablePrimitiveArray.Nats.Scope.new8 (List.size xs)
      _ = Loop.Sink.run (Loop.Sink.into a 0 (Loop.fromArray (natsI xs) 0 (List.size xs)))
      a
    [ scatterAgree natMin init (nats init) idx vl vs,
      scatterAgree (a b -> a Nat.* k Nat.+ b) init (nats init) idx vl vs,
      scatterAgree (a b -> Nat.xor a (b Nat.* 3)) init (nats init) idx vl vs,
      scatterAgree (a b -> Nat.mod (a Nat.+ b) 256) (List.map (i -> Nat.mod i 256) init) (narrow (List.map (i -> Nat.mod i 256) init)) idx vl vs,
      scatterAgree (a p -> match p with (w, v) -> a Nat.+ w Nat.* v) init (nats init) idx (Loop.zipWith (a b -> (a, b)) vl (Loop.map (x -> x Nat.+ 1) vl)) (List.map (v -> (v, v Nat.+ 1)) vs),
      scatterAgree (a q -> match q with (w, x, y, z) -> Nat.mod (a Nat.* 3 Nat.+ w Nat.* x Nat.+ y Nat.* z) 100003) init (nats init) idx (Loop.map (v -> (v, v Nat.+ 1, v Nat.+ 2, v Nat.+ 3)) vl) (List.map (v -> (v, v Nat.+ 1, v Nat.+ 2, v Nat.+ 3)) vs),
      scatterAgree (a q -> match q with (w, x, y, z, u) -> Nat.mod (a Nat.* 3 Nat.+ w Nat.+ x Nat.* y Nat.+ z Nat.* u) 100003) init (nats init) idx (Loop.map (v -> (v, v Nat.+ 1, v Nat.+ 2, v Nat.+ 3, v Nat.+ 4)) vl) (List.map (v -> (v, v Nat.+ 1, v Nat.+ 2, v Nat.+ 3, v Nat.+ 4)) vs),
      scatterAgree (a b -> a Nat./ (b Nat.+ 1) Nat.+ b) init (nats init) idx vl vs,
      scatterAgree (a b -> a Nat.+ b) init (nats init) idx vl vs ]

> try do Scope.run do
    dst = nats [9, 9, 9]
    Loop.Sink.run (Loop.Sink.scatterWith natMin dst (Loop.fromArray (natsI [0, 2, 3, 1]) 0 4) (Loop.fromArray (natsI [1, 2, 3, 4]) 0 4))
    MutablePrimitiveArray.toList dst

```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + natMin       : Nat -> Nat -> Nat
  + scatterAgree : (a -> b -> a)
                   -> [a]
                   -> MutablePrimitiveArray g a
                   -> [Nat]
                   -> Loop () (Nest One) b
                   -> [b]
                   ->{g, Exception} Boolean

  Run `update` to apply these changes to your codebase.

    11 | > try do Scope.run do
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
             ]

    32 | > try do Scope.run do
           ⧩
           Left
             "Loop.Sink.scatterWith: array index out of bounds"
```

## Writes and collects from a child space

A result can take its values from the child space under a root: every child slot in path
order. `positions` (the indices of the elements that pass, each in a segment of one),
segments of several slots with some filtered out, written into an array (a slot that is a
gap keeps what the array had) and collected, and the elements that pass packed into an
array, against their models at lengths on both sides of the blocks. Then a write that runs past the end of its array, which writes what
fits and raises.

``` unison :hide
fromChild : Nat -> Boolean
fromChild n = Scope.run do
  use Nat + *
  xs = List.map (i -> Nat.mod (i * 7919 + n) 1000) (List.range 0 n)
  arr = natsI xs
  keep x = Nat.lt (Nat.mod x 7) 3
  src = Loop.fromArray arr 0 n
  -- positions
  ps = PrimitiveArray.toList (MutablePrimitiveArray.freeze (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Nats.Scope.new (Loop.positions keep src))))
  mp = List.foldLeft (acc i -> if keep (List.at! i xs) then acc :+ i else acc) [] (List.range 0 n)
  -- segments of x mod 4 slots, each x + its index in the segment, the odd ones left out
  j = Loop.expand (Loop.map (x -> Nat.mod x 4) src)
  vs = Loop.filter (v -> Nat.eq (Nat.mod v 2) 0) (Loop.zipWith (Nat.+) (Loop.broadcast src j) j)
  slots = List.foldLeft (acc x -> acc List.++ List.map (t -> x + t) (List.range 0 (Nat.mod x 4))) [] xs
  boxed = ImmutableArray.toList (Loop.run (Loop.collectBoxed vs))
  old = List.map (i -> i + 5000) (List.range 0 (List.size slots + 3))
  d = nats old
  c = Loop.Sink.run (Loop.Sink.into d 2 vs)
  md = List.take 2 old List.++ List.map (i -> if Nat.eq (Nat.mod (List.at! i slots) 2) 0 then List.at! i slots else List.at! (i + 2) old) (List.range 0 (List.size slots)) List.++ List.drop (List.size slots + 2) old
  -- the elements that pass, packed into an array from an offset
  old2 = List.map (i -> i + 7000) (List.range 0 (n + 3))
  d2 = nats old2
  c2 = Loop.Sink.run (Loop.Sink.into d2 1 (Loop.compact (Loop.filter keep (Loop.map (x -> x + 1) src))))
  passed = List.foldLeft (acc x -> if keep (x + 1) then acc :+ (x + 1) else acc) [] xs
  m2 = List.take 1 old2 List.++ passed List.++ List.drop (1 + List.size passed) old2
  (ps Universal.== mp)
    && (MutablePrimitiveArray.toList d2 Universal.== m2) && Nat.eq c2 (List.size passed)
    && (boxed Universal.== List.foldLeft (acc v -> if Nat.eq (Nat.mod v 2) 0 then acc :+ v else acc) [] slots)
    && (MutablePrimitiveArray.toList d Universal.== md)
    && Nat.eq c (List.size slots)
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad n -> if fromChild n then bad else bad :+ n) [] [0, 1, 7, 64, 1023, 1024, 1025, 3000, 9000]
> try do Scope.run do
    d = nats [0, 0, 0, 0, 0]
    r = try do Loop.Sink.run (Loop.Sink.into d 1 (Loop.replicate 2 (Loop.range 4)))
    (r, MutablePrimitiveArray.toList d)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad n -> if fromChild n then bad else bad :+ n) [] [0, 1, 7, 64, 1023, 1024, 1025, 3000, 9000]
          ⧩
          Right []

    2 | > try do Scope.run do
          ⧩
          Right
            ( Left "Loop.Sink.into: array index out of bounds"
            , [0, 0, 0, 1, 1]
            )
```

## Child slots stored by a compiled loop

Under the JIT a write or collect from a child space is the fused nested loop's: it stores
each call's child slots one after another, as many as it has room for. More slots than one
call holds (400 windows of 300), with running sums within each window (`scan` and
`scanLeft`), some slots filtered out, written and collected, against their models; and a
segment longer than a call has room for, which the generic path takes.

``` unison :hide
flattened : Nat -> Boolean
flattened seed = Scope.run do
  use Nat + *
  xs = List.map (i -> Nat.mod (i * 7919 + seed) 1000) (List.range 0 800)
  arr = natsI xs
  n = 400
  len i = Nat.mod (i * 37 + seed) 300
  keep x = Nat.neq (Nat.mod x 3) 0
  i = Loop.range n
  j = Loop.expand (Loop.map len i)
  vs = Loop.read arr (Loop.zipWith (s t -> s + t) (Loop.broadcast i j) j)
  window p = List.take (len p) (List.drop p xs)
  running z f ys = at2 (List.foldLeft (acc y -> match acc with (s, out) -> (f s y, out :+ f s y)) (z, []) ys)
  flat f = List.foldLeft (acc p -> acc List.++ f p) [] (List.range 0 n)
  total = List.size (flat window)
  -- the windows as they are, collected
  c1 = MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Nats.Scope.new vs))
  -- running sums within each window, written
  d2 = MutablePrimitiveArray.Nats.Scope.new (total + 2)
  n2 = Loop.Sink.run (Loop.Sink.into d2 1 (Loop.scan 0 (Nat.+) vs))
  m2 = [0] List.++ flat (p -> running 0 (Nat.+) (window p)) List.++ [0]
  -- scanLeft by mix of the slots that pass, collected
  c3 = MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Nats.Scope.new (Loop.scanLeft 5 mix (Loop.filter keep vs))))
  m3 = flat (p -> running 5 mix (List.foldLeft (acc x -> if keep x then acc :+ x else acc) [] (window p)))
  (c1 Universal.== flat window)
    && (MutablePrimitiveArray.toList d2 Universal.== m2)
    && Nat.eq n2 total
    && (c3 Universal.== m3)
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.foldLeft (bad s -> if flattened s then bad else bad :+ s) [] (List.range 0 2)
> try do Scope.run do
    -- one segment of 70,000 slots
    out = Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Nats.Scope.new (Loop.map (t -> t Nat.* 2) (Loop.expand (Loop.map (_ -> 70000) (Loop.range 1)))))
    (MutablePrimitiveArray.size out, MutablePrimitiveArray.read out 69999)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad s -> if flattened s then bad else bad :+ s) [] (List.range 0 2)
          ⧩
          Right []

    2 | > try do Scope.run do
          ⧩
          Right (70000, 139998)
```

## The short way

A run that is one write of maps and zipWiths over slices, a reduce or a scan of a slice by a
builtin, a filter of a slice (packed into an array, collected, or mapped and reduced), a
scatter of a slice at the indices in another, or the reference's `convolve` doesn't go
through the general path: its whole graph is one program of the loops' IR. Each
against its model, at every length to 70 with offsets into the arrays, and then what it
leaves to the general path: a slice or a destination out of bounds, and a destination the
run reads.

``` unison
short : Nat -> Boolean
short n = match try do Scope.run do
    use Nat + *
    xs = List.map (i -> mix i n) (List.range 0 (n + 5))
    ys = List.map (i -> mix n i) (List.range 0 (n + 5))
    a = nats xs
    b = natsI ys
    from k zs = List.take n (List.drop k zs)
    keep = List.foldLeft (acc x -> if p x then acc :+ x else acc) []
    f x = x * 3 + 1
    g x y = x * 7 + y
    p x = Nat.eq (Nat.mod x 3) 0
    d1 = Nats.Scope.new (n + 3)
    k1 = Loop.Sink.run (Loop.Sink.into d1 2 (Loop.map f (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 3 n)))
    d2 = Nats.Scope.new (n + 1)
    k2 = Loop.Sink.run (Loop.Sink.into d2 1 (Loop.zipWith g (Loop.map f (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 5 n)) (Loop.fromArray b 2 n)))
    sum = Loop.run (Loop.reduce 0 (Nat.+) (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 1 n))
    d3 = Nats.Scope.new n
    k3 = Loop.Sink.run (Loop.Sink.into d3 0 (Loop.scan 0 (Nat.+) (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 2 n)))
    d4 = Nats.Scope.new (n + 1)
    k4 = Loop.Sink.run (Loop.Sink.into d4 1 (Loop.compact (Loop.filter p (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 4 n))))
    c5 = Loop.Sink.run (Loop.Sink.collect Nats.Scope.new (Loop.filter p (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 0 n)))
    r6 = Loop.run (Loop.reduce 0 (Nat.+) (Loop.map f (Loop.filter p (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 2 n))))
    ixs = List.map (x -> Nat.mod x 7) xs
    ix = natsI ixs
    pairs = List.zipWith (i x -> (i, x)) (from 1 ixs) (from 2 xs)
    bins h z = List.map (b -> List.foldLeft (acc -> cases (i, x) -> if Nat.eq i b then h acc x else acc) z pairs) (List.range 0 7)
    d8 = Nats.Scope.new 7
    _ = Loop.Sink.run (Loop.Sink.scatterWith (Nat.+) d8 (Loop.fromArray ix 1 n) (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 2 n))
    d9 = nats [9, 9, 9, 9, 9, 9, 9]
    _ = Loop.Sink.run (Loop.Sink.scatter d9 (Loop.fromArray ix 1 n) (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 2 n))
    d10 = nats [1, 1, 1, 1, 1, 1, 1]
    _ = Loop.Sink.run (Loop.Sink.scatterWith (acc x -> acc * 3 + x) d10 (Loop.fromArray ix 1 n) (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 2 n))
    d11 = Nats.Scope.new n
    taps = natsI [5, 3, 1, 2]
    k11 = Loop.Sink.run (Loop.Sink.into d11 0 (Loop.convolve (acc k x -> acc + k * x) 0 taps 1 3 (MutablePrimitiveArray.unsafeFreeze a) 1 n))
    conv i = match (List.at (1 + i) xs, List.at (2 + i) xs, List.at (3 + i) xs) with
      (Some x0, Some x1, Some x2) -> 3 * x0 + x1 + 2 * x2
      _ -> 0
    -- the destination is an input: every read comes first
    k7 = Loop.Sink.run (Loop.Sink.into a 1 (Loop.map f (Loop.fromArray (MutablePrimitiveArray.unsafeFreeze a) 0 n)))
    Nat.eq k1 n
      && (from 2 (MutablePrimitiveArray.toList d1) Universal.== List.map f (from 3 xs))
      && Nat.eq k2 n
      && (from 1 (MutablePrimitiveArray.toList d2) Universal.== List.zipWith g (List.map f (from 5 xs)) (from 2 ys))
      && Nat.eq sum (List.foldLeft (Nat.+) 0 (from 1 xs))
      && Nat.eq k3 n
      && (MutablePrimitiveArray.toList d3 Universal.== scanModel 0 (Nat.+) (from 2 xs))
      && Nat.eq k4 (List.size (keep (from 4 xs)))
      && (List.take k4 (List.drop 1 (MutablePrimitiveArray.toList d4)) Universal.== keep (from 4 xs))
      && (MutablePrimitiveArray.toList c5 Universal.== keep (from 0 xs))
      && Nat.eq r6 (List.foldLeft (Nat.+) 0 (List.map f (keep (from 2 xs))))
      && (MutablePrimitiveArray.toList d8 Universal.== bins (Nat.+) 0)
      && (MutablePrimitiveArray.toList d9 Universal.== bins (_ x -> x) 9)
      && (MutablePrimitiveArray.toList d10 Universal.== bins (acc x -> acc * 3 + x) 1)
      && Nat.eq k11 n
      && (MutablePrimitiveArray.toList d11 Universal.== List.map conv (List.range 0 n))
      && Nat.eq k7 n
      && (from 1 (MutablePrimitiveArray.toList a) Universal.== List.map f (from 0 xs))
  with
    Right ok -> ok
    Left _ -> false

> try do List.foldLeft (bad n -> if short n then bad else bad :+ n) [] (List.range 0 71)
> try do Scope.run do
    a = natsI [1, 2, 3, 4]
    d = Nats.Scope.new 4
    [ try do Loop.Sink.run (Loop.Sink.into d 0 (Loop.map (x -> x Nat.+ 1) (Loop.fromArray a 2 3))),
      try do Loop.Sink.run (Loop.Sink.into d 2 (Loop.map (x -> x Nat.+ 1) (Loop.fromArray a 0 3))),
      try do Loop.run (Loop.reduce 0 (Nat.+) (Loop.fromArray a 3 2)),
      try do Loop.Sink.run (Loop.Sink.into d 0 (Loop.scan 0 (Nat.+) (Loop.fromArray a 1 4))),
      try do Loop.Sink.run (Loop.Sink.into d 0 (Loop.compact (Loop.filter (x -> Nat.gt x 1) (Loop.fromArray a 2 3)))),
      try do Loop.run (Loop.reduce 0 (Nat.+) (Loop.map (x -> x Nat.+ 1) (Loop.filter (x -> Nat.gt x 1) (Loop.fromArray a 4 1)))),
      try do Loop.Sink.run (Loop.Sink.into d 0 (Loop.convolve (acc k x -> acc Nat.+ k Nat.* x) 0 a 0 2 a 0 4)),
      Right (List.size (MutablePrimitiveArray.toList d)) ]
> try do Scope.run do
    -- an index past the destination: nothing is written
    d = nats [1, 1, 1]
    r = try do Loop.Sink.run (Loop.Sink.scatterWith (Nat.+) d (Loop.fromArray (natsI [0, 3, 1]) 0 3) (Loop.fromArray (natsI [5, 6, 7]) 0 3))
    (r, MutablePrimitiveArray.toList d)
> try do Scope.run do
    a = natsI [5, 1, 6, 2]
    d = Nats.Scope.new 2
    -- more slots than the destination holds, fewer that pass: the write fits
    k = Loop.Sink.run (Loop.Sink.into d 0 (Loop.compact (Loop.filter (x -> Nat.gt x 4) (Loop.fromArray a 0 4))))
    (k, MutablePrimitiveArray.toList d)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + short : Nat -> Boolean

  Run `update` to apply these changes to your codebase.

    64 | > try do List.foldLeft (bad n -> if short n then bad else bad :+ n) [] (List.range 0 71)
           ⧩
           Right []

    65 | > try do Scope.run do
           ⧩
           Right
             [ Left "Loop.read: array index out of bounds"
             , Left "Loop.Sink.into: array index out of bounds"
             , Left "Loop.read: array index out of bounds"
             , Left "Loop.read: array index out of bounds"
             , Left "Loop.read: array index out of bounds"
             , Left "Loop.read: array index out of bounds"
             , Left "Loop.read: array index out of bounds"
             , Right 4
             ]

    76 | > try do Scope.run do
           ⧩
           Right
             ( Left
                 "Loop.Sink.scatterWith: array index out of bounds"
             , [1, 1, 1]
             )

    81 | > try do Scope.run do
           ⧩
           Right (2, [5, 6])
```

## Loops that end early

`Loop.takeThrough p l` keeps each segment's slots up to the first that passes `p`, and that
one; the slots after it are gaps, and the runtime doesn't run them when nothing else in the
loop needs them. `takeWhile`, a search and a fold that ends are written with it. Against
models on lists, at lengths to 40, over a whole array and within rows of several widths,
with the end at the first slot, in the middle and never.

``` unison
Loop.takeWhile : (a -> Boolean) -> Loop p d a -> Loop p d a
Loop.takeWhile p l = Loop.filter p (Loop.takeThrough (x -> Boolean.not (p x)) l)

Loop.foldUntil : b -> (b -> Boolean) -> (b -> a -> b) -> Loop p (Nest d) a -> Loop p d b
Loop.foldUntil z done f l = Loop.foldLeft z (_ acc -> acc) (Loop.takeThrough done (Loop.scanLeft z f l))

throughModel : (a -> Boolean) -> [a] -> [a]
throughModel p = cases
  [] -> []
  x +: rest -> if p x then [x] else x +: throughModel p rest

whileModel : (a -> Boolean) -> [a] -> [a]
whileModel p = cases
  [] -> []
  x +: rest -> if p x then x +: whileModel p rest else []

cutsAgree : Nat -> Boolean
cutsAgree n =
  use Nat + * /
  xs = List.map (i -> Nat.mod (i * 7919 + n) 23) (List.range 0 n)
  collected l = MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect Nats.Scope.new l))
  sumOf = List.foldLeft (Nat.+) 0
  flat c = match try do Scope.run do
      above x = Nat.gt x c
      through = Universal.eq (collected (Loop.takeThrough above (fromNats xs))) (throughModel above xs)
      while = Universal.eq (collected (Loop.takeWhile (x -> Boolean.not (above x)) (fromNats xs))) (whileModel (x -> Boolean.not (above x)) xs)
      summed = Universal.eq (Loop.run (Loop.foldLeft 0 (Nat.+) (Loop.takeThrough above (fromNats xs)))) (sumOf (throughModel above xs))
      found = Universal.eq (Loop.run (Loop.foldLeft 0 (_ x -> x) (Loop.filter above (Loop.takeThrough above (fromNats xs))))) (List.foldLeft (acc x -> if Nat.eq acc 0 && above x then x else acc) 0 xs)
      ended = Universal.eq (Loop.run (Loop.foldUntil 0 (s -> Nat.gt s (c * 3)) (Nat.+) (fromNats xs))) (List.foldLeft (acc x -> if Nat.gt acc (c * 3) then acc else acc + x) 0 xs)
      through && while && summed && found && ended
    with
      Right same -> same
      Left _ -> false
  rows c w = match try do Scope.run do
      above x = Nat.gt x c
      i = Loop.range (n / w)
      j = Loop.expand (Loop.map (_ -> w) i)
      l = Loop.read (natsI xs) (Loop.zipWith (s t -> s * w + t) (Loop.broadcast i j) j)
      row q = List.take w (List.drop (q * w) xs)
      Universal.eq (toSlots (Loop.foldLeft 0 (Nat.+) (Loop.takeThrough above l))) (List.map (q -> Some (sumOf (throughModel above (row q)))) (List.range 0 (n / w)))
    with
      Right same -> same
      Left _ -> false
  flat 5 && flat 21 && flat 100 && rows 5 1 && rows 21 3 && rows 12 4 && rows 100 7

> List.all cutsAgree (List.range 0 41)
> try do Scope.run do MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect Nats.Scope.new (Loop.takeThrough (x -> Nat.gt x 4) (fromNats [3, 1, 4, 1, 5, 9, 2, 6]))))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + cutsAgree      : Nat -> Boolean
  + Loop.foldUntil : b
                     -> (b ->{g2} Boolean)
                     -> (b ->{g1} a ->{g} b)
                     -> Loop p (Nest d) a
                     -> Loop p d b
  + Loop.takeWhile : (a ->{g} Boolean)
                     -> Loop p d a
                     -> Loop p d a
  + throughModel   : (a ->{g} Boolean) -> [a] ->{g} [a]
  + whileModel     : (a ->{g} Boolean) -> [a] ->{g} [a]

  Run `update` to apply these changes to your codebase.

    46 | > List.all cutsAgree (List.range 0 41)
           ⧩
           true

    47 | > try do Scope.run do MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect Nats.Scope.new (Loop.takeThrough (x -> Nat.gt x 4) (fromNats [3, 1, 4, 1, 5, 9, 2, 6]))))
           ⧩
           Right [3, 1, 4, 1, 5]
```

## Loops with no length up front

`Loop.nats` is the loop of 0, 1, 2 and on: one segment that has no last slot. A loop over
it has *ended* by a slot when every slot from that one on is a gap: a `Loop.takeThrough` has
ended after the first slot that passes its test, a map, a filter or a scan of a loop where
that loop has, a `zipWith` where either of its loops has, an `orElse` where both have. A
fold, a reduce, a collect or a scatter reads the slots before the end, and the run works out
no slot after it. `Loop.unfold`, a loop of the values a step function gives from a state
until it gives `None`, is written with it: a `scanLeft` of the state over `Loop.nats`, cut
at the first `None`. Against a model on lists, at lengths on both sides of the batches the
runtime takes (128, 256 and on to 4,096 slots), with states that are numbers and pairs and
values that are numbers and text; then a search of an array from its start, which reads
nothing after what it finds; then two cuts in one loop.

``` unison
Loop.unfold : s -> (s -> Optional (a, s)) -> Loop p (Nest One) a
Loop.unfold s0 step =
  next = cases
    (_, Some s), _ -> match step s with
      Some (a, s') -> (Some a, Some s')
      None -> (None, None)
    (_, None), _ -> (None, None)
  ended = cases
    (_, None) -> true
    _ -> false
  Loop.somes (Loop.map at1 (Loop.takeThrough ended (Loop.scanLeft (None, Some s0) next Loop.nats)))

unfoldModel : s -> (s -> Optional (a, s)) -> [a]
unfoldModel s0 step =
  go acc s = match step s with
    Some (a, s') -> go (acc :+ a) s'
    None -> acc
  go [] s0

unfoldsAgree : Nat -> Boolean
unfoldsAgree k =
  use Nat + *
  collected l = MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect Nats.Scope.new l))
  squares s = if Nat.eq s k then None else Some (s * s, s + 1)
  pairs = cases (a, b) -> if Nat.gteq a k then None else Some (a + b, (b, a + b + 1))
  texts s = if Nat.eq s (Nat.mod k 300) then None else Some (Nat.toText s, s + 1)
  match try do Scope.run do
      numbers = Universal.eq (collected (Loop.unfold 0 squares)) (unfoldModel 0 squares)
      paired = Universal.eq (collected (Loop.unfold (0, 1) pairs)) (unfoldModel (0, 1) pairs)
      boxed = Universal.eq (ImmutableArray.toList (Loop.run (Loop.collectBoxed (Loop.unfold 0 texts)))) (unfoldModel 0 texts)
      summed = Universal.eq (Loop.run (Loop.foldLeft 0 (Nat.+) (Loop.unfold 0 squares))) (List.foldLeft (Nat.+) 0 (unfoldModel 0 squares))
      two = Universal.eq (Loop.run (Loop.zipWith Tuple.pair (Loop.reduce 0 (Nat.+) (Loop.unfold 0 squares)) (Loop.foldLeft 0 (n _ -> n + 1) (Loop.unfold (0, 1) pairs)))) (List.foldLeft (Nat.+) 0 (unfoldModel 0 squares), List.size (unfoldModel (0, 1) pairs))
      numbers && paired && boxed && summed && two
    with
      Right same -> same
      Left _ -> false

-- the place of the first element equal to v, by a read of the array at 0, 1, 2 and on
firstAt : PrimitiveArray Nat -> Nat ->{Exception} Nat
firstAt arr v = Loop.run (Loop.foldLeft 0 (_ i -> i) (Loop.somes (Loop.map (cases (i, x) -> if Nat.eq x v then Some i else None) (Loop.takeThrough (cases (_, x) -> Nat.eq x v) (Loop.zipWith Tuple.pair Loop.nats (Loop.read arr Loop.nats))))))

collatz : Nat -> Optional (Nat, Nat)
collatz s = if Nat.eq s 1 then None else Some (s, if Nat.eq (Nat.mod s 2) 0 then s Nat./ 2 else 3 Nat.* s Nat.+ 1)

> List.all unfoldsAgree [0, 1, 2, 3, 100, 127, 128, 129, 255, 256, 257, 511, 512, 513, 4095, 4096, 4097, 8191, 8192, 8193, 20000]
> try do Scope.run do MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect Nats.Scope.new (Loop.unfold 6 collatz)))
> try do List.map (firstAt (natsI [3, 1, 4, 1, 5, 9, 2, 6])) [3, 1, 9, 6]
> try do firstAt (natsI [3, 1, 4, 1, 5, 9, 2, 6]) 7
> try do Scope.run do
    use Nat + *
    upTo c = Loop.takeThrough (i -> Nat.gt i c) Loop.nats
    both = MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect Nats.Scope.new (Loop.zipWith (Nat.+) (upTo 700) (Loop.map (i -> i * 2) (upTo 5)))))
    either = Loop.run (Loop.foldLeft 0 (n _ -> n + 1) (Loop.orElse (upTo 700) (upTo 300)))
    total = Loop.run (Loop.foldLeft 0 (_ acc -> acc) (Loop.takeThrough (acc -> Nat.gt acc 100000) (Loop.scanLeft 0 (Nat.+) Loop.nats)))
    (both, either, total)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + collatz      : Nat -> Optional (Nat, Nat)
  + firstAt      : PrimitiveArray Nat -> Nat ->{Exception} Nat
  + Loop.unfold  : s
                   -> (s ->{g} Optional (a, s))
                   -> Loop p (Nest One) a
  + unfoldModel  : s -> (s ->{g} Optional (a, s)) ->{g} [a]
  + unfoldsAgree : Nat -> Boolean

  Run `update` to apply these changes to your codebase.

    45 | > List.all unfoldsAgree [0, 1, 2, 3, 100, 127, 128, 129, 255, 256, 257, 511, 512, 513, 4095, 4096, 4097, 8191, 8192, 8193, 20000]
           ⧩
           true

    46 | > try do Scope.run do MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect Nats.Scope.new (Loop.unfold 6 collatz)))
           ⧩
           Right [6, 3, 10, 5, 16, 8, 4, 2]

    47 | > try do List.map (firstAt (natsI [3, 1, 4, 1, 5, 9, 2, 6])) [3, 1, 9, 6]
           ⧩
           Right [0, 1, 5, 7]

    48 | > try do firstAt (natsI [3, 1, 4, 1, 5, 9, 2, 6]) 7
           ⧩
           Left "Loop.read: array index out of bounds"

    49 | > try do Scope.run do
           ⧩
           Right ([0, 3, 6, 9, 12, 15, 18], 702, 100128)
```

A loop that never ends is not stopped: its test may pass at a slot no one can know of.
Where nothing could end the loop a result reads, the run fails instead of going on for ever:
`Loop.nats` with no cut, an `orElse` with a loop that isn't cut. A loop that is cut is a
segment of the slots before its end: its slots' numbers (`Loop.index`) end where it does, a
space can be expanded from its slots, and a write by slot number gives the number of slots.
A loop of `Loop.nats` zipped with a loop of a length is as long as the shorter.

``` unison
> try do Loop.run (Loop.foldLeft 0 (Nat.+) Loop.nats)
> try do Loop.run (Loop.foldLeft 0 (Nat.+) (Loop.orElse (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats) Loop.nats))
> try do Loop.run (Loop.foldLeft 0 (Nat.+) (Loop.index (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats)))
> try do Loop.run (Loop.foldLeft 0 (Nat.+) (Loop.zipWith (Nat.+) (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats) (Loop.range 256)))
> try do Loop.run (Loop.reduce 0 (Nat.+) (Loop.foldLeft 0 (Nat.+) (Loop.expand (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats))))
> try do Scope.run do Loop.Sink.run (Loop.Sink.into (nats [0, 0, 0, 0, 0, 0, 0, 0, 0, 0]) 0 (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Loop.run (Loop.foldLeft 0 (Nat.+) Loop.nats)
          ⧩
          Left
            "Loop.foldLeft: of a loop with no last slot that no Loop.takeThrough ends"

    2 | > try do Loop.run (Loop.foldLeft 0 (Nat.+) (Loop.orElse (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats) Loop.nats))
          ⧩
          Left
            "Loop.foldLeft: of a loop with no last slot that no Loop.takeThrough ends"

    3 | > try do Loop.run (Loop.foldLeft 0 (Nat.+) (Loop.index (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats)))
          ⧩
          Right 10

    4 | > try do Loop.run (Loop.foldLeft 0 (Nat.+) (Loop.zipWith (Nat.+) (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats) (Loop.range 256)))
          ⧩
          Right 20

    5 | > try do Loop.run (Loop.reduce 0 (Nat.+) (Loop.foldLeft 0 (Nat.+) (Loop.expand (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats))))
          ⧩
          Right 10

    6 | > try do Scope.run do Loop.Sink.run (Loop.Sink.into (nats [0, 0, 0, 0, 0, 0, 0, 0, 0, 0]) 0 (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats))
          ⧩
          Right 5
```

## Several results in one run

The results of a run that read a loop in common are worked out in one pass: two totals of
one loop, two writes of one loop, a write and a total.

``` unison
> try do Scope.run do
    use Nat + *
    l = Loop.map (x -> x * 2) (fromNats [3, 1, 4, 1, 5, 9, 2, 6])
    d1 = nats [0, 0, 0, 0, 0, 0, 0, 0]
    d2 = nats [0, 0, 0, 0, 0, 0, 0, 0, 0]
    d3 = nats [0, 0, 0, 0, 0, 0, 0, 0]
    sums = Loop.run (Loop.zipWith Tuple.pair (Loop.reduce 0 (Nat.+) l) (Loop.foldLeft 0 (k _ -> k + 1) l))
    ends = Loop.Sink.run (Loop.Sink.map2 Tuple.pair (Loop.Sink.value (Loop.reduce 1000 (x y -> if Nat.lt x y then x else y) l)) (Loop.Sink.value (Loop.reduce 0 (x y -> if Nat.gt x y then x else y) l)))
    wrote = Loop.Sink.run (Loop.Sink.map2 Tuple.pair (Loop.Sink.into d1 0 l) (Loop.Sink.into d2 1 (Loop.map (x -> x + 1) l)))
    both = Loop.Sink.run (Loop.Sink.map2 Tuple.pair (Loop.Sink.into d3 0 (Loop.map (x -> x * x) l)) (Loop.Sink.value (Loop.reduce 0 (Nat.+) l)))
    (sums, ends, wrote, MutablePrimitiveArray.toList d1, MutablePrimitiveArray.toList d2, both, MutablePrimitiveArray.toList d3)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Scope.run do
          ⧩
          Right
            ( (62, 8)
            , (2, 18)
            , (8, 8)
            , [6, 2, 8, 2, 10, 18, 4, 12]
            , [0, 7, 3, 9, 3, 11, 19, 5, 13]
            , (8, 62)
            , [36, 4, 64, 4, 100, 324, 16, 144]
            )
```

## Against the reference implementation

The reference implementation itself, `unison-runtime/src/Unison/Runtime/Loop/reference.u`, loaded as it is. It is
written against base, so it gets a branch of its own, with base's few names it uses defined
there, and comes into this one as `lib.ref`. A loop there is its slots, each segment a
function from an index to a value or a gap, so it is as plain as a definition can be and
nothing like the runtime. Nothing in it raises: what the runtime raises is a bug there. (Loading
it also runs its examples.)

``` ucm :hide
scratch/ref> builtins.mergeio lib.builtins

scratch/ref> move lib.builtins.Nat.drop lib.builtins.Nat.-

scratch/ref> alias.type lib.builtins.MutableArray mutable.Array

scratch/ref> alias.type lib.builtins.ImmutableArray data.Array

scratch/ref> alias.term lib.builtins.MutableArray.read mutable.Array.read

scratch/ref> alias.term lib.builtins.MutableArray.write mutable.Array.write

scratch/ref> alias.term lib.builtins.MutableArray.size mutable.Array.size

scratch/ref> alias.term lib.builtins.ImmutableArray.read data.Array.read

scratch/ref> alias.term lib.builtins.ImmutableArray.size data.Array.size

scratch/ref> alias.term lib.builtins.ImmutableArray.fromList data.Array.fromList

scratch/ref> load unison-runtime/src/Unison/Runtime/Loop/reference-base.u

scratch/ref> update

scratch/ref> load unison-runtime/src/Unison/Runtime/Loop/reference.u

scratch/ref> update

scratch/main> fork /ref: lib.ref
```

Random pipelines, each node built twice, by the runtime and by the reference, from the same
seed: a root space (a range, at small lengths and on both sides of the runner's blocks), nodes
of it, child spaces under it (expands of a root node's values, a broadcast of a root node),
nodes of those, reductions and folds back up to the root and to the scalar, a scalar spread
back down over either. Some lambdas call a function (the generic path), some capture values.
Every node's slots, gaps included, are compared, and the last root and child nodes' results:
a write, a scatter, a collect, and a run of several results together. Zips, merges and
broadcasts combine any two nodes of a depth, so their spaces often differ, and each of
`zipWith`, `alignWith` and `zipExactWith` is built, and `append` of any two.

``` unison :hide
-- a node, both ways
-- (the reference's loops are pure, and have depth types of their own)
type Both d e = Both (builtin.Loop () d Nat) (ref.Loop () e Nat)

bMap : (Nat -> Nat) -> Both d e -> Both d e
bMap f = cases Both l r -> Both (builtin.Loop.map f l) (ref.Loop.map f r)

bFilter : (Nat -> Boolean) -> Both d e -> Both d e
bFilter p = cases Both l r -> Both (builtin.Loop.filter p l) (ref.Loop.filter p r)

bThrough : (Nat -> Boolean) -> Both d e -> Both d e
bThrough p = cases Both l r -> Both (builtin.Loop.takeThrough p l) (ref.Loop.takeThrough p r)

bZip : (Nat -> Nat -> Nat) -> Both d e -> Both d e -> Both d e
bZip f a b = match (a, b) with
  (Both l r, Both m s) -> Both (builtin.Loop.zipWith f l m) (ref.Loop.zipWith f r s)

bOrElse : Both d e -> Both d e -> Both d e
bOrElse a b = match (a, b) with
  (Both l r, Both m s) -> Both (Loop.orElse l m) (ref.Loop.orElse r s)

bAlign : (Nat -> Nat) -> (Nat -> Nat) -> (Nat -> Nat -> Nat) -> Both d e -> Both d e -> Both d e
bAlign f g h a b = match (a, b) with
  (Both l r, Both m s) -> Both (builtin.Loop.alignWith f g h l m) (ref.Loop.alignWith f g h r s)

bExact : (Nat -> Nat -> Nat) -> Both d e -> Both d e -> Both d e
bExact f a b = match (a, b) with
  (Both l r, Both m s) -> Both (builtin.Loop.zipExactWith f l m) (ref.Loop.zipExactWith f r s)

bAppend : Both (builtin.Loop.Nest d) (ref.Nest e) -> Both (builtin.Loop.Nest d) (ref.Nest e) -> Both (builtin.Loop.Nest d) (ref.Nest e)
bAppend a b = match (a, b) with
  (Both l r, Both m s) -> Both (builtin.Loop.append l m) (ref.Loop.append r s)

-- the branches of a filter, each mapped on its own, merged back
bBranches : (Nat -> Boolean) -> (Nat -> Nat) -> Both d e -> Both d e
bBranches p f x = bOrElse (bFilter p x) (bMap f (bFilter (y -> Boolean.not (p y)) x))

-- Somes of the mapped values the filter keeps, Nones of the rest
bSomes : (Nat -> Boolean) -> (Nat -> Nat) -> Both d e -> Both d e
bSomes p f =
  opt y = if p y then Some (f y) else None
  cases Both l r -> Both (builtin.Loop.somes (builtin.Loop.map opt l)) (ref.Loop.somes (ref.Loop.map opt r))

bIndex : Both d e -> Both d e
bIndex = cases Both l r -> Both (builtin.Loop.index l) (ref.Loop.index r)

bScan : Both d e -> Both d e
bScan = cases Both l r -> Both (builtin.Loop.scan 0 (Nat.+) l) (ref.Loop.scan 0 (Nat.+) r)

bScanMix : Both d e -> Both d e
bScanMix = cases Both l r -> Both (builtin.Loop.scan mixZ mixA l) (ref.Loop.scan mixZ mixA r)

bScanLeft : (Nat -> Nat -> Nat) -> Both d e -> Both d e
bScanLeft f = cases Both l r -> Both (builtin.Loop.scanLeft 1 f l) (ref.Loop.scanLeft 1 f r)

bGather : Nat -> PrimitiveArray Nat -> ImmutableArray Nat -> Both d e -> Both d e
bGather k arr rarr b = match bMap (i -> Nat.mod i k) b with
  Both l r -> Both (builtin.Loop.read arr l) (ref.Loop.read rarr r)

bSpread : Both builtin.Loop.One ref.One -> Both d e -> Both d e
bSpread v t = match (v, t) with
  (Both a r, Both b s) -> Both (builtin.Loop.spread a b) (ref.Loop.spread r s)

bExpand : Both d e -> Both (builtin.Loop.Nest d) (ref.Nest e)
bExpand b = match bMap (x -> Nat.mod x 9) b with
  Both l r -> Both (builtin.Loop.expand l) (ref.Loop.expand r)

bBroadcast : Both d e -> Both (builtin.Loop.Nest d) (ref.Nest e) -> Both (builtin.Loop.Nest d) (ref.Nest e)
bBroadcast p c = match (p, c) with
  (Both l r, Both m s) -> Both (builtin.Loop.broadcast l m) (ref.Loop.broadcast r s)

bReduce : Both (builtin.Loop.Nest d) (ref.Nest e) -> Both d e
bReduce = cases Both l r -> Both (builtin.Loop.reduce 0 mixC l) (ref.Loop.reduce 0 mixC r)

bSum : Both (builtin.Loop.Nest d) (ref.Nest e) -> Both d e
bSum = cases Both l r -> Both (builtin.Loop.reduce 0 (Nat.+) l) (ref.Loop.reduce 0 (Nat.+) r)

bFold : (Nat -> Nat -> Nat) -> Both (builtin.Loop.Nest d) (ref.Nest e) -> Both d e
bFold f = cases Both l r -> Both (builtin.Loop.foldLeft 1 f l) (ref.Loop.foldLeft 1 f r)

-- a fold in scan's order, by a function with no laws, so the order is all there is to agree on
bFoldScan : Both (builtin.Loop.Nest d) (ref.Nest e) -> Both d e
bFoldScan = cases Both l r -> Both (builtin.Loop.fold mixZ mixA l) (ref.Loop.fold mixZ mixA r)

-- whether the runtime gives the reference's value
agree : Either Text a -> a -> Boolean
agree a b = a Universal.== Right b

-- a node's slots both ways
sameSlots : Both d e ->{g} Boolean
sameSlots = cases Both l r -> agree (try do toSlots l) (ref.toSlots r)

-- the shape of a node's space, from the reference
shape : Both d e -> [[Optional Nat]]
shape = cases Both _ r -> ref.Loop.shape r


-- the last root node's and child node's results both ways, each into arrays of its own
sameResults : Nat -> Both (builtin.Loop.Nest builtin.Loop.One) (ref.Nest ref.One) -> Both (builtin.Loop.Nest (builtin.Loop.Nest builtin.Loop.One)) (ref.Nest (ref.Nest ref.One)) ->{Scope s, Exception} Boolean
sameResults k root child = match (root, child) with
  (Both l r, Both m s) ->
    size x = List.size (ref.toSlots x)
    fives c = List.map (_ -> 5) (List.range 0 c)
    zeros = List.map (_ -> 0) (List.range 0 k)
    -- several results of one run: writes of both levels, a scatter, reductions
    d1 = nats (fives (size r))
    e1 = nats (fives (size s))
    h1 = nats zeros
    together = try do
      builtin.Loop.Sink.run (builtin.Loop.Sink.map2 Tuple.pair
        (builtin.Loop.Sink.map2 Tuple.pair (builtin.Loop.Sink.into d1 0 l) (builtin.Loop.Sink.into e1 0 m))
        (builtin.Loop.Sink.map2 Tuple.pair
          (builtin.Loop.Sink.map2 Tuple.pair (Loop.Sink.value (builtin.Loop.reduce 0 mixC l)) (Loop.Sink.value (builtin.Loop.reduce 0 (Nat.+) (builtin.Loop.foldLeft 1 mix m))))
          (builtin.Loop.Sink.scatterWith (Nat.+) h1 (builtin.Loop.map (i -> Nat.mod i k) m) m)))
    d2 = ref.arrayOf 5 (fives (size r))
    e2 = ref.arrayOf 5 (fives (size s))
    h2 = ref.arrayOf 0 zeros
    refTogether =
      use ref.Loop.Sink map2 value
      ref.Loop.Sink.run (map2 Tuple.pair
        (map2 Tuple.pair (ref.Loop.Sink.into d2 0 r) (ref.Loop.Sink.into e2 0 s))
        (map2 Tuple.pair
          (map2 Tuple.pair (value (ref.Loop.reduce 0 mixC r)) (value (ref.Loop.reduce 0 (Nat.+) (ref.Loop.foldLeft 1 mix s))))
          (ref.Loop.Sink.scatterWith (Nat.+) h2 (ref.Loop.map (i -> Nat.mod i k) s) s)))
    lists d e h = (MutablePrimitiveArray.toList d, MutablePrimitiveArray.toList e, MutablePrimitiveArray.toList h)
    boxed a = ImmutableArray.toList (MutableArray.freeze a 0 (MutableArray.size a))
    agree together refTogether
      && (lists d1 e1 h1 Universal.== (boxed d2, boxed e2, boxed h2))
      && agree (try do ImmutableArray.toList (Loop.run (builtin.Loop.collectBoxed m))) (ref.data.Array.toList (ref.Loop.run (ref.Loop.collectBoxed s)))
      && agree (try do MutablePrimitiveArray.toList (builtin.Loop.Sink.run (builtin.Loop.Sink.collect Nats.Scope.new l))) (ref.data.Array.toList (ref.Loop.run (ref.Loop.collectBoxed r)))

-- filters that leave gaps at any length (and those of the pipelines above, which call a
-- function or keep everything below a bound)
refFilters : [Nat -> Boolean]
refFilters = filters List.++ [x -> Nat.neq (Nat.mod x 3) 1, x -> Nat.lt (Nat.mod (x Nat.* 7) 4) 2, x -> Nat.neq (Nat.mod x 2) 0]

refLengths : [Nat]
refLengths = [127, 128, 129, 1023, 1024, 1025]

-- A random pipeline of the three depths from the seed, both ways: whether every node's
-- slots and the last nodes' results agree.
againstRef : Nat -> Boolean
againstRef seed = (try do Scope.run do
  s0 = rnd (rnd (rnd (seed Nat.* 2654435761 Nat.+ 5000)))
  n = match below s0 3 with
    0 -> below (rnd s0) 20
    1 -> below (rnd s0) 300
    _ -> List.at! (below (rnd s0) (List.size refLengths)) refLengths
  k = Nat.increment (below (rnd (rnd s0)) 500)
  arr = natsI (List.map (i -> i Nat.* 7 Nat.+ 3) (List.range 0 k))
  rarr = ImmutableArray.fromList (List.map (i -> i Nat.* 7 Nat.+ 3) (List.range 0 k))
  -- the nodes so far: scalars, roots, children
  grow s steps ss rs cs =
    if steps Nat.== 0 then (ss, rs, cs)
    else
      s1 = rnd s
      s2 = rnd s1
      s3 = rnd s2
      c1 = below s2 1000
      c2 = below s3 7
      pick xs s = List.at! (below s (List.size xs)) xs
      root s = pick rs s
      kid s = pick cs s
      next = match below s1 39 with
        0 -> (ss, rs :+ bMap (pick maps s2) (root s3), cs)
        1 -> (ss, rs :+ bFilter (pick refFilters s2) (root s3), cs)
        2 -> (ss, rs :+ bZip (pick zips s2) (root s3) (root (rnd s3)), cs)
        3 -> (ss, rs :+ bScan (root s3), cs)
        4 -> (ss, rs :+ bScanLeft (pick zips s2) (root s3), cs)
        5 -> (ss, rs :+ bGather k arr rarr (root s3), cs)
        6 -> (ss, rs :+ bMap (x -> x Nat.* c2 Nat.+ c1) (bIndex (root s3)), cs)
        7 -> (ss :+ bReduce (root s3), rs, cs)
        8 -> (ss :+ bSum (root s3), rs, cs)
        9 | Nat.gt (List.size ss) 0 -> (ss, rs :+ bZip (pick zips s2) (root s3) (bSpread (pick ss s2) (root s3)), cs)
        10 | List.size cs Nat.< 3 -> (ss, rs, cs :+ bExpand (root s3))
        _ | List.size cs Nat.== 0 -> (ss, rs, cs :+ bExpand (root s3))
        11 -> (ss, rs, cs :+ bMap (pick maps s2) (kid s3))
        12 -> (ss, rs, cs :+ bFilter (pick refFilters s2) (kid s3))
        13 -> (ss, rs, cs :+ bZip (pick zips s2) (kid s3) (kid (rnd s3)))
        14 -> (ss, rs, cs :+ bScanMix (kid s3))
        15 -> (ss, rs, cs :+ bScanLeft (pick zips s2) (kid s3))
        16 -> (ss, rs, cs :+ bGather k arr rarr (kid s3))
        17 -> (ss, rs, cs :+ bBroadcast (root s2) (kid s3))
        18 -> (ss, rs, cs :+ bZip (x y -> x Nat.* c2 Nat.+ y Nat.+ c1) (kid s3) (bIndex (kid (rnd s3))))
        19 -> (ss, rs :+ bReduce (kid s3), cs)
        20 -> (ss, rs :+ bFold (pick zips s2) (kid s3), cs)
        -- a child and a child space of its own
        21 -> (ss, rs, cs :+ bZip (pick zips s2) (kid s3) (bExpand (root s2)))
        22 -> (ss, rs :+ bOrElse (root s3) (root (rnd s3)), cs)
        23 -> (ss, rs :+ bBranches (pick refFilters s2) (pick maps s3) (root s3), cs)
        24 -> (ss, rs, cs :+ bOrElse (kid s3) (kid (rnd s3)))
        25 -> (ss, rs, cs :+ bBranches (pick refFilters s2) (pick maps s3) (kid s3))
        29 -> (ss, rs :+ bThrough (x -> Boolean.not (pick refFilters s2 x)) (root s3), cs)
        30 -> (ss, rs, cs :+ bThrough (x -> Boolean.not (pick refFilters s2 x)) (kid s3))
        26 -> (ss, rs :+ bSomes (pick refFilters s2) (pick maps s3) (root s3), cs)
        27 -> (ss, rs, cs :+ bSomes (pick refFilters s2) (pick maps s3) (kid s3))
        31 -> (ss, rs :+ bAlign (pick maps s2) (x -> x Nat.+ c1) (pick zips s3) (root s3) (root (rnd s3)), cs)
        32 -> (ss, rs, cs :+ bAlign (pick maps s2) (x -> x Nat.+ c1) (pick zips s3) (kid s3) (kid (rnd s3)))
        33 -> (ss, rs :+ bExact (pick zips s2) (root s3) (root (rnd s3)), cs)
        34 -> (ss, rs, cs :+ bExact (pick zips s2) (kid s3) (kid (rnd s3)))
        35 -> (ss :+ bFoldScan (root s3), rs, cs)
        36 -> (ss, rs :+ bFoldScan (kid s3), cs)
        37 -> (ss, rs :+ bAppend (root s3) (root (rnd s3)), cs)
        38 -> (ss, rs, cs :+ bAppend (kid s3) (kid (rnd s3)))
        _ | Nat.gt (List.size ss) 0 -> (ss, rs, cs :+ bSpread (pick ss s2) (kid s3))
        _ -> (ss, rs :+ bSum (kid s3), cs)
      match next with (ss', rs', cs') -> grow s3 (steps Nat.- 1) ss' rs' cs'
  start = Both (builtin.Loop.expand (builtin.Loop.scalar n)) (ref.Loop.range n)
  roots = [start, bFilter (List.at! (below (rnd (rnd s0)) (List.size refFilters)) refFilters) start]
  (ss, rs, cs) = grow (rnd (rnd (rnd s0))) (Nat.increment (below (rnd seed) 14)) [] roots []
  child = match List.at (List.size cs Nat.- 1) cs with
    Some c -> c
    None -> bExpand (List.at! (List.size rs Nat.- 1) rs)
  List.all sameSlots ss
    && List.all sameSlots rs
    && List.all sameSlots cs
    && (match try do sameResults k (List.at! (List.size rs Nat.- 1) rs) child with
          Right b -> b
          Left _ -> false)) Universal.== Right true
```

``` ucm :hide
scratch/main> update
```

The seeds whose pipelines the runtime and the reference disagree on: none.

``` unison
> try do List.foldLeft (bad s -> if againstRef s then bad else bad :+ s) [] (List.range 0 10)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do List.foldLeft (bad s -> if againstRef s then bad else bad :+ s) [] (List.range 0 10)
          ⧩
          Right []
```

Loops over `Loop.nats`, in the runtime and in the reference: an unfold, a cut of a scan, a
scan of a cut, two cuts zipped and merged, and a reduce, cut at each of several slots.

``` unison
-- (Loop.unfold of the section above, of the runtime's operations by name)
unfoldOf s0 step =
  next = cases
    (_, Some s), _ -> match step s with
      Some (a, s') -> (Some a, Some s')
      None -> (None, None)
    (_, None), _ -> (None, None)
  ended = cases
    (_, None) -> true
    _ -> false
  builtin.Loop.somes (builtin.Loop.map at1 (builtin.Loop.takeThrough ended (builtin.Loop.scanLeft (None, Some s0) next builtin.Loop.nats)))

endlessAgree : Nat -> Boolean
endlessAgree k = (try do
  use Nat + *
  squares s = if Nat.eq s k then None else Some (s * s, s + 1)
  after c i = Nat.gteq i c
  mine l = ImmutableArray.toList (Loop.run (builtin.Loop.collectBoxed l))
  refs l = ImmutableArray.toList (ref.Loop.run (ref.Loop.collectBoxed l))
  unfolded = Universal.eq (mine (unfoldOf 0 squares)) (refs (ref.Loop.unfold 0 squares))
  sums =
    Universal.eq
      (mine (builtin.Loop.takeThrough (after (k * 3)) (builtin.Loop.scanLeft 0 (Nat.+) builtin.Loop.nats)))
      (refs (ref.Loop.takeThrough (after (k * 3)) (ref.Loop.scanLeft 0 (Nat.+) ref.Loop.nats)))
  scanned =
    Universal.eq
      (mine (builtin.Loop.scan 0 (Nat.+) (builtin.Loop.filter (i -> Nat.neq (Nat.mod i 3) 1) (builtin.Loop.takeThrough (after k) builtin.Loop.nats))))
      (refs (ref.Loop.scan 0 (Nat.+) (ref.Loop.filter (i -> Nat.neq (Nat.mod i 3) 1) (ref.Loop.takeThrough (after k) ref.Loop.nats))))
  zipped =
    Universal.eq
      (mine (builtin.Loop.zipWith (Nat.+) (builtin.Loop.takeThrough (after k) builtin.Loop.nats) (builtin.Loop.takeThrough (after 9) (builtin.Loop.map (i -> i * 2) builtin.Loop.nats))))
      (refs (ref.Loop.zipWith (Nat.+) (ref.Loop.takeThrough (after k) ref.Loop.nats) (ref.Loop.takeThrough (after 9) (ref.Loop.map (i -> i * 2) ref.Loop.nats))))
  merged =
    Universal.eq
      (mine (Loop.orElse (builtin.Loop.filter (i -> Nat.eq (Nat.mod i 2) 0) (builtin.Loop.takeThrough (after k) builtin.Loop.nats)) (builtin.Loop.takeThrough (after 5) (builtin.Loop.map (i -> i + 100) builtin.Loop.nats))))
      (refs (ref.Loop.orElse (ref.Loop.filter (i -> Nat.eq (Nat.mod i 2) 0) (ref.Loop.takeThrough (after k) ref.Loop.nats)) (ref.Loop.takeThrough (after 5) (ref.Loop.map (i -> i + 100) ref.Loop.nats))))
  reduced =
    Universal.eq
      (Loop.run (builtin.Loop.reduce 0 (Nat.+) (builtin.Loop.takeThrough (after k) builtin.Loop.nats)))
      (ref.Loop.run (ref.Loop.reduce 0 (Nat.+) (ref.Loop.takeThrough (after k) ref.Loop.nats)))
  unfolded && sums && scanned && zipped && merged && reduced) Universal.== Right true

> List.foldLeft (bad k -> if endlessAgree k then bad else bad :+ k) [] [0, 1, 2, 7, 8, 9, 15, 16, 17, 33]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + endlessAgree : Nat -> Boolean
  + unfoldOf     : s0
                   -> (s0 ->{g} Optional (a, s0))
                   -> builtin.Loop p (Loop.Nest Loop.One) a

  Run `update` to apply these changes to your codebase.

    43 | > List.foldLeft (bad k -> if endlessAgree k then bad else bad :+ k) [] [0, 1, 2, 7, 8, 9, 15, 16, 17, 33]
           ⧩
           []
```

## Levels made and joined

`Loop.flatMap`, `Loop.flatten` and `Loop.parents`, each built by the runtime and by the
reference, over roots of several lengths with gaps in different places. With them, rows
with no last slot (a `takeThrough` of `Loop.nats` under each slot), joined: they have no
last slot either, so a loop they are combined with as far as the shorter decides their
length, and a `takeThrough` ends the rows of `Loop.nats` under every slot. The function given
to `flatMap` is written twice, once for each: the runtime applies it once, to a loop that
stands for every slot's value, and the reference applies it to each slot's value.

``` unison
use Nat + *

-- a root of n slots, with gaps where k says
bGappy : Nat -> Nat -> Both (builtin.Loop.Nest builtin.Loop.One) (ref.Nest ref.One)
bGappy n k =
  bFilter (x -> Nat.neq (Nat.mod (x * 7 + k) 3) 0)
    (Both (builtin.Loop.expand (builtin.Loop.scalar n)) (ref.Loop.expand (ref.Loop.scalar n)))

-- under each slot, a range as long as its value (at most 4)
bRanges : Both d e -> Both (builtin.Loop.Nest d) (ref.Nest e)
bRanges = cases
  Both l r ->
    Both
      (builtin.Loop.flatMap (x -> builtin.Loop.expand (builtin.Loop.map (v -> Nat.mod v 5) x)) l)
      (ref.Loop.flatMap (x -> ref.Loop.expand (ref.Loop.map (v -> Nat.mod v 5) x)) r)

-- under each slot, a root from outside (with a gap of its own)
bUnder : Both d e -> Both (builtin.Loop.Nest d) (ref.Nest e)
bUnder = cases
  Both l r ->
    v = builtin.Loop.filter (x -> Nat.neq x 10) (builtin.Loop.map (x -> x * 10) (builtin.Loop.expand (builtin.Loop.scalar 3)))
    w = ref.Loop.filter (x -> Nat.neq x 10) (ref.Loop.map (x -> x * 10) (ref.Loop.expand (ref.Loop.scalar 3)))
    Both (builtin.Loop.flatMap (_ -> builtin.Loop.capture v) l) (ref.Loop.flatMap (_ -> ref.Loop.capture w) r)

-- that root along every segment there is
bAcross : Both (builtin.Loop.Nest d) (ref.Nest e) -> Both (builtin.Loop.Nest d) (ref.Nest e)
bAcross c = match (bUnder (bParents c), c) with
  (Both l r, Both m s) -> Both (builtin.Loop.zipWith (x _ -> x) l m) (ref.Loop.zipWith (x _ -> x) r s)

-- two levels from one function, the inner one reading the outer slot's value
bPairs : Both d e -> Both (builtin.Loop.Nest d) (ref.Nest e)
bPairs = cases
  Both l r ->
    one = builtin.Loop.expand (builtin.Loop.scalar 1)
    uno = ref.Loop.expand (ref.Loop.scalar 1)
    Both
      (builtin.Loop.flatMap (x -> builtin.Loop.flatten (builtin.Loop.flatMap (y -> builtin.Loop.spread (builtin.Loop.zipWith (a b -> a * 10 + b) x y) one) (builtin.Loop.expand (builtin.Loop.map (v -> Nat.mod v 4) x)))) l)
      (ref.Loop.flatMap (x -> ref.Loop.flatten (ref.Loop.flatMap (y -> ref.Loop.spread (ref.Loop.zipWith (a b -> a * 10 + b) x y) uno) (ref.Loop.expand (ref.Loop.map (v -> Nat.mod v 4) x)))) r)

-- a function whose loop reads a total of its own
bTotals : Both d e -> Both (builtin.Loop.Nest d) (ref.Nest e)
bTotals = cases
  Both l r ->
    Both
      (builtin.Loop.flatMap (x -> builtin.Loop.spread (builtin.Loop.reduce 0 (Nat.+) (builtin.Loop.expand (builtin.Loop.map (v -> Nat.mod v 5) x))) (builtin.Loop.expand (builtin.Loop.scalar 2))) l)
      (ref.Loop.flatMap (x -> ref.Loop.spread (ref.Loop.reduce 0 (Nat.+) (ref.Loop.expand (ref.Loop.map (v -> Nat.mod v 5) x))) (ref.Loop.expand (ref.Loop.scalar 2))) r)

-- under each slot, rows with no last slot: the numbers from 0, ended by a takeThrough at
-- the slot's value (at most 3)
bCut : Both d e -> Both (builtin.Loop.Nest d) (ref.Nest e)
bCut = cases
  Both l r ->
    Both
      (builtin.Loop.flatMap (x -> builtin.Loop.map (v -> Nat.mod v 1000) (builtin.Loop.takeThrough (v -> Nat.mod v 1000 Universal.>= Nat.mod (v Nat./ 1000) 4) (builtin.Loop.zipWith (j y -> j + y * 1000) builtin.Loop.nats (builtin.Loop.spread x builtin.Loop.nats)))) l)
      (ref.Loop.flatMap (x -> ref.Loop.map (v -> Nat.mod v 1000) (ref.Loop.takeThrough (v -> Nat.mod v 1000 Universal.>= Nat.mod (v Nat./ 1000) 4) (ref.Loop.zipWith (j y -> j + y * 1000) ref.Loop.nats (ref.Loop.spread x ref.Loop.nats)))) r)

-- under each slot, the numbers from 0, never ended
bNats : Both d e -> Both (builtin.Loop.Nest d) (ref.Nest e)
bNats = cases
  Both l r -> Both (builtin.Loop.flatMap (_ -> builtin.Loop.nats) l) (ref.Loop.flatMap (_ -> ref.Loop.nats) r)

bFlatten : Both (builtin.Loop.Nest (builtin.Loop.Nest d)) (ref.Nest (ref.Nest e)) -> Both (builtin.Loop.Nest d) (ref.Nest e)
bFlatten = cases Both l r -> Both (builtin.Loop.flatten l) (ref.Loop.flatten r)

bParents : Both (builtin.Loop.Nest d) (ref.Nest e) -> Both d e
bParents = cases Both l r -> Both (builtin.Loop.map (_ -> 1) (builtin.Loop.parents l)) (ref.Loop.map (_ -> 1) (ref.Loop.parents r))

-- the names of what differs, for a root of n slots with gaps by k
levelsAgree : Nat -> Nat -> [Text]
levelsAgree n k =
  root = bGappy n k
  rows = bRanges root
  deep = bRanges (bFilter (x -> Nat.neq x 2) rows)
  cases' =
    [ ("ranges", sameSlots rows),
      ("under", sameSlots (bUnder root)),
      ("across", sameSlots (bAcross rows)),
      ("pairs", sameSlots (bPairs root)),
      ("totals", sameSlots (bTotals root)),
      ("three levels", sameSlots deep),
      ("flatten", sameSlots (bFlatten rows)),
      ("flatten, filtered", sameSlots (bFlatten (bFilter (x -> Nat.neq x 1) rows))),
      ("flatten of three levels", sameSlots (bFlatten deep)),
      ("flatten twice", sameSlots (bFlatten (bFlatten deep))),
      ("index of a flatten", sameSlots (bIndex (bFlatten rows))),
      ("scan of a flatten", sameSlots (bScan (bFlatten rows))),
      ("scanLeft of a flatten", sameSlots (bScanLeft mix (bFlatten rows))),
      ("takeThrough of a flatten", sameSlots (bThrough (x -> Nat.eq x 2) (bFlatten rows))),
      ("reduce of a flatten", sameSlots (bReduce (bFlatten rows))),
      ("fold of a flatten", sameSlots (bFold mix (bFlatten rows))),
      ("fold in scan's order of a flatten", sameSlots (bFoldScan (bFlatten rows))),
      ("zip of a flatten with a root", sameSlots (bZip (Nat.+) (bFlatten rows) (bGappy 6 1))),
      ("zip of two flattens", sameSlots (bZip (Nat.+) (bFlatten rows) (bFlatten (bPairs root)))),
      ("parents", sameSlots (bParents rows)),
      ("parents of three levels", sameSlots (bParents deep)),
      ("reduce of a flatMap", sameSlots (bReduce rows)),
      ("fold of a flatMap", sameSlots (bFold mix (bPairs root))),
      ("fold in scan's order of a flatMap", sameSlots (bFoldScan (bPairs root))),
      ("flatMap of a scalar", sameSlots (bRanges (bSum root))),
      -- rows with no last slot: joined, they have none either
      ("cut rows", sameSlots (bCut root)),
      ("flatten of cut rows", sameSlots (bFlatten (bCut root))),
      ("zip of cut rows with a root", sameSlots (bZip (Nat.+) (bFlatten (bCut root)) (bGappy 12 1))),
      ("align of cut rows with a root", sameSlots (bAlign (x -> x) (x -> x + 50) (Nat.+) (bFlatten (bCut root)) (bGappy 12 1))),
      ("zip of cut rows with a flatten", sameSlots (bZip (Nat.+) (bFlatten (bCut root)) (bFlatten rows))),
      ("zip of cut rows with cut rows", sameSlots (bZip (Nat.+) (bFlatten (bCut root)) (bFlatten (bCut (bGappy 5 2))))),
      ("index of cut rows", sameSlots (bIndex (bFlatten (bCut root)))),
      ("scan of cut rows", sameSlots (bScan (bFlatten (bCut root)))),
      ("scanLeft of cut rows", sameSlots (bScanLeft mix (bFlatten (bCut root)))),
      ("takeThrough of cut rows", sameSlots (bThrough (x -> Nat.eq x 2) (bFlatten (bCut root)))),
      ("reduce of cut rows", sameSlots (bReduce (bFlatten (bCut root)))),
      ("fold of cut rows", sameSlots (bFold mix (bFlatten (bCut root)))),
      ("fold in scan's order of cut rows", sameSlots (bFoldScan (bFlatten (bCut root)))),
      ("cut rows of cut rows", sameSlots (bFlatten (bFlatten (bCut (bCut root))))),
      ("takeThrough of endless rows", sameSlots (bThrough (x -> Nat.eq x 3) (bFlatten (bNats root))))
    ]
  List.foldLeft (bad c -> match c with (name, ok) -> if ok then bad else bad :+ name) [] cases'

> List.foldLeft (bad n -> List.foldLeft (bad k -> bad List.++ levelsAgree n k) bad [0, 1, 2]) [] [0, 1, 2, 3, 5, 9, 17]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + bAcross     : Both (Loop.Nest d) (ref.Nest e)
                  -> Both (Loop.Nest d) (ref.Nest e)
  + bCut        : Both d e -> Both (Loop.Nest d) (ref.Nest e)
  + bFlatten    : Both
                    (Loop.Nest (Loop.Nest d))
                    (ref.Nest (ref.Nest e))
                  -> Both (Loop.Nest d) (ref.Nest e)
  + bGappy      : Nat
                  -> Nat
                  -> Both
                    (Loop.Nest Loop.One) (ref.Nest ref.One)
  + bNats       : Both d e -> Both (Loop.Nest d) (ref.Nest e)
  + bPairs      : Both d e -> Both (Loop.Nest d) (ref.Nest e)
  + bParents    : Both (Loop.Nest d) (ref.Nest e) -> Both d e
  + bRanges     : Both d e -> Both (Loop.Nest d) (ref.Nest e)
  + bTotals     : Both d e -> Both (Loop.Nest d) (ref.Nest e)
  + bUnder      : Both d e -> Both (Loop.Nest d) (ref.Nest e)
  + levelsAgree : Nat -> Nat -> [Text]

  Run `update` to apply these changes to your codebase.

    119 | > List.foldLeft (bad n -> List.foldLeft (bad k -> bad List.++ levelsAgree n k) bad [0, 1, 2]) [] [0, 1, 2, 3, 5, 9, 17]
            ⧩
            []
```

## Running values along a flattened loop

A fold, a scan or a `takeThrough` along a flattened loop carries on from each of its
segments to the next. These loops have rows shorter and longer than a batch of the runner,
more rows than a batch holds, rows that are gaps, and gaps in the rows; the numbers below
are what the generic path gives.

``` unison
use Nat + *

carryMix : Nat -> Nat -> Nat
carryMix a x = Nat.mod (a * 31 + x + 7) 1000003

-- rows of lengths (i * step) mod m
carryRows : Nat -> Nat -> Nat -> builtin.Loop p (builtin.Loop.Nest (builtin.Loop.Nest builtin.Loop.One)) Nat
carryRows n step m =
  outer = builtin.Loop.filter (i -> Boolean.not (Nat.eq (Nat.mod i 7) 3)) (builtin.Loop.expand (builtin.Loop.scalar n))
  lengths i = builtin.Loop.expand (builtin.Loop.map (i -> Nat.mod (i * step) m) i)
  builtin.Loop.filter (v -> Boolean.not (Nat.eq (Nat.mod v 11) 5))
    (builtin.Loop.flatMap (i -> builtin.Loop.zipWith (a j -> a * 3 + j) (builtin.Loop.spread i (lengths i)) (lengths i)) outer)

carried : Nat -> Nat -> Nat -> [Optional Nat]
carried n step m =
  f = builtin.Loop.flatten (carryRows n step m)
  sumOf l = match try do builtin.Loop.runOptional (builtin.Loop.reduce 0 (+) l) with
    Right r -> r
    Left _ -> None
  valueOf l = match try do builtin.Loop.runOptional l with
    Right r -> r
    Left _ -> None
  [ sumOf f,
    sumOf (builtin.Loop.index f),
    sumOf (builtin.Loop.scan 0 (+) f),
    sumOf (builtin.Loop.scanLeft 1 carryMix f),
    valueOf (builtin.Loop.foldLeft 1 carryMix f),
    sumOf (builtin.Loop.takeThrough (v -> Nat.eq (Nat.mod v 4099) 4098) f),
    sumOf (builtin.Loop.map (v -> Nat.mod v 5) (builtin.Loop.takeThrough (v -> Nat.gt v 100000000) (builtin.Loop.scan 0 (+) f))),
    sumOf (builtin.Loop.scanLeft 0 carryMix (builtin.Loop.filter (v -> Nat.eq (Nat.mod v 2) 0) (builtin.Loop.scan 0 (+) f))),
    valueOf (builtin.Loop.foldLeft 0 (a v -> if Nat.gt v a then v else a) (builtin.Loop.scanLeft 1 carryMix f))
  ]

> carried 30 5 13
> carried 4500 5 13
> carried 12 977 5001
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + carryMix  : Nat -> Nat -> Nat
  + carryRows : Nat
                -> Nat
                -> Nat
                -> builtin.Loop
                  p (Loop.Nest (Loop.Nest Loop.One)) Nat
  ~ carried : Nat -> Nat -> Nat -> [Optional Nat]

  + (added), ~ (modified)

  Run `update` to apply these changes to your codebase.

    34 | > carried 30 5 13
           ⧩
           [ Some 6324
           , Some 11175
           , Some 293405
           , Some 74568524
           , Some 163107
           , Some 6324
           , Some 290
           , Some 35620520
           , Some 998749
           ]

    35 | > carried 4500 5 13
           ⧩
           [ Some 141914477
           , Some 267440628
           , Some 994969595600
           , Some 10506608525
           , Some 624886
           , Some 13094812
           , Some 35063
           , Some 5231816540
           , Some 999972
           ]

    36 | > carried 12 977 5001
           ⧩
           [ Some 32564538
           , Some 237064425
           , Some 303255945080
           , Some 9915818410
           , Some 172998
           , Some 16799860
           , Some 37280
           , Some 5218091131
           , Some 999883
           ]
```

``` ucm :hide
scratch/main> update
```

## A flattened loop beside another

`Loop.zipWith` of a flattened loop and a loop that isn't one: the other's nodes are worked
out in the flattened loop's own loops, at each slot's number in the flattened segment, as
far as the shorter of the two. The other loop is shorter than the flattened one, longer,
and empty; the numbers below are what the generic path gives.

``` unison
use Nat + *

besideGappy : Nat -> builtin.Loop p (Loop.Nest Loop.One) Nat
besideGappy n =
  builtin.Loop.filter (v -> Boolean.not (Nat.eq (Nat.mod v 5) 2))
    (builtin.Loop.map (v -> v * 7 + 1) (builtin.Loop.expand (builtin.Loop.scalar n)))

beside : Nat -> Nat -> Nat -> Nat -> [Optional Nat]
beside n step m k =
  f = builtin.Loop.flatten (carryRows n step m)
  t = besideGappy k
  upTo j = builtin.Loop.expand (builtin.Loop.scalar j)
  z = builtin.Loop.zipWith (a b -> a * 1000 + b) f t
  sumOf l = match try do builtin.Loop.runOptional (builtin.Loop.reduce 0 (+) l) with
    Right r -> r
    Left _ -> None
  valueOf l = match try do builtin.Loop.runOptional l with
    Right r -> r
    Left _ -> None
  [ sumOf z,
    sumOf (builtin.Loop.zipWith (+) t f),
    sumOf (builtin.Loop.index z),
    sumOf (builtin.Loop.zipWith (+) f (builtin.Loop.scan 0 (+) t)),
    sumOf (builtin.Loop.zipWith (+) (builtin.Loop.scanLeft 1 carryMix f) (builtin.Loop.scanLeft 2 carryMix t)),
    valueOf (builtin.Loop.foldLeft 1 carryMix z),
    sumOf (builtin.Loop.scan 0 (+) z),
    sumOf (builtin.Loop.takeThrough (v -> Nat.eq (Nat.mod v 4099) 4098) z),
    sumOf (builtin.Loop.zipWith (+) z (builtin.Loop.map (v -> v * 3) (upTo (k + 5)))),
    sumOf (builtin.Loop.zipWith (+) f (builtin.Loop.index t)),
    sumOf (builtin.Loop.zipWith (+) f (builtin.Loop.read (PrimitiveArray.Nats.fromList [3, 1, 4, 1, 5, 9, 2, 6]) (builtin.Loop.map (i -> Nat.mod i 8) (upTo k)))),
    sumOf (builtin.Loop.zipWith (+) f (builtin.Loop.zipWith (+) t (upTo (k + 3)))),
    sumOf (builtin.Loop.reduce 0 (+) (builtin.Loop.expand (builtin.Loop.map (v -> Nat.mod v 3) z)))
  ]

> beside 30 5 13 20
> beside 30 5 13 2000
> beside 4500 5 13 20000
> beside 12 977 5001 40000
> beside 700 211 300 0
> beside 0 5 13 10
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + beside      : Nat -> Nat -> Nat -> Nat -> [Optional Nat]
  + besideGappy : Nat -> builtin.Loop p (Loop.Nest Loop.One) Nat

  Run `update` to apply these changes to your codebase.

    35 | > beside 30 5 13 20
           ⧩
           [ Some 135903
           , Some 1038
           , Some 190
           , Some 5019
           , Some 12312289
           , Some 653695
           , Some 820704
           , Some 135903
           , Some 136284
           , Some 348
           , Some 245
           , Some 1165
           , Some 4
           ]

    36 | > beside 30 5 13 2000
           ⧩
           [ Some 5164144
           , Some 61252
           , Some 11175
           , Some 2248174
           , Some 115699998
           , Some 307209
           , Some 195140086
           , Some 5164144
           , Some 5188159
           , Some 16224
           , Some 6858
           , Some 69257
           , Some 36
           ]

    37 | > beside 4500 5 13 20000
           ⧩
           [ Some 85879262877
           , Some 1102378623
           , Some 199990000
           , Some 5423807857774
           , Some 14579668466
           , Some 560336
           , Some 416593625515166
           , Some 2780008973
           , Some 86315335302
           , Some 287945502
           , Some 106210767
           , Some 1247736098
           , Some 4910
           ]

    38 | > beside 12 977 5001 40000
           ⧩
           [ Some 27256238985
           , Some 1232810463
           , Some 237064425
           , Some 7007044300810
           , Some 15846252680
           , Some 63943
           , Some 200441128312220
           , Some 16929124414
           , Some 27773415477
           , Some 248077039
           , Some 32641261
           , Some 1405202627
           , Some 5276
           ]

    39 | > beside 700 211 300 0
           ⧩
           [ Some 0
           , Some 0
           , Some 0
           , Some 0
           , Some 0
           , Some 1
           , Some 0
           , Some 0
           , Some 0
           , Some 0
           , Some 0
           , Some 0
           , Some 0
           ]

    40 | > beside 0 5 13 10
           ⧩
           [ Some 0
           , Some 0
           , Some 0
           , Some 0
           , Some 0
           , Some 1
           , Some 0
           , Some 0
           , Some 0
           , Some 0
           , Some 0
           , Some 0
           , Some 0
           ]
```

``` ucm :hide
scratch/main> update
```

## Reductions of a flattened loop

`reduce` combines in an order that is by an element's place in its segment, and a flattened
loop's segment is its rows end to end. These are sums of floats, a reduction by a function
that is not associative, of floats and of numbers, and a reduction of a flattened loop
beside another; the texts below are what the generic path gives, to the last bit.

``` unison
use Nat + *

reducedFlat : Nat -> Nat -> Nat -> [Text]
reducedFlat n step m =
  f = builtin.Loop.flatten (carryRows n step m)
  g = builtin.Loop.map (v -> Nat.toFloat v Float./ 7.0) f
  t = builtin.Loop.map (v -> Nat.toFloat v Float./ 3.0) (builtin.Loop.expand (builtin.Loop.scalar (n * 3)))
  fl l = match try do builtin.Loop.runOptional l with
    Right (Some x) -> Float.toText x
    _ -> "none"
  nt l = match try do builtin.Loop.runOptional l with
    Right (Some x) -> Nat.toText x
    _ -> "none"
  [ fl (builtin.Loop.reduce -0.0 (Float.+) g),
    fl (builtin.Loop.reduce -1.0e300 Float.max g),
    nt (builtin.Loop.reduce 0 mixC f),
    fl (builtin.Loop.reduce 0.0 (Float.+) (builtin.Loop.zipWith (Float.*) g t)),
    fl (builtin.Loop.reduce 0.0 (Float.+) (builtin.Loop.filter (x -> Float.gt x 5.0) g)),
    fl (builtin.Loop.reduce -0.0 (Float.+) (builtin.Loop.map (x -> x Float.* x) g)),
    nt (builtin.Loop.reduce 0 (+) f),
    nt (builtin.Loop.reduce 1 (*) (builtin.Loop.map (v -> v + 1) f))
  ]

> reducedFlat 30 5 13
> reducedFlat 4500 5 13
> reducedFlat 12 977 5001
> reducedFlat 0 5 13
> reducedFlat 9 1 300
> reducedFlat 300 127 129
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + reducedFlat : Nat -> Nat -> Nat -> [Text]

  Run `update` to apply these changes to your codebase.

    24 | > reducedFlat 30 5 13
           ⧩
           [ "903.4285714285714"
           , "13.142857142857142"
           , "13289632845373092952"
           , "6557.809523809524"
           , "761.1428571428571"
           , "7921.061224489796"
           , "6324"
           , "0"
           ]

    25 | > reducedFlat 4500 5 13
           ⧩
           [ "2.0273496714285724e7"
           , "1928.7142857142858"
           , "162332166972252259"
           , "2.0726537677619034e10"
           , "2.0273354428571437e7"
           , "2.6056898878346962e10"
           , "141914477"
           , "0"
           ]

    26 | > reducedFlat 12 977 5001
           ⧩
           [ "4652076.857142857"
           , "699.8571428571429"
           , "18349078897833446356"
           , "695.4285714285714"
           , "4651551.428571428"
           , "1.6850447936734698e9"
           , "32564538"
           , "0"
           ]

    27 | > reducedFlat 0 5 13
           ⧩
           [ "-0.0"
           , "-1.0e300"
           , "0"
           , "0.0"
           , "0.0"
           , "-0.0"
           , "0"
           , "1"
           ]

    28 | > reducedFlat 9 1 300
           ⧩
           [ "85.14285714285714"
           , "4.428571428571429"
           , "6022127251220401440"
           , "327.3333333333333"
           , "0.0"
           , "270.61224489795916"
           , "596"
           , "4196481668678156288"
           ]

    29 | > reducedFlat 300 127 129
           ⧩
           [ "1083160.2857142854"
           , "134.71428571428572"
           , "7761820883647592352"
           , "1337839.0476190478"
           , "1082634.8571428568"
           , "9.805734706122446e7"
           , "7582122"
           , "0"
           ]
```

## Found by random pipelines

Each of these gave a wrong answer on the compiled path once, and was found by comparing
random pipelines with the generic path: a `reduce` of a flattened loop that is itself under
a loop; a `fold` of an `alignWith` where one side has no segment; a `scan`, by a function
whose order can be seen, in a loop shorter than its own segment; and the same along a
flattened loop. With them, a `broadcast` from a loop that is longer or shorter than the
second loop's parent space, an `alignWith` of two loops of different lengths combined with a
flattened loop, and one that took the generic path: a loop with no length, ended by a
`takeThrough`, as far as the longer of it and a loop with a loop in each slot.

``` unison
use Nat + *

foundByRandom : Nat -> [Text]
foundByRandom n =
  m x = Nat.mod (x * 5 + 2) 4
  lens k = builtin.Loop.map m (builtin.Loop.expand (builtin.Loop.scalar k))
  deep = builtin.Loop.expand (builtin.Loop.map m (builtin.Loop.expand (lens n)))
  floats l = builtin.Loop.map (x -> Nat.toFloat x Float./ 3.0) l
  texts shown l = match try do toSlots l with
    Right xs -> List.map (cases
      Some x -> shown x
      None -> "_") xs
    _ -> ["raised"]
  joined ts = List.foldLeft (a t -> a Text.++ " " Text.++ t) "" ts
  [ joined (texts Float.toText (builtin.Loop.reduce -1.0e300 Float.max (builtin.Loop.flatten (floats deep)))),
    joined (texts Nat.toText (builtin.Loop.reduce 0 mixC (builtin.Loop.flatten deep))),
    joined (texts Nat.toText (builtin.Loop.foldLeft 1 (+) (builtin.Loop.alignWith (x -> x) (x -> x + 100) (+) (builtin.Loop.expand (lens n)) (builtin.Loop.expand (lens (n + 2)))))),
    joined (texts Nat.toText (builtin.Loop.zipWith (+) (builtin.Loop.scan mixZ mixA (builtin.Loop.expand (builtin.Loop.scalar (n * 2)))) (builtin.Loop.expand (builtin.Loop.scalar n)))),
    joined (texts Float.toText (builtin.Loop.scan -1.0e300 Float.max (builtin.Loop.flatten (floats (builtin.Loop.expand (lens n)))))),
    joined (texts Nat.toText (builtin.Loop.broadcast (builtin.Loop.expand (builtin.Loop.scalar (n + 3))) (builtin.Loop.expand (lens n)))),
    joined (texts Nat.toText (builtin.Loop.broadcast (builtin.Loop.expand (builtin.Loop.scalar 2)) (builtin.Loop.expand (lens n)))),
    -- an alignWith of two loops of different lengths, as a side of a loop over pieces: a
    -- slot is one of each only below its length
    joined (texts Nat.toText (builtin.Loop.alignWith (x -> Nat.mod (x * 7 + 3) 5) (x -> Nat.mod x 4) (x y -> Nat.mod (x + y) 5) (builtin.Loop.alignWith (x -> Nat.mod x 4) (x -> Nat.mod x 4) (x y -> Nat.mod (x + y) 5) (builtin.Loop.expand (builtin.Loop.scalar 3)) (builtin.Loop.expand (builtin.Loop.scalar n))) (builtin.Loop.flatten (builtin.Loop.expand (lens n))))),
    joined (texts Nat.toText (builtin.Loop.alignWith (x -> Nat.mod (x * 7 + 3) 5) (x -> Nat.mod x 4) (x y -> Nat.mod (x + y) 5) (builtin.Loop.alignWith (x -> Nat.mod x 4) (x -> Nat.mod x 4) (x y -> Nat.mod (x + y) 5) (builtin.Loop.expand (builtin.Loop.scalar (n + 9))) (builtin.Loop.expand (builtin.Loop.scalar 2))) (builtin.Loop.flatten (builtin.Loop.expand (lens n))))),
    -- a loop with a length and one with none that a takeThrough ends, as far as the longer,
    -- with a loop in each slot: it leaves where both have ended
    joined (texts Nat.toText (builtin.Loop.alignWith (x -> Nat.mod (x * 7 + 3) 5) (x -> Nat.mod x 4) (x y -> Nat.mod (x + y) 5) (builtin.Loop.foldLeft 3 (+) (builtin.Loop.expand (lens n))) (builtin.Loop.broadcast (builtin.Loop.scalar 7) (builtin.Loop.takeThrough (x -> x Universal.>= 2) builtin.Loop.nats))))
  ]

> foundByRandom 7
> foundByRandom 0
> foundByRandom 23
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + foundByRandom : Nat -> [Text]

  Run `update` to apply these changes to your codebase.

    31 | > foundByRandom 7
           ⧩
           [ " 0.6666666666666666 0.6666666666666666 -1.0e300 0.3333333333333333 0.6666666666666666 0.6666666666666666 -1.0e300"
           , " 22 22 0 1 22 22 0"
           , " 3 7 1 1 3 7 1 101 202"
           , " 0 2 9 55 476 5202 67573"
           , " 0.0 0.3333333333333333 0.3333333333333333 0.3333333333333333 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666"
           , " 0 0 1 1 1 3 4 4 5 5 5"
           , " 0 0 1 1 1"
           , " 0 3 4 4 2 1 2 1 0 1 2"
           , " 0 3 2 4 2 1 2 4 0 2 4 4 3 0 2 4"
           , " 1 3 0 4 1 0 4"
           ]

    32 | > foundByRandom 0
           ⧩
           [ ""
           , ""
           , " 202 304"
           , ""
           , ""
           , ""
           , ""
           , " 3 0 2"
           , " 3 2 2 4 3 0 2 4 3"
           , " 3 3 3"
           ]

    33 | > foundByRandom 23
           ⧩
           [ " 0.6666666666666666 0.6666666666666666 -1.0e300 0.3333333333333333 0.6666666666666666 0.6666666666666666 -1.0e300 0.3333333333333333 0.6666666666666666 0.6666666666666666 -1.0e300 0.3333333333333333 0.6666666666666666 0.6666666666666666 -1.0e300 0.3333333333333333 0.6666666666666666 0.6666666666666666 -1.0e300 0.3333333333333333 0.6666666666666666 0.6666666666666666 -1.0e300"
           , " 22 22 0 1 22 22 0 1 22 22 0 1 22 22 0 1 22 22 0 1 22 22 0"
           , " 3 7 1 1 3 7 1 1 3 7 1 1 3 7 1 1 3 7 1 1 3 7 1 101 202"
           , " 0 2 9 55 476 5202 67573 1013519 17229720 327364546 2579688001 3498248967 1556878004 3381000146 3559723373 2977241759 3759697072 2740378114 2609741817 2995682391 2563893004 2873215954 445698149"
           , " 0.0 0.3333333333333333 0.3333333333333333 0.3333333333333333 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666 0.6666666666666666"
           , " 0 0 1 1 1 3 4 4 5 5 5 7 8 8 9 9 9 11 12 12 13 13 13 15 16 16 17 17 17 19 20 20 21 21 21"
           , " 0 0 1 1 1"
           , " 0 3 4 4 2 1 2 4 0 2 4 3 0 2 2 4 2 1 2 4 0 2 4 0 0 1 0 1 2 0 0 1 0 1 2"
           , " 0 3 2 4 2 1 2 4 0 2 4 3 0 2 2 4 2 1 2 4 0 2 4 3 0 2 2 4 2 1 2 4 0 1 2"
           , " 1 3 0 4 1 0 4 4 1 0 4 4 1 0 4 4 1 0 4 4 1 0 4"
           ]
```

## Two flattened loops combined

Two flattened loops whose rows differ share no loop nest: they are combined in a loop over
pieces, a piece being the slots in which neither changes row. So is a flattened loop with
any other loop by `alignWith` or `zipExactWith`. Totals along a side, along a side's rows,
and along the combination; Boolean accumulators.

``` unison
use Nat + *

piecesOf : Nat -> Nat -> [Text]
piecesOf n k =
  m x = Nat.mod (x * 5 + 2) 4
  w x = Nat.mod (x * 3 + 1) 5
  count j = builtin.Loop.expand (builtin.Loop.scalar j)
  a = builtin.Loop.flatten (builtin.Loop.expand (builtin.Loop.map m (count n)))
  b = builtin.Loop.flatten (builtin.Loop.map (x -> x * 10) (builtin.Loop.expand (builtin.Loop.map w (count k))))
  c = builtin.Loop.flatten (builtin.Loop.expand (builtin.Loop.scanLeft 1 (+) (count 4)))
  z = builtin.Loop.zipWith (x y -> x * 100 + y) a b
  nats l = match try do toSlots l with
    Right xs -> List.foldLeft (t x -> t Text.++ " " Text.++ (match x with
      Some v -> Nat.toText v
      None -> "_")) "" xs
    _ -> "raised"
  one l = match try do builtin.Loop.runOptional l with
    Right (Some v) -> Nat.toText v
    _ -> "none"
  [ nats z,
    nats (builtin.Loop.alignWith (x -> x) (x -> x + 7) (x y -> x * 100 + y) a b),
    nats (builtin.Loop.zipExactWith (x y -> x * 100 + y) a b),
    nats (builtin.Loop.zipExactWith (x y -> x * 100 + y) a a),
    nats (builtin.Loop.scan mixZ mixA z),
    one (builtin.Loop.reduce 0 mixC z),
    one (builtin.Loop.foldLeft 3 (x y -> x * 7 + y) z),
    one (builtin.Loop.reduce 0 (+) z),
    nats (builtin.Loop.index z),
    nats (builtin.Loop.zipWith (+) (builtin.Loop.scanLeft 0 (+) a) (builtin.Loop.scan mixZ mixA b)),
    nats (builtin.Loop.takeThrough (x -> x Universal.>= 200) z),
    nats (builtin.Loop.zipWith (+) (builtin.Loop.takeThrough (x -> x Universal.>= 2) a) (builtin.Loop.index b)),
    nats (builtin.Loop.zipWith (+) z (count 8)),
    nats (builtin.Loop.zipWith (+) a c),
    nats (builtin.Loop.zipWith (+) z c),
    one (builtin.Loop.map (t -> if t then 1 else 0) (builtin.Loop.reduce false (x y -> x || y) (builtin.Loop.map (x -> x Universal.>= 230) z)))
  ]

> piecesOf 9 6
> piecesOf 0 6
> piecesOf 40 3
> piecesOf 300 700
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + piecesOf : Nat -> Nat -> [Text]

  Run `update` to apply these changes to your codebase.

    38 | > piecesOf 9 6
           ⧩
           [ " 0 100 10 120 230 0 10 100 10 120 200"
           , " 0 100 10 120 230 0 10 100 10 120 200 0 0 1"
           , ""
           , " 0 101 0 101 202 0 0 101 0 101 202 0 0 101"
           , " 0 100 2110 508630 234478660 234478660 629084574 1891947890 1076200036 1666171036 2414654756"
           , "2008627417864516900"
           , "10150933209"
           , "900"
           , " 0 1 2 3 4 5 6 7 8 9 10"
           , " 0 1 11 432 26264 26264 551474 551475 11580885 474816106 474816108"
           , " 0 100 10 120 230"
           , " 0 2 2 4 6"
           , " 0 101 12 123 234 5 16 107"
           , " 0 1 1 1 3 2 3 1 1 3 5 4 5 7"
           , " 0 100 11 120 231 2 13 100 11 122 203"
           , "1"
           ]

    39 | > piecesOf 0 6
           ⧩
           [ ""
           , " 7 7 17 27 37 7 17 7 17 27 7"
           , ""
           , ""
           , ""
           , "0"
           , "3"
           , "0"
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , "0"
           ]

    40 | > piecesOf 40 3
           ⧩
           [ " 0 100 10 120 230 0 10"
           , " 0 100 10 120 230 0 10 1 0 1 2 0 0 1 0 1 2 0 0 1 0 1 2 0 0 1 0 1 2 0 0 1 0 1 2 0 0 1 0 1 2 0 0 1 0 1 2 0 0 1 0 1 2 0 0 1 0 1 2 0"
           , ""
           , " 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0"
           , " 0 100 2110 508630 234478660 234478660 629084574"
           , "4924051870"
           , "4227779"
           , "470"
           , " 0 1 2 3 4 5 6"
           , " 0 1 11 432 26264 26264 551474"
           , " 0 100 10 120 230"
           , " 0 2 2 4 6"
           , " 0 101 12 123 234 5 16"
           , " 0 1 1 1 3 2 3 1 1 3 5 4 5 7"
           , " 0 100 11 120 231 2 13"
           , "1"
           ]

    41 | > piecesOf 300 700
           ⧩
           [ " 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20"
           , " 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27"
           , ""
           , " 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0 0 101 0 101 202 0"
           , " 0 100 2110 508630 234478660 234478660 629084574 1891947890 1076200036 1666171036 2414654756 2414654756 3463109630 1385765526 2927318492 4275464736 379357042 379357042 3671530596 75610780 75610780 2312864992 3053552946 641619222 484066908 2808168096 3136955178 3462765662 1830430568 2033209276 2033209276 653171456 831698698 2870890722 630695904 630695904 359712106 3582656670 2221346048 2768452984 2048084416 2048084416 60099786 1599146658 3058665656 611473628 4027327134 4027327134 2969491200 2682808184 2682808184 2373533084 2825015902 4156502306 143570232 3087812956 419562646 2727713322 1611040740 1628160920 1628160920 842830524 519571830 662759566 589482140 589482140 3789190358 1418050666 4009260220 4159038836 1327262588 1327262588 2102710582 4242076750 1068644020 49083320 3484208746 3484208746 153939644 2739715956 2739715956 927093368 3759251498 3805456078 204586804 2467242040 272475298 3227927446 1747789440 2939890324 2939890324 2507435672 1116541570 2798546138 1639581048 1639581048 71463650 1479291862 1000358040 568119184 182526296 182526296 3833052226 347617946 4024825552 1536084404 2446439894 2446439894 4130597528 3336558992 3336558992 633459316 398399894 3449493786 4260690768 1700352564 1347665486 297823138 829489724 3944307632 3944307632 2531851668 1629277486 1813850310 2961337716 2961337716 2058549902 1451669986 420298644 2507725516 575584852 575584852 3497347310 1047111814 3744278540 980709840 561982434 561982434 3211696532 924751052 924751052 1191367824 3349647778 4191572742 2282866828 3589699152 2369238170 3770469710 2524815896 438236652 438236652 2186221232 2960972922 629903186 2622560144 2622560144 3534155482 1695648142 1248872624 330591784 3718286704 3718286704 774609466 1997287698 1575465320 3135916812 1666018190 1666018190 626643632 697260072 697260072 2710321100 2878849870 2068727698 1638338024 2888428428 527454854 2939210650 457102612 1561337928 1561337928 296311020 1927564134 686488446 2938561228 2938561228 1580243654 4096361946 124254956 4175640740 3689658796 3689658796 173423398 3140333374 2581774820 3540663400 265639898 265639898 1283470572 78762660 78762660 2946392872 3480818074 979620286 3922262628 2395773160 3066596114 2205495686 800748080 2765900228 2765900228 1895164744 1143753970 766799946 1307457064 1307457064 1686794578 4038261190 3199106376 2185490752 208463368 208463368 82763442 2766120458 1229623424 2341172452 2086091718 2086091718 858253128 680573760 680573760 3651339684 3910682502 1424192650 976405760 2984029540 2535078206 2744578578 121378924 681568608 681568608 3851304132 3567975454 888625334 1634386084 1634386084 4257336702 1026185298 75054788 908334844 3465019780 3465019780 4045938654 113639542 2637044796 1765026688 46893650 46893650 984766660 1105563900 1105563900 3175011904 945182738 97786614 1670016188 665804800 1096998922 1453451326 2017652424 1119370780 1119370780 1655227488 400038890 1920092098 399194432 399194432 4088115786 1372519550 3053106784 1359327448 3924427552 3924427552 808599978 1599066498 3053775896 3923599164 2567806590 2567806590 2384330848 3393084120 3393084120 3405075452 3312655934 2674907138 4255545496 666152892 1104308854 2922747658 2116117572 861474552 861474552 1357693212 2741753686 3632642158 3905756924 3905756924 416516790 2115496266 1475748636 3468103124 3434916316 3434916316 3413765910 2378830894 3374763796 4017657624 3511712586 3511712586 731520284 202729428 202729428 2093909464 1067588874 821470894 2865084308 356328344 3187927938 823388534 3049189344 462711540 462711540 2810706424 3190260066 53530042 3202513112 3202513112 2828265922 1545767350 2396343288 1993114864 375143608 375143608 3583048482 226257786 916823088 3892814356 2492304310 2492304310 798782968 3528134384 3528134384 485407444 2493071222 3431672314 3173580976 2234616468 3977272878 567931522 2875969692 1950640400 1950640400 1236696564 200824078 1153962662 3695810004 3695810004 302598766 692809922 1664106484 1617704236 159337140 159337140 3346079950 3246383718 460911212 2448840496 169697986 169697986 3563657716 4143017772 4143017772 3817884144 1011456130 2814995686 4211012332 304921520 2108384634 2878516526 674680184 1892083788 1892083788 2351719440 2141467994 697711154 3817262320 3817262320 2853097402 2241927534 4130805264 3386623368 826305232 826305232 172540698 2927602674 2490104008 2294699372 3995761518 3995761518 2306613264 1843015560 1843015560 1078940204 3262260014 608674418 2769401160 2598852076 3036286054 408140922 28636532 1174097832 1174097832 4065430348 3769658694 2249645918 1999650092 1999650092 3337946278 912303802 1978510668 79701252 1895431180 1895431180 1149349126 2115232542 180166212 1853670344 3006134458 3006134458 2999281484 1272332036 1272332036 2335668872 4064051834 3417367966 2301015748 2942664776 1666418162 4237568870 1605066640 1383222820"
           , "4210938461260238372"
           , "1358897049432309999"
           , "34500"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374 375 376 377 378 379 380 381 382 383 384 385 386 387 388 389 390 391 392 393 394 395 396 397 398 399 400 401 402 403 404 405 406 407 408 409 410 411 412 413 414 415 416 417 418 419 420 421 422 423 424 425 426 427 428 429 430 431 432 433 434 435 436 437 438 439 440 441 442 443 444 445 446 447 448 449"
           , " 0 1 11 432 26264 26264 551474 551475 11580885 474816106 474816108 474816108 1381203526 794769419 1236293793 1236293794 192365710 192365710 4039679680 2418109173 2418109173 2418109174 3535652130 3227815942 3623243212 3623243213 3073663111 3073663112 122415564 724070048 724070048 724070049 2320568731 654036640 1241528088 1241528088 302285602 302285603 2053029877 2569845354 2569845356 2569845356 2427144374 728670427 1499221377 1499221378 1418877278 1418877278 4026618432 1882597205 1882597205 1882597206 879834994 1713494966 1443975692 1443975693 258717751 258717752 1138104748 3712620128 3712620128 3712620129 655610571 1110228016 3299397048 3299397048 567860402 567860403 3335132981 3596464266 3596464268 3596464268 2511304646 4179240779 1530614145 1530614146 2078125006 2078125006 690951136 2559190741 2559190741 2559190742 2203396962 144960006 252622444 252622445 1010102919 1010102920 4032290988 2115170880 2115170880 2115170881 1468914331 95943008 1557552504 1557552504 2643830242 2643830243 3980826261 5116874 5116876 5116876 107453046 110604891 2451926945 2451926946 4245824222 4245824222 3262961312 637424757 637424757 637424758 501016562 3361806838 3206749676 3206749677 2917232247 2917232248 1132333516 3475998016 3475998016 3475998017 4276480011 3536985392 1007739224 1007739224 3982652850 3982652851 2031329557 1680129834 1680129836 1680129836 922986438 3482702091 1991424737 1991424738 3165212046 3165212046 2044941696 2238227253 2238227253 2238227254 4053097506 2968236678 673805196 673805197 1265005319 1265005320 795305996 2542770784 2542770784 2542770785 1858576923 3187205792 1146018904 1146018904 2591558434 2591558435 2883117493 2243696042 2243696044 2243696044 4167941814 3381885531 136580673 136580674 2868191966 2868191966 102486912 4201958933 4201958933 4201958934 2341789426 1524081334 2774641228 2774641229 2432888631 2432888632 3846018668 3067937952 3067937952 3067937953 2185163 89586864 1169824120 1169824120 3091467570 3091467571 496307061 3168715338 3168715340 3168715340 2118510150 959565131 2698890433 2698890434 842121678 842121678 504683424 3512145941 3512145941 3512145942 740618082 300564870 1154579756 1154579757 2771335687 2771335688 2363471852 2413059840 2413059840 2413059841 3429613595 3175198304 413559736 413559736 94816994 94816995 1991154005 32929802 32929804 32929804 691522934 2582630619 2921636193 2921636194 1224814942 1224814942 4246274272 2298547253 2298547253 2298547254 1024849010 3364097526 3346476844 3346476845 1556533879 1556533880 2622437260 145738880 145738880 145738881 3060513291 926986928 711618072 711618072 2059074354 2059074355 290885205 3336352234 3336352236 3336352236 1343916870 3560977419 2471247649 2471247650 356589710 356589710 3193413184 2080914805 2080914805 2080914806 749534498 666136326 1979599692 1979599693 2916884359 2916884360 1125025868 3176380448 3176380448 3176380449 2279476379 3264211104 1548370840 1548370840 2451012898 2451012899 4226626933 1493005034 1493005036 1493005036 1288330934 1281953243 889725185 889725186 1504355934 1504355934 1526699712 2465138389 2465138389 2465138390 228294770 770143158 4029047948 4029047949 3005624375 3005624376 2988565804 2272105696 2272105696 2272105697 469575371 2072713008 1881429816 1881429816 855316402 855316403 781771189 1987839498 1987839500 1987839500 3089919686 2132647243 1242450433 1242450434 321651150 321651150 2459702624 2063551317 2063551317 2063551318 384900450 2896007942 562812396 562812397 3229121415 3229121416 3387035948 1429511616 1429511616 1429511617 4249935771 2448665952 3339721720 3339721720 1414674914 1414674915 3938364949 2559163978 2559163980 2559163980 2202831478 121768283 3132884257 3132884258 1366055390 1366055390 2917354784 3647419893 3647419893 3647419894 3581369074 807234550 1996653164 1996653165 3275006071 3275006072 55646028 2281477568 2281477568 2281477569 666383883 1551925808 178179288 178179288 3741760178 3741760179 1267547541 429831850 429831852 429831852 436529350 717824267 837592417 837592418 409566606 409566606 10959104 449313205 449313205 449313206 845637666 311395718 1815254284 1815254285 3760596487 3760596488 1663109772 3762980832 3762980832 3762980833 1713180955 1520932000 2582523096 2582523096 2693372194 2693372195 726235957 4005859882 4005859884 4005859884 2518673590 186391387 2779923905 2779923906 2543821790 2543821790 1880644608 4091974037 4091974037 4091974038 32103410 1316228790 2980528332 2980528333 2461547319 2461547320 152880620 1973126944 1973126944 1973126945 2780954571 2349976496 1614628600 1614628600 3842423858 3842423859 3381484021 1201880010 1201880012 1201880012 3764638022 4026292043 790661441 790661442 3718982606 3718982606 789217568 2293137557 2293137557 2293137558 911242594 3001196166 2684321964 2684321965 536180487 536180488 2669849708 2089643648"
           , " 0 100 10 120 230"
           , " 0 2 2 4 6"
           , " 0 101 12 123 234 5 16 107"
           , " 0 1 1 1 3 2 3 1 1 3 5 4 5 7"
           , " 0 100 11 120 231 2 13 100 11 122 203 4 15 126"
           , "1"
           ]
```

## Rows with no last slot

A function given to `flatMap` can give `Loop.nats`. Flattened, the rows are one segment that
a `takeThrough` ends: it never gets past the first row with no end of its own, so for a loop
of one slot it is `takeThrough` of `Loop.nats`. A row that a `takeThrough` of its own ends
is followed by the next. The loops leave at the cut, so each of these ends.

``` unison
use Nat + *

endlessRows : Nat -> [Text]
endlessRows n =
  count j = builtin.Loop.expand (builtin.Loop.scalar j)
  rows = builtin.Loop.flatMap (x -> builtin.Loop.zipWith (j v -> j + v * 100) builtin.Loop.nats (builtin.Loop.spread x builtin.Loop.nats)) (count 5)
  flat = builtin.Loop.flatten rows
  shown = cases
    Some a -> List.foldLeft (t x -> t Text.++ " " Text.++ Nat.toText x) "" (ImmutableArray.toList a)
    None -> "none"
  values l = match try do shown (builtin.Loop.runOptional (builtin.Loop.collectBoxed l)) with
    Right t -> t
    _ -> "raised"
  one l = match try do builtin.Loop.runOptional l with
    Right (Some v) -> Nat.toText v
    _ -> "none"
  [ values (builtin.Loop.takeThrough (x -> x Universal.>= n) flat),
    values (builtin.Loop.takeThrough (x -> x Universal.>= n) builtin.Loop.nats),
    one (builtin.Loop.foldLeft 0 (a b -> a * 3 + b) (builtin.Loop.takeThrough (x -> x Universal.>= n) flat)),
    one (builtin.Loop.reduce 0 mixC (builtin.Loop.takeThrough (x -> x Universal.>= n * 300) flat)),
    values (builtin.Loop.takeThrough (x -> x Universal.>= n) (builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.nats) (count 1)))),
    values (builtin.Loop.takeThrough (x -> x Universal.>= n) (builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.nats) builtin.Loop.nats))),
    values (builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.takeThrough (j -> j Universal.>= 2) builtin.Loop.nats) (count n))),
    values (builtin.Loop.takeThrough (x -> x Universal.>= 403) (builtin.Loop.zipWith (+) flat (builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.map (j -> j * 100) builtin.Loop.nats) (count 3))))),
    values (builtin.Loop.zipWith (x y -> x * 10 + y) (builtin.Loop.takeThrough (x -> x Universal.>= n) flat) (builtin.Loop.flatten (builtin.Loop.expand (count 5)))),
    values (builtin.Loop.alignWith (x -> x) (x -> x + 50) (x y -> x * 100 + y) (count 4) (builtin.Loop.takeThrough (x -> x Universal.>= n) builtin.Loop.nats))
  ]

> endlessRows 7
> endlessRows 0
> endlessRows 300
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + endlessRows : Nat -> [Text]

  Run `update` to apply these changes to your codebase.

    29 | > endlessRows 7
           ⧩
           [ " 0 1 2 3 4 5 6 7"
           , " 0 1 2 3 4 5 6 7"
           , "1636"
           , "7014093783334902584"
           , " 0 1 2 3 4 5 6 7"
           , " 0 1 2 3 4 5 6 7"
           , " 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2"
           , " 0 101 202 303 404"
           , " 0 10 21 30 41 52 60 71"
           , " 0 101 202 303 54 55 56 57"
           ]

    30 | > endlessRows 0
           ⧩
           [ " 0"
           , " 0"
           , "0"
           , "0"
           , " 0"
           , " 0"
           , ""
           , " 0 101 202 303 404"
           , " 0"
           , " 0 1 2 3"
           ]

    31 | > endlessRows 300
           ⧩
           [ " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300"
           , "12341686853588819006"
           , "10172512891601383328"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300"
           , " 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2"
           , " 0 101 202 303 404"
           , " 0 10 21 30 41 52 60 71 82 93"
           , " 0 101 202 303 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350"
           ]
```

## A loop flattened more than once

Each `flatten` joins two levels, so what runs along the result runs across more loops: a
slot's number, a running value, a cut, a fold and a reduction are carried from segment to
segment of each loop between. A level with no loop in it (an empty row of rows) has the
value before it.

``` unison
use Nat + *

flattenedTwice : Nat -> [Text]
flattenedTwice n =
  m x = Nat.mod (x * 5 + 2) 4
  count j = builtin.Loop.expand (builtin.Loop.scalar j)
  deep = builtin.Loop.expand (builtin.Loop.map m (builtin.Loop.expand (builtin.Loop.map m (count n))))
  f2 = builtin.Loop.flatten (builtin.Loop.flatten deep)
  ff = builtin.Loop.map (x -> Nat.toFloat x Float./ 3.0) f2
  deeper = builtin.Loop.expand (builtin.Loop.map m deep)
  f3 = builtin.Loop.flatten (builtin.Loop.flatten (builtin.Loop.flatten deeper))
  nats l = match try do toSlots l with
    Right xs -> List.foldLeft (t x -> t Text.++ " " Text.++ (match x with
      Some v -> Nat.toText v
      None -> "_")) "" xs
    _ -> "raised"
  one shown l = match try do builtin.Loop.runOptional l with
    Right (Some v) -> shown v
    _ -> "none"
  [ nats (builtin.Loop.index f2),
    nats (builtin.Loop.scan mixZ mixA f2),
    one Float.toText (builtin.Loop.foldLeft 0.0 (a b -> b) (builtin.Loop.scan -1.0e300 Float.max ff)),
    nats (builtin.Loop.scanLeft 1 (a b -> a * 3 + b) f2),
    one Nat.toText (builtin.Loop.foldLeft 3 (a b -> a * 7 + b) f2),
    one Float.toText (builtin.Loop.reduce -1.0e300 Float.max ff),
    one Nat.toText (builtin.Loop.reduce 0 (+) f2),
    nats (builtin.Loop.takeThrough (x -> x Universal.>= 2) f2),
    one Nat.toText (builtin.Loop.foldLeft 3 (a b -> a * 7 + b) f3),
    nats (builtin.Loop.index f3),
    one Float.toText (builtin.Loop.reduce -0.0 (Float.+) (builtin.Loop.map (x -> Nat.toFloat x Float./ 3.0) f3)),
    nats (builtin.Loop.foldLeft 0 (a b -> a * 7 + b + 1) (builtin.Loop.flatten (builtin.Loop.flatten deeper)))
  ]

> flattenedTwice 9
> flattenedTwice 0
> flattenedTwice 1
> flattenedTwice 700
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + flattenedTwice : Nat -> [Text]

  Run `update` to apply these changes to your codebase.

    34 | > flattenedTwice 9
           ⧩
           [ " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28"
           , " 0 1 1 4 22 22 67 67 202 1012 1012 3037 3037 9112 9112 27337 136687 136687 410062 410062 1230187 6150937 6150937 18452812 18452812 55358437 55358437 166075312 830376562"
           , "0.6666666666666666"
           , " 3 10 30 91 275 825 2476 7428 22285 66857 200571 601714 1805142 5415427 16246281 48738844 146216534 438649602 1315948807 3947846421 11843539264 35530617794 106591853382 319775560147 959326680441 2877980041324 8633940123972 25901820371917 77705461115753"
           , "5256026323084081603"
           , "0.6666666666666666"
           , "22"
           , " 0 1 0 1 2"
           , "8735969101385092067"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59"
           , "15.999999999999998"
           , " 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624"
           ]

    35 | > flattenedTwice 0
           ⧩
           [ ""
           , ""
           , "0.0"
           , ""
           , "3"
           , "-1.0e300"
           , "0"
           , ""
           , "3"
           , ""
           , "-0.0"
           , ""
           ]

    36 | > flattenedTwice 1
           ⧩
           [ " 0 1 2 3 4"
           , " 0 1 1 4 22"
           , "0.6666666666666666"
           , " 3 10 30 91 275"
           , "50773"
           , "0.6666666666666666"
           , "4"
           , " 0 1 0 1 2"
           , "853342163"
           , " 0 1 2 3 4 5 6 7 8 9"
           , "2.6666666666666665"
           , " 52995624"
           ]

    37 | > flattenedTwice 700
           ⧩
           [ " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374 375 376 377 378 379 380 381 382 383 384 385 386 387 388 389 390 391 392 393 394 395 396 397 398 399 400 401 402 403 404 405 406 407 408 409 410 411 412 413 414 415 416 417 418 419 420 421 422 423 424 425 426 427 428 429 430 431 432 433 434 435 436 437 438 439 440 441 442 443 444 445 446 447 448 449 450 451 452 453 454 455 456 457 458 459 460 461 462 463 464 465 466 467 468 469 470 471 472 473 474 475 476 477 478 479 480 481 482 483 484 485 486 487 488 489 490 491 492 493 494 495 496 497 498 499 500 501 502 503 504 505 506 507 508 509 510 511 512 513 514 515 516 517 518 519 520 521 522 523 524 525 526 527 528 529 530 531 532 533 534 535 536 537 538 539 540 541 542 543 544 545 546 547 548 549 550 551 552 553 554 555 556 557 558 559 560 561 562 563 564 565 566 567 568 569 570 571 572 573 574 575 576 577 578 579 580 581 582 583 584 585 586 587 588 589 590 591 592 593 594 595 596 597 598 599 600 601 602 603 604 605 606 607 608 609 610 611 612 613 614 615 616 617 618 619 620 621 622 623 624 625 626 627 628 629 630 631 632 633 634 635 636 637 638 639 640 641 642 643 644 645 646 647 648 649 650 651 652 653 654 655 656 657 658 659 660 661 662 663 664 665 666 667 668 669 670 671 672 673 674 675 676 677 678 679 680 681 682 683 684 685 686 687 688 689 690 691 692 693 694 695 696 697 698 699 700 701 702 703 704 705 706 707 708 709 710 711 712 713 714 715 716 717 718 719 720 721 722 723 724 725 726 727 728 729 730 731 732 733 734 735 736 737 738 739 740 741 742 743 744 745 746 747 748 749 750 751 752 753 754 755 756 757 758 759 760 761 762 763 764 765 766 767 768 769 770 771 772 773 774 775 776 777 778 779 780 781 782 783 784 785 786 787 788 789 790 791 792 793 794 795 796 797 798 799 800 801 802 803 804 805 806 807 808 809 810 811 812 813 814 815 816 817 818 819 820 821 822 823 824 825 826 827 828 829 830 831 832 833 834 835 836 837 838 839 840 841 842 843 844 845 846 847 848 849 850 851 852 853 854 855 856 857 858 859 860 861 862 863 864 865 866 867 868 869 870 871 872 873 874 875 876 877 878 879 880 881 882 883 884 885 886 887 888 889 890 891 892 893 894 895 896 897 898 899 900 901 902 903 904 905 906 907 908 909 910 911 912 913 914 915 916 917 918 919 920 921 922 923 924 925 926 927 928 929 930 931 932 933 934 935 936 937 938 939 940 941 942 943 944 945 946 947 948 949 950 951 952 953 954 955 956 957 958 959 960 961 962 963 964 965 966 967 968 969 970 971 972 973 974 975 976 977 978 979 980 981 982 983 984 985 986 987 988 989 990 991 992 993 994 995 996 997 998 999 1000 1001 1002 1003 1004 1005 1006 1007 1008 1009 1010 1011 1012 1013 1014 1015 1016 1017 1018 1019 1020 1021 1022 1023 1024 1025 1026 1027 1028 1029 1030 1031 1032 1033 1034 1035 1036 1037 1038 1039 1040 1041 1042 1043 1044 1045 1046 1047 1048 1049 1050 1051 1052 1053 1054 1055 1056 1057 1058 1059 1060 1061 1062 1063 1064 1065 1066 1067 1068 1069 1070 1071 1072 1073 1074 1075 1076 1077 1078 1079 1080 1081 1082 1083 1084 1085 1086 1087 1088 1089 1090 1091 1092 1093 1094 1095 1096 1097 1098 1099 1100 1101 1102 1103 1104 1105 1106 1107 1108 1109 1110 1111 1112 1113 1114 1115 1116 1117 1118 1119 1120 1121 1122 1123 1124 1125 1126 1127 1128 1129 1130 1131 1132 1133 1134 1135 1136 1137 1138 1139 1140 1141 1142 1143 1144 1145 1146 1147 1148 1149 1150 1151 1152 1153 1154 1155 1156 1157 1158 1159 1160 1161 1162 1163 1164 1165 1166 1167 1168 1169 1170 1171 1172 1173 1174 1175 1176 1177 1178 1179 1180 1181 1182 1183 1184 1185 1186 1187 1188 1189 1190 1191 1192 1193 1194 1195 1196 1197 1198 1199 1200 1201 1202 1203 1204 1205 1206 1207 1208 1209 1210 1211 1212 1213 1214 1215 1216 1217 1218 1219 1220 1221 1222 1223 1224 1225 1226 1227 1228 1229 1230 1231 1232 1233 1234 1235 1236 1237 1238 1239 1240 1241 1242 1243 1244 1245 1246 1247 1248 1249 1250 1251 1252 1253 1254 1255 1256 1257 1258 1259 1260 1261 1262 1263 1264 1265 1266 1267 1268 1269 1270 1271 1272 1273 1274 1275 1276 1277 1278 1279 1280 1281 1282 1283 1284 1285 1286 1287 1288 1289 1290 1291 1292 1293 1294 1295 1296 1297 1298 1299 1300 1301 1302 1303 1304 1305 1306 1307 1308 1309 1310 1311 1312 1313 1314 1315 1316 1317 1318 1319 1320 1321 1322 1323 1324 1325 1326 1327 1328 1329 1330 1331 1332 1333 1334 1335 1336 1337 1338 1339 1340 1341 1342 1343 1344 1345 1346 1347 1348 1349 1350 1351 1352 1353 1354 1355 1356 1357 1358 1359 1360 1361 1362 1363 1364 1365 1366 1367 1368 1369 1370 1371 1372 1373 1374 1375 1376 1377 1378 1379 1380 1381 1382 1383 1384 1385 1386 1387 1388 1389 1390 1391 1392 1393 1394 1395 1396 1397 1398 1399 1400 1401 1402 1403 1404 1405 1406 1407 1408 1409 1410 1411 1412 1413 1414 1415 1416 1417 1418 1419 1420 1421 1422 1423 1424 1425 1426 1427 1428 1429 1430 1431 1432 1433 1434 1435 1436 1437 1438 1439 1440 1441 1442 1443 1444 1445 1446 1447 1448 1449 1450 1451 1452 1453 1454 1455 1456 1457 1458 1459 1460 1461 1462 1463 1464 1465 1466 1467 1468 1469 1470 1471 1472 1473 1474 1475 1476 1477 1478 1479 1480 1481 1482 1483 1484 1485 1486 1487 1488 1489 1490 1491 1492 1493 1494 1495 1496 1497 1498 1499 1500 1501 1502 1503 1504 1505 1506 1507 1508 1509 1510 1511 1512 1513 1514 1515 1516 1517 1518 1519 1520 1521 1522 1523 1524 1525 1526 1527 1528 1529 1530 1531 1532 1533 1534 1535 1536 1537 1538 1539 1540 1541 1542 1543 1544 1545 1546 1547 1548 1549 1550 1551 1552 1553 1554 1555 1556 1557 1558 1559 1560 1561 1562 1563 1564 1565 1566 1567 1568 1569 1570 1571 1572 1573 1574 1575 1576 1577 1578 1579 1580 1581 1582 1583 1584 1585 1586 1587 1588 1589 1590 1591 1592 1593 1594 1595 1596 1597 1598 1599 1600 1601 1602 1603 1604 1605 1606 1607 1608 1609 1610 1611 1612 1613 1614 1615 1616 1617 1618 1619 1620 1621 1622 1623 1624 1625 1626 1627 1628 1629 1630 1631 1632 1633 1634 1635 1636 1637 1638 1639 1640 1641 1642 1643 1644 1645 1646 1647 1648 1649 1650 1651 1652 1653 1654 1655 1656 1657 1658 1659 1660 1661 1662 1663 1664 1665 1666 1667 1668 1669 1670 1671 1672 1673 1674 1675 1676 1677 1678 1679 1680 1681 1682 1683 1684 1685 1686 1687 1688 1689 1690 1691 1692 1693 1694 1695 1696 1697 1698 1699 1700 1701 1702 1703 1704 1705 1706 1707 1708 1709 1710 1711 1712 1713 1714 1715 1716 1717 1718 1719 1720 1721 1722 1723 1724 1725 1726 1727 1728 1729 1730 1731 1732 1733 1734 1735 1736 1737 1738 1739 1740 1741 1742 1743 1744 1745 1746 1747 1748 1749 1750 1751 1752 1753 1754 1755 1756 1757 1758 1759 1760 1761 1762 1763 1764 1765 1766 1767 1768 1769 1770 1771 1772 1773 1774 1775 1776 1777 1778 1779 1780 1781 1782 1783 1784 1785 1786 1787 1788 1789 1790 1791 1792 1793 1794 1795 1796 1797 1798 1799 1800 1801 1802 1803 1804 1805 1806 1807 1808 1809 1810 1811 1812 1813 1814 1815 1816 1817 1818 1819 1820 1821 1822 1823 1824 1825 1826 1827 1828 1829 1830 1831 1832 1833 1834 1835 1836 1837 1838 1839 1840 1841 1842 1843 1844 1845 1846 1847 1848 1849 1850 1851 1852 1853 1854 1855 1856 1857 1858 1859 1860 1861 1862 1863 1864 1865 1866 1867 1868 1869 1870 1871 1872 1873 1874 1875 1876 1877 1878 1879 1880 1881 1882 1883 1884 1885 1886 1887 1888 1889 1890 1891 1892 1893 1894 1895 1896 1897 1898 1899 1900 1901 1902 1903 1904 1905 1906 1907 1908 1909 1910 1911 1912 1913 1914 1915 1916 1917 1918 1919 1920 1921 1922 1923 1924 1925 1926 1927 1928 1929 1930 1931 1932 1933 1934 1935 1936 1937 1938 1939 1940 1941 1942 1943 1944 1945 1946 1947 1948 1949 1950 1951 1952 1953 1954 1955 1956 1957 1958 1959 1960 1961 1962 1963 1964 1965 1966 1967 1968 1969 1970 1971 1972 1973 1974 1975 1976 1977 1978 1979 1980 1981 1982 1983 1984 1985 1986 1987 1988 1989 1990 1991 1992 1993 1994 1995 1996 1997 1998 1999 2000 2001 2002 2003 2004 2005 2006 2007 2008 2009 2010 2011 2012 2013 2014 2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 2025 2026 2027 2028 2029 2030 2031 2032 2033 2034 2035 2036 2037 2038 2039 2040 2041 2042 2043 2044 2045 2046 2047 2048 2049 2050 2051 2052 2053 2054 2055 2056 2057 2058 2059 2060 2061 2062 2063 2064 2065 2066 2067 2068 2069 2070 2071 2072 2073 2074 2075 2076 2077 2078 2079 2080 2081 2082 2083 2084 2085 2086 2087 2088 2089 2090 2091 2092 2093 2094 2095 2096 2097 2098 2099"
           , " 0 1 1 4 22 22 67 67 202 1012 1012 3037 3037 9112 9112 27337 136687 136687 410062 410062 1230187 6150937 6150937 18452812 18452812 55358437 55358437 166075312 830376562 830376562 2491129687 2491129687 3178421766 3007206944 3007206944 431686241 431686241 1295058724 1295058724 3885176173 2246011683 2246011683 2443067754 2443067754 3034235967 2286277949 2286277949 2563866552 2563866552 3396632361 3396632361 1599962492 3704845166 3704845166 2524600907 2524600907 3278835426 3509275244 3509275244 1937891141 1937891141 1518706128 1518706128 261151089 1305755447 1305755447 3917266342 3917266342 3161864435 2924420289 2924420289 183326276 183326276 549978829 549978829 1649936488 3954715146 3954715146 3274210847 3274210847 1232697950 1868522456 1868522456 1310600073 1310600073 3931800220 3931800220 3205466069 3142428459 3142428459 837350786 837350786 2512052359 3970327205 3970327205 3321047024 3321047024 1373206481 1373206481 4119619444 3418228038 3418228038 1664749523 1664749523 699281274 3496406372 3496406372 1899284525 1899284525 1402886280 1402886280 4208658841 3863425023 3863425023 3000340478 3000340478 411086843 2055434217 2055434217 1871335356 1871335356 1319038773 1319038773 3957116320 2605712418 2605712418 3522169959 3522169959 1976575286 1292941840 1292941840 3878825521 3878825521 3046541972 3046541972 549691325 2748456627 2748456627 3950402586 3950402586 3261273167 3421463949 3421463949 1674457256 1674457256 728404473 728404473 2185213420 2336132510 2336132510 2713430235 2713430235 3845323410 2046747868 2046747868 1845276309 1845276309 1240861632 1240861632 3722584897 1433055303 1433055303 4198614 4198614 12595843 62979217 62979217 188937652 188937652 566812957 566812957 1700438872 4207227066 4207227066 4031746607 4031746607 3505305230 346656968 346656968 1039970905 1039970905 3119912716 3119912716 769803557 3849017787 3849017787 2957118770 2957118770 281421719 1407108597 1407108597 4221325792 4221325792 4074042785 4074042785 3632193764 981099638 981099638 2943298915 2943298915 239962154 1199810772 1199810772 3599432317 3599432317 2208362360 2208362360 2330119785 3060664335 3060664335 592058414 592058414 1776175243 290941625 290941625 872824876 872824876 2618474629 2618474629 3560456592 622413778 622413778 1867241335 1867241335 1306756710 2238816256 2238816256 2421481473 2421481473 2969477124 2969477124 318496781 1592483907 1592483907 482484426 482484426 1447453279 2942299101 2942299101 236962712 236962712 710888137 710888137 2132664412 2073387470 2073387470 1925195115 1925195115 1480618050 3108122956 3108122956 734434277 734434277 2203302832 2203302832 2314941201 2984771415 2984771415 364379654 364379654 1093138963 1170727521 1170727521 3512182564 3512182564 1946613101 1946613101 1544872008 3429392746 3429392746 1698243647 1698243647 799763646 3998818232 3998818232 3406520105 3406520105 1629625724 1629625724 593909877 2969549387 2969549387 318713570 318713570 956140711 485736261 485736261 1457208784 1457208784 76659057 76659057 229977172 1149885862 1149885862 3449657587 3449657587 1759038170 205256260 205256260 615768781 615768781 1847306344 1847306344 1246951737 1939791391 1939791391 1524406878 1524406878 278253339 1391266697 1391266697 4173800092 4173800092 3931465685 3931465685 3204462464 3137410434 3137410434 822296711 822296711 2466890134 3744516080 3744516080 2643613649 2643613649 3635873652 3635873652 2317686365 2998497235 2998497235 405557114 405557114 1216671343 1788389421 1788389421 1070200968 1070200968 3210602905 3210602905 1041874124 914403326 914403326 2743209979 2743209979 3934662642 2493444028 2493444028 3185364789 3185364789 966159776 966159776 2898479329 1607494759 1607494759 527516982 527516982 1582550947 3617787441 3617787441 2263427732 2263427732 2495315901 2495315901 3190980408 3070000154 3070000154 620065871 620065871 1860197614 711053480 711053480 2133160441 2133160441 2104514028 2104514028 2018574789 1502939355 1502939355 213850770 213850770 641552311 3207761557 3207761557 1033350080 1033350080 3100050241 3100050241 710216132 3551080662 3551080662 2063307395 2063307395 1894954890 884839860 884839860 2654519581 2654519581 3668591448 3668591448 2415839753 3489264175 3489264175 1877857934 1877857934 1338606507 2398065241 2398065241 2899228428 2899228428 107750693 107750693 323252080 1616260402 1616260402 553813911 553813911 1661441734 4012241376 4012241376 3446789537 3446789537 1750434020 1750434020 956334765 486706531 486706531 1460119594 1460119594 85391487 426957437 426957437 1280872312 1280872312 3842616937 3842616937 2937916220 1804679214 1804679214 1119070347 1119070347 3357211042 3901153324 3901153324 3113525381 3113525381 750641552 750641552 2251924657 2669688695 2669688695 3714098790 3714098790 2552361779 4171874305 4171874305 3925688324 3925688324 3187130381 3187130381 971456552 562315466 562315466 1686946399 1686946399 765871902 3829359512 3829359512 2898143945 2898143945 104497244 104497244 313491733 1567458667 1567458667 407408706 407408706 1222226119 1816163301 1816163301 1153522608 1153522608 3460567825 3460567825 1791768884 368909830 368909830 1106729491 1106729491 3320188474 3716040484 3716040484 2558186861 2558186861 3379593288 3379593288 1548845273 3449259071 3449259071 1757842622 1757842622 978560571 597835561 597835561 1793506684 1793506684 1085552757 1085552757 3256658272 3398389474 3398389474 1605233831 1605233831 520734198 2603670992 2603670992 3516045681 3516045681 1958202452 1958202452 1579640061 3603233011 3603233011 2219764442 2219764442 2364326031 3231695565 3231695565 1105152104 1105152104 3315456313 3315456313 1356434348 2487204446 2487204446 3166646043 3166646043 910003538 255050396 255050396 765151189 765151189 2295453568 2295453568 2591393409 72065159 72065159 216195478 216195478 648586435 3242932177 3242932177 1138861940 1138861940 3416585821 3416585821 1659822872 4004147066 4004147066 3422506607 3422506607 1677585230 4092958856 4092958856 3688941977 3688941977 2476891340 2476891340 3135706725 2793631739 2793631739 4085927922 4085927922 3667849175 1159376693 1159376693 3478130080 3478130080 1844455649 1844455649 1238399652 1897030966 1897030966 1396125603 1396125603 4188376810 3762014868 3762014868 2696110013 2696110013 3793362744 3793362744 2790153641 1065866319 1065866319 3197598958 3197598958 1002862283 719344121 719344121 2158032364 2158032364 2179129797 2179129797 2242422096 2622175890 2622175890 3571560375 3571560375 2124746534 2033798080 2033798080 1806426945 1806426945 1124313540 1124313540 3372940621 3979801219 3979801219 3349469066 3349469066 1458472607 2997395741 2997395741 402252632 402252632 1206757897 1206757897 3620273692 921499278 921499278 2764497835 2764497835 3998526210 2812761868 2812761868 4143318309 4143318309 3840020336 3840020336 2930126417 1765730199 1765730199 1002223302 1002223302 3006669907 2148447649 2148447649 2150375652 2150375652 2156159661 2156159661 2173511688 2277623850 2277623850 2537904255 2537904255 3318745470 3708825464 3708825464 2536541801 2536541801 3314658108 3314658108 1354039733 2475231371 2475231371 3130726818 3130726818 802245863 4011229317 4011229317 3443753360 3443753360 1741325489 1741325489 929009172 350078566 350078566 1050235699 1050235699 3150707098 2868633604 2868633604 15966221 15966221 47898664 47898664 143695993 718479967 718479967 2155439902 2155439902 2171352411 2266827465 2266827465 2505515100 2505515100 3221578005 3221578005 1074799424 1079029826 1079029826 3237089479 3237089479 1121333846 1311701936 1311701936 3935105809 3935105809 3215382836 3215382836 1056213917 986102291 986102291 2958306874 2958306874 284986031 1424930157 1424930157 4274790472 4274790472 4234436825 4234436825 4113375884 3387010238 3387010238 1571096123 1571096123 418321074 2091605372 2091605372 1979848821 1979848821 1644579168 1644579168 638770209 3193851047 3193851047 991618550 991618550 2974855651 1989376369 1989376369 1673161812 1673161812 724518141 724518141 2173554424 2277837530 2277837530 2538545295 2538545295 3320668590 3718441064 3718441064 2565388601 2565388601 3401198508 3401198508 1613660933 3773337371 3773337371 2730077522 2730077522 3895265271 2296457173 2296457173 2594404224 2594404224 3488245377 3488245377 1874801540 784073110 784073110 2352219331 2352219331 2761690698 923551604 923551604 2770654813 2770654813 4016997144 4016997144 3461056841 125415023 125415023 376245070 376245070 1128735211 1348708761 1348708761 4046126284 4046126284 3548444261 3548444261 2055398192 1687056370 1687056370 766201815 766201815 2298605446 2903092640 2903092640 119343329 119343329 358029988 358029988 1074089965 1075482531 1075482531 3226447594 3226447594 1089408191 1152073661 1152073661 3456220984 3456220984 1778728361 1778728361 1041217788 911121646 911121646 2733364939 2733364939 3905127522 2345768428 2345768428 2742337989 2742337989 3932046672 3932046672 3206205425 3146125239 3146125239 848441126 848441126 2545323379 4136682305 4136682305 3820112324 3820112324 2870402381 2870402381 21272552 106362762 106362762 319088287 319088287 957264862 491357016 491357016 1474071049 1474071049 127245852 127245852 381737557 1908687787 1908687787 1431096066 1431096066 4293288199 4286571813 4286571813 4269780848 4269780848 4219407953 4219407953 4068289268 3161577158 3161577158 894796883 894796883 2684390650 537051364 537051364 1611154093 1611154093 538494984 538494984 1615484953 3782457471 3782457471 2757437822 2757437822 3977346171 2706861673 2706861673 3825617724 3825617724 2886918581 2886918581 70821152 354105762 354105762 1062317287 1062317287 3186951862 3049857424 3049857424 559637681 559637681 1678913044 1678913044 741771837 3708859187 3708859187 2536642970 2536642970 3314961615 3689906189 3689906189 2479783976 2479783976 3144384633 3144384633 843219308 4216096542 4216096542 4058355035 4058355035 3585130514 745783388 745783388 2237350165 2237350165 2417083200 2417083200 2956282305 1896509639 1896509639 1394561622 1394561622 4183684867 3738555153 3738555153 2625730868 2625730868 3582225309 3582225309 2156741336 2193772090 2193772090 2286348975 2286348975 2564079630 4230463560 4230463560 4101456089 4101456089 3714433676 3714433676 2553366437 4176897595 4176897595 3940758194 3940758194 3232339991 3276798069 3276798069 1240459616 1240459616 3721378849 3721378849 2574201956 4281075190 4281075190 4253290979 4253290979 4169938346 3669822548 3669822548 2419533053 2419533053 2963631864 2963631864 300961001 1504805007 1504805007 219447726 219447726 658343179 3291715897 3291715897 1285213100 1285213100 3855639301 3855639301 2976983312 2000014674 2000014674 1705076727 1705076727 820262886 4101314432 4101314432 3714008705 3714008705 2552091524 2552091524 3361307277 3921634499 3921634499 3174968906 3174968906 934972127 379893341 379893341 1139680024 1139680024 3419040073 3419040073 1667185628 4040960846 4040960846 3532947947 3532947947 2008909250 1454611660 1454611660 68867685 68867685 206603056 206603056 619809169 3099045847 3099045847 707202950 707202950 2121608851 2018109665 2018109665 1759361700 1759361700 983117805 983117805 2949353416 1861865194 1861865194 1290628287 1290628287 3871884862 2179555128 2179555128 2243698089 2243698089 2436126972 2436126972 3013413621 2182166219 2182166219 2251531362 2251531362 2459626791 3708199365 3708199365 2534663504 2534663504 3309023217 3309023217 1337135060 2390708006 2390708006 2877156723 2877156723 41535578 207677892 207677892 623033677 623033677 1869101032 1869101032 1312335801 2266711711 2266711711 2505167838 2505167838 3220536219 3217779209 3217779209 1063403036 1063403036 3190209109 3190209109 980692736 608496386 608496386 1825489159 1825489159 1181500182 1612533616 1612533616 542633553 542633553 1627900660 1627900660 588734685 2943673427 2943673427 241085690 241085690 723257071 3616285357 3616285357 2258921480 2258921480 2481797145 2481797145 3150424140 2867218814 2867218814 11721851 11721851 35165554 175827772 175827772 527483317 527483317 1582449952 1582449952 452382561 2261912807 2261912807 2490771126 2490771126 3177346083 3001828529 3001828529 415550996 415550996 1246652989 1246652989 3739958968 1519925658 1519925658 264809679 264809679 794429038 3972145192 3972145192 3326500985 3326500985 1389568364 1389568364 4168705093 3663656283 3663656283 2401034258 2401034258 2908135479 1655775509 1655775509 672359232 672359232 2017077697 2017077697 1756265796 191394390 191394390 574183171 574183171 1722549514 22812980 22812980 68438941 68438941 205316824 205316824 615950473 3079752367 3079752367 649322510 649322510 1947967531 1149903065 1149903065 3449709196 3449709196 1759192997 1759192997 982611696 618091186 618091186 1854273559 1854273559 1267853382 2044299616 2044299616 1837931553 1837931553 1218827364 1218827364 3656482093 1102541283 1102541283 3307623850 3307623850 1332936959 2369717501 2369717501 2814185208 2814185208 4147588329 4147588329 3852830396 2084282798 2084282798 1957881099 1957881099 1578676002 3598412716 3598412716 2205303557 2205303557 2320943376 2320943376 2667862833 454412279 454412279 1363236838 1363236838 4089710515 3268683393 3268683393 1216115588 1216115588 3648346765 3648346765 2355105704 3185593930 3185593930 966847199 966847199 2900541598 1617806104 1617806104 558451017 558451017 1675353052 1675353052 731091861 3655459307 3655459307 2376443330 2376443330 2834362695 1286911589 1286911589 3860734768 3860734768 2992269713 2992269713 386874548 1934372742 1934372742 1508150931 1508150931 229485498 1147427492 1147427492 3442282477 3442282477 1736912840 1736912840 915771225 283888831 283888831 851666494 851666494 2554999483 4185062825 4185062825 3965253884 3965253884 3305827061 3305827061 1327546592 2342765666 2342765666 2733329703 2733329703 3905021814 2345239888 2345239888 2740752369 2740752369 3927289812 3927289812 3191934845 3074772339 3074772339 634382426 634382426 1903147279 925801805 925801805 2777405416 2777405416 4037248953 4037248953 3521812268 429192158 429192158 1287576475 1287576475 3862729426 2133777948 2133777948 2106366549 2106366549 2024132352 2024132352 1777429761 297214215 297214215 891642646 891642646 2674927939 489737809 489737809 1469213428 1469213428 112672989 112672989 338018968 1690094842 1690094842 775317231 775317231 2325951694 3039823880 3039823880 529537049 529537049 1588611148 1588611148 470866149 2354330747 2354330747 2768024946 2768024946 4009107543 2865668533 2865668533 7071008 7071008 21213025 21213025 63639076 318195382 318195382 954586147 954586147 2863758442 1433890324 1433890324 6703677 6703677 20111032 20111032 60333097 301665487 301665487 904996462 904996462 2714989387 690045049 690045049 2070135148 2070135148 1915438149 1915438149 1451347152 2961768466 2961768466 295370807 295370807 886112422 135594816 135594816 406784449 406784449 1220353348 1220353348 3661060045 1125431043 1125431043 3376293130 3376293130 1538944799 3399756701 3399756701 1609335512 1609335512 533039241 533039241 1599117724 3700621326 3700621326 2511929387 2511929387 3240820866 3319202444 3319202444 1367672741 1367672741 4103018224 4103018224 3719120081 1415731223 1415731223 4247193670 4247193670 4151646419 3578362913 3578362913 2145154148 2145154148 2140495149 2140495149 2126518152 2042656170 2042656170 1833001215 1833001215 1204036350 1725214456 1725214456 880676073 880676073 2642028220 2642028220 3631117365 975717643 975717643 2927152930 2927152930 191524199 957620997 957620997 2872862992 2872862992 28654385 28654385 85963156 429815782 429815782 1289447347 1289447347 3868342042 2161841028 2161841028 2190555789 2190555789 2276700072 2276700072 2535132921 4085730015 4085730015 3667255454 3667255454 2411831771 3469224265 3469224265 1817738204 1817738204 1158247317 1158247317 3474741952 193840578 193840578 581521735 581521735 1744565206 132891440 132891440 398674321 398674321 1196022964 1196022964 3588068893 760475283 760475283 2281425850 2281425850 2549310255 4156616685 4156616685 3879915464 3879915464 3049811801 3049811801 559500812 2797504062 2797504062 4097544891 4097544891 3702700082 1333631228 1333631228 4000893685 4000893685 3412746464 3412746464 1648304801 3946556711 3946556711 3249735542 3249735542 1159272035 1501392881 1501392881 209211348 209211348 627634045 627634045 1882902136 824576090 824576090 2473728271 2473728271 3126217518 2746185704 2746185704 3943589817 3943589817 3240834860 3240834860 1132569989 1367882651 1367882651 4103647954 4103647954 3721009271 1425177173 1425177173 4275531520 4275531520 4236659969 4236659969 4120045316 3420357398 3420357398 1671137603 1671137603 718445514 3592227572 3592227572 2186748125 2186748125 2265277080 2265277080 2500863945 3914385135 3914385135 3153220814 3153220814 869727851 53671961 53671961 161015884 161015884 483047653 483047653 1449142960 2950747506 2950747506 262307927 262307927 786923782 3934618912 3934618912 3213922145 3213922145 1051831844 1051831844 3155495533 2892575779 2892575779 87792746 87792746 263378239 1316891197 1316891197 3950673592 3950673592 3262086185 3262086185 1196323964 1686652526 1686652526 764990283 764990283 2294970850 2884919660 2884919660 64824389 64824389 194473168 194473168 583419505 2917097527 2917097527 161357990 161357990 484073971 2420369857 2420369857 2966142276 2966142276 308492237 308492237 925476712 332416266 332416266 997248799 997248799 2991746398 2073830104 2073830104 1926523017 1926523017 1484601756 1484601756 158837973 794189867 794189867 2382569602 2382569602 2852741511 1378805669 1378805669 4136417008 4136417008 3819316433 3819316433 2868014708 1455171654 1455171654 70547667 70547667 211643002 1058215012 1058215012 3174645037 3174645037 934000520 934000520 2802001561 1125105919 1125105919 3375317758 3375317758 1536018683 3385126121 3385126121 1565443772 1565443772 401364021 401364021 1204092064 1725493026 1725493026 881511783 881511783 2644535350 337774864 337774864 1013324593 1013324593 3039973780 3039973780 529986749 2649933747 2649933747 3654833946 3654833946 2374567247 3282901645 3282901645 1258770344 1258770344 3776311033 3776311033 2738998508 810090654 810090654 2430271963 2430271963 2995848594 2094341084 2094341084 1988055957 1988055957 1669200576 1669200576 712634433 3563172167 3563172167 2099581910 2099581910 2003778435 1428957585 1428957585 4286872756 4286872756 4270683677 4270683677 4222116440 3930713018 3930713018 3202204463 3202204463 1016678798 788426696 788426696 2365280089 2365280089 2800872972 2800872972 4107651621 3358388923 3358388923 1485232178 1485232178 160729239 803646197 803646197 2410938592 2410938592 2937848481 2937848481 223610852 1118054262 1118054262 3354162787 3354162787 1472553770 3067801556 3067801556 613470077 613470077 1840410232 1840410232 1226263401 1836349711 1836349711 1214081838 1214081838 3642245515 1031358393 1031358393 3094075180 3094075180 692290949 692290949 2076872848 1794429650 1794429650 1088321655 1088321655 3264964966 3439922944 3439922944 1729834241 1729834241 894535428 894535428 2683606285 533129539 533129539 1599388618 1599388618 503198559 2515992797 2515992797 3253011096 3253011096 1169098697 1169098697 3507296092 356611278 356611278 1069833835 1069833835 3209501506 3162605644 3162605644 897882341 897882341 2693647024 2693647024 3785973777 1749999703 1749999703 955031814 955031814 2865095443 1440575329 1440575329 26758692 26758692 80276077 80276077 240828232 1204141162 1204141162 3612423487 3612423487 2247335870 2646744760 2646744760 3645266985 3645266985 2345866364 2345866364 2742631797 828257099 828257099 2484771298 2484771298 3159346599 2911831109 2911831109 145558736 145558736 436676209 436676209 1310028628 2255175846 2255175846 2470560243 2470560243 3116713434 2698665284 2698665284 3801028557 3801028557 2813151080 2813151080 4144485945 3542560543 3542560543 2037747038 2037747038 1818273819 501434505 501434505 1504303516 1504303516 217943253 217943253 653829760 3269148802 3269148802 1217511815 1217511815 3652535446 1082808048 1082808048 3248424145 3248424145 1155337844 1155337844 3466013533 150198483 150198483 450595450 450595450 1351786351 2463964461 2463964461 3096926088 3096926088 700843673 700843673 2102531020 1922720510 1922720510 1473194235 1473194235 124615410 623077052 623077052 1869231157 1869231157 1312726176 1312726176 3938178529 2511023463 2511023463 3238103094 3238103094 1124374691 1326906161 1326906161 3980718484 3980718484 3352220861 3352220861 1466727992 3038672666 3038672666 526083407 526083407 1578250222 3596283816 3596283816 2198916857 2198916857 2301783276 2301783276 2610382533 167010779 167010779 501032338 501032338 1503097015 3220517781 3220517781 1071618752 1071618752 3214856257 3214856257 1054634180 978203606 978203606 2934610819 2934610819 213897866 1069489332 1069489332 3208467997 3208467997 1035469400 1035469400 3106408201 2647139119 2647139119 3646450062 3646450062 2349415595 3157143385 3157143385 881495564 881495564 2644486693 2644486693 3638492784 1012594738 1012594738 3037784215 3037784215 523418054 2617090272 2617090272 3556303521 3556303521 2078975972 2078975972 1941960621 1119868515 1119868515 3359605546 3359605546 1488882047 3149442941 3149442941 858394232 858394232 2575182697 2575182697 3430580796 4268002094 4268002094 4214071691 4214071691 4052280482 3081533228 3081533228 654665093 654665093 1963995280 1963995280 1597018545 3690125431 3690125431 2480441702 2480441702 3146357811 2846887169 2846887169 4245694212 4245694212 4147148045 4147148045 3851509544 2077678538 2077678538 1938068319 1938068319 1519237662 3301221016 3301221016 1313728457 1313728457 3941185372 3941185372 3233621525 3283205739 3283205739 1259682626 1259682626 3779047879 1715370213 1715370213 851143344 851143344 2553430033 2553430033 3365322804 3941712134 3941712134 3235201811 3235201811 1115670842 1283386916 1283386916 3850160749 3850160749 2960547656 2960547656 291708377 1458541887 1458541887 80658366 80658366 241975099 1209875497 1209875497 3629626492 3629626492 2298944885 2298944885 2601867360 124434914 124434914 373304743 373304743 1119914230 1304603856 1304603856 3913811569 3913811569 3151500116 3151500116 864565757 27861491 27861491 83584474 83584474 250753423 1253767117 1253767117 3761301352 3761301352 2693969465 2693969465 3786941100 1754836318 1754836318 969541659 969541659 2908624978 1658223004 1658223004 679701717 679701717 2039105152 2039105152 1822348161 521806215 521806215 1565418646 1565418646 401288643 2006443217 2006443217 1724362356 1724362356 878119773 878119773 2634359320 286894714 286894714 860684143 860684143 2582052430 25360264 25360264 76080793"
           , "0.6666666666666666"
           , " 3 10 30 91 275 825 2476 7428 22285 66857 200571 601714 1805142 5415427 16246281 48738844 146216534 438649602 1315948807 3947846421 11843539264 35530617794 106591853382 319775560147 959326680441 2877980041324 8633940123972 25901820371917 77705461115753 233116383347259 699349150041778 2098047450125334 6294142350376003 18882427051128011 56647281153384033 169941843460152100 509825530380456300 1529476591141368901 4588429773424106703 13765289320272320110 4402379813397857100 13207139440193571300 2727930173161610669 8183790519484832007 6104627484744944406 18313882454234833220 18048159215285396428 17250989498437086053 14859480347892154927 7684952896257361550 4608114615062533034 13824343845187599103 4579543388143694079 13738630164431082237 4322402345874143480 12967207037622430440 2008132965448188089 6024398896344564269 18073196689033692807 17326101919681975190 15084817611626822338 8360964687461363783 6636149988674539733 1461705892314067584 4385117676942202754 13155353030826608262 2572570945060721555 7717712835182164665 4706394431836942380 14119183295510827142 5464061739113378194 16392185217340134583 12283067504601300517 18402458440094349936 18313887172863946576 18048173371172736497 17251031966099106261 14859607750878215551 7685335105215543422 4609261241937078650 13827783725811235951 4589863030014604623 13769589090043813869 4415279122712338376 13245837368137015128 2844023956991942153 8532071870975826459 7149471539217927762 3001670543944231672 9005011631832695016 8568290821788533433 7258128391656048683 3327641101258594434 9982923303775783304 11502025837617798296 16059333439143843273 11284512170012426587 15406792436327728146 9326889161564081206 9533923410982692003 10155026159238524395 12018334404006021569 17608259138308513092 15931289267506436044 10900379655100204901 14254394891591063089 5869696527354086035 17609089582062258106 15933780598767671086 10907853648883910027 14276816872942178465 5936962471407432164 17810887414222296494 16539174095247786250 12724034138324255519 1278614267553663325 3835842802660989976 11507528407982969930 16075841150239358174 11334035303298971291 15555361836187362257 9772597361142983540 10871048009719399004 14166399955448645397 5605711718926832961 16817135156780498883 13557917322922393418 3780263821348077022 11340791464044231067 15575630318423141587 9833402807850321529 11053464349841412972 14713648975814687300 7247458780024958669 3295632266365324391 9886896799095973174 11213946323578367908 15195094897025552108 8691796543657553093 7628645557263107663 4439192598079771374 13317577794239314124 3059245235298839140 9177735705896517421 9086463043980000647 8812645058230450326 7991191100981799362 5526829229235846471 16580487687707539415 12847974915703515013 1650436599691441808 4951309799074325424 14853929397222976273 7668300044249825589 4558156059039925151 13674468177119775454 4129916383940223130 12389749151820669391 275759308042904941 827277924128714824 2481833772386144474 7445501317158433422 3889759877765748651 11669279633297245953 16561094826182186244 12789796331127455502 1475900845963263274 4427702537889789823 13283107613669369469 2955834693589005176 8867504080767015528 8155768168591494969 6020560432064933293 18061681296194799879 17291555741165296406 14981179076076785986 8050049080811254727 5703403168724212567 17110209506172637701 14437140371098809872 6417932965877326384 807054823922427537 2421164471767282611 7263493415301847834 3343736172195991888 10031208516587975664 11646881476054375377 16493900354453574515 12588212915941620314 871150600405757712 2613451801217273136 7840355403651819409 5074322137245906611 15222966411737719834 8775411087794056270 7879489189672617195 5191723495308299971 15575170485924899913 9832023310355596508 11049325857357237908 14701233498362162109 7210212347667383097 3183892969292597675 9551678907877793026 10208292649923827462 12178133876061930771 18087657554476240697 17369484516009618860 15214965400609753350 8751408054410156818 7807480089520918839 4975696194853204901 14927088584559614704 7887777606259740882 5216588745069671030 15649766235209013091 10055810558207936041 11720687600914256508 16715318729033217908 13252468039680550493 2863915971622548249 8591747914867644747 7328499670893382626 3538754938970596262 10616264816911788787 13402050377025814747 3312662983658341009 9937988950975023028 11367222779215517468 15654924263937000789 10071284644391899135 11767109859466145790 16854585504688885756 13670268366647554036 4117316952523558877 12351950857570676631 162364425292926662 487093275878779988 1461279827636339964 4383839482909019893 13151518448727059679 2561067198762075806 7683201596286227418 4602860715149130639 13808582145447391919 4532258288923072525 13596774866769217576 3896836452888549496 11690509358665648489 16624784002287393853 12980863859443078327 2049103430910131750 6147310292730395250 18441930878191185751 18432304487154454021 18403425314044258832 18316787794713673266 18056875236721916566 17277137562746646467 14937924540820836169 7920285475043405276 5314112351420664214 15942337054261992642 10933523015366874695 14353824972391072469 6167986769754114176 57216235552790912 171648706658372737 514946119975118213 1544838359925354639 4634515079776063918 13903545239328191754 4817147570565472031 14451442711696416095 6460839987670145053 935775889300883544 2807327667902650632 8421983003707951897 6819204937414304075 2010870738533360610 6032612215600081832 18097836646800245496 17400021792981633257 15306577231525796539 9026243547158286386 8631986567765307544 7449215629586371016 3900902815049561433 11702708445148684299 16661381261736501282 13090655637790400614 2378478765952098611 7135436297856295835 2959564819859335889 8878694459578007668 8189339305024471388 6121273841363862549 18363821524091587649 18197976424855659715 17700441127147875914 16207835234024524510 11730017554654470299 16743308590253859281 13336437623342474612 3115824722608320606 9347474167824961818 9595678429765333839 10340291215586449901 12574129573049798088 828900571730291034 2486701715190873102 7460105145572619307 3933571363008306305 11800714089024918916 16955398193365205132 13972706432676512165 5024631150610433265 15073893451831299795 8328192208074796154 6537832550514836846 1166753577834958923 3500260733504876771 10500782200514630313 13055602527834339324 2273319436083914740 6819958308251744221 2013130851045681047 6039392553137043142 18118177659411129428 17461044830814285052 15489646345023751925 9575450887652152543 10279608589246906014 12392081694031166428 282756934674396052 848270804023188157 2544812412069564471 7634437236208693414 4456567634916528626 13369702904749585879 3215620566829654407 9646861700488963221 10493841027757338048 13034779009562462528 2210848881268284353 6632546643804853061 1450895857705007567 4352687573115022702 13058062719345068106 2280700010616101087 6842100031848303261 2079556021835358168 6238668065506074506 269260122808671902 807780368426015707 2423341105278047121 7270023315834141364 3363325873792872478 10089977621378617434 11823188790426300687 17022822297569350445 14174978745288948104 5631448088447741080 16894344265343223241 13789544648610566493 4475145798412596247 13425437395237788742 3382824038294262994 10148472114882788983 11998672270938815335 17549272739106894389 15754330069901579936 10369502062285636576 12661762113147358113 1091798192022971107 3275394576068913322 9826183728206739968 11031807110910668288 14648677259022453249 7052543629648256515 2710886815235217930 8132660445705653792 5951237263407409760 17853711790222229281 16667647223247584611 13109453522323650602 2434872419551848574 7304617258655545723 3467107702257085555 10401323106771256665 12757225246604218380 1378187592393551908 4134562777180655725 12403688331541967177 317576847206798299 952730541620394898 2858191624861184694 8574574874583554083 7276980550041110633 3384197576413780284 10152592729241340854 12011034114014470946 17586358268333861223 15865586657582480437 10703271825328338080 13663071402275462626 4095726059407284646 12287178178221853939 18414790460956010201 18350883235448927372 18159161558927678884 17583996529363933421 15858501440672697033 10682016174598987867 13599304450087411986 3904425202843132726 11713275608529398179 16693082751878642923 13185760108216825537 2663792177231373380 7991376531694120140 5527385521372808805 16582156564118426415 12852981544936176014 1665456487389424812 4996369462168274436 14989108386504823309 8073837012095366695 5774766962576548470 17324300887729645412 15079414515769833004 8344755399890395781 6587522125961635727 1315822304175355566 3947466912526066698 11842400737578200095 17080458139025048671 14347886269656042781 6150170661549025112 3767910937523720 11303732812571161 33911198437713485 101733595313140455 305200785939421366 915602357818264098 2746807073454792295 8240421220364376885 6274519587383579040 376814688441185506 1130444065323556518 3391332195970669555 10173996587912008665 12075245690026474380 17778992996369871526 16443490841690511346 12436984377652430807 417464985538189189 1252394956614567568 3757184869843702704 11271554609531108113 15367919754883772725 9210271117232214943 9184069277987093214 9105463760251728026 8869647207045632463 8162197547427345775 6039848568572485709 18119545705717457128 17465148969733268152 15501958761780701225 9612388137923000443 10390420340059449714 12724516946468797528 1280062691987289352 3840188075961868057 11520564227885604171 16114948609947260898 11451357682422679464 15907328973558486776 10828498773256357097 14038752246059519675 5222768590759455794 15668305772278367382 10111429169415998915 11887543434538445131 17215886229905783777 14754170542298248100 7369023479475641068 3660326364717371589 10980979094152114769 14496193208746792691 6595091478821274842 1338530362754272910 4015591088262818731 12046773264788456193 17693575720655816964 16187239014548347662 11668228896225939754 16557942614968267647 12780339697485699709 1447530945037995896 4342592835113987690 13027778505341963070 2189847368606785979 6569542105820357937 1261882243751522196 3785646731254566588 11356940193763699765 15624076507581547681 9978741375325539811 11489480052267067818 16021696083091651838 11171600101855852283 15068056231858005235 8310680548154912473 6485297570755185804 1009148638556005796 3027445915668017389 9082337747004052167 8800269167302604886 7954063428198263044 5415446210885237516 16246338632655712549 11845527750548034415 17089839177934551630 14376029386384551660 6234600011734551748 257055961494103629 771167884482310887 2313503653446932662 6940510960340797986 2374788807312842343 7124366421938527031 2926355192106029477 8779065576318088432 7890452655244713680 5224613892024589425 15673841676073768277 10128036880802201599 11937366568697053182 17365355632381607930 15202578749725720559 8714248101758058445 7696000231564623720 4641256620984319546 13923769862952958638 4877821441439772683 14633464324319318049 7006904825538850916 2573970402907001134 7721911208721003402 4718989552453458591 14156968657360375773 5577417824662024088 16732253473986072264 13303272274539113561 3016328676198237453 9048986028594712359 8700214012074585462 7653897962514204770 4514949813833062695 13544849441499188087 3741060177078461029 11223180531235383088 15222797519996597648 8774904412570689713 7877969164002517523 5187163418298000954 15561490254894002864 9790982617262905360 10926203778079164465 14331867260527941779 6102113634164722106 18306340902494166320 18025534560063395728 17183115532771083953 14655858450894148627 7074087205263342650 2775517542080476334 8326552626241429003 6532913805014735395 1151997341334654569 3455992024003963708 10367976072011891124 12657184142326121757 1078064279559262041 3234192838677786123 9702578516033358370 10660991474390523494 13536230349462018867 3715202900966953369 11145608702900860108 14990082034993028710 8076757957559982898 5783529798970397079 17350589396911191237 15158280043314470480 8581351982524308210 7297311873863373014 3445191547880567427 10335574643641702281 12559979857215555228 786451424227562452 2359354272682687357 7078062818048062073 2787444380434634603 8362333141303903810 6640255350202159814 1474021976896927827 4422065930690783483 13266197792072350449 2905105228797948116 8715315686393844348 7699202985471981429 4650864882706392671 13952594648119178014 4964295796938430812 14892887390815292436 7785174025026774077 4908778001370770615 14726334004112311846 7285513864917832308 3409797521043945308 10229392563131835925 12241433615685956159 18277556773348316862 17939182172625847354 16924058370458438831 13878686963956213263 4742572744449536557 14227718233348609672 5789666552626725784 17368999657880177353 15213510826221428829 8747044331245183255 7794388920025998150 4936422686368442834 14809268059105328503 7534316029896882277 4156204015981095216 12468612047943285650 512347996410753718 1537043989232261155 4611131967696783465 13833395903090350396 4606699561851947958 13820098685555843874 4566807909248428391 13700423727745285173 4207783035816752288 12623349107450256864 976559174931667361 2929677524795002085 8789032574385006255 7920353649445467150 5314316874626849834 15942950623880549503 10935363724222545279 14359347098958084221 6184553149455149432 106915374655896680 320746123967690041 962238371903070123 2886715115709210370 8660145347127631112 7533691967673341720 4154331829310473545 12462995487931420635 495498316375158674 1486494949125476024 4459484847376428072 13378454542129284217 3241875478968749419 9725626436906248258 10730135237009193158 13743661637318027859 4337496764534980347 13012490293604941041 2143982733395719892 6431948200187159676 849100526851927413 2547301580555782241 7641904741667346723 4478970151292488554 13436910453877465662 3417243214213293755 10251729642639881265 12308444854210092180 31846415211173310 95539245633519930 286617736900559791 859853210701679373 2579559632105038120 7738678896315114362 4769292615235791470 14307877845707374411 6030145389703020001 18090436169109060004 17377820359908076780 15239972932305127109 8826430649496278097 8032547874779282675 5650899550628296410 16952698651884889230 13964607808235564459 5000335277287590147 15001005831862770441 8109529348169208092 5881843970798072660 17645531912394217981 16043107589763550711 11235834621871548902 15260759791905095092 8888791228296182044 8219629611178994517 6212144759827431935 189690205772744190 569070617318232572 1707211851954697716 5121635555864093149 15364906667592279447 9201231855357735110 9156951492363653714 9024110403381409527 8625587136434676967 7430017335594479285 3843307933073886240 11529923799221658720 16143027323955424545 11535593824447170405 16160037399631959599 11586624051476775566 16313128080720775082 12045896094743222015 17690944210520114429 16179344484141240056 11644545305004616938 16486891841304299198 12567187376493794363 808073982062279857 2424221946186839572 7272665838560518718 3371253441972004538 10113760325916013615 11894536904038489229 17236866638405916072 14817111767798644984 7557847155976831721 4226797394220943549 12680392182662830647 1147688400569388710 3443065201708166130 10329195605124498391 12540842741663943559 729040077572727445 2187120232718182336 6561360698154547008 1237338020754089409 3712014062262268227 11136042186786804682 14961382486650862432 7990659312533484064 5525233863890900577 16575701591672701731 12833616627599001962 1607361735377902656 4822085206133707968 14466255618401123905 6505278707784268483 1069092049643253834 3207276148929761502 9621828446789284507 10418741266658301907 12809479726265354105 1534951031376959084 4604853094130877252 13814559282392631757 4550189699758792041 13650569099276376123 4058219150410025138 12174657451230075414 18077228279980674627 17338196692522920649 15121101930149658716 8469817643029872918 6962708855380067138 2441382492430649799 7324147477291949397 3525698358166296576 10577095074498889730 13284541149787117574 2960135301942249491 8880405905826748473 8194473643770693804 6136676857602529796 18410030572807589389 18336603571003664937 18116322565591891579 17455479549356571506 15472950500650611286 9525363354532730627 10129345989888640267 11941293895956369185 17377137614159555940 15237924695059564588 8820285937759590533 8014113739569219983 5595597144998108334 16786791434994325004 13466886157563871780 3507170325272512109 10521510975817536327 13117788853743057366 2459878413810068868 7379635241430206604 3692161650581068197 11076484951743204591 14782710781520062158 7454644197141083242 3917188517713698111 11751565553141094335 16807952585713731389 13530369609722090936 3697620681747169576 11092862045241508729 14831842062014974573 7602038038625820487 4359370042167909846 13078110126503729538 2340842232092085383 7022526696276256149 2620836015119216832 7862508045357650498 5140780062363399878 15422340187090199635 9373532413851495673 9673853167844935404 10574815429825254598 13277702215766212178 2939618499879533303 8818855499638599909 8009822425206248112 5582723201909192720 16748169605727578161 13351020669763631253 3159573861871790527 9478721585615371582 9989420683136563130 11521517975700137775 16117809853390861711 11459941412753481901 15933080164550894088 10905752346233579032 14270512964991185481 5918050747554453211 17754152242663359634 16368968580570975672 12213417594293823784 18193508709171919737 17687037980096655979 16167625792870864706 11609389231193490888 16381423619870921048 12250782712193659913 18305604062871428123 18023324041195181138 17176483976166440182 14635963781080217315 7014403195821548715 2596465513755094529 7789396541265283588 4921445550086299148 14764336650258897445 7399521803357589105 3751821336363215699 11255464009089647098 15319647953559389678 9065455713259065803 8749623066067645793 7802125124493385764 4959631299770605678 14878893899311817034 7743193550516347871 4782836577839491997 14348509733518475992 6152041053136324746 9379085699422622 28137257098267867 84411771294803601 253235313884410804 759705941653232412 2279117824959697237 6837353474879091713 2065316350927723523 6195949052783170570 141103084639960094 423309253919880283 1269927761759640851 3809783285278922553 11429349855836767660 15841305493800751364 10630428333983150861 13444540928239900967 3440134637300599670 10320403911901799012 12514467661995845420 649914838568433029 1949744515705299087 5849233547115897262 17547700641347691788 15749613776623972132 10355353182452813165 12619315473648887879 964458273527560406 2893374820582681218 8680124461748043655 7593629311534579351 4334143860894186437 13002431582682559312 2113806600628574704 6341419801885724113 577515331947620725 1732545995842862175 5197637987528586526 15592913962585759578 9885253740338175503 11209017147304974893 15180307368205373064 8647433957197015962 7495557797881496270 4039929319934937195 12119787959804811585 17912619805704883140 16844371269695546190 13639625661667535338 4025388837583502783 12076166512750508349 17781755464541973432 16451778246206817064 12461846591201347961 492051626184940653 1476154878554821959 4428464635664465878 13285393906993397634 2962693573561089671 8888080720683269015 8217498088340255429 6205750191311214672 170506500224092400 511519500672277201 1534558502016831603 4603675506050494810 13811026518151484432 4539591407035350064 13618774221106050193 3962834515899047347 11888503547697142042 17218766569381874512 14762811560726520304 7394946534760457681 3738095530571821427 11214286591715464282 15196115701436841230 8694858956891420459 7637832796964709763 4466754317184577673 13400262951553733020 3307300707242095828 9921902121726287485 11318962291469310841 15510142800698380907 9636940254676039490 10464076690318566854 12945485997246148947 1942969844319343609 5828909532958030828 17486728598874092486 15566697649203174226 9806604800190419447 10973070326861706725 14472466906875568560 6523912573207602450 1124993645913255734 3374980937739767203 10124942813219301609 11928084365948353212 17337509024135508020 15119038924987420829 8463628627543159257 6944141808919926155 2385681353050226850 7157044059150680550 3024388103742490035 9073164311227470107 8772748859972858705 7871502506209024500 5167763444917521884 15503290334752565653 9616382856838593727 10402404496806229566 12760469416709137084 1387920102708308020 4163760308124924061 12491280924374772183 580354625705213318 1741063877115639956 5223191631346919868 15669574894040759605 10115236534703175583 11898965530399975134 17250152517490373786 14856969405052018127 7677420067736951151 4585516129501301837 13756548388503905512 4376157018092613304 13128471054277839913 2491925015414416509 7475775046243249527 3980581065020196966 11941743195060590898 17378485511472221079 15241968386997560005 8832417013573576784 8050506967011178738 5704776827323984598 17114330481971953795 14449503298496758153 6455021748071171228 918321170503962070 2754963511511886210 8264890534535658631 6347927529897424277 597038515982721216 1791115547948163648 5373346643844490945 16120039931533472837 11466631647181315279 15953150867834394222 10965964456084079434 14451149294542686687 6459959736208956831 933135134917318877 2799405404751956632 8398216214255869896 6747904569058058073 1796969633464622603 5390908900393867810 16172726701181603432 11624691956125707064 16427331794667569577 12388507236583605499 272033562331713266 816100686995139800 2448302060985419400 7344906182956258201 3587974475159222987 10763923425477668962 13845026202723455270 4641590460751262579 13924771382253787739 4880825999342259985 14642477998026779956 7033945846661236636 2655093466274158293 7965280398822474881 5449097122757873027 16347291368273619082 12148385957401754014 17998413798495710427 17101753248068028049 14411771596784980916 6341826642935839518 578735855097966938 1736207565293900815 5208622695881702445 15625868087645107336 9984116115516218778 11505604272839104718 16070068744807762539 11316718087004184385 15503410187303001540 9616742414489901388 10403483169760152549 12763705435570906033 1397628159293614867 4192884477880844602 12578653433642533806 842472153508498187 2527416460525494563 7582249381576483689 4300004071019899452 12900012213059698356 1806548491759991837 5419645475279975511 16258936425839926534 11883321130100676372 17203219316592477500 14716169802358329269 7255021259655884575 3318319705258102110 9954959115774306332 11418133273613367380 15807655747130550525 10529479093972548343 13141693208208093414 2531591477205177010 7594774431615531031 4337579221137041479 13012737663411124437 2144724842814270080 6434174528442810240 855779511618879105 2567338534856637317 7702015604569911951 4659302740000184238 13977908220000552714 5040236512582554911 15120709537747664733 8468640465823890968 6959177323762121290 2430787897576812254 7292363692730436763 3430347004481758673 10291041013445276020 12426378966626276446 385648752459726106 1156946257379178319 3470838772137534957 10412516316412604872 12790804875528263000 1478926479165685769 4436779437497057309 13310338312491171927 3037526790054412550 9112580370163237650 8890997036780161335 8226247036630932391 6231997036183245557 249247034840185056 747741104520555168 2243223313561665505 6729669940684996515 1742265748345437930 5226797245036313792 15680391735108941376 10147687057907720897 11996317100013611075 17542207226331281610 15733133531574741600 10305912447305121568 12470993268205813089 519491657198336035 1558474971595008106 4675424914785024318 14026274744355072955 5185336085646115635 15556008256938346905 9774536623395937484 10876865796478260836 14183853315725230893 5658071799756589449 16974215399269768347 14029158050390201810 5193986003751502198 15581958011254506595 9852385886344416553 11110413585323698044 14884496682261542518 7760001899365524322 4833261624387021351 14499784873161064053 6605866472064088928 1370855342482715170 4112566027448145510 12337698082344436531 119606099614206361 358818298842619084 1076454896527857252 3229364689583571757 9688094068750715273 10617538132542594203 13405870323918230994 3324122824335589750 9972368473006769251 11470361345310756139 15964339962222716801 10999531739249047172 14551851144037589900 6762065284693666469 1839451780371447791 5518355341114343374 16555066023343030124 12771709922609987140 1421641620410858189 4264924861232574567 12794774583697723702 1490835603674067876 4472506811022203628 13417520433066610885 3359073151780729423 10077219455342188270 11784914292317013194 16907998803241487967 13830508262305360671 4598036639496978781 13794109918490936344 4488841608053705800 13466524824161117401 3506086325064248973 10518258975192746919 13108032851868689142 2430610408186964194 7291831224560892583 3428749599973126133 10286248799919378400 12412002326048583586 342518830726647526 1027556492179942579 3082669476539827737 9248008429619483212 9297281215148898022 9445099571737142450 9888554641501875735 11218919850796075589 15210015478678675152 8736558288616922224 7762930792141215057 4842048302714093557 14526144908142280671 6684946577007738782 1608095657313664730 4824286971940994191 14472860915822982575 6525094600049844493 1128539726439981864 3385619179319945592 10156857537959836777 12023828540169958715 17624741546800324530 15980736492981870360 11048721331526507848 14699419920869971929 7204771615190812555 3167570771862886050 9502712315588658152 10061392873056422840 11737434545459716905 16765559562669599099 13403190540589694066 3316083474349978966 9948250423049936899 11398007195440259083 15747277512611225633 10348344390414573668 12598289097534169388 901379145183404933 2704137435550214801 8112412306650644403 5890492846242381594 17671478538727144782 16120947468762331115 11469354258867890113 15961318702894118724 10990467961263252942 14524659810080207210 6680491282821518399 1594729774755003581 4784189324265010744 14352567972795032234 6164215770965993470 45903239188428795 137709717565286385 413129152695859156 1239387458087577468 3718162374262732405 11154487122788197217 15016717294655040035 8156663736546016874 6023247135928499006 18069741407785497019 17315736075937387827 15053720080393060249 8267672093760077516 6356272207570680932 622072549002491181 1866217647007473543 5598652941022420630 16795958823067261892 13494388321782682444 3589676817928944101 10769030453786832303 13860347287650945294 4687553715533732652 14062661146601197956 5294495292384490637 15883485877153471911 10756969484041312502 13824164378414385890 4579004987824054439 13737014963472163319 4317556742997386725 12952670228992160176 1964522539557377296 5893567618672131889 17680702856016395669 16148620420630083775 11552373114471148094 16210375269703892666 11737637661692574767 16766168911368172685 13405018586685414824 3321567612637141242 9964702837911423726 11447364440024719563 15895349246364607073 10792559591674717988 13930934701314602350 4899315956524703818 14697947869574111455 7200355461303231133 3154322310200141784 9462966930600425352 9942156718091724441 11379726080565621709 15692434167987313511 10183814356542837302 12104698995918960290 17867352914047329255 16708570594722884535 13232223636749550373 2803182762829547888 8409548288488643664 6781900791756379377 1898958301559586515 5696874904678759546 17090624714036278640 14378385994689732688 6241669836650094833 278265436240732883 834796308722198650 2504388926166595952 7513166778499787856 4092756261789811953 12278268785369435859 18388062282398755962 18270698699777164654 17918607951912390731 16862335708318068963 13693518977535103657 4187068785186207740 12561206355558623220 790130919256766429 2370392757770299289 7111178273310897867 2886790746223141986 8660372238669425958 7534372642298726259 4156373853186627161 12469121559559881484 513876531260541222 1541629593781623666 4624888781344870999 13874666344034612997 4730510884684735760 14191532654054207282 5681109814743518614 17043329444230555843 14236500185272564297 5816012408398589660 17448037225195768980 15450623528168203709 9458382437085507897 9928403237546972075 11338465638931364610 15568652843084542214 9812470381834523411 10990667071794018619 14525257141672504241 6682283277598409492 1600105759085676860 4800317277257030581 14400951831771091743 6309367347894171998 481357969972964380 1444073909918893140 4332221729756679421 12996665189270038263 2096507420391011558 6289522261173034676 421822709809552412 1265468129428657237 3796404388285971711 11389213164857915134 15720895420864193786 10269198115173478127 12360850271810882767 189062668013545069 567188004040635208 1701564012121905624 5104692036365716873 15314076109097150621 9048740179872348631 8699476465907494278 7651685324012931218 4508311898329242039 13524935694987726117 3681318937544075120 11043956812632225362 14685126364187124470 7161890945142270179 3038928761717258921 9116786285151776764 8903614781745778678 8264100271527784418 6345556740873801639 589926148911853301 1769778446735559904 5309335340206679712 15928006020620039137 10890529914441014181 14224845669613490927 5781048861421369550 17343146584264108650 15135951605373222719 8514366668700564927 7096355932392143165 2842323723466877880 8526971170400633640 7134169437492349305 2955764238767496299 8867292716302488898 8155134075197915080 6018658151884193624 18055974455652580873 17274435219538639387 14929817511196814930 7895964386171341560 5241149084804473064 15723447254413419193 10276853615821154347 12383816773753911426 257962173842631046 773886521527893139 2321659564583679419 6964978693751038257 2448192007543563156 7344576022630689468 3586983994182516789 10760951982547550369 13836111873933099491 4614847474380195242 13844542423140585726 4640139122002653947 13920417366007961841 4867763950604782292 14603291851814346878 6916387408023937402 2302418150362260591 6907254451086781773 2275019279550793704 6825057838652381114 2028429442247591726 6085288326742775179 18255864980228325537 17874106793265873380 16728832232378516908 13293008549716447493 2985537501730239249 8956612505190717747 8423093441862601626 6822536251878253262 2020864681925208171 6062594045775624515 18187782137326873545 17669858264561517404 16116086646265448980 11454771791377243709 15917571300422179511 10859225753847435302 14130933187832754292 5499311416079159644 16497934248237478933 12600314597293333567 907455644460897470 2722366933382692412 8167100800148077236 6054558326734680093 18163674980204040279 17597536793193017606 15899122232159949586 10803878549060745527 13964891573472684967 5001186572998951669 15003559718996855008 8117191009571461792 5904828955004833761 17714486865014501285 16249972447624400623 11856429195454098638 17122543512652744298 14474142390539129663 6528939024198285757 1140072998885305656 3420218996655916970 10260656989967750910 12335226896193701115 112192541162000113 336577623486000340 1009732870458001022 3029198611374003066 9087595834122009199 8816043428656475981 8001386212259876328 5557414563070077368 16672243689210232105 13123242920211593085 2476240613215676023 7428721839647028070 3839421445231532594 11518264335694597783 16108048933374241735 11430658652703621973 15845231884401314304 10642207505784839680 13479878443644967425 3546147183515799043 10638441550547397130 13468580577932639776 3512253586378816096 10536760759136448289 13163538203699793251 2597126463680276522 7791379391040829568 4927394099412937088 14782182298238811265 7453058747297330563 3912432168182440074 11737296504547320222 16765145439932409051 13401948172378123923 3312356369715268537 9937069109145805612 11364463253727865220 15646645687474044045 10046448915003028905 11692602671299535099 16631063940189053682 12999703673148057814 2105622872025070211 6316868616075210633 503861774516080284 1511585323548240854 4534755970644722562 13604267911934167687 3919315588383399829 11757946765150199488 16827096221741046850 13587800517804037318 3869913405993008723 11609740217979026169 16382476580227526892 12253941593263477444 18315080706080880717 18051753970823538921 17261773765051513531 14891833147735437362 7782011295787208854 4899289813652074947 14697869440956224843 7200120175449571297 3153616452639162276 9460849357917486828 9935804000042908869 11360667926419174991 15635259705547973358 10012290969224816844 11590128833964898916 16323642428185145133 12077439137136332167 17785573337699444886 16463231865679231428 12496207449618591052 595134201436669925 1785402604310009775 5356207812930029326 16068623438790087978 11312382168951160703 15490402433143930495 9577719152012688253 10286413382328513144 12412496073275987816 344000072408860217 1032000217226580653 3096000651679741959 9288001955039225878 9417261791408126018 9805041300514826439 10968379827834927701 14458395409795231488 6481698081966591234 998350172190222086 2995050516570666259 8985151549711998777 8508710575426444716 7079387652569782534 2791418883999795986 8374256651999387959 6676025882288612261 1581333573156285168 4744000719468855504 14232002158406566513 5802518327800596309 17407554983401788927 15329176802786263550 9094042260939687418 8835382709109510639 8059404053618980303 5731468087147389293 17194404261442167880 14689724636907400408 7175685763303097993 3080313216199742363 9240939648599227090 9276074872088129656 9381480542554837352 9697697553954960441 10646348588155329707 13492301690756437506 3583416924850209288 10750250774550627864 13804008249942331977 4518536602407892699 13555609807223678098 3773341274251931062 11320023822755793187 15513327394557827947 9646494036254380609 10492738035053590212 13031470031451219020 2200921946934553829 6602765840803661489 1361553448701432851 4084660346104298554 12253981038312895662 18315199041229135371 18052108976268302881 17262838781385805412 14895028196738313006 7791596442795835786 4928045254677955743 14784135764033867229 7458919144682498456 3930013360337943754 11790040081013831262 16923376169331942171 13876640360576723281 4736432934311066612 14209298802933199836 5734408261380496277 17203224784141488833 14716186205005363267 7255070467596986570 3318467329081408094 9955401987244224283 11419461888023121235 15811641590359812089 10541436623660333036 13177565797271447492 2639209244395239245 7917627733185717735 5306139125847601590 15918417377542804772 10861763985209311084 14138547881918381637 5522155498336041679 16566466495008125038 12805911337605271884 1524245865396712420 4572737596190137261 13718212788570411783 4261150218292132118 12783450654876396354 1456863817210085831 4370591451630257495 13111774354890772485 2441834917253214224 7325504751759642672 3529770181569376401 10589310544708129205 13321187560414835999 3070074533825404766 9210223601476214298 9183926730719091279 9105036118447722221 8868364281633615048 8158348771191293530 6028302239864328974 18084906719592986923 17361232011359857537 15190207886660469380 8677135512562304910 7584662463977363114 4307243318222537727 12921729954667613181 1871701716583736312 5615105149751208936 16845315449253626809 13642458200341777197 4033886453606228359 12101659360818685078 17858234008746503618 16681213878820407623 13150153489042119639 2556972319707255685 7670916959121767056 4566006803655749552 13698020410967248657 4200573085482642739 12601719256447928218 911669621924681424 2735008865774044272 8205026597322132817 6168335718256846835 58263081060988890 174789243182966672 524367729548900016 1573103188646700049 4719309565940100147 14157928697820300442 5580297946041798094 16740893838125394283 13329193366957079619 3094091953452135625 9282275860356406876 9400083507359669012 9753506448369455421 10813775271398814649 13994581740486892331 5090257074041573762 15270771222124721286 8918825518955060627 8309732483155630265 6482453375757339180 1000616053562465926 3001848160687397778 9005544482062193335 8569889372477028389 7262924043721533552 3342028057455049042 10026084172365147126 11631508443385889763 16447781256448117673 12449855621925249788 456078718356646132 1368236155069938397 4104708465209815193 12314125395629445579 48888039469233506 146664118407700518 439992355223101555 1319977065669304667 3959931197007914001 11879793591023742004 17192636699361674396 14684421950665919957 7159777704578656639 3032589040026418302 9097767120079254908 8846557286528213108 8092927785875087709 5832039283915711511 17496117851747134534 15594865407822300372 9891108076047797884 11226580154433842037 15232996389591974495 8805501021356820254 7969758990360909146 5462532897373175823 16387598692119527471 12269307928939479181 18361179713108885928 18190050991907554552 17676664828303560425 16136506337491578045 11516030865055630903 16101348521457341094 11410557416952920050 15784928177149208535 10461296384028522373 12937145078376015504 1917947087708943282 5753841263126829846 17261523789380489539 14891083220722365385 7779761514747992924 4892540470534427158 14677621411603281474 7139376087390741191 2971384188462671957 8914152565388015872 8295713622454496000 6440396793653936385 874446307252257541 2623338921756772623 7870016765270317870 5163306222101401994 15489918666304205983 9576267851493514719 10282059480770992541 12399434368603426008 304814958391174792 914444875173524377 2743334625520573131 8230003876561719394 6243267555975606568 283058594217268088 849175782651804265 2547527347955412795 7642582043866238386 4481002057889163544 13443006173667490632 3435530373583368665 10306591120750105995 12473029288540766370 525599718203195878 1576799154609587635 4730397463828762907 14191192391486288721 5680089027039762932 17040267081119288796 14227313095938763157 5788451140397186241 17365353421191558723 15202572116155572938 8714228201047615582 7695940529433295131 4641077514590333777 13923232543771001332 4876209483893900766 14628628451681702298 6992397207626003663 2530447549168459373 7591342647505378120 4327283868806582746 12981851606419748238 2052066671840141483 6156200015520424449 21855972851721732 65567918555165196 196703755665495589 590111266996486769 1770333800989460307 5311001402968380922 15933004208905142766 10905524479296325067 14269829364179423587 5915999945119167529 17747999835357502588 16350511358653404532 12158045928541110365 18027393711913779479 17188692988322235206 14672590817547602388 7124284305223703932 2926108841961560181 8778326525884680543 7888235503944490014 5217962438123918428 15653887314371755284 10068173795696162621 11757777313378936247 16826587866427257126 13586275451862668146 3865338208168901207 11596014624506703623 16341299799810559253 12130411252012574528 17944489682328171968 16939980899565412673 13926454551277134789 4885875506412301135 14657626519236903406 7079391410291606986 2791430157165269343 8374290471495808029 6676127340777872472 1581637948624065802 4744913845872197406 14234741537616592219 5810736465430673425 17432209396292020276 15403140041456957598 9315931976951769562 9501051857145757071 10056411497727719597 11722490419473607176 16720727184711269912 13268693406714706505 2912592072725016285 8737776218175048855 7766584580815594950 4853009668737233234 14559029006211699703 6783598871215995879 1904052539938436021 5712157619815308064 17136472859445924192 14515930430918669345 6654303145336904803 1516165362301162794 4548496086903488384 13645488260710465152 4042976634712292225 12128929904136876675 17940045638701078410 16926648768684132000 13886458158633292768 4765886328480775073 14297658985442325219 5999488808907872426 17998466426723617278 17101911132751748603 14412245250836142579 6343247605089324505 582998741558421900 1748996224675265700 5246988674025797101 15740966022077391305 10329409918813070683 12541485682729660434 730968900769878070 2192906702309634211 6578720106928902633 1289416247077156284 3868248741231468854 11604746223694406562 16367494597373668071 12208995644701900981 18180242860396151328 17647240433769350754 16048233153888949030 11251211314247743859 15306889869033679961 9027181459681936652 8634800305336258340 7457656842299223405 3926226453188118601 11778679359564355803 16889294004983515794 13774393867531444150 4429693455175229219 13289080365525687659 2973752949157959745 8921258847473879236 8317032468712086092 6504353332426706661 1066315923570568367 3198947770711705102 9596843312135115308 10343785862695794308 12584613514377831309 860352395714390695 2581057187143172086 7743171561429516260 4782770610578997164 14348311831736991493 6151447347791871247 7597969666062126 22793908998186378 68381726994559135 205145180983677407 615435542951032221 1846306628853096664 5538919886559289992 16616759659677869977 12956790831614506701 1976884347424416871 5930653042273250614 17791959126819751842 16482389233040152295 12553679551701353653 767550507684957728 2302651523054873186 6907954569164619558 2277119633784307059 6831358901352921177 2047332630349211916 6141997891047635750 18425993673142907250 18384492872009618519 18259990468609752325 17886483258410153744 16765961627811358000 13404396736014970769 3319702060625809077 9959106181877427231 11430574471922730078 15844979342058638618 10641449878756812623 13477605562560886255 3539328540263555533 10617985620790666600 13407212788662448184 3328150218568241321 9984450655704723963 11506607893404620274 16073079606504309208 11325750672093824392 15530507942571921561 9698035680296661451 10647362967180432738 13495344827831746600 3592546336076136568 10777639008228409705 13886172950975677499 4765030705507929266 14295092116523787798 5991788202152260163 17975364606456780491 17032605671951238241 14204328868434611492 5719498457884731244 17158495373654193733 14581997973543477969 6852505773211330675 2110773245924440410 6332319737773321230 550215139610412075 1650645418831236225 4951936256493708676 14855808769481126030 7673938161024274858 4575070409363272959 13725211228089818877 4282145536850353400 12846436610551060202 1645821684234077374 4937465052702232123 14812395158106696369 7543697326900985876 4184347906993406012 12553043720980218037 765643015521550881 2296929046564652643 6890787139693957930 2225617345372322174 6676852036116966523 1583812034641347955 4751436103924043865 14254308311772131596 5869436787897291556 17608310363691874669 15931442943656520775 10900840683550459094 14255777976941825668 5873845783406373772 17621537350219121317 15971123903238260719 11019883562295678926 14612906613177485164 6945231692113352260 2388951002630505165 7166853007891515495 3053814949964994870 9161444849894984610 9037590475975402215 8666027354216655031 7551337988940413477 4207269893111688816 12621809679335066448 971940890586096113 2915822671758288341 8747468015274865023 7795659972115043454 4940235842635578746 14820707527906736239 7568634436301105485 4259159235193764840 12777477705581294522 1438944969324780334 4316834907974341003 12950504723923023009 1958026024349965796 5874078073049897390 17622234219149692170 15973214510029973279 11026155382670816605 14631722074302898200 7001678075489591368 2558290152759222489 7674870458277667469 4577867301123450791 13733601903370352374 4307317562691953890 12921952688075861671 1872369916808481783 5617109750425445349 16851329251276336048"
           , "18234285543446315634"
           , "0.6666666666666666"
           , "1575"
           , " 0 1 0 1 2"
           , "5457639432737838277"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374 375 376 377 378 379 380 381 382 383 384 385 386 387 388 389 390 391 392 393 394 395 396 397 398 399 400 401 402 403 404 405 406 407 408 409 410 411 412 413 414 415 416 417 418 419 420 421 422 423 424 425 426 427 428 429 430 431 432 433 434 435 436 437 438 439 440 441 442 443 444 445 446 447 448 449 450 451 452 453 454 455 456 457 458 459 460 461 462 463 464 465 466 467 468 469 470 471 472 473 474 475 476 477 478 479 480 481 482 483 484 485 486 487 488 489 490 491 492 493 494 495 496 497 498 499 500 501 502 503 504 505 506 507 508 509 510 511 512 513 514 515 516 517 518 519 520 521 522 523 524 525 526 527 528 529 530 531 532 533 534 535 536 537 538 539 540 541 542 543 544 545 546 547 548 549 550 551 552 553 554 555 556 557 558 559 560 561 562 563 564 565 566 567 568 569 570 571 572 573 574 575 576 577 578 579 580 581 582 583 584 585 586 587 588 589 590 591 592 593 594 595 596 597 598 599 600 601 602 603 604 605 606 607 608 609 610 611 612 613 614 615 616 617 618 619 620 621 622 623 624 625 626 627 628 629 630 631 632 633 634 635 636 637 638 639 640 641 642 643 644 645 646 647 648 649 650 651 652 653 654 655 656 657 658 659 660 661 662 663 664 665 666 667 668 669 670 671 672 673 674 675 676 677 678 679 680 681 682 683 684 685 686 687 688 689 690 691 692 693 694 695 696 697 698 699 700 701 702 703 704 705 706 707 708 709 710 711 712 713 714 715 716 717 718 719 720 721 722 723 724 725 726 727 728 729 730 731 732 733 734 735 736 737 738 739 740 741 742 743 744 745 746 747 748 749 750 751 752 753 754 755 756 757 758 759 760 761 762 763 764 765 766 767 768 769 770 771 772 773 774 775 776 777 778 779 780 781 782 783 784 785 786 787 788 789 790 791 792 793 794 795 796 797 798 799 800 801 802 803 804 805 806 807 808 809 810 811 812 813 814 815 816 817 818 819 820 821 822 823 824 825 826 827 828 829 830 831 832 833 834 835 836 837 838 839 840 841 842 843 844 845 846 847 848 849 850 851 852 853 854 855 856 857 858 859 860 861 862 863 864 865 866 867 868 869 870 871 872 873 874 875 876 877 878 879 880 881 882 883 884 885 886 887 888 889 890 891 892 893 894 895 896 897 898 899 900 901 902 903 904 905 906 907 908 909 910 911 912 913 914 915 916 917 918 919 920 921 922 923 924 925 926 927 928 929 930 931 932 933 934 935 936 937 938 939 940 941 942 943 944 945 946 947 948 949 950 951 952 953 954 955 956 957 958 959 960 961 962 963 964 965 966 967 968 969 970 971 972 973 974 975 976 977 978 979 980 981 982 983 984 985 986 987 988 989 990 991 992 993 994 995 996 997 998 999 1000 1001 1002 1003 1004 1005 1006 1007 1008 1009 1010 1011 1012 1013 1014 1015 1016 1017 1018 1019 1020 1021 1022 1023 1024 1025 1026 1027 1028 1029 1030 1031 1032 1033 1034 1035 1036 1037 1038 1039 1040 1041 1042 1043 1044 1045 1046 1047 1048 1049 1050 1051 1052 1053 1054 1055 1056 1057 1058 1059 1060 1061 1062 1063 1064 1065 1066 1067 1068 1069 1070 1071 1072 1073 1074 1075 1076 1077 1078 1079 1080 1081 1082 1083 1084 1085 1086 1087 1088 1089 1090 1091 1092 1093 1094 1095 1096 1097 1098 1099 1100 1101 1102 1103 1104 1105 1106 1107 1108 1109 1110 1111 1112 1113 1114 1115 1116 1117 1118 1119 1120 1121 1122 1123 1124 1125 1126 1127 1128 1129 1130 1131 1132 1133 1134 1135 1136 1137 1138 1139 1140 1141 1142 1143 1144 1145 1146 1147 1148 1149 1150 1151 1152 1153 1154 1155 1156 1157 1158 1159 1160 1161 1162 1163 1164 1165 1166 1167 1168 1169 1170 1171 1172 1173 1174 1175 1176 1177 1178 1179 1180 1181 1182 1183 1184 1185 1186 1187 1188 1189 1190 1191 1192 1193 1194 1195 1196 1197 1198 1199 1200 1201 1202 1203 1204 1205 1206 1207 1208 1209 1210 1211 1212 1213 1214 1215 1216 1217 1218 1219 1220 1221 1222 1223 1224 1225 1226 1227 1228 1229 1230 1231 1232 1233 1234 1235 1236 1237 1238 1239 1240 1241 1242 1243 1244 1245 1246 1247 1248 1249 1250 1251 1252 1253 1254 1255 1256 1257 1258 1259 1260 1261 1262 1263 1264 1265 1266 1267 1268 1269 1270 1271 1272 1273 1274 1275 1276 1277 1278 1279 1280 1281 1282 1283 1284 1285 1286 1287 1288 1289 1290 1291 1292 1293 1294 1295 1296 1297 1298 1299 1300 1301 1302 1303 1304 1305 1306 1307 1308 1309 1310 1311 1312 1313 1314 1315 1316 1317 1318 1319 1320 1321 1322 1323 1324 1325 1326 1327 1328 1329 1330 1331 1332 1333 1334 1335 1336 1337 1338 1339 1340 1341 1342 1343 1344 1345 1346 1347 1348 1349 1350 1351 1352 1353 1354 1355 1356 1357 1358 1359 1360 1361 1362 1363 1364 1365 1366 1367 1368 1369 1370 1371 1372 1373 1374 1375 1376 1377 1378 1379 1380 1381 1382 1383 1384 1385 1386 1387 1388 1389 1390 1391 1392 1393 1394 1395 1396 1397 1398 1399 1400 1401 1402 1403 1404 1405 1406 1407 1408 1409 1410 1411 1412 1413 1414 1415 1416 1417 1418 1419 1420 1421 1422 1423 1424 1425 1426 1427 1428 1429 1430 1431 1432 1433 1434 1435 1436 1437 1438 1439 1440 1441 1442 1443 1444 1445 1446 1447 1448 1449 1450 1451 1452 1453 1454 1455 1456 1457 1458 1459 1460 1461 1462 1463 1464 1465 1466 1467 1468 1469 1470 1471 1472 1473 1474 1475 1476 1477 1478 1479 1480 1481 1482 1483 1484 1485 1486 1487 1488 1489 1490 1491 1492 1493 1494 1495 1496 1497 1498 1499 1500 1501 1502 1503 1504 1505 1506 1507 1508 1509 1510 1511 1512 1513 1514 1515 1516 1517 1518 1519 1520 1521 1522 1523 1524 1525 1526 1527 1528 1529 1530 1531 1532 1533 1534 1535 1536 1537 1538 1539 1540 1541 1542 1543 1544 1545 1546 1547 1548 1549 1550 1551 1552 1553 1554 1555 1556 1557 1558 1559 1560 1561 1562 1563 1564 1565 1566 1567 1568 1569 1570 1571 1572 1573 1574 1575 1576 1577 1578 1579 1580 1581 1582 1583 1584 1585 1586 1587 1588 1589 1590 1591 1592 1593 1594 1595 1596 1597 1598 1599 1600 1601 1602 1603 1604 1605 1606 1607 1608 1609 1610 1611 1612 1613 1614 1615 1616 1617 1618 1619 1620 1621 1622 1623 1624 1625 1626 1627 1628 1629 1630 1631 1632 1633 1634 1635 1636 1637 1638 1639 1640 1641 1642 1643 1644 1645 1646 1647 1648 1649 1650 1651 1652 1653 1654 1655 1656 1657 1658 1659 1660 1661 1662 1663 1664 1665 1666 1667 1668 1669 1670 1671 1672 1673 1674 1675 1676 1677 1678 1679 1680 1681 1682 1683 1684 1685 1686 1687 1688 1689 1690 1691 1692 1693 1694 1695 1696 1697 1698 1699 1700 1701 1702 1703 1704 1705 1706 1707 1708 1709 1710 1711 1712 1713 1714 1715 1716 1717 1718 1719 1720 1721 1722 1723 1724 1725 1726 1727 1728 1729 1730 1731 1732 1733 1734 1735 1736 1737 1738 1739 1740 1741 1742 1743 1744 1745 1746 1747 1748 1749 1750 1751 1752 1753 1754 1755 1756 1757 1758 1759 1760 1761 1762 1763 1764 1765 1766 1767 1768 1769 1770 1771 1772 1773 1774 1775 1776 1777 1778 1779 1780 1781 1782 1783 1784 1785 1786 1787 1788 1789 1790 1791 1792 1793 1794 1795 1796 1797 1798 1799 1800 1801 1802 1803 1804 1805 1806 1807 1808 1809 1810 1811 1812 1813 1814 1815 1816 1817 1818 1819 1820 1821 1822 1823 1824 1825 1826 1827 1828 1829 1830 1831 1832 1833 1834 1835 1836 1837 1838 1839 1840 1841 1842 1843 1844 1845 1846 1847 1848 1849 1850 1851 1852 1853 1854 1855 1856 1857 1858 1859 1860 1861 1862 1863 1864 1865 1866 1867 1868 1869 1870 1871 1872 1873 1874 1875 1876 1877 1878 1879 1880 1881 1882 1883 1884 1885 1886 1887 1888 1889 1890 1891 1892 1893 1894 1895 1896 1897 1898 1899 1900 1901 1902 1903 1904 1905 1906 1907 1908 1909 1910 1911 1912 1913 1914 1915 1916 1917 1918 1919 1920 1921 1922 1923 1924 1925 1926 1927 1928 1929 1930 1931 1932 1933 1934 1935 1936 1937 1938 1939 1940 1941 1942 1943 1944 1945 1946 1947 1948 1949 1950 1951 1952 1953 1954 1955 1956 1957 1958 1959 1960 1961 1962 1963 1964 1965 1966 1967 1968 1969 1970 1971 1972 1973 1974 1975 1976 1977 1978 1979 1980 1981 1982 1983 1984 1985 1986 1987 1988 1989 1990 1991 1992 1993 1994 1995 1996 1997 1998 1999 2000 2001 2002 2003 2004 2005 2006 2007 2008 2009 2010 2011 2012 2013 2014 2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 2025 2026 2027 2028 2029 2030 2031 2032 2033 2034 2035 2036 2037 2038 2039 2040 2041 2042 2043 2044 2045 2046 2047 2048 2049 2050 2051 2052 2053 2054 2055 2056 2057 2058 2059 2060 2061 2062 2063 2064 2065 2066 2067 2068 2069 2070 2071 2072 2073 2074 2075 2076 2077 2078 2079 2080 2081 2082 2083 2084 2085 2086 2087 2088 2089 2090 2091 2092 2093 2094 2095 2096 2097 2098 2099 2100 2101 2102 2103 2104 2105 2106 2107 2108 2109 2110 2111 2112 2113 2114 2115 2116 2117 2118 2119 2120 2121 2122 2123 2124 2125 2126 2127 2128 2129 2130 2131 2132 2133 2134 2135 2136 2137 2138 2139 2140 2141 2142 2143 2144 2145 2146 2147 2148 2149 2150 2151 2152 2153 2154 2155 2156 2157 2158 2159 2160 2161 2162 2163 2164 2165 2166 2167 2168 2169 2170 2171 2172 2173 2174 2175 2176 2177 2178 2179 2180 2181 2182 2183 2184 2185 2186 2187 2188 2189 2190 2191 2192 2193 2194 2195 2196 2197 2198 2199 2200 2201 2202 2203 2204 2205 2206 2207 2208 2209 2210 2211 2212 2213 2214 2215 2216 2217 2218 2219 2220 2221 2222 2223 2224 2225 2226 2227 2228 2229 2230 2231 2232 2233 2234 2235 2236 2237 2238 2239 2240 2241 2242 2243 2244 2245 2246 2247 2248 2249 2250 2251 2252 2253 2254 2255 2256 2257 2258 2259 2260 2261 2262 2263 2264 2265 2266 2267 2268 2269 2270 2271 2272 2273 2274 2275 2276 2277 2278 2279 2280 2281 2282 2283 2284 2285 2286 2287 2288 2289 2290 2291 2292 2293 2294 2295 2296 2297 2298 2299 2300 2301 2302 2303 2304 2305 2306 2307 2308 2309 2310 2311 2312 2313 2314 2315 2316 2317 2318 2319 2320 2321 2322 2323 2324 2325 2326 2327 2328 2329 2330 2331 2332 2333 2334 2335 2336 2337 2338 2339 2340 2341 2342 2343 2344 2345 2346 2347 2348 2349 2350 2351 2352 2353 2354 2355 2356 2357 2358 2359 2360 2361 2362 2363 2364 2365 2366 2367 2368 2369 2370 2371 2372 2373 2374 2375 2376 2377 2378 2379 2380 2381 2382 2383 2384 2385 2386 2387 2388 2389 2390 2391 2392 2393 2394 2395 2396 2397 2398 2399 2400 2401 2402 2403 2404 2405 2406 2407 2408 2409 2410 2411 2412 2413 2414 2415 2416 2417 2418 2419 2420 2421 2422 2423 2424 2425 2426 2427 2428 2429 2430 2431 2432 2433 2434 2435 2436 2437 2438 2439 2440 2441 2442 2443 2444 2445 2446 2447 2448 2449 2450 2451 2452 2453 2454 2455 2456 2457 2458 2459 2460 2461 2462 2463 2464 2465 2466 2467 2468 2469 2470 2471 2472 2473 2474 2475 2476 2477 2478 2479 2480 2481 2482 2483 2484 2485 2486 2487 2488 2489 2490 2491 2492 2493 2494 2495 2496 2497 2498 2499 2500 2501 2502 2503 2504 2505 2506 2507 2508 2509 2510 2511 2512 2513 2514 2515 2516 2517 2518 2519 2520 2521 2522 2523 2524 2525 2526 2527 2528 2529 2530 2531 2532 2533 2534 2535 2536 2537 2538 2539 2540 2541 2542 2543 2544 2545 2546 2547 2548 2549 2550 2551 2552 2553 2554 2555 2556 2557 2558 2559 2560 2561 2562 2563 2564 2565 2566 2567 2568 2569 2570 2571 2572 2573 2574 2575 2576 2577 2578 2579 2580 2581 2582 2583 2584 2585 2586 2587 2588 2589 2590 2591 2592 2593 2594 2595 2596 2597 2598 2599 2600 2601 2602 2603 2604 2605 2606 2607 2608 2609 2610 2611 2612 2613 2614 2615 2616 2617 2618 2619 2620 2621 2622 2623 2624 2625 2626 2627 2628 2629 2630 2631 2632 2633 2634 2635 2636 2637 2638 2639 2640 2641 2642 2643 2644 2645 2646 2647 2648 2649 2650 2651 2652 2653 2654 2655 2656 2657 2658 2659 2660 2661 2662 2663 2664 2665 2666 2667 2668 2669 2670 2671 2672 2673 2674 2675 2676 2677 2678 2679 2680 2681 2682 2683 2684 2685 2686 2687 2688 2689 2690 2691 2692 2693 2694 2695 2696 2697 2698 2699 2700 2701 2702 2703 2704 2705 2706 2707 2708 2709 2710 2711 2712 2713 2714 2715 2716 2717 2718 2719 2720 2721 2722 2723 2724 2725 2726 2727 2728 2729 2730 2731 2732 2733 2734 2735 2736 2737 2738 2739 2740 2741 2742 2743 2744 2745 2746 2747 2748 2749 2750 2751 2752 2753 2754 2755 2756 2757 2758 2759 2760 2761 2762 2763 2764 2765 2766 2767 2768 2769 2770 2771 2772 2773 2774 2775 2776 2777 2778 2779 2780 2781 2782 2783 2784 2785 2786 2787 2788 2789 2790 2791 2792 2793 2794 2795 2796 2797 2798 2799 2800 2801 2802 2803 2804 2805 2806 2807 2808 2809 2810 2811 2812 2813 2814 2815 2816 2817 2818 2819 2820 2821 2822 2823 2824 2825 2826 2827 2828 2829 2830 2831 2832 2833 2834 2835 2836 2837 2838 2839 2840 2841 2842 2843 2844 2845 2846 2847 2848 2849 2850 2851 2852 2853 2854 2855 2856 2857 2858 2859 2860 2861 2862 2863 2864 2865 2866 2867 2868 2869 2870 2871 2872 2873 2874 2875 2876 2877 2878 2879 2880 2881 2882 2883 2884 2885 2886 2887 2888 2889 2890 2891 2892 2893 2894 2895 2896 2897 2898 2899 2900 2901 2902 2903 2904 2905 2906 2907 2908 2909 2910 2911 2912 2913 2914 2915 2916 2917 2918 2919 2920 2921 2922 2923 2924 2925 2926 2927 2928 2929 2930 2931 2932 2933 2934 2935 2936 2937 2938 2939 2940 2941 2942 2943 2944 2945 2946 2947 2948 2949 2950 2951 2952 2953 2954 2955 2956 2957 2958 2959 2960 2961 2962 2963 2964 2965 2966 2967 2968 2969 2970 2971 2972 2973 2974 2975 2976 2977 2978 2979 2980 2981 2982 2983 2984 2985 2986 2987 2988 2989 2990 2991 2992 2993 2994 2995 2996 2997 2998 2999 3000 3001 3002 3003 3004 3005 3006 3007 3008 3009 3010 3011 3012 3013 3014 3015 3016 3017 3018 3019 3020 3021 3022 3023 3024 3025 3026 3027 3028 3029 3030 3031 3032 3033 3034 3035 3036 3037 3038 3039 3040 3041 3042 3043 3044 3045 3046 3047 3048 3049 3050 3051 3052 3053 3054 3055 3056 3057 3058 3059 3060 3061 3062 3063 3064 3065 3066 3067 3068 3069 3070 3071 3072 3073 3074 3075 3076 3077 3078 3079 3080 3081 3082 3083 3084 3085 3086 3087 3088 3089 3090 3091 3092 3093 3094 3095 3096 3097 3098 3099 3100 3101 3102 3103 3104 3105 3106 3107 3108 3109 3110 3111 3112 3113 3114 3115 3116 3117 3118 3119 3120 3121 3122 3123 3124 3125 3126 3127 3128 3129 3130 3131 3132 3133 3134 3135 3136 3137 3138 3139 3140 3141 3142 3143 3144 3145 3146 3147 3148 3149 3150 3151 3152 3153 3154 3155 3156 3157 3158 3159 3160 3161 3162 3163 3164 3165 3166 3167 3168 3169 3170 3171 3172 3173 3174 3175 3176 3177 3178 3179 3180 3181 3182 3183 3184 3185 3186 3187 3188 3189 3190 3191 3192 3193 3194 3195 3196 3197 3198 3199 3200 3201 3202 3203 3204 3205 3206 3207 3208 3209 3210 3211 3212 3213 3214 3215 3216 3217 3218 3219 3220 3221 3222 3223 3224 3225 3226 3227 3228 3229 3230 3231 3232 3233 3234 3235 3236 3237 3238 3239 3240 3241 3242 3243 3244 3245 3246 3247 3248 3249 3250 3251 3252 3253 3254 3255 3256 3257 3258 3259 3260 3261 3262 3263 3264 3265 3266 3267 3268 3269 3270 3271 3272 3273 3274 3275 3276 3277 3278 3279 3280 3281 3282 3283 3284 3285 3286 3287 3288 3289 3290 3291 3292 3293 3294 3295 3296 3297 3298 3299 3300 3301 3302 3303 3304 3305 3306 3307 3308 3309 3310 3311 3312 3313 3314 3315 3316 3317 3318 3319 3320 3321 3322 3323 3324 3325 3326 3327 3328 3329 3330 3331 3332 3333 3334 3335 3336 3337 3338 3339 3340 3341 3342 3343 3344 3345 3346 3347 3348 3349 3350 3351 3352 3353 3354 3355 3356 3357 3358 3359 3360 3361 3362 3363 3364 3365 3366 3367 3368 3369 3370 3371 3372 3373 3374 3375 3376 3377 3378 3379 3380 3381 3382 3383 3384 3385 3386 3387 3388 3389 3390 3391 3392 3393 3394 3395 3396 3397 3398 3399 3400 3401 3402 3403 3404 3405 3406 3407 3408 3409 3410 3411 3412 3413 3414 3415 3416 3417 3418 3419 3420 3421 3422 3423 3424 3425 3426 3427 3428 3429 3430 3431 3432 3433 3434 3435 3436 3437 3438 3439 3440 3441 3442 3443 3444 3445 3446 3447 3448 3449 3450 3451 3452 3453 3454 3455 3456 3457 3458 3459 3460 3461 3462 3463 3464 3465 3466 3467 3468 3469 3470 3471 3472 3473 3474 3475 3476 3477 3478 3479 3480 3481 3482 3483 3484 3485 3486 3487 3488 3489 3490 3491 3492 3493 3494 3495 3496 3497 3498 3499 3500 3501 3502 3503 3504 3505 3506 3507 3508 3509 3510 3511 3512 3513 3514 3515 3516 3517 3518 3519 3520 3521 3522 3523 3524 3525 3526 3527 3528 3529 3530 3531 3532 3533 3534 3535 3536 3537 3538 3539 3540 3541 3542 3543 3544 3545 3546 3547 3548 3549 3550 3551 3552 3553 3554 3555 3556 3557 3558 3559 3560 3561 3562 3563 3564 3565 3566 3567 3568 3569 3570 3571 3572 3573 3574 3575 3576 3577 3578 3579 3580 3581 3582 3583 3584 3585 3586 3587 3588 3589 3590 3591 3592 3593 3594 3595 3596 3597 3598 3599 3600 3601 3602 3603 3604 3605 3606 3607 3608 3609 3610 3611 3612 3613 3614 3615 3616 3617 3618 3619 3620 3621 3622 3623 3624 3625 3626 3627 3628 3629 3630 3631 3632 3633 3634 3635 3636 3637 3638 3639 3640 3641 3642 3643 3644 3645 3646 3647 3648 3649 3650 3651 3652 3653 3654 3655 3656 3657 3658 3659 3660 3661 3662 3663 3664 3665 3666 3667 3668 3669 3670 3671 3672 3673 3674 3675 3676 3677 3678 3679 3680 3681 3682 3683 3684 3685 3686 3687 3688 3689 3690 3691 3692 3693 3694 3695 3696 3697 3698 3699 3700 3701 3702 3703 3704 3705 3706 3707 3708 3709 3710 3711 3712 3713 3714 3715 3716 3717 3718 3719 3720 3721 3722 3723 3724 3725 3726 3727 3728 3729 3730 3731 3732 3733 3734 3735 3736 3737 3738 3739 3740 3741 3742 3743 3744 3745 3746 3747 3748 3749 3750 3751 3752 3753 3754 3755 3756 3757 3758 3759 3760 3761 3762 3763 3764 3765 3766 3767 3768 3769 3770 3771 3772 3773 3774 3775 3776 3777 3778 3779 3780 3781 3782 3783 3784 3785 3786 3787 3788 3789 3790 3791 3792 3793 3794 3795 3796 3797 3798 3799 3800 3801 3802 3803 3804 3805 3806 3807 3808 3809 3810 3811 3812 3813 3814 3815 3816 3817 3818 3819 3820 3821 3822 3823 3824 3825 3826 3827 3828 3829 3830 3831 3832 3833 3834 3835 3836 3837 3838 3839 3840 3841 3842 3843 3844 3845 3846 3847 3848 3849 3850 3851 3852 3853 3854 3855 3856 3857 3858 3859 3860 3861 3862 3863 3864 3865 3866 3867 3868 3869 3870 3871 3872 3873 3874 3875 3876 3877 3878 3879 3880 3881 3882 3883 3884 3885 3886 3887 3888 3889 3890 3891 3892 3893 3894 3895 3896 3897 3898 3899 3900 3901 3902 3903 3904 3905 3906 3907 3908 3909 3910 3911 3912 3913 3914 3915 3916 3917 3918 3919 3920 3921 3922 3923 3924 3925 3926 3927 3928 3929 3930 3931 3932 3933 3934 3935 3936 3937 3938 3939 3940 3941 3942 3943 3944 3945 3946 3947 3948 3949 3950 3951 3952 3953 3954 3955 3956 3957 3958 3959 3960 3961 3962 3963 3964 3965 3966 3967 3968 3969 3970 3971 3972 3973 3974 3975 3976 3977 3978 3979 3980 3981 3982 3983 3984 3985 3986 3987 3988 3989 3990 3991 3992 3993 3994 3995 3996 3997 3998 3999 4000 4001 4002 4003 4004 4005 4006 4007 4008 4009 4010 4011 4012 4013 4014 4015 4016 4017 4018 4019 4020 4021 4022 4023 4024 4025 4026 4027 4028 4029 4030 4031 4032 4033 4034 4035 4036 4037 4038 4039 4040 4041 4042 4043 4044 4045 4046 4047 4048 4049 4050 4051 4052 4053 4054 4055 4056 4057 4058 4059 4060 4061 4062 4063 4064 4065 4066 4067 4068 4069 4070 4071 4072 4073 4074 4075 4076 4077 4078 4079 4080 4081 4082 4083 4084 4085 4086 4087 4088 4089 4090 4091 4092 4093 4094 4095 4096 4097 4098 4099 4100 4101 4102 4103 4104 4105 4106 4107 4108 4109 4110 4111 4112 4113 4114 4115 4116 4117 4118 4119 4120 4121 4122 4123 4124 4125 4126 4127 4128 4129 4130 4131 4132 4133 4134 4135 4136 4137 4138 4139 4140 4141 4142 4143 4144 4145 4146 4147 4148 4149 4150 4151 4152 4153 4154 4155 4156 4157 4158 4159 4160 4161 4162 4163 4164 4165 4166 4167 4168 4169 4170 4171 4172 4173 4174 4175 4176 4177 4178 4179 4180 4181 4182 4183 4184 4185 4186 4187 4188 4189 4190 4191 4192 4193 4194 4195 4196 4197 4198 4199 4200 4201 4202 4203 4204 4205 4206 4207 4208 4209 4210 4211 4212 4213 4214 4215 4216 4217 4218 4219 4220 4221 4222 4223 4224 4225 4226 4227 4228 4229 4230 4231 4232 4233 4234 4235 4236 4237 4238 4239 4240 4241 4242 4243 4244 4245 4246 4247 4248 4249 4250 4251 4252 4253 4254 4255 4256 4257 4258 4259 4260 4261 4262 4263 4264 4265 4266 4267 4268 4269 4270 4271 4272 4273 4274 4275 4276 4277 4278 4279 4280 4281 4282 4283 4284 4285 4286 4287 4288 4289 4290 4291 4292 4293 4294 4295 4296 4297 4298 4299 4300 4301 4302 4303 4304 4305 4306 4307 4308 4309 4310 4311 4312 4313 4314 4315 4316 4317 4318 4319 4320 4321 4322 4323 4324 4325 4326 4327 4328 4329 4330 4331 4332 4333 4334 4335 4336 4337 4338 4339 4340 4341 4342 4343 4344 4345 4346 4347 4348 4349 4350 4351 4352 4353 4354 4355 4356 4357 4358 4359 4360 4361 4362 4363 4364 4365 4366 4367 4368 4369 4370 4371 4372 4373 4374"
           , "1166.6666666666658"
           , " 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624 52995624 0 3153"
           ]
```

## Loops from outside a function, and reductions of tuples along a flattened loop

A function given to `flatMap` can use a loop of any depth from outside it, or a flattened
one: a copy of each of its levels goes under the function's loop. A function inside a
function works too. A `reduce` of tuples, or of Booleans, along a flattened loop keeps its
eight accumulators and the elements not yet in them from row to row, as one of numbers does.

``` unison
use Nat + *

capturedAndTuples : Nat -> [Text]
capturedAndTuples n =
  m x = Nat.mod (x * 5 + 2) 7
  count j = builtin.Loop.expand (builtin.Loop.scalar j)
  deep = builtin.Loop.expand (builtin.Loop.map m (count 5))
  flat = builtin.Loop.flatten deep
  rows = builtin.Loop.expand (builtin.Loop.map m (count n))
  f = builtin.Loop.flatten rows
  pairs = builtin.Loop.map (x -> (x, Nat.toFloat x Float./ 3.0)) f
  comb a b = match a with
    (i, s) -> match b with
      (k, t) -> (mixC i k, Float.max s t)
  pair p = match p with
    (i, s) -> Nat.toText i Text.++ "," Text.++ Float.toText s
  nats l = match try do toSlots l with
    Right xs -> List.foldLeft (t x -> t Text.++ " " Text.++ (match x with
      Some v -> Nat.toText v
      None -> "_")) "" xs
    _ -> "raised"
  one shown l = match try do builtin.Loop.runOptional l with
    Right (Some v) -> shown v
    _ -> "none"
  [ nats (builtin.Loop.flatMap (x -> builtin.Loop.capture flat) (count 3)),
    nats (builtin.Loop.flatMap (x -> builtin.Loop.zipWith (a b -> a * 10 + b) (builtin.Loop.capture flat) (builtin.Loop.spread x (builtin.Loop.capture flat))) (count 3)),
    nats (builtin.Loop.flatMap (x -> builtin.Loop.reduce 0 (+) (builtin.Loop.capture deep)) (count 3)),
    nats (builtin.Loop.scan mixZ mixA (builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.capture flat) (count 3)))),
    nats (builtin.Loop.flatMap (x -> builtin.Loop.flatMap (y -> builtin.Loop.expand y) (builtin.Loop.map (v -> Nat.mod v 3) x)) (count n)),
    nats (builtin.Loop.flatMap (x -> builtin.Loop.takeThrough (j -> j Universal.>= 2) builtin.Loop.nats) (count 3)),
    one pair (builtin.Loop.reduce (0, -1.0e300) comb pairs),
    one pair (builtin.Loop.reduce (0, -1.0e300) comb (builtin.Loop.filter (p -> match p with (i, s) -> i Universal.>= 2) pairs)),
    one pair (builtin.Loop.reduce (0, -1.0e300) comb (builtin.Loop.flatten (builtin.Loop.flatten (builtin.Loop.map (x -> (x, 1.5)) (builtin.Loop.expand (builtin.Loop.map m rows)))))),
    one (b -> if b then "true" else "false") (builtin.Loop.reduce false (a b -> a || b) (builtin.Loop.map (x -> x Universal.>= 5) f))
  ]

> capturedAndTuples 9
> capturedAndTuples 0
> capturedAndTuples 1
> capturedAndTuples 200
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + capturedAndTuples : Nat -> [Text]

  Run `update` to apply these changes to your codebase.

    37 | > capturedAndTuples 9
           ⧩
           [ " 0 1 0 1 2 3 4 0 1 2 0 0 1 0 1 2 3 4 0 1 2 0 0 1 0 1 2 3 4 0 1 2 0"
           , " 0 10 0 10 20 30 40 0 10 20 0 1 11 1 11 21 31 41 1 11 21 1 2 12 2 12 22 32 42 2 12 22 2"
           , " 1 0 10 3 0 1 0 10 3 0 1 0 10 3 0"
           , " 0 1 1 4 22 157 1417 1417 4252 21262 21262 21262 63787 63787 191362 956812 6697687 60279187 60279187 180837562 904187812 904187812 904187812 2712563437 2712563437 3842723016 2033745898 1351319401 3571940021 3571940021 2125885472 2039492770 2039492770"
           , " 0 0 1 0 0 1 0 0 1"
           , " 0 1 2 0 1 2 0 1 2"
           , "69622461562,1.6666666666666667"
           , "95504062,1.6666666666666667"
           , "9863999225796037859,1.5"
           , "true"
           ]

    38 | > capturedAndTuples 0
           ⧩
           [ " 0 1 0 1 2 3 4 0 1 2 0 0 1 0 1 2 3 4 0 1 2 0 0 1 0 1 2 3 4 0 1 2 0"
           , " 0 10 0 10 20 30 40 0 10 20 0 1 11 1 11 21 31 41 1 11 21 1 2 12 2 12 22 32 42 2 12 22 2"
           , " 1 0 10 3 0 1 0 10 3 0 1 0 10 3 0"
           , " 0 1 1 4 22 157 1417 1417 4252 21262 21262 21262 63787 63787 191362 956812 6697687 60279187 60279187 180837562 904187812 904187812 904187812 2712563437 2712563437 3842723016 2033745898 1351319401 3571940021 3571940021 2125885472 2039492770 2039492770"
           , ""
           , " 0 1 2 0 1 2 0 1 2"
           , "0,-1.0e300"
           , "0,-1.0e300"
           , "0,-1.0e300"
           , "false"
           ]

    39 | > capturedAndTuples 1
           ⧩
           [ " 0 1 0 1 2 3 4 0 1 2 0 0 1 0 1 2 3 4 0 1 2 0 0 1 0 1 2 3 4 0 1 2 0"
           , " 0 10 0 10 20 30 40 0 10 20 0 1 11 1 11 21 31 41 1 11 21 1 2 12 2 12 22 32 42 2 12 22 2"
           , " 1 0 10 3 0 1 0 10 3 0 1 0 10 3 0"
           , " 0 1 1 4 22 157 1417 1417 4252 21262 21262 21262 63787 63787 191362 956812 6697687 60279187 60279187 180837562 904187812 904187812 904187812 2712563437 2712563437 3842723016 2033745898 1351319401 3571940021 3571940021 2125885472 2039492770 2039492770"
           , ""
           , " 0 1 2 0 1 2 0 1 2"
           , "1,0.3333333333333333"
           , "0,-1.0e300"
           , "1,1.5"
           , "false"
           ]

    40 | > capturedAndTuples 200
           ⧩
           [ " 0 1 0 1 2 3 4 0 1 2 0 0 1 0 1 2 3 4 0 1 2 0 0 1 0 1 2 3 4 0 1 2 0"
           , " 0 10 0 10 20 30 40 0 10 20 0 1 11 1 11 21 31 41 1 11 21 1 2 12 2 12 22 32 42 2 12 22 2"
           , " 1 0 10 3 0 1 0 10 3 0 1 0 10 3 0"
           , " 0 1 1 4 22 157 1417 1417 4252 21262 21262 21262 63787 63787 191362 956812 6697687 60279187 60279187 180837562 904187812 904187812 904187812 2712563437 2712563437 3842723016 2033745898 1351319401 3571940021 3571940021 2125885472 2039492770 2039492770"
           , " 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0"
           , " 0 1 2 0 1 2 0 1 2"
           , "3965449929273384670,1.6666666666666667"
           , "2091808312689998395,1.6666666666666667"
           , "15892213810992462418,1.5"
           , "true"
           ]
```

## Sides of any shape in a loop over pieces

A side of a loop over pieces can be a loop flattened more than once (its cursor has a row
at each level joined), and the sides can be combined in more than one way: a `zipWith` of
an `alignWith` and a third loop, an `alignWith` of a `zipWith`, a `zipExactWith` of two
combinations. A running value along the rows of a level starts again with that level's
segment.

``` unison
use Nat + *

sidesOfAnyShape : Nat -> Nat -> [Text]
sidesOfAnyShape n k =
  m x = Nat.mod (x * 5 + 2) 4
  w x = Nat.mod (x * 3 + 1) 5
  count j = builtin.Loop.expand (builtin.Loop.scalar j)
  rows = builtin.Loop.expand (builtin.Loop.map m (count n))
  deep = builtin.Loop.expand (builtin.Loop.map m rows)
  f2 = builtin.Loop.flatten (builtin.Loop.flatten deep)
  a = builtin.Loop.flatten rows
  b = builtin.Loop.flatten (builtin.Loop.map (x -> x * 10) (builtin.Loop.expand (builtin.Loop.map w (count k))))
  pair x y = x * 100 + y
  gappy = builtin.Loop.filter (x -> Boolean.not (Nat.eq (Nat.mod (x * 7 + k) 3) 0)) (count n)
  nats l = match try do toSlots l with
    Right xs -> List.foldLeft (t x -> t Text.++ " " Text.++ (match x with
      Some v -> Nat.toText v
      None -> "_")) "" xs
    _ -> "raised"
  one l = match try do builtin.Loop.runOptional l with
    Right (Some v) -> Nat.toText v
    _ -> "none"
  [ nats (builtin.Loop.zipWith pair f2 (count 20)),
    nats (builtin.Loop.zipWith pair f2 b),
    nats (builtin.Loop.alignWith (x -> x) (x -> x + 7) pair f2 b),
    nats (builtin.Loop.zipWith (+) (builtin.Loop.alignWith (x -> x) (x -> x + 7) pair a b) (count 12)),
    nats (builtin.Loop.alignWith (x -> x) (x -> x + 1000) (+) (builtin.Loop.zipWith pair a b) f2),
    nats (builtin.Loop.zipExactWith (+) (builtin.Loop.zipWith pair a b) (builtin.Loop.alignWith (x -> x) (x -> x) (+) b a)),
    nats (builtin.Loop.scan mixZ mixA (builtin.Loop.zipWith pair f2 b)),
    one (builtin.Loop.reduce 0 mixC (builtin.Loop.zipWith pair (builtin.Loop.scanLeft 1 (x y -> x * 3 + y) f2) (builtin.Loop.takeThrough (x -> x Universal.>= 30) b))),
    nats (builtin.Loop.zipWith pair (builtin.Loop.flatten (builtin.Loop.flatten (builtin.Loop.scanLeft 0 (+) deep))) b),
    nats (builtin.Loop.zipWith pair (builtin.Loop.flatten (builtin.Loop.flatten (builtin.Loop.broadcast (builtin.Loop.scanLeft 0 (+) rows) deep))) b),
    nats (builtin.Loop.zipWith pair (builtin.Loop.flatten (builtin.Loop.flatten (builtin.Loop.broadcast (builtin.Loop.takeThrough (x -> x Universal.>= 2) rows) deep))) b),
    -- two sides flattened from one loop's rows: each is at a row of its own
    nats (builtin.Loop.zipWith pair a (builtin.Loop.flatten (builtin.Loop.map (j -> j + 50) (builtin.Loop.expand (builtin.Loop.map w (count n)))))),
    nats (builtin.Loop.zipWith pair (builtin.Loop.flatten (builtin.Loop.expand (builtin.Loop.map m gappy))) (builtin.Loop.flatten (builtin.Loop.map (j -> j + 50) (builtin.Loop.expand (builtin.Loop.map w gappy)))))
  ]

> sidesOfAnyShape 9 6
> sidesOfAnyShape 0 6
> sidesOfAnyShape 40 3
> sidesOfAnyShape 300 500
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + sidesOfAnyShape : Nat -> Nat -> [Text]

  Run `update` to apply these changes to your codebase.

    39 | > sidesOfAnyShape 9 6
           ⧩
           [ " 0 101 2 103 204 5 106 7 108 209 10 111 12 113 14 115 216 17 118 19"
           , " 0 100 10 120 230 0 110 0 110 220 0"
           , " 0 100 10 120 230 0 110 0 110 220 0 1 0 1 0 1 2 0 1 0 1 2 0 1 0 1 0 1 2"
           , " 0 101 12 123 234 5 16 107 18 129 210 11"
           , " 0 101 10 121 232 0 11 100 11 122 200 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002"
           , ""
           , " 0 100 2110 508630 234478660 234478660 280176418 280176418 1789446344 3166822756 3166822756"
           , "3636243267587601160"
           , " 0 100 10 120 330 0 110 0 110 320 0"
           , " 0 0 110 120 130 0 10 100 110 120 0"
           , " 0 0 110 120 130 0 10 100 110 120 0"
           , " 50 150 51 152 253 50 51 150 51 152 250 50 51 152"
           , " 50 151 252 53 150 51 150 251 52 50 150"
           ]

    40 | > sidesOfAnyShape 0 6
           ⧩
           [ ""
           , ""
           , " 7 7 17 27 37 7 17 7 17 27 7"
           , " 7 8 19 30 41 12 23 14 25 36 17"
           , ""
           , ""
           , ""
           , "0"
           , ""
           , ""
           , ""
           , ""
           , ""
           ]

    41 | > sidesOfAnyShape 40 3
           ⧩
           [ " 0 101 2 103 204 5 106 7 108 209 10 111 12 113 14 115 216 17 118 19"
           , " 0 100 10 120 230 0 110"
           , " 0 100 10 120 230 0 110 0 1 2 0 1 0 1 0 1 2 0 1 0 1 2 0 1 0 1 0 1 2 0 1 0 1 2 0 1 0 1 0 1 2 0 1 0 1 2 0 1 0 1 0 1 2 0 1 0 1 2 0 1 0 1 0 1 2 0 1 0 1 2 0 1 0 1 0 1 2 0 1 0 1 2 0 1 0 1 0 1 2 0 1 0 1 2 0 1 0 1 0 1 2 0 1 0 1 2 0 1 0 1 0 1 2 0 1 0 1 2 0 1"
           , " 0 101 12 123 234 5 16 8 8 10 12 11"
           , " 0 101 10 121 232 0 11 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001"
           , ""
           , " 0 100 2110 508630 234478660 234478660 280176418"
           , "3636243267587601160"
           , " 0 100 10 120 330 0 110"
           , " 0 0 110 120 130 0 10"
           , " 0 0 110 120 130 0 10"
           , " 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52"
           , " 50 151 252 53 150 51 150 251 52 50 150 51 50 150 251 52 153 50 151 252 50 51 152 53 50 151 250 51 152 50 150 251 50 50 151 52 53 150 251"
           ]

    42 | > sidesOfAnyShape 300 500
           ⧩
           [ " 0 101 2 103 204 5 106 7 108 209 10 111 12 113 14 115 216 17 118 19"
           , " 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120"
           , " 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 0 100 10 120 230 0 110 0 110 220 0 100 10 120 30 100 210 0 110 20 100 200 10 120 30 100 10 100 210 20 100 0 110 220 30 100 10 100 10 120 200 0 110 20 130 200 10 100 10 120 0 100 210 20 130 0 110 200 10 120 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27"
           , " 0 101 12 123 234 5 16 107 18 129 210 11"
           , " 0 101 10 121 232 0 11 100 11 122 200 1 10 121 30 101 212 0 11 120 1 102 210 21 30 101 10 101 212 20 1 100 11 122 230 1 10 101 10 121 202 0 11 120 31 102 210 1 10 121 0 101 212 20 31 100 11 102 210 21 0 101 10 121 232 0 11 100 11 122 200 1 10 121 30 101 212 0 11 120 1 102 210 21 30 101 10 101 212 20 1 100 11 122 230 1 10 101 10 121 202 0 11 120 31 102 210 1 10 121 0 101 212 20 31 100 11 102 210 21 0 101 10 121 232 0 11 100 11 122 200 1 10 121 30 101 212 0 11 120 1 102 210 21 30 101 10 101 212 20 1 100 11 122 230 1 10 101 10 121 202 0 11 120 31 102 210 1 10 121 0 101 212 20 31 100 11 102 210 21 0 101 10 121 232 0 11 100 11 122 200 1 10 121 30 101 212 0 11 120 1 102 210 21 30 101 10 101 212 20 1 100 11 122 230 1 10 101 10 121 202 0 11 120 31 102 210 1 10 121 0 101 212 20 31 100 11 102 210 21 0 101 10 121 232 0 11 100 11 122 200 1 10 121 30 101 212 0 11 120 1 102 210 21 30 101 10 101 212 20 1 100 11 122 230 1 10 101 10 121 202 0 11 120 31 102 210 1 10 121 0 101 212 20 31 100 11 102 210 21 0 101 10 121 232 0 11 100 11 122 200 1 10 121 30 101 212 0 11 120 1 102 210 21 30 101 10 101 212 20 1 100 11 122 230 1 10 101 10 121 202 0 11 120 31 102 210 1 10 121 0 101 212 20 31 100 11 102 210 21 0 101 10 121 232 0 11 100 11 122 200 1 10 121 30 101 212 0 11 120 1 102 210 21 30 101 10 101 212 20 1 100 11 122 230 1 10 101 10 121 202 0 11 120 31 102 210 1 10 121 0 101 212 20 31 100 11 102 210 21 0 101 10 121 232 0 11 100 11 122 200 1 10 121 30 101 212 0 11 120 1 102 210 21 30 101 10 101 212 20 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001 1000 1001 1000 1001 1002 1000 1001 1000 1001 1002 1000 1001"
           , ""
           , " 0 100 2110 508630 234478660 234478660 280176418 280176418 1789446344 3166822756 3166822756 876214248 1220630034 2114062186 108774496 388837316 491752998 491752998 1303230268 1892833456 2502402708 2736106140 1623654102 458614766 2205696980 963461592 3052824258 3732319926 3643626016 3359778612 1005635640 1005635640 3202144454 3396431346 1023881928 3936804716 1068520422 24240122 509042572 2420175684 4122807884 4122807884 607475722 3431668142 2312187624 3769268784 1845233146 1524674990 1953403728 2618863304 2618863304 2405514092 3404118382 2129900210 1853173756 1853173756 1529507066 3446977634 3667053588 3291619148 3291619148 190485264 4000190554 1973249330 3429841904 3429841904 2080816798 2080816798 299011796 3015183376 3015183376 461469940 1100934158 3332127142 1396292780 1481974640 1141065730 1141065730 3067423272 1210302588 2752651712 6741640 141574450 4054671498 2521825536 80791908 1696630078 1720229394 2662069356 1770661216 3715586244 3715586244 805806498 3173347566 300673236 305778392 2126378946 2200405942 3258851832 3699243760 1633030840 1633030840 122562886 730111050 1580423156 2389493244 2934717878 1467774026 758483484 2405893332 2405893332 2548222680 3354891786 111609774 3360347368 3360347368 3902393526 1491708382 1261104960 3278584760 3278584760 1865540572 521646358 1162720814 3438350780 3438350780 3961278394 3961278394 3564164096 4133303516 4133303516 1865318688 516986794 39765890 2425719320 2238278972 1717609598 1717609598 1634599220 2594058600 1714735884 414322324 110834222 941243846 1581299788 13677584 287229274 1898509326 408509400 3863983532 3566576752 3566576752 2234447134 1843675530 795057664 892800612 1568943678 1825066770 3966663812 2483239100 3641433924 3641433924 1598012962 1094022022 2071906336 1905752808 1366103314 4003826566 2475979272 4005517824 4005517824 1950198372 694761286 2715408970 52137460 52137460 2932444178 3384043770 2345442444 2610913348 2610913348 807572936 4074129778 2612733130 1879130280 1879130280 2970931574 2970931574 3740848972 446955208 446955208 3938650988 1107292134 569432062 375617444 2484662312 2365780634 2365780634 3146477408 156554868 1402757496 4160007616 1460814026 4163829410 590523576 2731121884 1518984726 373252010 2520273764 252009240 3409217084 3409217084 1817698874 2741286598 4009725260 2795893008 2879178330 3189226766 2549252656 189566888 3001878256 3001878256 1990131102 4285963874 1945074284 2585707508 2760250126 759494242 3064477204 4099598668 4099598668 3680578832 3335461922 3609952646 1599802912 1599802912 1369125390 3558434998 1712690936 441655280 441655280 2873365460 211132526 3638298630 2218423220 2218423220 645259986 645259986 868536248 772396244 772396244 632822488 404370370 2963978778 414079056 1625511732 1440639318 1440639318 553709484 1227252384 1864593412 377648908 3635659782 20679198 1261431108 144582344 3036229234 396720102 3810405904 1607819428 1049157928 1049157928 4230635510 1694453666 282458552 939594204 2551609110 1772322986 2859044348 1834920628 1363764412 1363764412 744224442 448431070 1076392408 2136626208 1919477418 3562871774 1805863232 1421342136 1421342136 2221927900 3423742878 2934504546 1401507948 1401507948 495611306 1171638290 3129567620 2606519740 2606519740 4219425024 2708579594 4227620578 3312901600 3312901600 2006813390 2006813390 1124127812 1819126272 1819126272 572160612 3425438270 896902358 3171436316 1803539808 3376015282 3376015282 3070035224 1317392620 2802911664 2981113208 2473835234 3488804666 2363687152 2654715092 4209409390 4277697474 1319339740 2553321808 2116575284 2116575284 3906669906 559543070 4067356228 1494815688 1326358386 310063334 2216362728 1567472864 1491393448 1491393448 3180437622 1548923642 542144868 2651727468 4146669286 256871162 1099327116 2944830020 2944830020 3500314568 458650810 1624814046 3169671128 3169671128 417650150 4268953102 3748669232 1486152872 1486152872 2363983948 2399022662 2638843998 1031338540 1031338540 292550762 292550762 229209072 2296953164 2296953164 2126085392 1698120282 1225094962 1716348680 1388701100 527611054 527611054 637926052 385164376 108628348 610294788 4226255966 620438774 3487026876 812732928 4182489610 3161788990 3968270536 3785302044 636499552 636499552 3227447630 1670230074 3099786736 286876116 1729431150 4018277570 2779450356 4127605036 1607210676 1607210676 3006241234 2996806326 482403344 170212824 3574469314 1208793782 3909832952 1671903728 1671903728 1045200340 1942679158 2340434170 967962468 967962468 3466308034 2715085226 1182214908 1445951412 1445951412 2873425080 212384546 3940035450 3880143768 3880143768 2813280934 2813280934 3259795900 3050915256 3050915256 3348610524 1601344278 3671881774 646488852 1095240472 1534738250 1534738250 4169704272 3454150628 2794541672 3919713712 709609338 3512126034 3786290600 835199308 359316294 3503098458 1630668500 2432899080 3681410732 3681410732 1842952938 993426934 469500860 4175359744 1783208714 1942666046 2141281312 652720792 4043000032 4043000032 149809614 1847226898 1089883356 3251529060 3857600830 2283653650 712086404 4109098940 4109098940 1295166208 4099094482 559149238 4204030480 4204030480 1377800254 2742088166 1749276648 668877280 668877280 1300347204 1537487518 1167304502 1256463652 1256463652 2800560258 2800560258 448526504 231692868 231692868 3620593608 3018021746 1493767882 925527616 1347457188 343793286 343793286 2963872284 1259679376 4087451508 2685515132 561242934 2115561038 200204468 1586392504 3249471522 308747030 1133480960 3523046420 3757693976 3757693976 1521680678 1046281042 3693601448 3679516236 4255396934 636291930 477228652 3342955556 495381804 495381804 2105196394 413706254 603150024 1344991248 2475012442 3556261902 1667055920 2328518312 2328518312 4175712844 1333483470 3133214738 1725260508 1725260508 3325450330 2065720770 430463220 662421036 662421036 2642160 55485370 487072402 1202078160 1202078160 3666268414 3666268414 2791467956 2676722160 2676722160 1150242260 2680250990 1695394310 339837836 3882895696 2611515746 2611515746 1619362312 1969345372 701428640 2100010600 1150549650 2404558826 649200352 1640251972 85553054 16294770 2565131084 2091159360 3711203748 3711203748 4132242178 1252667214 3398256052 149666488 3142996258 382055446 3728197080 847331536 477529752 477529752 2454860198 1865020330 1439001812 1514109148 1731521046 143379370 3010966780 4088488372 4088488372 1447409336 3768941930 4202763790 1704688840 1704688840 3074078998 50064446 1051353376 4268060568 4268060568 3181682364 2390820214 662054030 264230044 264230044 2560264986 2560264986 3177846240 1270853564 1270853564 2038496000 4153710346 316813538 2145756664 1800359964 2037300958 2037300958 3566913044 214546760 174225900 1145109364 2572460174 1487611430 549984044 3172610544 2200311994 4176046702 1474037688 306003084 1377077840 1377077840 3686492030 2245347562 3822215136 3761063748 1672927390 1250956402 500280676 308558748 3472973860 3472973860 3023044482 3685739494 4200301056 693543624 1679514226 2574910438 2533511656 690953184 690953184 1442636612 1759625126 3425153450 611853012 611853012 2075529586 3358676058 1812720492 3073941796 3073941796 3681977768 12121810 2921356330 2420504712 2420504712 2355596758 2355596758 895840812 4223774376 4223774376 2870092364 142397510 4253028958 1736728708 1190119432 2824074746 2824074746 1350261056 3821095764 3536069976 624852896 237008938 1284579330 1049927832 582096828 3634098806 309419786 1416711236 2250585848 1396189468 1396189468 3615194522 867917606 1403366444 2903781104 849861050 3318346606 965802000 830048136 2136820944 2136820944 4085993470 22007746 1449054540 1250285780 486197614 3236440002 3540730612 2912553004 2912553004 1307601648 744480130 458914278 3812509696 3812509696 751052910 524506390 2424699608 237053392 237053392 403091636 4169957070 4232274022 1163171988 1163171988 3657938994 3657938994 950666136 2631938484 2631938484 738657976 2626915618 1726471546 2235549232 2668796948 2577051062 2577051062 2592601740 3217456256 2463613156 66397676 1394351206 1031191678 2773150244 3352417960 1681300434 2933938246 2532387824 748685700 161970440 161970440 1435728982 1796288770 2199432600 3999288508 2380680054 1775321098 2922004700 4123463572 4241450908 4241450908 1057780250 419317310 2067635640 193203712 4057277962 3764051518 1735670560 1684777368 1684777368 3632801980 401276414 3567431106 3386582860 3386582860 1110502666 2929937778 1399151204 2187991196 2187991196 1699566304 1331154026 2980540482 3934595008 3934595008 1962103086 1962103086 4128052516 3699993568 3699993568 669365060 1171764382 3222341942 3289330172 4025368384 2462975250 2462975250 3151651064 368674764 1089183632 2970939736 2260192322 3540470426 1220331216 473438644 1352276942 1224725794 213483964 162907952 2679727380 2679727380 3809231538 538895742 2807869220 1740997544 2201210066 61591878 1293429448 2478851776 1882117000 1882117000 3630996694 2841976410 3021468228 427982156 397690694 2626418266 3615176044 3674032932 3674032932 4041211816 543125530 793310270 895550392 895550392 348141126 2165638254 2528730384 3833633928 3833633928 1761273644 2627008166 1748775614 3026673932 3026673932 3175008202 3175008202 1597143504 4260616236 4260616236 1685371632 1033065914 4155749522 97650408 2447862924 4053107470 4053107470 2383553412 3236409400 1978227804 2995367140 2773167806 2613510486 510349724 3796046816 2407571818 2885598366 3656134824 3872639740 1011507264 1011507264 204806062 125160346 3339813840 1287683764 1271555278 2179540514 2820677844 1178527756 143227796 143227796 1588571954 706940694 4122894832 4013386168 2676730914 1152001814 2717201624 2010562512 2010562512 396139188 3565841110 170597466 1576265796 1576265796 462390050 734816522 2546245084 3759709332"
           , "3636243267587601160"
           , " 0 100 10 120 330 0 110 0 110 320 0 100 10 120 30 100 310 0 110 20 100 300 10 120 30 100 10 100 310 20 100 0 110 320 30 100 10 100 10 120 300 0 110 20 130 300 10 100 10 120 0 100 310 20 130 0 110 300 10 120 0 100 10 120 330 0 110 0 110 320 0 100 10 120 30 100 310 0 110 20 100 300 10 120 30 100 10 100 310 20 100 0 110 320 30 100 10 100 10 120 300 0 110 20 130 300 10 100 10 120 0 100 310 20 130 0 110 300 10 120 0 100 10 120 330 0 110 0 110 320 0 100 10 120 30 100 310 0 110 20 100 300 10 120 30 100 10 100 310 20 100 0 110 320 30 100 10 100 10 120 300 0 110 20 130 300 10 100 10 120 0 100 310 20 130 0 110 300 10 120 0 100 10 120 330 0 110 0 110 320 0 100 10 120 30 100 310 0 110 20 100 300 10 120 30 100 10 100 310 20 100 0 110 320 30 100 10 100 10 120 300 0 110 20 130 300 10 100 10 120 0 100 310 20 130 0 110 300 10 120 0 100 10 120 330 0 110 0 110 320 0 100 10 120 30 100 310 0 110 20 100 300 10 120 30 100 10 100 310 20 100 0 110 320 30 100 10 100 10 120 300 0 110 20 130 300 10 100 10 120 0 100 310 20 130 0 110 300 10 120 0 100 10 120 330 0 110 0 110 320 0 100 10 120 30 100 310 0 110 20 100 300 10 120 30 100 10 100 310 20 100 0 110 320 30 100 10 100 10 120 300 0 110 20 130 300 10 100 10 120 0 100 310 20 130 0 110 300 10 120 0 100 10 120 330 0 110 0 110 320 0 100 10 120 30 100 310 0 110 20 100 300 10 120 30 100 10 100 310 20 100 0 110 320 30 100 10 100 10 120 300 0 110 20 130 300 10 100 10 120 0 100 310 20 130 0 110 300 10 120 0 100 10 120 330 0 110 0 110 320 0 100 10 120 30 100 310 0 110 20 100 300 10 120 30 100 10 100 310 20 100 0 110 320 30 100 10 100 10 120 300 0 110 20 130 300 10 100 10 120 0 100 310 20 130 0 110 300 10 120 0 100 10 120 330 0 110 0 110 320 0 100 10 120 30 100 310 0 110 20 100 300 10 120 30 100 10 100 310 20 100 0 110 320 30 100 10 100 10 120 300 0 110 20 130 300 10 100 10 120 0 100 310 20 130 0 110 300 10 120 0 100 10 120 330 0 110 0 110 320 0 100 10 120 30 100 310 0 110 20 100 300 10 120 30 100 10 100 310 20 100 0 110 320 30 100 10 100 10 120 300 0 110 20 130 300 10 100 10 120 0 100 310 20 130 0 110 300 10 120 0 100 10 120 330 0 110 0 110 320 0 100 10 120 30 100 310 0 110 20 100 300 10 120 30 100 10 100 310 20 100 0 110 320 30 100 10 100 10 120 300 0 110 20 130 300 10 100 10 120 0 100 310 20 130 0 110 300 10 120 0 100 10 120 330 0 110 0 110 320 0 100 10 120 30 100 310 0 110 20 100 300 10 120 30 100 10 100 310 20 100 0 110 320 30 100 10 100 10 120 300 0 110 20 130 300 10 100 10 120 0 100 310 20 130 0 110 300 10 120 0 100 10 120 330 0 110 0 110 320 0 100 10 120 30 100 310 0 110 20 100 300 10 120 30 100 10 100 310 20 100 0 110 320 30 100 10 100 10 120 300 0 110 20 130 300 10 100 10 120 0 100 310 20 130 0 110 300 10 120 0 100 10 120 330 0 110 0 110 320 0 100 10 120 30 100 310 0 110 20 100 300 10 120 30 100 10 100 310 20 100 0 110 320 30 100 10 100 10 120 300 0 110 20 130 300 10 100 10 120 0 100 310 20 130 0 110 300 10 120 0 100 10 120 330 0 110 0 110 320 0 100 10 120 30 100 310 0 110 20 100 300 10 120 30 100 10 100 310 20 100 0 110 320 30 100 10 100 10 120 300 0 110 20 130 300 10 100 10 120 0 100 310 20 130 0 110 300 10 120"
           , " 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20"
           , " 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20 0 0 110 120 130 0 10 100 110 120 0 0 10 20 130 100 110 0 10 120 100 100 10 20 30 0 110 100 110 20 0 100 110 120 30 0 10 0 110 120 100 0 10 120 130 100 10 0 10 20 100 100 110 20 30 100 110 100 10 20"
           , " 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52 50 150 51 152 253 50 51 150 51 152 250 50 51 152 53 150 251 50 51 152 50 150 251 52 53 150 51 150 251 52"
           , " 50 150 51 50 150 251 52 153 50 151 252 50 51 152 53 50 151 250 51 152 50 150 251 50 50 151 52 53 150 251 52 150 51 152 253 50 51 150 51 52 150 250 51 150 50 151 252 53 50 151 52 50 151 252 53 150 51 150 251 52 50 150 51 50 150 251 52 153 50 151 252 50 51 152 53 50 151 250 51 152 50 150 251 50 50 151 52 53 150 251 52 150 51 152 253 50 51 150 51 52 150 250 51 150 50 151 252 53 50 151 52 50 151 252 53 150 51 150 251 52 50 150 51 50 150 251 52 153 50 151 252 50 51 152 53 50 151 250 51 152 50 150 251 50 50 151 52 53 150 251 52 150 51 152 253 50 51 150 51 52 150 250 51 150 50 151 252 53 50 151 52 50 151 252 53 150 51 150 251 52 50 150 51 50 150 251 52 153 50 151 252 50 51 152 53 50 151 250 51 152 50 150 251 50 50 151 52 53 150 251 52 150 51 152 253 50 51 150 51 52 150 250 51 150 50 151 252 53 50 151 52 50 151 252 53 150 51 150 251 52 50 150 51 50 150 251 52 153 50 151 252 50 51 152 53 50 151 250 51 152 50 150 251 50 50 151 52 53 150 251 52 150 51 152 253 50 51 150 51 52 150 250 51 150 50 151 252 53 50 151 52 50 151 252 53 150 51 150 251 52"
           ]
```

## A scan in order along a side's rows, and rows that end at a cut

A `scan` whose function isn't known to be associative runs in order. Along the rows of a
side of a loop over pieces, or along part of a side, its running value is carried from
piece to piece. `index` along rows with no last slot counts the slots each row ran. A side
whose rows have no last slot and end at a `takeThrough` of their own can be combined with
another loop: the loop over a piece's slots leaves where the row ends, and the next row
follows. (A row with a length keeps it: the slots after its cut are empty.) Rows of such
rows are joined the same way: each slot's number in the whole is carried through every level.

`scan`'s order is the same however many slots follow a slot, so the scan of a loop that
ends at a `takeThrough` is the scan of a loop of that many slots.

``` unison
use Nat + *

scansAlongRows : Nat -> Nat -> [Text]
scansAlongRows n k =
  m x = Nat.mod (x * 5 + 2) 4
  w x = Nat.mod (x * 3 + 1) 5
  count j = builtin.Loop.expand (builtin.Loop.scalar j)
  rows = builtin.Loop.expand (builtin.Loop.map m (count n))
  deep = builtin.Loop.expand (builtin.Loop.map m rows)
  b = builtin.Loop.flatten (builtin.Loop.map (x -> x * 10) (builtin.Loop.expand (builtin.Loop.map w (count k))))
  ord a c = a * 1000003 + c
  pair x y = x * 7 + y
  cutBy = builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.map (e -> Nat.mod e 1000) (builtin.Loop.takeThrough (e -> Nat.mod e 1000 Universal.>= m (e Nat./ 1000)) (builtin.Loop.zipWith (j v -> j + v * 1000) builtin.Loop.nats (builtin.Loop.spread x builtin.Loop.nats)))) (count n))
  cutSized = builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.takeThrough (j -> j Universal.>= 1) (builtin.Loop.expand (builtin.Loop.map m x))) (count n))
  hundreds x y = x * 100 + y
  aligned p q = builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.alignWith (v -> v) (v -> v + 50) hundreds (builtin.Loop.takeThrough (j -> j Universal.>= p) builtin.Loop.nats) (builtin.Loop.takeThrough (j -> j Universal.>= q) builtin.Loop.nats)) (count n))
  cutTwice = builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.flatten (builtin.Loop.flatMap (y -> builtin.Loop.takeThrough (j -> j Universal.>= 1) builtin.Loop.nats) (builtin.Loop.expand (builtin.Loop.map m x)))) (count n))
  cutThrice = builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.flatten (builtin.Loop.flatMap (y -> builtin.Loop.flatten (builtin.Loop.flatMap (z -> builtin.Loop.takeThrough (j -> j Universal.>= 1) builtin.Loop.nats) (count 3))) (count 2))) (count n))
  cutRows = builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.takeThrough (j -> j Universal.>= 2) builtin.Loop.nats) (count n))
  nats l = match try do toSlots l with
    Right xs -> List.foldLeft (t x -> t Text.++ " " Text.++ (match x with
      Some v -> Nat.toText v
      None -> "_")) "" xs
    _ -> "raised"
  [ nats (builtin.Loop.zipWith pair (builtin.Loop.flatten (builtin.Loop.broadcast (builtin.Loop.scan mixZ mixA (builtin.Loop.map m (count n))) rows)) b),
    nats (builtin.Loop.zipWith pair (builtin.Loop.flatten (builtin.Loop.flatten (builtin.Loop.broadcast (builtin.Loop.scan mixZ mixA rows) deep))) b),
    nats (builtin.Loop.zipWith pair (builtin.Loop.flatten (builtin.Loop.scan mixZ mixA rows)) b),
    nats (builtin.Loop.zipWith pair (builtin.Loop.zipWith (+) (builtin.Loop.scan mixZ mixA (count n)) (count 11)) b),
    nats (builtin.Loop.index cutRows),
    nats (builtin.Loop.zipWith (x y -> x * 100 + y) cutRows (builtin.Loop.takeThrough (j -> j Universal.>= 7) builtin.Loop.nats)),
    nats (builtin.Loop.zipWith hundreds cutRows b),
    nats (builtin.Loop.zipWith hundreds cutSized b),
    nats (builtin.Loop.zipWith hundreds cutRows cutBy),
    nats (builtin.Loop.alignWith (x -> x) (x -> x + 7) hundreds cutRows b),
    nats (builtin.Loop.scanLeft 1 (a c -> a * 3 + c) (builtin.Loop.zipWith hundreds cutBy b)),
    nats (builtin.Loop.map (x -> x) (builtin.Loop.reduce 0 (a c -> a * 31 + c) (builtin.Loop.zipWith hundreds cutBy b))),
    nats (builtin.Loop.index (builtin.Loop.zipWith hundreds cutBy cutSized)),
    nats (builtin.Loop.zipWith hundreds b cutBy),
    -- a row that ends where the last of two cut loops does
    nats (builtin.Loop.zipWith hundreds (builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.alignWith (v -> v) (v -> v + 50) hundreds (builtin.Loop.takeThrough (j -> j Universal.>= 2) builtin.Loop.nats) (builtin.Loop.takeThrough (j -> j Universal.>= 4) builtin.Loop.nats)) (count n))) b),
    nats (builtin.Loop.zipWith hundreds (aligned 4 2) b),
    nats (builtin.Loop.zipWith hundreds (aligned 3 3) b),
    nats (builtin.Loop.index (builtin.Loop.zipWith hundreds (aligned 0 1) b)),
    -- one that ends where the first of two does, and one cut twice
    nats (builtin.Loop.zipWith hundreds (builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.zipWith hundreds (builtin.Loop.takeThrough (j -> j Universal.>= 2) builtin.Loop.nats) (builtin.Loop.takeThrough (j -> j Universal.>= 4) builtin.Loop.nats)) (count n))) b),
    nats (builtin.Loop.zipWith hundreds (builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.takeThrough (j -> j Universal.>= 3) (builtin.Loop.takeThrough (j -> j Universal.>= 5) builtin.Loop.nats)) (count n))) b),
    -- a takeThrough of the two aligned: it ends the row before the last of them does
    nats (builtin.Loop.zipWith hundreds (builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.takeThrough (v -> v Universal.>= 303) (builtin.Loop.alignWith (v -> v) (v -> v + 50) hundreds (builtin.Loop.takeThrough (j -> j Universal.>= 1) builtin.Loop.nats) (builtin.Loop.takeThrough (j -> j Universal.>= 6) builtin.Loop.nats))) (count n))) b),
    -- rows of rows that end at a cut
    nats (builtin.Loop.zipWith hundreds (builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.flatten (builtin.Loop.flatMap (y -> builtin.Loop.takeThrough (j -> j Universal.>= 2) builtin.Loop.nats) (count 2))) (count n))) b),
    -- seven levels joined: a running value carried over six loops
    Nat.toText (List.size (Optional.getOrElse [] (match try do toSlots (builtin.Loop.flatten (builtin.Loop.flatten (builtin.Loop.flatten (builtin.Loop.flatten (builtin.Loop.flatten (builtin.Loop.flatten (builtin.Loop.expand (builtin.Loop.map m (builtin.Loop.expand (builtin.Loop.map m (builtin.Loop.expand (builtin.Loop.map m (builtin.Loop.expand (builtin.Loop.map m (builtin.Loop.expand (builtin.Loop.map m rows)))))))))))))))) with
      Right xs -> Some xs
      _ -> None))),
    -- rows of rows with no last slot: each slot's number is carried through every level
    nats (builtin.Loop.index cutTwice),
    nats (builtin.Loop.index cutThrice),
    nats (builtin.Loop.zipWith hundreds (builtin.Loop.index cutTwice) cutTwice),
    nats (builtin.Loop.zipWith hundreds (builtin.Loop.index cutTwice) cutRows),
    nats (builtin.Loop.scan mixZ mixA cutTwice),
    -- beside a loop with no length at all: it ends with the rows
    nats (builtin.Loop.zipWith hundreds cutTwice builtin.Loop.nats),
    nats (builtin.Loop.zipWith hundreds cutRows builtin.Loop.nats),
    -- a scan's order doesn't depend on how many slots follow: of rows that end at a cut, and
    -- of a loop that does, it is the scan of the slots that ran
    nats (builtin.Loop.scan mixZ mixA cutRows),
    nats (builtin.Loop.scan mixZ mixA (builtin.Loop.takeThrough (j -> j Universal.>= n + 3) builtin.Loop.nats)),
    nats (builtin.Loop.scan mixZ mixA (count (n + 4))),
    nats (builtin.Loop.map (x -> x) (builtin.Loop.reduce 0 (a c -> a * 31 + c) (builtin.Loop.scan mixZ mixA (builtin.Loop.takeThrough (j -> j Universal.>= n + 3) builtin.Loop.nats)))),
    nats (builtin.Loop.map (x -> x) (builtin.Loop.reduce 0 (a c -> a * 31 + c) (builtin.Loop.scan mixZ mixA (count (n + 4)))))
  ]

> scansAlongRows 9 6
> scansAlongRows 0 6
> scansAlongRows 40 3
> scansAlongRows 300 500
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + scansAlongRows : Nat -> Nat -> [Text]

  Run `update` to apply these changes to your codebase.

    73 | > scansAlongRows 9 6
           ⧩
           [ " 14 14 129 139 149 364 1844 1834 12869 12879 12859"
           , " 0 0 17 27 37 0 10 7 17 27 0"
           , " 0 7 10 27 79 0 10 7 10 27 49"
           , " 0 14 73 405 3362 36414 473021 7094633 120608050"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26"
           , " 0 101 202 3 104 205 6 107"
           , " 0 100 210 20 130 200 10 100 210 20 100"
           , " 0 100 10 120 30 0 110 0 110 20 0"
           , " 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102"
           , " 0 100 210 20 130 200 10 100 210 20 100 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2"
           , " 3 109 537 1631 5023 15269 46117 138351 415063 1245309 3735927"
           , " 6793173482955082844"
           , " 0 1 2 3 4 5 6 7 8 9 10 11"
           , " 0 1 1002 2000 3001 2 1003 0 1000 2001 0"
           , " 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0"
           , " 0 10100 20210 320 430 0 10110 20200 310 420 0"
           , " 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200"
           , " 0 1 2 3 4 5 6 7 8 9 10"
           , " 0 10100 20210 20 10130 20200 10 10100 20210 20 10100"
           , " 0 100 210 320 30 100 210 300 10 120 200"
           , " 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300"
           , " 0 100 210 20 130 200 10 100 210 20 100"
           , "480"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107"
           , " 0 101 200 301 400 501 600 701 800 901 1000 1101 1200 1301 1400 1501 1600 1701 1800 1901 2000 2101 2200 2301 2400 2501 2600 2701"
           , " 0 101 202 300 401 502 600 701 802 900 1001 1102 1200 1301 1402 1500 1601 1702 1800 1901 2002 2100 2201 2302 2400 2501 2602"
           , " 0 1 1 4 4 13 13 40 40 121 121 364 364 1093 1093 3280 3280 9841 9841 29524 29524 88573 88573 265720 265720 797161 797161 2391484"
           , " 0 101 2 103 4 105 6 107 8 109 10 111 12 113 14 115 16 117 18 119 20 121 22 123 24 125 26 127"
           , " 0 101 202 3 104 205 6 107 208 9 110 211 12 113 214 15 116 217 18 119 220 21 122 223 24 125 226"
           , " 0 1 7 7 22 112 112 337 1687 1687 5062 25312 25312 75937 379687 379687 1139062 5695312 5695312 17085937 85429687 85429687 256289062 1281445312 1281445312 3844335937 2041810503"
           , " 0 1 7 52 472 5197 67567 1013512 17229712 327364537 2579687991 3498248956 1556877992"
           , " 0 1 7 52 472 5197 67567 1013512 17229712 327364537 2579687991 3498248956 1556877992"
           , " 135100111429986"
           , " 135100111429986"
           ]

    74 | > scansAlongRows 0 6
           ⧩
           [ ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , " 7 7 17 27 37 7 17 7 17 27 7"
           , ""
           , " 0"
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , "0"
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , " 0 1 7 52"
           , " 0 1 7 52"
           , " 1230"
           , " 1230"
           ]

    75 | > scansAlongRows 40 3
           ⧩
           [ " 14 14 129 139 149 364 1844"
           , " 0 0 17 27 37 0 10"
           , " 0 7 10 27 79 0 10"
           , " 0 14 73 405 3362 36414 473021"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119"
           , " 0 101 202 3 104 205 6 107"
           , " 0 100 210 20 130 200 10"
           , " 0 100 10 120 30 0 110"
           , " 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1"
           , " 0 100 210 20 130 200 10 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2"
           , " 3 109 537 1631 5023 15269 46117"
           , " 94785034870"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49"
           , " 0 1 1002 2000 3001 2 1003"
           , " 0 10100 20210 5320 5430 0 10110"
           , " 0 10100 20210 320 430 0 10110"
           , " 0 10100 20210 30320 30 10100 20210"
           , " 0 1 2 3 4 5 6"
           , " 0 10100 20210 20 10130 20200 10"
           , " 0 100 210 320 30 100 210"
           , " 0 10100 5210 5320 5430 5500 5610"
           , " 0 100 210 20 130 200 10"
           , "2000"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374 375 376 377 378 379 380 381 382 383 384 385 386 387 388 389 390 391 392 393 394 395 396 397 398 399 400 401 402 403 404 405 406 407 408 409 410 411 412 413 414 415 416 417 418 419 420 421 422 423 424 425 426 427 428 429 430 431 432 433 434 435 436 437 438 439 440 441 442 443 444 445 446 447 448 449 450 451 452 453 454 455 456 457 458 459 460 461 462 463 464 465 466 467 468 469 470 471 472 473 474 475 476 477 478 479"
           , " 0 101 200 301 400 501 600 701 800 901 1000 1101 1200 1301 1400 1501 1600 1701 1800 1901 2000 2101 2200 2301 2400 2501 2600 2701 2800 2901 3000 3101 3200 3301 3400 3501 3600 3701 3800 3901 4000 4101 4200 4301 4400 4501 4600 4701 4800 4901 5000 5101 5200 5301 5400 5501 5600 5701 5800 5901 6000 6101 6200 6301 6400 6501 6600 6701 6800 6901 7000 7101 7200 7301 7400 7501 7600 7701 7800 7901 8000 8101 8200 8301 8400 8501 8600 8701 8800 8901 9000 9101 9200 9301 9400 9501 9600 9701 9800 9901 10000 10101 10200 10301 10400 10501 10600 10701 10800 10901 11000 11101 11200 11301 11400 11501 11600 11701 11800 11901"
           , " 0 101 202 300 401 502 600 701 802 900 1001 1102 1200 1301 1402 1500 1601 1702 1800 1901 2002 2100 2201 2302 2400 2501 2602 2700 2801 2902 3000 3101 3202 3300 3401 3502 3600 3701 3802 3900 4001 4102 4200 4301 4402 4500 4601 4702 4800 4901 5002 5100 5201 5302 5400 5501 5602 5700 5801 5902 6000 6101 6202 6300 6401 6502 6600 6701 6802 6900 7001 7102 7200 7301 7402 7500 7601 7702 7800 7901 8002 8100 8201 8302 8400 8501 8602 8700 8801 8902 9000 9101 9202 9300 9401 9502 9600 9701 9802 9900 10001 10102 10200 10301 10402 10500 10601 10702 10800 10901 11002 11100 11201 11302 11400 11501 11602 11700 11801 11902"
           , " 0 1 1 4 4 13 13 40 40 121 121 364 364 1093 1093 3280 3280 9841 9841 29524 29524 88573 88573 265720 265720 797161 797161 2391484 2391484 7174453 7174453 21523360 21523360 64570081 64570081 193710244 193710244 581130733 581130733 1743392200 1743392200 935209305 935209305 2805627916 2805627916 4121916453 4121916453 3775814768 3775814768 2737509713 2737509713 3917561844 3917561844 3162750941 3162750941 898318232 898318232 2694954697 2694954697 3789896796 3789896796 2779755797 2779755797 4044300096 4044300096 3542965697 3542965697 2038962500 2038962500 1821920205 1821920205 1170793320 1170793320 3512379961 3512379961 1947205292 1947205292 1546648581 1546648581 344978448 344978448 1034935345 1034935345 3104806036 3104806036 724483517 724483517 2173450552 2173450552 2225384361 2225384361 2381185788 2381185788 2848590069 2848590069 4250802912 4250802912 4162474145 4162474145 3897487844 3897487844 3102528941 3102528941 717652232 717652232 2152956697 2152956697 2163902796 2163902796 2196741093 2196741093 2295255984 2295255984 2590800657 2590800657 3477434676 3477434676 1842369437 1842369437 1232141016"
           , " 0 101 2 103 4 105 6 107 8 109 10 111 12 113 14 115 16 117 18 119 20 121 22 123 24 125 26 127 28 129 30 131 32 133 34 135 36 137 38 139 40 141 42 143 44 145 46 147 48 149 50 151 52 153 54 155 56 157 58 159 60 161 62 163 64 165 66 167 68 169 70 171 72 173 74 175 76 177 78 179 80 181 82 183 84 185 86 187 88 189 90 191 92 193 94 195 96 197 98 199 100 201 102 203 104 205 106 207 108 209 110 211 112 213 114 215 116 217 118 219"
           , " 0 101 202 3 104 205 6 107 208 9 110 211 12 113 214 15 116 217 18 119 220 21 122 223 24 125 226 27 128 229 30 131 232 33 134 235 36 137 238 39 140 241 42 143 244 45 146 247 48 149 250 51 152 253 54 155 256 57 158 259 60 161 262 63 164 265 66 167 268 69 170 271 72 173 274 75 176 277 78 179 280 81 182 283 84 185 286 87 188 289 90 191 292 93 194 295 96 197 298 99 200 301 102 203 304 105 206 307 108 209 310 111 212 313 114 215 316 117 218 319"
           , " 0 1 7 7 22 112 112 337 1687 1687 5062 25312 25312 75937 379687 379687 1139062 5695312 5695312 17085937 85429687 85429687 256289062 1281445312 1281445312 3844335937 2041810503 2041810503 1830464214 562386480 562386480 1687159441 4140829911 4140829911 3832555142 1982906528 1982906528 1653752289 3973794151 3973794151 3331447862 3772337424 3772337424 2727077681 750486519 750486519 2251459558 2667363200 2667363200 3707122305 1355742343 1355742343 4067227030 3156265968 3156265968 878863313 99349271 99349271 298047814 1490239072 1490239072 175749921 878749607 878749607 2636248822 296342224 296342224 889026673 150166071 150166071 450498214 2252491072 2252491072 2462505921 3722595015 3722595015 2577850454 4350384 4350384 13051153 65255767 65255767 195767302 978836512 978836512 2936509537 1797645799 1797645799 1097970102 1194883216 1194883216 3584649649 743379063 743379063 2230137190 2560751360 2560751360 3387286785 4051532039 4051532039 3564661526 643438448 643438448 1930315345 1061642135 1061642135 3184926406 3039730144 3039730144 529255841 2646279207 2646279207 3643870326 1039482448 1039482448 3118447345 2707334839 2707334839 3827037222 1955316928"
           , " 0 1 7 52 472 5197 67567 1013512 17229712 327364537 2579687991 3498248956 1556877992 3381000133 3559723359 2977241744 3759697056 2740378097 2609741799 2995682372 2563892984 2873215933 445698127 3767942808 4240571184 1520765609 3291165975 625502220 1293888200 3324959797 959084735 292796192 1851883328 3817098721 1386806727 3973997140 2338982424 3624989997 4246322863 452057128 2256889040 2638196633 908414455 1722646300"
           , " 0 1 7 52 472 5197 67567 1013512 17229712 327364537 2579687991 3498248956 1556877992 3381000133 3559723359 2977241744 3759697056 2740378097 2609741799 2995682372 2563892984 2873215933 445698127 3767942808 4240571184 1520765609 3291165975 625502220 1293888200 3324959797 959084735 292796192 1851883328 3817098721 1386806727 3973997140 2338982424 3624989997 4246322863 452057128 2256889040 2638196633 908414455 1722646300"
           , " 11357742970158100742"
           , " 11357742970158100742"
           ]

    76 | > scansAlongRows 300 500
           ⧩
           [ " 14 14 129 139 149 364 1844 1834 12869 12879 12859 38584 192944 192954 1350589 1350559 1350569 4051684 20258444 20258454 141809059 141809059 141809069 425427204 2127135964 2127135934 14889951569 14889951559 14889951569 14605083632 12895875930 12895875930 76818325 76818335 76818345 230454952 1152274784 1152274774 8065923449 8065923459 8065923439 24197770324 729767356 729767366 5108371473 5108371443 5108371453 15325114336 16496029560 16496029570 25277893655 25277893655 25277893665 15704138848 18391152040 18391152010 8478979813 8478979803 8478979813 25436939436 6925612806 6925612806 18414518601 18414518611 18414518621 25178784708 5634839276 5634839266 9379103821 9379103831 9379103811 28137311440 20427472936 20427472946 22733226245 22733226215 22733226225 8070136508 10285911492 10285911502 11871838251 11871838251 11871838261 5550743708 27753718484 27753718454 13887402777 13887402767 13887402777 11597437256 27922415122 27922415122 15068279453 15068279463 15068279473 15140067264 15570794200 15570794190 18801246145 18801246155 18801246135 26338967340 11435752436 11435752446 19920724889 19920724859 19920724869 29697403512 28227933296 28227933306 17206906591 17206906591 17206906601 21555948728 17585430368 17585430338 2838928109 2838928099 2838928109 8516784324 12519150462 12519150462 27504511121 27504511131 27504511141 22383991196 21725642788 21725642778 1755644117 1755644127 1755644107 5266932328 26334661664 26334661674 3954005197 3954005167 3954005177 11862015508 29245306492 29245306502 24328518963 24328518963 24328518973 12856014772 4150531660 4150531630 29053721441 29053721431 29053721441 27031622176 14899026506 14899026506 14098872357 14098872367 14098872377 12231845976 1029687760 1029687750 7207814281 7207814291 7207814271 21623442820 17922900908 17922900918 5201222049 5201222019 5201222029 15603666064 17888788200 17888788210 4962433063 4962433063 4962433073 14887299216 14306953880 14306953850 9954363765 9954363755 9954363765 29863091292 29056372086 29056372086 23005978201 23005978211 23005978221 8888392436 14377191132 14377191122 10446024669 10446024679 10446024659 1273302912 6366514584 6366514594 14500830997 14500830967 14500830977 13437721836 7059067060 7059067070 19348698299 19348698299 19348698309 27981323852 19647534916 19647534886 17273659945 17273659935 17273659945 21756208760 18586730498 18586730498 9848029229 9848029239 9848029249 29544087664 27461354056 27461354046 11840851921 11840851931 11840851911 5457784668 27288923364 27288923374 10633837097 10633837067 10633837077 1836740136 9183700704 9183700714 4156362735 4156362735 4156362745 12469088232 2215898960 2215898930 15511292541 15511292531 15511292541 16469106548 22215990510 22215990510 5188078241 5188078251 5188078261 15564234700 17691631380 17691631370 3582335333 3582335343 3582335323 10747005976 23670258832 23670258842 15367956445 15367956415 15367956425 16039098180 20065948780 20065948790 20202557123 20202557123 20202557133 478129252 2390646204 2390646174 16734523249 16734523239 16734523249 20138798672 10499680058 10499680058 13368218293 13368218303 13368218313 10039883784 20134647872 20134647862 20683450777 20683450787 20683450767 1920810164 9604050844 9604050854 7098813745 7098813715 7098813725 21296441152 16287892568 16287892578 23820934711 23820934711 23820934721 11333262016 26601538952 26601538922 5822146053 5822146043 5822146053 17466438156 27202648550 27202648550 10029913449 10029913459 10029913469 24969252 124846284 124846274 873923949 873923959 873923939 2621771824 13108859144 13108859154 1567700773 1567700743 1567700753 4703102236 23515511204 23515511214 14284723019 14284723019 14284723029 12789398012 3817447860 3817447830 26722134841 26722134831 26722134841 20036862376 9989998578 9989998578 9800447933 9800447943 9800447953 29401343776 26747634616 26747634606 6844815841 6844815851 6844815831 20534447500 12477924308 12477924318 27215927993 27215927963 27215927973 21518241752 17396895568 17396895578 1519184639 1519184639 1519184649 4557553944 22787769664 22787769634 9190532109 9190532099 9190532109 27571596324 17598897246 17598897246 2933196465 2933196475 2933196485 8799589372 13933175812 13933175802 7337917429 7337917439 7337917419 22013752264 19874448128 19874448138 18862052589 18862052559 18862052569 26521386612 12347848796 12347848806 26305399379 26305399379 26305399389 18786656020 3738966828 3738966798 26172767617 26172767607 26172767617 18388760704 1749490218 1749490218 12246431557 12246431567 12246431577 6674523576 3307846832 3307846822 23154927785 23154927795 23154927775 9335241188 16611434892 16611434902 26085731009 26085730979 26085730989 18127650800 443940808 443940818 3107585607 3107585607 3107585617 9322756848 16549013112 16549013082 25648778389 25648778379 25648778389 16816793020 23954422870 23954422870 17357104761 17357104771 17357104781 22006543188 19838402748 19838402738 18609734909 18609734919 18609734899 25764433632 8563083896 8563083906 29876816181 29876816151 29876816161 29500906316 27245447316 27245447326 10329504731 10329504731 10329504741 923743148 4618715684 4618715654 2266238537 2266238527 2266238537 6798715608"
           , " 0 0 17 27 37 0 10 7 17 27 0 0 10 20 37 7 17 0 10 27 7 7 10 20 30 0 17 7 17 20 0 7 17 27 30 0 10 0 17 27 7 0 10 27 37 7 10 0 10 20 7 7 17 20 30 7 17 7 10 20 0 0 17 27 37 0 10 7 17 27 0 0 10 20 37 7 17 0 10 27 7 7 10 20 30 0 17 7 17 20 0 7 17 27 30 0 10 0 17 27 7 0 10 27 37 7 10 0 10 20 7 7 17 20 30 7 17 7 10 20 0 0 17 27 37 0 10 7 17 27 0 0 10 20 37 7 17 0 10 27 7 7 10 20 30 0 17 7 17 20 0 7 17 27 30 0 10 0 17 27 7 0 10 27 37 7 10 0 10 20 7 7 17 20 30 7 17 7 10 20 0 0 17 27 37 0 10 7 17 27 0 0 10 20 37 7 17 0 10 27 7 7 10 20 30 0 17 7 17 20 0 7 17 27 30 0 10 0 17 27 7 0 10 27 37 7 10 0 10 20 7 7 17 20 30 7 17 7 10 20 0 0 17 27 37 0 10 7 17 27 0 0 10 20 37 7 17 0 10 27 7 7 10 20 30 0 17 7 17 20 0 7 17 27 30 0 10 0 17 27 7 0 10 27 37 7 10 0 10 20 7 7 17 20 30 7 17 7 10 20 0 0 17 27 37 0 10 7 17 27 0 0 10 20 37 7 17 0 10 27 7 7 10 20 30 0 17 7 17 20 0 7 17 27 30 0 10 0 17 27 7 0 10 27 37 7 10 0 10 20 7 7 17 20 30 7 17 7 10 20 0 0 17 27 37 0 10 7 17 27 0 0 10 20 37 7 17 0 10 27 7 7 10 20 30 0 17 7 17 20 0 7 17 27 30 0 10 0 17 27 7 0 10 27 37 7 10 0 10 20 7 7 17 20 30 7 17 7 10 20 0 0 17 27 37 0 10 7 17 27 0 0 10 20 37 7 17 0 10 27 7 7 10 20 30 0 17 7 17 20 0 7 17 27 30 0 10 0 17 27 7 0 10 27 37 7 10 0 10 20 7 7 17 20 30 7 17 7 10 20 0 0 17 27 37 0 10 7 17 27 0 0 10 20 37 7 17 0 10 27 7 7 10 20 30 0 17 7 17 20 0 7 17 27 30 0 10 0 17 27 7 0 10 27 37 7 10 0 10 20 7 7 17 20 30 7 17 7 10 20 0 0 17 27 37 0 10 7 17 27 0 0 10 20 37 7 17 0 10 27 7 7 10 20 30 0 17 7 17 20 0 7 17 27 30 0 10 0 17 27 7 0 10 27 37 7 10 0 10 20 7 7 17 20 30 7 17 7 10 20 0 0 17 27 37 0 10 7 17 27 0 0 10 20 37 7 17 0 10 27 7 7 10 20 30 0 17 7 17 20 0 7 17 27 30 0 10 0 17 27 7 0 10 27 37 7 10 0 10 20 7 7 17 20 30 7 17 7 10 20 0 0 17 27 37 0 10 7 17 27 0 0 10 20 37 7 17 0 10 27 7 7 10 20 30 0 17 7 17 20 0 7 17 27 30 0 10 0 17 27 7 0 10 27 37 7 10 0 10 20 7 7 17 20 30 7 17 7 10 20 0 0 17 27 37 0 10 7 17 27 0 0 10 20 37 7 17 0 10 27 7 7 10 20 30 0 17 7 17 20 0 7 17 27 30 0 10 0 17 27 7 0 10 27 37 7 10 0 10 20 7 7 17 20 30 7 17 7 10 20 0 0 17 27 37 0 10 7 17 27 0 0 10 20 37 7 17 0 10 27 7 7 10 20 30 0 17 7 17 20 0 7 17 27 30 0 10 0 17 27 7 0 10 27 37 7 10 0 10 20 7 7 17 20 30 7 17 7 10 20 0 0 17 27 37 0 10 7 17 27 0 0 10 20 37 7 17 0 10 27 7 7 10 20 30 0 17 7 17 20 0 7 17 27 30 0 10 0 17 27 7 0 10 27 37 7 10 0 10 20 7 7 17 20 30 7 17 7 10 20"
           , " 0 7 10 27 79 0 10 7 10 27 49 0 10 27 30 7 59 0 10 27 0 7 59 20 30 7 10 7 59 20 0 7 10 27 79 0 10 7 10 27 49 0 10 27 30 7 59 0 10 27 0 7 59 20 30 7 10 7 59 20 0 7 10 27 79 0 10 7 10 27 49 0 10 27 30 7 59 0 10 27 0 7 59 20 30 7 10 7 59 20 0 7 10 27 79 0 10 7 10 27 49 0 10 27 30 7 59 0 10 27 0 7 59 20 30 7 10 7 59 20 0 7 10 27 79 0 10 7 10 27 49 0 10 27 30 7 59 0 10 27 0 7 59 20 30 7 10 7 59 20 0 7 10 27 79 0 10 7 10 27 49 0 10 27 30 7 59 0 10 27 0 7 59 20 30 7 10 7 59 20 0 7 10 27 79 0 10 7 10 27 49 0 10 27 30 7 59 0 10 27 0 7 59 20 30 7 10 7 59 20 0 7 10 27 79 0 10 7 10 27 49 0 10 27 30 7 59 0 10 27 0 7 59 20 30 7 10 7 59 20 0 7 10 27 79 0 10 7 10 27 49 0 10 27 30 7 59 0 10 27 0 7 59 20 30 7 10 7 59 20 0 7 10 27 79 0 10 7 10 27 49 0 10 27 30 7 59 0 10 27 0 7 59 20 30 7 10 7 59 20 0 7 10 27 79 0 10 7 10 27 49 0 10 27 30 7 59 0 10 27 0 7 59 20 30 7 10 7 59 20 0 7 10 27 79 0 10 7 10 27 49 0 10 27 30 7 59 0 10 27 0 7 59 20 30 7 10 7 59 20 0 7 10 27 79 0 10 7 10 27 49 0 10 27 30 7 59 0 10 27 0 7 59 20 30 7 10 7 59 20 0 7 10 27 79 0 10 7 10 27 49 0 10 27 30 7 59 0 10 27 0 7 59 20 30 7 10 7 59 20 0 7 10 27 79 0 10 7 10 27 49 0 10 27 30 7 59 0 10 27 0 7 59 20 30 7 10 7 59 20"
           , " 0 14 73 405 3362 36414 473021 7094633 120608050 2291551842 18057816007"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374 375 376 377 378 379 380 381 382 383 384 385 386 387 388 389 390 391 392 393 394 395 396 397 398 399 400 401 402 403 404 405 406 407 408 409 410 411 412 413 414 415 416 417 418 419 420 421 422 423 424 425 426 427 428 429 430 431 432 433 434 435 436 437 438 439 440 441 442 443 444 445 446 447 448 449 450 451 452 453 454 455 456 457 458 459 460 461 462 463 464 465 466 467 468 469 470 471 472 473 474 475 476 477 478 479 480 481 482 483 484 485 486 487 488 489 490 491 492 493 494 495 496 497 498 499 500 501 502 503 504 505 506 507 508 509 510 511 512 513 514 515 516 517 518 519 520 521 522 523 524 525 526 527 528 529 530 531 532 533 534 535 536 537 538 539 540 541 542 543 544 545 546 547 548 549 550 551 552 553 554 555 556 557 558 559 560 561 562 563 564 565 566 567 568 569 570 571 572 573 574 575 576 577 578 579 580 581 582 583 584 585 586 587 588 589 590 591 592 593 594 595 596 597 598 599 600 601 602 603 604 605 606 607 608 609 610 611 612 613 614 615 616 617 618 619 620 621 622 623 624 625 626 627 628 629 630 631 632 633 634 635 636 637 638 639 640 641 642 643 644 645 646 647 648 649 650 651 652 653 654 655 656 657 658 659 660 661 662 663 664 665 666 667 668 669 670 671 672 673 674 675 676 677 678 679 680 681 682 683 684 685 686 687 688 689 690 691 692 693 694 695 696 697 698 699 700 701 702 703 704 705 706 707 708 709 710 711 712 713 714 715 716 717 718 719 720 721 722 723 724 725 726 727 728 729 730 731 732 733 734 735 736 737 738 739 740 741 742 743 744 745 746 747 748 749 750 751 752 753 754 755 756 757 758 759 760 761 762 763 764 765 766 767 768 769 770 771 772 773 774 775 776 777 778 779 780 781 782 783 784 785 786 787 788 789 790 791 792 793 794 795 796 797 798 799 800 801 802 803 804 805 806 807 808 809 810 811 812 813 814 815 816 817 818 819 820 821 822 823 824 825 826 827 828 829 830 831 832 833 834 835 836 837 838 839 840 841 842 843 844 845 846 847 848 849 850 851 852 853 854 855 856 857 858 859 860 861 862 863 864 865 866 867 868 869 870 871 872 873 874 875 876 877 878 879 880 881 882 883 884 885 886 887 888 889 890 891 892 893 894 895 896 897 898 899"
           , " 0 101 202 3 104 205 6 107"
           , " 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _"
           , " 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30 0 110 0 110 20 0 100 10 120 30"
           , " 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201"
           , " 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27"
           , " 3 109 537 1631 5023 15269 46117 138351 415063 1245309 3735927 11207881 33623853 100871579 302614867 907844801 2723534713 8170604139 24511812427 73535437401 220606312203 661818936709 1985456810337 5956370431031 17869111293223 53607333879869 160822001639917 482466004919751 1447398014759263 4342194044277909 13026582132833727 39079746398501281 117239239195504053 351717717586512179 1055153152759536667 3165459458278610201 9496378374835830913 10042391050797941123 11680429078684271763 16594543162343263793 12890141339610688147 1776935871412961309 5330807614238884137 15992422842716652431 11083780380730854191 14804597068483011157 7520303058029930549 4114165100380240031 12342495301140720103 133997756003057197 401993268009171591 1205979804027514873 3617939412082544829 10853818236247634507 14114710635033352035 5450643757680953073 16351931273042859529 12162305671709475355 18040172941418874459 17227030676837520265 14787603883093457563 7469323501861269557 3961226431874257265 11883679295622771815 17204293813158763959 14719393292057188845 7264691728752463613 3347331112547839223 10041993337643517679 11679235939221001541 16590963743953453007 12879403084441255889 1744721105904664645 5234163317713993955 15702489953141981995 10213981712006842953 12195201062310977553 18138859113223381043 17523089192251039907 15675779429334016609 10133850140582946595 11954806348039288269 17417674970408313401 15359536763805836991 9185122143998407871 9108622358285672197 8879123001147465285 8190624929732844239 6125130715488981111 18375392146466943453 18232688291981727127 17804576728526078249 16520242038159131725 12667237967058291963 1108225753755772787 3324677261267318561 9974031783801955993 11475351277696316363 15979309759379397483 11044441130719089337 14686579318447716395 7166249807924046053 3052005350062586753 9156016050187760279 9021304076853729351 8617168156851636637 7404760396845358605 3767537116826524199 11302611350479572607 15461089977729166325 9489781785768395743 10022601283595635713 11621059777077355733 16416435257522515603 12355817625148443707 173964728026228089 521894184078684577 1565682552236053731 4697047656708161203 14091142970124483729 5379940762954347955 16139822288863043965 11525978719170028873 16131192083800535023 11500088103982501967 16053520238237954485 11267072567294760533 15354473628174729983 9169932737105086727 9063054137605708685 8742418339107574439 7780510943613171801 4894788757129963997 14684366271389892011 7159610666750572931 3032087926542167377 9096263779626502441 8842047265169955707 8079397721800315515 5791449091691395049 17374347275074185147 15229553677803452309 8795172885991253905 7938774584264210119 5369579679083078871 16108739037249236813 11432728964328607517 15851442819276270935 10660840310409709583 13535776857519577253 3713842425139628527 11141527275418885681 14977837752547105637 8040025110222213699 5673331256957089611 17019993770871269033 14166493165194704177 5605991348165009299 16817974044495027907 13560433986065980609 3787813810778838595 11363441432336515885 15643580223299996249 10037252522480885535 11665013493733105119 16548296407489763941 12751401075050188901 1360715077731463471 4082145233194390423 12246435699583171389 18292563025039962551 17984200927700784521 17059114635683250541 14283855759630648411 5958079131472842131 17874237394418526593 16729224035836476857 13294183960090327339 2989063732851878795 8967191198555636505 8454829521957357899 6917744492162522181 2306489402778015137 6919468208334045431 2311660551292584807 6934981653877754621 2358200887923712557 7074602663771137671 2777063917603861407 8331191752811584341 6546831184725201407 1193749480466052705 3581248441398158325 10743745324194474995 13784491898873873499 4459987549202517465 13379962647607552705 3246399795403554883 9739199386210664659 10770854084922442481 13865818181057775827 4703966395754224349 14111899187262673257 5442209414368916559 16326628243106749807 12086396581901146389 17812445671993887861 16543848868562560351 12738058458268577831 1320687227386630381 3962061682159891143 11886185046479673529 17211811065729469181 14741945049769304331 7332347001888809891 3550296931956878257 10650890795870635081 13505928313902353627 3624296794287957659 10872890382863873097 14171927074882067675 5622293077227099893 16866879231681299889 13707149547624796455 4227960495455286263 12683881486365858989 1158156311678474045 3474468935035422135 10423406805106266415 12823476341609247749 1576940877408640015 4730822632225920145 14192467896677760645 5683915542614178723 17051746627842536299 14261751736108505865 5891767060906414673 17675301182719244019 16132415400738628835 11503758054796783393 16064530090680798563 11300102124623292557 15453562300160326265 9467198753061875583 9954852185476075263 11417812482718674373 15806693374446471813 10526591975920312207 13133031854051385015 2505607414735051933 7516822244205155799 4103722658905915881 12311167976717747853 40015782734140347 120047348202421171 360142044607263713 1080426133821791449 3241278401465374347 9723835204396123051 10724761539478817657 13727540544726901355 4289133486761600933 12867400460284803009 1708713233435305815 5126139700305917575 15378419100917752925 9241769155334155853 9278563392292915943 9388946103169196223 9720094235798037173 10713538633684559903 13693871827344128193 4188127334613281557 12564382003839844691 799657864100430971 2398973592301293113 7196920776903879649 3144018257002087331 9432054771006262003 9849420239309234513 11101516644218151923 14857805858944904253 7679929429415609737 4593044214537277615 13779132643611832975 4443909783416395893 13331729350249187989 3101699903328460735 9305099709985382215 9468555056246595149 9958921095030233831 11430019211381149977 15843313560433898525 10636452533882592363 13462613527938225603 3494352436395573777 10483057309186721641 13002427853850613307 2113795414132736699 6341386242398210217 577414653485079035 1732243960455237205 5196731881365711825 15590195644097135495 9877098784872303383 11184552280907358733 15106912769012524893 8427250159618471447 6835006405145862735 2058275141728036709 6174825425184110127 77732201842778865 233196605528336805 699589816585010435 2098769449755031435 6296308349265094505 442180974085732209 1326542922257196627 3979628766771589891 11938886300314769793 17369914827234757763 15216256334285170157 8755280855436407449 7819098492599670751 5010551404089460767 15031654212268382501 8201474489386044581 6157679394448582127 26294109636194775 78882328908584445 236646986725753335 709940960177260105 2129822880531780525 6389468641595341595 721661851076473299 2164985553229420097 6494956659688260601 1038125905355230187 3114377716065690571 9343133148197071833 9582655370881663883 10301222038935440133 12456922043096768993 477277981871203767 1431833945613611431 4295501836840834493 12886505510522503789 1766028384148408135 5298085152445224415 15894255457335673365 10789278224587916863 13921090600054199073 4869783652743494197 14609350958230482611 6934564727272344731 2356950108107482777 7070850324322448641 2765806899257794307 8297420697773382931 6445518019610597297 889809985122240275 2669429955366720925 8008289866100162985 5578125524590937359 16734376573772812207 13309641573899333589 3035436574278897845 9106309722836693535 8872185094800528999 8169811210692035501 6062689558366554887 18188068675099664761 17670717877879891261 16118665486220570571 11462508311242608611 15940780860018274417 10928854432635720329 14339819224197609371 6125969525173724891 18377908575521174793 18240237579144421147 17827224590014160309 16588185622623377905 12871068720451030503 1719718013933988407 5159154041801965421 15477462125405896573 9538898228798586487 10169950612686207855 12063107764349072069 17742579219337664591 16334249510593890641 12109260384362568901 17881037079378155107 16749623090715362219 13355381124726983625 3172655226761847953 9517965680285543859 10107152967147079971 11874714827731688417 17177400409485513635 14638713081037437773 7022651095693210297 2621209213370079295 7863627640110238015 5144138846621162629 15432416539863488197 9403761472171361359 9764540342804532471 10846876954704045917 14093886790402586135 5388172223788655273 16164516671365966029 11600061866678794875 16353441526326833139 12166836431561396385 18053765220974637849 17267807515504810315 14909934399095327723 7836315049866880057 5062201075891088555 15186603227673265765 8666321535600694273 7552220533092531223 4209917525568042183 12629752576704126749 995769582693277325 2987308748079831975 8961926244239495935 8439034659008936309 6870359903317257311 2164335636242220417 6493006908726661461 1032276652470432787 3096829957411298491 9290489872233895673 9424725542992135713 9827432555266855523 11035553592091014963 14659916702563493393 7086261960271376947 2812041807104579325 8436125421313738185 6861632190231662959 2138152496985437391 6414457490956312373 796628399159385813 2389885197478157439 7169655592434472327 3062222703593865485 9186668110781596455 9113260258635237849 8893036702196162141 8232366032878934827 6250354024927252995 304318001072207569 912954003216623017 2738862009649869051 8216586028949607163 6203014013139269993 162297965708258363 486893897124775189 1460681691374325777 4382045074122977351 13146135222368932183 2544917519687693517 7634752559063080861 4457513603479690967 13372540810439072911 3224134283898115621 9672402851694346863 10570464481373489073 13264649370410915813 2900459963813644227 8701379891440932811 7657395600613247017 4525442728130189745 13576328184390569235 3835496405752604483 11506489217257813569 16072723578063889091 11324682586772564141 15527303686608141017 9688422912405319839 10618524663506408031 13408829916809672677 3333001603009915109 9999004809029745327 11550270353379684375 16204066986429501629 11718712811869401655 16709394361898653449 13234694938276857325 2810596667411468763 8431790002234406419 6848625932993667841 2099133725271452217 6297401175814356651 445459453733518347 1336378361200555161 4009135083601665483 12027405250804996549 17635471678705438241 16012926888697211511 11145292518672531431 14989133482308042877 8073912299505025709 5774992824805525511 17324978474416576543 15081447275830626517 8350853680072776319 6605816966508777441 1370706825816780917 4112120477450342771 12336361432351028443 115596149633982297 346788448901947201 1040365346705841603 3121096040117524819 9363288120352574577 9643120287348172115 10482616788334964829 13001106291295343081 2109830726466926031 6329492179400778223 541732464492783253 1625197393478350069 4875592180435050207 14626776541305150631 6986841476496348781 2513780355779494727 7541341067338484281 4177279128305901437 12531837384917704331 702024007334009891 2106072022002029873 6318216066006089929 507904124308718171 1523712372926154523 4571137118778463689 13713411356335391067 4246745921587070069 12740237764761210417 1327225146864528039 3981675440593584247 11945026321780752941 17388334891632707517 15271516527479019319 8921061435017954735 8316440231344312709 6502576620323386511 1060985787260608017 3182957361781824261 9548872085345472803 10199872182326866923 12152872473271049353 18011873346103596753 17142131890891687027 14532907525255957859 6705234428348770465 1668959211336759779 5006877634010279437 15020632902030838521 8168410558673412351 6058487602310685567 18175462806932056901 17632900273377067781 16005212672712100111 11122149870717197111 14919705538442039837 7865628467907016279 5150141330011497321 15450423990034492173 9457783822684373307 9926607394343568435 11333078109321153889 15552490254253910361 9763982615342627851 10845203772318331947 14088867243245444345 5373113582317229803 16119340746951689509 11464534093435965505 15946858206598344919 10947086472375931655 14394515343418243549 6290057882835627725 423429574797331559 1270288724391994687 3810866173175984181 11432598519527952543 15851051484874306113 10659666307203815317 13532254847901894355 3703276396286579963 11109829188859740089 14882743492869668961 7754742331189903651 4817482919860159347 14452448759580478161 6463858131322331251 944830320257442237 2834490960772326921 8503472882316980783 7063674573241390863 2744279646014621173 8232838938043863829 6251772740422039871 308574147556568007 925722442669704141 2777167328009112423 8331501984027337369 6547761878372460701 1196541561407830507 3589624684223491651 10768874052670475153 13859878084301874153 4686146105486519227 14058438316459557691 5281826801959569961 15845480405878709883 10642953070217026517 13482115136941528145 3552857263405481223 10658571790216443799 13528971296939779981 3693425743400237021 11080277230200711063 14794087616892581583 7488774703258641637 4019580036066373295 12058740108199119985 17729476250887808549 16294940605244322435 11991333668313864203 17527256931232041193 15688282646277020657 10171359791411958739 12067335300526324611 17755261827869422337 16372297336189163779 12223403861148388205 18223467509735613209 17776914381787736415 16437254997944106143 12418276846413215397 361342391820543269 1084027175461629807 3252081526384889431 9756244579154668413 10821989663754453623 14019224917553809353 5164186605242325037 15492559815726975131 9584191299761822291 10305829825575915457 12470745403018195065 518748061635481963 1556244184906445899 4668732554719337817 14006197664158013451 5125104845054937221 15375314535164811873 9232455458075332407 9250622300516445735 9305122827839785789 9468624409809806061 9959129155719866567 11430643393450048095 15845186106640592789 10642070172502675135 13479466443798473889 3544911183976318645 10634733551928955955 13457456582077316379 3478881598812846105 10436644796438538625 12863190315606064259 1696082799399089555 5088248398197268785 15264745194591806355 8900747436356315933 8255498235359396393 6319750632368637583 512507823396361263 1537523470189083989 4612570410567252277 13837711231701756831 4619645547686167271 13858936643058501933 4683321781756402567 14049965345269207801 5256407888388520381 15769223665165561163 10414182848077580387 12795804470523189745 1493925264150466313 4481775792451398939 13445327377354196827 3442493984643487369 10327481953930462107 12535701788081834805 713617216826401393 2140851650479204199 6422554951437612727 820920780603286765 2462762341809860605 7388287025429581815 3718117002579193839 11154351007737581637 15016308949503193295 8155438701090476753 6019572029561878853 18058716088685636579 17282660118637806635 14954492208494316873 7969988478063847697 5463221360481991475 16389664081445974435 12275504096918820193 18379768217046908963 18245816503721623757 17843961363745768249 16638395943818201535 13021699684035501503 2171610904687401477 6514832714062204741 1097754068477062607 3293262205431187831 9879786616293563613 11192615775171139223 15131103251803866153 8499821607992495437 7052720750267934715 2711418177094252659 8134254531282758177 5956019520138723225 17868058560416169675 16710687533829405803 13238574454069114297 2822235214788239659 8466705644364719077 6953372859384605825 2413374504444265879 7240123513332797767 3273626466288841885 9820879398866525965 11015894122890026279 14600938294960527231 6909326737462478581 _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _"
           , " 4894048949226341284"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374"
           , " 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 0 1 1002 2000 3001 2 1003 0 1000 2001 _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _"
           , " 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420 0 10100 20210 5320 5430 0 10110 20200 5310 5420"
           , " 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420 0 10100 20210 320 430 0 10110 20200 310 420"
           , " 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320 0 10100 20210 30320 30 10100 20210 30300 10 10120 20200 30300 10 10120 20230 30300 10 10100 20210 30320"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374 375 376 377 378 379 380 381 382 383 384 385 386 387 388 389 390 391 392 393 394 395 396 397 398 399 400 401 402 403 404 405 406 407 408 409 410 411 412 413 414 415 416 417 418 419 420 421 422 423 424 425 426 427 428 429 430 431 432 433 434 435 436 437 438 439 440 441 442 443 444 445 446 447 448 449 450 451 452 453 454 455 456 457 458 459 460 461 462 463 464 465 466 467 468 469 470 471 472 473 474 475 476 477 478 479 480 481 482 483 484 485 486 487 488 489 490 491 492 493 494 495 496 497 498 499 500 501 502 503 504 505 506 507 508 509 510 511 512 513 514 515 516 517 518 519 520 521 522 523 524 525 526 527 528 529 530 531 532 533 534 535 536 537 538 539 540 541 542 543 544 545 546 547 548 549 550 551 552 553 554 555 556 557 558 559 560 561 562 563 564 565 566 567 568 569 570 571 572 573 574 575 576 577 578 579 580 581 582 583 584 585 586 587 588 589 590 591 592 593 594 595 596 597 598 599 600 601 602 603 604 605 606 607 608 609 610 611 612 613 614 615 616 617 618 619 620 621 622 623 624 625 626 627 628 629 630 631 632 633 634 635 636 637 638 639 640 641 642 643 644 645 646 647 648 649 650 651 652 653 654 655 656 657 658 659 660 661 662 663 664 665 666 667 668 669 670 671 672 673 674 675 676 677 678 679 680 681 682 683 684 685 686 687 688 689 690 691 692 693 694 695 696 697 698 699 700 701 702 703 704 705 706 707 708 709 710 711 712 713 714 715 716 717 718 719 720 721 722 723 724 725 726 727 728 729 730 731 732 733 734 735 736 737 738 739 740 741 742 743 744 745 746 747 748 749 750 751 752 753 754 755 756 757 758 759 760 761 762 763 764 765 766 767 768 769 770 771 772 773 774 775 776 777 778 779 780 781 782 783 784 785 786 787 788 789 790 791 792 793 794 795 796 797 798 799 800 801 802 803 804 805 806 807 808 809 810 811 812 813 814 815 816 817 818 819 820 821 822 823 824 825 826 827 828 829 830 831 832 833 834 835 836 837 838 839 840 841 842 843 844 845 846 847 848 849 850 851 852 853 854 855 856 857 858 859 860 861 862 863 864 865 866 867 868 869 870 871 872 873 874 875 876 877 878 879 880 881 882 883 884 885 886 887 888 889 890 891 892 893 894 895 896 897 898 899 900 901 902 903 904 905 906 907 908 909 910 911 912 913 914 915 916 917 918 919 920 921 922 923 924 925 926 927 928 929 930 931 932 933 934 935 936 937 938 939 940 941 942 943 944 945 946 947 948 949 950 951 952 953 954 955 956 957 958 959 960 961 962 963 964 965 966 967 968 969 970 971 972 973 974 975 976 977 978 979 980 981 982 983 984 985 986 987 988 989 990 991 992 993 994 995 996 997 998 999"
           , " 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 0 10100 20210 20 10130 20200 10 10100 20210 20 10100 20200 10 10120 20230 0 10110 20200 10 10120 20200 0 10110 20220 30 10100 20210 0 10110 20220 _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _"
           , " 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320 0 100 210 320 30 100 210 300 10 120 200 300 10 120 230 300 10 100 210 320"
           , " 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300 5400 5510 5620 30 10100 5210 5300 5410 5520 5600 0 10110 5220 5330 5400 5510 5600 10 10120 5200 5300 5410 5520 5630 0 10110 5200 5310 5420 5500 5600 10 10120 5230 5300 5410 5500 5610 20 10100 5200 5310 5420 5530 5600 10 10100 5210 5320 5400 5500 5610 20 10130 5200 5310 5400 5510 5620 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300 5400 5510 5620 30 10100 5210 5300 5410 5520 5600 0 10110 5220 5330 5400 5510 5600 10 10120 5200 5300 5410 5520 5630 0 10110 5200 5310 5420 5500 5600 10 10120 5230 5300 5410 5500 5610 20 10100 5200 5310 5420 5530 5600 10 10100 5210 5320 5400 5500 5610 20 10130 5200 5310 5400 5510 5620 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300 5400 5510 5620 30 10100 5210 5300 5410 5520 5600 0 10110 5220 5330 5400 5510 5600 10 10120 5200 5300 5410 5520 5630 0 10110 5200 5310 5420 5500 5600 10 10120 5230 5300 5410 5500 5610 20 10100 5200 5310 5420 5530 5600 10 10100 5210 5320 5400 5500 5610 20 10130 5200 5310 5400 5510 5620 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300 5400 5510 5620 30 10100 5210 5300 5410 5520 5600 0 10110 5220 5330 5400 5510 5600 10 10120 5200 5300 5410 5520 5630 0 10110 5200 5310 5420 5500 5600 10 10120 5230 5300 5410 5500 5610 20 10100 5200 5310 5420 5530 5600 10 10100 5210 5320 5400 5500 5610 20 10130 5200 5310 5400 5510 5620 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300 5400 5510 5620 30 10100 5210 5300 5410 5520 5600 0 10110 5220 5330 5400 5510 5600 10 10120 5200 5300 5410 5520 5630 0 10110 5200 5310 5420 5500 5600 10 10120 5230 5300 5410 5500 5610 20 10100 5200 5310 5420 5530 5600 10 10100 5210 5320 5400 5500 5610 20 10130 5200 5310 5400 5510 5620 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300 5400 5510 5620 30 10100 5210 5300 5410 5520 5600 0 10110 5220 5330 5400 5510 5600 10 10120 5200 5300 5410 5520 5630 0 10110 5200 5310 5420 5500 5600 10 10120 5230 5300 5410 5500 5610 20 10100 5200 5310 5420 5530 5600 10 10100 5210 5320 5400 5500 5610 20 10130 5200 5310 5400 5510 5620 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300 5400 5510 5620 30 10100 5210 5300 5410 5520 5600 0 10110 5220 5330 5400 5510 5600 10 10120 5200 5300 5410 5520 5630 0 10110 5200 5310 5420 5500 5600 10 10120 5230 5300 5410 5500 5610 20 10100 5200 5310 5420 5530 5600 10 10100 5210 5320 5400 5500 5610 20 10130 5200 5310 5400 5510 5620 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300 5400 5510 5620 30 10100 5210 5300 5410 5520 5600 0 10110 5220 5330 5400 5510 5600 10 10120 5200 5300 5410 5520 5630 0 10110 5200 5310 5420 5500 5600 10 10120 5230 5300 5410 5500 5610 20 10100 5200 5310 5420 5530 5600 10 10100 5210 5320 5400 5500 5610 20 10130 5200 5310 5400 5510 5620 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300 5400 5510 5620 30 10100 5210 5300 5410 5520 5600 0 10110 5220 5330 5400 5510 5600 10 10120 5200 5300 5410 5520 5630 0 10110 5200 5310 5420 5500 5600 10 10120 5230 5300 5410 5500 5610 20 10100 5200 5310 5420 5530 5600 10 10100 5210 5320 5400 5500 5610 20 10130 5200 5310 5400 5510 5620 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300 5400 5510 5620 30 10100 5210 5300 5410 5520 5600 0 10110 5220 5330 5400 5510 5600 10 10120 5200 5300 5410 5520 5630 0 10110 5200 5310 5420 5500 5600 10 10120 5230 5300 5410 5500 5610 20 10100 5200 5310 5420 5530 5600 10 10100 5210 5320 5400 5500 5610 20 10130 5200 5310 5400 5510 5620 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300 5400 5510 5620 30 10100 5210 5300 5410 5520 5600 0 10110 5220 5330 5400 5510 5600 10 10120 5200 5300 5410 5520 5630 0 10110 5200 5310 5420 5500 5600 10 10120 5230 5300 5410 5500 5610 20 10100 5200 5310 5420 5530 5600 10 10100 5210 5320 5400 5500 5610 20 10130 5200 5310 5400 5510 5620 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300 5400 5510 5620 30 10100 5210 5300 5410 5520 5600 0 10110 5220 5330 5400 5510 5600 10 10120 5200 5300 5410 5520 5630 0 10110 5200 5310 5420 5500 5600 10 10120 5230 5300 5410 5500 5610 20 10100 5200 5310 5420 5530 5600 10 10100 5210 5320 5400 5500 5610 20 10130 5200 5310 5400 5510 5620 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300 5400 5510 5620 30 10100 5210 5300 5410 5520 5600 0 10110 5220 5330 5400 5510 5600 10 10120 5200 5300 5410 5520 5630 0 10110 5200 5310 5420 5500 5600 10 10120 5230 5300 5410 5500 5610 20 10100 5200 5310 5420 5530 5600 10 10100 5210 5320 5400 5500 5610 20 10130 5200 5310 5400 5510 5620 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300 5400 5510 5620 30 10100 5210 5300 5410 5520 5600 0 10110 5220 5330 5400 5510 5600 10 10120 5200 5300 5410 5520 5630 0 10110 5200 5310 5420 5500 5600 10 10120 5230 5300 5410 5500 5610 20 10100 5200 5310 5420 5530 5600 10 10100 5210 5320 5400 5500 5610 20 10130 5200 5310 5400 5510 5620 0 10100 5210 5320 5430 5500 5610 0 10110 5220 5300 5400 5510 5620 30 10100 5210 5300 5410 5520"
           , " 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20"
           , "15000"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374 375 376 377 378 379 380 381 382 383 384 385 386 387 388 389 390 391 392 393 394 395 396 397 398 399 400 401 402 403 404 405 406 407 408 409 410 411 412 413 414 415 416 417 418 419 420 421 422 423 424 425 426 427 428 429 430 431 432 433 434 435 436 437 438 439 440 441 442 443 444 445 446 447 448 449 450 451 452 453 454 455 456 457 458 459 460 461 462 463 464 465 466 467 468 469 470 471 472 473 474 475 476 477 478 479 480 481 482 483 484 485 486 487 488 489 490 491 492 493 494 495 496 497 498 499 500 501 502 503 504 505 506 507 508 509 510 511 512 513 514 515 516 517 518 519 520 521 522 523 524 525 526 527 528 529 530 531 532 533 534 535 536 537 538 539 540 541 542 543 544 545 546 547 548 549 550 551 552 553 554 555 556 557 558 559 560 561 562 563 564 565 566 567 568 569 570 571 572 573 574 575 576 577 578 579 580 581 582 583 584 585 586 587 588 589 590 591 592 593 594 595 596 597 598 599 600 601 602 603 604 605 606 607 608 609 610 611 612 613 614 615 616 617 618 619 620 621 622 623 624 625 626 627 628 629 630 631 632 633 634 635 636 637 638 639 640 641 642 643 644 645 646 647 648 649 650 651 652 653 654 655 656 657 658 659 660 661 662 663 664 665 666 667 668 669 670 671 672 673 674 675 676 677 678 679 680 681 682 683 684 685 686 687 688 689 690 691 692 693 694 695 696 697 698 699 700 701 702 703 704 705 706 707 708 709 710 711 712 713 714 715 716 717 718 719 720 721 722 723 724 725 726 727 728 729 730 731 732 733 734 735 736 737 738 739 740 741 742 743 744 745 746 747 748 749 750 751 752 753 754 755 756 757 758 759 760 761 762 763 764 765 766 767 768 769 770 771 772 773 774 775 776 777 778 779 780 781 782 783 784 785 786 787 788 789 790 791 792 793 794 795 796 797 798 799 800 801 802 803 804 805 806 807 808 809 810 811 812 813 814 815 816 817 818 819 820 821 822 823 824 825 826 827 828 829 830 831 832 833 834 835 836 837 838 839 840 841 842 843 844 845 846 847 848 849 850 851 852 853 854 855 856 857 858 859 860 861 862 863 864 865 866 867 868 869 870 871 872 873 874 875 876 877 878 879 880 881 882 883 884 885 886 887 888 889 890 891 892 893 894 895 896 897 898 899"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374 375 376 377 378 379 380 381 382 383 384 385 386 387 388 389 390 391 392 393 394 395 396 397 398 399 400 401 402 403 404 405 406 407 408 409 410 411 412 413 414 415 416 417 418 419 420 421 422 423 424 425 426 427 428 429 430 431 432 433 434 435 436 437 438 439 440 441 442 443 444 445 446 447 448 449 450 451 452 453 454 455 456 457 458 459 460 461 462 463 464 465 466 467 468 469 470 471 472 473 474 475 476 477 478 479 480 481 482 483 484 485 486 487 488 489 490 491 492 493 494 495 496 497 498 499 500 501 502 503 504 505 506 507 508 509 510 511 512 513 514 515 516 517 518 519 520 521 522 523 524 525 526 527 528 529 530 531 532 533 534 535 536 537 538 539 540 541 542 543 544 545 546 547 548 549 550 551 552 553 554 555 556 557 558 559 560 561 562 563 564 565 566 567 568 569 570 571 572 573 574 575 576 577 578 579 580 581 582 583 584 585 586 587 588 589 590 591 592 593 594 595 596 597 598 599 600 601 602 603 604 605 606 607 608 609 610 611 612 613 614 615 616 617 618 619 620 621 622 623 624 625 626 627 628 629 630 631 632 633 634 635 636 637 638 639 640 641 642 643 644 645 646 647 648 649 650 651 652 653 654 655 656 657 658 659 660 661 662 663 664 665 666 667 668 669 670 671 672 673 674 675 676 677 678 679 680 681 682 683 684 685 686 687 688 689 690 691 692 693 694 695 696 697 698 699 700 701 702 703 704 705 706 707 708 709 710 711 712 713 714 715 716 717 718 719 720 721 722 723 724 725 726 727 728 729 730 731 732 733 734 735 736 737 738 739 740 741 742 743 744 745 746 747 748 749 750 751 752 753 754 755 756 757 758 759 760 761 762 763 764 765 766 767 768 769 770 771 772 773 774 775 776 777 778 779 780 781 782 783 784 785 786 787 788 789 790 791 792 793 794 795 796 797 798 799 800 801 802 803 804 805 806 807 808 809 810 811 812 813 814 815 816 817 818 819 820 821 822 823 824 825 826 827 828 829 830 831 832 833 834 835 836 837 838 839 840 841 842 843 844 845 846 847 848 849 850 851 852 853 854 855 856 857 858 859 860 861 862 863 864 865 866 867 868 869 870 871 872 873 874 875 876 877 878 879 880 881 882 883 884 885 886 887 888 889 890 891 892 893 894 895 896 897 898 899 900 901 902 903 904 905 906 907 908 909 910 911 912 913 914 915 916 917 918 919 920 921 922 923 924 925 926 927 928 929 930 931 932 933 934 935 936 937 938 939 940 941 942 943 944 945 946 947 948 949 950 951 952 953 954 955 956 957 958 959 960 961 962 963 964 965 966 967 968 969 970 971 972 973 974 975 976 977 978 979 980 981 982 983 984 985 986 987 988 989 990 991 992 993 994 995 996 997 998 999 1000 1001 1002 1003 1004 1005 1006 1007 1008 1009 1010 1011 1012 1013 1014 1015 1016 1017 1018 1019 1020 1021 1022 1023 1024 1025 1026 1027 1028 1029 1030 1031 1032 1033 1034 1035 1036 1037 1038 1039 1040 1041 1042 1043 1044 1045 1046 1047 1048 1049 1050 1051 1052 1053 1054 1055 1056 1057 1058 1059 1060 1061 1062 1063 1064 1065 1066 1067 1068 1069 1070 1071 1072 1073 1074 1075 1076 1077 1078 1079 1080 1081 1082 1083 1084 1085 1086 1087 1088 1089 1090 1091 1092 1093 1094 1095 1096 1097 1098 1099 1100 1101 1102 1103 1104 1105 1106 1107 1108 1109 1110 1111 1112 1113 1114 1115 1116 1117 1118 1119 1120 1121 1122 1123 1124 1125 1126 1127 1128 1129 1130 1131 1132 1133 1134 1135 1136 1137 1138 1139 1140 1141 1142 1143 1144 1145 1146 1147 1148 1149 1150 1151 1152 1153 1154 1155 1156 1157 1158 1159 1160 1161 1162 1163 1164 1165 1166 1167 1168 1169 1170 1171 1172 1173 1174 1175 1176 1177 1178 1179 1180 1181 1182 1183 1184 1185 1186 1187 1188 1189 1190 1191 1192 1193 1194 1195 1196 1197 1198 1199 1200 1201 1202 1203 1204 1205 1206 1207 1208 1209 1210 1211 1212 1213 1214 1215 1216 1217 1218 1219 1220 1221 1222 1223 1224 1225 1226 1227 1228 1229 1230 1231 1232 1233 1234 1235 1236 1237 1238 1239 1240 1241 1242 1243 1244 1245 1246 1247 1248 1249 1250 1251 1252 1253 1254 1255 1256 1257 1258 1259 1260 1261 1262 1263 1264 1265 1266 1267 1268 1269 1270 1271 1272 1273 1274 1275 1276 1277 1278 1279 1280 1281 1282 1283 1284 1285 1286 1287 1288 1289 1290 1291 1292 1293 1294 1295 1296 1297 1298 1299 1300 1301 1302 1303 1304 1305 1306 1307 1308 1309 1310 1311 1312 1313 1314 1315 1316 1317 1318 1319 1320 1321 1322 1323 1324 1325 1326 1327 1328 1329 1330 1331 1332 1333 1334 1335 1336 1337 1338 1339 1340 1341 1342 1343 1344 1345 1346 1347 1348 1349 1350 1351 1352 1353 1354 1355 1356 1357 1358 1359 1360 1361 1362 1363 1364 1365 1366 1367 1368 1369 1370 1371 1372 1373 1374 1375 1376 1377 1378 1379 1380 1381 1382 1383 1384 1385 1386 1387 1388 1389 1390 1391 1392 1393 1394 1395 1396 1397 1398 1399 1400 1401 1402 1403 1404 1405 1406 1407 1408 1409 1410 1411 1412 1413 1414 1415 1416 1417 1418 1419 1420 1421 1422 1423 1424 1425 1426 1427 1428 1429 1430 1431 1432 1433 1434 1435 1436 1437 1438 1439 1440 1441 1442 1443 1444 1445 1446 1447 1448 1449 1450 1451 1452 1453 1454 1455 1456 1457 1458 1459 1460 1461 1462 1463 1464 1465 1466 1467 1468 1469 1470 1471 1472 1473 1474 1475 1476 1477 1478 1479 1480 1481 1482 1483 1484 1485 1486 1487 1488 1489 1490 1491 1492 1493 1494 1495 1496 1497 1498 1499 1500 1501 1502 1503 1504 1505 1506 1507 1508 1509 1510 1511 1512 1513 1514 1515 1516 1517 1518 1519 1520 1521 1522 1523 1524 1525 1526 1527 1528 1529 1530 1531 1532 1533 1534 1535 1536 1537 1538 1539 1540 1541 1542 1543 1544 1545 1546 1547 1548 1549 1550 1551 1552 1553 1554 1555 1556 1557 1558 1559 1560 1561 1562 1563 1564 1565 1566 1567 1568 1569 1570 1571 1572 1573 1574 1575 1576 1577 1578 1579 1580 1581 1582 1583 1584 1585 1586 1587 1588 1589 1590 1591 1592 1593 1594 1595 1596 1597 1598 1599 1600 1601 1602 1603 1604 1605 1606 1607 1608 1609 1610 1611 1612 1613 1614 1615 1616 1617 1618 1619 1620 1621 1622 1623 1624 1625 1626 1627 1628 1629 1630 1631 1632 1633 1634 1635 1636 1637 1638 1639 1640 1641 1642 1643 1644 1645 1646 1647 1648 1649 1650 1651 1652 1653 1654 1655 1656 1657 1658 1659 1660 1661 1662 1663 1664 1665 1666 1667 1668 1669 1670 1671 1672 1673 1674 1675 1676 1677 1678 1679 1680 1681 1682 1683 1684 1685 1686 1687 1688 1689 1690 1691 1692 1693 1694 1695 1696 1697 1698 1699 1700 1701 1702 1703 1704 1705 1706 1707 1708 1709 1710 1711 1712 1713 1714 1715 1716 1717 1718 1719 1720 1721 1722 1723 1724 1725 1726 1727 1728 1729 1730 1731 1732 1733 1734 1735 1736 1737 1738 1739 1740 1741 1742 1743 1744 1745 1746 1747 1748 1749 1750 1751 1752 1753 1754 1755 1756 1757 1758 1759 1760 1761 1762 1763 1764 1765 1766 1767 1768 1769 1770 1771 1772 1773 1774 1775 1776 1777 1778 1779 1780 1781 1782 1783 1784 1785 1786 1787 1788 1789 1790 1791 1792 1793 1794 1795 1796 1797 1798 1799 1800 1801 1802 1803 1804 1805 1806 1807 1808 1809 1810 1811 1812 1813 1814 1815 1816 1817 1818 1819 1820 1821 1822 1823 1824 1825 1826 1827 1828 1829 1830 1831 1832 1833 1834 1835 1836 1837 1838 1839 1840 1841 1842 1843 1844 1845 1846 1847 1848 1849 1850 1851 1852 1853 1854 1855 1856 1857 1858 1859 1860 1861 1862 1863 1864 1865 1866 1867 1868 1869 1870 1871 1872 1873 1874 1875 1876 1877 1878 1879 1880 1881 1882 1883 1884 1885 1886 1887 1888 1889 1890 1891 1892 1893 1894 1895 1896 1897 1898 1899 1900 1901 1902 1903 1904 1905 1906 1907 1908 1909 1910 1911 1912 1913 1914 1915 1916 1917 1918 1919 1920 1921 1922 1923 1924 1925 1926 1927 1928 1929 1930 1931 1932 1933 1934 1935 1936 1937 1938 1939 1940 1941 1942 1943 1944 1945 1946 1947 1948 1949 1950 1951 1952 1953 1954 1955 1956 1957 1958 1959 1960 1961 1962 1963 1964 1965 1966 1967 1968 1969 1970 1971 1972 1973 1974 1975 1976 1977 1978 1979 1980 1981 1982 1983 1984 1985 1986 1987 1988 1989 1990 1991 1992 1993 1994 1995 1996 1997 1998 1999 2000 2001 2002 2003 2004 2005 2006 2007 2008 2009 2010 2011 2012 2013 2014 2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 2025 2026 2027 2028 2029 2030 2031 2032 2033 2034 2035 2036 2037 2038 2039 2040 2041 2042 2043 2044 2045 2046 2047 2048 2049 2050 2051 2052 2053 2054 2055 2056 2057 2058 2059 2060 2061 2062 2063 2064 2065 2066 2067 2068 2069 2070 2071 2072 2073 2074 2075 2076 2077 2078 2079 2080 2081 2082 2083 2084 2085 2086 2087 2088 2089 2090 2091 2092 2093 2094 2095 2096 2097 2098 2099 2100 2101 2102 2103 2104 2105 2106 2107 2108 2109 2110 2111 2112 2113 2114 2115 2116 2117 2118 2119 2120 2121 2122 2123 2124 2125 2126 2127 2128 2129 2130 2131 2132 2133 2134 2135 2136 2137 2138 2139 2140 2141 2142 2143 2144 2145 2146 2147 2148 2149 2150 2151 2152 2153 2154 2155 2156 2157 2158 2159 2160 2161 2162 2163 2164 2165 2166 2167 2168 2169 2170 2171 2172 2173 2174 2175 2176 2177 2178 2179 2180 2181 2182 2183 2184 2185 2186 2187 2188 2189 2190 2191 2192 2193 2194 2195 2196 2197 2198 2199 2200 2201 2202 2203 2204 2205 2206 2207 2208 2209 2210 2211 2212 2213 2214 2215 2216 2217 2218 2219 2220 2221 2222 2223 2224 2225 2226 2227 2228 2229 2230 2231 2232 2233 2234 2235 2236 2237 2238 2239 2240 2241 2242 2243 2244 2245 2246 2247 2248 2249 2250 2251 2252 2253 2254 2255 2256 2257 2258 2259 2260 2261 2262 2263 2264 2265 2266 2267 2268 2269 2270 2271 2272 2273 2274 2275 2276 2277 2278 2279 2280 2281 2282 2283 2284 2285 2286 2287 2288 2289 2290 2291 2292 2293 2294 2295 2296 2297 2298 2299 2300 2301 2302 2303 2304 2305 2306 2307 2308 2309 2310 2311 2312 2313 2314 2315 2316 2317 2318 2319 2320 2321 2322 2323 2324 2325 2326 2327 2328 2329 2330 2331 2332 2333 2334 2335 2336 2337 2338 2339 2340 2341 2342 2343 2344 2345 2346 2347 2348 2349 2350 2351 2352 2353 2354 2355 2356 2357 2358 2359 2360 2361 2362 2363 2364 2365 2366 2367 2368 2369 2370 2371 2372 2373 2374 2375 2376 2377 2378 2379 2380 2381 2382 2383 2384 2385 2386 2387 2388 2389 2390 2391 2392 2393 2394 2395 2396 2397 2398 2399 2400 2401 2402 2403 2404 2405 2406 2407 2408 2409 2410 2411 2412 2413 2414 2415 2416 2417 2418 2419 2420 2421 2422 2423 2424 2425 2426 2427 2428 2429 2430 2431 2432 2433 2434 2435 2436 2437 2438 2439 2440 2441 2442 2443 2444 2445 2446 2447 2448 2449 2450 2451 2452 2453 2454 2455 2456 2457 2458 2459 2460 2461 2462 2463 2464 2465 2466 2467 2468 2469 2470 2471 2472 2473 2474 2475 2476 2477 2478 2479 2480 2481 2482 2483 2484 2485 2486 2487 2488 2489 2490 2491 2492 2493 2494 2495 2496 2497 2498 2499 2500 2501 2502 2503 2504 2505 2506 2507 2508 2509 2510 2511 2512 2513 2514 2515 2516 2517 2518 2519 2520 2521 2522 2523 2524 2525 2526 2527 2528 2529 2530 2531 2532 2533 2534 2535 2536 2537 2538 2539 2540 2541 2542 2543 2544 2545 2546 2547 2548 2549 2550 2551 2552 2553 2554 2555 2556 2557 2558 2559 2560 2561 2562 2563 2564 2565 2566 2567 2568 2569 2570 2571 2572 2573 2574 2575 2576 2577 2578 2579 2580 2581 2582 2583 2584 2585 2586 2587 2588 2589 2590 2591 2592 2593 2594 2595 2596 2597 2598 2599 2600 2601 2602 2603 2604 2605 2606 2607 2608 2609 2610 2611 2612 2613 2614 2615 2616 2617 2618 2619 2620 2621 2622 2623 2624 2625 2626 2627 2628 2629 2630 2631 2632 2633 2634 2635 2636 2637 2638 2639 2640 2641 2642 2643 2644 2645 2646 2647 2648 2649 2650 2651 2652 2653 2654 2655 2656 2657 2658 2659 2660 2661 2662 2663 2664 2665 2666 2667 2668 2669 2670 2671 2672 2673 2674 2675 2676 2677 2678 2679 2680 2681 2682 2683 2684 2685 2686 2687 2688 2689 2690 2691 2692 2693 2694 2695 2696 2697 2698 2699 2700 2701 2702 2703 2704 2705 2706 2707 2708 2709 2710 2711 2712 2713 2714 2715 2716 2717 2718 2719 2720 2721 2722 2723 2724 2725 2726 2727 2728 2729 2730 2731 2732 2733 2734 2735 2736 2737 2738 2739 2740 2741 2742 2743 2744 2745 2746 2747 2748 2749 2750 2751 2752 2753 2754 2755 2756 2757 2758 2759 2760 2761 2762 2763 2764 2765 2766 2767 2768 2769 2770 2771 2772 2773 2774 2775 2776 2777 2778 2779 2780 2781 2782 2783 2784 2785 2786 2787 2788 2789 2790 2791 2792 2793 2794 2795 2796 2797 2798 2799 2800 2801 2802 2803 2804 2805 2806 2807 2808 2809 2810 2811 2812 2813 2814 2815 2816 2817 2818 2819 2820 2821 2822 2823 2824 2825 2826 2827 2828 2829 2830 2831 2832 2833 2834 2835 2836 2837 2838 2839 2840 2841 2842 2843 2844 2845 2846 2847 2848 2849 2850 2851 2852 2853 2854 2855 2856 2857 2858 2859 2860 2861 2862 2863 2864 2865 2866 2867 2868 2869 2870 2871 2872 2873 2874 2875 2876 2877 2878 2879 2880 2881 2882 2883 2884 2885 2886 2887 2888 2889 2890 2891 2892 2893 2894 2895 2896 2897 2898 2899 2900 2901 2902 2903 2904 2905 2906 2907 2908 2909 2910 2911 2912 2913 2914 2915 2916 2917 2918 2919 2920 2921 2922 2923 2924 2925 2926 2927 2928 2929 2930 2931 2932 2933 2934 2935 2936 2937 2938 2939 2940 2941 2942 2943 2944 2945 2946 2947 2948 2949 2950 2951 2952 2953 2954 2955 2956 2957 2958 2959 2960 2961 2962 2963 2964 2965 2966 2967 2968 2969 2970 2971 2972 2973 2974 2975 2976 2977 2978 2979 2980 2981 2982 2983 2984 2985 2986 2987 2988 2989 2990 2991 2992 2993 2994 2995 2996 2997 2998 2999 3000 3001 3002 3003 3004 3005 3006 3007 3008 3009 3010 3011 3012 3013 3014 3015 3016 3017 3018 3019 3020 3021 3022 3023 3024 3025 3026 3027 3028 3029 3030 3031 3032 3033 3034 3035 3036 3037 3038 3039 3040 3041 3042 3043 3044 3045 3046 3047 3048 3049 3050 3051 3052 3053 3054 3055 3056 3057 3058 3059 3060 3061 3062 3063 3064 3065 3066 3067 3068 3069 3070 3071 3072 3073 3074 3075 3076 3077 3078 3079 3080 3081 3082 3083 3084 3085 3086 3087 3088 3089 3090 3091 3092 3093 3094 3095 3096 3097 3098 3099 3100 3101 3102 3103 3104 3105 3106 3107 3108 3109 3110 3111 3112 3113 3114 3115 3116 3117 3118 3119 3120 3121 3122 3123 3124 3125 3126 3127 3128 3129 3130 3131 3132 3133 3134 3135 3136 3137 3138 3139 3140 3141 3142 3143 3144 3145 3146 3147 3148 3149 3150 3151 3152 3153 3154 3155 3156 3157 3158 3159 3160 3161 3162 3163 3164 3165 3166 3167 3168 3169 3170 3171 3172 3173 3174 3175 3176 3177 3178 3179 3180 3181 3182 3183 3184 3185 3186 3187 3188 3189 3190 3191 3192 3193 3194 3195 3196 3197 3198 3199 3200 3201 3202 3203 3204 3205 3206 3207 3208 3209 3210 3211 3212 3213 3214 3215 3216 3217 3218 3219 3220 3221 3222 3223 3224 3225 3226 3227 3228 3229 3230 3231 3232 3233 3234 3235 3236 3237 3238 3239 3240 3241 3242 3243 3244 3245 3246 3247 3248 3249 3250 3251 3252 3253 3254 3255 3256 3257 3258 3259 3260 3261 3262 3263 3264 3265 3266 3267 3268 3269 3270 3271 3272 3273 3274 3275 3276 3277 3278 3279 3280 3281 3282 3283 3284 3285 3286 3287 3288 3289 3290 3291 3292 3293 3294 3295 3296 3297 3298 3299 3300 3301 3302 3303 3304 3305 3306 3307 3308 3309 3310 3311 3312 3313 3314 3315 3316 3317 3318 3319 3320 3321 3322 3323 3324 3325 3326 3327 3328 3329 3330 3331 3332 3333 3334 3335 3336 3337 3338 3339 3340 3341 3342 3343 3344 3345 3346 3347 3348 3349 3350 3351 3352 3353 3354 3355 3356 3357 3358 3359 3360 3361 3362 3363 3364 3365 3366 3367 3368 3369 3370 3371 3372 3373 3374 3375 3376 3377 3378 3379 3380 3381 3382 3383 3384 3385 3386 3387 3388 3389 3390 3391 3392 3393 3394 3395 3396 3397 3398 3399 3400 3401 3402 3403 3404 3405 3406 3407 3408 3409 3410 3411 3412 3413 3414 3415 3416 3417 3418 3419 3420 3421 3422 3423 3424 3425 3426 3427 3428 3429 3430 3431 3432 3433 3434 3435 3436 3437 3438 3439 3440 3441 3442 3443 3444 3445 3446 3447 3448 3449 3450 3451 3452 3453 3454 3455 3456 3457 3458 3459 3460 3461 3462 3463 3464 3465 3466 3467 3468 3469 3470 3471 3472 3473 3474 3475 3476 3477 3478 3479 3480 3481 3482 3483 3484 3485 3486 3487 3488 3489 3490 3491 3492 3493 3494 3495 3496 3497 3498 3499 3500 3501 3502 3503 3504 3505 3506 3507 3508 3509 3510 3511 3512 3513 3514 3515 3516 3517 3518 3519 3520 3521 3522 3523 3524 3525 3526 3527 3528 3529 3530 3531 3532 3533 3534 3535 3536 3537 3538 3539 3540 3541 3542 3543 3544 3545 3546 3547 3548 3549 3550 3551 3552 3553 3554 3555 3556 3557 3558 3559 3560 3561 3562 3563 3564 3565 3566 3567 3568 3569 3570 3571 3572 3573 3574 3575 3576 3577 3578 3579 3580 3581 3582 3583 3584 3585 3586 3587 3588 3589 3590 3591 3592 3593 3594 3595 3596 3597 3598 3599"
           , " 0 101 200 301 400 501 600 701 800 901 1000 1101 1200 1301 1400 1501 1600 1701 1800 1901 2000 2101 2200 2301 2400 2501 2600 2701 2800 2901 3000 3101 3200 3301 3400 3501 3600 3701 3800 3901 4000 4101 4200 4301 4400 4501 4600 4701 4800 4901 5000 5101 5200 5301 5400 5501 5600 5701 5800 5901 6000 6101 6200 6301 6400 6501 6600 6701 6800 6901 7000 7101 7200 7301 7400 7501 7600 7701 7800 7901 8000 8101 8200 8301 8400 8501 8600 8701 8800 8901 9000 9101 9200 9301 9400 9501 9600 9701 9800 9901 10000 10101 10200 10301 10400 10501 10600 10701 10800 10901 11000 11101 11200 11301 11400 11501 11600 11701 11800 11901 12000 12101 12200 12301 12400 12501 12600 12701 12800 12901 13000 13101 13200 13301 13400 13501 13600 13701 13800 13901 14000 14101 14200 14301 14400 14501 14600 14701 14800 14901 15000 15101 15200 15301 15400 15501 15600 15701 15800 15901 16000 16101 16200 16301 16400 16501 16600 16701 16800 16901 17000 17101 17200 17301 17400 17501 17600 17701 17800 17901 18000 18101 18200 18301 18400 18501 18600 18701 18800 18901 19000 19101 19200 19301 19400 19501 19600 19701 19800 19901 20000 20101 20200 20301 20400 20501 20600 20701 20800 20901 21000 21101 21200 21301 21400 21501 21600 21701 21800 21901 22000 22101 22200 22301 22400 22501 22600 22701 22800 22901 23000 23101 23200 23301 23400 23501 23600 23701 23800 23901 24000 24101 24200 24301 24400 24501 24600 24701 24800 24901 25000 25101 25200 25301 25400 25501 25600 25701 25800 25901 26000 26101 26200 26301 26400 26501 26600 26701 26800 26901 27000 27101 27200 27301 27400 27501 27600 27701 27800 27901 28000 28101 28200 28301 28400 28501 28600 28701 28800 28901 29000 29101 29200 29301 29400 29501 29600 29701 29800 29901 30000 30101 30200 30301 30400 30501 30600 30701 30800 30901 31000 31101 31200 31301 31400 31501 31600 31701 31800 31901 32000 32101 32200 32301 32400 32501 32600 32701 32800 32901 33000 33101 33200 33301 33400 33501 33600 33701 33800 33901 34000 34101 34200 34301 34400 34501 34600 34701 34800 34901 35000 35101 35200 35301 35400 35501 35600 35701 35800 35901 36000 36101 36200 36301 36400 36501 36600 36701 36800 36901 37000 37101 37200 37301 37400 37501 37600 37701 37800 37901 38000 38101 38200 38301 38400 38501 38600 38701 38800 38901 39000 39101 39200 39301 39400 39501 39600 39701 39800 39901 40000 40101 40200 40301 40400 40501 40600 40701 40800 40901 41000 41101 41200 41301 41400 41501 41600 41701 41800 41901 42000 42101 42200 42301 42400 42501 42600 42701 42800 42901 43000 43101 43200 43301 43400 43501 43600 43701 43800 43901 44000 44101 44200 44301 44400 44501 44600 44701 44800 44901 45000 45101 45200 45301 45400 45501 45600 45701 45800 45901 46000 46101 46200 46301 46400 46501 46600 46701 46800 46901 47000 47101 47200 47301 47400 47501 47600 47701 47800 47901 48000 48101 48200 48301 48400 48501 48600 48701 48800 48901 49000 49101 49200 49301 49400 49501 49600 49701 49800 49901 50000 50101 50200 50301 50400 50501 50600 50701 50800 50901 51000 51101 51200 51301 51400 51501 51600 51701 51800 51901 52000 52101 52200 52301 52400 52501 52600 52701 52800 52901 53000 53101 53200 53301 53400 53501 53600 53701 53800 53901 54000 54101 54200 54301 54400 54501 54600 54701 54800 54901 55000 55101 55200 55301 55400 55501 55600 55701 55800 55901 56000 56101 56200 56301 56400 56501 56600 56701 56800 56901 57000 57101 57200 57301 57400 57501 57600 57701 57800 57901 58000 58101 58200 58301 58400 58501 58600 58701 58800 58901 59000 59101 59200 59301 59400 59501 59600 59701 59800 59901 60000 60101 60200 60301 60400 60501 60600 60701 60800 60901 61000 61101 61200 61301 61400 61501 61600 61701 61800 61901 62000 62101 62200 62301 62400 62501 62600 62701 62800 62901 63000 63101 63200 63301 63400 63501 63600 63701 63800 63901 64000 64101 64200 64301 64400 64501 64600 64701 64800 64901 65000 65101 65200 65301 65400 65501 65600 65701 65800 65901 66000 66101 66200 66301 66400 66501 66600 66701 66800 66901 67000 67101 67200 67301 67400 67501 67600 67701 67800 67901 68000 68101 68200 68301 68400 68501 68600 68701 68800 68901 69000 69101 69200 69301 69400 69501 69600 69701 69800 69901 70000 70101 70200 70301 70400 70501 70600 70701 70800 70901 71000 71101 71200 71301 71400 71501 71600 71701 71800 71901 72000 72101 72200 72301 72400 72501 72600 72701 72800 72901 73000 73101 73200 73301 73400 73501 73600 73701 73800 73901 74000 74101 74200 74301 74400 74501 74600 74701 74800 74901 75000 75101 75200 75301 75400 75501 75600 75701 75800 75901 76000 76101 76200 76301 76400 76501 76600 76701 76800 76901 77000 77101 77200 77301 77400 77501 77600 77701 77800 77901 78000 78101 78200 78301 78400 78501 78600 78701 78800 78901 79000 79101 79200 79301 79400 79501 79600 79701 79800 79901 80000 80101 80200 80301 80400 80501 80600 80701 80800 80901 81000 81101 81200 81301 81400 81501 81600 81701 81800 81901 82000 82101 82200 82301 82400 82501 82600 82701 82800 82901 83000 83101 83200 83301 83400 83501 83600 83701 83800 83901 84000 84101 84200 84301 84400 84501 84600 84701 84800 84901 85000 85101 85200 85301 85400 85501 85600 85701 85800 85901 86000 86101 86200 86301 86400 86501 86600 86701 86800 86901 87000 87101 87200 87301 87400 87501 87600 87701 87800 87901 88000 88101 88200 88301 88400 88501 88600 88701 88800 88901 89000 89101 89200 89301 89400 89501 89600 89701 89800 89901"
           , " 0 101 202 300 401 502 600 701 802 900 1001 1102 1200 1301 1402 1500 1601 1702 1800 1901 2002 2100 2201 2302 2400 2501 2602 2700 2801 2902 3000 3101 3202 3300 3401 3502 3600 3701 3802 3900 4001 4102 4200 4301 4402 4500 4601 4702 4800 4901 5002 5100 5201 5302 5400 5501 5602 5700 5801 5902 6000 6101 6202 6300 6401 6502 6600 6701 6802 6900 7001 7102 7200 7301 7402 7500 7601 7702 7800 7901 8002 8100 8201 8302 8400 8501 8602 8700 8801 8902 9000 9101 9202 9300 9401 9502 9600 9701 9802 9900 10001 10102 10200 10301 10402 10500 10601 10702 10800 10901 11002 11100 11201 11302 11400 11501 11602 11700 11801 11902 12000 12101 12202 12300 12401 12502 12600 12701 12802 12900 13001 13102 13200 13301 13402 13500 13601 13702 13800 13901 14002 14100 14201 14302 14400 14501 14602 14700 14801 14902 15000 15101 15202 15300 15401 15502 15600 15701 15802 15900 16001 16102 16200 16301 16402 16500 16601 16702 16800 16901 17002 17100 17201 17302 17400 17501 17602 17700 17801 17902 18000 18101 18202 18300 18401 18502 18600 18701 18802 18900 19001 19102 19200 19301 19402 19500 19601 19702 19800 19901 20002 20100 20201 20302 20400 20501 20602 20700 20801 20902 21000 21101 21202 21300 21401 21502 21600 21701 21802 21900 22001 22102 22200 22301 22402 22500 22601 22702 22800 22901 23002 23100 23201 23302 23400 23501 23602 23700 23801 23902 24000 24101 24202 24300 24401 24502 24600 24701 24802 24900 25001 25102 25200 25301 25402 25500 25601 25702 25800 25901 26002 26100 26201 26302 26400 26501 26602 26700 26801 26902 27000 27101 27202 27300 27401 27502 27600 27701 27802 27900 28001 28102 28200 28301 28402 28500 28601 28702 28800 28901 29002 29100 29201 29302 29400 29501 29602 29700 29801 29902 30000 30101 30202 30300 30401 30502 30600 30701 30802 30900 31001 31102 31200 31301 31402 31500 31601 31702 31800 31901 32002 32100 32201 32302 32400 32501 32602 32700 32801 32902 33000 33101 33202 33300 33401 33502 33600 33701 33802 33900 34001 34102 34200 34301 34402 34500 34601 34702 34800 34901 35002 35100 35201 35302 35400 35501 35602 35700 35801 35902 36000 36101 36202 36300 36401 36502 36600 36701 36802 36900 37001 37102 37200 37301 37402 37500 37601 37702 37800 37901 38002 38100 38201 38302 38400 38501 38602 38700 38801 38902 39000 39101 39202 39300 39401 39502 39600 39701 39802 39900 40001 40102 40200 40301 40402 40500 40601 40702 40800 40901 41002 41100 41201 41302 41400 41501 41602 41700 41801 41902 42000 42101 42202 42300 42401 42502 42600 42701 42802 42900 43001 43102 43200 43301 43402 43500 43601 43702 43800 43901 44002 44100 44201 44302 44400 44501 44602 44700 44801 44902 45000 45101 45202 45300 45401 45502 45600 45701 45802 45900 46001 46102 46200 46301 46402 46500 46601 46702 46800 46901 47002 47100 47201 47302 47400 47501 47602 47700 47801 47902 48000 48101 48202 48300 48401 48502 48600 48701 48802 48900 49001 49102 49200 49301 49402 49500 49601 49702 49800 49901 50002 50100 50201 50302 50400 50501 50602 50700 50801 50902 51000 51101 51202 51300 51401 51502 51600 51701 51802 51900 52001 52102 52200 52301 52402 52500 52601 52702 52800 52901 53002 53100 53201 53302 53400 53501 53602 53700 53801 53902 54000 54101 54202 54300 54401 54502 54600 54701 54802 54900 55001 55102 55200 55301 55402 55500 55601 55702 55800 55901 56002 56100 56201 56302 56400 56501 56602 56700 56801 56902 57000 57101 57202 57300 57401 57502 57600 57701 57802 57900 58001 58102 58200 58301 58402 58500 58601 58702 58800 58901 59002 59100 59201 59302 59400 59501 59602 59700 59801 59902 60000 60101 60202 60300 60401 60502 60600 60701 60802 60900 61001 61102 61200 61301 61402 61500 61601 61702 61800 61901 62002 62100 62201 62302 62400 62501 62602 62700 62801 62902 63000 63101 63202 63300 63401 63502 63600 63701 63802 63900 64001 64102 64200 64301 64402 64500 64601 64702 64800 64901 65002 65100 65201 65302 65400 65501 65602 65700 65801 65902 66000 66101 66202 66300 66401 66502 66600 66701 66802 66900 67001 67102 67200 67301 67402 67500 67601 67702 67800 67901 68002 68100 68201 68302 68400 68501 68602 68700 68801 68902 69000 69101 69202 69300 69401 69502 69600 69701 69802 69900 70001 70102 70200 70301 70402 70500 70601 70702 70800 70901 71002 71100 71201 71302 71400 71501 71602 71700 71801 71902 72000 72101 72202 72300 72401 72502 72600 72701 72802 72900 73001 73102 73200 73301 73402 73500 73601 73702 73800 73901 74002 74100 74201 74302 74400 74501 74602 74700 74801 74902 75000 75101 75202 75300 75401 75502 75600 75701 75802 75900 76001 76102 76200 76301 76402 76500 76601 76702 76800 76901 77002 77100 77201 77302 77400 77501 77602 77700 77801 77902 78000 78101 78202 78300 78401 78502 78600 78701 78802 78900 79001 79102 79200 79301 79402 79500 79601 79702 79800 79901 80002 80100 80201 80302 80400 80501 80602 80700 80801 80902 81000 81101 81202 81300 81401 81502 81600 81701 81802 81900 82001 82102 82200 82301 82402 82500 82601 82702 82800 82901 83002 83100 83201 83302 83400 83501 83602 83700 83801 83902 84000 84101 84202 84300 84401 84502 84600 84701 84802 84900 85001 85102 85200 85301 85402 85500 85601 85702 85800 85901 86002 86100 86201 86302 86400 86501 86602 86700 86801 86902 87000 87101 87202 87300 87401 87502 87600 87701 87802 87900 88001 88102 88200 88301 88402 88500 88601 88702 88800 88901 89002 89100 89201 89302 89400 89501 89602 89700 89801 89902"
           , " 0 1 1 4 4 13 13 40 40 121 121 364 364 1093 1093 3280 3280 9841 9841 29524 29524 88573 88573 265720 265720 797161 797161 2391484 2391484 7174453 7174453 21523360 21523360 64570081 64570081 193710244 193710244 581130733 581130733 1743392200 1743392200 935209305 935209305 2805627916 2805627916 4121916453 4121916453 3775814768 3775814768 2737509713 2737509713 3917561844 3917561844 3162750941 3162750941 898318232 898318232 2694954697 2694954697 3789896796 3789896796 2779755797 2779755797 4044300096 4044300096 3542965697 3542965697 2038962500 2038962500 1821920205 1821920205 1170793320 1170793320 3512379961 3512379961 1947205292 1947205292 1546648581 1546648581 344978448 344978448 1034935345 1034935345 3104806036 3104806036 724483517 724483517 2173450552 2173450552 2225384361 2225384361 2381185788 2381185788 2848590069 2848590069 4250802912 4250802912 4162474145 4162474145 3897487844 3897487844 3102528941 3102528941 717652232 717652232 2152956697 2152956697 2163902796 2163902796 2196741093 2196741093 2295255984 2295255984 2590800657 2590800657 3477434676 3477434676 1842369437 1842369437 1232141016 1232141016 3696423049 3696423049 2499334556 2499334556 3203036373 3203036373 1019174528 1019174528 3057523585 3057523585 582636164 582636164 1747908493 1747908493 948758184 948758184 2846274553 2846274553 4243856364 4243856364 4141634501 4141634501 3834968912 3834968912 2914972145 2914972145 154981844 154981844 464945533 464945533 1394836600 1394836600 4184509801 4184509801 3963594812 3963594812 3300849845 3300849845 1312614944 1312614944 3937844833 3937844833 3223599908 3223599908 1080865133 1080865133 3242595400 3242595400 1137851609 1137851609 3413554828 3413554828 1650729893 1650729893 657222384 657222384 1971667153 1971667153 1620034164 1620034164 565135197 565135197 1695405592 1695405592 791249481 791249481 2373748444 2373748444 2826278037 2826278037 4183866816 4183866816 3961665857 3961665857 3295062980 3295062980 1295254349 1295254349 3885763048 3885763048 3067354553 3067354553 612129068 612129068 1836387205 1836387205 1214194320 1214194320 3642582961 3642582961 2337814292 2337814292 2718475581 2718475581 3860459448 3860459448 2991443753 2991443753 384396668 384396668 1153190005 1153190005 3459570016 3459570016 1788775457 1788775457 1071359076 1071359076 3214077229 3214077229 1052297096 1052297096 3156891289 3156891289 880739276 880739276 2642217829 2642217829 3631686192 3631686192 2305123985 2305123985 2620404660 2620404660 3566246685 3566246685 2108805464 2108805464 2031449097 2031449097 1799379996 1799379996 1103172693 1103172693 3309518080 3309518080 1338619649 1338619649 4015858948 4015858948 3457642253 3457642253 1782992168 1782992168 1054009209 1054009209 3162027628 3162027628 896148293 896148293 2688444880 2688444880 3770367345 3770367345 2721167444 2721167444 3868535037 3868535037 3015670520 3015670520 457076969 457076969 1371230908 1371230908 4113692725 4113692725 3751143584 3751143584 2663496161 2663496161 3695521188 3695521188 2496628973 2496628973 3194919624 3194919624 994824281 994824281 2984472844 2984472844 363483941 363483941 1090451824 1090451824 3271355473 3271355473 1224131828 1224131828 3672395485 3672395485 2427251864 2427251864 2986788297 2986788297 370430300 370430300 1111290901 1111290901 3333872704 3333872704 1411683521 1411683521 4235050564 4235050564 4115217101 4115217101 3755716712 3755716712 2677215545 2677215545 3736679340 3736679340 2620103429 2620103429 3565342992 3565342992 2106094385 2106094385 2023315860 2023315860 1774980285 1774980285 1029973560 1029973560 3089920681 3089920681 679827452 679827452 2039482357 2039482357 1823479776 1823479776 1175472033 1175472033 3526416100 3526416100 1989313709 1989313709 1672973832 1672973832 723954201 723954201 2171862604 2171862604 2220620517 2220620517 2366894256 2366894256 2805715473 2805715473 4122179124 4122179124 3776602781 3776602781 2739873752 2739873752 3924653961 3924653961 3184027292 3184027292 962147285 962147285 2886441856 2886441856 69390977 69390977 208172932 208172932 624518797 624518797 1873556392 1873556392 1325701881 1325701881 3977105644 3977105644 3341382341 3341382341 1434212432 1434212432 7670001 7670001 23010004 23010004 69030013 69030013 207090040 207090040 621270121 621270121 1863810364 1863810364 1296463797 1296463797 3889391392 3889391392 3078239585 3078239585 644784164 644784164 1934352493 1934352493 1508090184 1508090184 229303257 229303257 687909772 687909772 2063729317 2063729317 1896220656 1896220656 1393694673 1393694673 4181084020 4181084020 3953317469 3953317469 3270017816 3270017816 1220118857 1220118857 3660356572 3660356572 2391135125 2391135125 2878438080 2878438080 45379649 45379649 136138948 136138948 408416845 408416845 1225250536 1225250536 3675751609 3675751609 2437320236 2437320236 3016993413 3016993413 461045648 461045648 1383136945 1383136945 4149410836 4149410836 3858297917 3858297917 2984959160 2984959160 364942889 364942889 1094828668 1094828668 3284486005 3284486005 1263523424 1263523424 3790570273 3790570273 2781776228 2781776228 4050361389 4050361389 3561149576 3561149576 2093514137 2093514137 1985575116 1985575116 1661758053 1661758053 690306864 690306864 2070920593 2070920593 1917794484 1917794484 1458416157 1458416157 80281176 80281176 240843529 240843529 722530588 722530588 2167591765 2167591765 2207808000 2207808000 2328456705 2328456705 2690402820 2690402820 3776241165 3776241165 2738788904 2738788904 3921399417 3921399417 3174263660 3174263660 932856389 932856389 2798569168 2798569168 4100740209 4100740209 3712286036 3712286036 2546923517 2546923517 3345803256 3345803256 1447475177 1447475177 47458236 47458236 142374709 142374709 427124128 427124128 1281372385 1281372385 3844117156 3844117156 2942416877 2942416877 237316040 237316040 711948121 711948121 2135844364 2135844364 2112565797 2112565797 2042730096 2042730096 1833222993 1833222993 1204701684 1204701684 3614105053 3614105053 2252380568 2252380568 2462174409 2462174409 3091555932 3091555932 684733205 684733205 2054199616 2054199616 1867631553 1867631553 1307927364 1307927364 3923782093 3923782093 3181411688 3181411688 954300473 954300473 2862901420 2862901420 4293736965 4293736965 4291276304 4291276304 4283894321 4283894321 4261748372 4261748372 4195310525 4195310525 3995996984 3995996984 3398056361 3398056361 1604234492 1604234492 517736181 517736181 1553208544 1553208544 364658337 364658337 1093975012 1093975012 3281925037 3281925037 1255840520 1255840520 3767521561 3767521561 2712630092 2712630092 3842922981 3842922981 2938834352 2938834352 226568465 226568465 679705396 679705396 2039116189 2039116189 1822381272 1822381272 1172176521 1172176521 3516529564 3516529564 1959654101 1959654101 1583995008 1583995008 457017729 457017729 1371053188 1371053188 4113159565 4113159565 3749544104 3749544104 2658697721 2658697721 3681125868 3681125868 2453443013 2453443013 3065361744 3065361744 606150641 606150641 1818451924 1818451924 1160388477 1160388477 3481165432 3481165432 1853561705 1853561705 1265717820 1265717820 3797153461 3797153461 2801525792 2801525792 4109610081 4109610081 3738895652 3738895652 2626752365 2626752365 3585289800 3585289800 2165934809 2165934809 2202837132 2202837132 2313544101 2313544101 2645665008 2645665008 3642027729 3642027729 2336148596 2336148596 2713478493 2713478493 3845468184 3845468184 2946469961 2946469961 249475292 249475292 748425877 748425877 2245277632 2245277632 2440865601 2440865601 3027629508 3027629508 492953933 492953933 1478861800 1478861800 141618105 141618105 424854316 424854316 1274562949 1274562949 3823688848 3823688848 2881131953 2881131953 53461268 53461268 160383805 160383805 481151416 481151416 1443454249 1443454249 35395452 35395452 106186357 106186357 318559072 318559072 955677217 955677217 2867031652 2867031652 11160365 11160365 33481096 33481096 100443289 100443289 301329868 301329868 903989605 903989605 2711968816 2711968816 3840939153 3840939153 2932882868 2932882868 208714013 208714013 626142040 626142040 1878426121 1878426121 1340311068 1340311068 4020933205 4020933205 3472865024 3472865024 1828660481 1828660481 1191014148 1191014148 3573042445 3573042445 2129192744 2129192744 2092610937 2092610937 1982865516 1982865516 1653629253 1653629253 665920464 665920464 1997761393 1997761393 1698316884 1698316884 799983357 799983357 2399950072 2399950072 2904882921 2904882921 124714172 124714172 374142517 374142517 1122427552 1122427552 3367282657 3367282657 1511913380 1511913380 240772845 240772845 722318536 722318536 2166955609 2166955609 2205899532 2205899532 2322731301 2322731301 2673226608 2673226608 3724712529 3724712529 2584202996 2584202996 3457641693 3457641693 1782990488 1782990488 1054004169 1054004169 3162012508 3162012508 896102933 896102933 2688308800 2688308800 3769959105 3769959105 2719942724 2719942724 3864860877 3864860877 3004648040 3004648040 424009529 424009529 1272028588 1272028588 3816085765 3816085765 2858322704 2858322704 4280000817 4280000817 4250067860 4250067860 4160268989 4160268989 3890872376 3890872376 3082682537 3082682537 658113020 658113020 1974339061 1974339061 1628049888 1628049888 589182369 589182369 1767547108 1767547108 1007674029 1007674029 3023022088 3023022088 479131673 479131673 1437395020 1437395020 17217765 17217765 51653296 51653296 154959889 154959889 464879668 464879668 1394639005 1394639005 4183917016 4183917016 3961816457 3961816457 3295514780 3295514780 1296609749 1296609749 3889829248 3889829248 3079553153 3079553153 648724868"
           , " 0 101 2 103 4 105 6 107 8 109 10 111 12 113 14 115 16 117 18 119 20 121 22 123 24 125 26 127 28 129 30 131 32 133 34 135 36 137 38 139 40 141 42 143 44 145 46 147 48 149 50 151 52 153 54 155 56 157 58 159 60 161 62 163 64 165 66 167 68 169 70 171 72 173 74 175 76 177 78 179 80 181 82 183 84 185 86 187 88 189 90 191 92 193 94 195 96 197 98 199 100 201 102 203 104 205 106 207 108 209 110 211 112 213 114 215 116 217 118 219 120 221 122 223 124 225 126 227 128 229 130 231 132 233 134 235 136 237 138 239 140 241 142 243 144 245 146 247 148 249 150 251 152 253 154 255 156 257 158 259 160 261 162 263 164 265 166 267 168 269 170 271 172 273 174 275 176 277 178 279 180 281 182 283 184 285 186 287 188 289 190 291 192 293 194 295 196 297 198 299 200 301 202 303 204 305 206 307 208 309 210 311 212 313 214 315 216 317 218 319 220 321 222 323 224 325 226 327 228 329 230 331 232 333 234 335 236 337 238 339 240 341 242 343 244 345 246 347 248 349 250 351 252 353 254 355 256 357 258 359 260 361 262 363 264 365 266 367 268 369 270 371 272 373 274 375 276 377 278 379 280 381 282 383 284 385 286 387 288 389 290 391 292 393 294 395 296 397 298 399 300 401 302 403 304 405 306 407 308 409 310 411 312 413 314 415 316 417 318 419 320 421 322 423 324 425 326 427 328 429 330 431 332 433 334 435 336 437 338 439 340 441 342 443 344 445 346 447 348 449 350 451 352 453 354 455 356 457 358 459 360 461 362 463 364 465 366 467 368 469 370 471 372 473 374 475 376 477 378 479 380 481 382 483 384 485 386 487 388 489 390 491 392 493 394 495 396 497 398 499 400 501 402 503 404 505 406 507 408 509 410 511 412 513 414 515 416 517 418 519 420 521 422 523 424 525 426 527 428 529 430 531 432 533 434 535 436 537 438 539 440 541 442 543 444 545 446 547 448 549 450 551 452 553 454 555 456 557 458 559 460 561 462 563 464 565 466 567 468 569 470 571 472 573 474 575 476 577 478 579 480 581 482 583 484 585 486 587 488 589 490 591 492 593 494 595 496 597 498 599 500 601 502 603 504 605 506 607 508 609 510 611 512 613 514 615 516 617 518 619 520 621 522 623 524 625 526 627 528 629 530 631 532 633 534 635 536 637 538 639 540 641 542 643 544 645 546 647 548 649 550 651 552 653 554 655 556 657 558 659 560 661 562 663 564 665 566 667 568 669 570 671 572 673 574 675 576 677 578 679 580 681 582 683 584 685 586 687 588 689 590 691 592 693 594 695 596 697 598 699 600 701 602 703 604 705 606 707 608 709 610 711 612 713 614 715 616 717 618 719 620 721 622 723 624 725 626 727 628 729 630 731 632 733 634 735 636 737 638 739 640 741 642 743 644 745 646 747 648 749 650 751 652 753 654 755 656 757 658 759 660 761 662 763 664 765 666 767 668 769 670 771 672 773 674 775 676 777 678 779 680 781 682 783 684 785 686 787 688 789 690 791 692 793 694 795 696 797 698 799 700 801 702 803 704 805 706 807 708 809 710 811 712 813 714 815 716 817 718 819 720 821 722 823 724 825 726 827 728 829 730 831 732 833 734 835 736 837 738 839 740 841 742 843 744 845 746 847 748 849 750 851 752 853 754 855 756 857 758 859 760 861 762 863 764 865 766 867 768 869 770 871 772 873 774 875 776 877 778 879 780 881 782 883 784 885 786 887 788 889 790 891 792 893 794 895 796 897 798 899 800 901 802 903 804 905 806 907 808 909 810 911 812 913 814 915 816 917 818 919 820 921 822 923 824 925 826 927 828 929 830 931 832 933 834 935 836 937 838 939 840 941 842 943 844 945 846 947 848 949 850 951 852 953 854 955 856 957 858 959 860 961 862 963 864 965 866 967 868 969 870 971 872 973 874 975 876 977 878 979 880 981 882 983 884 985 886 987 888 989 890 991 892 993 894 995 896 997 898 999"
           , " 0 101 202 3 104 205 6 107 208 9 110 211 12 113 214 15 116 217 18 119 220 21 122 223 24 125 226 27 128 229 30 131 232 33 134 235 36 137 238 39 140 241 42 143 244 45 146 247 48 149 250 51 152 253 54 155 256 57 158 259 60 161 262 63 164 265 66 167 268 69 170 271 72 173 274 75 176 277 78 179 280 81 182 283 84 185 286 87 188 289 90 191 292 93 194 295 96 197 298 99 200 301 102 203 304 105 206 307 108 209 310 111 212 313 114 215 316 117 218 319 120 221 322 123 224 325 126 227 328 129 230 331 132 233 334 135 236 337 138 239 340 141 242 343 144 245 346 147 248 349 150 251 352 153 254 355 156 257 358 159 260 361 162 263 364 165 266 367 168 269 370 171 272 373 174 275 376 177 278 379 180 281 382 183 284 385 186 287 388 189 290 391 192 293 394 195 296 397 198 299 400 201 302 403 204 305 406 207 308 409 210 311 412 213 314 415 216 317 418 219 320 421 222 323 424 225 326 427 228 329 430 231 332 433 234 335 436 237 338 439 240 341 442 243 344 445 246 347 448 249 350 451 252 353 454 255 356 457 258 359 460 261 362 463 264 365 466 267 368 469 270 371 472 273 374 475 276 377 478 279 380 481 282 383 484 285 386 487 288 389 490 291 392 493 294 395 496 297 398 499 300 401 502 303 404 505 306 407 508 309 410 511 312 413 514 315 416 517 318 419 520 321 422 523 324 425 526 327 428 529 330 431 532 333 434 535 336 437 538 339 440 541 342 443 544 345 446 547 348 449 550 351 452 553 354 455 556 357 458 559 360 461 562 363 464 565 366 467 568 369 470 571 372 473 574 375 476 577 378 479 580 381 482 583 384 485 586 387 488 589 390 491 592 393 494 595 396 497 598 399 500 601 402 503 604 405 506 607 408 509 610 411 512 613 414 515 616 417 518 619 420 521 622 423 524 625 426 527 628 429 530 631 432 533 634 435 536 637 438 539 640 441 542 643 444 545 646 447 548 649 450 551 652 453 554 655 456 557 658 459 560 661 462 563 664 465 566 667 468 569 670 471 572 673 474 575 676 477 578 679 480 581 682 483 584 685 486 587 688 489 590 691 492 593 694 495 596 697 498 599 700 501 602 703 504 605 706 507 608 709 510 611 712 513 614 715 516 617 718 519 620 721 522 623 724 525 626 727 528 629 730 531 632 733 534 635 736 537 638 739 540 641 742 543 644 745 546 647 748 549 650 751 552 653 754 555 656 757 558 659 760 561 662 763 564 665 766 567 668 769 570 671 772 573 674 775 576 677 778 579 680 781 582 683 784 585 686 787 588 689 790 591 692 793 594 695 796 597 698 799 600 701 802 603 704 805 606 707 808 609 710 811 612 713 814 615 716 817 618 719 820 621 722 823 624 725 826 627 728 829 630 731 832 633 734 835 636 737 838 639 740 841 642 743 844 645 746 847 648 749 850 651 752 853 654 755 856 657 758 859 660 761 862 663 764 865 666 767 868 669 770 871 672 773 874 675 776 877 678 779 880 681 782 883 684 785 886 687 788 889 690 791 892 693 794 895 696 797 898 699 800 901 702 803 904 705 806 907 708 809 910 711 812 913 714 815 916 717 818 919 720 821 922 723 824 925 726 827 928 729 830 931 732 833 934 735 836 937 738 839 940 741 842 943 744 845 946 747 848 949 750 851 952 753 854 955 756 857 958 759 860 961 762 863 964 765 866 967 768 869 970 771 872 973 774 875 976 777 878 979 780 881 982 783 884 985 786 887 988 789 890 991 792 893 994 795 896 997 798 899 1000 801 902 1003 804 905 1006 807 908 1009 810 911 1012 813 914 1015 816 917 1018 819 920 1021 822 923 1024 825 926 1027 828 929 1030 831 932 1033 834 935 1036 837 938 1039 840 941 1042 843 944 1045 846 947 1048 849 950 1051 852 953 1054 855 956 1057 858 959 1060 861 962 1063 864 965 1066 867 968 1069 870 971 1072 873 974 1075 876 977 1078 879 980 1081 882 983 1084 885 986 1087 888 989 1090 891 992 1093 894 995 1096 897 998 1099"
           , " 0 1 7 7 22 112 112 337 1687 1687 5062 25312 25312 75937 379687 379687 1139062 5695312 5695312 17085937 85429687 85429687 256289062 1281445312 1281445312 3844335937 2041810503 2041810503 1830464214 562386480 562386480 1687159441 4140829911 4140829911 3832555142 1982906528 1982906528 1653752289 3973794151 3973794151 3331447862 3772337424 3772337424 2727077681 750486519 750486519 2251459558 2667363200 2667363200 3707122305 1355742343 1355742343 4067227030 3156265968 3156265968 878863313 99349271 99349271 298047814 1490239072 1490239072 175749921 878749607 878749607 2636248822 296342224 296342224 889026673 150166071 150166071 450498214 2252491072 2252491072 2462505921 3722595015 3722595015 2577850454 4350384 4350384 13051153 65255767 65255767 195767302 978836512 978836512 2936509537 1797645799 1797645799 1097970102 1194883216 1194883216 3584649649 743379063 743379063 2230137190 2560751360 2560751360 3387286785 4051532039 4051532039 3564661526 643438448 643438448 1930315345 1061642135 1061642135 3184926406 3039730144 3039730144 529255841 2646279207 2646279207 3643870326 1039482448 1039482448 3118447345 2707334839 2707334839 3827037222 1955316928 1955316928 1570983489 3559950151 3559950151 2089915862 1859644720 1859644720 1283966865 2124867031 2124867031 2079633798 1808234400 1808234400 1129735905 1353712231 1353712231 4061136694 3125814288 3125814288 787508273 3937541367 3937541367 3222689510 3228545664 3228545664 1095702401 1183544711 1183544711 3550634134 573301488 573301488 1719904465 9587735 9587735 28763206 143816032 143816032 431448097 2157240487 2157240487 2176754166 2293836240 2293836240 2586541425 47805239 47805239 143415718 717078592 717078592 2151235777 2166244295 2166244295 2203765590 2428893360 2428893360 2991712785 2073662039 2073662039 1926018822 1040159520 1040159520 3120478561 2717490919 2717490919 3857505462 2107658128 2107658128 2028007089 1550100855 1550100855 355335270 1776676352 1776676352 1035061761 880341511 880341511 2641024534 320220784 320220784 960662353 508344471 508344471 1525033414 3330199776 3330199776 1400664737 2708356391 2708356391 3830101878 1970640208 1970640208 1616953329 3789799351 3789799351 2779463462 1012415424 1012415424 3037246273 2301329479 2301329479 2609021142 160203824 160203824 480611473 2403057367 2403057367 2914204806 1686122144 1686122144 763399137 3816995687 3816995687 2861052470 1420360464 1420360464 4261081393 4125537783 4125537783 3786678758 1753524608 1753524608 965606529 533065351 533065351 1599196054 3701012976 3701012976 2513104337 3975587095 3975587095 3336826694 3799231584 3799231584 2807760161 1153898919 1153898919 3461696758 128614608 128614608 385843825 1929219127 1929219127 1492690086 3168483136 3168483136 915514817 282606791 282606791 847820374 4239101872 4239101872 4127371025 3456985943 3456985943 1781023238 315181600 315181600 945544801 432756711 432756711 1298270134 2196383376 2196383376 2294182833 2880979575 2880979575 53004134 265020672 265020672 795062017 3975310087 3975310087 3335995670 3795076464 3795076464 2795294801 1091572119 1091572119 3274716358 3488679904 3488679904 1876105121 790591015 790591015 2371773046 3268930640 3268930640 1216857329 1789319351 1789319351 1072990758 1069986496 1069986496 3209959489 3164895559 3164895559 904752086 228793136 228793136 686379409 3431897047 3431897047 1705756550 4233815456 4233815456 4111511777 3377689703 3377689703 1543134518 3420705296 3420705296 1672181297 4065939191 4065939191 3607882982 859545728 859545728 2578637185 8284039 8284039 24852118 124260592 124260592 372781777 1863908887 1863908887 1296759366 2188829536 2188829536 2271521313 2767671975 2767671975 4008048630 2860373968 2860373968 4286154609 4250903863 4250903863 4162776998 3634015808 3634015808 2312112833 2970629575 2970629575 321954134 1609770672 1609770672 534344721 2671723607 2671723607 3720203526 1421148448 1421148448 4263445345 4137357543 4137357543 3822138038 1930821008 1930821008 1497495729 3192511351 3192511351 987599462 643030016 643030016 1929090049 1055515655 1055515655 3166546966 2947832944 2947832944 253564241 1267821207 1267821207 3803463622 1837448928 1837448928 1217379489 1791930151 1791930151 1080823158 1109148496 1109148496 3327445489 3752325559 3752325559 2667042086 450308544 450308544 1350925633 2459660871 2459660871 3084015318 2535174704 2535174704 3310556817 3667882199 3667882199 2413712006 3478625440 3478625440 1845941729 639774055 639774055 1919322166 1006676240 1006676240 3020028721 2215241719 2215241719 2350757862 3163854720 3163854720 901629569 213180551 213180551 639541654 3197708272 3197708272 1003190225 720983831 720983831 2162951494 2224822880 2224822880 2379501345 3307572135 3307572135 1332781814 2368941776 2368941776 2811858033 1174388279 1174388279 3523164838 435955008 435955008 1307865025 2244357831 2244357831 2438106198 3600596400 3600596400 2211854609 2469338455 2469338455 3113048070 2680338464 2680338464 3746048097 1550371303 1550371303 356146614 1780733072 1780733072 1047231921 941192311 941192311 2823576934 1232982784 1232982784 3698948353 1314872583 1314872583 3944617750 2543219568 2543219568 3334691409 3788555159 3788555159 2775730886 993752544 993752544 2981257633 2021386279 2021386279 1769191542 256023120 256023120 768069361 3840346807 3840346807 2931105830 1770627264 1770627264 1016914497 789605191 789605191 2368815574 3254143280 3254143280 1172495249 1567508951 1567508951 407559558 2037797792 2037797792 1818426081 502195815 502195815 1506587446 3237969936 3237969936 1123975217 1324908791 1324908791 3974726374 2693762688 2693762688 3786320769 1751734663 1751734663 960236694 506216176 506216176 1518648529 3298275351 3298275351 1304891462 2229490016 2229490016 2393502753 3377579175 3377579175 1542802934 3419047376 3419047376 1667207537 4041070391 4041070391 3533276582 486513728 486513728 1459541185 3002738631 3002738631 418281302 2091406512 2091406512 1979252241 1306326615 1306326615 3918979846 2415030048 2415030048 2950122849 1865712359 1865712359 1302169782 2215881616 2215881616 2352677553 3173453175 3173453175 930424934 357157376 357157376 1071472129 1062393351 1062393351 3187180054 3050998384 3050998384 563060561 2815302807 2815302807 4150941126 3574836448 3574836448 2134574753 2082939175 2082939175 1953850230 1179316560 1179316560 3537949681 509879223 509879223 1529637670 3353221056 3353221056 1469728577 3053675591 3053675591 571092182 2855460912 2855460912 4271415441 4177208023 4177208023 3941689478 2528578208 2528578208 3290767329 3568934759 3568934759 2116869686 1994413840 1994413840 1688274225 4146403831 4146403831 3849276902 2066515328 2066515328 1904578689 932958855 932958855 2798876566 1109480944 1109480944 3328442833 3757312279 3757312279 2682002246 525109344 525109344 1575328033 3581672871 3581672871 2155084022 2185485520 2185485520 2261489265 2717511735 2717511735 3857567910 2107970368 2107970368 2028943809 1554784455 1554784455 369386070 1846930352 1846930352 1245823761 1934151511 1934151511 1507487238 3242468896 3242468896 1137472097 1392393191 1392393191 4177179574 3706028688 3706028688 2528151473 4050822775 4050822775 3562533734 632799488 632799488 1898398465 902057735 902057735 2706173206 645964144 645964144 1937892433 1099527575 1099527575 3298582726 3608011744 3608011744 2234100641 2580568615 2580568615 3446738550 53823568 53823568 161470705 807353527 807353527 2422060582 3520368320 3520368320 1971170369 1265917255 1265917255 3797751766 1808889648 1808889648 1131701649 1363540951 1363540951 4090622854 3273245088 3273245088 1229800673 1854036071 1854036071 1267140918 2040737296 2040737296 1827244593 546288375 546288375 1638865126 3899358336 3899358336 3108140417 2655800199 2655800199 3672433302 1182297328 1182297328 3546891985 554590743 554590743 1663772230 4023893856 4023893856 3481746977 228865703 228865703 686597110 3432985552 3432985552 1709022065 4250143031 4250143031 4160494502 3622603328 3622603328 2277875393 2799442375 2799442375 4103359830 3336929968 3336929968 1420855313 2809309271 2809309271 4132960518 3484933408 3484933408 1864865633 734393575 734393575 2203180726 2425969040 2425969040 2982939825 2029797239 2029797239 1794424422 382187520 382187520 1146562561 1437845511 1437845511 18569238 92846192 92846192 278538577 1392692887 1392692887 4178078662 3710524128 3710524128 2541637793 4118254375 4118254375 3764828534 1644273488 1644273488 637853169 3189265847 3189265847 977862950 594347456 594347456 1783042369 325277255 325277255 975831766 584191536 584191536 1752574609 172938455 172938455 518815366 2594076832 2594076832 3487263201 256446823 256446823 769340470 3846702352 3846702352 2950172465 1865960439 1865960439 1302914022 2219602816 2219602816 2363841153 3229271175 3229271175 1097878934 1194427376 1194427376 3583282129 736541463 736541463 2209624390 2458187360 2458187360 3079594785 2513072039 2513072039 3244248822 3336342224 3336342224 1419092081 2800493111 2800493111 4106512038 3352691008 3352691008 1468138433 3045724871 3045724871 547240022 2736200112 2736200112 3913633041 2388296023 2388296023 2869920774 1464701984 1464701984 99138657 495693287 495693287 1487079862 3140432016 3140432016 831361457 4156807287 4156807287 3880487270 2222567168 2222567168 2372734209 3273736455 3273736455 1231274774 1861406576 1861406576 1289252433 2151294871 2151294871 2158917318 2204652000 2204652000 2318988705 3005008935 3005008935 425092214 2125461072 2125461072 2081415921 1817145015 1817145015 1156467750 1487371456 1487371456 167147073 835735367 835735367 2507206102 3946095920 3946095920 3248353169 3356863959 3356863959 1480657286 3108319136"
           , " 0 1 7 52 472 5197 67567 1013512 17229712 327364537 2579687991 3498248956 1556877992 3381000133 3559723359 2977241744 3759697056 2740378097 2609741799 2995682372 2563892984 2873215933 445698127 3767942808 4240571184 1520765609 3291165975 625502220 1293888200 3324959797 959084735 292796192 1851883328 3817098721 1386806727 3973997140 2338982424 3624989997 4246322863 452057128 2256889040 2638196633 908414455 1722646300 2991665384 1658610341 3926906399 3688920496 1343002592 4108237777 2615155111 3073004132 542886712 2254303389 905933583 1774379960 2936439920 2683141769 394974423 4052283436 700024072 203614997 3977038207 2572678720 1163073152 2038727617 567833479 3643075700 885164632 2778799629 968723823 1088553288 3221404176 1100011385 692939191 1554602812 1631029032 3701396869 1298723551 338614480 2977323808 4267443633 4048530279 1794691204 2655102840 3051019645 3840388559 2053099736 2621400496 1079253609 2071374999 1104502860 2469566280 2247393781 3850629695 1030864224 1388299712 135504289 924541255 3595083412 1057260184 4170419949 237597743 1938092648 1334437712 2393483097 3005758839 1993056092 2996442472 3385872485 953509791 2179286000 713078368 2954999697 2385065255 1194260132 3384703928 836473437 675709071 2580678136 3468140272 944496201 3768302679 3057825900 1189437832 2196152533 1575809791 2399538304 2501020928 3519326081 3716073223 2369681588 900395736 4182460365 4095374063 1744808840 3886410896 3611107129 3844262199 3102296956 4162050984 1039389509 4168234079 2282272528 2446764448 3338850673 3325671143 1820443844 3800909816 2600668989 1117317967 3539895064 1631203376 2563230249 1764164631 3194353804 3400328136 1656506293 1126484927 2866406304 993422400 3047855457 2710545607 1585150676 1823529752 2292926637 3335358895 653733032 1264699856 3531489049 1646922999 2253873052 197122536 3977010725 702306591 1696477744 1856189664 1817334609 248393895 3274062564 820579384 1517573149 4158385679 1414154296 2131892592 658169353 684032983 3109298348 3974372872 3048765077 1938324607 3643949760 2761319296 3478678337 291175047 2180293876 2157001560 1612091789 50313327 2895148488 1313373968 1008731897 514525367 3253394364 3493400616 1268576517 4231058911 3542791504 4170274848 3588439345 3199443559 449927428 2240596088 3251790077 3448539343 261772632 1678400176 4254603753 3835968407 362950860 1147539528 1553870197 4277470527 768879072 1629319872 383854881 2087569479 656340756 3594982296 829432429 116260655 2289075944 3563392080 1951758041 546487415 3992502236 2962914920 2930281445 1879878303 2813542512 399250272 3859320593 3459714087 1253580580 3115547832 725628381 1252506511 1515432568 1550709744 710049225 3547343703 1902455020 2962078344 2830134357 1724343807 671389952 825661952 14143233 3017084423 2498720052 458056664 3340434253 1381326319 2109497352 3527569808 533827257 1062086711 1280707580 545203368 1806839493 2542589791 1941754768 1694394016 3415558385 2535812583 1368362308 790112504 425775805 933922383 2371569560 3305628976 1348274601 1565938455 3123841292 3644202184 2075276085 3722223295 1384681504 97311040 508517601 3390950343 1239094100 3315543064 603593773 3329414319 588841256 1290514128 3351727769 3821685751 4267163676 469893864 4173126053 3595459615 600600240"
           , " 0 1 7 52 472 5197 67567 1013512 17229712 327364537 2579687991 3498248956 1556877992 3381000133 3559723359 2977241744 3759697056 2740378097 2609741799 2995682372 2563892984 2873215933 445698127 3767942808 4240571184 1520765609 3291165975 625502220 1293888200 3324959797 959084735 292796192 1851883328 3817098721 1386806727 3973997140 2338982424 3624989997 4246322863 452057128 2256889040 2638196633 908414455 1722646300 2991665384 1658610341 3926906399 3688920496 1343002592 4108237777 2615155111 3073004132 542886712 2254303389 905933583 1774379960 2936439920 2683141769 394974423 4052283436 700024072 203614997 3977038207 2572678720 1163073152 2038727617 567833479 3643075700 885164632 2778799629 968723823 1088553288 3221404176 1100011385 692939191 1554602812 1631029032 3701396869 1298723551 338614480 2977323808 4267443633 4048530279 1794691204 2655102840 3051019645 3840388559 2053099736 2621400496 1079253609 2071374999 1104502860 2469566280 2247393781 3850629695 1030864224 1388299712 135504289 924541255 3595083412 1057260184 4170419949 237597743 1938092648 1334437712 2393483097 3005758839 1993056092 2996442472 3385872485 953509791 2179286000 713078368 2954999697 2385065255 1194260132 3384703928 836473437 675709071 2580678136 3468140272 944496201 3768302679 3057825900 1189437832 2196152533 1575809791 2399538304 2501020928 3519326081 3716073223 2369681588 900395736 4182460365 4095374063 1744808840 3886410896 3611107129 3844262199 3102296956 4162050984 1039389509 4168234079 2282272528 2446764448 3338850673 3325671143 1820443844 3800909816 2600668989 1117317967 3539895064 1631203376 2563230249 1764164631 3194353804 3400328136 1656506293 1126484927 2866406304 993422400 3047855457 2710545607 1585150676 1823529752 2292926637 3335358895 653733032 1264699856 3531489049 1646922999 2253873052 197122536 3977010725 702306591 1696477744 1856189664 1817334609 248393895 3274062564 820579384 1517573149 4158385679 1414154296 2131892592 658169353 684032983 3109298348 3974372872 3048765077 1938324607 3643949760 2761319296 3478678337 291175047 2180293876 2157001560 1612091789 50313327 2895148488 1313373968 1008731897 514525367 3253394364 3493400616 1268576517 4231058911 3542791504 4170274848 3588439345 3199443559 449927428 2240596088 3251790077 3448539343 261772632 1678400176 4254603753 3835968407 362950860 1147539528 1553870197 4277470527 768879072 1629319872 383854881 2087569479 656340756 3594982296 829432429 116260655 2289075944 3563392080 1951758041 546487415 3992502236 2962914920 2930281445 1879878303 2813542512 399250272 3859320593 3459714087 1253580580 3115547832 725628381 1252506511 1515432568 1550709744 710049225 3547343703 1902455020 2962078344 2830134357 1724343807 671389952 825661952 14143233 3017084423 2498720052 458056664 3340434253 1381326319 2109497352 3527569808 533827257 1062086711 1280707580 545203368 1806839493 2542589791 1941754768 1694394016 3415558385 2535812583 1368362308 790112504 425775805 933922383 2371569560 3305628976 1348274601 1565938455 3123841292 3644202184 2075276085 3722223295 1384681504 97311040 508517601 3390950343 1239094100 3315543064 603593773 3329414319 588841256 1290514128 3351727769 3821685751 4267163676 469893864 4173126053 3595459615 600600240"
           , " 6028805355922668544"
           , " 6028805355922668544"
           ]
```

## Rows that are the slots of loops combined

A flattened loop's rows can be under the slots of two flattened loops combined (or of a
flattened loop beside an array). Combined with another loop as far as the shorter, there is
a loop over pieces under each of those slots: of the row there and the other loop, whose
cursor, and whatever is carried along it, go on from one of the slots to the next.

``` unison
use Nat + *

rowsOfCombined : Nat -> Nat -> [Text]
rowsOfCombined n k =
  m x = Nat.mod (x * 5 + 2) 4
  w x = Nat.mod (x * 3 + 1) 5
  count j = builtin.Loop.expand (builtin.Loop.scalar j)
  rows = builtin.Loop.expand (builtin.Loop.map m (count n))
  deep = builtin.Loop.expand (builtin.Loop.map m rows)
  a = builtin.Loop.flatten rows
  b = builtin.Loop.flatten (builtin.Loop.map (x -> x * 10) (builtin.Loop.expand (builtin.Loop.map w (count k))))
  pair x y = x * 100 + y
  ord p q = p * 1000003 + q
  x = builtin.Loop.flatten (builtin.Loop.expand (builtin.Loop.map m (builtin.Loop.zipWith pair a b)))
  beside = builtin.Loop.flatten (builtin.Loop.expand (builtin.Loop.map m (builtin.Loop.zipWith pair a (count 20))))
  cut = builtin.Loop.flatten (builtin.Loop.flatMap (r -> builtin.Loop.takeThrough (j -> j Universal.>= 2) builtin.Loop.nats) (count 5))
  nats l = match try do toSlots l with
    Right xs -> List.foldLeft (t v -> t Text.++ " " Text.++ (match v with
      Some u -> Nat.toText u
      None -> "_")) "" xs
    _ -> "raised"
  one l = match try do builtin.Loop.runOptional l with
    Right (Some v) -> Nat.toText v
    _ -> "none"
  [ nats (builtin.Loop.zipWith pair x b),
    nats (builtin.Loop.zipWith pair b x),
    nats (builtin.Loop.zipWith pair x (count 12)),
    nats (builtin.Loop.zipWith pair beside b),
    nats (builtin.Loop.zipWith pair x builtin.Loop.nats),
    nats (builtin.Loop.zipWith pair x cut),
    nats (builtin.Loop.zipWith pair x (builtin.Loop.flatten (builtin.Loop.flatten deep))),
    -- what is carried along the other loop's rows goes on from slot to slot
    nats (builtin.Loop.zipWith pair x (builtin.Loop.flatten (builtin.Loop.scan mixZ mixA (builtin.Loop.expand (builtin.Loop.map w (count 9)))))),
    nats (builtin.Loop.zipWith pair x (builtin.Loop.flatten (builtin.Loop.flatten (builtin.Loop.broadcast (builtin.Loop.scan mixZ mixA rows) deep)))),
    -- and so does what is carried along the combined loop
    nats (builtin.Loop.index (builtin.Loop.zipWith pair x b)),
    nats (builtin.Loop.scan mixZ mixA (builtin.Loop.zipWith pair x b)),
    nats (builtin.Loop.scanLeft 1 (p q -> p * 3 + q) (builtin.Loop.zipWith pair x b)),
    nats (builtin.Loop.takeThrough (v -> v Universal.>= 230) (builtin.Loop.zipWith pair x b)),
    one (builtin.Loop.reduce 0 (p q -> p * 31 + q) (builtin.Loop.zipWith pair x b)),
    one (builtin.Loop.reduce 0 (Nat.+) (builtin.Loop.zipWith pair x b)),
    -- combined again, and a third loop
    nats (builtin.Loop.zipWith pair (builtin.Loop.zipWith pair x b) a),
    -- on the generic path: two such loops, and as far as the longer
    nats (builtin.Loop.zipWith pair x x),
    nats (builtin.Loop.alignWith (v -> v) (v -> v + 1) pair x b)
  ]

> rowsOfCombined 9 6
> rowsOfCombined 0 6
> rowsOfCombined 9 0
> rowsOfCombined 40 3
> rowsOfCombined 300 200
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + rowsOfCombined : Nat -> Nat -> [Text]

  Run `update` to apply these changes to your codebase.

    49 | > rowsOfCombined 9 6
           ⧩
           [ " 0 100 10 120 30 100 10 100 10 120 0"
           , " 0 1 1000 2001 3000 1 1000 1 1000 2001 0"
           , " 0 101 2 103 4 105 6 107 8 109 10 111"
           , " 0 100 10 120 230 0 10 100 10 120 200"
           , " 0 101 2 103 4 105 6 107 8 109 10 111 12 113"
           , " 0 101 2 100 1 102 0 101 2 100 1 102 0 101"
           , " 0 101 0 101 2 100 1 100 1 102 0 101 0 101"
           , " 0 100 1 107 52 100 1 100 1 107 0 100 1 107"
           , " 0 100 1 101 1 100 0 101 1 101 0 100 0 100"
           , " 0 1 2 3 4 5 6 7 8 9 10"
           , " 0 100 2110 508630 31026460 1941351264 2113670890 3941053982 1157755008 4141050104 4141050104"
           , " 3 109 337 1131 3423 10369 31117 93451 280363 841209 2523627"
           , " 0 100 10 120 30 100 10 100 10 120 0"
           , "401650622113060588"
           , "600"
           , " 0 10001 1000 12001 3002 10000 1000 10001 1000 12001 2"
           , " 0 101 0 101 0 101 0 101 0 101 0 101 0 101"
           , " 0 100 10 120 30 100 10 100 10 120 0 1 0 1"
           ]

    50 | > rowsOfCombined 0 6
           ⧩
           [ ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , "0"
           , "0"
           , ""
           , ""
           , " 1 1 11 21 31 1 11 1 11 21 1"
           ]

    51 | > rowsOfCombined 9 0
           ⧩
           [ ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , ""
           , "0"
           , "0"
           , ""
           , ""
           , ""
           ]

    52 | > rowsOfCombined 40 3
           ⧩
           [ " 0 100 10 120 30 100 10"
           , " 0 1 1000 2001 3000 1 1000"
           , " 0 101 2 103 4 105 6 107"
           , " 0 100 10 120 230 0 10"
           , " 0 101 2 103 4 105 6 107"
           , " 0 101 2 100 1 102 0 101"
           , " 0 101 0 101 2 100 1 100"
           , " 0 100 1 107 52 100 1 100"
           , " 0 100 1 101 1 100 0 101"
           , " 0 1 2 3 4 5 6"
           , " 0 100 2110 508630 31026460 1941351264 2113670890"
           , " 3 109 337 1131 3423 10369 31117"
           , " 0 100 10 120 30 100 10"
           , "14772917622865641602"
           , "370"
           , " 0 10001 1000 12001 3002 10000 1000"
           , " 0 101 0 101 0 101 0 101"
           , " 0 100 10 120 30 100 10 1"
           ]

    53 | > rowsOfCombined 300 200
           ⧩
           [ " 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120"
           , " 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001 0 1 1000 2001 3000 1 1000 1 1000 2001"
           , " 0 101 2 103 4 105 6 107 8 109 10 111"
           , " 0 100 10 120 230 0 10 100 10 120 200 0 10 120 30 100 210 0 10 120 0 100 210 20 30 100 10 100 210 20"
           , " 0 101 2 103 4 105 6 107 8 109 10 111 12 113 14 115 16 117 18 119 20 121 22 123 24 125 26 127 28 129 30 131 32 133 34 135 36 137 38 139 40 141 42 143 44 145 46 147 48 149 50 151 52 153 54 155 56 157 58 159 60 161 62 163 64 165 66 167 68 169 70 171 72 173 74 175 76 177 78 179 80 181 82 183 84 185 86 187 88 189 90 191 92 193 94 195 96 197 98 199 100 201 102 203 104 205 106 207 108 209 110 211 112 213 114 215 116 217 118 219 120 221 122 223 124 225 126 227 128 229 130 231 132 233 134 235 136 237 138 239 140 241 142 243 144 245 146 247 148 249 150 251 152 253 154 255 156 257 158 259 160 261 162 263 164 265 166 267 168 269 170 271 172 273 174 275 176 277 178 279 180 281 182 283 184 285 186 287 188 289 190 291 192 293 194 295 196 297 198 299 200 301 202 303 204 305 206 307 208 309 210 311 212 313 214 315 216 317 218 319 220 321 222 323 224 325 226 327 228 329 230 331 232 333 234 335 236 337 238 339 240 341 242 343 244 345 246 347 248 349 250 351 252 353 254 355 256 357 258 359 260 361 262 363 264 365 266 367 268 369 270 371 272 373 274 375 276 377 278 379 280 381 282 383 284 385 286 387 288 389 290 391 292 393 294 395 296 397 298 399 300 401 302 403 304 405 306 407 308 409 310 411 312 413 314 415 316 417 318 419 320 421 322 423 324 425 326 427 328 429 330 431 332 433 334 435 336 437 338 439 340 441 342 443 344 445 346 447 348 449 350 451 352 453 354 455 356 457 358 459 360 461 362 463 364 465 366 467 368 469 370 471 372 473 374 475 376 477 378 479 380 481 382 483 384 485 386 487 388 489 390 491 392 493 394 495 396 497 398 499 400 501 402 503 404 505 406 507 408 509 410 511 412 513 414 515 416 517 418 519 420 521 422 523 424 525 426 527 428 529 430 531 432 533 434 535 436 537 438 539 440 541 442 543 444 545 446 547 448 549 450 551 452 553 454 555 456 557 458 559 460 561 462 563 464 565 466 567 468 569 470 571 472 573 474 575 476 577 478 579"
           , " 0 101 2 100 1 102 0 101 2 100 1 102 0 101 2 _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _"
           , " 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101 0 101 0 101 2 100 1 100 1 102 0 101"
           , " 0 100 1 107 52 100 1 100 1 107 0 100 1 107 52 100 1"
           , " 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100 0 100 1 101 1 100 0 101 1 101 0 100"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374 375 376 377 378 379 380 381 382 383 384 385 386 387 388 389 390 391 392 393 394 395 396 397 398 399"
           , " 0 100 2110 508630 31026460 1941351264 2113670890 3941053982 1157755008 4141050104 4141050104 3422382876 3150563670 3371600494 3804167252 133439064 2802220354 605575478 4127150456 2505814640 2505814640 1157569108 2834114798 121866374 3138881548 3849966032 3539875354 2845342414 3917615856 3547583592 3547583592 99730956 2094350086 2227197214 2715043908 262979016 1227592050 1932866278 1935486184 2595702496 2595702496 2045158980 4293632926 3973384246 1858270460 4145175104 1149331274 3382319486 2309232480 2474246616 2474246616 3402330876 2729471670 672676302 2378548788 1346936632 2515865506 3177793174 2309147224 2453699920 2453699920 3567412276 1901213774 2925986278 2391503852 3950904496 1364615802 3704836654 492158416 2646061384 2646061384 3577360876 2110134374 1736243326 2831627812 2221507240 3701979090 1068454982 962718152 86840768 86840768 275125284 1482663678 839660950 3974677724 46305568 972416938 2182276318 2878129728 2139529912 2139529912 548782812 2934504470 2840940846 1498699796 590948376 3819981314 3312065526 833899320 3401240624 3401240624 749565460 2855972782 1094673222 2350557132 15581072 327202522 1343197582 2437345456 3284702760 3284702760 3095258572 575920582 1357906910 1227942916 2003390344 3416491570 3815005606 2805706408 1865378976 1865378976 1279019524 1089606238 602098422 2368265404 3574943744 2059374602 1617434686 3901357344 3924249496 3924249496 2795133628 2863231350 2843988110 1684582900 3593713912 2453548130 3536902486 1260508184 3134761744 3134761744 3021885428 3330051854 3678579878 1055073196 1616314992 3877843770 2057517294 258190224 2094301960 2094301960 47899052 1005880102 1898936126 4165954020 4133102696 895810706 3964292870 1645771656 1493977984 1493977984 3936831460 1069082046 4245702742 1289829532 1557698272 2646892650 3744445342 1323940864 1242168440 1242168440 567753372 3332886230 66697198 4068529108 1730564568 1982117570 3268640438 4216939768 2670202352 2670202352 4134728148 929945198 778493446 243459980 1690815824 1147393946 2992916558 2721705584 3096016872 3096016872 3824100748 2996704390 651252382 1071689668 661258568 1001528050 3738642534 1202081896 1938928224 1938928224 3177516484 2303336734 1053371830 4126139516 425354688 342513866 125810430 2642019040 1071428952 1071428952 608854652 4196013110 1921845070 1268432308 1551823544 2523523362 422054934 273219032 1421277392 1421277392 2208914356 3437528526 3810654054 521663340 1775116336 2917704698 2343092142 1960294736 4279596232 4279596232 1205383532 3838217702 1592497662 2653076900 692512296 1657856338 2516642246 1309879624 2148376896 2148376896 2327026596 1622918270 281279254 4273132636 4201168032 2325182762 3505267294 596169152 1942844984 1942844984 3964785244 1656111510 3985882798 2620682132 2771098520 2358494082 1610908022 3764297400 957574064 957574064 3493825940 355900718 4167694534 826296140 2876766992 282564698 960929550 2999651376 1361476008 1361476008 3073738060 123989830 4111745374 1708364676 4078883592 4052176818 2738721574 1678578216 810424352 810424352 3981504900 2007224286 2704715894 1778912316 1079090048 1186054538 2173760958 2699307168 1992965912 1992965912 1154189884 2763151094 199482894 3578521972 2023378040 3836233186 2283724502 713574296 172713616 172713616 355698548 3174702222 599056934 2182734636 642997744 618050746 3969115758 1747052304 132810376 132810376 925081900 2246850726 325145790 2654024036 882886632 1360750098 2927830150 1354891016 111220480 111220480 880480100 1310212926 2228702678 2806877212 1541603936 2308911594 234762526 635045760 2722172920 2722172920 1695910428 1254380630 1658021230 2355047252 918095192 2100129858 1219306550 4130601080 3337415024 3337415024 805521748 4031054830 821605254 2873280268 2003716304 3423336730 895915470 1634355696 3037698920 3037698920 692126988 1649764870 2456342558 3808008004 905430216 1834165362 3595017702 2480927720 903126496 903126496 1139799364 2460950174 383505206 1918981116 3463115072 4005939786 2035012734 4080561760 4162840792 4162840792 3507343868 639777206 3862451406 3681301812 1207289400 3878240930 2137346454 1934602584 2382754896 2382754896 2192364340 3089978190 1655401702 2195256044 3159800752 1931306362 1645522222 196228304 46381128 46381128 732672236 2501215078 1497412478 1147847972 3084175784 343182034 260112198 1167388872 2167844032"
           , " 3 109 337 1131 3423 10369 31117 93451 280363 841209 2523627 7570981 22712953 68138979 204416967 613251001 1839753013 5519259139 16557777427 49673332401 149019997203 447059991709 1341179975137 4023539925531 12070619776623 36211859329969 108635577989917 325906733969851 977720201909563 2933160605728809 8799481817186427 26398445451559381 79195336354678153 237586009064034579 712758027192103767 2138274081576311401 6414822244728934213 797722660477251123 2393167981431753379 7179503944295260257 3091767759176229155 9275303277528687565 9379165758876511089 9690753202919981771 10625515535050393727 13429802531441629665 3395919446905785773 10187758340717357419 12116530948442520651 17902848771618010457 16815058167434928139 13551686354885681285 3761570917237940633 11284712751713822019 15407394181431914471 9328694396876640281 9539339116920369237 10171273277051556195 12067075757445116979 17754483198625799441 16369961448458295091 12216396197955782141 18202444520157794817 17713845413054281339 16248048091743740815 11850656127812119313 17105224309726806333 14422184781761315867 6373066197864844379 672454519884981641 2017363559654944923 6052090678964834869 18156272036894504617 17575327963264410739 15832495742374129015 10603999079703283913 13365253165400300133 3202271348781797267 9606814046345391811 10373698065326623937 12674350122270320195 1129562219391857453 3388686658175572369 10166059974526717227 12051435849870600095 17707563475902248769 16229202280287643085 11794118693443826123 16935612006621926763 13913347872446677177 4846555469920928299 14539666409762784997 6725511081869251769 1729789171898203811 5189367515694611463 15568102547083834489 9810819493832400245 10985714407787649219 14510399149653396051 6637709301541085041 1466383830913703507 4399151492741110621 13197454478223331873 2698875287250892507 8096625861752677551 5843133511548481137 17529400534645443421 15694713456517227131 10190652222132578171 12125212592688183017 17928893704354997435 16893192965645889173 13786090749518564297 4464784101136589779 13394352303409769367 3289568762810204969 9868706288430614917 11159374791582293235 15031380301037328099 8200652755692881185 6155214193369091939 18898506397724301 56695519193172913 170086557579518859 510259672738556607 1530779018215669921 4592337054647009773 13777011163941029419 4437545344403985035 13312636033211955225 3044419952216762443 9133259856650287429 8953035496241310681 8412362415014380547 6790343171333590055 1924285440291218649 5772856320873655957 17318568962620967971 15062218740443800691 8293168073912298961 6432760148027345267 851536370372484285 2554609111117452865 7663827333352358715 4544737926347524559 13634213779042573777 4009153189708618109 12027459569125854427 17635634633668011675 16013415753584931913 11146759113335692507 14993533266297526005 8087111651473474793 5814590880710872883 17443772642132618679 15437829778978752905 9420001189517155493 9813259494841914963 10993034410816193283 14532359158739028353 6703589328797981827 1664023912684393965 4992071738053181905 14976215214159545835 8035157495059534303 5658728411469051393 16976185234407154189 14035067555802359435 5211714519987975083 15635143559963925369 10011942532472672875 11589083523708467109 16320506497415849721 12068031344828446051 17757349960775786567 16378561734908256569 12242197057305666485 18279847098207447939 17946053147203240595 16944671294190618673 13940525735152752787 4928089058039155229 14784267174117465697 7459313374933293979 3931196051090330351 11793588153270991153 16934020386103421853 13908573010891162427 4832230885254384059 14496692655763152297 6596589819870353659 1343025385901509461 4029076157704528393 12087228473113585299 17814941345631204311 16551335889474509801 12760519521004426181 1388070415594175411 4164211246782526243 12492633740347578849 584413073623633315 1753239220870900045 5259717662612700145 15779152987838100555 10443970816095198463 12885168374576043873 1762016976309028397 5286050928927085291 15858152786781255883 10680970212924664537 13596166565064441995 3895011547774222853 11685034643322668569 16608359856258454211 12931591421356259431 1901286116649675161 5703858349949025493 17111575049847076579 14441237002122126515 6430222858947276433 843924503132277683 2531773509396833149 7595320528190499457 4339217510861946875 13017652532585840655 2159469450338418833 6478408351015256509 988480979336218011 2965442938008654043 8896328814025962249 8242242368368335131 6279983031395453877 393205020476810025 1179615061430430195 3538845184291290615 10616535552873871945 13402862584912064229 3315099607317089555 9945298821951268675 11389152392144254529 15720713102723211971 10268651160750532781 12359209408542046737 184140078207037099 552420234621111327 1657260703863334081 4971782111590002253 14915346334770006859 7852550856890917355 5110908496963200569 15332725490889601707 9104688325249701989 8867320902039554361 8155218632409111587 6018911823517783175 18056735470553349625 17276718264240945653 14936666645303733827 7916511788492098259 5302791291766743281 15908373875300229843 10831633478481586397 14048156361735207585 5250980937786519643 15752942813359558959 10365340292659573745 12649276804269169629 1054342265388405755 3163026796165217275 9489080388495651945 10020497091777404219 11614747201622661141 16397497531158431817 12299004446056192339 3525190749473815 10575572248421545 31726716745264645 95180150235794035 285540450707382115 856621352122146465 2569864056366439395 7709592169099318285 4682032433588403249 14046097300765209867 5244803754876526399 15734411264629579297 10309745646469634669 12482492865699352491 553990449678954251 1661971349036862873 4985914047110588619 14957742141331765957 7979738276576194649 5492470756019032451 16477412268057097383 12538748656752189017 722757822837463829 2168273468512391587 6504820405537174771 1067717142901972817 3203151428705918451 9609454286117755453 10381618784643714753 12698112280221592763 1200848693245675087 3602546079737025361 10807638239211076093 13976170643923676763 5035023784351927067 15105071353055781321 8421725911748240731 6818433661535170677 2008556910895960425 6025670732687881395 18077012198063644215 17337548446771829513 15119157192896385317 8463983431270052819 6945206220100606851 2388874586592269057 7166623759776807171 3053127205620869997 9159381616862610001 9031400776878278507 8647458256925283935 7495630697066300289 4040148017489349261 12120444052468047883 17914588083694592043 16850276103664673017 13657340163574915819 4078532343305644325 12235597029916932985 18260047016041247459 17886652900704639175 16766470554694814393 13405923516665339957 3324282402576916739 9972847207730750227 11471797549482699185 15968648574738545939 11012457576796534685 14590628656680052449 6878397822621054235 2188449394153611119 6565348182460833457 1249300473672948765 3747901421018846395 11243704263056539195 15284368715460066089 8959617998961095035 8432109923173733589 6849585695811649161 2102013013725395987 6306039041176187991 471373049819012457 1414119149457037381 4242357448371112243 12727072345113336739 1287728887920907105 3863186663762721315 11589559991288164045 16321935900154940529 12072319553045718475 17770214585427603839 16417155608863708385 12357978679172021933 180447890096962667 541343670290888011 1624031010872664153 4872093032617992459 14616279097853977477 6955349146142829209 2419303364718936131 7257910094156808423 3326986208760873753 9980958626282621269 11496131805138312291 16041651341705385267 11231465877697052689 15247653559381606451 8849472530725716221 8101673518467597057 5858276481693239675 17574829445079719055 15831000187820054033 10599512416041058877 13351793174413625115 3161891375821772123 9485674127465316489 10010278308686397851 11584090852349642037 16305528483339374505 12023097302599020403 17622547834087509623 15974155354843425737 11028977917111173989 14640189677623970451 7027080885452808131 2634498582648872897"
           , " 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120"
           , "7717373540451568372"
           , "24000"
           , " 0 10001 1000 12001 3002 10000 1000 10001 1000 12001 2 10000 1000 12001 3000 10001 1002 10000 1000 12001 0 10001 1002 12000 3000 10001 1000 10001 1002 12000 0 10001 1000 12001 3002 10000 1000 10001 1000 12001 2 10000 1000 12001 3000 10001 1002 10000 1000 12001 0 10001 1002 12000 3000 10001 1000 10001 1002 12000 0 10001 1000 12001 3002 10000 1000 10001 1000 12001 2 10000 1000 12001 3000 10001 1002 10000 1000 12001 0 10001 1002 12000 3000 10001 1000 10001 1002 12000 0 10001 1000 12001 3002 10000 1000 10001 1000 12001 2 10000 1000 12001 3000 10001 1002 10000 1000 12001 0 10001 1002 12000 3000 10001 1000 10001 1002 12000 0 10001 1000 12001 3002 10000 1000 10001 1000 12001 2 10000 1000 12001 3000 10001 1002 10000 1000 12001 0 10001 1002 12000 3000 10001 1000 10001 1002 12000 0 10001 1000 12001 3002 10000 1000 10001 1000 12001 2 10000 1000 12001 3000 10001 1002 10000 1000 12001 0 10001 1002 12000 3000 10001 1000 10001 1002 12000 0 10001 1000 12001 3002 10000 1000 10001 1000 12001 2 10000 1000 12001 3000 10001 1002 10000 1000 12001 0 10001 1002 12000 3000 10001 1000 10001 1002 12000 0 10001 1000 12001 3002 10000 1000 10001 1000 12001 2 10000 1000 12001 3000 10001 1002 10000 1000 12001 0 10001 1002 12000 3000 10001 1000 10001 1002 12000 0 10001 1000 12001 3002 10000 1000 10001 1000 12001 2 10000 1000 12001 3000 10001 1002 10000 1000 12001 0 10001 1002 12000 3000 10001 1000 10001 1002 12000 0 10001 1000 12001 3002 10000 1000 10001 1000 12001 2 10000 1000 12001 3000 10001 1002 10000 1000 12001 0 10001 1002 12000 3000 10001 1000 10001 1002 12000 0 10001 1000 12001 3002 10000 1000 10001 1000 12001 2 10000 1000 12001 3000 10001 1002 10000 1000 12001 0 10001 1002 12000 3000 10001 1000 10001 1002 12000 0 10001 1000 12001 3002 10000 1000 10001 1000 12001 2 10000 1000 12001 3000 10001 1002 10000 1000 12001 0 10001 1002 12000 3000 10001 1000 10001 1002 12000 0 10001 1000 12001 3002 10000 1000 10001 1000 12001 2 10000 1000 12001 3000 10001 1002 10000 1000 12001 0 10001 1002 12000 3000 10001 1000 10001 1002 12000 0 10001 1000 12001 3002 10000 1000 10001 1000 12001"
           , " 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101 0 101"
           , " 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1"
           ]
```

## Appends, and rows with no last slot lined up

`append` of loops with no last slot, against the reference: the first ended by a cut and then
the second, the second with no last slot, and a first that never ends (the second is never
reached) with a cut after the append. Then rows with no last slot (a flatMap's rows, each
ended by a cut) under parents of different shapes, combined each way: the rows line up as the
reference's segments do.

``` unison
use Nat + *

-- a root from a list, both ways
bList : [Nat] -> Both (builtin.Loop.Nest builtin.Loop.One) (ref.Nest ref.One)
bList xs =
  n = List.size xs
  Both (builtin.Loop.read (natsI xs) (builtin.Loop.expand (builtin.Loop.scalar n))) (ref.Loop.read (ImmutableArray.fromList xs) (ref.Loop.expand (ref.Loop.scalar n)))

bNatsCut : Nat -> Both (builtin.Loop.Nest builtin.Loop.One) (ref.Nest ref.One)
bNatsCut k = Both (builtin.Loop.takeThrough (x -> x Universal.>= k) builtin.Loop.nats) (ref.Loop.takeThrough (x -> x Universal.>= k) ref.Loop.nats)

bNats : Both (builtin.Loop.Nest builtin.Loop.One) (ref.Nest ref.One)
bNats = Both builtin.Loop.nats ref.Loop.nats

-- under each slot holding v, the row 0 to v: a row with no last slot that a cut ends
bRowsUpTo : Both (builtin.Loop.Nest builtin.Loop.One) (ref.Nest ref.One) -> Both (builtin.Loop.Nest (builtin.Loop.Nest builtin.Loop.One)) (ref.Nest (ref.Nest ref.One))
bRowsUpTo = cases
  Both l r ->
    Both
      (builtin.Loop.flatMap (v -> builtin.Loop.map at2 (builtin.Loop.takeThrough (p -> at2 p Universal.>= at1 p) (builtin.Loop.zipWith (a b -> (a, b)) (builtin.Loop.spread v builtin.Loop.nats) builtin.Loop.nats))) l)
      (ref.Loop.flatMap (v -> ref.Loop.map at2 (ref.Loop.takeThrough (p -> at2 p Universal.>= at1 p) (ref.Loop.zipWith (a b -> (a, b)) (ref.Loop.spread v ref.Loop.nats) ref.Loop.nats))) r)

> [ sameSlots (bAppend (bNatsCut 2) (bList [10, 11])),
    sameSlots (bAppend (bList [10, 11]) (bNatsCut 2)),
    sameSlots (bThrough (x -> x Universal.>= 3) (bAppend bNats (bList [7, 8, 9]))),
    sameSlots (bThrough (x -> x Universal.== 1) (bAppend (bList [5, 6]) bNats)),
    sameSlots (bAppend (bList [1, 2]) (bList [])),
    sameSlots (bAppend (bList []) (bList [])),
    sameSlots (bAppend (bRowsUpTo (bList [1, 0, 2])) (bRowsUpTo (bList [2, 1]))),
    sameSlots (bZip (+) (bRowsUpTo (bList [1, 2])) (bRowsUpTo (bList [1, 2, 3]))),
    sameSlots (bAlign (x -> x) (y -> y * 10) (+) (bRowsUpTo (bList [1, 2])) (bRowsUpTo (bList [1, 2, 3]))),
    sameSlots (bExact (+) (bRowsUpTo (bList [1, 2, 4])) (bRowsUpTo (bList [1, 3]))) ]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + bList     : [Nat]
                -> Both (Loop.Nest Loop.One) (ref.Nest ref.One)
  + bNats     : Both (Loop.Nest Loop.One) (ref.Nest ref.One)
  + bNatsCut  : Nat
                -> Both (Loop.Nest Loop.One) (ref.Nest ref.One)
  + bRowsUpTo : Both (Loop.Nest Loop.One) (ref.Nest ref.One)
                -> Both
                  (Loop.Nest (Loop.Nest Loop.One))
                  (ref.Nest (ref.Nest ref.One))

  Run `update` to apply these changes to your codebase.

    23 | > [ sameSlots (bAppend (bNatsCut 2) (bList [10, 11])),
           ⧩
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

## Rows of different lengths, long and short

The `reduce` and `fold` of each row of an `alignWith` of rows of different lengths, against
the reference. For a `reduce` by a function whose order can't be seen (a sum), a row is two
loops: one where both sides have slots and one where only the longer does. A `fold`, or a
`reduce` in its own order (`mix`'s), would start the second loop from the first's result,
which the loops can't do, so a row of 32 slots or more on its longer side is stepped instead,
and a shorter one is one loop with each side checked at every slot, picked row by row. The
rows' lengths are on both sides of 32, each side the longer in some rows, with an empty row
and rows of one length among them.

``` unison
use Nat + *

-- a root from a list, both ways
bLengths : [Nat] -> Both (builtin.Loop.Nest builtin.Loop.One) (ref.Nest ref.One)
bLengths xs =
  n = List.size xs
  Both (builtin.Loop.read (natsI xs) (builtin.Loop.expand (builtin.Loop.scalar n))) (ref.Loop.read (ImmutableArray.fromList xs) (ref.Loop.expand (ref.Loop.scalar n)))

bLongRows : Both (builtin.Loop.Nest (builtin.Loop.Nest builtin.Loop.One)) (ref.Nest (ref.Nest ref.One))
bLongRows = bMap (x -> x * 7 + 3) (bExpand (bLengths [3, 40, 31, 32, 33, 0, 100, 5, 64]))

bOtherRows : Both (builtin.Loop.Nest (builtin.Loop.Nest builtin.Loop.One)) (ref.Nest (ref.Nest ref.One))
bOtherRows = bExpand (bLengths [4, 38, 32, 31, 1, 33, 99, 70, 64])

> [ sameSlots (bReduce (bAlign (x -> x) (y -> y * 10) (+) bLongRows bOtherRows)),
    sameSlots (bReduce (bAlign (x -> x) (y -> y * 10) (+) bOtherRows bLongRows)),
    sameSlots (bSum (bAlign (x -> x) (y -> y * 10) (+) bLongRows bOtherRows)),
    sameSlots (bFold (a b -> a * 3 + b) (bAlign (x -> x) (y -> y * 10) (+) bLongRows bOtherRows)),
    sameSlots (bReduce (bReduce (bAlign (x -> x) (y -> y * 10) (+) bLongRows bOtherRows))) ]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + bLengths   : [Nat]
                 -> Both (Loop.Nest Loop.One) (ref.Nest ref.One)
  + bLongRows  : Both
                   (Loop.Nest (Loop.Nest Loop.One))
                   (ref.Nest (ref.Nest ref.One))
  + bOtherRows : Both
                   (Loop.Nest (Loop.Nest Loop.One))
                   (ref.Nest (ref.Nest ref.One))

  Run `update` to apply these changes to your codebase.

    15 | > [ sameSlots (bReduce (bAlign (x -> x) (y -> y * 10) (+) bLongRows bOtherRows)),
           ⧩
           [true, true, true, true, true]
```
