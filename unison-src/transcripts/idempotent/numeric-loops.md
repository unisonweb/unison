# Loops

Loops over packed arrays (`docs/design/numeric-loops.md`). Each example is one of the
reference implementation's (`docs/design/numeric-loops.u`), with the result the reference
gives, and a few more. The transcript is run with the JIT off and on, and the output must be
the same (`scripts/proofs/transcripts.sh`).

This transcript uses only builtins, so it runs in an empty codebase.

``` ucm :hide
scratch/main> builtins.mergeio
```

A few definitions the base library would normally provide, under the names the reference
uses, and a way to catch a failure.

``` unison :hide
use Nat + == <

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

-- reduce, as numeric.md defines it: eight lanes, rounds of tree(16), a step-down, the lanes
-- combined in a fixed tree, then the last elements in order (from numeric-arrays.md)
reduceModel : a -> (a -> a -> a) -> [a] -> a
reduceModel z f xs =
  use Nat * - +
  n = List.size xs
  at = List.at!
  lanes2 as bs = List.map (j -> f (at j as) (at j bs)) (List.range 0 8)
  tree k i =
    if k == 1 then List.map (j -> at (i + j) xs) (List.range 0 8)
    else lanes2 (tree (Nat.shiftRight k 1) i) (tree (Nat.shiftRight k 1) (i + 4 * k))
  finish acc i =
    a j = at j acc
    s = f (f (f (a 0) (a 4)) (f (a 2) (a 6))) (f (f (a 1) (a 5)) (f (a 3) (a 7)))
    List.foldLeft f s (List.drop i xs)
  down acc i k =
    if k == 0 then finish acc i
    else if n - i < 8 * k then down acc i (Nat.shiftRight k 1)
    else down (lanes2 acc (tree k i)) (i + 8 * k) (Nat.shiftRight k 1)
  rounds acc i = if n - i < 128 then down acc i 8 else rounds (lanes2 acc (tree 16 i)) (i + 128)
  rounds (List.map (_ -> z) (List.range 0 8)) 0

-- scan, as numeric.md defines it: each block of 8 by a three-step tree, joined to the running
-- value; the last elements serially (from numeric-arrays.md)
scanModel : a -> (a -> a -> a) -> [a] -> [a]
scanModel z f xs =
  use Nat - +
  n = List.size xs
  at = List.at!
  serial c i out = if i == n then out else
    c' = f c (at i xs)
    serial c' (i + 1) (List.snoc out c')
  blocks c i out =
    if n - i < 8 then serial c i out
    else
      p0 = List.map (j -> at (i + j) xs) (List.range 0 8)
      p1 = List.map (j -> if Nat.mod j 2 == 1 then f (at (j - 1) p0) (at j p0) else at j p0) (List.range 0 8)
      p2 = List.map (j ->
             if (j == 2) || (j == 3) then f (at 1 p1) (at j p1)
             else if (j == 6) || (j == 7) then f (at 5 p1) (at j p1)
             else at j p1) (List.range 0 8)
      p3 = List.map (j -> if 3 < j then f (at 3 p2) (at j p2) else at j p2) (List.range 0 8)
      outs = List.map (x -> f c x) p3
      blocks (at 7 outs) (i + 8) (out ++ outs)
  blocks z 0 []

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

-- The slots of a loop, in path order, a hole as None. A loop's holes can't be seen from
-- outside, so this asks the loop itself: a segment of one under every slot (index has no
-- holes), each holding the slot's value or a hole, reduced back up with None for the hole.
toSlots : Loop g d a ->{g, Exception} [Optional a]
toSlots l =
  one = Loop.expand (Loop.map (_ -> 1) (Loop.index l))
  pick a b = match b with
    None -> a
    _ -> b
  opts = Loop.reduce None pick (Loop.broadcast (Loop.map Some l) one)
  ImmutableArray.toList (Loop.run (Loop.collectBoxed opts))

nats xs = MutablePrimitiveArray.thaw (PrimitiveArray.Nats.fromList xs)

floats xs = MutablePrimitiveArray.thaw (PrimitiveArray.Floats.fromList xs)

ints xs = MutablePrimitiveArray.thaw (PrimitiveArray.Ints.fromList xs)
```

``` ucm :hide
scratch/main> update
```

The derived operations, as the reference defines them, with `MutablePrimitiveArray` in place
of the reference's boxed arrays.

``` unison :hide
Loop.range : Nat -> Loop g (Nest Scalar) Nat
Loop.range n = Loop.expand (Loop.scalar n)

Loop.fromArray : MutablePrimitiveArray g a -> Nat -> Nat -> Loop g (Nest Scalar) a
Loop.fromArray a off n = Loop.read a (Loop.map (i -> off Nat.+ i) (Loop.range n))

Loop.compact : Loop g d a -> Loop g (Nest d) a
Loop.compact l = Loop.broadcast l (Loop.expand (Loop.map (_ -> 1) l))

Loop.replicate : Nat -> Loop g d a -> Loop g (Nest d) a
Loop.replicate k l = Loop.broadcast l (Loop.expand (Loop.map (_ -> k) l))

Loop.expandWith : (a -> Nat) -> (a -> Nat -> b) -> Loop g d a -> Loop g (Nest d) b
Loop.expandWith len elem l =
  js = Loop.expand (Loop.map len l)
  Loop.zipWith elem (Loop.broadcast l js) js

Loop.zipWith3 : (a -> b -> c -> e) -> Loop g d a -> Loop g d b -> Loop g d c -> Loop g d e
Loop.zipWith3 f a b c = Loop.zipWith (cases (x, y), z -> f x y z) (Loop.zipWith Tuple.pair a b) c

Loop.stencil : MutablePrimitiveArray g Float -> Nat -> Loop g (Nest Scalar) Float
Loop.stencil a n =
  i = Loop.range n
  at d = Loop.read a (Loop.map (j -> j Nat.+ d) i)
  Loop.zipWith3 (l c r -> l Float.+ 2.0 Float.* c Float.+ r) (at 0) (at 1) (at 2)

Loop.gather : MutablePrimitiveArray g a -> MutablePrimitiveArray g Nat -> Nat -> Nat -> Loop g (Nest Scalar) a
Loop.gather a idx off n = Loop.read a (Loop.fromArray idx off n)

Loop.csrTimes :
  MutablePrimitiveArray g Nat -> MutablePrimitiveArray g Float -> MutablePrimitiveArray g Nat -> MutablePrimitiveArray g Float -> Nat -> Loop g (Nest Scalar) Float
Loop.csrTimes rowPtr vals cols x nrows =
  r = Loop.range nrows
  starts = Loop.read rowPtr r
  lengths = Loop.zipWith (Nat.-) (Loop.read rowPtr (Loop.map Nat.increment r)) starts
  js = Loop.expand lengths
  k = Loop.zipWith (Nat.+) (Loop.broadcast starts js) js
  prods = Loop.zipWith (Float.*) (Loop.read vals k) (Loop.read x (Loop.read cols k))
  Loop.reduce -0.0 (Float.+) prods

filterInto : (a -> Boolean) -> MutablePrimitiveArray g a -> MutablePrimitiveArray g a -> Nat -> Loop g Scalar Nat
filterInto keep dst src n = Loop.write dst 0 (Loop.compact (Loop.filter keep (Loop.fromArray src 0 n)))

mean : Loop g (Nest d) Float -> Loop g d Float
mean l = Loop.zipWith (Float./) (Loop.reduce -0.0 (Float.+) l) (Loop.reduce -0.0 (Float.+) (Loop.map (_ -> 1.0) l))

centered : Loop g (Nest Scalar) Float -> Loop g (Nest Scalar) Float
centered l = Loop.zipWith (Float.-) l (Loop.spread (mean l) l)

Loop.convolve :
  (b -> k -> a -> b) -> b -> MutablePrimitiveArray g k -> Nat -> Nat -> MutablePrimitiveArray g a -> Nat -> Nat -> Loop g (Nest Scalar) b
Loop.convolve step z kernel kOff kLen x xOff len =
  i = Loop.range len
  j = Loop.expand (Loop.map (_ -> kLen) i)
  ks = Loop.read kernel (Loop.map (t -> kOff Nat.+ t) j)
  xs = Loop.read x (Loop.zipWith (o t -> xOff Nat.+ o Nat.+ t) (Loop.broadcast i j) j)
  Loop.fold z (acc -> cases (k, v) -> step acc k v) (Loop.zipWith Tuple.pair ks xs)

Loop.slidingMean : Nat -> MutablePrimitiveArray g Float -> Nat -> Nat -> Loop g (Nest Scalar) Float
Loop.slidingMean w x off n =
  i = Loop.range (n Nat.- w Nat.+ 1)
  j = Loop.expand (Loop.map (_ -> w) i)
  vs = Loop.read x (Loop.zipWith (s t -> off Nat.+ s Nat.+ t) (Loop.broadcast i j) j)
  Loop.map (sum -> sum Float./ Nat.toFloat w) (Loop.reduce -0.0 (Float.+) vs)

Loop.slidingSum : Nat -> MutablePrimitiveArray g Int -> Nat -> Nat -> Loop g (Nest Scalar) Int
Loop.slidingSum w x off n =
  k = Loop.range n
  enter = Loop.read x (Loop.map (t -> off Nat.+ t) k)
  leave = Loop.zipWith (t v -> if Nat.lt t w then +0 else v) k (Loop.read x (Loop.map (t -> off Nat.+ t Nat.- w) k))
  sums = Loop.scan +0 (Int.+) (Loop.zipWith (Int.-) enter leave)
  Loop.zipWith (sum _ -> sum) sums (Loop.filter (t -> Nat.gteq t (w Nat.- 1)) k)

Loop.take : Nat -> Loop g d a -> Loop g d a
Loop.take k l = Loop.zipWith (x _ -> x) l (Loop.filter (i -> Nat.lt i k) (Loop.index l))

Loop.drop : Nat -> Loop g d a -> Loop g d a
Loop.drop k l = Loop.zipWith (x _ -> x) l (Loop.filter (i -> Nat.gteq i k) (Loop.index l))

Loop.takeOccupied : Nat -> Loop g d a -> Loop g d a
Loop.takeOccupied k l =
  counts = Loop.scan 0 (Nat.+) (Loop.map (_ -> 1) l)
  Loop.zipWith (x _ -> x) l (Loop.filter (c -> Nat.lteq c k) counts)

matMul : (Nat, Nat, Nat, Nat) -> (Nat, Nat, Nat, Nat) -> (Nat, Nat, Nat, Nat)
matMul = cases
  (a, b, c, d), (e, f, g, h) ->
    use Nat + *
    (a * e + b * g, a * f + b * h, c * e + d * g, c * f + d * h)

fibsByMatrix : Nat -> Loop g (Nest Scalar) Nat
fibsByMatrix n =
  ms = Loop.map (_ -> (1, 1, 1, 0)) (Loop.range n)
  Loop.map (cases (_, f, _, _) -> f) (Loop.scan (1, 0, 0, 1) matMul ms)

fibs : Nat -> Loop g (Nest Scalar) Nat
fibs n = Loop.map at1 (Loop.scanLeft (0, 1) (cases (a, b), _ -> (b, a Nat.+ b)) (Loop.range n))

Loop.positions : (a -> Boolean) -> Loop g d a -> Loop g (Nest d) Nat
Loop.positions keep l = Loop.compact (Loop.zipWith (_ i -> i) (Loop.filter keep l) (Loop.index l))

Loop.minIndex : Loop g (Nest d) Nat -> Loop g d (Optional Nat)
Loop.minIndex l =
  pick = cases
    None, b -> b
    a, None -> a
    Some (x, i), Some (y, j) -> if Nat.lt y x || (Nat.eq y x && Nat.lt j i) then Some (y, j) else Some (x, i)
  pairs = Loop.zipWith (x i -> Some (x, i)) l (Loop.index l)
  Loop.map (Optional.map at2) (Loop.reduce None pick pairs)

fromNats xs = Loop.fromArray (nats xs) 0 (List.size xs)

fromFloats xs = Loop.fromArray (floats xs) 0 (List.size xs)

-- A root loop of any values: the elements of a list, by index. (An array holds only the
-- four primitives.)
fromValues : [a] -> Loop g (Nest Scalar) a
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
up. A hole has no segment under it, and its reduction is a hole; an empty segment reduces to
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
    rowPtr = nats [0, 2, 2, 3]
    vals = floats [5.0, 2.0, 3.0]
    cols = nats [0, 3, 1]
    x = floats [1.0, 2.0, 3.0, 4.0]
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
> try do Scope.run do toSlots (Loop.stencil (floats [1.0, 2.0, 3.0, 4.0, 5.0]) 3)
> try do Scope.run do toSlots (Loop.gather (nats [10, 20, 30]) (nats [2, 0, 2]) 0 3)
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

    1 | > try do Scope.run do toSlots (Loop.stencil (floats [1.0, 2.0, 3.0, 4.0, 5.0]) 3)
          ⧩
          Right [Some 8.0, Some 12.0, Some 16.0]

    2 | > try do Scope.run do toSlots (Loop.gather (nats [10, 20, 30]) (nats [2, 0, 2]) 0 3)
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

## Equal spaces

Spaces are equal by shape, however they were computed: two ranges of one length, two
expands of the same lengths, a reduction and its parent. Different shapes raise.

``` unison
> try do Scope.run do toSlots (Loop.zipWith (Nat.+) (Loop.range 3) (Loop.range 4))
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
          Left "Loop.zipWith: different spaces"

    2 | > try do Scope.run do toSlots (Loop.zipWith (Nat.+) (Loop.range 3) (Loop.range 3))
          ⧩
          Right [Some 0, Some 2, Some 4]

    3 | > try do Scope.run do
          ⧩
          Right [Some 0, Some 0, Some 2]

    6 | > try do Scope.run do
          ⧩
          Right ([], [Some 0, Some 0])

    11 | > try do Scope.run do
           ⧩
           Right [Some 3, Some 6]

    14 | > try do Scope.run do
           ⧩
           Right [Some 0, Some 0, Some 2]

    17 | > try do Scope.run do
           ⧩
           Right [Some 1, Some 0]
```

## Folds, spreads and windows

`fold` goes left to right from `z`, skipping holes. `spread` puts the scalar's value in every
slot; `centered` spreads a reduction back over its own loop.

``` unison
> try do Scope.run do Loop.run (mean (fromFloats [1.0, 2.0, 6.0]))
> try do Scope.run do
    toSlots (Loop.convolve (acc k v -> acc Nat.+ k Nat.* v) 0 (nats [1, 2]) 0 2 (nats [1, 2, 3, 4]) 0 3)
> try do Scope.run do
    ts = Loop.filter (t -> Text.neq t "x") (fromValues ["a", "x", "b", "c"])
    toSlots (Loop.fold ">" (Text.++) (Loop.expandWith (_ -> 2) (t j -> t Text.++ Nat.toText j) ts))
> try do Scope.run do
    Loop.run (Loop.fold ">" (Text.++) (Loop.filter (t -> Text.neq t "x") (fromValues ["a", "x", "b"])))
> try do Scope.run do toSlots (centered (fromFloats [1.0, 2.0, 6.0]))
> try do Scope.run do
    toSlots (Loop.zipWith (Nat.+) (Loop.expand (fromNats [2, 1])) (Loop.spread (Loop.scalar 10) (Loop.expand (fromNats [2, 1]))))
> try do Scope.run do toSlots (Loop.slidingMean 3 (floats [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]) 0 6)
> try do Scope.run do toSlots (Loop.slidingSum 3 (ints [+1, +2, +3, +4, +5, +6]) 0 6)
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

    12 | > try do Scope.run do toSlots (Loop.slidingMean 3 (floats [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]) 0 6)
           ⧩
           Right [Some 2.0, Some 3.0, Some 4.0, Some 5.0]

    13 | > try do Scope.run do toSlots (Loop.slidingSum 3 (ints [+1, +2, +3, +4, +5, +6]) 0 6)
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

A hole leaves its element alone; a root's bounds are checked before anything is written;
`scatter` checks every index first.

``` unison
> try do Scope.run do
    dst = nats [0, 0, 0, 0]
    n = Loop.run (filterInto (x -> Nat.gt x 2) dst (nats [1, 5, 2, 7]) 4)
    (n, MutablePrimitiveArray.toList dst)
> try do Scope.run do
    dst = nats [9, 9, 9]
    n = Loop.run (Loop.write dst 0 (Loop.filter (x -> Nat.neq x 2) (fromNats [1, 2, 3])))
    (n, MutablePrimitiveArray.toList dst)
> try do Scope.run do
    dst = nats [9, 9]
    Loop.run (Loop.write dst 0 (fromNats [1, 2, 3]))
> try do Scope.run do
    arr = Loop.run (Loop.collect Nats.new (Loop.filter (x -> Nat.gt x 2) (fromNats [1, 5, 2, 7])))
    MutablePrimitiveArray.toList arr
> try do Scope.run do
    arr = Loop.run (Loop.collect Nats.new (Loop.take 2 (fromNats [5, 6, 7, 8])))
    MutablePrimitiveArray.toList arr
> try do Scope.run do
    dst = nats [0, 0, 0]
    Loop.run (Loop.scatter dst (fromNats [2, 0, 2]) (fromNats [10, 20, 30]))
    MutablePrimitiveArray.toList dst
> try do Scope.run do
    dst = nats [0, 0, 0]
    r = try do Loop.run (Loop.scatter dst (fromNats [1, 5]) (fromNats [10, 20]))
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
          Left "Loop.write: array index out of bounds"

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
             ( Left "Loop.scatter: array index out of bounds"
             , [0, 0, 0]
             )
```

Every read sees the arrays as they were before the run, and the writes happen after. Two
writes in one run are joined on the scalar space; two whose destinations overlap raise,
before anything is written. A write reached twice is one write.

``` unison
> try do Scope.run do
    a = nats [1, 2, 3]
    _ = Loop.run (Loop.write a 1 (Loop.fromArray a 0 2))
    MutablePrimitiveArray.toList a
> try do Scope.run do
    a = nats [0, 0]
    b = nats [0, 0]
    n = Loop.run (Loop.zipWith (Nat.+) (Loop.write a 0 (fromNats [1, 2])) (Loop.write b 0 (fromNats [3, 4])))
    (n, MutablePrimitiveArray.toList a, MutablePrimitiveArray.toList b)
> try do Scope.run do
    a = nats [0, 0, 0]
    r = try do Loop.run (Loop.zipWith (Nat.+) (Loop.write a 0 (fromNats [1, 2])) (Loop.write a 1 (fromNats [3, 4])))
    (r, MutablePrimitiveArray.toList a)
> try do Scope.run do
    a = nats [0, 0]
    w = Loop.write a 0 (fromNats [1, 2])
    n = Loop.run (Loop.zipWith (Nat.+) w w)
    (n, MutablePrimitiveArray.toList a)
> try do Loop.run (Loop.filter (_ -> false) (Loop.scalar 1))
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
           Left "Loop.run: the result is a hole"
```

## The orders of `reduce` and `scan`

For an associative function the orders don't show; for `mix`, which is neither associative
nor commutative, every grouping and order gives a different answer. Each segment's result is
`numeric.md`'s order (the models above), at every length up to 300 for `reduce` and 60 for
`scan`, as roots and as segments of one loop. Text concatenation shows `reduce`'s tree: the
reference gives `"084122106141951331171516171819"` for the numbers 0 to 19.

``` unison
> try do
    n = 300
    roots = List.all (k -> Nat.eq (Loop.run (Loop.reduce 7 mix (Loop.range k))) (reduceModel 7 mix (List.range 0 k))) (List.range 0 n)
    segs = Loop.run (Loop.collectBoxed (Loop.reduce 7 mix (Loop.expand (Loop.range n))))
    (roots, ImmutableArray.toList segs Universal.== List.map (k -> reduceModel 7 mix (List.range 0 k)) (List.range 0 n))
> try do
    n = 60
    expected = List.foldLeft (acc k -> acc ++ scanModel 7 mix (List.range 0 k)) [] (List.range 0 n)
    segs = Loop.run (Loop.collectBoxed (Loop.scan 7 mix (Loop.expand (Loop.range n))))
    ImmutableArray.toList segs Universal.== expected
> try do Loop.run (Loop.reduce "" (Text.++) (Loop.map Nat.toText (Loop.range 20)))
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

    11 | > try do Loop.run (Loop.reduce "" (Text.++) (Loop.map Nat.toText (Loop.range 20)))
           ⧩
           Right "084122106141951331171516171819"
```
