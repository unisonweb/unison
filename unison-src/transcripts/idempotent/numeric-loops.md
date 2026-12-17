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

-- reduce, as the Loop README defines it: eight lanes, rounds of tree(16), a step-down, the lanes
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

-- scan, as the Loop README defines it: each block of 8 by a three-step tree, joined to the running
-- value; a last block of fewer than 8 the same tree as far as it goes (from numeric-arrays.md)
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

For an associative function the orders don't show; for `mix`, which is neither associative
nor commutative, every grouping and order gives a different answer. Each segment's result is
the Loop README's order (the models above), at every length up to 300 for `reduce` and
`fold` and 60 for `scan`, as roots and as segments of one loop; `fold`'s is the last of the
segment's scan. Text concatenation shows `reduce`'s tree: the reference gives
`"084122106141951331171516171819"` for the numbers 0 to 19. `fold` keeps the elements'
order, so it gives them in order.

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
> try do
    n = 300
    model k = match scanModel 7 mix (List.range 0 k) with
      [] -> 7
      xs -> List.at! (Nat.drop (List.size xs) 1) xs
    roots = List.all (k -> Nat.eq (Loop.run (Loop.fold 7 mix (Loop.range k))) (model k)) (List.range 0 n)
    segs = Loop.run (Loop.collectBoxed (Loop.fold 7 mix (Loop.expand (Loop.range n))))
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

    11 | > try do Loop.run (Loop.reduce "" (Text.++) (Loop.map Nat.toText (Loop.range 20)))
           ⧩
           Right "084122106141951331171516171819"

    12 | > try do
           ⧩
           Right (true, true)

    20 | > try do Loop.run (Loop.fold "" (Text.++) (Loop.map Nat.toText (Loop.range 20)))
           ⧩
           Right "012345678910111213141516171819"
```

`reduce` by `Float.+`, which has a loop of its own in the runner, gives the bits of
the Loop README's order (the model above), at lengths on both sides of the blocks.

``` unison
> try do Scope.run do
    xs = List.map (i -> Nat.toFloat (Nat.mod (i Nat.* 7919) 1000) Float./ 7.0) (List.range 0 9000)
    a = floatsI xs
    same n =
      loop = Loop.run (Loop.reduce -0.0 (Float.+) (Loop.fromArray a 0 n))
      Float.toRepresentation loop Universal.== Float.toRepresentation (reduceModel -0.0 (Float.+) (List.take n xs))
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
order (the model above): by `mix`, for which every order gives a different answer, over an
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
  f a b = mix a b + k
  keep x = Nat.neq (Nat.mod x 3) 0
  d = MutablePrimitiveArray.Nats.Scope.new n
  c = Loop.Sink.run (Loop.Sink.into d 0 (Loop.scan 7 mix src))
  withK = ImmutableArray.toList (Loop.run (Loop.collectBoxed (Loop.scan 7 f src)))
  gaps = ImmutableArray.toList (Loop.run (Loop.collectBoxed (Loop.scan 7 mix (Loop.filter keep src))))
  sm = scanModel 7 mix (List.map (x -> if keep x then x else 7) xs)
  mgaps = List.foldLeft (acc i -> if keep (List.at! i xs) then acc :+ List.at! i sm else acc) [] (List.range 0 n)
  (MutablePrimitiveArray.toList d Universal.== scanModel 7 mix xs)
    && Nat.eq c n
    && (withK Universal.== scanModel 7 f xs)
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
    step = cases
      (true, out), _ -> (true, out :+ None)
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
        map2 Tuple.pair (value (Loop.zipWith Tuple.pair (Loop.reduce 7 mix l) (Loop.reduce 0 (Nat.+) l)))
          (map2 Tuple.pair (value (Loop.foldLeft 1 mix l)) (Loop.Sink.into dst 0 l))
      ((r, sum), (f, c)) = Loop.Sink.run results
      collected = MutablePrimitiveArray.toList (Loop.Sink.run (Loop.Sink.collect Nats.Scope.new l))
      boxed = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
      Nat.eq r (reduceModel 7 mix (List.map (getOrElse 7) xs))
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
    (bits (Loop.run (Loop.reduce z f fsrc)) Universal.== bits (reduceModel z f fs))
      && (bits (Loop.run (Loop.reduce z f (Loop.map (x -> x Float.* 1.5) fsrc))) Universal.== bits (reduceModel z f (List.map (x -> x Float.* 1.5) fs)))
  both = Loop.run (Loop.zipWith (a b -> (a, b)) (Loop.reduce 7 mix (Loop.map (x -> x + 1) src)) (Loop.reduce 0.5 Float.max (Loop.map (x -> x Float.* 1.5) fsrc)))
  bothOk = match both with (a, b) -> (a Universal.== reduceModel 7 mix (List.map (x -> x + 1) xs)) && (bits b Universal.== bits (reduceModel 0.5 Float.max (List.map (x -> x Float.* 1.5) fs)))
  nat mix 7
    && nat (a b -> c * a + b) 7
    && nat (Nat.+) 0
    && nat (Nat.*) 1
    && nat (Nat.xor) 5
    && nat (a b -> if Nat.lt a b then b else a) 0
    && flt (Float.+) 0.5
    && flt (Float.max) 0.5
    && flt (Float.min) 0.5
    && flt (a b -> if Float.gt b a then b else a) 0.5
    && flt (a b -> a Float.* 0.5 Float.+ b) 0.5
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
    && (run (Loop.reduce 7 mix (Loop.read arr at)) Universal.== List.map (p -> reduceModel 7 mix (window 0 xs p)) ps)
    && (List.map bits (run (Loop.reduce -0.0 (Float.+) (Loop.read farr at))) Universal.== List.map (p -> bits (reduceModel -0.0 (Float.+) (window 0 fs p))) ps)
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
  written = Loop.Sink.run (Loop.Sink.into d 0 (Loop.reduce 7 mix (Loop.zipWith (x y -> x * y + cap) as bs)))
  dl = List.map (i -> MutablePrimitiveArray.read d i) outs
  -- each output's pairs, once
  pq = List.map (pairsOf xa xb) outs
  fq = List.map (pairsOf fa fb) outs
  mixes = List.map (ps -> reduceModel 7 mix (List.map (cases (x, y) -> x * y + cap) ps)) pq
  pairStep = cases (n, m), (x, y) -> (n + 1, mix m (x * y))
  -- a third read (of a again, by an index of its own)
  as2 = Loop.read a (Loop.zipWith (s t -> s + t) (Loop.broadcast (Loop.map (q -> q / c * len) p) k) k)
  (run (Loop.reduce 7 mix (Loop.zipWith (x y -> x * y + cap) as bs)) Universal.== mixes)
    && (run (Loop.reduce 7 mix (Loop.zipWith (x y -> x * y + cap) as bts)) Universal.== mixes)
    && (written Universal.== r * c)
    && (dl Universal.== mixes)
    && (run (Loop.reduce 7 mix (Loop.zipWith (xy z -> xy + z) (Loop.zipWith (x y -> x * y + cap) as bs) as2)) Universal.== List.map (ps -> reduceModel 7 mix (List.map (cases (x, y) -> x * y + cap + x) ps)) pq)
    && (List.map bits (run (Loop.reduce -0.0 (Float.+) (Loop.zipWith (Float.*) (Loop.read af ia) (Loop.read bf ib))))
          Universal.== List.map (ps -> bits (reduceModel -0.0 (Float.+) (List.map (cases (x, y) -> x Float.* y) ps))) fq)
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
    if Nat.lt (r * c) 3000 then Loop.run (Loop.reduce 7 mix (stripsLoop a b r c len)) Universal.== reduceModel 7 mix model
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
  z6 = ((1, 2), (3, 4), (5, 6))
  -- a function of two values of six words, and such values
  join = cases ((a, b), (c, d), (e, f)), ((a', b'), (c', d'), (e', f')) -> ((mix a a', mix b' b), (mix c c', mix d d' + c1), (mix e' e, mix f f'))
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
  pairMix = cases (a1, b1), (a2, b2) -> (mix a1 a2, mix b2 b1)
  greater acc x = if Float.gt x acc then x else acc
  bits = Float.toRepresentation
  run l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
  qs = List.range 0 rows
  short = natsI (List.take (rows * len - 1) xs)
  failed = handle Loop.run (Loop.collectBoxed (Loop.reduce 7 mix (Loop.read short scaled))) with cases
    { _ } -> Nat.eq (rows * len) 0
    { Exception.raise _ -> _ } -> true
  (run (Loop.reduce 7 mix (Loop.read a scaled)) Universal.== List.map (q -> reduceModel 7 mix (row xs q)) qs)
    && (run (Loop.reduce 7 mix (Loop.read a based)) Universal.== List.map (q -> reduceModel 7 mix (row xs q)) qs)
    && (run (Loop.reduce 7 mix (Loop.filter keep (Loop.read a scaled))) Universal.== List.map (q -> reduceModel 7 mix (List.map (x -> if keep x then x else 7) (row xs q))) qs)
    && (run (Loop.reduce (7, 9) pairMix (Loop.map (x -> (x, x + 1)) (Loop.read a scaled))) Universal.== List.map (q -> reduceModel (7, 9) pairMix (List.map (x -> (x, x + 1)) (row xs q))) qs)
    && (List.map bits (run (Loop.reduce -0.0 (Float.+) (Loop.map (x -> x Float.* x) (Loop.read af scaled)))) Universal.== List.map (q -> bits (reduceModel -0.0 (Float.+) (List.map (x -> x Float.* x) (row fs q)))) qs)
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
      sums = Loop.reduce 7 mix l
      folds = Loop.foldLeft 1 mix l
      plus = Loop.reduce 0 (Nat.+) l
      rs = ImmutableArray.toList (Loop.run (Loop.collectBoxed sums))
      fs = ImmutableArray.toList (Loop.run (Loop.collectBoxed folds))
      ps = ImmutableArray.toList (Loop.run (Loop.collectBoxed plus))
      total = Loop.run (Loop.reduce 0 (Nat.+) plus)
      present = List.somes ss
      (rs Universal.== List.map (seg -> reduceModel 7 mix (List.map (getOrElse 7) seg)) present)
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
  (run (Loop.reduce 7 mix vs) Universal.== List.map (reduceModel 7 mix) segs)
    && (run (Loop.foldLeft 1 mix vs) Universal.== List.map (List.foldLeft mix 1) segs)
    && (run (Loop.reduce 7 mix kept) Universal.== List.map (seg -> reduceModel 7 mix (List.map (x -> if keep x then x else 7) seg)) segs)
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
    List.map Float.toRepresentation sums Universal.== List.map Float.toRepresentation model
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
  mixes = cases (a, b), (c, d) -> (mix a c, mix d b)
  pairs = Loop.map (x -> (x, x + 1)) src
  mpairs = List.map (x -> (x, x + 1)) xs
  kept = Loop.map (x -> (x, x + 1)) (Loop.filter keep src)
  mkept = List.map (x -> if keep x then (x, x + 1) else (7, 9)) xs
  boxed l = ImmutableArray.toList (Loop.run (Loop.collectBoxed l))
  seconds l = boxed (Loop.map at2 l)
  mfibs = List.map (cases (_, f, _, _) -> f) (scanModel (1, 0, 0, 1) matMul (List.map (_ -> (1, 1, 1, 0)) (List.range 0 n)))
  (Loop.run (Loop.reduce (7, 9) mixes pairs) Universal.== reduceModel (7, 9) mixes mpairs)
    && (Loop.run (Loop.reduce (7, 9) mixes kept) Universal.== reduceModel (7, 9) mixes mkept)
    && (seconds (Loop.scan (7, 9) mixes pairs) Universal.== List.map at2 (scanModel (7, 9) mixes mpairs))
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
    mixes = cases (a, b), (c, d) -> (mix a c, mix d b)
    i = Loop.range n
    j = Loop.expand (Loop.map len i)
    vs = Loop.map (x -> (x, x + 1)) (Loop.read arr (Loop.zipWith (s t -> s + t) (Loop.broadcast i j) j))
    got = ImmutableArray.toList (Loop.run (Loop.collectBoxed (Loop.map (cases (a, b) -> mix a b) (Loop.reduce (7, 9) mixes vs))))
    model = List.map (p -> match reduceModel (7, 9) mixes (List.map (x -> (x, x + 1)) (List.take (len p) (List.drop p xs))) with (a, b) -> mix a b) (List.range 0 n)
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
  -- scan by Float.+, reduced by Float.+: the bits
  sums = Loop.reduce -0.0 (Float.+) (Loop.scan -0.0 (Float.+) fvs)
  msums p = reduceModel -0.0 (Float.+) (scanModel -0.0 (Float.+) (window fxs p))
  (run (Loop.reduce 7 mix lefts) Universal.== List.map (p -> reduceModel 7 mix (mlefts p)) ps)
    && (run (Loop.foldLeft 1 mix lefts) Universal.== List.map (p -> List.foldLeft mix 1 (mlefts p)) ps)
    && (run (Loop.foldLeft 1 mix keptL) Universal.== List.map (p -> List.foldLeft mix 1 (mkept p)) ps)
    && (List.map Float.toRepresentation (run sums) Universal.== List.map (p -> Float.toRepresentation (msums p)) ps)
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
  mleftsZ p = at2 (List.foldLeft (acc x -> match acc with (st, out) -> if keep x then (step st x, out :+ (match step st x with (k, s) -> mix k s)) else (st, out :+ 7)) ((0, 7), []) (window p))
  -- scan over pairs, in scan's order
  mixes = cases (a, b), (c, d) -> (mix a c, mix d b)
  scans = Loop.map (cases (a, b) -> mix a b) (Loop.scan (7, 9) mixes (Loop.map (x -> (x, x + 1)) vs))
  mscans p = List.map (cases (a, b) -> mix a b) (scanModel (7, 9) mixes (List.map (x -> (x, x + 1)) (window p)))
  (run (Loop.foldLeft 1 mix lefts) Universal.== List.map (p -> List.foldLeft mix 1 (mlefts p)) ps)
    && (run (Loop.reduce 7 mix lefts) Universal.== List.map (p -> reduceModel 7 mix (mleftsZ p)) ps)
    && (run (Loop.reduce 7 mix scans) Universal.== List.map (p -> reduceModel 7 mix (mscans p)) ps)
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
  r4 = Loop.run (Loop.reduce 7 mix zipped)
  r5 = Loop.run (Loop.reduce 7 mix (Loop.filter keep zipped))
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
    && Nat.eq r4 (reduceModel 7 mix vals4)
    && Nat.eq r5 (reduceModel 7 mix (List.map (x -> if keep x then x else 7) vals4))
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
bScanMix = cases Both l r -> Both (builtin.Loop.scan 7 mix l) (ref.Loop.scan 7 mix r)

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
bReduce = cases Both l r -> Both (builtin.Loop.reduce 7 mix l) (ref.Loop.reduce 7 mix r)

bSum : Both (builtin.Loop.Nest d) (ref.Nest e) -> Both d e
bSum = cases Both l r -> Both (builtin.Loop.reduce 0 (Nat.+) l) (ref.Loop.reduce 0 (Nat.+) r)

bFold : (Nat -> Nat -> Nat) -> Both (builtin.Loop.Nest d) (ref.Nest e) -> Both d e
bFold f = cases Both l r -> Both (builtin.Loop.foldLeft 1 f l) (ref.Loop.foldLeft 1 f r)

-- a fold in scan's order, by a function with no laws, so the order is all there is to agree on
bFoldScan : Both (builtin.Loop.Nest d) (ref.Nest e) -> Both d e
bFoldScan = cases Both l r -> Both (builtin.Loop.fold 7 mix l) (ref.Loop.fold 7 mix r)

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
          (builtin.Loop.Sink.map2 Tuple.pair (Loop.Sink.value (builtin.Loop.reduce 7 mix l)) (Loop.Sink.value (builtin.Loop.reduce 0 (Nat.+) (builtin.Loop.foldLeft 1 mix m))))
          (builtin.Loop.Sink.scatterWith (Nat.+) h1 (builtin.Loop.map (i -> Nat.mod i k) m) m)))
    d2 = ref.arrayOf 5 (fives (size r))
    e2 = ref.arrayOf 5 (fives (size s))
    h2 = ref.arrayOf 0 zeros
    refTogether =
      use ref.Loop.Sink map2 value
      ref.Loop.Sink.run (map2 Tuple.pair
        (map2 Tuple.pair (ref.Loop.Sink.into d2 0 r) (ref.Loop.Sink.into e2 0 s))
        (map2 Tuple.pair
          (map2 Tuple.pair (value (ref.Loop.reduce 7 mix r)) (value (ref.Loop.reduce 0 (Nat.+) (ref.Loop.foldLeft 1 mix s))))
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
  [ fl (builtin.Loop.reduce 0.5 (Float.+) g),
    fl (builtin.Loop.reduce 1.25 (a b -> a Float.* 0.999 Float.+ b) g),
    nt (builtin.Loop.reduce 7 mix f),
    fl (builtin.Loop.reduce 0.0 (Float.+) (builtin.Loop.zipWith (Float.*) g t)),
    fl (builtin.Loop.reduce 0.0 (Float.+) (builtin.Loop.filter (x -> Float.gt x 5.0) g)),
    fl (builtin.Loop.reduce -0.0 (Float.+) (builtin.Loop.map (x -> x Float.* x) g)),
    nt (builtin.Loop.reduce 0 (+) f),
    nt (builtin.Loop.reduce 3 (*) (builtin.Loop.map (v -> v + 1) f))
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
           [ "915.4285714285716"
           , "924.9798943029557"
           , "13584858618379152846"
           , "6557.809523809523"
           , "761.1428571428571"
           , "7921.061224489795"
           , "6324"
           , "0"
           ]

    25 | > reducedFlat 4500 5 13
           ⧩
           [ "2.0274552714285716e7"
           , "1.9006066806081176e7"
           , "5829515007416641247"
           , "2.072653767761905e10"
           , "2.027335442857143e7"
           , "2.6056898878346943e10"
           , "141914477"
           , "0"
           ]

    26 | > reducedFlat 12 977 5001
           ⧩
           [ "4653070.357142856"
           , "4254161.946210064"
           , "10130384095415791699"
           , "695.4285714285714"
           , "4651551.428571428"
           , "1.68504479367347e9"
           , "32564538"
           , "0"
           ]

    27 | > reducedFlat 0 5 13
           ⧩
           [ "4.0"
           , "9.98500749875"
           , "7000084000336000448"
           , "0.0"
           , "0.0"
           , "-0.0"
           , "0"
           , "6561"
           ]

    28 | > reducedFlat 9 1 300
           ⧩
           [ "90.64285714285715"
           , "98.59024243193834"
           , "15010976323052807307"
           , "327.3333333333333"
           , "0.0"
           , "270.61224489795916"
           , "596"
           , "8798734908131377152"
           ]

    29 | > reducedFlat 300 127 129
           ⧩
           [ "1083947.7857142857"
           , "1030428.4291067078"
           , "16227882430969683015"
           , "1337839.0476190476"
           , "1082634.857142857"
           , "9.805734706122449e7"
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
  [ joined (texts Float.toText (builtin.Loop.reduce -0.0 (a b -> a Float.* 0.999 Float.+ b) (builtin.Loop.flatten (floats deep)))),
    joined (texts Nat.toText (builtin.Loop.reduce 7 (a b -> Nat.mod (a + b * 3) 1000) (builtin.Loop.flatten deep))),
    joined (texts Nat.toText (builtin.Loop.foldLeft 1 (+) (builtin.Loop.alignWith (x -> x) (x -> x + 100) (+) (builtin.Loop.expand (lens n)) (builtin.Loop.expand (lens (n + 2)))))),
    joined (texts Nat.toText (builtin.Loop.zipWith (+) (builtin.Loop.scan 0 mix (builtin.Loop.expand (builtin.Loop.scalar (n * 2)))) (builtin.Loop.expand (builtin.Loop.scalar n)))),
    joined (texts Float.toText (builtin.Loop.scan 0.5 (a b -> a Float.* 0.999 Float.+ b) (builtin.Loop.flatten (floats (builtin.Loop.expand (lens n)))))),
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
           [ " 1.3320009996666666 1.3320009996666666 -0.0 0.3333333333333333 1.3320009996666666 1.3320009996666666 -0.0"
           , " 460 460 448 451 460 460 448"
           , " 3 7 1 1 3 7 1 101 202"
           , " 0 2 1000007 3000015 3000021000044 3000025000058 7000050000099"
           , " 0.4995 0.8328333333333333 0.8325 1.1658333333333333 1.8318336666666666 1.831167 1.8305009999999997 2.163834333333333 2.1616704989999995 2.495003832333333 3.1613371656666662"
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
           [ " 1.3320009996666666 1.3320009996666666 -0.0 0.3333333333333333 1.3320009996666666 1.3320009996666666 -0.0 0.3333333333333333 1.3320009996666666 1.3320009996666666 -0.0 0.3333333333333333 1.3320009996666666 1.3320009996666666 -0.0 0.3333333333333333 1.3320009996666666 1.3320009996666666 -0.0 0.3333333333333333 1.3320009996666666 1.3320009996666666 -0.0"
           , " 460 460 448 451 460 460 448 451 460 460 448 451 460 460 448 451 460 460 448 451 460 460 448"
           , " 3 7 1 1 3 7 1 1 3 7 1 1 3 7 1 1 3 7 1 1 3 7 1 101 202"
           , " 0 2 1000007 3000015 3000021000044 3000025000058 7000050000099 7000056000119 7000077000280000352 7000077000288000378 7000085000337000455 7000085000347000487 15000168000621000780 15000168000633000818 15000180000706000931 15000180000720000975 15250050122999281504 15250050123015281554 15250066123112281703 15250066123130281759 12803485049950730700 12803485049970730762 12803505050091730947"
           , " 0.4995 0.8328333333333333 0.8325 1.1658333333333333 1.8318336666666666 1.831167 1.8305009999999997 2.163834333333333 2.1616704989999995 2.495003832333333 3.1613371656666662 3.160670498999999 3.1596714989999994 3.493004832333333 3.492671498999999 3.8260048323333327 4.488845494167666 4.488178827500999 4.487512827500999 4.820846160834332 4.819847493500999 5.153180826834332 5.819514160167666 5.818847493500999 5.813028646007498 6.146361979340831 6.146028646007498 6.4793619793408315 7.145362312674164 7.144695646007499 7.144029646007498 7.477362979340832 7.469885616361491 7.803218949694824 8.469552283028158"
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
    nats (builtin.Loop.scan 0 mix z),
    one (builtin.Loop.reduce 3 (x y -> Nat.mod (x + y * 3) 1000) z),
    one (builtin.Loop.foldLeft 3 (x y -> x * 7 + y) z),
    one (builtin.Loop.reduce 3 (+) z),
    nats (builtin.Loop.index z),
    nats (builtin.Loop.zipWith (+) (builtin.Loop.scanLeft 0 (+) a) (builtin.Loop.scan 1 (x y -> x * 3 + y) b)),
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
           , " 0 100 100000310 110000450 110000780001580 110001010002040 340002160003430 340002170003550 7961796683288081572 7961796683298081712 7961806683468082212"
           , "852"
           , "10150933209"
           , "924"
           , " 0 1 2 3 4 5 6 7 8 9 10"
           , " 3 4 14 55 187 247 437 458 1374 1415 1517"
           , " 0 100 10 120 230 _ _ _ _ _ _"
           , " 0 2 2 4 6 _ _ _ _ _ _"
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
           , "192"
           , "3"
           , "24"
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
           , " 0 100 100000310 110000450 110000780001580 110001010002040 340002160003430"
           , "602"
           , "4227779"
           , "494"
           , " 0 1 2 3 4 5 6"
           , " 3 4 14 55 187 247 437"
           , " 0 100 10 120 230 _ _"
           , " 0 2 2 4 6 _ _"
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
           , " 0 100 100000310 110000450 110000780001580 110001010002040 340002160003430 340002170003550 7961796683288081572 7961796683298081712 7961806683468082212 7961806683668082612 17962206685478084722 17962206685488084862 17962216685658085192 17962216685688085352 11784980498463898890 11784980498673899310 11785190499723900580 11785190499733900720 425951619799285408 425951619799285508 425951619899285918 425951620109286358 17577302193139045664 17577302193169045824 17577332193419046214 17577332193429046334 10684194047289944712 10684194047499945152 10684404048569946452 10684404048569946552 8147313225127646002 8147313225137646142 8147323225307646672 8147323225537647132 18147753227497649422 18147753227507649542 18147763227657649812 18147763227667649952 3084962244622887336 3084962244822887736 3085162245822888946 3085162245832889086 172587439397825240 172587439427825400 172617439677825990 172617439887826410 11773442445799008328 11773442445809008468 11773452445979008768 11773452445979008868 3326908373179458562 3326908373389459002 3327118374459460332 3327118374489460492 18254478108102264878 18254478108112264998 18254488108262265468 18254488108472265908 9808134036542716372 9808134036542716472 9808134036642716682 9808134036652716822 11190319384476371880 11190319384706372340 11190549385856373730 11190549385866373850 1384726432622207252 1384726432632207392 1384736432802207892 1384736433002208292 17296574426097018230 17296574426107018370 17296584426277018700 17296584426307018860 8850070353657468734 8850070353867469154 8850280354917470424 8850280354927470564 1821060461510293676 1821060461510293776 1821060461610294186 1821060461820294626 1821370463390296556 1821370463420296716 1821400463670297106 1821400463680297226 11311531754559431280 11311531754769431720 11311741755839433020 11311741755839433120 18399256949644369454 18399256949654369594 18399266949824370124 18399266950054370584 4653159176388316498 4653159176398316618 4653169176548316888 4653169176558317028 14653359177438318308 14653359177638318708 14653559178638319918 14653559178648320058 7709260978357103436 7709260978387103596 7709290978637104186 7709290978847104606 816352833608003784 816352833618003924 816362833788004224 816362833788004324 4623894489481247102 4623894489691247542 4624104490761248872 4624104490791249032 11711649684746185546 11711649684756185666 11711659684906186136 11711659685116186576 4581649637279974256 4581649637279974356 4581649637379974566 4581649637389974706 4581759638059975836 4581759638289976296 4581989639439977686 4581989639449977806 16624950180630035188 16624950180640035328 16624960180810035828 16624960181010036228 8178616109110486722 8178616109120486862 8178626109290487192 8178626109320487352 9958958579961234426 9958958580171234846 9959168581221236116 9959168581231236256 17046673775006172560 17046673775006172660 17046673775106173070 17046673775316173510 14929846207971968496 14929846208001968656 14929876208251969046 14929876208261969166 8036738062122867544 8036738062332867984 8036948063402869284 8036948063402869384 2482492913596791202 2482492913606791342 2482502913776791872 2482502914006792332 12482932915966794622 12482932915976794742 12482942916126795012 12482942916136795152 13310054068855183608 13310054069055184008 13310254070055185218 13310254070065185358 10397679263630121512 10397679263660121672 10397709263910122262 10397709264120122682 11799172641759390264 11799172641769390404 11799182641939390704 11799182641939390804 3352638569139840498 3352638569349840938 3352848570419842268 3352848570449842428 15319646253094906366 15319646253104906486 15319656253254906956 15319656253464907396 6873302181535357860 6873302181535357960 6873302181635358170 6873302181645358310 10619455503185298712 10619455503415299172 10619685504565300562 10619685504575300682 813862551331134084 813862551341134224 813872551511134724 813872551711135124 4644796724840107462 4644796724850107602 4644806725020107932 4644806725050108092 14645036726110109582 14645036726320110002 14645246727370111272 14645246727380111412 14714632658914256284 14714632658914256384 14714632659014256794 14714632659224257234 14714942660794259164 14714942660824259324 14714972661074259714 14714972661084259834 12164915986343593280 12164915986553593720 12165125987623595020 12165125987623595120 805897107718979838 805897107728979978 805907107898980508 805907108128980968 8170758082463943106 8170758082473943226 8170768082623943496 8170768082633943636 18170958083513944916 18170958083713945316 18171158084713946526 18171158084723946666 7540717648794328220 7540717648824328380 7540747649074328970 7540747649284329390 647809504045228568 647809504055228708 647819504225229008 647819504225229108 8689303209750036846 8689303209960037286 8689513211030038616 8689513211060038776 15777058405014975290 15777058405024975410 15777068405174975880 15777068405384976320 2911971960878348096 2911971960878348196 2911971960978348406 2911971960988348546 2912081961658349676 2912081961888350136 2912311963038351526 2912311963048351646 4085859197910575716 4085859197920575856 4085869198090576356 4085869198290576756 14086269200100578866 14086269200110579006 14086279200280579336 14086279200310579496 302838018913177162 302838019123177582 303048020173178852 303048020183178992 7390553213958115296 7390553213958115396 7390553214058115806 7390553214268116246 16500004543162259680 16500004543192259840 16500034543442260230 16500034543452260350 9606896397313158728 9606896397523159168 9607106398593160468 9607106398593160568 15566092200737214066 15566092200747214206 15566102200917214736 15566102201147215196 7119788129397665870 7119788129407665990 7119798129557666260 7119798129567666400 3465808674303978344 3465808674503978744 3466008675503979954 3466008675513980094 553433869078916248 553433869108916408 553463869358916998 553463869568917418 7867517018447617416 7867517018457617556 7867527018627617856 7867527018627617956 17867727019537619266 17867727019747619706 17867937020817621036 17867937020847621196 13146261769304815598 13146261769314815718 13146271769464816188 13146271769674816628 4699917697745267092 4699917697745267192 4699917697845267402 4699917697855267542 15002276420418423528 15002276420648423988 15002506421798425378 15002506421808425498 5196683468564258900 5196683468574259040 5196693468744259540 5196693468944259940 2999043654148830006 2999043654158830146 2999053654328830476 2999053654358830636 12999283655418832126 12999283655628832546 12999493656678833816 12999493656688833956 1425962240741396972 1425962240741397072 1425962240841397482 1425962241051397922 1426272242621399852 1426272242651400012 1426302242901400402 1426302242911400522 4270038906725252656 4270038906935253096 4270248908005254396 4270248908005254496 11357764101810190830 11357764101820190970 11357774101990191500 11357774102220191960 275406938014191762 275406938024191882 275416938174192152 275416938184192292 10275606939064193572 10275606939264193972 10275806940264195182 10275806940274195322 5194458815578686732 5194458815608686892 5194488815858687482 5194488816068687902 16748294744539138696 16748294744549138836 16748304744719139136 16748304744719139236 2642790260194703038 2642790260404703478 2643000261474704808 2643000261504704968 9730545455459641482 9730545455469641602 9730555455619642072 9730555455829642512 935590516361694000 935590516361694100 935590516461694310 935590516471694450 935700517141695580 935700517371696040 935930518521697430 935930518531697550 872255451624751668 872255451634751808 872265451804752308 872265452004752708 10872665453814754818 10872665453824754958 10872675453994755288 10872675454024755448 12647565970704279994 12647565970914280414 12647775971964281684 12647775971974281824 1288537092039666512 1288537092039666612 1288537092139667022 1288537092349667462 17437668258621073200 17437668258651073360 17437698258901073750 17437698258911073870 10544560112771972248 10544560112981972688 10544770114051973988 10544770114051974088 15646531430415461730 15646531430425461870 15646541430595462400 15646541430825462860 7200227359075913534 7200227359085913654 7200237359235913924 7200237359245914064 15132643237357675576 15132643237557675976 15132843238557677186 15132843238567677326 12220268432132613480 12220268432162613640 12220298432412614230 12220298432622614650 12780727914406550520 12780727914416550660 12780737914586550960 12780737914586551060 4334193841787000754 4334193841997001194 4334403843067002524 4334403843097002684 3838053072341348158 3838053072351348278 3838063072501348748 3838063072711349188 13838453074491351268 13838453074491351368 13838453074591351578 13838453074601351718 5440280701833454808 5440280702063455268 5440510703213456658 5440510703223456778 14081431823688841796 14081431823698841936 14081441823868842436 14081441824068842836 14405775539140041990 14405775539150042130 14405785539320042460 14405785539350042620 5959271466700492494 5959271466910492914 5959481467960494184 5959481467970494324 1972241921942659932 1972241921942660032 1972241922042660442 1972241922252660882 1972551923822662812 1972551923852662972 1972581924102663362 1972581924112663482 3711080378627485312 3711080378837485752"
           , "752"
           , "1358897049432309999"
           , "34524"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374 375 376 377 378 379 380 381 382 383 384 385 386 387 388 389 390 391 392 393 394 395 396 397 398 399 400 401 402 403 404 405 406 407 408 409 410 411 412 413 414 415 416 417 418 419 420 421 422 423 424 425 426 427 428 429 430 431 432 433 434 435 436 437 438 439 440 441 442 443 444 445 446 447 448 449"
           , " 3 4 14 55 187 247 437 458 1374 1415 1517 1517 1827 1868 1998 2059 6169 6189 6259 6300 6580 6581 6593 6633 19897 19958 20148 20169 20781 20821 20921 20922 62734 62775 62907 62967 63457 63478 63548 63589 190717 190717 190727 190768 190898 190959 191151 191171 573459 573500 573600 573601 573913 573953 574083 574144 1722368 1722389 1722461 1722501 1722781 1722782 1722792 1722833 5168447 5168507 5168697 5168718 5169328 5169369 5169471 5169471 15508327 15508368 15508498 15508559 15509051 15509071 15509141 15509182 46527440 46527441 46527453 46527493 46527623 46527684 46527874 46527895 139583581 139583621 139583721 139583722 139584032 139584073 139584205 139584265 418752677 418752698 418752768 418752809 418753091 418753091 418753101 418753142 1256259318 1256259379 1256259571 1256259591 1256260201 1256260242 1256260342 1256260343 3768780893 3768780933 3768781063 3768781124 3768781614 3768781635 3768781707 3768781747 11306345081 11306345082 11306345092 11306345133 11306345265 11306345325 11306345515 11306345536 33919036448 33919036489 33919036591 33919036591 33919036901 33919036942 33919037072 33919037133 101757111231 101757111251 101757111321 101757111362 101757111642 101757111643 101757111655 101757111695 305271334923 305271334984 305271335174 305271335195 305271335807 305271335847 305271335947 305271335948 915814007652 915814007693 915814007825 915814007885 915814008375 915814008396 915814008466 915814008507 2747442025311 2747442025311 2747442025321 2747442025362 2747442025492 2747442025553 2747442025745 2747442025765 8242326077081 8242326077122 8242326077222 8242326077223 8242326077535 8242326077575 8242326077705 8242326077766 24726978233074 24726978233095 24726978233167 24726978233207 24726978233487 24726978233488 24726978233498 24726978233539 74180934700405 74180934700465 74180934700655 74180934700676 74180934701286 74180934701327 74180934701429 74180934701429 222542804104041 222542804104082 222542804104212 222542804104273 222542804104765 222542804104785 222542804104855 222542804104896 667628412314422 667628412314423 667628412314435 667628412314475 667628412314605 667628412314666 667628412314856 667628412314877 2002885236944367 2002885236944407 2002885236944507 2002885236944508 2002885236944818 2002885236944859 2002885236944991 2002885236945051 6008655710834875 6008655710834896 6008655710834966 6008655710835007 6008655710835289 6008655710835289 6008655710835299 6008655710835340 18025967132505752 18025967132505813 18025967132506005 18025967132506025 18025967132506635 18025967132506676 18025967132506776 18025967132506777 54077901397520035 54077901397520075 54077901397520205 54077901397520266 54077901397520756 54077901397520777 54077901397520849 54077901397520889 162233704192562347 162233704192562348 162233704192562358 162233704192562399 162233704192562531 162233704192562591 162233704192562781 162233704192562802 486701112577688086 486701112577688127 486701112577688229 486701112577688229 486701112577688539 486701112577688580 486701112577688710 486701112577688771 1460103337733065985 1460103337733066005 1460103337733066075 1460103337733066116 1460103337733066396 1460103337733066397 1460103337733066409 1460103337733066449 4380310013199199025 4380310013199199086 4380310013199199276 4380310013199199297 4380310013199199909 4380310013199199949 4380310013199200049 4380310013199200050 13140930039597599798 13140930039597599839 13140930039597599971 13140930039597600031 13140930039597600521 13140930039597600542 13140930039597600612 13140930039597600653 2529301971373698357 2529301971373698357 2529301971373698367 2529301971373698408 2529301971373698538 2529301971373698599 2529301971373698791 2529301971373698811 7587905914121096059 7587905914121096100 7587905914121096200 7587905914121096201 7587905914121096513 7587905914121096553 7587905914121096683 7587905914121096744 4316973668653738232 4316973668653738253 4316973668653738325 4316973668653738365 4316973668653738645 4316973668653738646 4316973668653738656 4316973668653738697 12950921005961215719 12950921005961215779 12950921005961215969 12950921005961215990 12950921005961216600 12950921005961216641 12950921005961216743 12950921005961216743 1959274870464546591 1959274870464546632 1959274870464546762 1959274870464546823 1959274870464547315 1959274870464547335 1959274870464547405 1959274870464547446 5877824611393641912 5877824611393641913 5877824611393641925 5877824611393641965 5877824611393642095 5877824611393642156 5877824611393642346 5877824611393642367 17633473834180926677 17633473834180926717 17633473834180926817 17633473834180926818 17633473834180927128 17633473834180927169 17633473834180927301 17633473834180927361 16006933355123678413 16006933355123678434 16006933355123678504 16006933355123678545 16006933355123678827 16006933355123678827 16006933355123678837 16006933355123678878 11127311917951932974 11127311917951933035 11127311917951933227 11127311917951933247 11127311917951933857 11127311917951933898 11127311917951933998 11127311917951933999 14935191680146249925 14935191680146249965 14935191680146250095 14935191680146250156 14935191680146250646 14935191680146250667 14935191680146250739 14935191680146250779 7912086893019648625 7912086893019648626 7912086893019648636 7912086893019648677 7912086893019648809 7912086893019648869 7912086893019649059 7912086893019649080 5289516605349395144 5289516605349395185 5289516605349395287 5289516605349395287 5289516605349395597 5289516605349395638 5289516605349395768 5289516605349395829 15868549816048186999 15868549816048187019 15868549816048187089 15868549816048187130 15868549816048187410 15868549816048187411 15868549816048187423 15868549816048187463 10712161300725458675 10712161300725458736 10712161300725458926 10712161300725458947 10712161300725459559 10712161300725459599 10712161300725459699 10712161300725459700 13689739828466826972 13689739828466827013 13689739828466827145 13689739828466827205 13689739828466827695 13689739828466827716 13689739828466827786 13689739828466827827 4175731337981379719 4175731337981379719 4175731337981379729 4175731337981379770 4175731337981379900 4175731337981379961 4175731337981380153 4175731337981380173 12527194013944139985 12527194013944140026 12527194013944140126 12527194013944140127 12527194013944140439 12527194013944140479 12527194013944140609 12527194013944140670 688093894413318234 688093894413318255 688093894413318327 688093894413318367 688093894413318647 688093894413318648 688093894413318658 688093894413318699 2064281683239955565 2064281683239955625 2064281683239955815 2064281683239955836 2064281683239956446 2064281683239956487 2064281683239956589 2064281683239956589 6192845049719869201 6192845049719869242 6192845049719869372 6192845049719869433 6192845049719869925 6192845049719869945 6192845049719870015 6192845049719870056 131791075450057966 131791075450057967 131791075450057979 131791075450058019 131791075450058149 131791075450058210 131791075450058400 131791075450058421 395373226350174679 395373226350174719"
           , " 0 100 10 120 230 _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _"
           , " 0 2 2 4 6 _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _"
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
    one (builtin.Loop.reduce 1 (a b -> Nat.mod (a + b * 3) 1000) (builtin.Loop.takeThrough (x -> x Universal.>= n * 300) flat)),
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
           , "862"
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
           , "64"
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
           , "568"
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
    nats (builtin.Loop.scan 0 mix f2),
    one Float.toText (builtin.Loop.foldLeft 0.0 (a b -> b) (builtin.Loop.scan 0.5 (a b -> a Float.* 0.999 Float.+ b) ff)),
    nats (builtin.Loop.scanLeft 1 (a b -> a * 3 + b) f2),
    one Nat.toText (builtin.Loop.foldLeft 3 (a b -> a * 7 + b) f2),
    one Float.toText (builtin.Loop.reduce 0.5 (a b -> a Float.* 0.999 Float.+ b) ff),
    one Nat.toText (builtin.Loop.reduce 3 (+) f2),
    nats (builtin.Loop.takeThrough (x -> x Universal.>= 2) f2),
    one Nat.toText (builtin.Loop.foldLeft 3 (a b -> a * 7 + b) f3),
    nats (builtin.Loop.index f3),
    one Float.toText (builtin.Loop.reduce 0.5 (Float.+) (builtin.Loop.map (x -> Nat.toFloat x Float./ 3.0) f3)),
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
           , " 0 1 1000003 1000004 1000007000014 1000009000018 3000019000031 3000020000033 3000029000093000100 3000029000094000104 3000030000101000114 3000030000101000115 4000040000133000147 4000040000133000148 4000040000134000150 4000040000134000151 4675078600251932167 4675078600253932171 4675080600263932184 4675080600264932186 6675097600311932229 6675097600312932233 6675098600319932243 6675098600319932244 16708591342275134204 16708591342275134205 16708591342276134207 16708591342276134208 16708592342282134218"
           , "7.809366975342497"
           , " 3 10 30 91 275 825 2476 7428 22285 66857 200571 601714 1805142 5415427 16246281 48738844 146216534 438649602 1315948807 3947846421 11843539264 35530617794 106591853382 319775560147 959326680441 2877980041324 8633940123972 25901820371917 77705461115753"
           , "5256026323084081603"
           , "11.25327975228711"
           , "46"
           , " 0 1 0 1 2 _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _"
           , "8735969101385092067"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59"
           , "19.999999999999996"
           , " 52995624 52995624 0 3153 52995624 52995624 0 3153 52995624"
           ]

    35 | > flattenedTwice 0
           ⧩
           [ ""
           , ""
           , "0.0"
           , ""
           , "3"
           , "3.9940029995"
           , "24"
           , ""
           , "3"
           , ""
           , "4.0"
           , ""
           ]

    36 | > flattenedTwice 1
           ⧩
           [ " 0 1 2 3 4"
           , " 0 1 1000003 1000004 1000007000014"
           , "1.8318336666666666"
           , " 3 10 30 91 275"
           , "50773"
           , "5.3060738842790975"
           , "28"
           , " 0 1 0 1 2"
           , "853342163"
           , " 0 1 2 3 4 5 6 7 8 9"
           , "6.666666666666666"
           , " 52995624"
           ]

    37 | > flattenedTwice 700
           ⧩
           [ " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374 375 376 377 378 379 380 381 382 383 384 385 386 387 388 389 390 391 392 393 394 395 396 397 398 399 400 401 402 403 404 405 406 407 408 409 410 411 412 413 414 415 416 417 418 419 420 421 422 423 424 425 426 427 428 429 430 431 432 433 434 435 436 437 438 439 440 441 442 443 444 445 446 447 448 449 450 451 452 453 454 455 456 457 458 459 460 461 462 463 464 465 466 467 468 469 470 471 472 473 474 475 476 477 478 479 480 481 482 483 484 485 486 487 488 489 490 491 492 493 494 495 496 497 498 499 500 501 502 503 504 505 506 507 508 509 510 511 512 513 514 515 516 517 518 519 520 521 522 523 524 525 526 527 528 529 530 531 532 533 534 535 536 537 538 539 540 541 542 543 544 545 546 547 548 549 550 551 552 553 554 555 556 557 558 559 560 561 562 563 564 565 566 567 568 569 570 571 572 573 574 575 576 577 578 579 580 581 582 583 584 585 586 587 588 589 590 591 592 593 594 595 596 597 598 599 600 601 602 603 604 605 606 607 608 609 610 611 612 613 614 615 616 617 618 619 620 621 622 623 624 625 626 627 628 629 630 631 632 633 634 635 636 637 638 639 640 641 642 643 644 645 646 647 648 649 650 651 652 653 654 655 656 657 658 659 660 661 662 663 664 665 666 667 668 669 670 671 672 673 674 675 676 677 678 679 680 681 682 683 684 685 686 687 688 689 690 691 692 693 694 695 696 697 698 699 700 701 702 703 704 705 706 707 708 709 710 711 712 713 714 715 716 717 718 719 720 721 722 723 724 725 726 727 728 729 730 731 732 733 734 735 736 737 738 739 740 741 742 743 744 745 746 747 748 749 750 751 752 753 754 755 756 757 758 759 760 761 762 763 764 765 766 767 768 769 770 771 772 773 774 775 776 777 778 779 780 781 782 783 784 785 786 787 788 789 790 791 792 793 794 795 796 797 798 799 800 801 802 803 804 805 806 807 808 809 810 811 812 813 814 815 816 817 818 819 820 821 822 823 824 825 826 827 828 829 830 831 832 833 834 835 836 837 838 839 840 841 842 843 844 845 846 847 848 849 850 851 852 853 854 855 856 857 858 859 860 861 862 863 864 865 866 867 868 869 870 871 872 873 874 875 876 877 878 879 880 881 882 883 884 885 886 887 888 889 890 891 892 893 894 895 896 897 898 899 900 901 902 903 904 905 906 907 908 909 910 911 912 913 914 915 916 917 918 919 920 921 922 923 924 925 926 927 928 929 930 931 932 933 934 935 936 937 938 939 940 941 942 943 944 945 946 947 948 949 950 951 952 953 954 955 956 957 958 959 960 961 962 963 964 965 966 967 968 969 970 971 972 973 974 975 976 977 978 979 980 981 982 983 984 985 986 987 988 989 990 991 992 993 994 995 996 997 998 999 1000 1001 1002 1003 1004 1005 1006 1007 1008 1009 1010 1011 1012 1013 1014 1015 1016 1017 1018 1019 1020 1021 1022 1023 1024 1025 1026 1027 1028 1029 1030 1031 1032 1033 1034 1035 1036 1037 1038 1039 1040 1041 1042 1043 1044 1045 1046 1047 1048 1049 1050 1051 1052 1053 1054 1055 1056 1057 1058 1059 1060 1061 1062 1063 1064 1065 1066 1067 1068 1069 1070 1071 1072 1073 1074 1075 1076 1077 1078 1079 1080 1081 1082 1083 1084 1085 1086 1087 1088 1089 1090 1091 1092 1093 1094 1095 1096 1097 1098 1099 1100 1101 1102 1103 1104 1105 1106 1107 1108 1109 1110 1111 1112 1113 1114 1115 1116 1117 1118 1119 1120 1121 1122 1123 1124 1125 1126 1127 1128 1129 1130 1131 1132 1133 1134 1135 1136 1137 1138 1139 1140 1141 1142 1143 1144 1145 1146 1147 1148 1149 1150 1151 1152 1153 1154 1155 1156 1157 1158 1159 1160 1161 1162 1163 1164 1165 1166 1167 1168 1169 1170 1171 1172 1173 1174 1175 1176 1177 1178 1179 1180 1181 1182 1183 1184 1185 1186 1187 1188 1189 1190 1191 1192 1193 1194 1195 1196 1197 1198 1199 1200 1201 1202 1203 1204 1205 1206 1207 1208 1209 1210 1211 1212 1213 1214 1215 1216 1217 1218 1219 1220 1221 1222 1223 1224 1225 1226 1227 1228 1229 1230 1231 1232 1233 1234 1235 1236 1237 1238 1239 1240 1241 1242 1243 1244 1245 1246 1247 1248 1249 1250 1251 1252 1253 1254 1255 1256 1257 1258 1259 1260 1261 1262 1263 1264 1265 1266 1267 1268 1269 1270 1271 1272 1273 1274 1275 1276 1277 1278 1279 1280 1281 1282 1283 1284 1285 1286 1287 1288 1289 1290 1291 1292 1293 1294 1295 1296 1297 1298 1299 1300 1301 1302 1303 1304 1305 1306 1307 1308 1309 1310 1311 1312 1313 1314 1315 1316 1317 1318 1319 1320 1321 1322 1323 1324 1325 1326 1327 1328 1329 1330 1331 1332 1333 1334 1335 1336 1337 1338 1339 1340 1341 1342 1343 1344 1345 1346 1347 1348 1349 1350 1351 1352 1353 1354 1355 1356 1357 1358 1359 1360 1361 1362 1363 1364 1365 1366 1367 1368 1369 1370 1371 1372 1373 1374 1375 1376 1377 1378 1379 1380 1381 1382 1383 1384 1385 1386 1387 1388 1389 1390 1391 1392 1393 1394 1395 1396 1397 1398 1399 1400 1401 1402 1403 1404 1405 1406 1407 1408 1409 1410 1411 1412 1413 1414 1415 1416 1417 1418 1419 1420 1421 1422 1423 1424 1425 1426 1427 1428 1429 1430 1431 1432 1433 1434 1435 1436 1437 1438 1439 1440 1441 1442 1443 1444 1445 1446 1447 1448 1449 1450 1451 1452 1453 1454 1455 1456 1457 1458 1459 1460 1461 1462 1463 1464 1465 1466 1467 1468 1469 1470 1471 1472 1473 1474 1475 1476 1477 1478 1479 1480 1481 1482 1483 1484 1485 1486 1487 1488 1489 1490 1491 1492 1493 1494 1495 1496 1497 1498 1499 1500 1501 1502 1503 1504 1505 1506 1507 1508 1509 1510 1511 1512 1513 1514 1515 1516 1517 1518 1519 1520 1521 1522 1523 1524 1525 1526 1527 1528 1529 1530 1531 1532 1533 1534 1535 1536 1537 1538 1539 1540 1541 1542 1543 1544 1545 1546 1547 1548 1549 1550 1551 1552 1553 1554 1555 1556 1557 1558 1559 1560 1561 1562 1563 1564 1565 1566 1567 1568 1569 1570 1571 1572 1573 1574 1575 1576 1577 1578 1579 1580 1581 1582 1583 1584 1585 1586 1587 1588 1589 1590 1591 1592 1593 1594 1595 1596 1597 1598 1599 1600 1601 1602 1603 1604 1605 1606 1607 1608 1609 1610 1611 1612 1613 1614 1615 1616 1617 1618 1619 1620 1621 1622 1623 1624 1625 1626 1627 1628 1629 1630 1631 1632 1633 1634 1635 1636 1637 1638 1639 1640 1641 1642 1643 1644 1645 1646 1647 1648 1649 1650 1651 1652 1653 1654 1655 1656 1657 1658 1659 1660 1661 1662 1663 1664 1665 1666 1667 1668 1669 1670 1671 1672 1673 1674 1675 1676 1677 1678 1679 1680 1681 1682 1683 1684 1685 1686 1687 1688 1689 1690 1691 1692 1693 1694 1695 1696 1697 1698 1699 1700 1701 1702 1703 1704 1705 1706 1707 1708 1709 1710 1711 1712 1713 1714 1715 1716 1717 1718 1719 1720 1721 1722 1723 1724 1725 1726 1727 1728 1729 1730 1731 1732 1733 1734 1735 1736 1737 1738 1739 1740 1741 1742 1743 1744 1745 1746 1747 1748 1749 1750 1751 1752 1753 1754 1755 1756 1757 1758 1759 1760 1761 1762 1763 1764 1765 1766 1767 1768 1769 1770 1771 1772 1773 1774 1775 1776 1777 1778 1779 1780 1781 1782 1783 1784 1785 1786 1787 1788 1789 1790 1791 1792 1793 1794 1795 1796 1797 1798 1799 1800 1801 1802 1803 1804 1805 1806 1807 1808 1809 1810 1811 1812 1813 1814 1815 1816 1817 1818 1819 1820 1821 1822 1823 1824 1825 1826 1827 1828 1829 1830 1831 1832 1833 1834 1835 1836 1837 1838 1839 1840 1841 1842 1843 1844 1845 1846 1847 1848 1849 1850 1851 1852 1853 1854 1855 1856 1857 1858 1859 1860 1861 1862 1863 1864 1865 1866 1867 1868 1869 1870 1871 1872 1873 1874 1875 1876 1877 1878 1879 1880 1881 1882 1883 1884 1885 1886 1887 1888 1889 1890 1891 1892 1893 1894 1895 1896 1897 1898 1899 1900 1901 1902 1903 1904 1905 1906 1907 1908 1909 1910 1911 1912 1913 1914 1915 1916 1917 1918 1919 1920 1921 1922 1923 1924 1925 1926 1927 1928 1929 1930 1931 1932 1933 1934 1935 1936 1937 1938 1939 1940 1941 1942 1943 1944 1945 1946 1947 1948 1949 1950 1951 1952 1953 1954 1955 1956 1957 1958 1959 1960 1961 1962 1963 1964 1965 1966 1967 1968 1969 1970 1971 1972 1973 1974 1975 1976 1977 1978 1979 1980 1981 1982 1983 1984 1985 1986 1987 1988 1989 1990 1991 1992 1993 1994 1995 1996 1997 1998 1999 2000 2001 2002 2003 2004 2005 2006 2007 2008 2009 2010 2011 2012 2013 2014 2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 2025 2026 2027 2028 2029 2030 2031 2032 2033 2034 2035 2036 2037 2038 2039 2040 2041 2042 2043 2044 2045 2046 2047 2048 2049 2050 2051 2052 2053 2054 2055 2056 2057 2058 2059 2060 2061 2062 2063 2064 2065 2066 2067 2068 2069 2070 2071 2072 2073 2074 2075 2076 2077 2078 2079 2080 2081 2082 2083 2084 2085 2086 2087 2088 2089 2090 2091 2092 2093 2094 2095 2096 2097 2098 2099"
           , " 0 1 1000003 1000004 1000007000014 1000009000018 3000019000031 3000020000033 3000029000093000100 3000029000094000104 3000030000101000114 3000030000101000115 4000040000133000147 4000040000133000148 4000040000134000150 4000040000134000151 4675078600251932167 4675078600253932171 4675080600263932184 4675080600264932186 6675097600311932229 6675097600312932233 6675098600319932243 6675098600319932244 16708591342275134204 16708591342275134205 16708591342276134207 16708591342276134208 16708592342282134218 16708592342284134222 16708594342294134235 16708594342295134237 7961225744588317080 7961225744589317084 7961226744596317094 7961226744596317095 8961236744628317127 8961236744628317128 8961236744629317130 8961236744629317131 1378028114229863139 1378028114231863143 1378030114241863156 1378030114242863158 3378047114289863201 3378047114290863205 3378048114297863215 3378048114297863216 16686688218179461264 16686688218179461265 16686688218180461267 16686688218180461268 16686689218186461278 16686689218188461282 16686691218198461295 16686691218199461297 1056636192599066452 1056636192600066456 1056637192607066466 1056637192607066467 2056647192639066499 2056647192639066500 2056647192640066502 2056647192640066503 7419059692803980055 7419059692805980059 7419061692815980072 7419061692816980074 9419078692863980117 9419078692864980121 9419079692871980131 9419079692871980132 15958634224597294636 15958634224597294637 15958634224598294639 15958634224598294640 15958635224604294650 15958635224606294654 15958637224616294667 15958637224617294669 973993213807746856 973993213808746860 973994213815746870 973994213815746871 1974004213847746903 1974004213847746904 1974004213848746906 1974004213848746907 5605789655625260947 5605789655627260951 5605791655637260964 5605791655638260966 7605808655685261009 7605808655686261013 7605809655693261023 7605809655693261024 83858821748335264 83858821748335265 83858821749335267 83858821749335268 83859821755335278 83859821757335282 83861821767335295 83861821768335297 3174794716980359556 3174794716981359560 3174795716988359570 3174795716988359571 4174805717020359603 4174805717020359604 4174805717021359606 4174805717021359607 6462908786078000551 6462908786080000555 6462910786090000568 6462910786091000570 8462927786138000613 8462927786139000617 8462928786146000627 8462928786146000628 12269028112104268252 12269028112104268253 12269028112105268255 12269028112105268256 12269029112111268266 12269029112113268270 12269031112123268283 12269031112124268285 9308584865911141944 9308584865912141948 9308585865919141958 9308585865919141959 10308595865951141991 10308595865951141992 10308595865952141994 10308595865952141995 14354284557412305091 14354284557414305095 14354286557424305108 14354286557425305110 16354303557472305153 16354303557473305157 16354304557480305167 16354304557480305168 5280221226723166768 5280221226723166769 5280221226724166771 5280221226724166772 5280222226730166782 5280222226732166786 5280224226742166799 5280224226743166801 7150269077556833332 7150269077557833336 7150270077564833346 7150270077564833347 8150280077596833379 8150280077596833380 8150280077597833382 8150280077597833383 16487839122405106103 16487839122407106107 16487841122417106120 16487841122418106122 41114048755554549 41114048756554553 41115048763554563 41115048763554564 15826312475973663244 15826312475973663245 15826312475974663247 15826312475974663248 15826313475980663258 15826313475982663262 15826315475992663275 15826315475993663277 15770389128868145864 15770389128869145868 15770390128876145878 15770390128876145879 16770400128908145911 16770400128908145912 16770400128909145914 16770400128909145915 17340610189110438515 17340610189112438519 17340612189122438532 17340612189123438534 893885115460886961 893885115461886965 893886115468886975 893886115468886976 14919547489640004416 14919547489640004417 14919547489641004419 14919547489641004420 14919548489647004430 14919548489649004434 14919550489659004447 14919550489660004449 16215447777758405476 16215447777759405480 16215448777766405490 16215448777766405491 17215458777798405523 17215458777798405524 17215458777799405526 17215458777799405527 12730410005041378119 12730410005043378123 12730412005053378136 12730412005054378138 14730429005101378181 14730429005102378185 14730430005109378195 14730430005109378196 11183779368176693948 11183779368176693949 11183779368177693951 11183779368177693952 11183780368183693962 11183780368185693966 11183782368195693979 11183782368196693981 16156255540165091544 16156255540166091548 16156256540173091558 16156256540173091559 17156266540205091591 17156266540205091592 17156266540206091594 17156266540206091595 15916972512280572067 15916972512282572071 15916974512292572084 15916974512293572086 17916991512340572129 17916991512341572133 17916992512348572143 17916992512348572144 445693127348369872 445693127348369873 445693127349369875 445693127349369876 445694127355369886 445694127357369890 445696127367369903 445696127368369905 5680891855533515540 5680891855534515544 5680892855541515554 5680892855541515555 6680902855573515587 6680902855573515588 6680902855574515590 6680902855574515591 10256875472877125207 10256875472879125211 10256877472889125224 10256877472890125226 12256894472937125269 12256894472938125273 12256895472945125283 12256895472945125284 11590599306257676268 11590599306257676269 11590599306258676271 11590599306258676272 11590600306264676282 11590600306266676286 11590602306276676299 11590602306277676301 12820994746276699240 12820994746277699244 12820995746284699254 12820995746284699255 13821005746316699287 13821005746316699288 13821005746317699290 13821005746317699291 8679548793791326035 8679548793793326039 8679550793803326052 8679550793804326054 10679567793851326097 10679567793852326101 10679568793859326111 10679568793859326112 5925044152458308064 5925044152458308065 5925044152459308067 5925044152459308068 5925045152465308078 5925045152467308082 5925047152477308095 5925047152478308097 7624632404971968324 7624632404972968328 7624633404979968338 7624633404979968339 8624643405011968371 8624643405011968372 8624643405012968374 8624643405012968375 4767744724813154023 4767744724815154027 4767746724825154040 4767746724826154042 6767763724873154085 6767763724874154089 6767764724881154099 6767764724881154100 6668924621027480988 6668924621027480989 6668924621028480991 6668924621028480992 6668925621034481002 6668925621036481006 6668927621046481019 6668927621047481021 6923326572225020280 6923326572226020284 6923327572233020294 6923327572233020295 7923337572265020327 7923337572265020328 7923337572266020330 7923337572266020331 5147274568261646979 5147274568263646983 5147276568273646996 5147276568274646998 7147293568321647041 7147293568322647045 7147294568329647055 7147294568329647056 14338390144014012272 14338390144014012273 14338390144015012275 14338390144015012276 14338391144021012286 14338391144023012290 14338393144033012303 14338393144034012305 3351647894450539508 3351647894451539512 3351648894458539522 3351648894458539523 4351658894490539555 4351658894490539556 4351658894491539558 4351658894491539559 11235503844969197815 11235503844971197819 11235505844981197832 11235505844982197834 13235522845029197877 13235522845030197881 13235523845037197891 13235523845037197892 6231978056009562060 6231978056009562061 6231978056010562063 6231978056010562064 6231979056016562074 6231979056018562078 6231981056028562091 6231981056029562093 7074342916392391688 7074342916393391692 7074343916400391702 7074343916400391703 8074353916432391735 8074353916432391736 8074353916433391738 8074353916433391739 16897503585782232627 16897503585784232631 16897505585794232644 16897505585795232646 450778512132681073 450778512133681077 450779512140681087 450779512140681088 16226294050906754688 16226294050906754689 16226294050907754691 16226294050907754692 16226295050913754702 16226295050915754706 16226297050925754719 16226297050926754721 17793516700903730468 17793516700904730472 17793517700911730482 17793517700911730483 346783627234178899 346783627234178900 346783627235178902 346783627235178903 4325744394747707527 4325744394749707531 4325746394759707544 4325746394760707546 6325763394807707589 6325763394808707593 6325764394815707603 6325764394815707604 7447608338901412476 7447608338901412477 7447608338902412479 7447608338902412480 7447609338908412490 7447609338910412494 7447611338920412507 7447611338921412509 569668156032448536 569668156033448540 569669156040448550 569669156040448551 1569679156072448583 1569679156072448584 1569679156073448586 1569679156073448587 13518390823641237091 13518390823643237095 13518392823653237108 13518392823654237110 15518409823701237153 15518409823702237157 15518410823709237167 15518410823709237168 4799725032031890192 4799725032031890193 4799725032032890195 4799725032032890196 4799726032038890206 4799726032040890210 4799728032050890223 4799728032051890225 10303721203307497172 10303721203308497176 10303722203315497186 10303722203315497187 11303732203347497219 11303732203347497220 11303732203348497222 11303732203348497223 7174545515648342423 7174545515650342427 7174547515660342440 7174547515661342442 9174564515708342485 9174564515709342489 9174565515716342499 9174565515716342500 12640633075605051820 12640633075605051821 12640633075606051823 12640633075606051824 12640634075612051834 12640634075614051838 12640636075624051851 12640636075625051853 5727535661064188328 5727535661065188332 5727536661072188342 5727536661072188343 6727546661104188375 6727546661104188376 6727546661105188378 6727546661105188379 2386575150801106707 2386575150803106711 2386577150813106724 2386577150814106726 4386594150861106769 4386594150862106773 4386595150869106783 4386595150869106784 9463414575436138784 9463414575436138785 9463414575437138787 9463414575437138788 9463415575443138798 9463415575445138802 9463417575455138815 9463417575456138817 8001478833272685828 8001478833273685832 8001479833280685842 8001479833280685843 9001489833312685875 9001489833312685876 9001489833313685878 9001489833313685879 3791902914789343271 3791902914791343275 3791904914801343288 3791904914802343290 5791921914849343333 5791921914850343337 5791922914857343347 5791922914857343348 13139618689194086748 13139618689194086749 13139618689195086751 13139618689195086752 13139619689201086762 13139619689203086766 13139621689213086779 13139621689214086781 8410887693388080312 8410887693389080316 8410888693396080326 8410888693396080327 9410898693428080359 9410898693428080360 9410898693429080362 9410898693429080363 6842272979830961219 6842272979832961223 6842274979842961236 6842274979843961238 8842291979890961281 8842291979891961285 8842292979898961295 8842292979898961296 1862253743392615600 1862253743392615601 1862253743393615603 1862253743393615604 1862254743399615614 1862254743401615618 1862256743411615631 1862256743412615633 8175709645506556852 8175709645507556856 8175710645514556866 8175710645514556867 9175720645546556899 9175720645546556900 9175720645547556902 9175720645547556903 5629053035799943223 5629053035801943227 5629055035811943240 5629055035812943242 7629072035859943285 7629072035860943289 7629073035867943299 7629073035867943300 2189546696803794316 2189546696803794317 2189546696804794319 2189546696804794320 2189547696810794330 2189547696812794334 2189549696822794347 2189549696823794349 1530899855881770312 1530899855882770316 1530900855889770326 1530900855889770327 2530910855921770359 2530910855921770360 2530910855922770362 2530910855922770363 6714998313940044275 6714998313942044279 6715000313952044292 6715000313953044294 8715017314000044337 8715017314001044341 8715018314008044351 8715018314008044352 9348647424682015168 9348647424682015169 9348647424683015171 9348647424683015172 9348648424689015182 9348648424691015186 9348650424701015199 9348650424702015201 16148049878224469732 16148049878225469736 16148050878232469746 16148050878232469747 17148060878264469779 17148060878264469780 17148060878265469782 17148060878265469783 584783631687624135 584783631689624139 584785631699624152 584785631700624154 2584802631747624197 2584802631748624201 2584803631755624211 2584803631755624212 16713070189687335484 16713070189687335485 16713070189688335487 16713070189688335488 16713071189694335498 16713071189696335502 16713073189706335515 16713073189707335517 4263264576683878232 4263264576684878236 4263265576691878246 4263265576691878247 5263275576723878279 5263275576723878280 5263275576724878282 5263275576724878283 11007208578061902883 11007208578063902887 11007210578073902900 11007210578074902902 13007227578121902945 13007227578122902949 13007228578129902959 13007228578129902960 7184841189766476880 7184841189766476881 7184841189767476883 7184841189767476884 7184842189773476894 7184842189775476898 7184844189785476911 7184844189786476913 6501561765594411668 6501561765595411672 6501562765602411682 6501562765602411683 7501572765634411715 7501572765634411716 7501572765635411718 7501572765635411719 5431850834945969367 5431850834947969371 5431852834957969384 5431852834958969386 7431869835005969429 7431869835006969433 7431870835013969443 7431870835013969444 13537978149202199404 13537978149202199405 13537978149203199407 13537978149203199408 13537979149209199418 13537979149211199422 13537981149221199435 13537981149222199437 11627702428301270760 11627702428302270764 11627703428309270774 11627703428309270775 12627713428341270807 12627713428341270808 12627713428342270810 12627713428342270811 14209080608569528019 14209080608571528023 14209082608581528036 14209082608582528038 16209099608629528081 16209099608630528085 16209100608637528095 16209100608637528096 13665114844713156704 13665114844713156705 13665114844714156707 13665114844714156708 13665115844720156718 13665115844722156722 13665117844732156735 13665117844733156737 13744467465904405188 13744467465905405192 13744468465912405202 13744468465912405203 14744478465944405235 14744478465944405236 14744478465945405238 14744478465945405239 3267776611049443687 3267776611051443691 3267778611061443704 3267778611062443706 5267795611109443749 5267795611110443753 5267796611117443763 5267796611117443764 12602866187880453404 12602866187880453405 12602866187881453407 12602866187881453408 12602867187887453418 12602867187889453422 12602869187899453435 12602869187900453437 17658373356636102648 17658373356637102652 17658374356644102662 17658374356644102663 211640282966551079 211640282966551080 211640282967551082 211640282967551083 1423130730299962883 1423130730301962887 1423132730311962900 1423132730312962902 3423149730359962945 3423149730360962949 3423150730367962959 3423150730367962960 17148805946280059376 17148805946280059377 17148805946281059379 17148805946281059380 17148806946287059390 17148806946289059394 17148808946299059407 17148808946300059409 10785299477035328372 10785299477036328376 10785300477043328386 10785300477043328387 11785310477075328419 11785310477075328420 11785310477076328422 11785310477076328423 16192219906477348727 16192219906479348731 16192221906489348744 16192221906490348746 18192238906537348789 18192238906538348793 18192239906545348803 18192239906545348804 4797308266379037516 4797308266379037517 4797308266380037519 4797308266380037520 4797309266386037530 4797309266388037534 4797311266398037547 4797311266399037549 10054291709624200840 10054291709625200844 10054292709632200854 10054292709632200855 11054302709664200887 11054302709664200888 11054302709665200890 11054302709665200891 13805938438823404979 13805938438825404983 13805940438835404996 13805940438836404998 15805957438883405041 15805957438884405045 15805958438891405055 15805958438891405056 5430929060975803648 5430929060975803649 5430929060976803651 5430929060976803652 5430930060982803662 5430930060984803666 5430932060994803679 5430932060995803681 5537563010158041252 5537563010159041256 5537564010166041266 5537564010166041267 6537574010198041299 6537574010198041300 6537574010199041302 6537574010199041303 12182966185678758663 12182966185680758667 12182968185690758680 12182968185691758682 14182985185738758725 14182985185739758729 14182986185746758739 14182986185746758740 9745960768996143612 9745960768996143613 9745960768997143615 9745960768997143616 9745961769003143626 9745961769005143630 9745963769015143643 9745963769016143645 6263700409578598040 6263700409579598044 6263701409586598054 6263701409586598055 7263711409618598087 7263711409618598088 7263711409619598090 7263711409619598091 14127081437938616803 14127081437940616807 14127083437950616820 14127083437951616822 16127100437998616865 16127100437999616869 16127101438006616879 16127101438006616880 10025894060561356176 10025894060561356177 10025894060562356179 10025894060562356180 10025895060568356190 10025895060570356194 10025897060580356207 10025897060581356209 11053746954392462932 11053746954393462936 11053747954400462946 11053747954400462947 12053757954432462979 12053757954432462980 12053757954433462982 12053757954433462983 9008414778004084759 9008414778006084763 9008416778016084776 9008416778017084778 11008433778064084821 11008433778065084825 11008434778072084835 11008434778072084836 4342508769934374188 4342508769934374189 4342508769935374191 4342508769935374192 4342509769941374202 4342509769943374206 4342511769953374219 4342511769954374221 13668585865957303336 13668585865958303340 13668586865965303350 13668586865965303351 14668596865997303383 14668596865997303384 14668596865998303386 14668596865998303387 11345303950451486355 11345303950453486359 11345305950463486372 11345305950464486374 13345322950511486417 13345322950512486421 13345323950519486431 13345323950519486432 11646133941745209248 11646133941745209249 11646133941746209251 11646133941746209252 11646134941752209262 11646134941754209266 11646136941764209279 11646136941765209281 4476680246259382404 4476680246260382408 4476681246267382418 4476681246267382419 5476691246299382451 5476691246299382452 5476691246300382454 5476691246300382455 16934842345157769895 16934842345159769899 16934844345169769912 16934844345170769914 488117271508218341 488117271509218345 488118271516218355 488118271516218356 440936604459344092 440936604459344093 440936604460344095 440936604460344096 440937604466344106 440937604468344110 440939604478344123 440939604479344125 8403704278150755128 8403704278151755132 8403705278158755142 8403705278158755143 9403715278190755175 9403715278190755176 9403715278191755178 9403715278191755179 17635674155660115907 17635674155662115911 17635676155672115924 17635676155673115926 1188949082010564353 1188949082011564357 1188950082018564367 1188950082018564368 5653086008693387056 5653086008693387057 5653086008694387059 5653086008694387060 5653087008700387070 5653087008702387074 5653089008712387087 5653089008713387089 9012871752588679988 9012871752589679992 9012872752596680002 9012872752596680003 10012882752628680035 10012882752628680036 10012882752629680038 10012882752629680039 1661324319601323703 1661324319603323707 1661326319613323720 1661326319614323722 3661343319661323765 3661343319662323769 3661344319669323779 3661344319669323780 8646464263564124428 8646464263564124429 8646464263565124431 8646464263565124432 8646465263571124442 8646465263573124446 8646467263583124459 8646467263584124461 6193548258213060552 6193548258214060556 6193549258221060566 6193549258221060567 7193559258253060599 7193559258253060600 7193559258254060602 7193559258254060603 14732971763778799987 14732971763780799991 14732973763790800004 14732973763791800006 16732990763838800049 16732990763839800053 16732991763846800063 16732991763846800064 413560157333526592 413560157333526593 413560157334526595 413560157334526596 413561157340526606 413561157342526610 413563157352526623 413563157353526625 6842654504247900772 6842654504248900776 6842655504255900786 6842655504255900787 7842665504287900819 7842665504287900820 7842665504288900822 7842665504288900823 449115576691505223 449115576693505227 449117576703505240 449117576704505242 2449134576751505285 2449134576752505289 2449135576759505299 2449135576759505300 5606987965829562812 5606987965829562813 5606987965830562815 5606987965830562816 5606988965836562826 5606988965838562830 5606990965848562843 5606990965849562845 9245153999922695640 9245153999923695644 9245154999930695654 9245154999930695655 10245164999962695687 10245164999962695688 10245164999963695690 10245164999963695691 3204128926581421987 3204128926583421991 3204130926593422004 3204130926594422006 5204147926641422049 5204147926642422053 5204148926649422063 5204148926649422064 5994509410729463504 5994509410729463505 5994509410730463507 5994509410730463508 5994510410736463518 5994510410738463522 5994512410748463535 5994512410749463537 2653117745054048788 2653117745055048792 2653118745062048802 2653118745062048803 3653128745094048835 3653128745094048836 3653128745095048838 3653128745095048839 1848356065650768727 1848356065652768731 1848358065662768744 1848358065663768746 3848375065710768789 3848375065711768793 3848376065718768803 3848376065718768804 9415445605592624876 9415445605592624877 9415445605593624879 9415445605593624880 9415446605599624890 9415446605601624894 9415448605611624907 9415448605612624909 422320054668345704 422320054669345708 422321054676345718 422321054676345719 1422331054708345751 1422331054708345752 1422331054709345754 1422331054709345755 17566643208615237203 17566643208617237207 17566645208627237220 17566645208628237222 1119918134965685649 1119918134966685653 1119919134973685663 1119919134973685664 2215272109996898016 2215272109996898017 2215272109997898019 2215272109997898020 2215273110003898030 2215273110005898034 2215275110015898047 2215275110016898049 12260030448046128708 12260030448047128712 12260031448054128722 12260031448054128723 13260041448086128755 13260041448086128756 13260041448087128758 13260041448087128759 8185706836032256999 8185706836034257003 8185708836044257016 8185708836045257018 10185725836092257061 10185725836093257065 10185726836100257075 10185726836100257076 271356488551412892 271356488551412893 271356488552412895 271356488552412896 271357488558412906 271357488560412910 271359488570412923 271359488571412925 8697325611134967416 8697325611135967420 8697326611142967430 8697326611142967431 9697336611174967463 9697336611174967464 9697336611175967466 9697336611175967467 4577357058258129283 4577357058260129287 4577359058270129300 4577359058271129302 6577376058318129345 6577376058319129349 6577377058326129359 6577377058326129360 7276791352904635504 7276791352904635505 7276791352905635507 7276791352905635508 7276792352911635518 7276792352913635522 7276794352923635535 7276794352924635537 18368087045227633396 18368087045228633400 18368088045235633410 18368088045235633411 921353971558081827 921353971558081828 921353971559081830 921353971559081831 15656115499243232759 15656115499245232763 15656117499255232776 15656117499256232778 17656134499303232821 17656134499304232825 17656135499311232835 17656135499311232836 16504775149407305420 16504775149407305421 16504775149408305423 16504775149408305424 16504776149414305434 16504776149416305438 16504778149426305451 16504778149427305453 9232179754036635912 9232179754037635916 9232180754044635926 9232180754044635927 10232190754076635959 10232190754076635960 10232190754077635962 10232190754077635963 15427148020719580467 15427148020721580471 15427150020731580484 15427150020732580486 17427167020779580529 17427167020780580533 17427168020787580543 17427168020787580544 9326791944499006336 9326791944499006337 9326791944500006339 9326791944500006340 9326792944506006350 9326792944508006354 9326794944518006367 9326794944519006369 1547283700952556580 1547283700953556584 1547284700960556594 1547284700960556595 2547294700992556627 2547294700992556628 2547294700993556630 2547294700993556631 9900483181338568071 9900483181340568075 9900485181350568088 9900485181351568090 11900502181398568133 11900502181399568137 11900503181406568147 11900503181406568148 9325387943043225980 9325387943043225981 9325387943044225983 9325387943044225984 9325388943050225994 9325388943052225998 9325390943062226011 9325390943063226013 17940909591864689944 17940909591865689948 17940910591872689958 17940910591872689959 494176518195138375 494176518195138376 494176518196138378 494176518196138379 8173735087789174115 8173735087791174119 8173737087801174132 8173737087802174134 10173754087849174177 10173754087850174181 10173755087857174191 10173755087857174192 424101998437163024 424101998437163025 424101998438163027 424101998438163028 424102998444163038 424102998446163042 424104998456163055 424104998457163057 15624517575836837332 15624517575837837336 15624518575844837346 15624518575844837347 16624528575876837379 16624528575876837380 16624528575877837382 16624528575877837383 3755355042909140631 3755355042911140635 3755357042921140648 3755357042922140650 5755374042969140693 5755374042970140697 5755375042977140707 5755375042977140708 8158104889535230124 8158104889535230125 8158104889536230127 8158104889536230128 8158105889542230138 8158105889544230142 8158107889554230155 8158107889555230157 4457048628491859624 4457048628492859628 4457049628499859638 4457049628499859639 5457059628531859671 5457059628531859672 5457059628532859674 5457059628532859675 12593874396038120979 12593874396040120983 12593876396050120996 12593876396051120998 14593893396098121041 14593893396099121045 14593894396106121055 14593894396106121056 17964802882127984160 17964802882127984161 17964802882128984163 17964802882128984164 17964803882134984174 17964803882136984178 17964805882146984191 17964805882147984193 18445037667347368964 18445037667348368968 18445038667355368978 18445038667355368979 998304593677817395 998304593677817396 998304593678817398 998304593678817399 6692811584921097511 6692811584923097515 6692813584933097528 6692813584934097530 8692830584981097573 8692830584982097577 8692831584989097587 8692831584989097588 13986188963451768924 13986188963451768925 13986188963452768927 13986188963452768928 13986189963458768938 13986189963460768942 13986191963470768955 13986191963471768957 4799081445884813752 4799081445885813756 4799082445892813766 4799082445892813767 5799092445924813799 5799092445924813800 5799092445925813802 5799092445925813803 6908751079838919491 6908751079840919495 6908753079850919508 6908753079851919510 8908770079898919553 8908770079899919557 8908771079906919567 8908771079906919568 16542798426174017968 16542798426174017969 16542798426175017971 16542798426175017972 16542799426181017982 16542799426183017986 16542801426193017999 16542801426194018001 13883480381498892980 13883480381499892984 13883481381506892994 13883481381506892995 14883491381538893027 14883491381538893028 14883491381539893030 14883491381539893031 1937070370443928887 1937070370445928891 1937072370455928904 1937072370456928906 3937089370503928949 3937089370504928953 3937090370511928963 3937090370511928964 13594131210898384012 13594131210898384013 13594131210899384015 13594131210899384016 13594132210905384026 13594132210907384030 13594134210917384043 13594134210918384045 12968897426122705480 12968897426123705484 12968898426130705494 12968898426130705495 13968908426162705527 13968908426162705528 13968908426163705530 13968908426163705531 5809119836384487667 5809119836386487671 5809121836396487684 5809121836397487686 7809138836444487729 7809138836445487733 7809139836452487743 7809139836452487744 10861428164068103872 10861428164068103873 10861428164069103875 10861428164069103876 10861429164075103886 10861429164077103890 10861431164087103903 10861431164088103905 2391037338468259300 2391037338469259304 2391038338476259314 2391038338476259315 3391048338508259347 3391048338508259348 3391048338509259350 3391048338509259351 11995328321714760391 11995328321716760395 11995330321726760408 11995330321727760410 13995347321774760453 13995347321775760457 13995348321782760467 13995348321782760468 11599800952391186748 11599800952391186749 11599800952392186751 11599800952392186752 11599801952398186762 11599801952400186766 11599803952410186779 11599803952411186781 9569440414090974296 9569440414091974300 9569441414098974310 9569441414098974311 10569451414130974343 10569451414130974344 10569451414131974346 10569451414131974347 15277084707534400291 15277084707536400295 15277086707546400308 15277086707547400310 17277103707594400353 17277103707595400357 17277104707602400367 17277104707602400368 9826456451969861968 9826456451969861969 9826456451970861971 9826456451970861972 9826457451976861982 9826457451978861986 9826459451988861999 9826459451989862001 597023508372500884 597023508373500888 597024508380500898 597024508380500899 1597034508412500931 1597034508412500932 1597034508413500934 1597034508413500935 12431335621744347607 12431335621746347611 12431337621756347624 12431337621757347626 14431354621804347669 14431354621805347673 14431355621812347683 14431355621812347684 12964926240733952620 12964926240733952621 12964926240734952623 12964926240734952624 12964927240740952634 12964927240742952638 12964929240752952651 12964929240753952653 6104728243333481448 6104728243334481452 6104729243341481462 6104729243341481463 7104739243373481495 7104739243373481496 7104739243374481498 7104739243374481499 15524347051527093715 15524347051529093719 15524349051539093732 15524349051540093734 17524366051587093777 17524366051588093781 17524367051595093791 17524367051595093792 12754672174542081376 12754672174542081377 12754672174543081379 12754672174543081380 12754673174549081390 12754673174551081394 12754675174561081407 12754675174562081409 7396726314983186884 7396726314984186888 7396727314991186898 7396727314991186899 8396737315023186931 8396737315023186932 8396737315024186934 8396737315024186935 7517068354917025383 7517068354919025387 7517070354929025400 7517070354930025402 9517087354977025445 9517087354978025449 9517088354985025459 9517088354985025460 17363509637416694812 17363509637416694813 17363509637417694815 17363509637417694816 17363510637423694826 17363510637425694830 17363512637435694843 17363512637436694845 13466273280409976056 13466273280410976060 13466274280417976070 13466274280417976071 14466284280449976103 14466284280449976104 14466284280450976106 14466284280450976107 3595075239182077187 3595075239184077191 3595077239194077204 3595077239195077206 5595094239242077249 5595094239243077253 5595095239250077263 5595095239250077264 11632794877204031216 11632794877204031217 11632794877205031219 11632794877205031220 11632795877211031230 11632795877213031234 11632797877223031247 11632797877224031249 2368087166609666676 2368087166610666680 2368088166617666690 2368088166617666691 3368098166649666723 3368098166649666724 3368098166650666726 3368098166650666727 9504246908197192823 9504246908199192827 9504248908209192840 9504248908210192842 11504265908257192885 11504265908258192889 11504266908265192899 11504266908265192900 7926241029539811916 7926241029539811917 7926241029540811919 7926241029540811920 7926242029546811930 7926242029548811934 7926244029558811947 7926244029559811949 15474468159361418120 15474468159362418124 15474469159369418134 15474469159369418135 16474479159401418167 16474479159401418168 16474479159402418170 16474479159402418171 18151771001473279155 18151771001475279159 18151773001485279172 18151773001486279174 1705045927823727601 1705045927824727605 1705046927831727615 1705046927831727616 1041495463545764352 1041495463545764353 1041495463546764355 1041495463546764356 1041496463552764366 1041496463554764370 1041498463564764383 1041498463565764385 16864403587507605412 16864403587508605416 16864404587515605426 16864404587515605427 17864414587547605459 17864414587547605460 17864414587548605462 17864414587548605463 14030513532199127047 14030513532201127051 14030515532211127064 14030515532212127066 16030532532259127109 16030532532260127113 16030533532267127123 16030533532267127124 10535676723089596668 10535676723089596669 10535676723090596671 10535676723090596672 10535677723096596682 10535677723098596686 10535679723108596699 10535679723109596701 1026402145300724632 1026402145301724636 1026403145308724646 1026403145308724647 2026413145340724679 2026413145340724680 2026413145341724682 2026413145341724683 7494596019044053219 7494596019046053223 7494598019056053236 7494598019057053238 9494615019104053281 9494615019105053285 9494616019112053295 9494616019112053296 13094501435867646608 13094501435867646609 13094501435868646611 13094501435868646612 13094502435874646622 13094502435876646626 13094504435886646639 13094504435887646641 11758213786832012628 11758213786833012632 11758214786840012642 11758214786840012643 12758224786872012675 12758224786872012676 12758224786873012678 12758224786873012679 15244823930952070423 15244823930954070427 15244825930964070440 15244825930965070442 17244842931012070485 17244842931013070489 17244843931020070499 17244843931020070500 12308476710360648748 12308476710360648749 12308476710361648751 12308476710361648752 12308477710367648762 12308477710369648766 12308479710379648779 12308479710380648781 439613376445376808 439613376446376812 439614376453376822 439614376453376823 1439624376485376855 1439624376485376856 1439624376486376858 1439624376486376859 7894359065490914707 7894359065492914711 7894361065502914724 7894361065503914726 9894378065550914769 9894378065551914773 9894379065558914783 9894379065558914784 17949416077003160736 17949416077003160737 17949416077004160739 17949416077004160740 17949417077010160750 17949417077012160754 17949419077022160767 17949419077023160769 16178309902314946436 16178309902315946440 16178310902322946450 16178310902322946451 17178320902354946483 17178320902354946484 17178320902355946486 17178320902355946487 8039373296998404007 8039373297000404011 8039375297010404024 8039375297011404026 10039392297058404069 10039392297059404073 10039393297066404083 10039393297066404084 4314058756330823644 4314058756330823645 4314058756331823647 4314058756331823648 4314059756337823658 4314059756339823662 4314061756349823675 4314061756350823677 8448993934731243576 8448993934732243580 8448994934739243590 8448994934739243591 9449004934771243623 9449004934771243624 9449004934772243626 9449004934772243627 2224678583190812355 2224678583192812359 2224680583202812372 2224680583203812374 4224697583250812417 4224697583251812421 4224698583258812431 4224698583258812432 1036105453278237744 1036105453278237745 1036105453279237747 1036105453279237748 1036106453285237758 1036106453287237762 1036108453297237775 1036108453298237777 13287235553286097460 13287235553287097464 13287236553294097474 13287236553294097475 14287246553326097507 14287246553326097508 14287246553327097510 14287246553327097511 9428817604122426295 9428817604124426299 9428819604134426312 9428819604135426314 11428836604182426357 11428836604183426361 11428837604190426371 11428837604190426372 7132395749144070156 7132395749144070157 7132395749145070159 7132395749145070160 7132396749151070170 7132396749153070174 7132398749163070187 7132398749164070189 4997004593258435784 4997004593259435788 4997005593266435798 4997005593266435799 5997015593298435831 5997015593298435832 5997015593299435834 5997015593299435835 15532727314212497523 15532727314214497527 15532729314224497540 15532729314225497542 17532746314272497585 17532746314273497589 17532747314280497599 17532747314280497600 18220688902269859136 18220688902269859137 18220688902270859139 18220688902270859140 18220689902276859150 18220689902278859154 18220691902288859167 18220691902289859169 11999047103848976740 11999047103849976744 11999048103856976754 11999048103856976755 12999058103888976787 12999058103888976788 12999058103889976790 12999058103889976791 8593714494209064263 8593714494211064267 8593716494221064280 8593716494222064282 10593733494269064325 10593733494270064329 10593734494277064339 10593734494277064340 4068133962483191996 4068133962483191997 4068133962484191999 4068133962484192000 4068134962490192010 4068134962492192014 4068136962502192027 4068136962503192029 14909362617282493144 14909362617283493148 14909363617290493158 14909363617290493159 15909373617322493191 15909373617322493192 15909373617323493194 15909373617323493195 8472329468664708771 8472329468666708775 8472331468676708788 8472331468677708790 10472348468724708833 10472348468725708837 10472349468732708847 10472349468732708848 16701183612917310416 16701183612917310417 16701183612918310419 16701183612918310420 16701184612924310430 16701184612926310434 16701186612936310447 16701186612937310449 15800762363966595348 15800762363967595352 15800763363974595362 15800763363974595363 16800773364006595395 16800773364006595396 16800773364007595398 16800773364007595399 8879338944258275415 8879338944260275419 8879340944270275432 8879340944271275434 10879357944318275477 10879357944319275481 10879358944326275491 10879358944326275492 18436563278795154924 18436563278795154925 18436563278796154927 18436563278796154928 18436564278802154938 18436564278804154942 18436566278814154955 18436566278815154957 4777300906330302056 4777300906331302060 4777301906338302070 4777301906338302071 5777311906370302103 5777311906370302104 5777311906371302106 5777311906371302107 11908606000459842899 11908606000461842903 11908608000471842916 11908608000472842918 13908625000519842961 13908625000520842965 13908626000527842975 13908626000527842976 7162269579736581088 7162269579736581089 7162269579737581091 7162269579737581092 7162270579743581102 7162270579745581106 7162272579755581119 7162272579756581121 13638563260203902276 13638563260204902280 13638564260211902290 13638564260211902291 14638574260243902323 14638574260243902324 14638574260244902326 14638574260244902327 1502090657571762407 1502090657573762411 1502092657583762424 1502092657584762426 3502109657631762469 3502109657632762473 3502110657639762483 3502110657639762484 6801577977028989852 6801577977028989853 6801577977029989855 6801577977029989856 6801578977035989866 6801578977037989870 6801580977047989883 6801580977048989885 10140654103707876216 10140654103708876220 10140655103715876230 10140655103715876231 11140665103747876263 11140665103747876264 11140665103748876266 11140665103748876267 8803356188329764995 8803356188331764999 8803358188341765012 8803358188342765014 10803375188389765057 10803375188390765061 10803376188397765071 10803376188397765072 17591526110232729968 17591526110232729969 17591526110233729971 17591526110233729972 17591527110239729982 17591527110241729986 17591529110251729999 17591529110252730001 10419643610246556148 10419643610247556152 10419644610254556162 10419644610254556163 11419654610286556195 11419654610286556196 11419654610287556198 11419654610287556199 10589492604619164407 10589492604621164411 10589494604631164424 10589494604632164426 12589511604679164469 12589511604680164473 12589512604687164483 12589512604687164484 16477799683758605772 16477799683758605773 16477799683759605775 16477799683759605776 16477800683765605786 16477800683767605790 16477802683777605803 16477802683778605805 2825440420806999560 2825440420807999564 2825441420814999574 2825441420814999575 3825451420846999607 3825451420846999608 3825451420847999610 3825451420847999611 14004684522759975987 14004684522761975991 14004686522771976004 14004686522772976006 16004703522819976049 16004703522820976053 16004704522827976063 16004704522827976064 6890453737084405888 6890453737084405889 6890453737085405891 6890453737085405892 6890454737091405902 6890454737093405906 6890456737103405919 6890456737104405921 9754389667290438436 9754389667291438440 9754390667298438450 9754390667298438451 10754400667330438483 10754400667330438484 10754400667331438486 10754400667331438487 18029048919308290695 18029048919310290699 18029050919320290712 18029050919321290714 1582323845658739141 1582323845659739145 1582324845666739155 1582324845666739156 4779486618237700220 4779486618237700221 4779486618238700223 4779486618238700224 4779487618244700234 4779487618246700238 4779489618256700251 4779489618257700253 7907460631331050008 7907460631332050012 7907461631339050022 7907461631339050023 8907471631371050055 8907471631371050056 8907471631372050058 8907471631372050059 8362450370729022563 8362450370731022567 8362452370741022580 8362452370742022582 10362469370789022625 10362469370790022629 10362470370797022639 10362470370797022640 6081313646991676688 6081313646991676689 6081313646992676691 6081313646992676692 6081314646998676702 6081314647000676706 6081316647010676719 6081316647011676721 15218925863584335060 15218925863585335064 15218926863592335074 15218926863592335075 16218936863624335107 16218936863624335108 16218936863625335110 16218936863625335111 17835020129500566423 17835020129502566427 17835022129512566440 17835022129513566442 1388295055851014869 1388295055852014873 1388296055859014883 1388296055859014884 16708503875315976108 16708503875315976109 16708503875316976111 16708503875316976112 16708504875322976122 16708504875324976126 16708506875334976139 16708506875335976141 12727724554162600872 12727724554163600876 12727725554170600886 12727725554170600887 13727735554202600919 13727735554202600920 13727735554203600922 13727735554203600923 4945660794574001427 4945660794576001431 4945662794586001444 4945662794587001446 6945679794634001489 6945679794635001493 6945680794642001503 6945680794642001504 4425842749088686880 4425842749088686881 4425842749089686883 4425842749089686884 4425843749095686894 4425843749097686898 4425845749107686911 4425845749108686913 5508017096358040324 5508017096359040328 5508018096366040338 5508018096366040339 6508028096398040371 6508028096398040372 6508028096399040374 6508028096399040375 17864534526052444711 17864534526054444715 17864536526064444728 17864536526065444730 1417809452402893157 1417809452403893161 1417810452410893171 1417810452410893172 16403081007977025372 16403081007977025373 16403081007978025375 16403081007978025376 16403082007984025386 16403082007986025390 16403084007996025403 16403084007997025405 11685745410455854776 11685745410456854780 11685746410463854790 11685746410463854791 12685756410495854823 12685756410495854824 12685756410496854826 12685756410496854827 5461764175090344515 5461764175092344519 5461766175102344532 5461766175103344534 7461783175150344577 7461783175151344581 7461784175158344591 7461784175158344592 6348974987890603696 6348974987890603697 6348974987891603699 6348974987891603700 6348975987897603710 6348975987899603714 6348977987909603727 6348977987910603729 15106299287695167924 15106299287696167928 15106300287703167938 15106300287703167939 16106310287735167971 16106310287735167972 16106310287736167974 16106310287736167975 8293821231509680695 8293821231511680699 8293823231521680712 8293823231522680714 10293840231569680757 10293840231570680761 10293841231577680771 10293841231577680772 17070905160707214220 17070905160707214221 17070905160708214223 17070905160708214224 17070906160714214234 17070906160716214238 17070908160726214251 17070908160727214253 10366247550597267272 10366247550598267276 10366248550605267286 10366248550605267287"
           , "461.4114143183258"
           , " 3 10 30 91 275 825 2476 7428 22285 66857 200571 601714 1805142 5415427 16246281 48738844 146216534 438649602 1315948807 3947846421 11843539264 35530617794 106591853382 319775560147 959326680441 2877980041324 8633940123972 25901820371917 77705461115753 233116383347259 699349150041778 2098047450125334 6294142350376003 18882427051128011 56647281153384033 169941843460152100 509825530380456300 1529476591141368901 4588429773424106703 13765289320272320110 4402379813397857100 13207139440193571300 2727930173161610669 8183790519484832007 6104627484744944406 18313882454234833220 18048159215285396428 17250989498437086053 14859480347892154927 7684952896257361550 4608114615062533034 13824343845187599103 4579543388143694079 13738630164431082237 4322402345874143480 12967207037622430440 2008132965448188089 6024398896344564269 18073196689033692807 17326101919681975190 15084817611626822338 8360964687461363783 6636149988674539733 1461705892314067584 4385117676942202754 13155353030826608262 2572570945060721555 7717712835182164665 4706394431836942380 14119183295510827142 5464061739113378194 16392185217340134583 12283067504601300517 18402458440094349936 18313887172863946576 18048173371172736497 17251031966099106261 14859607750878215551 7685335105215543422 4609261241937078650 13827783725811235951 4589863030014604623 13769589090043813869 4415279122712338376 13245837368137015128 2844023956991942153 8532071870975826459 7149471539217927762 3001670543944231672 9005011631832695016 8568290821788533433 7258128391656048683 3327641101258594434 9982923303775783304 11502025837617798296 16059333439143843273 11284512170012426587 15406792436327728146 9326889161564081206 9533923410982692003 10155026159238524395 12018334404006021569 17608259138308513092 15931289267506436044 10900379655100204901 14254394891591063089 5869696527354086035 17609089582062258106 15933780598767671086 10907853648883910027 14276816872942178465 5936962471407432164 17810887414222296494 16539174095247786250 12724034138324255519 1278614267553663325 3835842802660989976 11507528407982969930 16075841150239358174 11334035303298971291 15555361836187362257 9772597361142983540 10871048009719399004 14166399955448645397 5605711718926832961 16817135156780498883 13557917322922393418 3780263821348077022 11340791464044231067 15575630318423141587 9833402807850321529 11053464349841412972 14713648975814687300 7247458780024958669 3295632266365324391 9886896799095973174 11213946323578367908 15195094897025552108 8691796543657553093 7628645557263107663 4439192598079771374 13317577794239314124 3059245235298839140 9177735705896517421 9086463043980000647 8812645058230450326 7991191100981799362 5526829229235846471 16580487687707539415 12847974915703515013 1650436599691441808 4951309799074325424 14853929397222976273 7668300044249825589 4558156059039925151 13674468177119775454 4129916383940223130 12389749151820669391 275759308042904941 827277924128714824 2481833772386144474 7445501317158433422 3889759877765748651 11669279633297245953 16561094826182186244 12789796331127455502 1475900845963263274 4427702537889789823 13283107613669369469 2955834693589005176 8867504080767015528 8155768168591494969 6020560432064933293 18061681296194799879 17291555741165296406 14981179076076785986 8050049080811254727 5703403168724212567 17110209506172637701 14437140371098809872 6417932965877326384 807054823922427537 2421164471767282611 7263493415301847834 3343736172195991888 10031208516587975664 11646881476054375377 16493900354453574515 12588212915941620314 871150600405757712 2613451801217273136 7840355403651819409 5074322137245906611 15222966411737719834 8775411087794056270 7879489189672617195 5191723495308299971 15575170485924899913 9832023310355596508 11049325857357237908 14701233498362162109 7210212347667383097 3183892969292597675 9551678907877793026 10208292649923827462 12178133876061930771 18087657554476240697 17369484516009618860 15214965400609753350 8751408054410156818 7807480089520918839 4975696194853204901 14927088584559614704 7887777606259740882 5216588745069671030 15649766235209013091 10055810558207936041 11720687600914256508 16715318729033217908 13252468039680550493 2863915971622548249 8591747914867644747 7328499670893382626 3538754938970596262 10616264816911788787 13402050377025814747 3312662983658341009 9937988950975023028 11367222779215517468 15654924263937000789 10071284644391899135 11767109859466145790 16854585504688885756 13670268366647554036 4117316952523558877 12351950857570676631 162364425292926662 487093275878779988 1461279827636339964 4383839482909019893 13151518448727059679 2561067198762075806 7683201596286227418 4602860715149130639 13808582145447391919 4532258288923072525 13596774866769217576 3896836452888549496 11690509358665648489 16624784002287393853 12980863859443078327 2049103430910131750 6147310292730395250 18441930878191185751 18432304487154454021 18403425314044258832 18316787794713673266 18056875236721916566 17277137562746646467 14937924540820836169 7920285475043405276 5314112351420664214 15942337054261992642 10933523015366874695 14353824972391072469 6167986769754114176 57216235552790912 171648706658372737 514946119975118213 1544838359925354639 4634515079776063918 13903545239328191754 4817147570565472031 14451442711696416095 6460839987670145053 935775889300883544 2807327667902650632 8421983003707951897 6819204937414304075 2010870738533360610 6032612215600081832 18097836646800245496 17400021792981633257 15306577231525796539 9026243547158286386 8631986567765307544 7449215629586371016 3900902815049561433 11702708445148684299 16661381261736501282 13090655637790400614 2378478765952098611 7135436297856295835 2959564819859335889 8878694459578007668 8189339305024471388 6121273841363862549 18363821524091587649 18197976424855659715 17700441127147875914 16207835234024524510 11730017554654470299 16743308590253859281 13336437623342474612 3115824722608320606 9347474167824961818 9595678429765333839 10340291215586449901 12574129573049798088 828900571730291034 2486701715190873102 7460105145572619307 3933571363008306305 11800714089024918916 16955398193365205132 13972706432676512165 5024631150610433265 15073893451831299795 8328192208074796154 6537832550514836846 1166753577834958923 3500260733504876771 10500782200514630313 13055602527834339324 2273319436083914740 6819958308251744221 2013130851045681047 6039392553137043142 18118177659411129428 17461044830814285052 15489646345023751925 9575450887652152543 10279608589246906014 12392081694031166428 282756934674396052 848270804023188157 2544812412069564471 7634437236208693414 4456567634916528626 13369702904749585879 3215620566829654407 9646861700488963221 10493841027757338048 13034779009562462528 2210848881268284353 6632546643804853061 1450895857705007567 4352687573115022702 13058062719345068106 2280700010616101087 6842100031848303261 2079556021835358168 6238668065506074506 269260122808671902 807780368426015707 2423341105278047121 7270023315834141364 3363325873792872478 10089977621378617434 11823188790426300687 17022822297569350445 14174978745288948104 5631448088447741080 16894344265343223241 13789544648610566493 4475145798412596247 13425437395237788742 3382824038294262994 10148472114882788983 11998672270938815335 17549272739106894389 15754330069901579936 10369502062285636576 12661762113147358113 1091798192022971107 3275394576068913322 9826183728206739968 11031807110910668288 14648677259022453249 7052543629648256515 2710886815235217930 8132660445705653792 5951237263407409760 17853711790222229281 16667647223247584611 13109453522323650602 2434872419551848574 7304617258655545723 3467107702257085555 10401323106771256665 12757225246604218380 1378187592393551908 4134562777180655725 12403688331541967177 317576847206798299 952730541620394898 2858191624861184694 8574574874583554083 7276980550041110633 3384197576413780284 10152592729241340854 12011034114014470946 17586358268333861223 15865586657582480437 10703271825328338080 13663071402275462626 4095726059407284646 12287178178221853939 18414790460956010201 18350883235448927372 18159161558927678884 17583996529363933421 15858501440672697033 10682016174598987867 13599304450087411986 3904425202843132726 11713275608529398179 16693082751878642923 13185760108216825537 2663792177231373380 7991376531694120140 5527385521372808805 16582156564118426415 12852981544936176014 1665456487389424812 4996369462168274436 14989108386504823309 8073837012095366695 5774766962576548470 17324300887729645412 15079414515769833004 8344755399890395781 6587522125961635727 1315822304175355566 3947466912526066698 11842400737578200095 17080458139025048671 14347886269656042781 6150170661549025112 3767910937523720 11303732812571161 33911198437713485 101733595313140455 305200785939421366 915602357818264098 2746807073454792295 8240421220364376885 6274519587383579040 376814688441185506 1130444065323556518 3391332195970669555 10173996587912008665 12075245690026474380 17778992996369871526 16443490841690511346 12436984377652430807 417464985538189189 1252394956614567568 3757184869843702704 11271554609531108113 15367919754883772725 9210271117232214943 9184069277987093214 9105463760251728026 8869647207045632463 8162197547427345775 6039848568572485709 18119545705717457128 17465148969733268152 15501958761780701225 9612388137923000443 10390420340059449714 12724516946468797528 1280062691987289352 3840188075961868057 11520564227885604171 16114948609947260898 11451357682422679464 15907328973558486776 10828498773256357097 14038752246059519675 5222768590759455794 15668305772278367382 10111429169415998915 11887543434538445131 17215886229905783777 14754170542298248100 7369023479475641068 3660326364717371589 10980979094152114769 14496193208746792691 6595091478821274842 1338530362754272910 4015591088262818731 12046773264788456193 17693575720655816964 16187239014548347662 11668228896225939754 16557942614968267647 12780339697485699709 1447530945037995896 4342592835113987690 13027778505341963070 2189847368606785979 6569542105820357937 1261882243751522196 3785646731254566588 11356940193763699765 15624076507581547681 9978741375325539811 11489480052267067818 16021696083091651838 11171600101855852283 15068056231858005235 8310680548154912473 6485297570755185804 1009148638556005796 3027445915668017389 9082337747004052167 8800269167302604886 7954063428198263044 5415446210885237516 16246338632655712549 11845527750548034415 17089839177934551630 14376029386384551660 6234600011734551748 257055961494103629 771167884482310887 2313503653446932662 6940510960340797986 2374788807312842343 7124366421938527031 2926355192106029477 8779065576318088432 7890452655244713680 5224613892024589425 15673841676073768277 10128036880802201599 11937366568697053182 17365355632381607930 15202578749725720559 8714248101758058445 7696000231564623720 4641256620984319546 13923769862952958638 4877821441439772683 14633464324319318049 7006904825538850916 2573970402907001134 7721911208721003402 4718989552453458591 14156968657360375773 5577417824662024088 16732253473986072264 13303272274539113561 3016328676198237453 9048986028594712359 8700214012074585462 7653897962514204770 4514949813833062695 13544849441499188087 3741060177078461029 11223180531235383088 15222797519996597648 8774904412570689713 7877969164002517523 5187163418298000954 15561490254894002864 9790982617262905360 10926203778079164465 14331867260527941779 6102113634164722106 18306340902494166320 18025534560063395728 17183115532771083953 14655858450894148627 7074087205263342650 2775517542080476334 8326552626241429003 6532913805014735395 1151997341334654569 3455992024003963708 10367976072011891124 12657184142326121757 1078064279559262041 3234192838677786123 9702578516033358370 10660991474390523494 13536230349462018867 3715202900966953369 11145608702900860108 14990082034993028710 8076757957559982898 5783529798970397079 17350589396911191237 15158280043314470480 8581351982524308210 7297311873863373014 3445191547880567427 10335574643641702281 12559979857215555228 786451424227562452 2359354272682687357 7078062818048062073 2787444380434634603 8362333141303903810 6640255350202159814 1474021976896927827 4422065930690783483 13266197792072350449 2905105228797948116 8715315686393844348 7699202985471981429 4650864882706392671 13952594648119178014 4964295796938430812 14892887390815292436 7785174025026774077 4908778001370770615 14726334004112311846 7285513864917832308 3409797521043945308 10229392563131835925 12241433615685956159 18277556773348316862 17939182172625847354 16924058370458438831 13878686963956213263 4742572744449536557 14227718233348609672 5789666552626725784 17368999657880177353 15213510826221428829 8747044331245183255 7794388920025998150 4936422686368442834 14809268059105328503 7534316029896882277 4156204015981095216 12468612047943285650 512347996410753718 1537043989232261155 4611131967696783465 13833395903090350396 4606699561851947958 13820098685555843874 4566807909248428391 13700423727745285173 4207783035816752288 12623349107450256864 976559174931667361 2929677524795002085 8789032574385006255 7920353649445467150 5314316874626849834 15942950623880549503 10935363724222545279 14359347098958084221 6184553149455149432 106915374655896680 320746123967690041 962238371903070123 2886715115709210370 8660145347127631112 7533691967673341720 4154331829310473545 12462995487931420635 495498316375158674 1486494949125476024 4459484847376428072 13378454542129284217 3241875478968749419 9725626436906248258 10730135237009193158 13743661637318027859 4337496764534980347 13012490293604941041 2143982733395719892 6431948200187159676 849100526851927413 2547301580555782241 7641904741667346723 4478970151292488554 13436910453877465662 3417243214213293755 10251729642639881265 12308444854210092180 31846415211173310 95539245633519930 286617736900559791 859853210701679373 2579559632105038120 7738678896315114362 4769292615235791470 14307877845707374411 6030145389703020001 18090436169109060004 17377820359908076780 15239972932305127109 8826430649496278097 8032547874779282675 5650899550628296410 16952698651884889230 13964607808235564459 5000335277287590147 15001005831862770441 8109529348169208092 5881843970798072660 17645531912394217981 16043107589763550711 11235834621871548902 15260759791905095092 8888791228296182044 8219629611178994517 6212144759827431935 189690205772744190 569070617318232572 1707211851954697716 5121635555864093149 15364906667592279447 9201231855357735110 9156951492363653714 9024110403381409527 8625587136434676967 7430017335594479285 3843307933073886240 11529923799221658720 16143027323955424545 11535593824447170405 16160037399631959599 11586624051476775566 16313128080720775082 12045896094743222015 17690944210520114429 16179344484141240056 11644545305004616938 16486891841304299198 12567187376493794363 808073982062279857 2424221946186839572 7272665838560518718 3371253441972004538 10113760325916013615 11894536904038489229 17236866638405916072 14817111767798644984 7557847155976831721 4226797394220943549 12680392182662830647 1147688400569388710 3443065201708166130 10329195605124498391 12540842741663943559 729040077572727445 2187120232718182336 6561360698154547008 1237338020754089409 3712014062262268227 11136042186786804682 14961382486650862432 7990659312533484064 5525233863890900577 16575701591672701731 12833616627599001962 1607361735377902656 4822085206133707968 14466255618401123905 6505278707784268483 1069092049643253834 3207276148929761502 9621828446789284507 10418741266658301907 12809479726265354105 1534951031376959084 4604853094130877252 13814559282392631757 4550189699758792041 13650569099276376123 4058219150410025138 12174657451230075414 18077228279980674627 17338196692522920649 15121101930149658716 8469817643029872918 6962708855380067138 2441382492430649799 7324147477291949397 3525698358166296576 10577095074498889730 13284541149787117574 2960135301942249491 8880405905826748473 8194473643770693804 6136676857602529796 18410030572807589389 18336603571003664937 18116322565591891579 17455479549356571506 15472950500650611286 9525363354532730627 10129345989888640267 11941293895956369185 17377137614159555940 15237924695059564588 8820285937759590533 8014113739569219983 5595597144998108334 16786791434994325004 13466886157563871780 3507170325272512109 10521510975817536327 13117788853743057366 2459878413810068868 7379635241430206604 3692161650581068197 11076484951743204591 14782710781520062158 7454644197141083242 3917188517713698111 11751565553141094335 16807952585713731389 13530369609722090936 3697620681747169576 11092862045241508729 14831842062014974573 7602038038625820487 4359370042167909846 13078110126503729538 2340842232092085383 7022526696276256149 2620836015119216832 7862508045357650498 5140780062363399878 15422340187090199635 9373532413851495673 9673853167844935404 10574815429825254598 13277702215766212178 2939618499879533303 8818855499638599909 8009822425206248112 5582723201909192720 16748169605727578161 13351020669763631253 3159573861871790527 9478721585615371582 9989420683136563130 11521517975700137775 16117809853390861711 11459941412753481901 15933080164550894088 10905752346233579032 14270512964991185481 5918050747554453211 17754152242663359634 16368968580570975672 12213417594293823784 18193508709171919737 17687037980096655979 16167625792870864706 11609389231193490888 16381423619870921048 12250782712193659913 18305604062871428123 18023324041195181138 17176483976166440182 14635963781080217315 7014403195821548715 2596465513755094529 7789396541265283588 4921445550086299148 14764336650258897445 7399521803357589105 3751821336363215699 11255464009089647098 15319647953559389678 9065455713259065803 8749623066067645793 7802125124493385764 4959631299770605678 14878893899311817034 7743193550516347871 4782836577839491997 14348509733518475992 6152041053136324746 9379085699422622 28137257098267867 84411771294803601 253235313884410804 759705941653232412 2279117824959697237 6837353474879091713 2065316350927723523 6195949052783170570 141103084639960094 423309253919880283 1269927761759640851 3809783285278922553 11429349855836767660 15841305493800751364 10630428333983150861 13444540928239900967 3440134637300599670 10320403911901799012 12514467661995845420 649914838568433029 1949744515705299087 5849233547115897262 17547700641347691788 15749613776623972132 10355353182452813165 12619315473648887879 964458273527560406 2893374820582681218 8680124461748043655 7593629311534579351 4334143860894186437 13002431582682559312 2113806600628574704 6341419801885724113 577515331947620725 1732545995842862175 5197637987528586526 15592913962585759578 9885253740338175503 11209017147304974893 15180307368205373064 8647433957197015962 7495557797881496270 4039929319934937195 12119787959804811585 17912619805704883140 16844371269695546190 13639625661667535338 4025388837583502783 12076166512750508349 17781755464541973432 16451778246206817064 12461846591201347961 492051626184940653 1476154878554821959 4428464635664465878 13285393906993397634 2962693573561089671 8888080720683269015 8217498088340255429 6205750191311214672 170506500224092400 511519500672277201 1534558502016831603 4603675506050494810 13811026518151484432 4539591407035350064 13618774221106050193 3962834515899047347 11888503547697142042 17218766569381874512 14762811560726520304 7394946534760457681 3738095530571821427 11214286591715464282 15196115701436841230 8694858956891420459 7637832796964709763 4466754317184577673 13400262951553733020 3307300707242095828 9921902121726287485 11318962291469310841 15510142800698380907 9636940254676039490 10464076690318566854 12945485997246148947 1942969844319343609 5828909532958030828 17486728598874092486 15566697649203174226 9806604800190419447 10973070326861706725 14472466906875568560 6523912573207602450 1124993645913255734 3374980937739767203 10124942813219301609 11928084365948353212 17337509024135508020 15119038924987420829 8463628627543159257 6944141808919926155 2385681353050226850 7157044059150680550 3024388103742490035 9073164311227470107 8772748859972858705 7871502506209024500 5167763444917521884 15503290334752565653 9616382856838593727 10402404496806229566 12760469416709137084 1387920102708308020 4163760308124924061 12491280924374772183 580354625705213318 1741063877115639956 5223191631346919868 15669574894040759605 10115236534703175583 11898965530399975134 17250152517490373786 14856969405052018127 7677420067736951151 4585516129501301837 13756548388503905512 4376157018092613304 13128471054277839913 2491925015414416509 7475775046243249527 3980581065020196966 11941743195060590898 17378485511472221079 15241968386997560005 8832417013573576784 8050506967011178738 5704776827323984598 17114330481971953795 14449503298496758153 6455021748071171228 918321170503962070 2754963511511886210 8264890534535658631 6347927529897424277 597038515982721216 1791115547948163648 5373346643844490945 16120039931533472837 11466631647181315279 15953150867834394222 10965964456084079434 14451149294542686687 6459959736208956831 933135134917318877 2799405404751956632 8398216214255869896 6747904569058058073 1796969633464622603 5390908900393867810 16172726701181603432 11624691956125707064 16427331794667569577 12388507236583605499 272033562331713266 816100686995139800 2448302060985419400 7344906182956258201 3587974475159222987 10763923425477668962 13845026202723455270 4641590460751262579 13924771382253787739 4880825999342259985 14642477998026779956 7033945846661236636 2655093466274158293 7965280398822474881 5449097122757873027 16347291368273619082 12148385957401754014 17998413798495710427 17101753248068028049 14411771596784980916 6341826642935839518 578735855097966938 1736207565293900815 5208622695881702445 15625868087645107336 9984116115516218778 11505604272839104718 16070068744807762539 11316718087004184385 15503410187303001540 9616742414489901388 10403483169760152549 12763705435570906033 1397628159293614867 4192884477880844602 12578653433642533806 842472153508498187 2527416460525494563 7582249381576483689 4300004071019899452 12900012213059698356 1806548491759991837 5419645475279975511 16258936425839926534 11883321130100676372 17203219316592477500 14716169802358329269 7255021259655884575 3318319705258102110 9954959115774306332 11418133273613367380 15807655747130550525 10529479093972548343 13141693208208093414 2531591477205177010 7594774431615531031 4337579221137041479 13012737663411124437 2144724842814270080 6434174528442810240 855779511618879105 2567338534856637317 7702015604569911951 4659302740000184238 13977908220000552714 5040236512582554911 15120709537747664733 8468640465823890968 6959177323762121290 2430787897576812254 7292363692730436763 3430347004481758673 10291041013445276020 12426378966626276446 385648752459726106 1156946257379178319 3470838772137534957 10412516316412604872 12790804875528263000 1478926479165685769 4436779437497057309 13310338312491171927 3037526790054412550 9112580370163237650 8890997036780161335 8226247036630932391 6231997036183245557 249247034840185056 747741104520555168 2243223313561665505 6729669940684996515 1742265748345437930 5226797245036313792 15680391735108941376 10147687057907720897 11996317100013611075 17542207226331281610 15733133531574741600 10305912447305121568 12470993268205813089 519491657198336035 1558474971595008106 4675424914785024318 14026274744355072955 5185336085646115635 15556008256938346905 9774536623395937484 10876865796478260836 14183853315725230893 5658071799756589449 16974215399269768347 14029158050390201810 5193986003751502198 15581958011254506595 9852385886344416553 11110413585323698044 14884496682261542518 7760001899365524322 4833261624387021351 14499784873161064053 6605866472064088928 1370855342482715170 4112566027448145510 12337698082344436531 119606099614206361 358818298842619084 1076454896527857252 3229364689583571757 9688094068750715273 10617538132542594203 13405870323918230994 3324122824335589750 9972368473006769251 11470361345310756139 15964339962222716801 10999531739249047172 14551851144037589900 6762065284693666469 1839451780371447791 5518355341114343374 16555066023343030124 12771709922609987140 1421641620410858189 4264924861232574567 12794774583697723702 1490835603674067876 4472506811022203628 13417520433066610885 3359073151780729423 10077219455342188270 11784914292317013194 16907998803241487967 13830508262305360671 4598036639496978781 13794109918490936344 4488841608053705800 13466524824161117401 3506086325064248973 10518258975192746919 13108032851868689142 2430610408186964194 7291831224560892583 3428749599973126133 10286248799919378400 12412002326048583586 342518830726647526 1027556492179942579 3082669476539827737 9248008429619483212 9297281215148898022 9445099571737142450 9888554641501875735 11218919850796075589 15210015478678675152 8736558288616922224 7762930792141215057 4842048302714093557 14526144908142280671 6684946577007738782 1608095657313664730 4824286971940994191 14472860915822982575 6525094600049844493 1128539726439981864 3385619179319945592 10156857537959836777 12023828540169958715 17624741546800324530 15980736492981870360 11048721331526507848 14699419920869971929 7204771615190812555 3167570771862886050 9502712315588658152 10061392873056422840 11737434545459716905 16765559562669599099 13403190540589694066 3316083474349978966 9948250423049936899 11398007195440259083 15747277512611225633 10348344390414573668 12598289097534169388 901379145183404933 2704137435550214801 8112412306650644403 5890492846242381594 17671478538727144782 16120947468762331115 11469354258867890113 15961318702894118724 10990467961263252942 14524659810080207210 6680491282821518399 1594729774755003581 4784189324265010744 14352567972795032234 6164215770965993470 45903239188428795 137709717565286385 413129152695859156 1239387458087577468 3718162374262732405 11154487122788197217 15016717294655040035 8156663736546016874 6023247135928499006 18069741407785497019 17315736075937387827 15053720080393060249 8267672093760077516 6356272207570680932 622072549002491181 1866217647007473543 5598652941022420630 16795958823067261892 13494388321782682444 3589676817928944101 10769030453786832303 13860347287650945294 4687553715533732652 14062661146601197956 5294495292384490637 15883485877153471911 10756969484041312502 13824164378414385890 4579004987824054439 13737014963472163319 4317556742997386725 12952670228992160176 1964522539557377296 5893567618672131889 17680702856016395669 16148620420630083775 11552373114471148094 16210375269703892666 11737637661692574767 16766168911368172685 13405018586685414824 3321567612637141242 9964702837911423726 11447364440024719563 15895349246364607073 10792559591674717988 13930934701314602350 4899315956524703818 14697947869574111455 7200355461303231133 3154322310200141784 9462966930600425352 9942156718091724441 11379726080565621709 15692434167987313511 10183814356542837302 12104698995918960290 17867352914047329255 16708570594722884535 13232223636749550373 2803182762829547888 8409548288488643664 6781900791756379377 1898958301559586515 5696874904678759546 17090624714036278640 14378385994689732688 6241669836650094833 278265436240732883 834796308722198650 2504388926166595952 7513166778499787856 4092756261789811953 12278268785369435859 18388062282398755962 18270698699777164654 17918607951912390731 16862335708318068963 13693518977535103657 4187068785186207740 12561206355558623220 790130919256766429 2370392757770299289 7111178273310897867 2886790746223141986 8660372238669425958 7534372642298726259 4156373853186627161 12469121559559881484 513876531260541222 1541629593781623666 4624888781344870999 13874666344034612997 4730510884684735760 14191532654054207282 5681109814743518614 17043329444230555843 14236500185272564297 5816012408398589660 17448037225195768980 15450623528168203709 9458382437085507897 9928403237546972075 11338465638931364610 15568652843084542214 9812470381834523411 10990667071794018619 14525257141672504241 6682283277598409492 1600105759085676860 4800317277257030581 14400951831771091743 6309367347894171998 481357969972964380 1444073909918893140 4332221729756679421 12996665189270038263 2096507420391011558 6289522261173034676 421822709809552412 1265468129428657237 3796404388285971711 11389213164857915134 15720895420864193786 10269198115173478127 12360850271810882767 189062668013545069 567188004040635208 1701564012121905624 5104692036365716873 15314076109097150621 9048740179872348631 8699476465907494278 7651685324012931218 4508311898329242039 13524935694987726117 3681318937544075120 11043956812632225362 14685126364187124470 7161890945142270179 3038928761717258921 9116786285151776764 8903614781745778678 8264100271527784418 6345556740873801639 589926148911853301 1769778446735559904 5309335340206679712 15928006020620039137 10890529914441014181 14224845669613490927 5781048861421369550 17343146584264108650 15135951605373222719 8514366668700564927 7096355932392143165 2842323723466877880 8526971170400633640 7134169437492349305 2955764238767496299 8867292716302488898 8155134075197915080 6018658151884193624 18055974455652580873 17274435219538639387 14929817511196814930 7895964386171341560 5241149084804473064 15723447254413419193 10276853615821154347 12383816773753911426 257962173842631046 773886521527893139 2321659564583679419 6964978693751038257 2448192007543563156 7344576022630689468 3586983994182516789 10760951982547550369 13836111873933099491 4614847474380195242 13844542423140585726 4640139122002653947 13920417366007961841 4867763950604782292 14603291851814346878 6916387408023937402 2302418150362260591 6907254451086781773 2275019279550793704 6825057838652381114 2028429442247591726 6085288326742775179 18255864980228325537 17874106793265873380 16728832232378516908 13293008549716447493 2985537501730239249 8956612505190717747 8423093441862601626 6822536251878253262 2020864681925208171 6062594045775624515 18187782137326873545 17669858264561517404 16116086646265448980 11454771791377243709 15917571300422179511 10859225753847435302 14130933187832754292 5499311416079159644 16497934248237478933 12600314597293333567 907455644460897470 2722366933382692412 8167100800148077236 6054558326734680093 18163674980204040279 17597536793193017606 15899122232159949586 10803878549060745527 13964891573472684967 5001186572998951669 15003559718996855008 8117191009571461792 5904828955004833761 17714486865014501285 16249972447624400623 11856429195454098638 17122543512652744298 14474142390539129663 6528939024198285757 1140072998885305656 3420218996655916970 10260656989967750910 12335226896193701115 112192541162000113 336577623486000340 1009732870458001022 3029198611374003066 9087595834122009199 8816043428656475981 8001386212259876328 5557414563070077368 16672243689210232105 13123242920211593085 2476240613215676023 7428721839647028070 3839421445231532594 11518264335694597783 16108048933374241735 11430658652703621973 15845231884401314304 10642207505784839680 13479878443644967425 3546147183515799043 10638441550547397130 13468580577932639776 3512253586378816096 10536760759136448289 13163538203699793251 2597126463680276522 7791379391040829568 4927394099412937088 14782182298238811265 7453058747297330563 3912432168182440074 11737296504547320222 16765145439932409051 13401948172378123923 3312356369715268537 9937069109145805612 11364463253727865220 15646645687474044045 10046448915003028905 11692602671299535099 16631063940189053682 12999703673148057814 2105622872025070211 6316868616075210633 503861774516080284 1511585323548240854 4534755970644722562 13604267911934167687 3919315588383399829 11757946765150199488 16827096221741046850 13587800517804037318 3869913405993008723 11609740217979026169 16382476580227526892 12253941593263477444 18315080706080880717 18051753970823538921 17261773765051513531 14891833147735437362 7782011295787208854 4899289813652074947 14697869440956224843 7200120175449571297 3153616452639162276 9460849357917486828 9935804000042908869 11360667926419174991 15635259705547973358 10012290969224816844 11590128833964898916 16323642428185145133 12077439137136332167 17785573337699444886 16463231865679231428 12496207449618591052 595134201436669925 1785402604310009775 5356207812930029326 16068623438790087978 11312382168951160703 15490402433143930495 9577719152012688253 10286413382328513144 12412496073275987816 344000072408860217 1032000217226580653 3096000651679741959 9288001955039225878 9417261791408126018 9805041300514826439 10968379827834927701 14458395409795231488 6481698081966591234 998350172190222086 2995050516570666259 8985151549711998777 8508710575426444716 7079387652569782534 2791418883999795986 8374256651999387959 6676025882288612261 1581333573156285168 4744000719468855504 14232002158406566513 5802518327800596309 17407554983401788927 15329176802786263550 9094042260939687418 8835382709109510639 8059404053618980303 5731468087147389293 17194404261442167880 14689724636907400408 7175685763303097993 3080313216199742363 9240939648599227090 9276074872088129656 9381480542554837352 9697697553954960441 10646348588155329707 13492301690756437506 3583416924850209288 10750250774550627864 13804008249942331977 4518536602407892699 13555609807223678098 3773341274251931062 11320023822755793187 15513327394557827947 9646494036254380609 10492738035053590212 13031470031451219020 2200921946934553829 6602765840803661489 1361553448701432851 4084660346104298554 12253981038312895662 18315199041229135371 18052108976268302881 17262838781385805412 14895028196738313006 7791596442795835786 4928045254677955743 14784135764033867229 7458919144682498456 3930013360337943754 11790040081013831262 16923376169331942171 13876640360576723281 4736432934311066612 14209298802933199836 5734408261380496277 17203224784141488833 14716186205005363267 7255070467596986570 3318467329081408094 9955401987244224283 11419461888023121235 15811641590359812089 10541436623660333036 13177565797271447492 2639209244395239245 7917627733185717735 5306139125847601590 15918417377542804772 10861763985209311084 14138547881918381637 5522155498336041679 16566466495008125038 12805911337605271884 1524245865396712420 4572737596190137261 13718212788570411783 4261150218292132118 12783450654876396354 1456863817210085831 4370591451630257495 13111774354890772485 2441834917253214224 7325504751759642672 3529770181569376401 10589310544708129205 13321187560414835999 3070074533825404766 9210223601476214298 9183926730719091279 9105036118447722221 8868364281633615048 8158348771191293530 6028302239864328974 18084906719592986923 17361232011359857537 15190207886660469380 8677135512562304910 7584662463977363114 4307243318222537727 12921729954667613181 1871701716583736312 5615105149751208936 16845315449253626809 13642458200341777197 4033886453606228359 12101659360818685078 17858234008746503618 16681213878820407623 13150153489042119639 2556972319707255685 7670916959121767056 4566006803655749552 13698020410967248657 4200573085482642739 12601719256447928218 911669621924681424 2735008865774044272 8205026597322132817 6168335718256846835 58263081060988890 174789243182966672 524367729548900016 1573103188646700049 4719309565940100147 14157928697820300442 5580297946041798094 16740893838125394283 13329193366957079619 3094091953452135625 9282275860356406876 9400083507359669012 9753506448369455421 10813775271398814649 13994581740486892331 5090257074041573762 15270771222124721286 8918825518955060627 8309732483155630265 6482453375757339180 1000616053562465926 3001848160687397778 9005544482062193335 8569889372477028389 7262924043721533552 3342028057455049042 10026084172365147126 11631508443385889763 16447781256448117673 12449855621925249788 456078718356646132 1368236155069938397 4104708465209815193 12314125395629445579 48888039469233506 146664118407700518 439992355223101555 1319977065669304667 3959931197007914001 11879793591023742004 17192636699361674396 14684421950665919957 7159777704578656639 3032589040026418302 9097767120079254908 8846557286528213108 8092927785875087709 5832039283915711511 17496117851747134534 15594865407822300372 9891108076047797884 11226580154433842037 15232996389591974495 8805501021356820254 7969758990360909146 5462532897373175823 16387598692119527471 12269307928939479181 18361179713108885928 18190050991907554552 17676664828303560425 16136506337491578045 11516030865055630903 16101348521457341094 11410557416952920050 15784928177149208535 10461296384028522373 12937145078376015504 1917947087708943282 5753841263126829846 17261523789380489539 14891083220722365385 7779761514747992924 4892540470534427158 14677621411603281474 7139376087390741191 2971384188462671957 8914152565388015872 8295713622454496000 6440396793653936385 874446307252257541 2623338921756772623 7870016765270317870 5163306222101401994 15489918666304205983 9576267851493514719 10282059480770992541 12399434368603426008 304814958391174792 914444875173524377 2743334625520573131 8230003876561719394 6243267555975606568 283058594217268088 849175782651804265 2547527347955412795 7642582043866238386 4481002057889163544 13443006173667490632 3435530373583368665 10306591120750105995 12473029288540766370 525599718203195878 1576799154609587635 4730397463828762907 14191192391486288721 5680089027039762932 17040267081119288796 14227313095938763157 5788451140397186241 17365353421191558723 15202572116155572938 8714228201047615582 7695940529433295131 4641077514590333777 13923232543771001332 4876209483893900766 14628628451681702298 6992397207626003663 2530447549168459373 7591342647505378120 4327283868806582746 12981851606419748238 2052066671840141483 6156200015520424449 21855972851721732 65567918555165196 196703755665495589 590111266996486769 1770333800989460307 5311001402968380922 15933004208905142766 10905524479296325067 14269829364179423587 5915999945119167529 17747999835357502588 16350511358653404532 12158045928541110365 18027393711913779479 17188692988322235206 14672590817547602388 7124284305223703932 2926108841961560181 8778326525884680543 7888235503944490014 5217962438123918428 15653887314371755284 10068173795696162621 11757777313378936247 16826587866427257126 13586275451862668146 3865338208168901207 11596014624506703623 16341299799810559253 12130411252012574528 17944489682328171968 16939980899565412673 13926454551277134789 4885875506412301135 14657626519236903406 7079391410291606986 2791430157165269343 8374290471495808029 6676127340777872472 1581637948624065802 4744913845872197406 14234741537616592219 5810736465430673425 17432209396292020276 15403140041456957598 9315931976951769562 9501051857145757071 10056411497727719597 11722490419473607176 16720727184711269912 13268693406714706505 2912592072725016285 8737776218175048855 7766584580815594950 4853009668737233234 14559029006211699703 6783598871215995879 1904052539938436021 5712157619815308064 17136472859445924192 14515930430918669345 6654303145336904803 1516165362301162794 4548496086903488384 13645488260710465152 4042976634712292225 12128929904136876675 17940045638701078410 16926648768684132000 13886458158633292768 4765886328480775073 14297658985442325219 5999488808907872426 17998466426723617278 17101911132751748603 14412245250836142579 6343247605089324505 582998741558421900 1748996224675265700 5246988674025797101 15740966022077391305 10329409918813070683 12541485682729660434 730968900769878070 2192906702309634211 6578720106928902633 1289416247077156284 3868248741231468854 11604746223694406562 16367494597373668071 12208995644701900981 18180242860396151328 17647240433769350754 16048233153888949030 11251211314247743859 15306889869033679961 9027181459681936652 8634800305336258340 7457656842299223405 3926226453188118601 11778679359564355803 16889294004983515794 13774393867531444150 4429693455175229219 13289080365525687659 2973752949157959745 8921258847473879236 8317032468712086092 6504353332426706661 1066315923570568367 3198947770711705102 9596843312135115308 10343785862695794308 12584613514377831309 860352395714390695 2581057187143172086 7743171561429516260 4782770610578997164 14348311831736991493 6151447347791871247 7597969666062126 22793908998186378 68381726994559135 205145180983677407 615435542951032221 1846306628853096664 5538919886559289992 16616759659677869977 12956790831614506701 1976884347424416871 5930653042273250614 17791959126819751842 16482389233040152295 12553679551701353653 767550507684957728 2302651523054873186 6907954569164619558 2277119633784307059 6831358901352921177 2047332630349211916 6141997891047635750 18425993673142907250 18384492872009618519 18259990468609752325 17886483258410153744 16765961627811358000 13404396736014970769 3319702060625809077 9959106181877427231 11430574471922730078 15844979342058638618 10641449878756812623 13477605562560886255 3539328540263555533 10617985620790666600 13407212788662448184 3328150218568241321 9984450655704723963 11506607893404620274 16073079606504309208 11325750672093824392 15530507942571921561 9698035680296661451 10647362967180432738 13495344827831746600 3592546336076136568 10777639008228409705 13886172950975677499 4765030705507929266 14295092116523787798 5991788202152260163 17975364606456780491 17032605671951238241 14204328868434611492 5719498457884731244 17158495373654193733 14581997973543477969 6852505773211330675 2110773245924440410 6332319737773321230 550215139610412075 1650645418831236225 4951936256493708676 14855808769481126030 7673938161024274858 4575070409363272959 13725211228089818877 4282145536850353400 12846436610551060202 1645821684234077374 4937465052702232123 14812395158106696369 7543697326900985876 4184347906993406012 12553043720980218037 765643015521550881 2296929046564652643 6890787139693957930 2225617345372322174 6676852036116966523 1583812034641347955 4751436103924043865 14254308311772131596 5869436787897291556 17608310363691874669 15931442943656520775 10900840683550459094 14255777976941825668 5873845783406373772 17621537350219121317 15971123903238260719 11019883562295678926 14612906613177485164 6945231692113352260 2388951002630505165 7166853007891515495 3053814949964994870 9161444849894984610 9037590475975402215 8666027354216655031 7551337988940413477 4207269893111688816 12621809679335066448 971940890586096113 2915822671758288341 8747468015274865023 7795659972115043454 4940235842635578746 14820707527906736239 7568634436301105485 4259159235193764840 12777477705581294522 1438944969324780334 4316834907974341003 12950504723923023009 1958026024349965796 5874078073049897390 17622234219149692170 15973214510029973279 11026155382670816605 14631722074302898200 7001678075489591368 2558290152759222489 7674870458277667469 4577867301123450791 13733601903370352374 4307317562691953890 12921952688075861671 1872369916808481783 5617109750425445349 16851329251276336048"
           , "18234285543446315634"
           , "520.1409432854798"
           , "1599"
           , " 0 1 0 1 2 _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _"
           , "5457639432737838277"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374 375 376 377 378 379 380 381 382 383 384 385 386 387 388 389 390 391 392 393 394 395 396 397 398 399 400 401 402 403 404 405 406 407 408 409 410 411 412 413 414 415 416 417 418 419 420 421 422 423 424 425 426 427 428 429 430 431 432 433 434 435 436 437 438 439 440 441 442 443 444 445 446 447 448 449 450 451 452 453 454 455 456 457 458 459 460 461 462 463 464 465 466 467 468 469 470 471 472 473 474 475 476 477 478 479 480 481 482 483 484 485 486 487 488 489 490 491 492 493 494 495 496 497 498 499 500 501 502 503 504 505 506 507 508 509 510 511 512 513 514 515 516 517 518 519 520 521 522 523 524 525 526 527 528 529 530 531 532 533 534 535 536 537 538 539 540 541 542 543 544 545 546 547 548 549 550 551 552 553 554 555 556 557 558 559 560 561 562 563 564 565 566 567 568 569 570 571 572 573 574 575 576 577 578 579 580 581 582 583 584 585 586 587 588 589 590 591 592 593 594 595 596 597 598 599 600 601 602 603 604 605 606 607 608 609 610 611 612 613 614 615 616 617 618 619 620 621 622 623 624 625 626 627 628 629 630 631 632 633 634 635 636 637 638 639 640 641 642 643 644 645 646 647 648 649 650 651 652 653 654 655 656 657 658 659 660 661 662 663 664 665 666 667 668 669 670 671 672 673 674 675 676 677 678 679 680 681 682 683 684 685 686 687 688 689 690 691 692 693 694 695 696 697 698 699 700 701 702 703 704 705 706 707 708 709 710 711 712 713 714 715 716 717 718 719 720 721 722 723 724 725 726 727 728 729 730 731 732 733 734 735 736 737 738 739 740 741 742 743 744 745 746 747 748 749 750 751 752 753 754 755 756 757 758 759 760 761 762 763 764 765 766 767 768 769 770 771 772 773 774 775 776 777 778 779 780 781 782 783 784 785 786 787 788 789 790 791 792 793 794 795 796 797 798 799 800 801 802 803 804 805 806 807 808 809 810 811 812 813 814 815 816 817 818 819 820 821 822 823 824 825 826 827 828 829 830 831 832 833 834 835 836 837 838 839 840 841 842 843 844 845 846 847 848 849 850 851 852 853 854 855 856 857 858 859 860 861 862 863 864 865 866 867 868 869 870 871 872 873 874 875 876 877 878 879 880 881 882 883 884 885 886 887 888 889 890 891 892 893 894 895 896 897 898 899 900 901 902 903 904 905 906 907 908 909 910 911 912 913 914 915 916 917 918 919 920 921 922 923 924 925 926 927 928 929 930 931 932 933 934 935 936 937 938 939 940 941 942 943 944 945 946 947 948 949 950 951 952 953 954 955 956 957 958 959 960 961 962 963 964 965 966 967 968 969 970 971 972 973 974 975 976 977 978 979 980 981 982 983 984 985 986 987 988 989 990 991 992 993 994 995 996 997 998 999 1000 1001 1002 1003 1004 1005 1006 1007 1008 1009 1010 1011 1012 1013 1014 1015 1016 1017 1018 1019 1020 1021 1022 1023 1024 1025 1026 1027 1028 1029 1030 1031 1032 1033 1034 1035 1036 1037 1038 1039 1040 1041 1042 1043 1044 1045 1046 1047 1048 1049 1050 1051 1052 1053 1054 1055 1056 1057 1058 1059 1060 1061 1062 1063 1064 1065 1066 1067 1068 1069 1070 1071 1072 1073 1074 1075 1076 1077 1078 1079 1080 1081 1082 1083 1084 1085 1086 1087 1088 1089 1090 1091 1092 1093 1094 1095 1096 1097 1098 1099 1100 1101 1102 1103 1104 1105 1106 1107 1108 1109 1110 1111 1112 1113 1114 1115 1116 1117 1118 1119 1120 1121 1122 1123 1124 1125 1126 1127 1128 1129 1130 1131 1132 1133 1134 1135 1136 1137 1138 1139 1140 1141 1142 1143 1144 1145 1146 1147 1148 1149 1150 1151 1152 1153 1154 1155 1156 1157 1158 1159 1160 1161 1162 1163 1164 1165 1166 1167 1168 1169 1170 1171 1172 1173 1174 1175 1176 1177 1178 1179 1180 1181 1182 1183 1184 1185 1186 1187 1188 1189 1190 1191 1192 1193 1194 1195 1196 1197 1198 1199 1200 1201 1202 1203 1204 1205 1206 1207 1208 1209 1210 1211 1212 1213 1214 1215 1216 1217 1218 1219 1220 1221 1222 1223 1224 1225 1226 1227 1228 1229 1230 1231 1232 1233 1234 1235 1236 1237 1238 1239 1240 1241 1242 1243 1244 1245 1246 1247 1248 1249 1250 1251 1252 1253 1254 1255 1256 1257 1258 1259 1260 1261 1262 1263 1264 1265 1266 1267 1268 1269 1270 1271 1272 1273 1274 1275 1276 1277 1278 1279 1280 1281 1282 1283 1284 1285 1286 1287 1288 1289 1290 1291 1292 1293 1294 1295 1296 1297 1298 1299 1300 1301 1302 1303 1304 1305 1306 1307 1308 1309 1310 1311 1312 1313 1314 1315 1316 1317 1318 1319 1320 1321 1322 1323 1324 1325 1326 1327 1328 1329 1330 1331 1332 1333 1334 1335 1336 1337 1338 1339 1340 1341 1342 1343 1344 1345 1346 1347 1348 1349 1350 1351 1352 1353 1354 1355 1356 1357 1358 1359 1360 1361 1362 1363 1364 1365 1366 1367 1368 1369 1370 1371 1372 1373 1374 1375 1376 1377 1378 1379 1380 1381 1382 1383 1384 1385 1386 1387 1388 1389 1390 1391 1392 1393 1394 1395 1396 1397 1398 1399 1400 1401 1402 1403 1404 1405 1406 1407 1408 1409 1410 1411 1412 1413 1414 1415 1416 1417 1418 1419 1420 1421 1422 1423 1424 1425 1426 1427 1428 1429 1430 1431 1432 1433 1434 1435 1436 1437 1438 1439 1440 1441 1442 1443 1444 1445 1446 1447 1448 1449 1450 1451 1452 1453 1454 1455 1456 1457 1458 1459 1460 1461 1462 1463 1464 1465 1466 1467 1468 1469 1470 1471 1472 1473 1474 1475 1476 1477 1478 1479 1480 1481 1482 1483 1484 1485 1486 1487 1488 1489 1490 1491 1492 1493 1494 1495 1496 1497 1498 1499 1500 1501 1502 1503 1504 1505 1506 1507 1508 1509 1510 1511 1512 1513 1514 1515 1516 1517 1518 1519 1520 1521 1522 1523 1524 1525 1526 1527 1528 1529 1530 1531 1532 1533 1534 1535 1536 1537 1538 1539 1540 1541 1542 1543 1544 1545 1546 1547 1548 1549 1550 1551 1552 1553 1554 1555 1556 1557 1558 1559 1560 1561 1562 1563 1564 1565 1566 1567 1568 1569 1570 1571 1572 1573 1574 1575 1576 1577 1578 1579 1580 1581 1582 1583 1584 1585 1586 1587 1588 1589 1590 1591 1592 1593 1594 1595 1596 1597 1598 1599 1600 1601 1602 1603 1604 1605 1606 1607 1608 1609 1610 1611 1612 1613 1614 1615 1616 1617 1618 1619 1620 1621 1622 1623 1624 1625 1626 1627 1628 1629 1630 1631 1632 1633 1634 1635 1636 1637 1638 1639 1640 1641 1642 1643 1644 1645 1646 1647 1648 1649 1650 1651 1652 1653 1654 1655 1656 1657 1658 1659 1660 1661 1662 1663 1664 1665 1666 1667 1668 1669 1670 1671 1672 1673 1674 1675 1676 1677 1678 1679 1680 1681 1682 1683 1684 1685 1686 1687 1688 1689 1690 1691 1692 1693 1694 1695 1696 1697 1698 1699 1700 1701 1702 1703 1704 1705 1706 1707 1708 1709 1710 1711 1712 1713 1714 1715 1716 1717 1718 1719 1720 1721 1722 1723 1724 1725 1726 1727 1728 1729 1730 1731 1732 1733 1734 1735 1736 1737 1738 1739 1740 1741 1742 1743 1744 1745 1746 1747 1748 1749 1750 1751 1752 1753 1754 1755 1756 1757 1758 1759 1760 1761 1762 1763 1764 1765 1766 1767 1768 1769 1770 1771 1772 1773 1774 1775 1776 1777 1778 1779 1780 1781 1782 1783 1784 1785 1786 1787 1788 1789 1790 1791 1792 1793 1794 1795 1796 1797 1798 1799 1800 1801 1802 1803 1804 1805 1806 1807 1808 1809 1810 1811 1812 1813 1814 1815 1816 1817 1818 1819 1820 1821 1822 1823 1824 1825 1826 1827 1828 1829 1830 1831 1832 1833 1834 1835 1836 1837 1838 1839 1840 1841 1842 1843 1844 1845 1846 1847 1848 1849 1850 1851 1852 1853 1854 1855 1856 1857 1858 1859 1860 1861 1862 1863 1864 1865 1866 1867 1868 1869 1870 1871 1872 1873 1874 1875 1876 1877 1878 1879 1880 1881 1882 1883 1884 1885 1886 1887 1888 1889 1890 1891 1892 1893 1894 1895 1896 1897 1898 1899 1900 1901 1902 1903 1904 1905 1906 1907 1908 1909 1910 1911 1912 1913 1914 1915 1916 1917 1918 1919 1920 1921 1922 1923 1924 1925 1926 1927 1928 1929 1930 1931 1932 1933 1934 1935 1936 1937 1938 1939 1940 1941 1942 1943 1944 1945 1946 1947 1948 1949 1950 1951 1952 1953 1954 1955 1956 1957 1958 1959 1960 1961 1962 1963 1964 1965 1966 1967 1968 1969 1970 1971 1972 1973 1974 1975 1976 1977 1978 1979 1980 1981 1982 1983 1984 1985 1986 1987 1988 1989 1990 1991 1992 1993 1994 1995 1996 1997 1998 1999 2000 2001 2002 2003 2004 2005 2006 2007 2008 2009 2010 2011 2012 2013 2014 2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 2025 2026 2027 2028 2029 2030 2031 2032 2033 2034 2035 2036 2037 2038 2039 2040 2041 2042 2043 2044 2045 2046 2047 2048 2049 2050 2051 2052 2053 2054 2055 2056 2057 2058 2059 2060 2061 2062 2063 2064 2065 2066 2067 2068 2069 2070 2071 2072 2073 2074 2075 2076 2077 2078 2079 2080 2081 2082 2083 2084 2085 2086 2087 2088 2089 2090 2091 2092 2093 2094 2095 2096 2097 2098 2099 2100 2101 2102 2103 2104 2105 2106 2107 2108 2109 2110 2111 2112 2113 2114 2115 2116 2117 2118 2119 2120 2121 2122 2123 2124 2125 2126 2127 2128 2129 2130 2131 2132 2133 2134 2135 2136 2137 2138 2139 2140 2141 2142 2143 2144 2145 2146 2147 2148 2149 2150 2151 2152 2153 2154 2155 2156 2157 2158 2159 2160 2161 2162 2163 2164 2165 2166 2167 2168 2169 2170 2171 2172 2173 2174 2175 2176 2177 2178 2179 2180 2181 2182 2183 2184 2185 2186 2187 2188 2189 2190 2191 2192 2193 2194 2195 2196 2197 2198 2199 2200 2201 2202 2203 2204 2205 2206 2207 2208 2209 2210 2211 2212 2213 2214 2215 2216 2217 2218 2219 2220 2221 2222 2223 2224 2225 2226 2227 2228 2229 2230 2231 2232 2233 2234 2235 2236 2237 2238 2239 2240 2241 2242 2243 2244 2245 2246 2247 2248 2249 2250 2251 2252 2253 2254 2255 2256 2257 2258 2259 2260 2261 2262 2263 2264 2265 2266 2267 2268 2269 2270 2271 2272 2273 2274 2275 2276 2277 2278 2279 2280 2281 2282 2283 2284 2285 2286 2287 2288 2289 2290 2291 2292 2293 2294 2295 2296 2297 2298 2299 2300 2301 2302 2303 2304 2305 2306 2307 2308 2309 2310 2311 2312 2313 2314 2315 2316 2317 2318 2319 2320 2321 2322 2323 2324 2325 2326 2327 2328 2329 2330 2331 2332 2333 2334 2335 2336 2337 2338 2339 2340 2341 2342 2343 2344 2345 2346 2347 2348 2349 2350 2351 2352 2353 2354 2355 2356 2357 2358 2359 2360 2361 2362 2363 2364 2365 2366 2367 2368 2369 2370 2371 2372 2373 2374 2375 2376 2377 2378 2379 2380 2381 2382 2383 2384 2385 2386 2387 2388 2389 2390 2391 2392 2393 2394 2395 2396 2397 2398 2399 2400 2401 2402 2403 2404 2405 2406 2407 2408 2409 2410 2411 2412 2413 2414 2415 2416 2417 2418 2419 2420 2421 2422 2423 2424 2425 2426 2427 2428 2429 2430 2431 2432 2433 2434 2435 2436 2437 2438 2439 2440 2441 2442 2443 2444 2445 2446 2447 2448 2449 2450 2451 2452 2453 2454 2455 2456 2457 2458 2459 2460 2461 2462 2463 2464 2465 2466 2467 2468 2469 2470 2471 2472 2473 2474 2475 2476 2477 2478 2479 2480 2481 2482 2483 2484 2485 2486 2487 2488 2489 2490 2491 2492 2493 2494 2495 2496 2497 2498 2499 2500 2501 2502 2503 2504 2505 2506 2507 2508 2509 2510 2511 2512 2513 2514 2515 2516 2517 2518 2519 2520 2521 2522 2523 2524 2525 2526 2527 2528 2529 2530 2531 2532 2533 2534 2535 2536 2537 2538 2539 2540 2541 2542 2543 2544 2545 2546 2547 2548 2549 2550 2551 2552 2553 2554 2555 2556 2557 2558 2559 2560 2561 2562 2563 2564 2565 2566 2567 2568 2569 2570 2571 2572 2573 2574 2575 2576 2577 2578 2579 2580 2581 2582 2583 2584 2585 2586 2587 2588 2589 2590 2591 2592 2593 2594 2595 2596 2597 2598 2599 2600 2601 2602 2603 2604 2605 2606 2607 2608 2609 2610 2611 2612 2613 2614 2615 2616 2617 2618 2619 2620 2621 2622 2623 2624 2625 2626 2627 2628 2629 2630 2631 2632 2633 2634 2635 2636 2637 2638 2639 2640 2641 2642 2643 2644 2645 2646 2647 2648 2649 2650 2651 2652 2653 2654 2655 2656 2657 2658 2659 2660 2661 2662 2663 2664 2665 2666 2667 2668 2669 2670 2671 2672 2673 2674 2675 2676 2677 2678 2679 2680 2681 2682 2683 2684 2685 2686 2687 2688 2689 2690 2691 2692 2693 2694 2695 2696 2697 2698 2699 2700 2701 2702 2703 2704 2705 2706 2707 2708 2709 2710 2711 2712 2713 2714 2715 2716 2717 2718 2719 2720 2721 2722 2723 2724 2725 2726 2727 2728 2729 2730 2731 2732 2733 2734 2735 2736 2737 2738 2739 2740 2741 2742 2743 2744 2745 2746 2747 2748 2749 2750 2751 2752 2753 2754 2755 2756 2757 2758 2759 2760 2761 2762 2763 2764 2765 2766 2767 2768 2769 2770 2771 2772 2773 2774 2775 2776 2777 2778 2779 2780 2781 2782 2783 2784 2785 2786 2787 2788 2789 2790 2791 2792 2793 2794 2795 2796 2797 2798 2799 2800 2801 2802 2803 2804 2805 2806 2807 2808 2809 2810 2811 2812 2813 2814 2815 2816 2817 2818 2819 2820 2821 2822 2823 2824 2825 2826 2827 2828 2829 2830 2831 2832 2833 2834 2835 2836 2837 2838 2839 2840 2841 2842 2843 2844 2845 2846 2847 2848 2849 2850 2851 2852 2853 2854 2855 2856 2857 2858 2859 2860 2861 2862 2863 2864 2865 2866 2867 2868 2869 2870 2871 2872 2873 2874 2875 2876 2877 2878 2879 2880 2881 2882 2883 2884 2885 2886 2887 2888 2889 2890 2891 2892 2893 2894 2895 2896 2897 2898 2899 2900 2901 2902 2903 2904 2905 2906 2907 2908 2909 2910 2911 2912 2913 2914 2915 2916 2917 2918 2919 2920 2921 2922 2923 2924 2925 2926 2927 2928 2929 2930 2931 2932 2933 2934 2935 2936 2937 2938 2939 2940 2941 2942 2943 2944 2945 2946 2947 2948 2949 2950 2951 2952 2953 2954 2955 2956 2957 2958 2959 2960 2961 2962 2963 2964 2965 2966 2967 2968 2969 2970 2971 2972 2973 2974 2975 2976 2977 2978 2979 2980 2981 2982 2983 2984 2985 2986 2987 2988 2989 2990 2991 2992 2993 2994 2995 2996 2997 2998 2999 3000 3001 3002 3003 3004 3005 3006 3007 3008 3009 3010 3011 3012 3013 3014 3015 3016 3017 3018 3019 3020 3021 3022 3023 3024 3025 3026 3027 3028 3029 3030 3031 3032 3033 3034 3035 3036 3037 3038 3039 3040 3041 3042 3043 3044 3045 3046 3047 3048 3049 3050 3051 3052 3053 3054 3055 3056 3057 3058 3059 3060 3061 3062 3063 3064 3065 3066 3067 3068 3069 3070 3071 3072 3073 3074 3075 3076 3077 3078 3079 3080 3081 3082 3083 3084 3085 3086 3087 3088 3089 3090 3091 3092 3093 3094 3095 3096 3097 3098 3099 3100 3101 3102 3103 3104 3105 3106 3107 3108 3109 3110 3111 3112 3113 3114 3115 3116 3117 3118 3119 3120 3121 3122 3123 3124 3125 3126 3127 3128 3129 3130 3131 3132 3133 3134 3135 3136 3137 3138 3139 3140 3141 3142 3143 3144 3145 3146 3147 3148 3149 3150 3151 3152 3153 3154 3155 3156 3157 3158 3159 3160 3161 3162 3163 3164 3165 3166 3167 3168 3169 3170 3171 3172 3173 3174 3175 3176 3177 3178 3179 3180 3181 3182 3183 3184 3185 3186 3187 3188 3189 3190 3191 3192 3193 3194 3195 3196 3197 3198 3199 3200 3201 3202 3203 3204 3205 3206 3207 3208 3209 3210 3211 3212 3213 3214 3215 3216 3217 3218 3219 3220 3221 3222 3223 3224 3225 3226 3227 3228 3229 3230 3231 3232 3233 3234 3235 3236 3237 3238 3239 3240 3241 3242 3243 3244 3245 3246 3247 3248 3249 3250 3251 3252 3253 3254 3255 3256 3257 3258 3259 3260 3261 3262 3263 3264 3265 3266 3267 3268 3269 3270 3271 3272 3273 3274 3275 3276 3277 3278 3279 3280 3281 3282 3283 3284 3285 3286 3287 3288 3289 3290 3291 3292 3293 3294 3295 3296 3297 3298 3299 3300 3301 3302 3303 3304 3305 3306 3307 3308 3309 3310 3311 3312 3313 3314 3315 3316 3317 3318 3319 3320 3321 3322 3323 3324 3325 3326 3327 3328 3329 3330 3331 3332 3333 3334 3335 3336 3337 3338 3339 3340 3341 3342 3343 3344 3345 3346 3347 3348 3349 3350 3351 3352 3353 3354 3355 3356 3357 3358 3359 3360 3361 3362 3363 3364 3365 3366 3367 3368 3369 3370 3371 3372 3373 3374 3375 3376 3377 3378 3379 3380 3381 3382 3383 3384 3385 3386 3387 3388 3389 3390 3391 3392 3393 3394 3395 3396 3397 3398 3399 3400 3401 3402 3403 3404 3405 3406 3407 3408 3409 3410 3411 3412 3413 3414 3415 3416 3417 3418 3419 3420 3421 3422 3423 3424 3425 3426 3427 3428 3429 3430 3431 3432 3433 3434 3435 3436 3437 3438 3439 3440 3441 3442 3443 3444 3445 3446 3447 3448 3449 3450 3451 3452 3453 3454 3455 3456 3457 3458 3459 3460 3461 3462 3463 3464 3465 3466 3467 3468 3469 3470 3471 3472 3473 3474 3475 3476 3477 3478 3479 3480 3481 3482 3483 3484 3485 3486 3487 3488 3489 3490 3491 3492 3493 3494 3495 3496 3497 3498 3499 3500 3501 3502 3503 3504 3505 3506 3507 3508 3509 3510 3511 3512 3513 3514 3515 3516 3517 3518 3519 3520 3521 3522 3523 3524 3525 3526 3527 3528 3529 3530 3531 3532 3533 3534 3535 3536 3537 3538 3539 3540 3541 3542 3543 3544 3545 3546 3547 3548 3549 3550 3551 3552 3553 3554 3555 3556 3557 3558 3559 3560 3561 3562 3563 3564 3565 3566 3567 3568 3569 3570 3571 3572 3573 3574 3575 3576 3577 3578 3579 3580 3581 3582 3583 3584 3585 3586 3587 3588 3589 3590 3591 3592 3593 3594 3595 3596 3597 3598 3599 3600 3601 3602 3603 3604 3605 3606 3607 3608 3609 3610 3611 3612 3613 3614 3615 3616 3617 3618 3619 3620 3621 3622 3623 3624 3625 3626 3627 3628 3629 3630 3631 3632 3633 3634 3635 3636 3637 3638 3639 3640 3641 3642 3643 3644 3645 3646 3647 3648 3649 3650 3651 3652 3653 3654 3655 3656 3657 3658 3659 3660 3661 3662 3663 3664 3665 3666 3667 3668 3669 3670 3671 3672 3673 3674 3675 3676 3677 3678 3679 3680 3681 3682 3683 3684 3685 3686 3687 3688 3689 3690 3691 3692 3693 3694 3695 3696 3697 3698 3699 3700 3701 3702 3703 3704 3705 3706 3707 3708 3709 3710 3711 3712 3713 3714 3715 3716 3717 3718 3719 3720 3721 3722 3723 3724 3725 3726 3727 3728 3729 3730 3731 3732 3733 3734 3735 3736 3737 3738 3739 3740 3741 3742 3743 3744 3745 3746 3747 3748 3749 3750 3751 3752 3753 3754 3755 3756 3757 3758 3759 3760 3761 3762 3763 3764 3765 3766 3767 3768 3769 3770 3771 3772 3773 3774 3775 3776 3777 3778 3779 3780 3781 3782 3783 3784 3785 3786 3787 3788 3789 3790 3791 3792 3793 3794 3795 3796 3797 3798 3799 3800 3801 3802 3803 3804 3805 3806 3807 3808 3809 3810 3811 3812 3813 3814 3815 3816 3817 3818 3819 3820 3821 3822 3823 3824 3825 3826 3827 3828 3829 3830 3831 3832 3833 3834 3835 3836 3837 3838 3839 3840 3841 3842 3843 3844 3845 3846 3847 3848 3849 3850 3851 3852 3853 3854 3855 3856 3857 3858 3859 3860 3861 3862 3863 3864 3865 3866 3867 3868 3869 3870 3871 3872 3873 3874 3875 3876 3877 3878 3879 3880 3881 3882 3883 3884 3885 3886 3887 3888 3889 3890 3891 3892 3893 3894 3895 3896 3897 3898 3899 3900 3901 3902 3903 3904 3905 3906 3907 3908 3909 3910 3911 3912 3913 3914 3915 3916 3917 3918 3919 3920 3921 3922 3923 3924 3925 3926 3927 3928 3929 3930 3931 3932 3933 3934 3935 3936 3937 3938 3939 3940 3941 3942 3943 3944 3945 3946 3947 3948 3949 3950 3951 3952 3953 3954 3955 3956 3957 3958 3959 3960 3961 3962 3963 3964 3965 3966 3967 3968 3969 3970 3971 3972 3973 3974 3975 3976 3977 3978 3979 3980 3981 3982 3983 3984 3985 3986 3987 3988 3989 3990 3991 3992 3993 3994 3995 3996 3997 3998 3999 4000 4001 4002 4003 4004 4005 4006 4007 4008 4009 4010 4011 4012 4013 4014 4015 4016 4017 4018 4019 4020 4021 4022 4023 4024 4025 4026 4027 4028 4029 4030 4031 4032 4033 4034 4035 4036 4037 4038 4039 4040 4041 4042 4043 4044 4045 4046 4047 4048 4049 4050 4051 4052 4053 4054 4055 4056 4057 4058 4059 4060 4061 4062 4063 4064 4065 4066 4067 4068 4069 4070 4071 4072 4073 4074 4075 4076 4077 4078 4079 4080 4081 4082 4083 4084 4085 4086 4087 4088 4089 4090 4091 4092 4093 4094 4095 4096 4097 4098 4099 4100 4101 4102 4103 4104 4105 4106 4107 4108 4109 4110 4111 4112 4113 4114 4115 4116 4117 4118 4119 4120 4121 4122 4123 4124 4125 4126 4127 4128 4129 4130 4131 4132 4133 4134 4135 4136 4137 4138 4139 4140 4141 4142 4143 4144 4145 4146 4147 4148 4149 4150 4151 4152 4153 4154 4155 4156 4157 4158 4159 4160 4161 4162 4163 4164 4165 4166 4167 4168 4169 4170 4171 4172 4173 4174 4175 4176 4177 4178 4179 4180 4181 4182 4183 4184 4185 4186 4187 4188 4189 4190 4191 4192 4193 4194 4195 4196 4197 4198 4199 4200 4201 4202 4203 4204 4205 4206 4207 4208 4209 4210 4211 4212 4213 4214 4215 4216 4217 4218 4219 4220 4221 4222 4223 4224 4225 4226 4227 4228 4229 4230 4231 4232 4233 4234 4235 4236 4237 4238 4239 4240 4241 4242 4243 4244 4245 4246 4247 4248 4249 4250 4251 4252 4253 4254 4255 4256 4257 4258 4259 4260 4261 4262 4263 4264 4265 4266 4267 4268 4269 4270 4271 4272 4273 4274 4275 4276 4277 4278 4279 4280 4281 4282 4283 4284 4285 4286 4287 4288 4289 4290 4291 4292 4293 4294 4295 4296 4297 4298 4299 4300 4301 4302 4303 4304 4305 4306 4307 4308 4309 4310 4311 4312 4313 4314 4315 4316 4317 4318 4319 4320 4321 4322 4323 4324 4325 4326 4327 4328 4329 4330 4331 4332 4333 4334 4335 4336 4337 4338 4339 4340 4341 4342 4343 4344 4345 4346 4347 4348 4349 4350 4351 4352 4353 4354 4355 4356 4357 4358 4359 4360 4361 4362 4363 4364 4365 4366 4367 4368 4369 4370 4371 4372 4373 4374"
           , "1170.6666666666665"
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
      (k, t) -> (Nat.mod (i * 3 + k) 1000, s Float.* 0.999 Float.+ t)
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
    nats (builtin.Loop.scan 0 (a b -> a * 3 + b) (builtin.Loop.flatten (builtin.Loop.flatMap (x -> builtin.Loop.capture flat) (count 3)))),
    nats (builtin.Loop.flatMap (x -> builtin.Loop.flatMap (y -> builtin.Loop.expand y) (builtin.Loop.map (v -> Nat.mod v 3) x)) (count n)),
    nats (builtin.Loop.flatMap (x -> builtin.Loop.takeThrough (j -> j Universal.>= 2) builtin.Loop.nats) (count 3)),
    one pair (builtin.Loop.reduce (1, 0.5) comb pairs),
    one pair (builtin.Loop.reduce (1, 0.5) comb (builtin.Loop.filter (p -> match p with (i, s) -> i Universal.>= 2) pairs)),
    one pair (builtin.Loop.reduce (1, 0.5) comb (builtin.Loop.flatten (builtin.Loop.flatten (builtin.Loop.map (x -> (x, 1.5)) (builtin.Loop.expand (builtin.Loop.map m rows)))))),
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
           , " 0 1 3 4 14 21 43 51 154 158 168 168 199 201 208 212 639 649 675 676 758 762 774 775 2325 2326 2330 2337 2365 2373 2398 2402 7206"
           , " 0 0 1 0 0 1 0 0 1"
           , " 0 1 2 0 1 2 0 1 2"
           , "974,15.878125275132913"
           , "221,20.345253961483312"
           , "109,80.03871264630786"
           , "true"
           ]

    38 | > capturedAndTuples 0
           ⧩
           [ " 0 1 0 1 2 3 4 0 1 2 0 0 1 0 1 2 3 4 0 1 2 0 0 1 0 1 2 3 4 0 1 2 0"
           , " 0 10 0 10 20 30 40 0 10 20 0 1 11 1 11 21 31 41 1 11 21 1 2 12 2 12 22 32 42 2 12 22 2"
           , " 1 0 10 3 0 1 0 10 3 0 1 0 10 3 0"
           , " 0 1 3 4 14 21 43 51 154 158 168 168 199 201 208 212 639 649 675 676 758 762 774 775 2325 2326 2330 2337 2365 2373 2398 2402 7206"
           , ""
           , " 0 1 2 0 1 2 0 1 2"
           , "64,3.9940029995"
           , "64,3.9940029995"
           , "64,3.9940029995"
           , "false"
           ]

    39 | > capturedAndTuples 1
           ⧩
           [ " 0 1 0 1 2 3 4 0 1 2 0 0 1 0 1 2 3 4 0 1 2 0 0 1 0 1 2 3 4 0 1 2 0"
           , " 0 10 0 10 20 30 40 0 10 20 0 1 11 1 11 21 31 41 1 11 21 1 2 12 2 12 22 32 42 2 12 22 2"
           , " 1 0 10 3 0 1 0 10 3 0 1 0 10 3 0"
           , " 0 1 3 4 14 21 43 51 154 158 168 168 199 201 208 212 639 649 675 676 758 762 774 775 2325 2326 2330 2337 2365 2373 2398 2402 7206"
           , ""
           , " 0 1 2 0 1 2 0 1 2"
           , "577,4.319352320837333"
           , "580,4.985518987504"
           , "577,6.984518987504"
           , "false"
           ]

    40 | > capturedAndTuples 200
           ⧩
           [ " 0 1 0 1 2 3 4 0 1 2 0 0 1 0 1 2 3 4 0 1 2 0 0 1 0 1 2 3 4 0 1 2 0"
           , " 0 10 0 10 20 30 40 0 10 20 0 1 11 1 11 21 31 41 1 11 21 1 2 12 2 12 22 32 42 2 12 22 2"
           , " 1 0 10 3 0 1 0 10 3 0 1 0 10 3 0"
           , " 0 1 3 4 14 21 43 51 154 158 168 168 199 201 208 212 639 649 675 676 758 762 774 775 2325 2326 2330 2337 2365 2373 2398 2402 7206"
           , " 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0"
           , " 0 1 2 0 1 2 0 1 2"
           , "798,331.1879606485147"
           , "253,439.1658548161286"
           , "210,2070.242486194192"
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
    nats (builtin.Loop.scan 0 mix (builtin.Loop.zipWith pair f2 b)),
    one (builtin.Loop.reduce 3 (x y -> Nat.mod (x + y * 3) 1000) (builtin.Loop.zipWith pair (builtin.Loop.scanLeft 1 (x y -> x * 3 + y) f2) (builtin.Loop.takeThrough (x -> x Universal.>= 30) b))),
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
           , " 0 100 100000310 110000450 110000780001580 110001010002040 340002160003530 340002270003750 7961896683788082272 7961896683898082712 7962006684668083812"
           , "624"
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
           , "192"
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
           , " 0 100 100000310 110000450 110000780001580 110001010002040 340002160003530"
           , "90"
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
           , " 0 100 100000310 110000450 110000780001580 110001010002040 340002160003530 340002270003750 7961896683788082272 7961896683898082712 7962006684668083812 7962006684668083912 7282642245920777726 7282642245930777866 7282652246100778196 7282652246130778356 10214251428027648174 10214251428237648594 10214461429287649964 10214461429397650204 17302066623572587008 17302066623672587408 17302166624372588418 17302166624382588558 2693226219219780424 2693226219249780584 2693256219499780974 2693256219509781094 14246862147080231088 14246862147290231528 14247072148360232928 14247072148460233128 11912020064542252902 11912020064652253342 11912130065422254472 11912130065452254632 11232795626854948626 11232795626864948746 11232805627014949016 11232805627024949156 8116405651836661940 8116405652036662340 8116605653036663650 8116605653146663890 5204130847111600544 5204130847241601004 5204260848091602194 5204260848101602314 7235832913078694568 7235832913088694708 7235842913258695008 7235842913258695108 17236042914168696418 17236042914378696858 17236252915448698288 17236252915578698548 17450000640735586058 17450000640845586478 17450110641595587548 17450110641605587688 16770736202828281472 16770736202828281572 16770736202928281782 16770736202938281922 2927510146723366060 2927510146953366520 2927740148103368010 2927740148213368230 11568761269078753748 11568761269188754188 11568871269958755288 11568871269958755388 11984001546258740158 11984001546268740298 11984011546438740628 11984011546468740788 3537497473819190662 3537497474029191082 3537707475079192452 3537707475189192692 1509855600450661696 1509855600550662096 1509955601250663106 1509955601260663246 9277245235982908496 9277245236012908656 9277275236262909046 9277275236272909166 11198316389157354140 11198316389367354580 11198526390437355980 11198526390537356180 18286141584742293014 18286141584852293454 18286251585622294584 18286251585652294744 12150650625764840210 12150650625774840330 12150660625924840600 12150660625934840740 3704106553105290404 3704106553305290804 3704306554305292114 3704306554415292354 8543149266830316616 8543149266960317076 8543279267810318266 8543279267820318386 9417320755733460884 9417320755743461024 9417330755913461324 9417330755913461424 1010371823711590626 1010371823921591066 1010581824991592496 1010581825121592756 8098227019476529770 8098227019586530190 8098337020336531260 8098337020346531400 859326141055999192 859326141055999292 859326141155999502 859326141165999642 859436141836000772 859436142066001232 859666143216002722 859666143326002942 13555001420395600104 13555001420505600544 13555111421275601644 13555111421275601744 12875746982528295558 12875746982538295698 12875756982708296028 12875756982738296188 5140048124794024006 5140048125004024426 5140258126054025796 5140258126164026036 12227863320338962840 12227863320438963240 12227963321138964250 12227963321148964390 3846714266552127504 3846714266582127664 3846744266832128054 3846744266842128174 15400350194412578168 15400350194622578608 15400560195692580008 15400560195792580208 10066143421647194046 10066143421757194486 10066253422527195616 10066253422557195776 9386918983959889770 9386918983969889890 9386928984119890160 9386928984129890300 17828360484287492028 17828360484487492428 17828560485487493738 17828560485597493978 14916085679562430632 14916085679692431092 14916215680542432282 14916215680552432402 1810269046107980224 1810269046117980364 1810279046287980664 1810279046287980764 11810479047197982074 11810479047407982514 11810689048477983944 11810689048607984204 12120041852510292562 12120041852620292982 12120151853370294052 12120151853380294192 11440777414602987976 11440777414602988076 11440777414702988286 11440777414712988426 11935322052685860996 11935322052915861456 11935552054065862946 11935552054175863166 2129829101331697068 2129829101441697508 2129939102211698608 2129939102211698708 10634302205675306310 10634302205685306450 10634312205855306780 10634312205885306940 2187798133235756814 2187798133445757234 2188008134495758604 2188008134605758844 9490559325324999640 9490559325425000040 9490659326125001050 9490659326135001190 17257948960857246440 17257948960887246600 17257978961137246990 17257978961147247110 13296228496151428196 13296228496361428636 13296438497431430036 13296438497531430236 1937309618026815454 1937309618136815894 1937419618906817024 1937419618936817184 794622107207326314 794622107217326434 794632107367326704 794632107377326844 10794822108257328124 10794822108457328524 10795022109457329834 10795022109567330074 1415954755460755536 1415954755590755996 1416084756440757186 1416084756450757306 2290126244363899804 2290126244373899944 2290136244543900244 2290136244543900344 16731689740561678074 16731689740771678514 16731899741841679944 16731899741971680204 5372800862617065602 5372800862727066022 5372910863477067092 5372910863487067232 17622846571432215840 17622846571432215940 17622846571532216150 17622846571542216290 17622956572212217420 17622956572442217880 17623186573592219370 17623186573702219590 13365235004593451968 13365235004703452408 13365345005473453508 13365345005473453608 12685980566726147422 12685980566736147562 12685990566906147892 12685990566936148052 18257977053118605006 18257977053328605426 18258187054378606796 18258187054488607036 6899048174953992224 6899048175053992624 6899148175753993634 6899148175763993774 12802664853923390888 12802664853953391048 12802694854203391438 12802694854213391558 5909556708074289936 5909556708284290376 5909766709354291776 5909766709454291976 1039860091287658118 1039860091397658558 1039970092167659688 1039970092197659848 360635653600353842 360635653610353962 360645653760354232 360645653770354372 12889066293948970516 12889066294148970916 12889266295148972226 12889266295258972466 9976791489223909120 9976791489353909580 9976921490203910770 9976921490213910890 11441968496830667464 11441968496840667604 11441978497010667904 11441978497010668004 2995434424211117698 2995434424421118138 2995644425491119568 2995644425621119828 12855448407766230890 12855448407876231310 12855558408626232380 12855558408636232520 12176183969858926304 12176183969858926404 12176183969958926614 12176183969968926754 4350811078087400908 4350811078317401368 4351041079467402858 4351041079577403078 12992062200442788596 12992062200552789036 12992172201322790136 12992172201322790236 3306029093615257374 3306029093625257514 3306039093795257844 3306039093825258004 13306269094885259494 13306269095095259914 13306479096145261284 13306479096255261524 15518354386360237920 15518354386460238320 15518454387160239330 15518454387170239470 4838999948182933104 4838999948212933264 4839029948462933654 4839029948472933774 2326426921065134332 2326426921275134772 2326636922345136172 2326636922445136372 9414252116650073206 9414252116760073646 9414362117530074776 9414362117560074936 2288908389401241138 2288908389411241258 2288918389561241528 2288918389571241668 12289108390451242948 12289108390651243348 12289308391651244658 12289308391761244898 13677316674637845928 13677316674767846388 13677446675617847578 13677446675627847698 14551488163540990196 14551488163550990336 14551498163720990636 14551498163720990736 12223110439202206978 12223110439412207418 12223320440482208848 12223320440612209108 864221561257594506 864221561367594926 864331562117595996 864331562127596136 11961548621477820728 11961548621477820828 11961548621577821038 11961548621587821178 11961658622257822308 11961658622487822768 11961888623637824258 11961888623747824478 4187608221009217032 4187608221119217472 4187718221889218572 4187718221889218672 3508353783141912486 3508353783151912626 3508363783321912956 3508363783351913116 6499808517259444134 6499808517469444554 6500018518519445924 6500018518629446164 13587623712804382968 13587623712904383368 13587723713604384378 13587723713614384518 3472555511898117680 3472555511928117840 3472585512178118230 3472585512188118350 15026191439758568344 15026191439968568784 15026401441038570184 15026401441138570384 5499060198696591902 5499060198806592342 5499170199576593472 5499170199606593632 4819835761009287626 4819835761019287746 4819845761169288016 4819845761179288156 2695417371499878108 2695417371699878508 2695617372699879818 2695617372809880058 18229886640484368328 18229886640614368788 18230016641464369978 18230016641474370098 2713704535298391840 2713704535308391980 2713714535478392280 2713714535478392380 12713914536388393690 12713914536598394130 12714124537668395560 12714124537798395820 2581784732697582194 2581784732807582614 2581894733557583684 2581894733567583824 1902520294790277608 1902520294790277708 1902520294890277918 1902520294900278058 2605675054443366628 2605675054673367088 2605905055823368578 2605905055933368798 11246926176798754316 11246926176908754756 11247036177678755856 11247036177678755956 16270070280533786214 16270070280543786354 16270080280713786684 16270080280743786844 7823566208094236718 7823566208304237138 7823776209354238508 7823776209464238748 563554508723373880 563554508823374280 563654509523375290 563654509533375430 8330944144255620680 8330944144285620840 8330974144535621230 8330974144545621350 6791923052447839876 6791923052657840316 6792133053727841716 6792133053827841916 13879748248032778750 13879748248142779190 13879858248912780320 13879858248942780480 16245136249385914570 16245136249395914690 16245146249545914960 16245146249555915100 7798592176726364764 7798592176926365164 7798792177926366474 7798792178036366714 11795394418848197488 11795394418978197948 11795524419828199138 11795524419838199258 12669565907751341756 12669565907761341896 12669575907931342196 12669575907931342296 2705209798139574362 2705209798349574802 2705419799419576232 2705419799549576492 9793064993904513506 9793064994014513926 9793174994764514996 9793174994774515136 12413007835602127168 12413007835602127268 12413007835702127478 12413007835712127618 12413117836382128748 12413117836612129208 12413347837762130698 12413347837872130918 17588394275965437984 17588394276075438424 17588504276845439524 17588504276845439624 16909139838098133438 16909139838108133578 16909149838278133908 16909149838308134068 11057335862213147630 11057335862423148050 11057545863473149420 11057545863583149660 18145151057758086464 18145151057858086864 18145251058558087874 18145251058568088014 18112264273594772744 18112264273624772904 18112294273874773294 18112294273884773414 11219156127745671792 11219156127955672232 11219366129025673632 11219366129125673832 16254617617077963942 16254617617187964382 16254727617957965512 16254727617987965672 15575393179390659666 15575393179400659786 15575403179550660056 15575403179560660196 15334109833809217652 15334109834009218052 15334309835009219362 15334309835119219602 12421835029084156256 12421835029214156716 12421965030064157906 12421965030074158026 1730221383609362920 1730221383619363060 1730231383789363360 1730231383789363460 11730431384699364770 11730431384909365210 11730641385979366640 11730641386109366900 4639936073454902474 4639936073564902894 4640046074314903964 4640046074324904104 3960671635547597888 3960671635547597988 3960671635647598198 3960671635657598338 1544350401192875500 1544350401422875960 1544580402572877450 1544580402682877670 10185601523548263188 10185601523658263628 10185711524428264728 10185711524428264828 3406382634996987774 3406382635006987914 3406392635176988244 3406392635206988404 13406622636266989894 13406622636476990314 13406832637526991684 13406832637636991924 626291687235086464 626291687335086864 626391688035087874 626391688045088014 8393681322767333264 8393681322797333424 8393711323047333814 8393711323057333934 6782051614381931612 6782051614591932052 6782261615661933452 6782261615761933652 13869876809966870486 13869876810076870926 13869986810846872056 13869986810876872216 13785535461534304338 13785535461544304458 13785545461694304728 13785545461704304868 5338991388874754532 5338991389074754932 5339191390074756242 5339191390184756482 249808508126086152 249808508256086612 249938509106087802 249938509116087922 1123979997029230420 1123979997039230560 1123989997209230860 1123989997209230960 14806024025898178594 14806024026108179034 14806234027178180464 14806234027308180724 3447135147953566122 3447135148063566542 3447245148813567612 3447245148823567752 1745040468054911640 1745040468054911740 1745040468154911950 1745040468164912090 1745150468834913220 1745150469064913680 1745380470214915170 1745380470324915390 10122444149719495208 10122444149829495648 10122554150599496748 10122554150599496848 9443189711852190662 9443189711862190802 9443199712032191132 9443199712062191292 7708936081234414598 7708936081444415018 7709146082494416388 7709146082604416628 14796751276779353432 14796751276879353832 14796851277579354842 14796851277589354982 5930113734307255120 5930113734337255280 5930143734587255670 5930143734597255790 17483749662167705784 17483749662377706224 17483959663447707624 17483959663547707824 3614924048349962622 3614924048459963062 3615034049229964192 3615034049259964352 2935699610662658346 2935699610672658466 2935709610822658736 2935709610832658876 11332350984782048508 11332350984982048908 11332550985982050218 11332550986092050458 8420076180056987112 8420076180186987572 8420206181036988762 8420206181046988882 12195035996382775680 12195035996392775820 12195045996562776120 12195045996562776220 3748501923763225914 3748501923973226354 3748711925043227784 3748711925173228044 12734137895903383954 12734137896013384374 12734247896763385444 12734247896773385584 12054873457996079368 12054873457996079468 12054873458096079678 12054873458106079818 17710789483283838532 17710789483513838992 17711019484663840482 17711019484773840702 7905296531929674604 7905296532039675044 7905406532809676144 7905406532809676244 4289264751489785478 4289264751499785618 4289274751669785948 4289274751699786108 14289504752759787598 14289504752969788018 14289714754019789388 14289714754129789628 5773319021567586200 5773319021667586600 5773419022367587610 5773419022377587750 13540708657099833000 13540708657129833160 13540738657379833550 13540738657389833670 2132531530604431268 2132531530814431708 2132741531884433108 2132741531984433308 9220356726189370142 9220356726299370582 9220466727069371712 9220466727099371872 43720276052167722 43720276062167842 43730276212168112 43730276222168252 10043920277102169532 10043920277302169932 10044120278302171242 10044120278412171482 8943102598120912272 8943102598250912732 8943232599100913922 8943232599110914042 9817274087024056540 9817274087034056680 9817284087204056980 9817284087204057080 11683260316450791098 11683260316660791538 11683470317730792968 11683470317860793228 324371438506178626 324371438616179046 324481439366180116 324481439376180256 4184563947371615328 4184563947371615428 4184563947471615638 4184563947481615778 4184673948151616908 4184673948381617368 4184903949531618858 4184903949641619078 14356815424285045120 14356815424395045560 14356925425165046660 14356925425165046760 13677560986417740574 13677560986427740714 13677570986597741044 13677570986627741204 15371471722107817998 15371471722317818418 15371681723367819788 15371681723477820028 4012542843943205216 4012542844043205616 4012642844743206626 4012642844753206766 8431303997100798312 8431303997130798472 8431333997380798862 8431333997390798982 1538195851251697360 1538195851461697800 1538405852531699200 1538405852631699400 7352334101818978758 7352334101928979198 7352444102698980328 7352444102728980488 6673109664131674482 6673109664141674602 6673119664291674872 6673119664301675012 11568252163910385620 11568252164110386020 11568452165110387330 11568452165220387570 8655977359185324224 8655977359315324684 8656107360165325874 8656107360175325994 17118653273133721608 17118653273143721748 17118663273313722048 17118663273313722148 8672119200514171842 8672119200724172282 8672329201794173712 8672329201924173972 5874282781952843562 5874282782062843982 5874392782812845052 5874392782822845192 5195018344045538976 5195018344045539076 5195018344145539286 5195018344155539426 6522940266837865740 6522940267067866200 6523170268217867690 6523170268327867910 15164191389193253428 15164191389303253868 15164301390073254968 15164301390073255068 16449743751286316254 16449743751296316394 16449753751466316724 16449753751496316884 8003239678846766758 8003239679056767178 8003449680106768548 8003449680216768788 3286049519988224160 3286049520088224560 3286149520788225570 3286149520798225710 11053439155520470960 11053439155550471120 11053469155800471510 11053469155810471630 10353066364928040124 10353066365138040564 10353276366208041964 10353276366308042164 17440891560512978998 17440891560622979438 17441001561392980568 17441001561422980728 7850872684425494898 7850872684435495018 7850882684585495288 7850882684595495428 17851072685475496708 17851072685675497108 17851272686675498418 17851272686785498658 6172105204305557352 6172105204435557812 6172235205285559002 6172235205295559122 7046276693208701620 7046276693218701760 7046286693388702060 7046286693388702160 2084229134090275394 2084229134300275834 2084439135370277264 2084439135500277524 9172084329855214538 9172084329965214958 9172194330715216028 9172194330725216168 2631769829122279672 2631769829122279772 2631769829222279982 2631769829232280122 2631879829902281252 2631879830132281712 2632109831282283202 2632109831392283422 7156076382807418184 7156076382917418624 7156186383687419724 7156186383687419824 6476821944940113638 6476821944950113778 6476831945120114108 6476831945150114268 15063925789050449254 15063925789260449674 15064135790310451044 15064135790420451284 3704996910885836472 3704996910985836872 3705096911685837882 3705096911695838022 5692805714829234032 5692805714859234192 5692835715109234582 5692835715119234702 17246441642689684696 17246441642899685136 17246651643969686536 17246651644069686736 12246030242209439198 12246030242319439638 12246140243089440768 12246140243119440928 11566805804522134922 11566805804532135042 11566815804682135312 11566815804692135452 4101160712283109916 4101160712483110316 4101360713483111626 4101360713593111866 1188885907558048520 1188885907688048980 1189015908538050170 1189015908548050290 16139580753075189984 16139580753085190124 16139590753255190424 16139590753255190524 7693046680455640218 7693046680665640658 7693256681735642088 7693256681865642348 9805462898314819506 9805462898424819926 9805572899174820996 9805572899184821136"
           , "249"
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
  [ nats (builtin.Loop.zipWith pair (builtin.Loop.flatten (builtin.Loop.broadcast (builtin.Loop.scan 1 ord (builtin.Loop.map m (count n))) rows)) b),
    nats (builtin.Loop.zipWith pair (builtin.Loop.flatten (builtin.Loop.flatten (builtin.Loop.broadcast (builtin.Loop.scan 1 ord rows) deep))) b),
    nats (builtin.Loop.zipWith pair (builtin.Loop.flatten (builtin.Loop.scan 1 ord rows)) b),
    nats (builtin.Loop.zipWith pair (builtin.Loop.zipWith (+) (builtin.Loop.scan 1 ord (count n)) (count 11)) b),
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
    nats (builtin.Loop.scan 1 ord cutTwice),
    -- beside a loop with no length at all: it ends with the rows
    nats (builtin.Loop.zipWith hundreds cutTwice builtin.Loop.nats),
    nats (builtin.Loop.zipWith hundreds cutRows builtin.Loop.nats),
    -- a scan's order doesn't depend on how many slots follow: of rows that end at a cut, and
    -- of a loop that does, it is the scan of the slots that ran
    nats (builtin.Loop.scan 1 ord cutRows),
    nats (builtin.Loop.scan 1 ord (builtin.Loop.takeThrough (j -> j Universal.>= n + 3) builtin.Loop.nats)),
    nats (builtin.Loop.scan 1 ord (count (n + 4))),
    nats (builtin.Loop.map (x -> x) (builtin.Loop.reduce 0 (a c -> a * 31 + c) (builtin.Loop.scan 1 ord (builtin.Loop.takeThrough (j -> j Universal.>= n + 3) builtin.Loop.nats)))),
    nats (builtin.Loop.map (x -> x) (builtin.Loop.reduce 0 (a c -> a * 31 + c) (builtin.Loop.scan 1 ord (count (n + 4)))))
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
           [ " 7000035 7000035 21000094 21000104 21000114 14000112000217 14000147000518000633 14000147000518000623 14000147000532000682 14000147000532000692 14000147000532000672"
           , " 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021"
           , " 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056"
           , " 7000021 7000035 14000080 28000146 21000154000359 21000182000427 49000357000724 49000399000854 12107057854582899305"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26"
           , " 0 101 202 3 104 205 6 107"
           , " 0 100 210 20 130 200 10 100 210 20 100"
           , " 0 100 10 120 _ 0 10 100 10 120 _"
           , " 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102"
           , " 0 100 210 20 130 200 10 100 210 20 100 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2"
           , " 3 109 537 1631 5023 15269 46117 138351 415063 1245309 3735927"
           , " 13086305900"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13"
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
           , " 1000003 1000004 2000006 2000007 1000008000015 1000008000016 1000009000018 1000009000019 1000012000046000057 1000012000046000058 1000012000047000060 1000012000047000061 1000013000053000069 1000013000053000070 1000013000054000072 1000013000054000073 18003857205441896859 18003857205441896860 18003857205442896862 18003857205442896863 18003858205448896871 18003858205448896872 18003858205449896874 18003858205449896875 681548433104784321 681548433104784322 681548433105784324 681548433105784325"
           , " 0 101 2 103 4 105 6 107 8 109 10 111 12 113 14 115 16 117 18 119 20 121 22 123 24 125 26 127"
           , " 0 101 202 3 104 205 6 107 208 9 110 211 12 113 214 15 116 217 18 119 220 21 122 223 24 125 226"
           , " 1000003 1000004 2000008 4000012 3000019000031 3000020000035 4000027000045 4000027000046 4000039000127000140 4000039000129000144 4000041000139000157 4000041000140000161 6000058000189000207 6000058000189000208 6000058000190000212 6000058000192000216 14235974937195174025 14235974937196174029 14235975937203174039 14235975937203174040 15235985937235174074 15235985937237174078 15235987937247174091 15235987937248174095 717763802810941933 717763802810941934 717763802811941938"
           , " 1000003 1000004 2000008 4000015 3000022000043 3000026000056 7000051000096 7000057000115 7000078000286000353 7000078000294000378 7000086000343000454 7000086000353000485 15000169000627000777"
           , " 1000003 1000004 2000008 4000015 3000022000043 3000026000056 7000051000096 7000057000115 7000078000286000353 7000078000294000378 7000086000343000454 7000086000353000485 15000169000627000777"
           , " 14145317650339286321"
           , " 14145317650339286321"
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
           , " 1000003 1000004 2000008 4000015"
           , " 1000003 1000004 2000008 4000015"
           , " 30818093480"
           , " 30818093480"
           ]

    75 | > scansAlongRows 40 3
           ⧩
           [ " 7000035 7000035 21000094 21000104 21000114 14000112000217 14000147000518000633"
           , " 7000021 7000021 7000038 7000048 7000058 7000021 7000031"
           , " 7000021 7000028 7000031 7000048 14000086 7000021 7000031"
           , " 7000021 7000035 14000080 28000146 21000154000359 21000182000427 49000357000724"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119"
           , " 0 101 202 3 104 205 6 107"
           , " 0 100 210 20 130 200 10"
           , " 0 100 10 120 _ 0 10"
           , " 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1"
           , " 0 100 210 20 130 200 10 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2 0 1 2"
           , " 3 109 537 1631 5023 15269 46117"
           , " 3057581770"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59"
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
           , " 1000003 1000004 2000006 2000007 1000008000015 1000008000016 1000009000018 1000009000019 1000012000046000057 1000012000046000058 1000012000047000060 1000012000047000061 1000013000053000069 1000013000053000070 1000013000054000072 1000013000054000073 18003857205441896859 18003857205441896860 18003857205442896862 18003857205442896863 18003858205448896871 18003858205448896872 18003858205449896874 18003858205449896875 681548433104784321 681548433104784322 681548433105784324 681548433105784325 681549433111784333 681549433111784334 681549433112784336 681549433112784337 18071213810581348275 18071213810581348276 18071213810582348278 18071213810582348279 18071214810588348287 18071214810588348288 18071214810589348290 18071214810589348291 8426144586366188553 8426144586366188554 8426144586367188556 8426144586367188557 8426145586373188565 8426145586373188566 8426145586374188568 8426145586374188569 11766589677575754379 11766589677575754380 11766589677576754382 11766589677576754383 11766590677582754391 11766590677582754392 11766590677583754394 11766590677583754395 1335058675456965265 1335058675456965266 1335058675457965268 1335058675457965269 1335059675463965277 1335059675463965278 1335059675464965280 1335059675464965281 17471797410296791075 17471797410296791076 17471797410297791078 17471797410297791079 17471798410303791087 17471798410303791088 17471798410304791090 17471798410304791091 17176286020192278873 17176286020192278874 17176286020193278876 17176286020193278877 17176287020199278885 17176287020199278886 17176287020200278888 17176287020200278889 3292964090984078971 3292964090984078972 3292964090985078974 3292964090985078975 3292965090991078983 3292965090991078984 3292965090992078986 3292965090992078987 9791801312485161569 9791801312485161570 9791801312486161572 9791801312486161573 9791802312492161581 9791802312492161582 9791802312493161584 9791802312493161585 4785669889713886099 4785669889713886100 4785669889714886102 4785669889714886103 4785670889720886111 4785670889720886112 4785670889721886114 4785670889721886115 9538203938885816233 9538203938885816234 9538203938886816236 9538203938886816237 9538204938892816245 9538204938892816246 9538204938893816248 9538204938893816249 12488803782495466859 12488803782495466860 12488803782496466862 12488803782496466863 12488804782502466871 12488804782502466872 12488804782503466874 12488804782503466875"
           , " 0 101 2 103 4 105 6 107 8 109 10 111 12 113 14 115 16 117 18 119 20 121 22 123 24 125 26 127 28 129 30 131 32 133 34 135 36 137 38 139 40 141 42 143 44 145 46 147 48 149 50 151 52 153 54 155 56 157 58 159 60 161 62 163 64 165 66 167 68 169 70 171 72 173 74 175 76 177 78 179 80 181 82 183 84 185 86 187 88 189 90 191 92 193 94 195 96 197 98 199 100 201 102 203 104 205 106 207 108 209 110 211 112 213 114 215 116 217 118 219"
           , " 0 101 202 3 104 205 6 107 208 9 110 211 12 113 214 15 116 217 18 119 220 21 122 223 24 125 226 27 128 229 30 131 232 33 134 235 36 137 238 39 140 241 42 143 244 45 146 247 48 149 250 51 152 253 54 155 256 57 158 259 60 161 262 63 164 265 66 167 268 69 170 271 72 173 274 75 176 277 78 179 280 81 182 283 84 185 286 87 188 289 90 191 292 93 194 295 96 197 298 99 200 301 102 203 304 105 206 307 108 209 310 111 212 313 114 215 316 117 218 319"
           , " 1000003 1000004 2000008 4000012 3000019000031 3000020000035 4000027000045 4000027000046 4000039000127000140 4000039000129000144 4000041000139000157 4000041000140000161 6000058000189000207 6000058000189000208 6000058000190000212 6000058000192000216 14235974937195174025 14235974937196174029 14235975937203174039 14235975937203174040 15235985937235174074 15235985937237174078 15235987937247174091 15235987937248174095 717763802810941933 717763802810941934 717763802811941938 717763802813941942 717766802828941961 717766802829941965 717767802836941975 717767802836941976 7144232311833447370 7144232311835447374 7144234311845447387 7144234311846447391 9144251311895447437 9144251311895447438 9144251311896447442 9144251311898447446 6346385673890671747 6346385673891671751 6346386673898671761 6346386673898671762 7346396673930671796 7346396673932671800 7346398673942671813 7346398673943671817 4885784864716943451 4885784864716943452 4885784864717943456 4885784864719943460 4885787864734943479 4885787864735943483 4885788864742943493 4885788864742943494 17333490899591368340 17333490899593368344 17333492899603368357 17333492899604368361 886765825943816791 886765825943816792 886765825944816796 886765825946816800 15051877002784717665 15051877002785717669 15051878002792717679 15051878002792717680 16051888002824717714 16051888002826717718 16051890002836717731 16051890002837717735 5740679369751597173 5740679369751597174 5740679369752597178 5740679369754597182 5740682369769597201 5740682369770597205 5740683369777597215 5740683369777597216 49112999247685986 49112999249685990 49114999259686003 49114999260686007 2049131999309686053 2049131999309686054 2049131999310686058 2049131999312686062 28024732168346443 28024732169346447 28025732176346457 28025732176346458 1028035732208346492 1028035732210346496 1028037732220346509 1028037732221346513 3769106709865479859 3769106709865479860 3769106709866479864 3769106709868479868 3769109709883479887 3769109709884479891 3769110709891479901 3769110709891479902 9481106979152052124 9481106979154052128 9481108979164052141 9481108979165052145 11481125979214052191 11481125979214052192 11481125979215052196 11481125979217052200 17591582607182667897 17591582607183667901 17591583607190667911 17591583607190667912 144849533513116330 144849533515116334 144851533525116347 144851533526116351"
           , " 1000003 1000004 2000008 4000015 3000022000043 3000026000056 7000051000096 7000057000115 7000078000286000353 7000078000294000378 7000086000343000454 7000086000353000485 15000169000627000777 15000169000639000814 15000181000712000926 15000181000726000969 16250059123026281515 16250059123042281564 16250075123139281712 16250075123157281767 13803494049977730707 13803494049997730768 13803514050118730952 13803514050140731019 4444278613643353209 4444278613667353282 4444302613812353502 4444302613838353581 9997801540914802785 9997801540942802870 9997829541111803126 9997829541141803217 947840955309811923 947840955341812020 947872955534812312 947872955568812415 14501451882901261883 14501451882937261992 14501487883154262320 14501487883192262435 10915734695909452881 10915734695949453002 10915774696190453366 10915774696232453493"
           , " 1000003 1000004 2000008 4000015 3000022000043 3000026000056 7000051000096 7000057000115 7000078000286000353 7000078000294000378 7000086000343000454 7000086000353000485 15000169000627000777 15000169000639000814 15000181000712000926 15000181000726000969 16250059123026281515 16250059123042281564 16250075123139281712 16250075123157281767 13803494049977730707 13803494049997730768 13803514050118730952 13803514050140731019 4444278613643353209 4444278613667353282 4444302613812353502 4444302613838353581 9997801540914802785 9997801540942802870 9997829541111803126 9997829541141803217 947840955309811923 947840955341812020 947872955534812312 947872955568812415 14501451882901261883 14501451882937261992 14501487883154262320 14501487883192262435 10915734695909452881 10915734695949453002 10915774696190453366 10915774696232453493"
           , " 10070840481979367512"
           , " 10070840481979367512"
           ]

    76 | > scansAlongRows 300 500
           ⧩
           [ " 7000035 7000035 21000094 21000104 21000114 14000112000217 14000147000518000633 14000147000518000623 14000147000532000682 14000147000532000692 14000147000532000672 14000161000623000805 9692875991055936007 9692875991055936017 9692875991069936076 9692875991069936046 9692875991069936056 9692889991160936179 5246278917857384979 5246278917857384989 5246278917871385018 5246278917871385018 5246278917871385028 5246292917962385171 17748789995139461865 17748789995139461835 17748789995153461894 17748789995153461884 17748789995153461894 17748803995244462037 13302192921940910807 13302192921940910807 13302192921954910866 13302192921954910876 13302192921954910886 13302206922045910989 4529209540103609535 4529209540103609525 4529209540117609584 4529209540117609594 4529209540117609574 4529223540208609707 82612466905058507 82612466905058517 82612466919058576 82612466919058546 82612466919058556 82626467010058679 3748183314627487997 3748183314627488007 3748183314641488036 3748183314641488036 3748183314641488046 3748197314732488189 17748330315138488605 17748330315138488575 17748330315152488634 17748330315152488624 17748330315152488634 17748344315243488777 10323709379076544813 10323709379076544813 10323709379090544872 10323709379090544882 10323709379090544892 10323723379181544995 5877112305877993795 5877112305877993785 5877112305891993844 5877112305891993854 5877112305891993834 5877126305982993967 11275478048771124325 11275478048771124335 11275478048785124394 11275478048785124364 11275478048785124374 11275492048876124497 6828880975572573297 6828880975572573307 6828880975586573336 6828880975586573336 6828880975586573346 6828894975677573489 4593251519331683715 4593251519331683685 4593251519345683744 4593251519345683734 4593251519345683744 4593265519436683887 146654446133132657 146654446133132657 146654446147132716 146654446147132726 146654446147132736 146668446238132839 17270857480618051341 17270857480618051331 17270857480632051390 17270857480632051400 17270857480632051380 17270871480723051513 12824260407419500313 12824260407419500323 12824260407433500382 12824260407433500352 12824260407433500362 12824274407524500485 7273096326808196967 7273096326808196977 7273096326822197006 7273096326822197006 7273096326822197016 7273110326913197159 2826499253609645959 2826499253609645929 2826499253623645988 2826499253623645978 2826499253623645988 2826513253714646131 925816187499025131 925816187499025131 925816187513025190 925816187513025200 925816187513025210 925830187604025313 14925963188010025729 14925963188010025719 14925963188024025778 14925963188024025788 14925963188024025768 14925977188115025901 5019501169941955871 5019501169941955881 5019501169955955940 5019501169955955910 5019501169955955920 5019515170046956043 572904096743404843 572904096743404853 572904096757404882 572904096757404882 572904096757404892 572918096848405035 838161424306125361 838161424306125331 838161424320125390 838161424320125380 838161424320125390 838175424411125533 14838308424817125919 14838308424817125919 14838308424831125978 14838308424831125988 14838308424831125998 14838322424922126101 8921182248352535703 8921182248352535693 8921182248366535752 8921182248366535762 8921182248366535742 8921196248457535875 4474585175153984675 4474585175153984685 4474585175167984744 4474585175167984714 4474585175167984724 4474599175258984847 4335840858398013061 4335840858398013071 4335840858412013100 4335840858412013100 4335840858412013110 4335854858503013253 18335987858909013669 18335987858909013639 18335987858923013698 18335987858923013688 18335987858923013698 18336001859014013841 11704496370266289093 11704496370266289093 11704496370280289152 11704496370280289162 11704496370280289172 11704510370371289275 7257899297067738075 7257899297067738065 7257899297081738124 7257899297081738134 7257899297081738114 7257913297172738247 8274879385553244717 8274879385553244727 8274879385567244786 8274879385567244756 8274879385567244766 8274893385658244889 3828282312354693689 3828282312354693699 3828282312368693728 3828282312368693728 3828282312368693738 3828296312459693881 18106243540574109915 18106243540574109885 18106243540588109944 18106243540588109934 18106243540588109944 18106257540679110087 13659646467375558857 13659646467375558857 13659646467389558916 13659646467389558926 13659646467389558936 13659660467480559039 16587088554475890453 16587088554475890443 16587088554489890502 16587088554489890512 16587088554489890492 16587102554580890625 12140491481277339425 12140491481277339435 12140491481291339494 12140491481291339464 12140491481291339474 12140505481382339597 1758227579443464575 1758227579443464585 1758227579457464614 1758227579457464614 1758227579457464624 1758241579548464767 15758374579954465183 15758374579954465153 15758374579968465212 15758374579968465202 15758374579968465212 15758388580059465355 9582353641692602163 9582353641692602163 9582353641706602222 9582353641706602232 9582353641706602242 9582367641797602345 5135756568494051145 5135756568494051135 5135756568508051194 5135756568508051204 5135756568508051184 5135770568599051317 9511605207139191799 9511605207139191809 9511605207153191868 9511605207153191838 9511605207153191848 9511619207244191971 5065008133940640771 5065008133940640781 5065008133954640810 5065008133954640810 5065008133954640820 5065022134045640963 4128329169235408057 4128329169235408027 4128329169249408086 4128329169249408076 4128329169249408086 4128343169340408229 18128476169746408615 18128476169746408615 18128476169760408674 18128476169760408684 18128476169760408694 18128490169851408797 6816883856500602415 6816883856500602405 6816883856514602464 6816883856514602474 6816883856514602454 6816897856605602587 2370286783302051387 2370286783302051397 2370286783316051456 2370286783316051426 2370286783316051436 2370300783407051559 11961302166654808397 11961302166654808407 11961302166668808436 11961302166668808436 11961302166668808446 11961316166759808589 7514705093456257389 7514705093456257359 7514705093470257418 7514705093470257408 7514705093470257418 7514719093561257561 17717435183344756253 17717435183344756253 17717435183358756312 17717435183358756322 17717435183358756332 17717449183449756435 13270838110146205235 13270838110146205225 13270838110160205284 13270838110160205294 13270838110160205274 13270852110251205407 9088275705375239989 9088275705375239999 9088275705389240058 9088275705389240028 9088275705389240038 9088289705480240161 4641678632176688961 4641678632176688971 4641678632190689000 4641678632190689000 4641678632190689010 4641692632281689153 7686324272633588211 7686324272633588181 7686324272647588240 7686324272647588230 7686324272647588240 7686338272738588383 3239727199435037153 3239727199435037153 3239727199449037212 3239727199449037222 3239727199449037232 3239741199540037335 4597330248533448797 4597330248533448787 4597330248547448846 4597330248547448856 4597330248547448836 4597344248638448969 150733175334897769 150733175334897779 150733175348897838 150733175348897808 150733175348897818 150747175439897941 835111069804887895 835111069804887905 835111069818887934 835111069818887934 835111069818887944 835125069909888087 14835258070315888503 14835258070315888473 14835258070329888532 14835258070329888522 14835258070329888532 14835272070420888675 2270302109478839995 2270302109478839995 2270302109492840054 2270302109492840064 2270302109492840074 2270316109583840177 16270449109989840593 16270449109989840583 16270449110003840642 16270449110003840652 16270449110003840632 16270463110094840765 4033126430075868303 4033126430075868313 4033126430089868372 4033126430089868342 4033126430089868352 4033140430180868475 18033273430586868891 18033273430586868901 18033273430600868930 18033273430600868930 18033273430600868940 18033287430691869083 7438280514283873409 7438280514283873379 7438280514297873438 7438280514297873428 7438280514297873438 7438294514388873581 2991683441085322351 2991683441085322351 2991683441099322410 2991683441099322420 2991683441099322430 2991697441190322533 13462408431022884743 13462408431022884733 13462408431036884792 13462408431036884802 13462408431036884782 13462422431127884915 9015811357824333715 9015811357824333725 9015811357838333784 9015811357838333754 9015811357838333764 9015825357929333887 6239379864322681685 6239379864322681695 6239379864336681724 6239379864336681724 6239379864336681734 6239393864427681877 1792782791124130677 1792782791124130647 1792782791138130706 1792782791138130696 1792782791138130706 1792796791229130849 6583820613936693 6583820613936693 6583820627936752 6583820627936762 6583820627936772 6597820718936875 14006730821124937291 14006730821124937281 14006730821138937340 14006730821138937350 14006730821138937330 14006744821229937463 8045600075224819069 8045600075224819079 8045600075238819138 8045600075238819108 8045600075238819118 8045614075329819241 3599003002026268041 3599003002026268051 3599003002040268080 3599003002040268080 3599003002040268090 3599017002131268233 12690169319957868235 12690169319957868205 12690169319971868264 12690169319971868254 12690169319971868264 12690183320062868407"
           , " 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021 7000021 7000031 7000041 7000058 7000028 7000038 7000021 7000031 7000048 7000028 7000028 7000031 7000041 7000051 7000021 7000038 7000028 7000038 7000041 7000021 7000028 7000038 7000048 7000051 7000021 7000031 7000021 7000038 7000048 7000028 7000021 7000031 7000048 7000058 7000028 7000031 7000021 7000031 7000041 7000028 7000028 7000038 7000041 7000051 7000028 7000038 7000028 7000031 7000041 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021 7000021 7000031 7000041 7000058 7000028 7000038 7000021 7000031 7000048 7000028 7000028 7000031 7000041 7000051 7000021 7000038 7000028 7000038 7000041 7000021 7000028 7000038 7000048 7000051 7000021 7000031 7000021 7000038 7000048 7000028 7000021 7000031 7000048 7000058 7000028 7000031 7000021 7000031 7000041 7000028 7000028 7000038 7000041 7000051 7000028 7000038 7000028 7000031 7000041 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021 7000021 7000031 7000041 7000058 7000028 7000038 7000021 7000031 7000048 7000028 7000028 7000031 7000041 7000051 7000021 7000038 7000028 7000038 7000041 7000021 7000028 7000038 7000048 7000051 7000021 7000031 7000021 7000038 7000048 7000028 7000021 7000031 7000048 7000058 7000028 7000031 7000021 7000031 7000041 7000028 7000028 7000038 7000041 7000051 7000028 7000038 7000028 7000031 7000041 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021 7000021 7000031 7000041 7000058 7000028 7000038 7000021 7000031 7000048 7000028 7000028 7000031 7000041 7000051 7000021 7000038 7000028 7000038 7000041 7000021 7000028 7000038 7000048 7000051 7000021 7000031 7000021 7000038 7000048 7000028 7000021 7000031 7000048 7000058 7000028 7000031 7000021 7000031 7000041 7000028 7000028 7000038 7000041 7000051 7000028 7000038 7000028 7000031 7000041 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021 7000021 7000031 7000041 7000058 7000028 7000038 7000021 7000031 7000048 7000028 7000028 7000031 7000041 7000051 7000021 7000038 7000028 7000038 7000041 7000021 7000028 7000038 7000048 7000051 7000021 7000031 7000021 7000038 7000048 7000028 7000021 7000031 7000048 7000058 7000028 7000031 7000021 7000031 7000041 7000028 7000028 7000038 7000041 7000051 7000028 7000038 7000028 7000031 7000041 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021 7000021 7000031 7000041 7000058 7000028 7000038 7000021 7000031 7000048 7000028 7000028 7000031 7000041 7000051 7000021 7000038 7000028 7000038 7000041 7000021 7000028 7000038 7000048 7000051 7000021 7000031 7000021 7000038 7000048 7000028 7000021 7000031 7000048 7000058 7000028 7000031 7000021 7000031 7000041 7000028 7000028 7000038 7000041 7000051 7000028 7000038 7000028 7000031 7000041 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021 7000021 7000031 7000041 7000058 7000028 7000038 7000021 7000031 7000048 7000028 7000028 7000031 7000041 7000051 7000021 7000038 7000028 7000038 7000041 7000021 7000028 7000038 7000048 7000051 7000021 7000031 7000021 7000038 7000048 7000028 7000021 7000031 7000048 7000058 7000028 7000031 7000021 7000031 7000041 7000028 7000028 7000038 7000041 7000051 7000028 7000038 7000028 7000031 7000041 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021 7000021 7000031 7000041 7000058 7000028 7000038 7000021 7000031 7000048 7000028 7000028 7000031 7000041 7000051 7000021 7000038 7000028 7000038 7000041 7000021 7000028 7000038 7000048 7000051 7000021 7000031 7000021 7000038 7000048 7000028 7000021 7000031 7000048 7000058 7000028 7000031 7000021 7000031 7000041 7000028 7000028 7000038 7000041 7000051 7000028 7000038 7000028 7000031 7000041 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021 7000021 7000031 7000041 7000058 7000028 7000038 7000021 7000031 7000048 7000028 7000028 7000031 7000041 7000051 7000021 7000038 7000028 7000038 7000041 7000021 7000028 7000038 7000048 7000051 7000021 7000031 7000021 7000038 7000048 7000028 7000021 7000031 7000048 7000058 7000028 7000031 7000021 7000031 7000041 7000028 7000028 7000038 7000041 7000051 7000028 7000038 7000028 7000031 7000041 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021 7000021 7000031 7000041 7000058 7000028 7000038 7000021 7000031 7000048 7000028 7000028 7000031 7000041 7000051 7000021 7000038 7000028 7000038 7000041 7000021 7000028 7000038 7000048 7000051 7000021 7000031 7000021 7000038 7000048 7000028 7000021 7000031 7000048 7000058 7000028 7000031 7000021 7000031 7000041 7000028 7000028 7000038 7000041 7000051 7000028 7000038 7000028 7000031 7000041 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021 7000021 7000031 7000041 7000058 7000028 7000038 7000021 7000031 7000048 7000028 7000028 7000031 7000041 7000051 7000021 7000038 7000028 7000038 7000041 7000021 7000028 7000038 7000048 7000051 7000021 7000031 7000021 7000038 7000048 7000028 7000021 7000031 7000048 7000058 7000028 7000031 7000021 7000031 7000041 7000028 7000028 7000038 7000041 7000051 7000028 7000038 7000028 7000031 7000041 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021 7000021 7000031 7000041 7000058 7000028 7000038 7000021 7000031 7000048 7000028 7000028 7000031 7000041 7000051 7000021 7000038 7000028 7000038 7000041 7000021 7000028 7000038 7000048 7000051 7000021 7000031 7000021 7000038 7000048 7000028 7000021 7000031 7000048 7000058 7000028 7000031 7000021 7000031 7000041 7000028 7000028 7000038 7000041 7000051 7000028 7000038 7000028 7000031 7000041 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021 7000021 7000031 7000041 7000058 7000028 7000038 7000021 7000031 7000048 7000028 7000028 7000031 7000041 7000051 7000021 7000038 7000028 7000038 7000041 7000021 7000028 7000038 7000048 7000051 7000021 7000031 7000021 7000038 7000048 7000028 7000021 7000031 7000048 7000058 7000028 7000031 7000021 7000031 7000041 7000028 7000028 7000038 7000041 7000051 7000028 7000038 7000028 7000031 7000041 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021 7000021 7000031 7000041 7000058 7000028 7000038 7000021 7000031 7000048 7000028 7000028 7000031 7000041 7000051 7000021 7000038 7000028 7000038 7000041 7000021 7000028 7000038 7000048 7000051 7000021 7000031 7000021 7000038 7000048 7000028 7000021 7000031 7000048 7000058 7000028 7000031 7000021 7000031 7000041 7000028 7000028 7000038 7000041 7000051 7000028 7000038 7000028 7000031 7000041 7000021 7000021 7000038 7000048 7000058 7000021 7000031 7000028 7000038 7000048 7000021 7000021 7000031 7000041 7000058 7000028 7000038 7000021 7000031 7000048 7000028 7000028 7000031 7000041 7000051 7000021 7000038 7000028 7000038 7000041 7000021 7000028 7000038 7000048 7000051 7000021 7000031 7000021 7000038 7000048 7000028 7000021 7000031 7000048 7000058 7000028 7000031 7000021 7000031 7000041 7000028 7000028 7000038 7000041 7000051 7000028 7000038 7000028 7000031 7000041"
           , " 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056 7000021 7000031 7000048 7000051 7000028 14000066 7000021 7000031 7000048 7000021 7000028 14000066 7000041 7000051 7000028 7000031 7000028 14000066 7000041 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056 7000021 7000031 7000048 7000051 7000028 14000066 7000021 7000031 7000048 7000021 7000028 14000066 7000041 7000051 7000028 7000031 7000028 14000066 7000041 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056 7000021 7000031 7000048 7000051 7000028 14000066 7000021 7000031 7000048 7000021 7000028 14000066 7000041 7000051 7000028 7000031 7000028 14000066 7000041 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056 7000021 7000031 7000048 7000051 7000028 14000066 7000021 7000031 7000048 7000021 7000028 14000066 7000041 7000051 7000028 7000031 7000028 14000066 7000041 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056 7000021 7000031 7000048 7000051 7000028 14000066 7000021 7000031 7000048 7000021 7000028 14000066 7000041 7000051 7000028 7000031 7000028 14000066 7000041 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056 7000021 7000031 7000048 7000051 7000028 14000066 7000021 7000031 7000048 7000021 7000028 14000066 7000041 7000051 7000028 7000031 7000028 14000066 7000041 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056 7000021 7000031 7000048 7000051 7000028 14000066 7000021 7000031 7000048 7000021 7000028 14000066 7000041 7000051 7000028 7000031 7000028 14000066 7000041 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056 7000021 7000031 7000048 7000051 7000028 14000066 7000021 7000031 7000048 7000021 7000028 14000066 7000041 7000051 7000028 7000031 7000028 14000066 7000041 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056 7000021 7000031 7000048 7000051 7000028 14000066 7000021 7000031 7000048 7000021 7000028 14000066 7000041 7000051 7000028 7000031 7000028 14000066 7000041 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056 7000021 7000031 7000048 7000051 7000028 14000066 7000021 7000031 7000048 7000021 7000028 14000066 7000041 7000051 7000028 7000031 7000028 14000066 7000041 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056 7000021 7000031 7000048 7000051 7000028 14000066 7000021 7000031 7000048 7000021 7000028 14000066 7000041 7000051 7000028 7000031 7000028 14000066 7000041 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056 7000021 7000031 7000048 7000051 7000028 14000066 7000021 7000031 7000048 7000021 7000028 14000066 7000041 7000051 7000028 7000031 7000028 14000066 7000041 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056 7000021 7000031 7000048 7000051 7000028 14000066 7000021 7000031 7000048 7000021 7000028 14000066 7000041 7000051 7000028 7000031 7000028 14000066 7000041 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056 7000021 7000031 7000048 7000051 7000028 14000066 7000021 7000031 7000048 7000021 7000028 14000066 7000041 7000051 7000028 7000031 7000028 14000066 7000041 7000021 7000028 7000031 7000048 14000086 7000021 7000031 7000028 7000031 7000048 14000056 7000021 7000031 7000048 7000051 7000028 14000066 7000021 7000031 7000048 7000021 7000028 14000066 7000041 7000051 7000028 7000031 7000028 14000066 7000041"
           , " 7000021 7000035 14000080 28000146 21000154000359 21000182000427 49000357000724 49000399000854 12107057854582899305 12107057854638899497 12107113854981900016"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374 375 376 377 378 379 380 381 382 383 384 385 386 387 388 389 390 391 392 393 394 395 396 397 398 399 400 401 402 403 404 405 406 407 408 409 410 411 412 413 414 415 416 417 418 419 420 421 422 423 424 425 426 427 428 429 430 431 432 433 434 435 436 437 438 439 440 441 442 443 444 445 446 447 448 449 450 451 452 453 454 455 456 457 458 459 460 461 462 463 464 465 466 467 468 469 470 471 472 473 474 475 476 477 478 479 480 481 482 483 484 485 486 487 488 489 490 491 492 493 494 495 496 497 498 499 500 501 502 503 504 505 506 507 508 509 510 511 512 513 514 515 516 517 518 519 520 521 522 523 524 525 526 527 528 529 530 531 532 533 534 535 536 537 538 539 540 541 542 543 544 545 546 547 548 549 550 551 552 553 554 555 556 557 558 559 560 561 562 563 564 565 566 567 568 569 570 571 572 573 574 575 576 577 578 579 580 581 582 583 584 585 586 587 588 589 590 591 592 593 594 595 596 597 598 599 600 601 602 603 604 605 606 607 608 609 610 611 612 613 614 615 616 617 618 619 620 621 622 623 624 625 626 627 628 629 630 631 632 633 634 635 636 637 638 639 640 641 642 643 644 645 646 647 648 649 650 651 652 653 654 655 656 657 658 659 660 661 662 663 664 665 666 667 668 669 670 671 672 673 674 675 676 677 678 679 680 681 682 683 684 685 686 687 688 689 690 691 692 693 694 695 696 697 698 699 700 701 702 703 704 705 706 707 708 709 710 711 712 713 714 715 716 717 718 719 720 721 722 723 724 725 726 727 728 729 730 731 732 733 734 735 736 737 738 739 740 741 742 743 744 745 746 747 748 749 750 751 752 753 754 755 756 757 758 759 760 761 762 763 764 765 766 767 768 769 770 771 772 773 774 775 776 777 778 779 780 781 782 783 784 785 786 787 788 789 790 791 792 793 794 795 796 797 798 799 800 801 802 803 804 805 806 807 808 809 810 811 812 813 814 815 816 817 818 819 820 821 822 823 824 825 826 827 828 829 830 831 832 833 834 835 836 837 838 839 840 841 842 843 844 845 846 847 848 849 850 851 852 853 854 855 856 857 858 859 860 861 862 863 864 865 866 867 868 869 870 871 872 873 874 875 876 877 878 879 880 881 882 883 884 885 886 887 888 889 890 891 892 893 894 895 896 897 898 899"
           , " 0 101 202 3 104 205 6 107"
           , " 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _"
           , " 0 100 10 120 _ 0 10 100 10 120 _ 0 10 120 30 100 _ 0 10 120 0 100 _ 20 30 100 10 100 _ 20 0 100 10 120 _ 0 10 100 10 120 _ 0 10 120 30 100 _ 0 10 120 0 100 _ 20 30 100 10 100 _ 20 0 100 10 120 _ 0 10 100 10 120 _ 0 10 120 30 100 _ 0 10 120 0 100 _ 20 30 100 10 100 _ 20 0 100 10 120 _ 0 10 100 10 120 _ 0 10 120 30 100 _ 0 10 120 0 100 _ 20 30 100 10 100 _ 20 0 100 10 120 _ 0 10 100 10 120 _ 0 10 120 30 100 _ 0 10 120 0 100 _ 20 30 100 10 100 _ 20 0 100 10 120 _ 0 10 100 10 120 _ 0 10 120 30 100 _ 0 10 120 0 100 _ 20 30 100 10 100 _ 20 0 100 10 120 _ 0 10 100 10 120 _ 0 10 120 30 100 _ 0 10 120 0 100 _ 20 30 100 10 100 _ 20 0 100 10 120 _ 0 10 100 10 120 _ 0 10 120 30 100 _ 0 10 120 0 100 _ 20 30 100 10 100 _ 20 0 100 10 120 _ 0 10 100 10 120 _ 0 10 120 30 100 _ 0 10 120 0 100 _ 20 30 100 10 100 _ 20 0 100 10 120 _ 0 10 100 10 120 _ 0 10 120 30 100 _ 0 10 120 0 100 _ 20 30 100 10 100 _ 20 0 100 10 120 _ 0 10 100 10 120 _ 0 10 120 30 100 _ 0 10 120 0 100 _ 20 30 100 10 100 _ 20 0 100 10 120 _ 0 10 100 10 120 _ 0 10 120 30 100 _ 0 10 120 0 100 _ 20 30 100 10 100 _ 20 0 100 10 120 _ 0 10 100 10 120 _ 0 10 120 30 100 _ 0 10 120 0 100 _ 20 30 100 10 100 _ 20 0 100 10 120 _ 0 10 100 10 120 _ 0 10 120 30 100 _ 0 10 120 0 100 _ 20 30 100 10 100 _ 20 0 100 10 120 _ 0 10 100 10 120 _ 0 10 120 30 100 _ 0 10 120 0 100 _ 20 30 100 10 100 _ 20"
           , " 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201 0 101 202 0 101 202 3 100 200 1 100 201 2 100 201 2 103 200 0 101 200 1 102 200 1 102 203 0 100 201"
           , " 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 0 100 210 20 130 200 10 100 210 20 100 200 10 120 230 0 110 200 10 120 200 0 110 220 30 100 210 0 110 220 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27 7 7 17 27 37 7 17 7 17 27"
           , " 3 109 537 1631 5023 15269 46117 138351 415063 1245309 3735927 11207881 33623853 100871579 302614867 907844801 2723534713 8170604139 24511812427 73535437401 220606312203 661818936709 1985456810337 5956370431031 17869111293223 53607333879869 160822001639917 482466004919751 1447398014759263 4342194044277909 13026582132833727 39079746398501281 117239239195504053 351717717586512179 1055153152759536667 3165459458278610201 9496378374835830913 10042391050797941123 11680429078684271763 16594543162343263793 12890141339610688147 1776935871412961309 5330807614238884137 15992422842716652431 11083780380730854191 14804597068483011157 7520303058029930549 4114165100380240031 12342495301140720103 133997756003057197 401993268009171591 1205979804027514873 3617939412082544829 10853818236247634507 14114710635033352035 5450643757680953073 16351931273042859529 12162305671709475355 18040172941418874459 17227030676837520265 14787603883093457563 7469323501861269557 3961226431874257265 11883679295622771815 17204293813158763959 14719393292057188845 7264691728752463613 3347331112547839223 10041993337643517679 11679235939221001541 16590963743953453007 12879403084441255889 1744721105904664645 5234163317713993955 15702489953141981995 10213981712006842953 12195201062310977553 18138859113223381043 17523089192251039907 15675779429334016609 10133850140582946595 11954806348039288269 17417674970408313401 15359536763805836991 9185122143998407871 9108622358285672197 8879123001147465285 8190624929732844239 6125130715488981111 18375392146466943453 18232688291981727127 17804576728526078249 16520242038159131725 12667237967058291963 1108225753755772787 3324677261267318561 9974031783801955993 11475351277696316363 15979309759379397483 11044441130719089337 14686579318447716395 7166249807924046053 3052005350062586753 9156016050187760279 9021304076853729351 8617168156851636637 7404760396845358605 3767537116826524199 11302611350479572607 15461089977729166325 9489781785768395743 10022601283595635713 11621059777077355733 16416435257522515603 12355817625148443707 173964728026228089 521894184078684577 1565682552236053731 4697047656708161203 14091142970124483729 5379940762954347955 16139822288863043965 11525978719170028873 16131192083800535023 11500088103982501967 16053520238237954485 11267072567294760533 15354473628174729983 9169932737105086727 9063054137605708685 8742418339107574439 7780510943613171801 4894788757129963997 14684366271389892011 7159610666750572931 3032087926542167377 9096263779626502441 8842047265169955707 8079397721800315515 5791449091691395049 17374347275074185147 15229553677803452309 8795172885991253905 7938774584264210119 5369579679083078871 16108739037249236813 11432728964328607517 15851442819276270935 10660840310409709583 13535776857519577253 3713842425139628527 11141527275418885681 14977837752547105637 8040025110222213699 5673331256957089611 17019993770871269033 14166493165194704177 5605991348165009299 16817974044495027907 13560433986065980609 3787813810778838595 11363441432336515885 15643580223299996249 10037252522480885535 11665013493733105119 16548296407489763941 12751401075050188901 1360715077731463471 4082145233194390423 12246435699583171389 18292563025039962551 17984200927700784521 17059114635683250541 14283855759630648411 5958079131472842131 17874237394418526593 16729224035836476857 13294183960090327339 2989063732851878795 8967191198555636505 8454829521957357899 6917744492162522181 2306489402778015137 6919468208334045431 2311660551292584807 6934981653877754621 2358200887923712557 7074602663771137671 2777063917603861407 8331191752811584341 6546831184725201407 1193749480466052705 3581248441398158325 10743745324194474995 13784491898873873499 4459987549202517465 13379962647607552705 3246399795403554883 9739199386210664659 10770854084922442481 13865818181057775827 4703966395754224349 14111899187262673257 5442209414368916559 16326628243106749807 12086396581901146389 17812445671993887861 16543848868562560351 12738058458268577831 1320687227386630381 3962061682159891143 11886185046479673529 17211811065729469181 14741945049769304331 7332347001888809891 3550296931956878257 10650890795870635081 13505928313902353627 3624296794287957659 10872890382863873097 14171927074882067675 5622293077227099893 16866879231681299889 13707149547624796455 4227960495455286263 12683881486365858989 1158156311678474045 3474468935035422135 10423406805106266415 12823476341609247749 1576940877408640015 4730822632225920145 14192467896677760645 5683915542614178723 17051746627842536299 14261751736108505865 5891767060906414673 17675301182719244019 16132415400738628835 11503758054796783393 16064530090680798563 11300102124623292557 15453562300160326265 9467198753061875583 9954852185476075263 11417812482718674373 15806693374446471813 10526591975920312207 13133031854051385015 2505607414735051933 7516822244205155799 4103722658905915881 12311167976717747853 40015782734140347 120047348202421171 360142044607263713 1080426133821791449 3241278401465374347 9723835204396123051 10724761539478817657 13727540544726901355 4289133486761600933 12867400460284803009 1708713233435305815 5126139700305917575 15378419100917752925 9241769155334155853 9278563392292915943 9388946103169196223 9720094235798037173 10713538633684559903 13693871827344128193 4188127334613281557 12564382003839844691 799657864100430971 2398973592301293113 7196920776903879649 3144018257002087331 9432054771006262003 9849420239309234513 11101516644218151923 14857805858944904253 7679929429415609737 4593044214537277615 13779132643611832975 4443909783416395893 13331729350249187989 3101699903328460735 9305099709985382215 9468555056246595149 9958921095030233831 11430019211381149977 15843313560433898525 10636452533882592363 13462613527938225603 3494352436395573777 10483057309186721641 13002427853850613307 2113795414132736699 6341386242398210217 577414653485079035 1732243960455237205 5196731881365711825 15590195644097135495 9877098784872303383 11184552280907358733 15106912769012524893 8427250159618471447 6835006405145862735 2058275141728036709 6174825425184110127 77732201842778865 233196605528336805 699589816585010435 2098769449755031435 6296308349265094505 442180974085732209 1326542922257196627 3979628766771589891 11938886300314769793 17369914827234757763 15216256334285170157 8755280855436407449 7819098492599670751 5010551404089460767 15031654212268382501 8201474489386044581 6157679394448582127 26294109636194775 78882328908584445 236646986725753335 709940960177260105 2129822880531780525 6389468641595341595 721661851076473299 2164985553229420097 6494956659688260601 1038125905355230187 3114377716065690571 9343133148197071833 9582655370881663883 10301222038935440133 12456922043096768993 477277981871203767 1431833945613611431 4295501836840834493 12886505510522503789 1766028384148408135 5298085152445224415 15894255457335673365 10789278224587916863 13921090600054199073 4869783652743494197 14609350958230482611 6934564727272344731 2356950108107482777 7070850324322448641 2765806899257794307 8297420697773382931 6445518019610597297 889809985122240275 2669429955366720925 8008289866100162985 5578125524590937359 16734376573772812207 13309641573899333589 3035436574278897845 9106309722836693535 8872185094800528999 8169811210692035501 6062689558366554887 18188068675099664761 17670717877879891261 16118665486220570571 11462508311242608611 15940780860018274417 10928854432635720329 14339819224197609371 6125969525173724891 18377908575521174793 18240237579144421147 17827224590014160309 16588185622623377905 12871068720451030503 1719718013933988407 5159154041801965421 15477462125405896573 9538898228798586487 10169950612686207855 12063107764349072069 17742579219337664591 16334249510593890641 12109260384362568901 17881037079378155107 16749623090715362219 13355381124726983625 3172655226761847953 9517965680285543859 10107152967147079971 11874714827731688417 17177400409485513635 14638713081037437773 7022651095693210297 2621209213370079295 7863627640110238015 5144138846621162629 15432416539863488197 9403761472171361359 9764540342804532471 10846876954704045917 14093886790402586135 5388172223788655273 16164516671365966029 11600061866678794875 16353441526326833139 12166836431561396385 18053765220974637849 17267807515504810315 14909934399095327723 7836315049866880057 5062201075891088555 15186603227673265765 8666321535600694273 7552220533092531223 4209917525568042183 12629752576704126749 995769582693277325 2987308748079831975 8961926244239495935 8439034659008936309 6870359903317257311 2164335636242220417 6493006908726661461 1032276652470432787 3096829957411298491 9290489872233895673 9424725542992135713 9827432555266855523 11035553592091014963 14659916702563493393 7086261960271376947 2812041807104579325 8436125421313738185 6861632190231662959 2138152496985437391 6414457490956312373 796628399159385813 2389885197478157439 7169655592434472327 3062222703593865485 9186668110781596455 9113260258635237849 8893036702196162141 8232366032878934827 6250354024927252995 304318001072207569 912954003216623017 2738862009649869051 8216586028949607163 6203014013139269993 162297965708258363 486893897124775189 1460681691374325777 4382045074122977351 13146135222368932183 2544917519687693517 7634752559063080861 4457513603479690967 13372540810439072911 3224134283898115621 9672402851694346863 10570464481373489073 13264649370410915813 2900459963813644227 8701379891440932811 7657395600613247017 4525442728130189745 13576328184390569235 3835496405752604483 11506489217257813569 16072723578063889091 11324682586772564141 15527303686608141017 9688422912405319839 10618524663506408031 13408829916809672677 3333001603009915109 9999004809029745327 11550270353379684375 16204066986429501629 11718712811869401655 16709394361898653449 13234694938276857325 2810596667411468763 8431790002234406419 6848625932993667841 2099133725271452217 6297401175814356651 445459453733518347 1336378361200555161 4009135083601665483 12027405250804996549 17635471678705438241 16012926888697211511 11145292518672531431 14989133482308042877 8073912299505025709 5774992824805525511 17324978474416576543 15081447275830626517 8350853680072776319 6605816966508777441 1370706825816780917 4112120477450342771 12336361432351028443 115596149633982297 346788448901947201 1040365346705841603 3121096040117524819 9363288120352574577 9643120287348172115 10482616788334964829 13001106291295343081 2109830726466926031 6329492179400778223 541732464492783253 1625197393478350069 4875592180435050207 14626776541305150631 6986841476496348781 2513780355779494727 7541341067338484281 4177279128305901437 12531837384917704331 702024007334009891 2106072022002029873 6318216066006089929 507904124308718171 1523712372926154523 4571137118778463689 13713411356335391067 4246745921587070069 12740237764761210417 1327225146864528039 3981675440593584247 11945026321780752941 17388334891632707517 15271516527479019319 8921061435017954735 8316440231344312709 6502576620323386511 1060985787260608017 3182957361781824261 9548872085345472803 10199872182326866923 12152872473271049353 18011873346103596753 17142131890891687027 14532907525255957859 6705234428348770465 1668959211336759779 5006877634010279437 15020632902030838521 8168410558673412351 6058487602310685567 18175462806932056901 17632900273377067781 16005212672712100111 11122149870717197111 14919705538442039837 7865628467907016279 5150141330011497321 15450423990034492173 9457783822684373307 9926607394343568435 11333078109321153889 15552490254253910361 9763982615342627851 10845203772318331947 14088867243245444345 5373113582317229803 16119340746951689509 11464534093435965505 15946858206598344919 10947086472375931655 14394515343418243549 6290057882835627725 423429574797331559 1270288724391994687 3810866173175984181 11432598519527952543 15851051484874306113 10659666307203815317 13532254847901894355 3703276396286579963 11109829188859740089 14882743492869668961 7754742331189903651 4817482919860159347 14452448759580478161 6463858131322331251 944830320257442237 2834490960772326921 8503472882316980783 7063674573241390863 2744279646014621173 8232838938043863829 6251772740422039871 308574147556568007 925722442669704141 2777167328009112423 8331501984027337369 6547761878372460701 1196541561407830507 3589624684223491651 10768874052670475153 13859878084301874153 4686146105486519227 14058438316459557691 5281826801959569961 15845480405878709883 10642953070217026517 13482115136941528145 3552857263405481223 10658571790216443799 13528971296939779981 3693425743400237021 11080277230200711063 14794087616892581583 7488774703258641637 4019580036066373295 12058740108199119985 17729476250887808549 16294940605244322435 11991333668313864203 17527256931232041193 15688282646277020657 10171359791411958739 12067335300526324611 17755261827869422337 16372297336189163779 12223403861148388205 18223467509735613209 17776914381787736415 16437254997944106143 12418276846413215397 361342391820543269 1084027175461629807 3252081526384889431 9756244579154668413 10821989663754453623 14019224917553809353 5164186605242325037 15492559815726975131 9584191299761822291 10305829825575915457 12470745403018195065 518748061635481963 1556244184906445899 4668732554719337817 14006197664158013451 5125104845054937221 15375314535164811873 9232455458075332407 9250622300516445735 9305122827839785789 9468624409809806061 9959129155719866567 11430643393450048095 15845186106640592789 10642070172502675135 13479466443798473889 3544911183976318645 10634733551928955955 13457456582077316379 3478881598812846105 10436644796438538625 12863190315606064259 1696082799399089555 5088248398197268785 15264745194591806355 8900747436356315933 8255498235359396393 6319750632368637583 512507823396361263 1537523470189083989 4612570410567252277 13837711231701756831 4619645547686167271 13858936643058501933 4683321781756402567 14049965345269207801 5256407888388520381 15769223665165561163 10414182848077580387 12795804470523189745 1493925264150466313 4481775792451398939 13445327377354196827 3442493984643487369 10327481953930462107 12535701788081834805 713617216826401393 2140851650479204199 6422554951437612727 820920780603286765 2462762341809860605 7388287025429581815 3718117002579193839 11154351007737581637 15016308949503193295 8155438701090476753 6019572029561878853 18058716088685636579 17282660118637806635 14954492208494316873 7969988478063847697 5463221360481991475 16389664081445974435 12275504096918820193 18379768217046908963 18245816503721623757 17843961363745768249 16638395943818201535 13021699684035501503 2171610904687401477 6514832714062204741 1097754068477062607 3293262205431187831 9879786616293563613 11192615775171139223 15131103251803866153 8499821607992495437 7052720750267934715 2711418177094252659 8134254531282758177 5956019520138723225 17868058560416169675 16710687533829405803 13238574454069114297 2822235214788239659 8466705644364719077 6953372859384605825 2413374504444265879 7240123513332797767 3273626466288841885 9820879398866525965 11015894122890026279 14600938294960527231 6909326737462478581 _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _"
           , " 13899582972607596060"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374 375 376 377 378 379 380 381 382 383 384 385 386 387 388 389 390 391 392 393 394 395 396 397 398 399 400 401 402 403 404 405 406 407 408 409 410 411 412 413 414 415 416 417 418 419 420 421 422 423 424 425 426 427 428 429 430 431 432 433 434 435 436 437 438 439 440 441 442 443 444 445 446 447 448 449"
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
           , " 1000003 1000004 2000006 2000007 1000008000015 1000008000016 1000009000018 1000009000019 1000012000046000057 1000012000046000058 1000012000047000060 1000012000047000061 1000013000053000069 1000013000053000070 1000013000054000072 1000013000054000073 18003857205441896859 18003857205441896860 18003857205442896862 18003857205442896863 18003858205448896871 18003858205448896872 18003858205449896874 18003858205449896875 681548433104784321 681548433104784322 681548433105784324 681548433105784325 681549433111784333 681549433111784334 681549433112784336 681549433112784337 18071213810581348275 18071213810581348276 18071213810582348278 18071213810582348279 18071214810588348287 18071214810588348288 18071214810589348290 18071214810589348291 8426144586366188553 8426144586366188554 8426144586367188556 8426144586367188557 8426145586373188565 8426145586373188566 8426145586374188568 8426145586374188569 11766589677575754379 11766589677575754380 11766589677576754382 11766589677576754383 11766590677582754391 11766590677582754392 11766590677583754394 11766590677583754395 1335058675456965265 1335058675456965266 1335058675457965268 1335058675457965269 1335059675463965277 1335059675463965278 1335059675464965280 1335059675464965281 17471797410296791075 17471797410296791076 17471797410297791078 17471797410297791079 17471798410303791087 17471798410303791088 17471798410304791090 17471798410304791091 17176286020192278873 17176286020192278874 17176286020193278876 17176286020193278877 17176287020199278885 17176287020199278886 17176287020200278888 17176287020200278889 3292964090984078971 3292964090984078972 3292964090985078974 3292964090985078975 3292965090991078983 3292965090991078984 3292965090992078986 3292965090992078987 9791801312485161569 9791801312485161570 9791801312486161572 9791801312486161573 9791802312492161581 9791802312492161582 9791802312493161584 9791802312493161585 4785669889713886099 4785669889713886100 4785669889714886102 4785669889714886103 4785670889720886111 4785670889720886112 4785670889721886114 4785670889721886115 9538203938885816233 9538203938885816234 9538203938886816236 9538203938886816237 9538204938892816245 9538204938892816246 9538204938893816248 9538204938893816249 12488803782495466859 12488803782495466860 12488803782496466862 12488803782496466863 12488804782502466871 12488804782502466872 12488804782503466874 12488804782503466875 9129390900040784689 9129390900040784690 9129390900041784692 9129390900041784693 9129391900047784701 9129391900047784702 9129391900048784704 9129391900048784705 14965681185499286019 14965681185499286020 14965681185500286022 14965681185500286023 14965682185506286031 14965682185506286032 14965682185507286034 14965682185507286035 12742761799297658617 12742761799297658618 12742761799298658620 12742761799298658621 12742762799304658629 12742762799304658630 12742762799305658632 12742762799305658633 11582404382808262491 11582404382808262492 11582404382809262494 11582404382809262495 11582405382815262503 11582405382815262504 11582405382816262506 11582405382816262507 6227311289139375361 6227311289139375362 6227311289140375364 6227311289140375365 6227312289146375373 6227312289146375374 6227312289147375376 6227312289147375377 5319705077546390387 5319705077546390388 5319705077547390390 5319705077547390391 5319706077553390399 5319706077553390400 5319706077554390402 5319706077554390403 13087208115152045897 13087208115152045898 13087208115153045900 13087208115153045901 13087209115159045909 13087209115159045910 13087209115160045912 13087209115160045913 2879509339194098763 2879509339194098764 2879509339195098766 2879509339195098767 2879510339201098775 2879510339201098776 2879510339202098778 2879510339202098779 674571129087590353 674571129087590354 674571129088590356 674571129088590357 674572129094590365 674572129094590366 674572129095590368 674572129095590369 13615524566772277219 13615524566772277220 13615524566773277222 13615524566773277223 13615525566779277231 13615525566779277232 13615525566780277234 13615525566780277235 6165807883818510489 6165807883818510490 6165807883819510492 6165807883819510493 6165808883825510501 6165808883825510502 6165808883826510504 6165808883826510505 3174615744356883515 3174615744356883516 3174615744357883518 3174615744357883519 3174616744363883527 3174616744363883528 3174616744364883530 3174616744364883531 15400105997630743457 15400105997630743458 15400105997631743460 15400105997631743461 15400106997637743469 15400106997637743470 15400106997638743472 15400106997638743473 18035231833189474131 18035231833189474132 18035231833190474134 18035231833190474135 18035232833196474143 18035232833196474144 18035232833197474146 18035232833197474147 15938494587381768937 15938494587381768938 15938494587382768940 15938494587382768941 15938495587388768949 15938495587388768950 15938495587389768952 15938495587389768953 3120869267239534379 3120869267239534380 3120869267240534382 3120869267240534383 3120870267246534391 3120870267246534392 3120870267247534394 3120870267247534395 4127235933066553457 4127235933066553458 4127235933067553460 4127235933067553461 4127236933073553469 4127236933073553470 4127236933074553472 4127236933074553473 11689221725037199811 11689221725037199812 11689221725038199814 11689221725038199815 11689222725044199823 11689222725044199824 11689222725045199826 11689222725045199827 17241805474842330681 17241805474842330682 17241805474843330684 17241805474843330685 17241806474849330693 17241806474849330694 17241806474850330696 17241806474850330697 109222690414894363 109222690414894364 109222690415894366 109222690415894367 109223690421894375 109223690421894376 109223690422894378 109223690422894379 846433531392564801 846433531392564802 846433531393564804 846433531393564805 846434531399564813 846434531399564814 846434531400564816 846434531400564817 8218881996242794291 8218881996242794292 8218881996243794294 8218881996243794295 8218882996249794303 8218882996249794304 8218882996250794306 8218882996250794307 16171090713465528969 16171090713465528970 16171090713466528972 16171090713466528973 16171091713472528981 16171091713472528982 16171091713473528984 16171091713473528985 4948716001786488331 4948716001786488332 4948716001787488334 4948716001787488335 4948717001793488343 4948717001793488344 4948717001794488346 4948717001794488347 5368547358608889105 5368547358608889106 5368547358609889108 5368547358609889109 5368548358615889117 5368548358615889118 5368548358616889120 5368548358616889121 8536490274164862883 8536490274164862884 8536490274165862886 8536490274165862887 8536491274171862895 8536491274171862896 8536491274172862898 8536491274172862899 9362376484764010457 9362376484764010458 9362376484765010460 9362376484765010461 9362377484771010469 9362377484771010470 9362377484772010472 9362377484772010473 424966140090501627 424966140090501628 424966140091501630 424966140091501631 424967140097501639 424967140097501640 424967140098501642 424967140098501643 10771773874997927137 10771773874997927138 10771773874998927140 10771773874998927141 10771774875004927149 10771774875004927150 10771774875005927152 10771774875005927153 15455928596600134419 15455928596600134420 15455928596601134422 15455928596601134423 15455929596607134431 15455929596607134432 15455929596608134434 15455929596608134435 2507357902246905385 2507357902246905386 2507357902247905388 2507357902247905389 2507358902253905397 2507358902253905398 2507358902254905400 2507358902254905401 11182856715071863019 11182856715071863020 11182856715072863022 11182856715072863023 11182857715078863031 11182857715078863032 11182857715079863034 11182857715079863035 13837568435346179505 13837568435346179506 13837568435347179508 13837568435347179509 13837569435353179517 13837569435353179518 13837569435354179520 13837569435354179521 7242098149953415555 7242098149953415556 7242098149954415558 7242098149954415559 7242099149960415567 7242099149960415568 7242099149961415570 7242099149961415571 2939896790329011577 2939896790329011578 2939896790330011580 2939896790330011581 2939897790336011589 2939897790336011590 2939897790337011592 2939897790337011593 12113515143943889627 12113515143943889628 12113515143944889630 12113515143944889631 12113516143950889639 12113516143950889640 12113516143951889642 12113516143951889643 18373153027981680513 18373153027981680514 18373153027982680516 18373153027982680517 18373154027988680525 18373154027988680526 18373154027989680528 18373154027989680529 12242364092864334579 12242364092864334580 12242364092865334582 12242364092865334583 12242365092871334591 12242365092871334592 12242365092872334594 12242365092872334595 17201265458476977609 17201265458476977610 17201265458477977612 17201265458477977613 17201266458483977621 17201266458483977622 17201266458484977624 17201266458484977625 5914711301841287115 5914711301841287116 5914711301842287118 5914711301842287119 5914712301848287127 5914712301848287128 5914712301849287130 5914712301849287131 2919680109467810385 2919680109467810386 2919680109468810388 2919680109468810389 2919681109474810397 2919681109474810398 2919681109475810400 2919681109475810401 13003508685836857187 13003508685836857188 13003508685837857190 13003508685837857191 13003509685843857199 13003509685843857200 13003509685844857202 13003509685844857203 14523702356483766041 14523702356483766042 14523702356484766044 14523702356484766045 14523703356490766053 14523703356490766054 14523703356491766056 14523703356491766057 16575815873129818043 16575815873129818044 16575815873130818046 16575815873130818047 16575816873136818055 16575816873136818056 16575816873137818058 16575816873137818059 9757578582290900513 9757578582290900514 9757578582291900516 9757578582291900517 9757579582297900525 9757579582297900526 9757579582298900528 9757579582298900529 663064169293350611 663064169293350612 663064169294350614 663064169294350615 663065169300350623 663065169300350624 663065169301350626 663065169301350627 17389511442407766377 17389511442407766378 17389511442408766380 17389511442408766381 17389512442414766389 17389512442414766390 17389512442415766392 17389512442415766393 3440107836427412139 3440107836427412140 3440107836428412142 3440107836428412143 3440108836434412151 3440108836434412152 3440108836435412154 3440108836435412155 4301199900889920241 4301199900889920242 4301199900890920244 4301199900890920245 4301200900896920253 4301200900896920254 4301200900897920256 4301200900897920257 4935577840510009667 4935577840510009668 4935577840511009670 4935577840511009671 4935578840517009679 4935578840517009680 4935578840518009682 4935578840518009683 1249636877316203705 1249636877316203706 1249636877317203708 1249636877317203709 1249637877323203717 1249637877323203718 1249637877324203720 1249637877324203721 3842452529538488475 3842452529538488476 3842452529539488478 3842452529539488479 3842453529545488487 3842453529545488488 3842453529546488490 3842453529546488491 8266353377528852673 8266353377528852674 8266353377529852676 8266353377529852677 8266354377535852685 8266354377535852686 8266354377536852688 8266354377536852689 5775545187319844531 5775545187319844532 5775545187320844534 5775545187320844535 5775546187326844543 5775546187326844544 5775546187327844546 5775546187327844547 17071696461886425353 17071696461886425354 17071696461887425356 17071696461887425357 17071697461893425365 17071697461893425366 17071697461894425368 17071697461894425369 6459787495704181131 6459787495704181132 6459787495705181134 6459787495705181135 6459788495711181143 6459788495711181144 6459788495712181146 6459788495712181147 16354881615241342865 16354881615241342866 16354881615242342868 16354881615242342869 16354882615248342877 16354882615248342878 16354882615249342880 16354882615249342881 11490658152747179811 11490658152747179812 11490658152748179814 11490658152748179815 11490659152754179823 11490659152754179824 11490659152755179826 11490659152755179827 13827034147585865305 13827034147585865306 13827034147586865308 13827034147586865309 13827035147592865317 13827035147592865318 13827035147593865320 13827035147593865321 6013601060626445691 6013601060626445692 6013601060627445694 6013601060627445695 6013602060633445703 6013602060633445704 6013602060634445706 6013602060634445707 18426899461202624353 18426899461202624354 18426899461203624356 18426899461203624357 18426900461209624365 18426900461209624366 18426900461210624368 18426900461210624369 5024593546733757075 5024593546733757076 5024593546734757078 5024593546734757079 5024594546740757087 5024594546740757088 5024594546741757090 5024594546741757091 11682752094808898729 11682752094808898730 11682752094809898732 11682752094809898733 11682753094815898741 11682753094815898742 11682753094816898744 11682753094816898745 3952594081418493035 3952594081418493036 3952594081419493038 3952594081419493039 3952595081425493047 3952595081425493048 3952595081426493050 3952595081426493051 4639793917996167217 4639793917996167218 4639793917997167220 4639793917997167221 4639794918003167229 4639794918003167230 4639794918004167232 4639794918004167233 9980993199984838915 9980993199984838916 9980993199985838918 9980993199985838919 9980994199991838927 9980994199991838928 9980994199992838930 9980994199992838931 7433525264397544441 7433525264397544442 7433525264398544444 7433525264398544445 7433526264404544453 7433526264404544454 7433526264405544456 7433526264405544457 8765369378530279003 8765369378530279004 8765369378531279006 8765369378531279007 8765370378537279015 8765370378537279016 8765370378538279018 8765370378538279019 1952912625863807489 1952912625863807490 1952912625864807492 1952912625864807493 1952913625870807501 1952913625870807502 1952913625871807504 1952913625871807505 18029761276019491443 18029761276019491444 18029761276020491446 18029761276020491447 18029762276026491455 18029762276026491456 18029762276027491458 18029762276027491459 5601158751211099209 5601158751211099210 5601158751212099212 5601158751212099213 5601159751218099221 5601159751218099222 5601159751219099224 5601159751219099225 7184157184629615435 7184157184629615436 7184157184630615438 7184157184630615439 7184158184636615447 7184158184636615448 7184158184637615450 7184158184637615451 3023885615939237073 3023885615939237074 3023885615940237076 3023885615940237077 3023886615946237085 3023886615946237086 3023886615947237088 3023886615947237089 13165324246682058467 13165324246682058468 13165324246683058470 13165324246683058471 13165325246689058479 13165325246689058480 13165325246690058482 13165325246690058483 15730979660112594329 15730979660112594330 15730979660113594332 15730979660113594333 15730980660119594341 15730980660119594342 15730980660120594344 15730980660120594345 13441884543279690555 13441884543279690556 13441884543280690558 13441884543280690559 13441885543286690567 13441885543286690568 13441885543287690570 13441885543287690571 4823361054686111905 4823361054686111906 4823361054687111908 4823361054687111909 4823362054693111917 4823362054693111918 4823362054694111920 4823362054694111921 14118107070994542163 14118107070994542164 14118107070995542166 14118107070995542167 14118108071001542175 14118108071001542176 14118108071002542178 14118108071002542179 8635489444695527401 8635489444695527402 8635489444696527404 8635489444696527405 8635490444702527413 8635490444702527414 8635490444703527416 8635490444703527417 5154461061710480939 5154461061710480940 5154461061711480942 5154461061711480943 5154462061717480951 5154462061717480952 5154462061718480954 5154462061718480955 14509052448359693681 14509052448359693682 14509052448360693684 14509052448360693685 14509053448366693693 14509053448366693694 14509053448367693696 14509053448367693697 13338536601781584067 13338536601781584068 13338536601782584070 13338536601782584071 13338537601788584079 13338537601788584080 13338537601789584082 13338537601789584083 13678864118321496889 13678864118321496890 13678864118322496892 13678864118322496893 13678865118328496901 13678865118328496902 13678865118329496904 13678865118329496905 18234970713245471771 18234970713245471772 18234970713246471774 18234970713246471775 18234971713252471783 18234971713252471784 18234971713253471786 18234971713253471787 14072937098164863809 14072937098164863810 14072937098165863812 14072937098165863813 14072938098171863821 14072938098171863822 14072938098172863824 14072938098172863825 14603386362544399923 14603386362544399924 14603386362545399926 14603386362545399927 14603387362551399935 14603387362551399936 14603387362552399938 14603387362552399939 10886530099930738569 10886530099930738570 10886530099931738572 10886530099931738573 10886531099937738581 10886531099937738582 10886531099938738584 10886531099938738585 14830247535709965579 14830247535709965580 14830247535710965582 14830247535710965583 14830248535716965591 14830248535716965592 14830248535717965594 14830248535717965595 14681660705017661969 14681660705017661970 14681660705018661972 14681660705018661973 14681661705024661981 14681661705024661982 14681661705025661984 14681661705025661985 15928721639769018019 15928721639769018020 15928721639770018022 15928721639770018023 15928722639776018031 15928722639776018032 15928722639777018034 15928722639777018035 6918296739545638105 6918296739545638106 6918296739546638108 6918296739546638109 6918297739552638117 6918297739552638118 6918297739553638120 6918297739553638121 14703554679124746491 14703554679124746492 14703554679125746494 14703554679125746495 14703555679131746503 14703555679131746504 14703555679132746506 14703555679132746507 13683295153374503393 13683295153374503394 13683295153375503396 13683295153375503397 13683296153381503405 13683296153381503406 13683296153382503408 13683296153382503409 3617995060906551827 3617995060906551828 3617995060907551830 3617995060907551831 3617996060913551839 3617996060913551840 3617996060914551842 3617996060914551843 10106237932809106217 10106237932809106218 10106237932810106220 10106237932810106221 10106238932816106229 10106238932816106230 10106238932817106232 10106238932817106233 17596567316026425323 17596567316026425324 17596567316027425326 17596567316027425327 17596568316033425335 17596568316033425336 17596568316034425338 17596568316034425339 13679410800222050993 13679410800222050994 13679410800223050996 13679410800223050997 13679411800229051005 13679411800229051006 13679411800230051008 13679411800230051009 11516189101764585603 11516189101764585604 11516189101765585606 11516189101765585607"
           , " 0 101 2 103 4 105 6 107 8 109 10 111 12 113 14 115 16 117 18 119 20 121 22 123 24 125 26 127 28 129 30 131 32 133 34 135 36 137 38 139 40 141 42 143 44 145 46 147 48 149 50 151 52 153 54 155 56 157 58 159 60 161 62 163 64 165 66 167 68 169 70 171 72 173 74 175 76 177 78 179 80 181 82 183 84 185 86 187 88 189 90 191 92 193 94 195 96 197 98 199 100 201 102 203 104 205 106 207 108 209 110 211 112 213 114 215 116 217 118 219 120 221 122 223 124 225 126 227 128 229 130 231 132 233 134 235 136 237 138 239 140 241 142 243 144 245 146 247 148 249 150 251 152 253 154 255 156 257 158 259 160 261 162 263 164 265 166 267 168 269 170 271 172 273 174 275 176 277 178 279 180 281 182 283 184 285 186 287 188 289 190 291 192 293 194 295 196 297 198 299 200 301 202 303 204 305 206 307 208 309 210 311 212 313 214 315 216 317 218 319 220 321 222 323 224 325 226 327 228 329 230 331 232 333 234 335 236 337 238 339 240 341 242 343 244 345 246 347 248 349 250 351 252 353 254 355 256 357 258 359 260 361 262 363 264 365 266 367 268 369 270 371 272 373 274 375 276 377 278 379 280 381 282 383 284 385 286 387 288 389 290 391 292 393 294 395 296 397 298 399 300 401 302 403 304 405 306 407 308 409 310 411 312 413 314 415 316 417 318 419 320 421 322 423 324 425 326 427 328 429 330 431 332 433 334 435 336 437 338 439 340 441 342 443 344 445 346 447 348 449 350 451 352 453 354 455 356 457 358 459 360 461 362 463 364 465 366 467 368 469 370 471 372 473 374 475 376 477 378 479 380 481 382 483 384 485 386 487 388 489 390 491 392 493 394 495 396 497 398 499 400 501 402 503 404 505 406 507 408 509 410 511 412 513 414 515 416 517 418 519 420 521 422 523 424 525 426 527 428 529 430 531 432 533 434 535 436 537 438 539 440 541 442 543 444 545 446 547 448 549 450 551 452 553 454 555 456 557 458 559 460 561 462 563 464 565 466 567 468 569 470 571 472 573 474 575 476 577 478 579 480 581 482 583 484 585 486 587 488 589 490 591 492 593 494 595 496 597 498 599 500 601 502 603 504 605 506 607 508 609 510 611 512 613 514 615 516 617 518 619 520 621 522 623 524 625 526 627 528 629 530 631 532 633 534 635 536 637 538 639 540 641 542 643 544 645 546 647 548 649 550 651 552 653 554 655 556 657 558 659 560 661 562 663 564 665 566 667 568 669 570 671 572 673 574 675 576 677 578 679 580 681 582 683 584 685 586 687 588 689 590 691 592 693 594 695 596 697 598 699 600 701 602 703 604 705 606 707 608 709 610 711 612 713 614 715 616 717 618 719 620 721 622 723 624 725 626 727 628 729 630 731 632 733 634 735 636 737 638 739 640 741 642 743 644 745 646 747 648 749 650 751 652 753 654 755 656 757 658 759 660 761 662 763 664 765 666 767 668 769 670 771 672 773 674 775 676 777 678 779 680 781 682 783 684 785 686 787 688 789 690 791 692 793 694 795 696 797 698 799 700 801 702 803 704 805 706 807 708 809 710 811 712 813 714 815 716 817 718 819 720 821 722 823 724 825 726 827 728 829 730 831 732 833 734 835 736 837 738 839 740 841 742 843 744 845 746 847 748 849 750 851 752 853 754 855 756 857 758 859 760 861 762 863 764 865 766 867 768 869 770 871 772 873 774 875 776 877 778 879 780 881 782 883 784 885 786 887 788 889 790 891 792 893 794 895 796 897 798 899 800 901 802 903 804 905 806 907 808 909 810 911 812 913 814 915 816 917 818 919 820 921 822 923 824 925 826 927 828 929 830 931 832 933 834 935 836 937 838 939 840 941 842 943 844 945 846 947 848 949 850 951 852 953 854 955 856 957 858 959 860 961 862 963 864 965 866 967 868 969 870 971 872 973 874 975 876 977 878 979 880 981 882 983 884 985 886 987 888 989 890 991 892 993 894 995 896 997 898 999"
           , " 0 101 202 3 104 205 6 107 208 9 110 211 12 113 214 15 116 217 18 119 220 21 122 223 24 125 226 27 128 229 30 131 232 33 134 235 36 137 238 39 140 241 42 143 244 45 146 247 48 149 250 51 152 253 54 155 256 57 158 259 60 161 262 63 164 265 66 167 268 69 170 271 72 173 274 75 176 277 78 179 280 81 182 283 84 185 286 87 188 289 90 191 292 93 194 295 96 197 298 99 200 301 102 203 304 105 206 307 108 209 310 111 212 313 114 215 316 117 218 319 120 221 322 123 224 325 126 227 328 129 230 331 132 233 334 135 236 337 138 239 340 141 242 343 144 245 346 147 248 349 150 251 352 153 254 355 156 257 358 159 260 361 162 263 364 165 266 367 168 269 370 171 272 373 174 275 376 177 278 379 180 281 382 183 284 385 186 287 388 189 290 391 192 293 394 195 296 397 198 299 400 201 302 403 204 305 406 207 308 409 210 311 412 213 314 415 216 317 418 219 320 421 222 323 424 225 326 427 228 329 430 231 332 433 234 335 436 237 338 439 240 341 442 243 344 445 246 347 448 249 350 451 252 353 454 255 356 457 258 359 460 261 362 463 264 365 466 267 368 469 270 371 472 273 374 475 276 377 478 279 380 481 282 383 484 285 386 487 288 389 490 291 392 493 294 395 496 297 398 499 300 401 502 303 404 505 306 407 508 309 410 511 312 413 514 315 416 517 318 419 520 321 422 523 324 425 526 327 428 529 330 431 532 333 434 535 336 437 538 339 440 541 342 443 544 345 446 547 348 449 550 351 452 553 354 455 556 357 458 559 360 461 562 363 464 565 366 467 568 369 470 571 372 473 574 375 476 577 378 479 580 381 482 583 384 485 586 387 488 589 390 491 592 393 494 595 396 497 598 399 500 601 402 503 604 405 506 607 408 509 610 411 512 613 414 515 616 417 518 619 420 521 622 423 524 625 426 527 628 429 530 631 432 533 634 435 536 637 438 539 640 441 542 643 444 545 646 447 548 649 450 551 652 453 554 655 456 557 658 459 560 661 462 563 664 465 566 667 468 569 670 471 572 673 474 575 676 477 578 679 480 581 682 483 584 685 486 587 688 489 590 691 492 593 694 495 596 697 498 599 700 501 602 703 504 605 706 507 608 709 510 611 712 513 614 715 516 617 718 519 620 721 522 623 724 525 626 727 528 629 730 531 632 733 534 635 736 537 638 739 540 641 742 543 644 745 546 647 748 549 650 751 552 653 754 555 656 757 558 659 760 561 662 763 564 665 766 567 668 769 570 671 772 573 674 775 576 677 778 579 680 781 582 683 784 585 686 787 588 689 790 591 692 793 594 695 796 597 698 799 600 701 802 603 704 805 606 707 808 609 710 811 612 713 814 615 716 817 618 719 820 621 722 823 624 725 826 627 728 829 630 731 832 633 734 835 636 737 838 639 740 841 642 743 844 645 746 847 648 749 850 651 752 853 654 755 856 657 758 859 660 761 862 663 764 865 666 767 868 669 770 871 672 773 874 675 776 877 678 779 880 681 782 883 684 785 886 687 788 889 690 791 892 693 794 895 696 797 898 699 800 901 702 803 904 705 806 907 708 809 910 711 812 913 714 815 916 717 818 919 720 821 922 723 824 925 726 827 928 729 830 931 732 833 934 735 836 937 738 839 940 741 842 943 744 845 946 747 848 949 750 851 952 753 854 955 756 857 958 759 860 961 762 863 964 765 866 967 768 869 970 771 872 973 774 875 976 777 878 979 780 881 982 783 884 985 786 887 988 789 890 991 792 893 994 795 896 997 798 899 1000 801 902 1003 804 905 1006 807 908 1009 810 911 1012 813 914 1015 816 917 1018 819 920 1021 822 923 1024 825 926 1027 828 929 1030 831 932 1033 834 935 1036 837 938 1039 840 941 1042 843 944 1045 846 947 1048 849 950 1051 852 953 1054 855 956 1057 858 959 1060 861 962 1063 864 965 1066 867 968 1069 870 971 1072 873 974 1075 876 977 1078 879 980 1081 882 983 1084 885 986 1087 888 989 1090 891 992 1093 894 995 1096 897 998 1099"
           , " 1000003 1000004 2000008 4000012 3000019000031 3000020000035 4000027000045 4000027000046 4000039000127000140 4000039000129000144 4000041000139000157 4000041000140000161 6000058000189000207 6000058000189000208 6000058000190000212 6000058000192000216 14235974937195174025 14235974937196174029 14235975937203174039 14235975937203174040 15235985937235174074 15235985937237174078 15235987937247174091 15235987937248174095 717763802810941933 717763802810941934 717763802811941938 717763802813941942 717766802828941961 717766802829941965 717767802836941975 717767802836941976 7144232311833447370 7144232311835447374 7144234311845447387 7144234311846447391 9144251311895447437 9144251311895447438 9144251311896447442 9144251311898447446 6346385673890671747 6346385673891671751 6346386673898671761 6346386673898671762 7346396673930671796 7346396673932671800 7346398673942671813 7346398673943671817 4885784864716943451 4885784864716943452 4885784864717943456 4885784864719943460 4885787864734943479 4885787864735943483 4885788864742943493 4885788864742943494 17333490899591368340 17333490899593368344 17333492899603368357 17333492899604368361 886765825943816791 886765825943816792 886765825944816796 886765825946816800 15051877002784717665 15051877002785717669 15051878002792717679 15051878002792717680 16051888002824717714 16051888002826717718 16051890002836717731 16051890002837717735 5740679369751597173 5740679369751597174 5740679369752597178 5740679369754597182 5740682369769597201 5740682369770597205 5740683369777597215 5740683369777597216 49112999247685986 49112999249685990 49114999259686003 49114999260686007 2049131999309686053 2049131999309686054 2049131999310686058 2049131999312686062 28024732168346443 28024732169346447 28025732176346457 28025732176346458 1028035732208346492 1028035732210346496 1028037732220346509 1028037732221346513 3769106709865479859 3769106709865479860 3769106709866479864 3769106709868479868 3769109709883479887 3769109709884479891 3769110709891479901 3769110709891479902 9481106979152052124 9481106979154052128 9481108979164052141 9481108979165052145 11481125979214052191 11481125979214052192 11481125979215052196 11481125979217052200 17591582607182667897 17591582607183667901 17591583607190667911 17591583607190667912 144849533513116330 144849533515116334 144851533525116347 144851533526116351 8133613949530060221 8133613949530060222 8133613949531060226 8133613949533060230 8133616949548060249 8133616949549060253 8133617949556060263 8133617949556060264 11719709524885895994 11719709524887895998 11719711524897896011 11719711524898896015 13719728524947896061 13719728524947896062 13719728524948896066 13719728524950896070 3779314991908288211 3779314991909288215 3779315991916288225 3779315991916288226 4779325991948288260 4779325991950288264 4779327991960288277 4779327991961288281 12301376003855778635 12301376003855778636 12301376003856778640 12301376003858778644 12301379003873778663 12301379003874778667 12301380003881778677 12301380003881778678 2708283765023138660 2708283765025138664 2708285765035138677 2708285765036138681 4708302765085138727 4708302765085138728 4708302765086138732 4708302765088138736 6826110955465051601 6826110955466051605 6826111955473051615 6826111955473051616 7826121955505051650 7826121955507051654 7826123955517051667 7826123955518051671 5580154198694757317 5580154198694757318 5580154198695757322 5580154198697757326 5580157198712757345 5580157198713757349 5580158198720757359 5580158198720757360 16410154140448880466 16410154140450880470 16410156140460880483 16410156140461880487 18410173140510880533 18410173140510880534 18410173140511880538 18410173140513880542 8850589695379841307 8850589695380841311 8850590695387841321 8850590695387841322 9850600695419841356 9850600695421841360 9850602695431841373 9850602695432841377 15571647805983925283 15571647805983925284 15571647805984925288 15571647805986925292 15571650806001925311 15571650806002925315 15571651806009925325 15571651806009925326 8638351941325990892 8638351941327990896 8638353941337990909 8638353941338990913 10638370941387990959 10638370941387990960 10638370941388990964 10638370941390990968 17975242927047612777 17975242927048612781 17975243927055612791 17975243927055612792 528509853378061210 528509853380061214 528511853390061227 528511853391061231 14221214842750385293 14221214842750385294 14221214842751385298 14221214842753385302 14221217842768385321 14221217842769385325 14221218842776385335 14221218842776385336 2417223566780523434 2417223566782523438 2417225566792523451 2417225566793523455 4417242566842523501 4417242566842523502 4417242566843523506 4417242566845523510 16929426808526154787 16929426808527154791 16929427808534154801 16929427808534154802 17929437808566154836 17929437808568154840 17929439808578154853 17929439808579154857 14673759918515328827 14673759918515328828 14673759918516328832 14673759918518328836 14673762918533328855 14673762918534328859 14673763918541328869 14673763918541328870 13325007494889110324 13325007494891110328 13325009494901110341 13325009494902110345 15325026494951110391 15325026494951110392 15325026494952110396 15325026494954110400 15555685689937652033 15555685689938652037 15555686689945652047 15555686689945652048 16555696689977652082 16555696689979652086 16555698689989652099 16555698689990652103 16911861284014215701 16911861284014215702 16911861284015215706 16911861284017215710 16911864284032215729 16911864284033215733 16911865284040215743 16911865284040215744 14839835445781304898 14839835445783304902 14839837445793304915 14839837445794304919 16839854445843304965 16839854445843304966 16839854445844304970 16839854445846304974 1427728708809529835 1427728708810529839 1427729708817529849 1427729708817529850 2427739708849529884 2427739708851529888 2427741708861529901 2427741708862529905 9898034889823511187 9898034889823511188 9898034889824511192 9898034889826511196 9898037889841511215 9898037889842511219 9898038889849511229 9898038889849511230 6882615478120178492 6882615478122178496 6882617478132178509 6882617478133178513 8882634478182178559 8882634478182178560 8882634478183178564 8882634478185178568 452275252733883225 452275252734883229 452276252741883239 452276252741883240 1452286252773883274 1452286252775883278 1452288252785883291 1452288252786883295 17342216636076025437 17342216636076025438 17342216636077025442 17342216636079025446 17342219636094025465 17342219636095025469 17342220636102025479 17342220636102025480 8943723667863532826 8943723667865532830 8943725667875532843 8943725667876532847 10943742667925532893 10943742667925532894 10943742667926532898 10943742667928532902 4769755386967235699 4769755386968235703 4769756386975235713 4769756386975235714 5769766387007235748 5769766387009235752 5769768387019235765 5769768387020235769 13084950523275254827 13084950523275254828 13084950523276254832 13084950523278254836 13084953523293254855 13084953523294254859 13084954523301254869 13084954523301254870 17230407838849574404 17230407838851574408 17230409838861574421 17230409838862574425 783682765202022855 783682765202022856 783682765203022860 783682765205022864 12087769915597766065 12087769915598766069 12087770915605766079 12087770915605766080 13087780915637766114 13087780915639766118 13087782915649766131 13087782915650766135 4832655175892159333 4832655175892159334 4832655175893159338 4832655175895159342 4832658175910159361 4832658175911159365 4832659175918159375 4832659175918159376 14108209332507670066 14108209332509670070 14108211332519670083 14108211332520670087 16108228332569670133 16108228332569670134 16108228332570670138 16108228332572670142 7883028202392819131 7883028202393819135 7883029202400819145 7883029202400819146 8883039202432819180 8883039202434819184 8883041202444819197 8883041202445819201 1349386444538669571 1349386444538669572 1349386444539669576 1349386444541669580 1349389444556669599 1349389444557669603 1349390444564669613 1349390444564669614 15163744149607298444 15163744149609298448 15163746149619298461 15163746149620298465 17163763149669298511 17163763149669298512 17163763149670298516 17163763149672298520 4724090547816685129 4724090547817685133 4724091547824685143 4724091547824685144 5724101547856685178 5724101547858685182 5724103547868685195 5724103547869685199 3800387886393852717 3800387886393852718 3800387886394852722 3800387886396852726 3800390886411852745 3800390886412852749 3800391886419852759 3800391886419852760 5073529870195629962 5073529870197629966 5073531870207629979 5073531870208629983 7073548870257630029 7073548870257630030 7073548870258630034 7073548870260630038 55146649866770371 55146649867770375 55147649874770385 55147649874770386 1055157649906770420 1055157649908770424 1055159649918770437 1055159649919770441 9054382533847876123 9054382533847876124 9054382533848876128 9054382533850876132 9054385533865876151 9054385533866876155 9054386533873876165 9054386533873876166 13835893881472431060 13835893881474431064 13835895881484431077 13835895881485431081 15835912881534431127 15835912881534431128 15835912881535431132 15835912881537431136 2451062710682057505 2451062710683057509 2451063710690057519 2451063710690057520 3451073710722057554 3451073710724057558 3451075710734057571 3451075710735057575 13842420385735196597 13842420385735196598 13842420385736196602 13842420385738196606 13842423385753196625 13842423385754196629 13842424385761196639 13842424385761196640 10713378632681391906 10713378632683391910 10713380632693391923 10713380632694391927 12713397632743391973 12713397632743391974 12713397632744391978 12713397632746391982 13544314962085635211 13544314962086635215 13544315962093635225 13544315962093635226 14544325962125635260 14544325962127635264 14544327962137635277 14544327962138635281 17783462152015719027 17783462152015719028 17783462152016719032 17783462152018719036 17783465152033719055 17783465152034719059 17783466152041719069 17783466152041719070 9665156776797958876 9665156776799958880 9665158776809958893 9665158776810958897 11665175776859958943 11665175776859958944 11665175776860958948 11665175776862958952 6329010432966363705 6329010432967363709 6329011432974363719 6329011432974363720 7329021433006363754 7329021433008363758 7329023433018363771 7329023433019363775 6425652268299641597 6425652268299641598 6425652268300641602 6425652268302641606 6425655268317641625 6425655268318641629 6425656268325641639 6425656268325641640 10501634756245213946 10501634756247213950 10501636756257213963 10501636756258213967 12501653756307214013 12501653756307214014 12501653756308214018 12501653756310214022 761125193050549779 761125193051549783 761126193058549793 761126193058549794 1761136193090549828 1761136193092549832 1761138193102549845 1761138193103549849 14373057004557318411 14373057004557318412 14373057004558318416 14373057004560318420 14373060004575318439 14373060004576318443 14373061004583318453 14373061004583318454 9884086281999971492 9884086282001971496 9884088282011971509 9884088282012971513 11884105282061971559 11884105282061971560 11884105282062971564 11884105282064971568 10532334176229822865 10532334176230822869 10532335176237822879 10532335176237822880 11532345176269822914 11532345176271822918 11532347176281822931 11532347176282822935 12334019277690142469 12334019277690142470 12334019277691142474 12334019277693142478 12334022277708142497 12334022277709142501 12334023277716142511 12334023277716142512 13789781558163421458 13789781558165421462 13789783558175421475 13789783558176421479 15789800558225421525 15789800558225421526 15789800558226421530 15789800558228421534 6849601005032068699 6849601005033068703 6849602005040068713 6849602005040068714 7849612005072068748 7849612005074068752 7849614005084068765 7849614005085068769 12994985532234601443 12994985532234601444 12994985532235601448 12994985532237601452 12994988532252601471 12994988532253601475 12994989532260601485 12994989532260601486 16740319693826845484 16740319693828845488 16740321693838845501 16740321693839845505 293594620179293935 293594620179293936 293594620180293940 293594620182293944 15569033066976913193 15569033066977913197 15569034066984913207 15569034066984913208 16569044067016913242 16569044067018913246 16569046067028913259 16569046067029913263 8886233310576629197 8886233310576629198 8886233310577629202 8886233310579629206 8886236310594629225 8886236310595629229 8886237310602629239 8886237310602629240 6180406827295670122 6180406827297670126 6180408827307670139 6180408827308670143 8180425827357670189 8180425827357670190 8180425827358670194 8180425827360670198 1901478693391724387 1901478693392724391 1901479693399724401 1901479693399724402 2901489693431724436 2901489693433724440 2901491693443724453 2901491693444724457 12022566029417492731 12022566029417492732 12022566029418492736 12022566029420492740 12022569029435492759 12022569029436492763 12022570029443492773 12022570029443492774 14434089675676956788 14434089675678956792 14434091675688956805 14434091675689956809 16434108675738956855 16434108675738956856 16434108675739956860 16434108675741956864 9023032365683831041 9023032365684831045 9023033365691831055 9023033365691831056 10023043365723831090 10023043365725831094 10023045365735831107 10023045365736831111 148934696031836501 148934696031836502 148934696032836506 148934696034836510 148937696049836529 148937696050836533 148938696057836543 148938696057836544 131222793797762050 131222793799762054 131224793809762067 131224793810762071 2131241793859762117 2131241793859762118 2131241793860762122 2131241793862762126 3611032110668331819 3611032110669331823 3611033110676331833 3611033110676331834 4611043110708331868 4611043110710331872 4611045110720331885 4611045110721331889 114727782273750611 114727782273750612 114727782274750616 114727782276750620 114730782291750639 114730782292750643 114731782299750653 114731782299750654 11825100697851752060 11825100697853752064 11825102697863752077 11825102697864752081 13825119697913752127 13825119697913752128 13825119697914752132 13825119697916752136 9019561264203474201 9019561264204474205 9019562264211474215 9019562264211474216 10019572264243474250 10019572264245474254 10019574264255474267 10019574264256474271 15471670965856021405 15471670965856021406 15471670965857021410 15471670965859021414 15471673965874021433 15471673965875021437 15471674965882021447 15471674965882021448 12851173022834037978 12851173022836037982 12851175022846037995 12851175022847037999 14851192022896038045 14851192022896038046 14851192022897038050 14851192022899038054 2730404504969243571 2730404504970243575 2730405504977243585 2730405504977243586 3730415505009243620 3730415505011243624 3730417505021243637 3730417505022243641 17429224770922633707 17429224770922633708 17429224770923633712 17429224770925633716 17429227770940633735 17429227770941633739 17429228770948633749 17429228770948633750 4047798992718384964 4047798992720384968 4047800992730384981 4047800992731384985 6047817992780385031 6047817992780385032 6047817992781385036 6047817992783385040 15751439465764194673 15751439465765194677 15751440465772194687 15751440465772194688 16751450465804194722 16751450465806194726 16751452465816194739 16751452465817194743 14426838948372094629 14426838948372094630 14426838948373094634 14426838948375094638 14426841948390094657 14426841948391094661 14426842948398094671 14426842948398094672 1283527952609787890 1283527952611787894 1283529952621787907 1283529952622787911 3283546952671787957 3283546952671787958 3283546952672787962 3283546952674787966 17911451272093164283 17911451272094164287 17911452272101164297 17911452272101164298 464718198423612716 464718198425612720 464720198435612733 464720198436612737 11215892317022527939 11215892317022527940 11215892317023527944 11215892317025527948 11215895317040527967 11215895317041527971 11215896317048527981 11215896317048527982 14420016892392230092 14420016892394230096 14420018892404230109 14420018892405230113 16420035892454230159 16420035892454230160 16420035892455230164 16420035892457230168 11063257529521533961 11063257529522533965 11063258529529533975 11063258529529533976 12063268529561534010 12063268529563534014 12063270529573534027 12063270529574534031 3092151540346664045 3092151540346664046 3092151540347664050 3092151540349664054 3092154540364664073 3092154540365664077 3092155540372664087 3092155540372664088 10894739647906808650 10894739647908808654 10894741647918808667 10894741647919808671 12894758647968808717 12894758647968808718 12894758647969808722 12894758647971808726 6715890712194396931 6715890712195396935 6715891712202396945 6715891712202396946 7715901712234396980 7715901712236396984 7715903712246396997 7715903712247397001 4302063228783698907 4302063228783698908 4302063228784698912 4302063228786698916 4302066228801698935 4302066228802698939 4302067228809698949 4302067228809698950 4269117138589419796 4269117138591419800 4269119138601419813 4269119138602419817 6269136138651419863 6269136138651419864 6269136138652419868 6269136138654419872 10525868571009010401 10525868571010010405 10525869571017010415 10525869571017010416 11525879571049010450 11525879571051010454 11525881571061010467 11525881571062010471 3069827447906770677 3069827447906770678 3069827447907770682 3069827447909770686 3069830447924770705 3069830447925770709 3069831447932770719 3069831447932770720 7295656665776583906 7295656665778583910 7295658665788583923 7295658665789583927 9295675665838583973 9295675665838583974 9295675665839583978 9295675665841583982 1832500790546865611 1832500790547865615 1832501790554865625 1832501790554865626 2832511790586865660 2832511790588865664 2832513790598865677 2832513790599865681 6288879062120408627 6288879062120408628 6288879062121408632 6288879062123408636 6288882062138408655 6288882062139408659 6288883062146408669 6288883062146408670 1045698387353196060 1045698387355196064 1045700387365196077 1045700387366196081 3045717387415196127 3045717387415196128 3045717387416196132 3045717387418196136 3057304248032822265 3057304248033822269 3057305248040822279 3057305248040822280 4057315248072822314 4057315248074822318 4057317248084822331 4057317248085822335 4954513298133631037 4954513298133631038 4954513298134631042 4954513298136631046 4954516298151631065 4954516298152631069 4954517298159631079 4954517298159631080 13404674245638109882 13404674245640109886 13404676245650109899 13404676245651109903"
           , " 1000003 1000004 2000008 4000015 3000022000043 3000026000056 7000051000096 7000057000115 7000078000286000353 7000078000294000378 7000086000343000454 7000086000353000485 15000169000627000777 15000169000639000814 15000181000712000926 15000181000726000969 16250059123026281515 16250059123042281564 16250075123139281712 16250075123157281767 13803494049977730707 13803494049997730768 13803514050118730952 13803514050140731019 4444278613643353209 4444278613667353282 4444302613812353502 4444302613838353581 9997801540914802785 9997801540942802870 9997829541111803126 9997829541141803217 947840955309811923 947840955341812020 947872955534812312 947872955568812415 14501451882901261883 14501451882937261992 14501487883154262320 14501487883192262435 10915734695909452881 10915734695949453002 10915774696190453366 10915774696232453493 14022689550111351609 14022689550155351742 14022733550420352142 14022733550466352281 3495690771570812475 3495690771618812620 3495738771907813056 3495738771957813207 14602733626092711587 14602733626144711744 14602785626457712216 14602785626511712379 17891238636663879273 17891238636719879442 17891294637056879950 17891294637114880125 104881344086675537 104881344146675718 104941344507676262 104941344569676449 16579102450228437603 16579102450292437796 16579166450677438376 16579166450743438575 6792833157971234251 6792833158039234456 6792901158448235072 6792901158518235283 265798537002872001 265798537074872218 265870537507872870 265870537581873093 16926361318775220649 16926361318851220878 16926437319308221566 16926437319386221801 13991079327330546507 13991079327410546748 13991159327891547472 13991159327973547719 1758241962003792307 1758241962087792560 1758325962592793320 1758325962678793579 6039294760864895321 6039294760952895586 6039382761481896382 6039382761571896653 1806545395858141505 1806545395950141782 1806637396503142614 1806637396597142897 5595418366622260979 5595418366718261268 5595514367295262136 5595514367393262431 9362757001935507547 9362757002035507848 9362857002636508752 9362857002738509059 329025276127655473 329025276231655786 329129276856656726 329129276962657045 12096451911760902425 12096451911868902750 12096559912517903726 12096559912627904057 14648764087501658971 14648764087613659308 14648876088286660320 14648876088400660663 15969534649745354691 15969534649861355040 15969650650558356088 15969650650676356443 1726880549156617545 1726880549276617906 1727000549997618990 1727000550119619357 11047739111720313649 11047739111844314022 11047863112589315142 11047863112715315521 12103351487237262979 12103351487365263364 12103479488134264520 12103479488264264911 10977553976411407851 10977553976543408248 10977685977336409440 10977685977470409843 6172031566958893217 6172031567094893626 6172167567911894854 6172167568049895269 13046322056453038473 13046322056593038894 13046462057434040158 13046462057576040585 4557342985513602667 4557342985657603100 4557486986522604400 4557486986668604839 984977401618196691 984977401766197136 985125402655198472 985125402805198923 16884413096153647673 16884413096305648130 16884565097218649502 16884565097372649965 2865391438868690465 2865391439024690934 2865547439961692342 2865547440119692817 1918863824008945939 1918863824168946420 1919023825129947864 1919023825291948351 14346674240753540731 14346674240917541224 14346838241902542704 14346838242068543203 18312976034187043857 18312976034355044362 18313144035364045878 18313144035534046389 1847386303832535801 1847386304004536318 1847558305037537870 1847558305211538393 11748440000175963259 11748440000351963788 11748616001408965376 11748616001586965911 3282938270141455587 3282938270321456128 3283118271402457752 3283118271584458299 13504188594474862633 13504188594658863186 13504372595763864846 13504372595949865405 13038774864760355345 13038774864948355910 13038962866077357606 13038962866267358177 13168374728967063203 13168374729159063780 13168566730312065512 13168566730506066095 2256304925863004683 2256304926059005272 2256500927236007040 2256500927434007635 9728120269035595905 9728120269235596506 9728320270436598310 9728320270638598917 6816138466251537769 6816138466455538382 6816342467680540222 6816342467886540841 14280517159535236491 14280517159743237116 14280725160992238992 14280725161202239623 921879283361627123 921879283573627760 922091284846629672 922091285060630315 15102066039849813785 15102066040065814434 15102282041362816382 15102282041580817037 9743516163996204801 9743516164216205462 9743736165537207446 9743736165759208113 10709793583131537203 10709793583355537876 10710017584700539896 10710017584926540575 13351331707597928603 13351331707825929288 13351559709194931344 13351559709424932035 12424249750236100081 12424249750468100778 12424481751861102870 12424481752095103573 4619131801312940249 4619131801548940958 4619367802965943086 4619367803203943801 3350601228625807771 3350601228865808492 3350841230306810656 3350841230548811383 3545571280022648323 3545571280266649056 3545815281731651256 3545815281977651995 11220319121625880329 11220319121873881074 11220567123362883310 11220567123612884061 968633099633169649 968633099885170406 968885101398172678 968885101652173441 9669324031617993411 9669324031873994180 9669580033410996488 9669580033668997263 7417726009945283115 7417726010205283896 7417986011766286240 7417986012028287027 624881427410967649 624881427674968442 625145429259970822 625145429525971621 6373371406058257737 6373371406326258542 6373639407935260958 6373639408205261769 13303751656948631723 13303751657220632540 13304023658853634992 13304023659127635815 8605585562206370579 8605585562482371408 8605861564139373896 8605861564417374731 1656270645705918457 1656270645985919298 1656550647666921822 1656550647948922669 4958192551283657697 4958192551567658550 4958476553272661110 4958476553558661969 6621975195170605395 6621975195458606260 6622263197187608856 6622263197477609727 17923985101068345019 17923985101360345896 17924277103113348528 17924277103407349411 17041440636228365265 17041440636524366154 17041736638301368822 17041736638599369717 17896794468736553657 17896794469036554558 17897094470837557262 17897094471139558169"
           , " 1000003 1000004 2000008 4000015 3000022000043 3000026000056 7000051000096 7000057000115 7000078000286000353 7000078000294000378 7000086000343000454 7000086000353000485 15000169000627000777 15000169000639000814 15000181000712000926 15000181000726000969 16250059123026281515 16250059123042281564 16250075123139281712 16250075123157281767 13803494049977730707 13803494049997730768 13803514050118730952 13803514050140731019 4444278613643353209 4444278613667353282 4444302613812353502 4444302613838353581 9997801540914802785 9997801540942802870 9997829541111803126 9997829541141803217 947840955309811923 947840955341812020 947872955534812312 947872955568812415 14501451882901261883 14501451882937261992 14501487883154262320 14501487883192262435 10915734695909452881 10915734695949453002 10915774696190453366 10915774696232453493 14022689550111351609 14022689550155351742 14022733550420352142 14022733550466352281 3495690771570812475 3495690771618812620 3495738771907813056 3495738771957813207 14602733626092711587 14602733626144711744 14602785626457712216 14602785626511712379 17891238636663879273 17891238636719879442 17891294637056879950 17891294637114880125 104881344086675537 104881344146675718 104941344507676262 104941344569676449 16579102450228437603 16579102450292437796 16579166450677438376 16579166450743438575 6792833157971234251 6792833158039234456 6792901158448235072 6792901158518235283 265798537002872001 265798537074872218 265870537507872870 265870537581873093 16926361318775220649 16926361318851220878 16926437319308221566 16926437319386221801 13991079327330546507 13991079327410546748 13991159327891547472 13991159327973547719 1758241962003792307 1758241962087792560 1758325962592793320 1758325962678793579 6039294760864895321 6039294760952895586 6039382761481896382 6039382761571896653 1806545395858141505 1806545395950141782 1806637396503142614 1806637396597142897 5595418366622260979 5595418366718261268 5595514367295262136 5595514367393262431 9362757001935507547 9362757002035507848 9362857002636508752 9362857002738509059 329025276127655473 329025276231655786 329129276856656726 329129276962657045 12096451911760902425 12096451911868902750 12096559912517903726 12096559912627904057 14648764087501658971 14648764087613659308 14648876088286660320 14648876088400660663 15969534649745354691 15969534649861355040 15969650650558356088 15969650650676356443 1726880549156617545 1726880549276617906 1727000549997618990 1727000550119619357 11047739111720313649 11047739111844314022 11047863112589315142 11047863112715315521 12103351487237262979 12103351487365263364 12103479488134264520 12103479488264264911 10977553976411407851 10977553976543408248 10977685977336409440 10977685977470409843 6172031566958893217 6172031567094893626 6172167567911894854 6172167568049895269 13046322056453038473 13046322056593038894 13046462057434040158 13046462057576040585 4557342985513602667 4557342985657603100 4557486986522604400 4557486986668604839 984977401618196691 984977401766197136 985125402655198472 985125402805198923 16884413096153647673 16884413096305648130 16884565097218649502 16884565097372649965 2865391438868690465 2865391439024690934 2865547439961692342 2865547440119692817 1918863824008945939 1918863824168946420 1919023825129947864 1919023825291948351 14346674240753540731 14346674240917541224 14346838241902542704 14346838242068543203 18312976034187043857 18312976034355044362 18313144035364045878 18313144035534046389 1847386303832535801 1847386304004536318 1847558305037537870 1847558305211538393 11748440000175963259 11748440000351963788 11748616001408965376 11748616001586965911 3282938270141455587 3282938270321456128 3283118271402457752 3283118271584458299 13504188594474862633 13504188594658863186 13504372595763864846 13504372595949865405 13038774864760355345 13038774864948355910 13038962866077357606 13038962866267358177 13168374728967063203 13168374729159063780 13168566730312065512 13168566730506066095 2256304925863004683 2256304926059005272 2256500927236007040 2256500927434007635 9728120269035595905 9728120269235596506 9728320270436598310 9728320270638598917 6816138466251537769 6816138466455538382 6816342467680540222 6816342467886540841 14280517159535236491 14280517159743237116 14280725160992238992 14280725161202239623 921879283361627123 921879283573627760 922091284846629672 922091285060630315 15102066039849813785 15102066040065814434 15102282041362816382 15102282041580817037 9743516163996204801 9743516164216205462 9743736165537207446 9743736165759208113 10709793583131537203 10709793583355537876 10710017584700539896 10710017584926540575 13351331707597928603 13351331707825929288 13351559709194931344 13351559709424932035 12424249750236100081 12424249750468100778 12424481751861102870 12424481752095103573 4619131801312940249 4619131801548940958 4619367802965943086 4619367803203943801 3350601228625807771 3350601228865808492 3350841230306810656 3350841230548811383 3545571280022648323 3545571280266649056 3545815281731651256 3545815281977651995 11220319121625880329 11220319121873881074 11220567123362883310 11220567123612884061 968633099633169649 968633099885170406 968885101398172678 968885101652173441 9669324031617993411 9669324031873994180 9669580033410996488 9669580033668997263 7417726009945283115 7417726010205283896 7417986011766286240 7417986012028287027 624881427410967649 624881427674968442 625145429259970822 625145429525971621 6373371406058257737 6373371406326258542 6373639407935260958 6373639408205261769 13303751656948631723 13303751657220632540 13304023658853634992 13304023659127635815 8605585562206370579 8605585562482371408 8605861564139373896 8605861564417374731 1656270645705918457 1656270645985919298 1656550647666921822 1656550647948922669 4958192551283657697 4958192551567658550 4958476553272661110 4958476553558661969 6621975195170605395 6621975195458606260 6622263197187608856 6622263197477609727 17923985101068345019 17923985101360345896 17924277103113348528 17924277103407349411 17041440636228365265 17041440636524366154 17041736638301368822 17041736638599369717 17896794468736553657 17896794469036554558 17897094470837557262 17897094471139558169"
           , " 17710064027836868608"
           , " 17710064027836868608"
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
    nats (builtin.Loop.zipWith pair x (builtin.Loop.flatten (builtin.Loop.scan 1 ord (builtin.Loop.expand (builtin.Loop.map w (count 9)))))),
    nats (builtin.Loop.zipWith pair x (builtin.Loop.flatten (builtin.Loop.flatten (builtin.Loop.broadcast (builtin.Loop.scan 1 ord rows) deep)))),
    -- and so does what is carried along the combined loop
    nats (builtin.Loop.index (builtin.Loop.zipWith pair x b)),
    nats (builtin.Loop.scan 1 ord (builtin.Loop.zipWith pair x b)),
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
           , " 1000003 1000103 1000004 2000108 4000015 1000103 1000004 1000103 1000004 2000108 1000003 1000103 1000004 2000108"
           , " 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103"
           , " 0 1 2 3 4 5 6 7 8 9 10"
           , " 1000003 1000103 101000313 111000453 110000781001383 110000811001543 140001061001933 140001071002053 10874282489299144857 10874282489309144997 10874292489479145297"
           , " 3 109 337 1131 3423 10369 31117 93451 280363 841209 2523627"
           , " 0 100 10 120 30 100 10 100 10 120 0"
           , "4223483400"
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
           , " 1000003 1000103 1000004 2000108 4000015 1000103 1000004 1000103"
           , " 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104"
           , " 0 1 2 3 4 5 6"
           , " 1000003 1000103 101000313 111000453 110000781001383 110000811001543 140001061001933"
           , " 3 109 337 1131 3423 10369 31117"
           , " 0 100 10 120 30 100 10"
           , "2875757170"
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
           , " 1000003 1000103 1000004 2000108 4000015 1000103 1000004 1000103 1000004 2000108 1000003 1000103 1000004 2000108 4000015 1000103 1000004"
           , " 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103 1000003 1000103 1000004 1000104 1000004 1000103 1000003 1000104 1000004 1000104 1000003 1000103"
           , " 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122 123 124 125 126 127 128 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 162 163 164 165 166 167 168 169 170 171 172 173 174 175 176 177 178 179 180 181 182 183 184 185 186 187 188 189 190 191 192 193 194 195 196 197 198 199 200 201 202 203 204 205 206 207 208 209 210 211 212 213 214 215 216 217 218 219 220 221 222 223 224 225 226 227 228 229 230 231 232 233 234 235 236 237 238 239 240 241 242 243 244 245 246 247 248 249 250 251 252 253 254 255 256 257 258 259 260 261 262 263 264 265 266 267 268 269 270 271 272 273 274 275 276 277 278 279 280 281 282 283 284 285 286 287 288 289 290 291 292 293 294 295 296 297 298 299 300 301 302 303 304 305 306 307 308 309 310 311 312 313 314 315 316 317 318 319 320 321 322 323 324 325 326 327 328 329 330 331 332 333 334 335 336 337 338 339 340 341 342 343 344 345 346 347 348 349 350 351 352 353 354 355 356 357 358 359 360 361 362 363 364 365 366 367 368 369 370 371 372 373 374 375 376 377 378 379 380 381 382 383 384 385 386 387 388 389 390 391 392 393 394 395 396 397 398 399"
           , " 1000003 1000103 101000313 111000453 110000781001383 110000811001543 140001061001933 140001071002053 10874282489299144857 10874282489309144997 10874292489479145297 10874292489479145397 2427748416679594891 2427748416689595031 2427758416859595361 2427758416889595521 8159368005811156429 8159368005821156549 8159378005971156819 8159378005981156959 18159568006861158039 18159568006861158139 18159568006961158349 18159568006971158489 1983472916957378537 1983472916987378697 1983502917237379087 1983502917247379207 13537108844817829001 13537108844827829141 13537118844997829441 13537118844997829541 16317862610081087033 16317862610091087173 16317872610261087503 16317872610291087663 7871358537641537337 7871358537651537457 7871368537801537727 7871368537811537867 434968622241101857 434968622241101957 434968622341102167 434968622351102307 435078623021103237 435078623051103397 435108623301103787 435108623311103907 6576170386646345139 6576170386656345279 6576180386826345579 6576180386826345679 16576380387736346789 16576380387746346929 16576390387916347259 16576390387946347419 11425041371080388507 11425041371090388627 11425051371240388897 11425051371250389037 2978497298420838501 2978497298420838601 2978497298520838811 2978497298530838951 2702161221791839443 2702161221821839603 2702191222071839993 2702191222081840113 14255797149652289907 14255797149662290047 14255807149832290347 14255807149832290447 3182906187649958775 3182906187659958915 3182916187829959245 3182916187859959405 13183146188919960695 13183146188929960815 13183156189079961085 13183156189089961225 8725353112917889883 8725353112917889983 8725353113017890193 8725353113027890333 8725463113697891263 8725463113727891423 8725493113977891813 8725493113987891933 6429417805177240033 6429417805187240173 6429427805357240473 6429427805357240573 16429627806267241683 16429627806277241823 16429637806447242153 16429637806477242313 2252420881050178469 2252420881060178589 2252430881210178859 2252430881220178999 12252620882100180079 12252620882100180179 12252620882200180389 12252620882210180529 16631665689913816945 16631665689943817105 16631695690193817495 16631695690203817615 9738557544064715793 9738557544074715933 9738567544244716233 9738567544244716333 7161113865482514129 7161113865492514269 7161123865662514599 7161123865692514759 17161353866752516049 17161353866762516169 17161363866912516439 17161363866922516579 3510872499868049385 3510872499868049485 3510872499968049695 3510872499978049835 3510982500648050765 3510982500678050925 3511012500928051315 3511012500938051435 17340938267870977803 17340938267880977943 17340948268050978243 17340948268050978343 8894404195251427837 8894404195261427977 8894414195431428307 8894414195461428467 11182171627767701923 11182171627777702043 11182181627927702313 11182181627937702453 2735627555108151917 2735627555108152017 2735627555208152227 2735627555218152367 2062713765226355947 2062713765256356107 2062743765506356497 2062743765516356617 13616349693086806411 13616349693096806551 13616359693266806851 13616359693266806951 10191313476064276927 10191313476074277067 10191323476244277397 10191323476274277557 1744809403624727231 1744809403634727351 1744819403784727621 1744819403794727761 2456552973786480691 2456552973786480791 2456552973886481001 2456552973896481141 2456662974566482071 2456662974596482231 2456692974846482621 2456692974856482741 18309430990354884201 18309430990364884341 18309440990534884641 18309440990534884741 9862896917735334235 9862896917745334375 9862906917915334705 9862906917945334865 15852775802738477885 15852775802748478005 15852785802898478275 15852785802908478415 7406231730078927879 7406231730078927979 7406231730178928189 7406231730188928329 15330498249888822329 15330498249918822489 15330528250168822879 15330528250178822999 8437390104039721177 8437390104049721317 8437400104219721617 8437400104219721717 13804313801433868073 13804313801443868213 13804323801613868543 13804323801643868703 5357809728994318377 5357809729004318497 5357819729154318767 5357819729164318907 15879902714552192753 15879902714552192853 15879902714652193063 15879902714662193203 15880012715332194133 15880012715362194293 15880042715612194683 15880042715622194803 7805712663355883043 7805712663365883183 7805722663535883483 7805722663535883583 17805922664445884693 17805922664455884833 17805932664625885163 17805932664655885323 8110888702659589355 8110888702669589475 8110898702819589745 8110898702829589885 18111088703709590965 18111088703709591065 18111088703809591275 18111088703819591415 578309149130324163 578309149160324323 578339149410324713 578339149420324833 12131945076990774627 12131945077000774767 12131955077170775067 12131955077170775167 10617615003610721095 10617615003620721235 10617625003790721565 10617625003820721725 2171110931171171399 2171110931181171519 2171120931331171789 2171120931341171929 1007460572855967435 1007460572855967535 1007460572955967745 1007460572965967885 1007570573635968815 1007570573665968975 1007600573915969365 1007600573925969485 5541933528134539313 5541933528144539453 5541943528314539753 5541943528314539853 15542143529224540963 15542143529234541103 15542153529404541433 15542153529434541593 6617055589439873685 6617055589449873805 6617065589599874075 6617065589609874215 16617255590489875295 16617255590489875395 16617255590589875605 16617255590599875745 17212167240710144065 17212167240740144225 17212197240990144615 17212197241000144735 10319059094861042913 10319059094871043053 10319069095041043353 10319069095041043453 9864159279111691585 9864159279121691725 9864169279291692055 9864169279321692215 1417655206672141889 1417655206682142009 1417665206832142279 1417665206842142419 284285036484634425 284285036484634525 284285036584634735 284285036594634875 284395037264635805 284395037294635965 284425037544636355 284425037554636475 13990701295272093947 13990701295282094087 13990711295452094387 13990711295452094487 5544167222652543981 5544167222662544121 5544177222832544451 5544177222862544611 6477296733750893427 6477296733760893547 6477306733910893817 6477306733920893957 16477496734800895037 16477496734800895137 16477496734900895347 16477496734910895487 10470304116948246107 10470304116978246267 10470334117228246657 10470334117238246777 3577195971099144955 3577195971109145095 3577205971279145395 3577205971279145495 5645379229373510159 5645379229383510299 5645389229553510629 5645389229583510789 15645619230643512079 15645619230653512199 15645629230803512469 15645629230813512609 14841352227717772579 14841352227717772679 14841352227817772889 14841352227827773029 14841462228497773959 14841462228527774119 14841492228777774509 14841492228787774629 5894576630434603321 5894576630444603461 5894586630614603761 5894586630614603861 15894786631524604971 15894786631534605111 15894796631704605441 15894796631734605601 4370827854849822637 4370827854859822757 4370837855009823027 4370837855019823167 14371027855899824247 14371027855899824347 14371027855999824557 14371027856009824697 5871261450573168009 5871261450603168169 5871291450853168559 5871291450863168679 17424897378433618473 17424897378443618613 17424907378613618913 17424907378613619013 17627357122720970521 17627357122730970661 17627367122900970991 17627367122930971151 9180853050281420825 9180853050291420945 9180863050441421215 9180863050451421355 1407787549998635713 1407787549998635813 1407787550098636023 1407787550108636163 1407897550778637093 1407897550808637253 1407927551058637643 1407927551068637763 2480169483151373715 2480169483161373855 2480179483331374155 2480179483331374255 12480379484241375365 12480379484251375505 12480389484421375835 12480389484451375995 5521390526560048955 5521390526570049075 5521400526720049345 5521400526730049485 15521590527610050565 15521590527610050665 15521590527710050875 15521590527720051015 11673294279868453811 11673294279898453971 11673324280148454361 11673324280158454481 4780186134019352659 4780186134029352799 4780196134199353099 4780196134199353199 13449247031139047447 13449247031149047587 13449257031319047917 13449257031349048077 5002742958699497751 5002742958709497871 5002752958859498141 5002752958869498281"
           , " 3 109 337 1131 3423 10369 31117 93451 280363 841209 2523627 7570981 22712953 68138979 204416967 613251001 1839753013 5519259139 16557777427 49673332401 149019997203 447059991709 1341179975137 4023539925531 12070619776623 36211859329969 108635577989917 325906733969851 977720201909563 2933160605728809 8799481817186427 26398445451559381 79195336354678153 237586009064034579 712758027192103767 2138274081576311401 6414822244728934213 797722660477251123 2393167981431753379 7179503944295260257 3091767759176229155 9275303277528687565 9379165758876511089 9690753202919981771 10625515535050393727 13429802531441629665 3395919446905785773 10187758340717357419 12116530948442520651 17902848771618010457 16815058167434928139 13551686354885681285 3761570917237940633 11284712751713822019 15407394181431914471 9328694396876640281 9539339116920369237 10171273277051556195 12067075757445116979 17754483198625799441 16369961448458295091 12216396197955782141 18202444520157794817 17713845413054281339 16248048091743740815 11850656127812119313 17105224309726806333 14422184781761315867 6373066197864844379 672454519884981641 2017363559654944923 6052090678964834869 18156272036894504617 17575327963264410739 15832495742374129015 10603999079703283913 13365253165400300133 3202271348781797267 9606814046345391811 10373698065326623937 12674350122270320195 1129562219391857453 3388686658175572369 10166059974526717227 12051435849870600095 17707563475902248769 16229202280287643085 11794118693443826123 16935612006621926763 13913347872446677177 4846555469920928299 14539666409762784997 6725511081869251769 1729789171898203811 5189367515694611463 15568102547083834489 9810819493832400245 10985714407787649219 14510399149653396051 6637709301541085041 1466383830913703507 4399151492741110621 13197454478223331873 2698875287250892507 8096625861752677551 5843133511548481137 17529400534645443421 15694713456517227131 10190652222132578171 12125212592688183017 17928893704354997435 16893192965645889173 13786090749518564297 4464784101136589779 13394352303409769367 3289568762810204969 9868706288430614917 11159374791582293235 15031380301037328099 8200652755692881185 6155214193369091939 18898506397724301 56695519193172913 170086557579518859 510259672738556607 1530779018215669921 4592337054647009773 13777011163941029419 4437545344403985035 13312636033211955225 3044419952216762443 9133259856650287429 8953035496241310681 8412362415014380547 6790343171333590055 1924285440291218649 5772856320873655957 17318568962620967971 15062218740443800691 8293168073912298961 6432760148027345267 851536370372484285 2554609111117452865 7663827333352358715 4544737926347524559 13634213779042573777 4009153189708618109 12027459569125854427 17635634633668011675 16013415753584931913 11146759113335692507 14993533266297526005 8087111651473474793 5814590880710872883 17443772642132618679 15437829778978752905 9420001189517155493 9813259494841914963 10993034410816193283 14532359158739028353 6703589328797981827 1664023912684393965 4992071738053181905 14976215214159545835 8035157495059534303 5658728411469051393 16976185234407154189 14035067555802359435 5211714519987975083 15635143559963925369 10011942532472672875 11589083523708467109 16320506497415849721 12068031344828446051 17757349960775786567 16378561734908256569 12242197057305666485 18279847098207447939 17946053147203240595 16944671294190618673 13940525735152752787 4928089058039155229 14784267174117465697 7459313374933293979 3931196051090330351 11793588153270991153 16934020386103421853 13908573010891162427 4832230885254384059 14496692655763152297 6596589819870353659 1343025385901509461 4029076157704528393 12087228473113585299 17814941345631204311 16551335889474509801 12760519521004426181 1388070415594175411 4164211246782526243 12492633740347578849 584413073623633315 1753239220870900045 5259717662612700145 15779152987838100555 10443970816095198463 12885168374576043873 1762016976309028397 5286050928927085291 15858152786781255883 10680970212924664537 13596166565064441995 3895011547774222853 11685034643322668569 16608359856258454211 12931591421356259431 1901286116649675161 5703858349949025493 17111575049847076579 14441237002122126515 6430222858947276433 843924503132277683 2531773509396833149 7595320528190499457 4339217510861946875 13017652532585840655 2159469450338418833 6478408351015256509 988480979336218011 2965442938008654043 8896328814025962249 8242242368368335131 6279983031395453877 393205020476810025 1179615061430430195 3538845184291290615 10616535552873871945 13402862584912064229 3315099607317089555 9945298821951268675 11389152392144254529 15720713102723211971 10268651160750532781 12359209408542046737 184140078207037099 552420234621111327 1657260703863334081 4971782111590002253 14915346334770006859 7852550856890917355 5110908496963200569 15332725490889601707 9104688325249701989 8867320902039554361 8155218632409111587 6018911823517783175 18056735470553349625 17276718264240945653 14936666645303733827 7916511788492098259 5302791291766743281 15908373875300229843 10831633478481586397 14048156361735207585 5250980937786519643 15752942813359558959 10365340292659573745 12649276804269169629 1054342265388405755 3163026796165217275 9489080388495651945 10020497091777404219 11614747201622661141 16397497531158431817 12299004446056192339 3525190749473815 10575572248421545 31726716745264645 95180150235794035 285540450707382115 856621352122146465 2569864056366439395 7709592169099318285 4682032433588403249 14046097300765209867 5244803754876526399 15734411264629579297 10309745646469634669 12482492865699352491 553990449678954251 1661971349036862873 4985914047110588619 14957742141331765957 7979738276576194649 5492470756019032451 16477412268057097383 12538748656752189017 722757822837463829 2168273468512391587 6504820405537174771 1067717142901972817 3203151428705918451 9609454286117755453 10381618784643714753 12698112280221592763 1200848693245675087 3602546079737025361 10807638239211076093 13976170643923676763 5035023784351927067 15105071353055781321 8421725911748240731 6818433661535170677 2008556910895960425 6025670732687881395 18077012198063644215 17337548446771829513 15119157192896385317 8463983431270052819 6945206220100606851 2388874586592269057 7166623759776807171 3053127205620869997 9159381616862610001 9031400776878278507 8647458256925283935 7495630697066300289 4040148017489349261 12120444052468047883 17914588083694592043 16850276103664673017 13657340163574915819 4078532343305644325 12235597029916932985 18260047016041247459 17886652900704639175 16766470554694814393 13405923516665339957 3324282402576916739 9972847207730750227 11471797549482699185 15968648574738545939 11012457576796534685 14590628656680052449 6878397822621054235 2188449394153611119 6565348182460833457 1249300473672948765 3747901421018846395 11243704263056539195 15284368715460066089 8959617998961095035 8432109923173733589 6849585695811649161 2102013013725395987 6306039041176187991 471373049819012457 1414119149457037381 4242357448371112243 12727072345113336739 1287728887920907105 3863186663762721315 11589559991288164045 16321935900154940529 12072319553045718475 17770214585427603839 16417155608863708385 12357978679172021933 180447890096962667 541343670290888011 1624031010872664153 4872093032617992459 14616279097853977477 6955349146142829209 2419303364718936131 7257910094156808423 3326986208760873753 9980958626282621269 11496131805138312291 16041651341705385267 11231465877697052689 15247653559381606451 8849472530725716221 8101673518467597057 5858276481693239675 17574829445079719055 15831000187820054033 10599512416041058877 13351793174413625115 3161891375821772123 9485674127465316489 10010278308686397851 11584090852349642037 16305528483339374505 12023097302599020403 17622547834087509623 15974155354843425737 11028977917111173989 14640189677623970451 7027080885452808131 2634498582648872897"
           , " 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120 0 100 10 120 30 100 10 100 10 120"
           , "6489068039885700"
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
