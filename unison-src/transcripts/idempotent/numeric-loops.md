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
  Loop.fold z (acc -> cases (k, v) -> step acc k v) (Loop.zipWith Tuple.pair ks xs)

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
    toSlots (Loop.fold ">" (Text.++) (Loop.expandWith (_ -> 2) (t j -> t Text.++ Nat.toText j) ts))
> try do Scope.run do
    Loop.run (Loop.fold ">" (Text.++) (Loop.filter (t -> Text.neq t "x") (fromValues ["a", "x", "b"])))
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

## The orders of `reduce` and `scan`

For an associative function the orders don't show; for `mix`, which is neither associative
nor commutative, every grouping and order gives a different answer. Each segment's result is
the Loop README's order (the models above), at every length up to 300 for `reduce` and 60 for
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
          (map2 Tuple.pair (value (Loop.fold 1 mix l)) (Loop.Sink.into dst 0 l))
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
      Loop.run (Loop.fold 7 (acc -> cases (a, b) -> mix (mix acc a) b) pairs)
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
        && Loop.run (Loop.fold None maxO src) Universal.== List.foldLeft maxO None kept
        && Loop.run (Loop.reduce None bothMax (Loop.map Some src)) Universal.== List.foldLeft maxO None kept
        && boxed (Loop.scan None bothMax (Loop.map Some src)) Universal.== scanO kept
        && boxed (Loop.fold None maxO (Loop.expand (Loop.map (x -> Nat.mod x 4) src))) Universal.== List.map (List.foldLeft maxO None) segs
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
        && Loop.run (Loop.fold 0 (acc b -> if b then acc + 1 else acc) bs) Universal.== List.size (List.filter (b -> b) lbs)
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
    && (Loop.run (Loop.fold (1000, 0) lohi src) Universal.== List.foldLeft lohi (1000, 0) xs)
    && (Loop.run (Loop.fold (0, 7) step (Loop.filter keep src)) Universal.== List.foldLeft (acc x -> if keep x then step acc x else acc) (0, 7) xs)
    && (seconds Universal.== mseconds)
    && (Loop.run (Loop.fold (0, 0, 7) three src) Universal.== List.foldLeft three (0, 0, 7) xs)
    && (Loop.run (Loop.fold ((0, 1), 7) inner src) Universal.== List.foldLeft inner ((0, 1), 7) xs)
    && (Loop.run (Loop.fold (0, 0) best pairs) Universal.== List.foldLeft best (0, 0) mpairs)
    && (Loop.run (Loop.fold ((1, 2), (3, 4)) deep nest) Universal.== List.foldLeft deep ((1, 2), (3, 4)) mnest)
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
  both l ys f z = Loop.run (Loop.fold z f l) Universal.== List.foldLeft f z ys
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
    (Loop.run (Loop.fold z f l) Universal.== List.foldLeft f z ys)
      && (scans (Loop.scanLeft z f l) Universal.== running z f ys)
  -- of Floats, by their bits
  flt l ys f z =
    (bits (Loop.run (Loop.fold z f l)) Universal.== bits (List.foldLeft f z ys))
      && (List.map bits (scans (Loop.scanLeft z f l)) Universal.== List.map bits (running z f ys))
  both f z = nat src xs f z && nat (Loop.filter keep src) kept f z
  fboth f z = flt fsrc fs f z && flt (Loop.filter fkeep fsrc) fkept f z
  pairs = Loop.zipWith (x j -> (x, j)) src (Loop.index src)
  mpairs = List.map (j -> (List.at! j xs, j)) (List.range 0 n)
  -- several words, each carried, beside one that reads another
  many = cases (s, lo, h, d), x -> (s + x * x, if Nat.lt x lo then x else lo, h * 31 + x, mix d (s + x))
  fmany = cases (s, hi), x -> (s Float.+ x Float.* x, if Float.gt x hi then x else hi)
  fmanyOk = match (Loop.run (Loop.fold (0.0, -1000.0) fmany fsrc), List.foldLeft fmany (0.0, -1000.0) fs) with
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
    (run (Loop.fold z f vs) Universal.== List.map (p -> List.foldLeft f z (window xs p)) ps)
      && (run (Loop.fold z f (Loop.filter keep vs)) Universal.== List.map (p -> List.foldLeft f z (only keep (window xs p))) ps)
  flt f z =
    (List.map bits (run (Loop.fold z f fvs)) Universal.== List.map (p -> bits (List.foldLeft f z (window fs p))) ps)
      && (List.map bits (run (Loop.fold z f (Loop.filter fkeep fvs))) Universal.== List.map (p -> bits (List.foldLeft f z (only fkeep (window fs p)))) ps)
  two = cases (s, hi), x -> (s Float.+ x Float.* x, if Float.gt x hi then x else hi)
  twoOk =
    List.map (cases (a, b) -> (bits a, bits b)) (run (Loop.fold (0.5, -1000.0) two fvs))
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
  (run (Loop.fold 7 mix (Loop.read arr at)) Universal.== List.map (p -> List.foldLeft mix 7 (window 0 xs p)) ps)
    && (run (Loop.fold 7 (h x -> h * 31 + x) (Loop.read arr at3)) Universal.== List.map (p -> List.foldLeft (h x -> h * 31 + x) 7 (window 3 xs p)) ps)
    && (run (Loop.reduce 7 mix (Loop.read arr at)) Universal.== List.map (p -> reduceModel 7 mix (window 0 xs p)) ps)
    && (List.map bits (run (Loop.reduce -0.0 (Float.+) (Loop.read farr at))) Universal.== List.map (p -> bits (reduceModel -0.0 (Float.+) (window 0 fs p))) ps)
    && (List.map bits (run (Loop.map (s -> s Float./ 5.0) (Loop.fold 0.5 (s x -> s Float.+ x Float.* x) (Loop.read farr at)))) Universal.== List.map (p -> bits (List.foldLeft (s x -> s Float.+ x Float.* x) 0.5 (window 0 fs p) Float./ 5.0)) ps)
    && (run (Loop.fold 1 (m x -> if Nat.lt m x then x else m) (Loop.read arr at)) Universal.== List.map (p -> List.foldLeft (m x -> if Nat.lt m x then x else m) 1 (window 0 xs p)) ps)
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
    && (List.map bits (run (Loop.fold 0.5 (acc -> cases (x, y) -> Float.mulAdd x y acc) (Loop.zipWith (x y -> (x, y)) (Loop.read af ia) (Loop.read bf ib))))
          Universal.== List.map (ps -> bits (List.foldLeft (acc -> cases (x, y) -> Float.mulAdd x y acc) 0.5 ps)) fq)
    && (run (Loop.fold (0, 7) pairStep (Loop.zipWith (x y -> (x, y)) as bs)) Universal.== List.map (ps -> List.foldLeft pairStep (0, 7) ps) pq)
    && (run (Loop.fold 7 (h x -> h * 31 + x) bs) Universal.== List.map (q -> List.foldLeft (h x -> h * 31 + x) 7 (colOf xb q)) outs)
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
  Loop.fold 7 (h -> cases (x, y) -> h * 31 + x * y) (Loop.zipWith (x y -> (x, y)) as bs)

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
    && (Loop.run (Loop.fold z6 step five) Universal.== List.foldLeft step z6 mfive)
    && (boxed (Loop.scanLeft z6 step five) Universal.== mscanLeft)
    && (Loop.run (Loop.reduce z6 join six) Universal.== reduceModel z6 join msix)
    && (boxed (Loop.scan z6 join six) Universal.== scanModel z6 join msix)
    && (boxed (Loop.fold z6 step wfive) Universal.== List.map (p -> List.foldLeft step z6 (mwfive p)) ps)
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
    && (List.map bits (run (Loop.fold -1000.0 greater (Loop.read af scaled))) Universal.== List.map (q -> bits (List.foldLeft greater -1000.0 (row fs q))) qs)
    && (List.map bits (run (Loop.fold -1000.0 greater (Loop.read af based))) Universal.== List.map (q -> bits (List.foldLeft greater -1000.0 (row fs q))) qs)
    && (run (Loop.fold 7 (h x -> h * 31 + x) (Loop.read a scaled)) Universal.== List.map (q -> List.foldLeft (h x -> h * 31 + x) 7 (row xs q)) qs)
    && (run (Loop.fold (0, 7) (cases (c, h), x -> (c + 1, mix h x)) (Loop.read a based)) Universal.== List.map (q -> List.foldLeft (cases (c, h), x -> (c + 1, mix h x)) (0, 7) (row xs q)) qs)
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
      folds = Loop.fold 1 mix l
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
    && (run (Loop.fold 1 mix vs) Universal.== List.map (List.foldLeft mix 1) segs)
    && (run (Loop.reduce 7 mix kept) Universal.== List.map (seg -> reduceModel 7 mix (List.map (x -> if keep x then x else 7) seg)) segs)
    && (run (Loop.fold 1 mix kept) Universal.== List.map (List.foldLeft (acc x -> if keep x then mix acc x else acc) 1) segs)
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
    && (run (Loop.fold 1 mix lefts) Universal.== List.map (p -> List.foldLeft mix 1 (mlefts p)) ps)
    && (run (Loop.fold 1 mix keptL) Universal.== List.map (p -> List.foldLeft mix 1 (mkept p)) ps)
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
  (run (Loop.fold 1 mix lefts) Universal.== List.map (p -> List.foldLeft mix 1 (mlefts p)) ps)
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
  (run (Loop.map (cases (lo, hi) -> hi Nat.- lo) (Loop.fold (1000, 0) lohi vs)) Universal.== List.map (p -> match List.foldLeft lohi (1000, 0) (window p) with (lo, hi) -> hi Nat.- lo) ps)
    && (run (Loop.map at2 (Loop.fold (0, 0) best pairs)) Universal.== List.map (p -> at2 (List.foldLeft best (0, 0) (mpairs p))) ps)
    && (run (Loop.fold 7 tap tapped) Universal.== List.map (p -> List.foldLeft tap 7 (mtapped p)) ps)
    && (run (Loop.map (cases ((a, b), c) -> a + b + c) (Loop.fold ((1, 2), 3) deep pairs)) Universal.== List.map (p -> match List.foldLeft deep ((1, 2), 3) (mpairs p) with ((a, b), c) -> a + b + c) ps)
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
  r7 = Loop.run (Loop.fold 3 mix (Loop.filter keep zipped))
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

## Scatters by any function

A scatter combines by any function that plans to one word with no step that can fail, a
pair at a time in order: a minimum written with an `if`, a function that captured a
number, a destination whose elements are stored in 8 bits, a value that is a tuple. (The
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
           Right [true, true, true, true, true, true, true]

    30 | > try do Scope.run do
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
Loop.foldUntil z done f l = Loop.fold z (_ acc -> acc) (Loop.takeThrough done (Loop.scanLeft z f l))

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
      summed = Universal.eq (Loop.run (Loop.fold 0 (Nat.+) (Loop.takeThrough above (fromNats xs)))) (sumOf (throughModel above xs))
      found = Universal.eq (Loop.run (Loop.fold 0 (_ x -> x) (Loop.filter above (Loop.takeThrough above (fromNats xs))))) (List.foldLeft (acc x -> if Nat.eq acc 0 && above x then x else acc) 0 xs)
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
      Universal.eq (toSlots (Loop.fold 0 (Nat.+) (Loop.takeThrough above l))) (List.map (q -> Some (sumOf (throughModel above (row q)))) (List.range 0 (n / w)))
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
      summed = Universal.eq (Loop.run (Loop.fold 0 (Nat.+) (Loop.unfold 0 squares))) (List.foldLeft (Nat.+) 0 (unfoldModel 0 squares))
      two = Universal.eq (Loop.run (Loop.zipWith Tuple.pair (Loop.reduce 0 (Nat.+) (Loop.unfold 0 squares)) (Loop.fold 0 (n _ -> n + 1) (Loop.unfold (0, 1) pairs)))) (List.foldLeft (Nat.+) 0 (unfoldModel 0 squares), List.size (unfoldModel (0, 1) pairs))
      numbers && paired && boxed && summed && two
    with
      Right same -> same
      Left _ -> false

-- the place of the first element equal to v, by a read of the array at 0, 1, 2 and on
firstAt : PrimitiveArray Nat -> Nat ->{Exception} Nat
firstAt arr v = Loop.run (Loop.fold 0 (_ i -> i) (Loop.somes (Loop.map (cases (i, x) -> if Nat.eq x v then Some i else None) (Loop.takeThrough (cases (_, x) -> Nat.eq x v) (Loop.zipWith Tuple.pair Loop.nats (Loop.read arr Loop.nats))))))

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
    either = Loop.run (Loop.fold 0 (n _ -> n + 1) (Loop.orElse (upTo 700) (upTo 300)))
    total = Loop.run (Loop.fold 0 (_ acc -> acc) (Loop.takeThrough (acc -> Nat.gt acc 100000) (Loop.scanLeft 0 (Nat.+) Loop.nats)))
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
> try do Loop.run (Loop.fold 0 (Nat.+) Loop.nats)
> try do Loop.run (Loop.fold 0 (Nat.+) (Loop.orElse (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats) Loop.nats))
> try do Loop.run (Loop.fold 0 (Nat.+) (Loop.index (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats)))
> try do Loop.run (Loop.fold 0 (Nat.+) (Loop.zipWith (Nat.+) (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats) (Loop.range 256)))
> try do Loop.run (Loop.reduce 0 (Nat.+) (Loop.fold 0 (Nat.+) (Loop.expand (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats))))
> try do Scope.run do Loop.Sink.run (Loop.Sink.into (nats [0, 0, 0, 0, 0, 0, 0, 0, 0, 0]) 0 (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > try do Loop.run (Loop.fold 0 (Nat.+) Loop.nats)
          ⧩
          Left
            "Loop.fold: of a loop with no last slot that no Loop.takeThrough ends"

    2 | > try do Loop.run (Loop.fold 0 (Nat.+) (Loop.orElse (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats) Loop.nats))
          ⧩
          Left
            "Loop.fold: of a loop with no last slot that no Loop.takeThrough ends"

    3 | > try do Loop.run (Loop.fold 0 (Nat.+) (Loop.index (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats)))
          ⧩
          Right 10

    4 | > try do Loop.run (Loop.fold 0 (Nat.+) (Loop.zipWith (Nat.+) (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats) (Loop.range 256)))
          ⧩
          Right 20

    5 | > try do Loop.run (Loop.reduce 0 (Nat.+) (Loop.fold 0 (Nat.+) (Loop.expand (Loop.takeThrough (i -> Nat.gt i 3) Loop.nats))))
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
    sums = Loop.run (Loop.zipWith Tuple.pair (Loop.reduce 0 (Nat.+) l) (Loop.fold 0 (k _ -> k + 1) l))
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
`zipWith`, `alignWith` and `zipExactWith` is built.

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
bFold f = cases Both l r -> Both (builtin.Loop.fold 1 f l) (ref.Loop.fold 1 f r)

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
          (builtin.Loop.Sink.map2 Tuple.pair (Loop.Sink.value (builtin.Loop.reduce 7 mix l)) (Loop.Sink.value (builtin.Loop.reduce 0 (Nat.+) (builtin.Loop.fold 1 mix m))))
          (builtin.Loop.Sink.scatterWith (Nat.+) h1 (builtin.Loop.map (i -> Nat.mod i k) m) m)))
    d2 = ref.arrayOf 5 (fives (size r))
    e2 = ref.arrayOf 5 (fives (size s))
    h2 = ref.arrayOf 0 zeros
    refTogether =
      use ref.Loop.Sink map2 value
      ref.Loop.Sink.run (map2 Tuple.pair
        (map2 Tuple.pair (ref.Loop.Sink.into d2 0 r) (ref.Loop.Sink.into e2 0 s))
        (map2 Tuple.pair
          (map2 Tuple.pair (value (ref.Loop.reduce 7 mix r)) (value (ref.Loop.reduce 0 (Nat.+) (ref.Loop.fold 1 mix s))))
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
      next = match below s1 35 with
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
reference, over roots of several lengths with gaps in different places. The function given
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
    Both (builtin.Loop.flatMap (_ -> builtin.Loop.var v) l) (ref.Loop.flatMap (_ -> ref.Loop.var w) r)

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
      ("zip of a flatten with a root", sameSlots (bZip (Nat.+) (bFlatten rows) (bGappy 6 1))),
      ("zip of two flattens", sameSlots (bZip (Nat.+) (bFlatten rows) (bFlatten (bPairs root)))),
      ("parents", sameSlots (bParents rows)),
      ("parents of three levels", sameSlots (bParents deep)),
      ("reduce of a flatMap", sameSlots (bReduce rows)),
      ("fold of a flatMap", sameSlots (bFold mix (bPairs root))),
      ("flatMap of a scalar", sameSlots (bRanges (bSum root)))
    ]
  List.foldLeft (bad c -> match c with (name, ok) -> if ok then bad else bad :+ name) [] cases'

> List.foldLeft (bad n -> List.foldLeft (bad k -> bad List.++ levelsAgree n k) bad [0, 1, 2]) [] [0, 1, 2, 3, 5, 9, 17]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + bAcross     : Both (Loop.Nest d) (ref.Nest e)
                  -> Both (Loop.Nest d) (ref.Nest e)
  + bFlatten    : Both
                    (Loop.Nest (Loop.Nest d))
                    (ref.Nest (ref.Nest e))
                  -> Both (Loop.Nest d) (ref.Nest e)
  + bGappy      : Nat
                  -> Nat
                  -> Both
                    (Loop.Nest Loop.One) (ref.Nest ref.One)
  + bPairs      : Both d e -> Both (Loop.Nest d) (ref.Nest e)
  + bParents    : Both (Loop.Nest d) (ref.Nest e) -> Both d e
  + bRanges     : Both d e -> Both (Loop.Nest d) (ref.Nest e)
  + bTotals     : Both d e -> Both (Loop.Nest d) (ref.Nest e)
  + bUnder      : Both d e -> Both (Loop.Nest d) (ref.Nest e)
  + levelsAgree : Nat -> Nat -> [Text]

  Run `update` to apply these changes to your codebase.

    87 | > List.foldLeft (bad n -> List.foldLeft (bad k -> bad List.++ levelsAgree n k) bad [0, 1, 2]) [] [0, 1, 2, 3, 5, 9, 17]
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
    valueOf (builtin.Loop.fold 1 carryMix f),
    sumOf (builtin.Loop.takeThrough (v -> Nat.eq (Nat.mod v 4099) 4098) f),
    sumOf (builtin.Loop.map (v -> Nat.mod v 5) (builtin.Loop.takeThrough (v -> Nat.gt v 100000000) (builtin.Loop.scan 0 (+) f))),
    sumOf (builtin.Loop.scanLeft 0 carryMix (builtin.Loop.filter (v -> Nat.eq (Nat.mod v 2) 0) (builtin.Loop.scan 0 (+) f))),
    valueOf (builtin.Loop.fold 0 (a v -> if Nat.gt v a then v else a) (builtin.Loop.scanLeft 1 carryMix f))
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
    valueOf (builtin.Loop.fold 1 carryMix z),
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
second loop's parent space.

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
    joined (texts Nat.toText (builtin.Loop.fold 1 (+) (builtin.Loop.alignWith (x -> x) (x -> x + 100) (+) (builtin.Loop.expand (lens n)) (builtin.Loop.expand (lens (n + 2)))))),
    joined (texts Nat.toText (builtin.Loop.zipWith (+) (builtin.Loop.scan 0 mix (builtin.Loop.expand (builtin.Loop.scalar (n * 2)))) (builtin.Loop.expand (builtin.Loop.scalar n)))),
    joined (texts Float.toText (builtin.Loop.scan 0.5 (a b -> a Float.* 0.999 Float.+ b) (builtin.Loop.flatten (floats (builtin.Loop.expand (lens n)))))),
    joined (texts Nat.toText (builtin.Loop.broadcast (builtin.Loop.expand (builtin.Loop.scalar (n + 3))) (builtin.Loop.expand (lens n)))),
    joined (texts Nat.toText (builtin.Loop.broadcast (builtin.Loop.expand (builtin.Loop.scalar 2)) (builtin.Loop.expand (lens n))))
  ]

> foundByRandom 7
> foundByRandom 0
> foundByRandom 23
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + foundByRandom : Nat -> [Text]

  Run `update` to apply these changes to your codebase.

    24 | > foundByRandom 7
           ⧩
           [ " 1.3320009996666666 1.3320009996666666 -0.0 0.3333333333333333 1.3320009996666666 1.3320009996666666 -0.0"
           , " 460 460 448 451 460 460 448"
           , " 3 7 1 1 3 7 1 101 202"
           , " 0 2 1000007 3000015 3000021000044 3000025000058 7000050000099"
           , " 0.4995 0.8328333333333333 0.8325 1.1658333333333333 1.8318336666666666 1.831167 1.8305009999999997 2.163834333333333 2.1616704989999995 2.492842161834333 3.1570159863391654"
           , " 0 0 1 1 1 3 4 4 5 5 5"
           , " 0 0 1 1 1"
           ]

    25 | > foundByRandom 0
           ⧩
           ["", "", " 202 304", "", "", "", ""]

    26 | > foundByRandom 23
           ⧩
           [ " 1.3320009996666666 1.3320009996666666 -0.0 0.3333333333333333 1.3320009996666666 1.3320009996666666 -0.0 0.3333333333333333 1.3320009996666666 1.3320009996666666 -0.0 0.3333333333333333 1.3320009996666666 1.3320009996666666 -0.0 0.3333333333333333 1.3320009996666666 1.3320009996666666 -0.0 0.3333333333333333 1.3320009996666666 1.3320009996666666 -0.0"
           , " 460 460 448 451 460 460 448 451 460 460 448 451 460 460 448 451 460 460 448 451 460 460 448"
           , " 3 7 1 1 3 7 1 1 3 7 1 1 3 7 1 1 3 7 1 1 3 7 1 101 202"
           , " 0 2 1000007 3000015 3000021000044 3000025000058 7000050000099 7000056000119 7000077000280000352 7000077000288000378 7000085000337000455 7000085000347000487 15000168000621000780 15000168000633000818 15000180000706000931 15000180000720000975 15250050122999281504 15250050123015281554 15250066123112281703 15250066123130281759 12803485049950730700 12803485049970730762 12803505050091730947"
           , " 0.4995 0.8328333333333333 0.8325 1.1658333333333333 1.8318336666666666 1.831167 1.8305009999999997 2.163834333333333 2.1616704989999995 2.495003832333333 3.1613371656666662 3.160670498999999 3.1596714989999994 3.493004832333333 3.492671498999999 3.8260048323333327 4.488845494167666 4.488178827500999 4.487512827500999 4.820846160834332 4.819847493500999 5.153180826834332 5.819514160167666 5.818847493500999 5.813028646007498 6.146361979340831 6.146028646007498 6.4793619793408315 7.145362312674164 7.144695646007499 7.144029646007498 7.477362979340832 7.469885616361491 7.795749064078463 8.454619981681052"
           , " 0 0 1 1 1 3 4 4 5 5 5 7 8 8 9 9 9 11 12 12 13 13 13 15 16 16 17 17 17 19 20 20 21 21 21"
           , " 0 0 1 1 1"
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
    one (builtin.Loop.fold 3 (x y -> x * 7 + y) z),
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
           , " 0 100 100000310 110000450 110000780001580 110001010002040 340002160003430 340002170003550 7961796683288081572 2912280278153711460 9294357650459758580"
           , "852"
           , "10150933209"
           , "924"
           , " 0 1 2 3 4 5 6 7 8 9 10"
           , " 3 4 14 55 187 247 437 458 1374 4133 12389"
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
           , " 0 100 100000310 100000610001050 7767189634332245300 8429480930783751324 8260327932130600158"
           , "602"
           , "4227779"
           , "494"
           , " 0 1 2 3 4 5 6"
           , " 3 10 38 133 427 1273 3821"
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
           , " 0 100 100000310 110000450 110000780001580 110001010002040 340002160003430 340002170003550 7961796683288081572 7961796683298081712 7961806683468082212 7961806683668082612 17962206685478084722 17962206685488084862 17962216685658085192 17962216685688085352 11784980498463898890 11784980498673899310 11785190499723900580 11785190499733900720 425951619799285408 425951619799285508 425951619899285918 425951620109286358 17577302193139045664 17577302193169045824 17577332193419046214 17577332193429046334 10684194047289944712 10684194047499945152 10684404048569946452 10684404048569946552 8147313225127646002 8147313225137646142 8147323225307646672 8147323225537647132 18147753227497649422 18147753227507649542 18147763227657649812 18147763227667649952 3084962244622887336 3084962244822887736 3085162245822888946 3085162245832889086 172587439397825240 172587439427825400 172617439677825990 172617439887826410 11773442445799008328 11773442445809008468 11773452445979008768 11773452445979008868 3326908373179458562 3326908373389459002 3327118374459460332 3327118374489460492 18254478108102264878 18254478108112264998 18254488108262265468 18254488108472265908 9808134036542716372 9808134036542716472 9808134036642716682 9808134036652716822 11190319384476371880 11190319384706372340 11190549385856373730 11190549385866373850 1384726432622207252 1384726432632207392 1384736432802207892 1384736433002208292 17296574426097018230 17296574426107018370 17296584426277018700 17296584426307018860 8850070353657468734 8850070353867469154 8850280354917470424 8850280354927470564 1821060461510293676 1821060461510293776 1821060461610294186 1821060461820294626 1821370463390296556 1821370463420296716 1821400463670297106 1821400463680297226 11311531754559431280 11311531754769431720 11311741755839433020 11311741755839433120 18399256949644369454 18399256949654369594 18399266949824370124 18399266950054370584 4653159176388316498 4653159176398316618 4653169176548316888 4653169176558317028 14653359177438318308 14653359177638318708 14653559178638319918 14653559178648320058 7709260978357103436 7709260978387103596 7709290978637104186 7709290978847104606 816352833608003784 816352833618003924 816362833788004224 816362833788004324 4623894489481247102 4623894489691247542 4624104490761248872 4624104490791249032 11711649684746185546 11711649684756185666 11711659684906186136 11711659685116186576 4581649637279974256 4581649637279974356 4581649637379974566 4581649637389974706 4581759638059975836 4581759638289976296 4581989639439977686 4581989639449977806 16624950180630035188 16624950180640035328 16624960180810035828 16624960181010036228 8178616109110486722 8178616109120486862 8178626109290487192 8178626109320487352 9958958579961234426 9958958580171234846 9959168581221236116 9959168581231236256 17046673775006172560 17046673775006172660 17046673775106173070 17046673775316173510 14929846207971968496 14929846208001968656 14929876208251969046 14929876208261969166 8036738062122867544 8036738062332867984 8036948063402869284 8036948063402869384 2482492913596791202 2482492913606791342 2482502913776791872 2482502914006792332 12482932915966794622 12482932915976794742 12482942916126795012 12482942916136795152 13310054068855183608 13310054069055184008 13310254070055185218 13310254070065185358 10397679263630121512 10397679263660121672 10397709263910122262 10397709264120122682 11799172641759390264 11799172641769390404 11799182641939390704 11799182641939390804 3352638569139840498 3352638569349840938 3352848570419842268 3352848570449842428 15319646253094906366 15319646253104906486 15319656253254906956 15319656253464907396 6873302181535357860 6873302181535357960 6873302181635358170 6873302181645358310 10619455503185298712 10619455503415299172 10619685504565300562 10619685504575300682 813862551331134084 813862551341134224 813872551511134724 813872551711135124 4644796724840107462 4644796724850107602 4644806725020107932 4644806725050108092 14645036726110109582 14645036726320110002 14645246727370111272 14645246727380111412 14714632658914256284 14714632658914256384 14714632659014256794 14714632659224257234 14714942660794259164 14714942660824259324 14714972661074259714 14714972661084259834 12164915986343593280 12164915986553593720 12165125987623595020 12165125987623595120 805897107718979838 805897107728979978 805907107898980508 805907108128980968 8170758082463943106 8170758082473943226 8170768082623943496 8170768082633943636 18170958083513944916 18170958083713945316 18171158084713946526 18171158084723946666 7540717648794328220 7540717648824328380 7540747649074328970 7540747649284329390 647809504045228568 647809504055228708 647819504225229008 647819504225229108 8689303209750036846 8689303209960037286 8689513211030038616 8689513211060038776 15777058405014975290 15777058405024975410 15777068405174975880 15777068405384976320 2911971960878348096 2911971960878348196 2911971960978348406 2911971960988348546 2912081961658349676 2912081961888350136 2912311963038351526 2912311963048351646 4085859197910575716 4085859197920575856 4085869198090576356 4085869198290576756 14086269200100578866 14086269200110579006 14086279200280579336 14086279200310579496 302838018913177162 302838019123177582 303048020173178852 303048020183178992 7390553213958115296 7390553213958115396 7390553214058115806 7390553214268116246 16500004543162259680 16500004543192259840 16500034543442260230 16500034543452260350 9606896397313158728 9606896397523159168 9607106398593160468 9607106398593160568 15566092200737214066 15566092200747214206 15566102200917214736 15566102201147215196 7119788129397665870 7119788129407665990 7119798129557666260 7119798129567666400 3465808674303978344 3465808674503978744 3466008675503979954 3466008675513980094 553433869078916248 553433869108916408 553463869358916998 553463869568917418 7867517018447617416 7867517018457617556 7867527018627617856 7867527018627617956 17867727019537619266 17867727019747619706 17867937020817621036 17867937020847621196 13146261769304815598 13146261769314815718 13146271769464816188 13146271769674816628 4699917697745267092 4699917697745267192 4699917697845267402 4699917697855267542 15002276420418423528 15002276420648423988 15002506421798425378 15002506421808425498 5196683468564258900 5196683468574259040 5196693468744259540 5196693468944259940 2999043654148830006 2999043654158830146 2999053654328830476 2999053654358830636 12999283655418832126 12999283655628832546 12999493656678833816 12999493656688833956 1425962240741396972 1425962240741397072 1425962240841397482 1425962241051397922 1426272242621399852 1426272242651400012 1426302242901400402 1426302242911400522 4270038906725252656 4270038906935253096 4270248908005254396 4270248908005254496 11357764101810190830 11357764101820190970 11357774101990191500 11357774102220191960 275406938014191762 275406938024191882 275416938174192152 275416938184192292 10275606939064193572 10275606939264193972 10275806940264195182 10275806940274195322 5194458815578686732 5194458815608686892 5194488815858687482 5194488816068687902 16748294744539138696 16748294744549138836 16748304744719139136 16748304744719139236 2642790260194703038 2642790260404703478 2643000261474704808 2643000261504704968 9730545455459641482 9730545455469641602 9730555455619642072 9730555455829642512 935590516361694000 935590516361694100 935590516461694310 935590516471694450 935700517141695580 935700517371696040 935930518521697430 935930518531697550 872255451624751668 872255451634751808 872265451804752308 872265452004752708 10872665453814754818 10872665453824754958 10872675453994755288 10872675454024755448 12647565970704279994 12647565970914280414 12647775971964281684 12647775971974281824 1288537092039666512 1288537092039666612 1288537092139667022 1288537092349667462 17437668258621073200 17437668258651073360 17437698258901073750 17437698258911073870 10544560112771972248 10544560112981972688 10544770114051973988 10544770114051974088 15646531430415461730 15646531430425461870 15646541430595462400 15646541430825462860 7200227359075913534 7200227359085913654 7200237359235913924 7200237359245914064 15132643237357675576 15132643237557675976 15132843238557677186 15132843238567677326 12220268432132613480 12220268432162613640 12220298432412614230 12220298432622614650 12780727914406550520 12780727914416550660 12780737914586550960 12780737914586551060 4334193841787000754 4334193841997001194 4334403843067002524 4334403843097002684 3838053072341348158 3838053072351348278 3838063072501348748 3838063072711349188 13838453074491351268 13838453074491351368 13838453074591351578 13838453074601351718 5440280701833454808 5440280702063455268 5440510703213456658 5440510703223456778 14081431823688841796 14081431823698841936 14081441823868842436 14081441824068842836 14405775539140041990 14405775539150042130 14405785539320042460 14405785539350042620 5959271466700492494 5959271466910492914 5959481467960494184 5959481467970494324 1972241921942659932 1972241921942660032 1972241922042660442 1972241922252660882 1972551923822662812 1972551923852662972 1972581924102663362 1972581924112663482 3711080378627485312 12432607881019452308"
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
    one (builtin.Loop.fold 0 (a b -> a * 3 + b) (builtin.Loop.takeThrough (x -> x Universal.>= n) flat)),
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
