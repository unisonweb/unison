# A crash under the JIT, with loops (fixed 2026-12-01)

Run with the JIT on and a low threshold, on the generic path:

```
UNISON_OPTIMIZATIONS=-kernels UNISON_JIT=on UNISON_JIT_THRESHOLD=5 unison transcript.fork unison-src/transcripts-manual/jit-loops-crash.md
```

Before the fix it ended in a segfault in `unison_jit_exit_frame` (`fp` a tagged heap pointer),
or a panic on a value in the wrong place (`mismatched foreign calling convention for Seq` on
a `MutablePrimitiveArray`), three runs in three on arm64; with the JIT off or `eager` it
completed. Now it completes every time.

The cause was in the worker calling convention on arm64, not in the loops. `pipeline`'s local
`grow` compiles to a worker of six argument pairs, and one of its branches calls a worker of
four. Past the third pair, arguments went on the C stack, where a `tailcc` callee pops them.
After such a call the caller's stack pointer is too high until the `sub sp` that follows it,
LLVM's arm64 backend resolves frame offsets as if it weren't, and the register allocator had
put the reload of `grow`'s frame pointer exactly there:

```
bl   _u766_0_w
ldr  x30, [sp, #240]    ; reads the slot sixteen bytes up: a boxed value
sub  sp, sp, #16
```

The fix passes no argument on the C stack on arm64: the pairs past the third go through the
JIT's context (`regPairs` and `passArgs` in Unison.Runtime.JIT.Codegen; design.md, "The
register entry"; development.md has the way the bug was found).

What made it hard to see: every heap object was well formed (a verifier that
walked the values at each loop builder and the boxed stack at foreign calls found nothing;
it has since been removed), the debug RTS's sanity checks passed, and it went away
under `UNISON_JIT_DISABLE=worker` and `UNISON_JIT_STRESS=callee=1`, and when `grow` captured
its three variables in one tuple (fewer pairs, another register allocation).

``` ucm :hide
scratch/main> builtins.mergeio

scratch/main> load unison-runtime/src/Unison/Runtime/Loop/library.u

scratch/main> update
```

A few definitions the base library would normally provide, under the names the reference
uses, and a way to catch a failure.

``` unison :hide
use Nat + == <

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

-- The slots of a loop, in path order, a hole as None. A loop's holes can't be seen from
-- outside, so this asks the loop itself: a segment of one under every slot (index has no
-- holes), each holding the slot's value or a hole, reduced back up with None for the hole.
toSlots : Loop () d a ->{Exception} [Optional a]
toSlots l =
  one = Loop.expand (Loop.map (_ -> 1) (Loop.index l))
  pick a b = match b with
    None -> a
    _ -> b
  opts = Loop.reduce None pick (Loop.broadcast (Loop.map Some l) one)
  ImmutableArray.toList (Loop.run (Loop.collectBoxed opts))

nats xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Nats.fromList xs)

floats xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Floats.fromList xs)

ints xs = MutablePrimitiveArray.Scope.thaw (PrimitiveArray.Ints.fromList xs)
```

``` ucm :hide
scratch/main> update
```

The derived operations, as the reference defines them, with `MutablePrimitiveArray` in place
of the reference's boxed arrays.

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

fromNats xs = Loop.fromArray (PrimitiveArray.Nats.fromList xs) 0 (List.size xs)

fromFloats xs = Loop.fromArray (PrimitiveArray.Floats.fromList xs) 0 (List.size xs)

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

## Random pipelines

Pipelines over a root space chosen at random, each built together with a model of its slots
(a list, a hole as `None`), at lengths on both sides of the runner's blocks of 4096 slots.
Each pipeline's results, all from one run, must equal the model's: a reduction, a fold, a
write (a hole leaves its element alone), a collect and a collectBoxed. Some lambdas call a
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

-- a running fold over the slots, the hole's slot a hole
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
  arr = PrimitiveArray.Nats.fromList elems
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
      p = match below s1 11 with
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
        _ -> pZip (x y -> x Nat.* c2 Nat.+ y Nat.+ c1) (any s3) (any (rnd s3))
      grow s3 (steps Nat.- 1) (ps :+ p)
  ps = grow (rnd (rnd (rnd s0))) (Nat.increment (below (rnd seed) 6)) [pRange n]
  match List.at! (List.size ps Nat.- 1) ps with
    P l xs ->
      _ = l
      r = List.size (List.foldLeft (acc i -> acc :+ (i, Nat.toText i)) [] (List.range 0 60000))
      Nat.eq r 0
```

``` ucm :hide
scratch/main> update
```

``` unison
> try do List.map (s -> (s, pipeline s)) [7, 7, 7, 7, 7]
```

``` unison
> try do pipeline 7
```
