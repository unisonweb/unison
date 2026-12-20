# Numeric array benchmarks

The operations on packed numeric arrays, as loops (`unison-runtime/src/Unison/Runtime/Loop/README.md`), each
by a builtin function and by lambdas the runtime compiles, beside the same loop written by
hand in Unison over `read` and `write`. (The rows marked generic call a function through
another, which the planner now sees through: they were the generic path's rows when the
operations were builtins, and are kept to show it.) Results are in picoseconds per element,
at 1,000 elements (in L1) and 100,000 (beyond it).

It uses only builtins, so it runs in a fresh codebase. Use an optimized build, with the JIT
off and on:

```
stack build --work-dir .stack-work-opt
UNISON_JIT=off stack exec --work-dir .stack-work-opt unison -- -C /tmp/nb transcript.fork unison-src/transcripts-manual/numeric-benchmarks.md
UNISON_JIT=on stack exec --work-dir .stack-work-opt unison -- -C /tmp/nb transcript.fork unison-src/transcripts-manual/numeric-benchmarks.md
```

Each row runs its operation until about 20 million elements have gone by (at least 4 times),
after running it untimed for 300 ms: under the JIT a loop is compiled in the background, and
the row is to time the compiled loop.

``` ucm :hide
scratch/main> builtins.mergeio

scratch/main> load unison-runtime/src/Unison/Runtime/Loop/library.u

scratch/main> update
```

``` unison :hide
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
```

``` ucm :hide
scratch/main> update
```

``` unison :hide
use Nat + - * / == <

now : '{IO} Nat
now = do match Clock.internals.monotonic () with
  Right t -> Int.truncate0 (Clock.internals.sec t) * 1000000000 + Clock.internals.nsec t
  Left _ -> 0

repeat : Nat -> '{g} () ->{g} ()
repeat n act = if n == 0 then () else
  act()
  repeat (n - 1) act

-- picoseconds per element
bench : Text -> Nat -> '{IO, Exception} () ->{IO, Exception} (Text, Nat, Nat)
bench name n act =
  r = 20000000 / n
  reps = if r < 4 then 4 else r
  w0 = now()
  warm _ = if now() - w0 < 300000000 then
      act()
      warm ()
    else ()
  act()
  warm ()
  t0 = now()
  repeat reps act
  t1 = now()
  (name, n, (t1 - t0) * 1000 / (reps * n))

floats : Nat ->{IO} MutablePrimitiveArray {IO} Float
floats n =
  a = MutablePrimitiveArray.Floats.IO.new n
  go i = if i == n then () else
    MutablePrimitiveArray.write a i (Nat.toFloat (Nat.mod (i * 7919) 1000) Float./ 7.0)
    go (i + 1)
  match catch '(go 0) with _ -> ()
  a

catch : '{g, Exception} a ->{g} Either Failure a
catch c = handle c() with cases
  { a } -> Right a
  { Exception.raise f -> _ } -> Left f

sink : a -> ()
sink _ = ()

handSum : MutablePrimitiveArray {IO} Float -> Nat ->{IO, Exception} Float
handSum a n =
  go acc i = if i == n then acc else go (acc Float.+ MutablePrimitiveArray.read a i) (i + 1)
  go 0.0 0

handScale : MutablePrimitiveArray {IO} Float -> MutablePrimitiveArray {IO} Float -> Nat ->{IO, Exception} ()
handScale d a n =
  go i = if i == n then () else
    MutablePrimitiveArray.write d i (2.0 Float.* MutablePrimitiveArray.read a i)
    go (i + 1)
  go 0

-- a function the compiler can't see through: lambdas calling it run the generic loop
opaque : Float -> Float
opaque x = x

range : Nat -> Loop p (Nest One) Nat
range n = Loop.expand (Loop.scalar n)

fromArray : PrimitiveArray a -> Nat -> Loop p (Nest One) a
fromArray a n = Loop.read a (range n)

-- the slots that aren't holes, each in a child space of one
compact : Loop p d a -> Loop p (Nest d) a
compact l = Loop.broadcast l (Loop.expand (Loop.map (_ -> 1) l))

-- the reference's convolve (unison-runtime/src/Unison/Runtime/Loop/reference.u): a fold over pairs of tap and
-- input under each output, which the runtime recognizes
convolve : (b -> k -> a -> b) -> b -> PrimitiveArray k -> Nat -> Nat -> PrimitiveArray a -> Nat -> Nat -> Loop p (Nest One) b
convolve step z kernel kOff kLen x xOff len =
  i = range len
  j = Loop.expand (Loop.map (_ -> kLen) i)
  ks = Loop.read kernel (Loop.map (t -> kOff + t) j)
  xs = Loop.read x (Loop.zipWith (o t -> xOff + o + t) (Loop.broadcast i j) j)
  Loop.foldLeft z (acc -> cases (k, v) -> step acc k v) (Loop.zipWith (k v -> (k, v)) ks xs)

-- a fold over each window that isn't the reference's convolve: a child space of pairs
dots : PrimitiveArray Float -> Nat -> PrimitiveArray Float -> Nat -> Loop p (Nest One) Float
dots kernel kLen x len =
  i = range len
  j = Loop.expand (Loop.map (_ -> kLen) i)
  xs = Loop.read x (Loop.zipWith (o t -> o + t) (Loop.broadcast i j) j)
  Loop.reduce -0.0 (Float.+) (Loop.zipWith (Float.*) (Loop.read kernel j) xs)

slidingMean : Nat -> PrimitiveArray Float -> Nat -> Loop p (Nest One) Float
slidingMean w x n =
  i = range (n - w + 1)
  j = Loop.expand (Loop.map (_ -> w) i)
  vs = Loop.read x (Loop.zipWith (s t -> s + t) (Loop.broadcast i j) j)
  Loop.map (sum -> sum Float./ Nat.toFloat w) (Loop.reduce -0.0 (Float.+) vs)

rows : Nat ->{IO, Exception} [(Text, Nat, Nat)]
rows n =
  use Loop reduce fold map zipWith scan filter
  use Loop.Sink into scatterWith
  view = MutablePrimitiveArray.unsafeFreeze
  am = floats n
  a = view am
  b = view (floats n)
  d = MutablePrimitiveArray.Floats.IO.new n
  is = MutablePrimitiveArray.Ints.IO.new n
  ks = view (floats 5)
  idx = MutablePrimitiveArray.Nats.IO.new n
  _ = Loop.Sink.run (into idx 0 (map (x -> Nat.mod (Int.truncate0 (Float.truncate x)) 64) (fromArray a n)))
  e = floats n
  ev = view e
  idxv = view idx
  nd = MutablePrimitiveArray.Nats.IO.new n
  hist = MutablePrimitiveArray.Nats.IO.new 64
  c = 3.0
  [ bench "reduce Float.+" n do sink (Loop.run (reduce -0.0 (Float.+) (fromArray a n))),
    bench "reduce Float.+, generic" n do sink (Loop.run (reduce -0.0 (x y -> opaque x Float.+ y) (fromArray a n))),
    bench "fold Float.+" n do sink (Loop.run (fold 0.0 (Float.+) (fromArray a n))),
    bench "sum, by hand" n do sink (handSum am n),
    bench "dot product" n do sink (Loop.run (reduce -0.0 (Float.+) (zipWith (Float.*) (fromArray a n) (fromArray b n)))),
    bench "map (2.0 *)" n do sink (Loop.Sink.run (into d 0 (map ((Float.*) 2.0) (fromArray a n)))),
    bench "map (x -> 2.0 * x)" n do sink (Loop.Sink.run (into d 0 (map (x -> 2.0 Float.* x) (fromArray a n)))),
    bench "map (x -> 2.0 * x + c)" n do sink (Loop.Sink.run (into d 0 (map (x -> 2.0 Float.* x Float.+ c) (fromArray a n)))),
    bench "map (x -> 2.0 * x + c) in place" n do sink (Loop.Sink.run (into e 0 (map (x -> 2.0 Float.* x Float.+ c) (fromArray ev n)))),
    bench "map (x -> Nat.mod x 7 + 1)" n do sink (Loop.Sink.run (into nd 0 (map (x -> Nat.mod x 7 Nat.+ 1) (fromArray idxv n)))),
    bench "map (x -> if x > c then c else x)" n do sink (Loop.Sink.run (into d 0 (map (x -> if Float.gt x c then c else x) (fromArray a n)))),
    bench "map (2.0 *), generic" n do sink (Loop.Sink.run (into d 0 (map (x -> 2.0 Float.* opaque x) (fromArray a n)))),
    bench "map (2.0 *), by hand" n do handScale d am n,
    bench "map Float.truncate" n do sink (Loop.Sink.run (into is 0 (map Float.truncate (fromArray a n)))),
    bench "zipWith Float.+" n do sink (Loop.Sink.run (into d 0 (zipWith (Float.+) (fromArray a n) (fromArray b n)))),
    bench "zipWith (x y -> x * y + c)" n do sink (Loop.Sink.run (into d 0 (zipWith (x y -> x Float.* y Float.+ c) (fromArray a n) (fromArray b n)))),
    bench "zipWith Float.+, generic" n do sink (Loop.Sink.run (into d 0 (zipWith (x y -> opaque x Float.+ y) (fromArray a n) (fromArray b n)))),
    bench "scan Float.+" n do sink (Loop.Sink.run (into d 0 (scan -0.0 (Float.+) (fromArray a n)))),
    bench "scan Float.+, generic" n do sink (Loop.Sink.run (into d 0 (scan -0.0 (x y -> opaque x Float.+ y) (fromArray a n)))),
    bench "filter (x -> x < c), packed into an array" n do sink (Loop.Sink.run (into d 0 (compact (filter (x -> Float.lt x c) (fromArray a n))))),
    bench "filter (x -> x < c), collected" n do sink (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Floats.IO.new (filter (x -> Float.lt x c) (fromArray a n)))),
    bench "filter, map, reduce" n do sink (Loop.run (reduce -0.0 (Float.+) (map (x -> 2.0 Float.* x) (filter (x -> Float.lt x c) (fromArray a n))))),
    bench "convolve mulAdd 5 taps" n do sink (Loop.Sink.run (into d 0 (convolve (acc k x -> Float.mulAdd k x acc) 0.0 ks 0 5 a 0 (n Nat.- 4)))),
    bench "windows of 5 times 5 taps, summed" n do sink (Loop.Sink.run (into d 0 (dots ks 5 a (n Nat.- 4)))),
    bench "sliding mean of 5" n do sink (Loop.Sink.run (into d 0 (slidingMean 5 a n))),
    bench "scatterWith Float.+ into 64" n do sink (Loop.Sink.run (scatterWith (Float.+) d (fromArray idxv n) (fromArray a n))),
    bench "histogram of 64 bins computed" n do sink (Loop.Sink.run (scatterWith (Nat.+) hist (map (x -> Nat.mod (Int.truncate0 (Float.truncate x)) 64) (fromArray a n)) (map (_ -> 1) (range n)))),
    bench "sort Floats" n do MutablePrimitiveArray.Floats.sort d 0 am 0 n ]

main : '{IO, Exception} [(Text, Nat, Nat)]
main = do rows 1000 List.++ rows 100000
```

``` ucm
scratch/main> run main
```
