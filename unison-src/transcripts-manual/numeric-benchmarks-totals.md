# Numeric loop benchmarks: totals and nested loops

More rows for the loops of `numeric-benchmarks.md`, which has the plain maps, zips,
reductions and filters: folds, reductions and scans by a lambda (of one word and of
tuples), totals within the rows of an array (rows of 8 and of 100), and a matrix product.
Results are in picoseconds per element (per multiply-add for the product), at 1,000
elements and 100,000.

Run it as `numeric-benchmarks.md` is run: an optimized build, with the JIT off and on, and
with `UNISON_LOOP_IR=c` for the one IR of loops ("Unison.Runtime.Loop.IR").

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

Loop.Sink.value : Loop () Loop.One r -> Loop.Sink g r
Loop.Sink.value l =
  present = cases
    Some r -> r
    None -> Exception.raise (Failure (typeLink Loop) "Loop.Sink.value: the result is empty" (Any ()))
  Loop.Sink.map present (Loop.Sink.valueOptional l)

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

matProd : PrimitiveArray Float -> PrimitiveArray Float -> Nat -> Loop p (Nest One) Float
matProd a b m =
  p = range (m * m)
  k = Loop.expand (Loop.map (_ -> m) p)
  ia = Loop.zipWith (s t -> s + t) (Loop.broadcast (Loop.map (q -> q / m * m) p) k) k
  ib = Loop.zipWith (j t -> t * m + j) (Loop.broadcast (Loop.map (q -> Nat.mod q m) p) k) k
  Loop.reduce -0.0 (Float.+) (Loop.zipWith (Float.*) (Loop.read a ia) (Loop.read b ib))

rowSums : PrimitiveArray Float -> Nat -> Nat -> Loop p (Nest One) Float
rowSums a w n =
  i = range (n / w)
  j = Loop.expand (Loop.map (_ -> w) i)
  Loop.reduce -0.0 (Float.+) (Loop.read a (Loop.zipWith (s t -> s * w + t) (Loop.broadcast i j) j))

rowFolds : PrimitiveArray Float -> Nat -> Nat -> Loop p (Nest One) Float
rowFolds a w n =
  i = range (n / w)
  j = Loop.expand (Loop.map (_ -> w) i)
  Loop.foldLeft 0.0 (acc x -> acc Float.* 0.5 Float.+ x) (Loop.read a (Loop.zipWith (s t -> s * w + t) (Loop.broadcast i j) j))

rows : Nat ->{IO, Exception} [(Text, Nat, Nat)]
rows n =
  use Loop reduce fold foldLeft map zipWith scan filter scanLeft
  use Loop.Sink into scatterWith
  view = MutablePrimitiveArray.unsafeFreeze
  am = floats n
  a = view am
  b = view (floats n)
  d = MutablePrimitiveArray.Floats.IO.new n
  d2 = MutablePrimitiveArray.Floats.IO.new n
  nd = MutablePrimitiveArray.Nats.IO.new n
  c = 3.0
  m = if n == 1000 then 31 else 316
  [ bench "foldLeft (acc x -> acc * 0.5 + x)" n do sink (Loop.run (foldLeft 0.0 (acc x -> acc Float.* 0.5 Float.+ x) (fromArray a n))),
    bench "foldLeft count and sum" n do sink (Loop.run (foldLeft (0, 0.0) (cases (k, s), x -> (k Nat.+ 1, s Float.+ x)) (fromArray a n))),
    bench "foldLeft count of x < c" n do sink (Loop.run (foldLeft 0 (k x -> if Float.lt x c then k Nat.+ 1 else k) (fromArray a n))),
    bench "reduce max by a lambda" n do sink (Loop.run (reduce 0.0 (x y -> if Float.gt x y then x else y) (fromArray a n))),
    bench "reduce min and max" n do sink (Loop.run (reduce (1000.0, 0.0) (cases (p, q), (r, s) -> (if Float.lt p r then p else r, if Float.gt q s then q else s)) (map (x -> (x, x)) (fromArray a n)))),
    bench "reduce sum and sum of squares" n do sink (Loop.run (reduce (0.0, 0.0) (cases (p, q), (r, s) -> (p Float.+ r, q Float.+ s)) (map (x -> (x, x Float.* x)) (fromArray a n)))),
    bench "scan max by a lambda" n do sink (Loop.Sink.run (into d 0 (scan 0.0 (x y -> if Float.gt x y then x else y) (fromArray a n)))),
    bench "scanLeft (acc x -> acc * 0.5 + x)" n do sink (Loop.Sink.run (into d 0 (scanLeft 0.0 (acc x -> acc Float.* 0.5 Float.+ x) (fromArray a n)))),
    bench "scanLeft Float.+" n do sink (Loop.Sink.run (into d 0 (scanLeft 0.0 (Float.+) (fromArray a n)))),
    bench "map of a scan" n do sink (Loop.Sink.run (into d 0 (map (x -> x Float.* 2.0) (scan -0.0 (Float.+) (map (x -> x Float.+ c) (fromArray a n)))))),
    bench "two maps of one loop into two arrays" n do
      l = map (x -> x Float.* 2.0) (fromArray a n)
      sink (Loop.Sink.run (into d 0 (map (x -> x Float.+ c) l)))
      sink (Loop.Sink.run (into d2 0 (map (x -> x Float.- c) l))),
    bench "sum and count: two results, one run" n do
      l = fromArray a n
      sink (Loop.run (zipWith (t k -> t Float./ Nat.toFloat k) (reduce -0.0 (Float.+) l) (foldLeft 0 (k _ -> k Nat.+ 1) l))),
    bench "sum and count: two runs" n do
      l = fromArray a n
      sink (Loop.run (reduce -0.0 (Float.+) l))
      sink (Loop.run (foldLeft 0 (k _ -> k Nat.+ 1) l)),
    bench "min and max of a map: two results, one run" n do
      l = map (x -> x Float.* 2.0 Float.+ c) (fromArray a n)
      sink (Loop.Sink.run (Loop.Sink.map2 (p q -> (p, q)) (Loop.Sink.value (reduce 1000.0 (x y -> if Float.lt x y then x else y) l)) (Loop.Sink.value (reduce 0.0 (x y -> if Float.gt x y then x else y) l)))),
    bench "two maps of one loop into two arrays, one run" n do
      l = map (x -> x Float.* 2.0) (fromArray a n)
      sink (Loop.Sink.run (Loop.Sink.map2 (p q -> p Nat.+ q) (into d 0 (map (x -> x Float.+ c) l)) (into d2 0 (map (x -> x Float.- c) l)))),
    bench "row sums, rows of 8" n do sink (Loop.Sink.run (into d 0 (rowSums a 8 n))),
    bench "row sums, rows of 100" n do sink (Loop.Sink.run (into d 0 (rowSums a 100 n))),
    bench "row folds by a lambda, rows of 8" n do sink (Loop.Sink.run (into d 0 (rowFolds a 8 n))),
    bench "row folds by a lambda, rows of 100" n do sink (Loop.Sink.run (into d 0 (rowFolds a 100 n))),
    bench "matrix product (per multiply-add)" (m * m * m) do sink (Loop.Sink.run (into d 0 (matProd a b m))),
    bench "filter then map, collected" n do sink (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Floats.IO.new (map (x -> x Float.* 2.0) (filter (x -> Float.lt x c) (fromArray a n))))) ]

main : '{IO, Exception} [(Text, Nat, Nat)]
main = do rows 1000 List.++ rows 100000
```

``` ucm
scratch/main> run main
```
