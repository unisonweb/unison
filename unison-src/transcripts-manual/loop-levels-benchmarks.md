# Loop levels benchmarks

`Loop.flatMap`, `Loop.flatten` and loops combined across them, beside the same loops written
without them. A matrix of 1,000 rows of 1,000 columns in one array, read as a loop of two
levels; a million elements a run. Results are in picoseconds per element.

It uses only builtins, so it runs in a fresh codebase. Use an optimized build, with the JIT
on and off, under the watchdog:

```
stack build --work-dir .stack-work-opt unison-cli-main:exe:unison
unison-runtime/scripts/loop-fuzz/limit.pl 900 8000 env UNISON_JIT=on stack exec --work-dir .stack-work-opt unison -- -C /tmp/lb transcript.fork unison-src/transcripts-manual/loop-levels-benchmarks.md
unison-runtime/scripts/loop-fuzz/limit.pl 900 8000 env UNISON_JIT=off stack exec --work-dir .stack-work-opt unison -- -C /tmp/lb transcript.fork unison-src/transcripts-manual/loop-levels-benchmarks.md
```

Each row runs its pipeline until about 20 million elements have gone by (at least 4
times), after running it untimed for 300 ms. Record a run in
`unison-runtime/src/Unison/Runtime/Loop/benchmarks/`.

``` ucm :hide
scratch/main> builtins.mergeio

scratch/main> load unison-runtime/src/Unison/Runtime/Loop/library.u

scratch/main> update
```

``` unison :hide
use Nat + * /
use Universal < > <= >= ==

now : '{IO} Nat
now = do match Clock.internals.monotonic () with
  Right t -> Int.truncate0 (Clock.internals.sec t) * 1000000000 + Clock.internals.nsec t
  Left _ -> 0

repeat : Nat -> '{g} () ->{g} ()
repeat n act = if n == 0 then () else
  act()
  repeat (Nat.drop n 1) act

-- picoseconds per element, for a pipeline of `elements` elements
bench : Text -> Nat -> '{IO, Exception} () ->{IO, Exception} (Text, Nat)
bench name elements act =
  r = 20000000 / elements
  reps = if r < 4 then 4 else r
  w0 = now()
  warm _ = if Nat.drop now() w0 < 300000000 then
      act()
      warm ()
    else ()
  act()
  warm ()
  t0 = now()
  repeat reps act
  t1 = now()
  (name, Nat.drop t1 t0 * 1000 / (reps * elements))

sink : a -> ()
sink _ = ()

-- the README's derived operations
Loop.range : Nat -> Nat -> Loop p (Nest One) Nat
Loop.range start stop =
  fromZero = Loop.expand (Loop.scalar (Nat.drop stop start))
  if start == 0 then fromZero else Loop.map (i -> i + start) fromZero

Loop.fromArray : PrimitiveArray a -> Loop p (Nest One) a
Loop.fromArray a = Loop.read a (Loop.range 0 (PrimitiveArray.size a))

Loop.run : Loop () One r ->{Exception} r
Loop.run l = match Loop.runOptional l with
  Some r -> r
  None -> Exception.raise (Failure (typeLink Loop) "Loop.run: the result is empty" (Any ()))

Loop.Sink.value : Loop () One r -> Loop.Sink g r
Loop.Sink.value l =
  present = cases
    Some r -> r
    None -> Exception.raise (Failure (typeLink Loop) "Loop.Sink.value: the result is empty" (Any ()))
  Loop.Sink.map present (Loop.Sink.valueOptional l)

Loop.orElse : Loop p d a -> Loop p d a -> Loop p d a
Loop.orElse = Loop.alignWith (x -> x) (y -> y) (x _ -> x)

Loop.expandWith : (a -> Nat) -> (a -> Nat -> b) -> Loop p d a -> Loop p (Nest d) b
Loop.expandWith len elem l =
  js = Loop.expand (Loop.map len l)
  Loop.zipWith elem (Loop.broadcast l js) js

mean : Loop p (Nest d) Float -> Loop p d Float
mean l = Loop.zipWith (Float./) (Loop.reduce -0.0 (Float.+) l) (Loop.reduce -0.0 (Float.+) (Loop.map (_ -> 1.0) l))

slidingMean : Nat -> PrimitiveArray Float -> Loop p (Nest One) Float
slidingMean w x =
  i = Loop.range 0 (Nat.drop (PrimitiveArray.size x + 1) w)
  j = Loop.expand (Loop.map (_ -> w) i)
  mean (Loop.read x (Loop.zipWith (+) (Loop.broadcast i j) j))

csrTimes : PrimitiveArray Nat -> PrimitiveArray Float -> PrimitiveArray Nat -> PrimitiveArray Float -> Loop p (Nest One) Float
csrTimes rowPtr vals cols x =
  r = Loop.range 0 (Nat.drop (PrimitiveArray.size rowPtr) 1)
  starts = Loop.read rowPtr r
  lengths = Loop.zipWith Nat.drop (Loop.read rowPtr (Loop.map Nat.increment r)) starts
  js = Loop.expand lengths
  k = Loop.zipWith (+) (Loop.broadcast starts js) js
  Loop.reduce -0.0 (Float.+) (Loop.zipWith (Float.*) (Loop.read vals k) (Loop.read x (Loop.read cols k)))

Optional.map : (a -> b) -> Optional a -> Optional b
Optional.map f = cases
  Some a -> Some (f a)
  None -> None

minIndex : Loop p (Nest d) Nat -> Loop p d (Optional Nat)
minIndex l =
  pick = cases
    None, b -> b
    a, None -> a
    Some (x, i), Some (y, j) -> if (y < x) || ((y == x) && (j < i)) then Some (y, j) else Some (x, i)
  Loop.map (Optional.map (cases (_, i) -> i)) (Loop.reduce None pick (Loop.zipWith (x i -> Some (x, i)) l (Loop.index l)))

half : Nat -> Optional Nat
half x = if Nat.mod x 2 == 0 then Some (x / 2) else None

-- the least value and its place (an Optional of a pair as the reduction's value)
leastAt : Optional (Nat, Nat) -> Optional (Nat, Nat) -> Optional (Nat, Nat)
leastAt a b = match (a, b) with
  (None, y) -> y
  (x, None) -> x
  (Some (x, i), Some (y, j)) -> if (y < x) || ((y == x) && (j < i)) then Some (y, j) else Some (x, i)

-- a running value that is an Either: added to on the left, doubled on the right
alternate : Either Nat Nat -> Nat -> Either Nat Nat
alternate acc x = match acc with
  Left a -> Right (a + x)
  Right b -> Left (Nat.mod (b * 2 + x) 1000003)

leftOr : Either Nat Nat -> Nat
leftOr = cases
  Left a -> a
  Right b -> b

-- arrays of n elements
natsOf : Nat -> (Nat -> Nat) ->{IO, Exception} PrimitiveArray Nat
natsOf n f =
  a = MutablePrimitiveArray.Nats.IO.new n
  go i = if i == n then () else
    MutablePrimitiveArray.write a i (f i)
    go (i + 1)
  go 0
  MutablePrimitiveArray.freeze a

floatsOf : Nat -> (Nat -> Float) ->{IO, Exception} PrimitiveArray Float
floatsOf n f =
  a = MutablePrimitiveArray.Floats.IO.new n
  go i = if i == n then () else
    MutablePrimitiveArray.write a i (f i)
    go (i + 1)
  go 0
  MutablePrimitiveArray.freeze a

(|>) : a -> (a ->{g} b) ->{g} b
a |> f = f a

-- a loop of rows of an array: r rows of c columns
matrix : PrimitiveArray a -> Nat -> Nat -> Loop p (Nest (Nest One)) a
matrix a r c =
  i = Loop.range 0 r
  js = Loop.expand (Loop.map (_ -> c) i)
  Loop.read a (Loop.zipWith (+) (Loop.broadcast (Loop.map (x -> x * c) i) js) js)

-- three levels: r of c of d
cube : PrimitiveArray a -> Nat -> Nat -> Nat -> Loop p (Nest (Nest (Nest One))) a
cube a r c d =
  i = Loop.range 0 r
  js = Loop.expand (Loop.map (_ -> c) i)
  row = Loop.zipWith (+) (Loop.broadcast (Loop.map (x -> x * c) i) js) js
  ks = Loop.expand (Loop.map (_ -> d) row)
  Loop.read a (Loop.zipWith (+) (Loop.broadcast (Loop.map (x -> x * d) row) ks) ks)

Loop.under : Loop q (Nest One) a -> Loop p d b -> Loop p (Nest d) a
Loop.under v l = Loop.flatMap (_ -> Loop.capture v) l

Loop.across : Loop q (Nest One) a -> Loop p (Nest d) b -> Loop p (Nest d) a
Loop.across v c = Loop.zipWith (x _ -> x) (Loop.under v (Loop.parents c)) c

rows : '{IO, Exception} [(Text, Nat)]
rows = do
  r = 1000
  c = 1000
  n = r * c
  fs = floatsOf n (i -> Nat.toFloat (Nat.mod (i * 7919) 1000) Float./ 7.0)
  ns = natsOf n (i -> Nat.mod (i * 7919) 1000)
  v = floatsOf c (i -> Nat.toFloat (Nat.mod (i * 104729) 1000) Float./ 3.0)
  mf = matrix fs r c
  mn = matrix ns r c
  ff = Loop.flatten mf
  fn = Loop.flatten mn
  -- the same elements in rows of another length
  gf = Loop.flatten (matrix fs 500 2000)
  gn = Loop.flatten (matrix ns 500 2000)
  cf = cube fs 100 100 100
  cn = cube ns 100 100 100
  sumNat l = sink (Loop.run (Loop.reduce 0 (+) l))
  sumFloat l = sink (Loop.run (Loop.reduce -0.0 (Float.+) l))
  rowSums l = Loop.reduce -0.0 (Float.+) l
  cols = Loop.expand (Loop.map (_ -> c) (Loop.range 0 r))
  [ bench "matrix times vector, the vector read at the column" n do
      sumFloat (rowSums (Loop.zipWith (Float.*) mf (Loop.read v cols))),
    bench "matrix times vector, both loops (across)" n do
      sumFloat (rowSums (Loop.zipWith (Float.*) mf (Loop.across (Loop.fromArray v) mf))),
    bench "matrix times vector, rows a flatMap of their numbers" n do
      m = Loop.flatMap (i -> Loop.read fs (Loop.zipWith (+) (Loop.spread (Loop.map (x -> x * c) i) (Loop.range 0 c)) (Loop.range 0 c))) (Loop.range 0 r)
      sumFloat (rowSums (Loop.zipWith (Float.*) m (Loop.read v cols))),
    bench "a new array of the matrix" n do
      sink (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Floats.IO.new mf)),
    bench "a new array of the matrix flattened" n do
      sink (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Floats.IO.new ff)),
    bench "floats summed: each row's sum, summed" n do sumFloat (rowSums mf),
    bench "floats summed: flattened" n do sumFloat ff,
    bench "Nats summed: each row's sum, summed" n do sumNat (Loop.reduce 0 (+) mn),
    bench "Nats summed: flattened" n do sumNat fn,
    bench "a scan of each row, summed (Nats)" n do sumNat (Loop.reduce 0 (+) (Loop.scan 0 (+) mn)),
    bench "a scan of the matrix flattened, summed (Nats)" n do sumNat (Loop.scan 0 (+) fn),
    bench "a scan by Float.+ of the matrix flattened, summed" n do sumFloat (Loop.scan -0.0 (Float.+) ff),
    bench "a scanLeft by Float.+ of the matrix flattened, folded" n do
      sink (Loop.run (Loop.foldLeft 0.0 (a b -> b) (Loop.scanLeft -0.0 (Float.+) ff))),
    bench "a fold of the matrix flattened" n do sink (Loop.run (Loop.foldLeft 0 (a b -> a * 3 + b) fn)),
    bench "index of the matrix flattened, summed" n do sumNat (Loop.index fn),
    bench "the matrix flattened, times an array (zipWith), summed: floats" n do
      sumFloat (Loop.zipWith (Float.*) ff (Loop.fromArray fs)),
    bench "the matrix flattened, times an array (zipWith), summed: Nats" n do
      sumNat (Loop.zipWith (*) fn (Loop.fromArray ns)),
    bench "two flattened loops of different rows (zipWith), summed: floats" n do
      sumFloat (Loop.zipWith (Float.*) ff gf),
    bench "two flattened loops of different rows (zipWith), summed: Nats" n do
      sumNat (Loop.zipWith (*) fn gn),
    bench "the matrix flattened and an array (alignWith), summed: Nats" n do
      sumNat (Loop.alignWith (x -> x) (y -> y) (+) fn (Loop.fromArray ns)),
    bench "a reduce of pairs of each row, reduced" n do
      add = cases (a, s), (b, t) -> (a + b, s Float.+ t)
      sink (Loop.run (Loop.reduce (0, 0.0) add (Loop.reduce (0, 0.0) add (Loop.zipWith (x y -> (x, y)) mn mf)))),
    bench "a reduce of pairs along the matrix flattened" n do
      sink (Loop.run (Loop.reduce (0, 0.0) (cases (a, s), (b, t) -> (a + b, s Float.+ t)) (Loop.zipWith (x y -> (x, y)) fn ff))),
    bench "a takeThrough along the matrix flattened that never passes, folded" n do
      sink (Loop.run (Loop.foldLeft 0 (+) (Loop.takeThrough (x -> x > 5000) fn))),
    bench "three levels flattened twice, summed: floats" n do sumFloat (Loop.flatten (Loop.flatten cf)),
    bench "three levels flattened twice, summed: Nats" n do sumNat (Loop.flatten (Loop.flatten cn)),
    bench "three levels: each sum, summed: floats" n do sumFloat (rowSums (rowSums cf)),
    bench "a fold of three levels flattened twice" n do
      sink (Loop.run (Loop.foldLeft 0 (a b -> a * 3 + b) (Loop.flatten (Loop.flatten cn)))),
    bench "rows with no last slot, flattened, a million slots to the cut, folded" n do
      sink (Loop.run (Loop.foldLeft 0 (+) (Loop.takeThrough (x -> x >= 999999) (Loop.flatten (Loop.flatMap (_ -> Loop.nats) (Loop.range 0 3)))))),
    -- sum types
    bench "Optional values of the matrix flattened, somes, summed: Nats" n do
      sumNat (Loop.somes (Loop.map half fn)),
    bench "the least element of the matrix flattened and its place (reduce of an Optional pair)" n do
      sink (Loop.run (Loop.reduce None leastAt (Loop.zipWith (x i -> Some (x, i)) fn (Loop.index fn)))),
    bench "the least element of each row and its place, the least of those" n do
      sink (Loop.run (Loop.reduce None leastAt (Loop.reduce None leastAt (Loop.zipWith (x i -> Some (x, i)) mn (Loop.index mn))))),
    bench "a scanLeft with an Either running value along the matrix flattened, summed" n do
      sumNat (Loop.map leftOr (Loop.scanLeft (Left 0) alternate fn)),
    bench "Optional values of two flattened loops of different rows, somes, summed" n do
      sumNat (Loop.somes (Loop.map half (Loop.zipWith (+) fn gn)))
  ]
```

``` ucm
scratch/main> update

scratch/main> run rows
```
