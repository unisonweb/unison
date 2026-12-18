# Loop README benchmarks

The speed of each example of `unison-runtime/src/Unison/Runtime/Loop/README.md`, at 100,000
elements. Each row is the README's pipeline over arrays of that size, with a result that
makes it run (a sum, or a new array). Results are in picoseconds per element; the README
states them as elements per second (10^12 divided by the figure).

It uses only builtins, so it runs in a fresh codebase. Use an optimized build, with the JIT
on and off:

```
stack build --work-dir .stack-work-opt unison-cli-main:exe:unison
UNISON_JIT=on stack exec --work-dir .stack-work-opt unison -- -C /tmp/lb transcript.fork unison-src/transcripts-manual/loop-readme-benchmarks.md
UNISON_JIT=off stack exec --work-dir .stack-work-opt unison -- -C /tmp/lb transcript.fork unison-src/transcripts-manual/loop-readme-benchmarks.md
```

Each row runs its pipeline until about 20 million elements have gone by (at least 4
times), after running it untimed for 300 ms: under the JIT a loop is compiled in the
background, and the row is to time the compiled loop. Record a run in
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

-- the README's first example, at its own size of ten million elements
simpleExample : '{Exception} Optional Float
simpleExample = do
  Loop.range 0 10000000
    |> Loop.map Nat.toFloat
    |> Loop.map (x -> x Float.* 5.0)
    |> Loop.filter (x -> x < 10000000.0)
    |> Loop.reduce 0.0 (Float.+)
    |> Loop.runOptional

rows : '{IO, Exception} [(Text, Nat)]
rows = do
  n = 100000
  ns = natsOf n (i -> Nat.mod (i * 7919) 1000)
  asc = natsOf n (i -> i)
  idx = natsOf n (i -> Nat.mod (i * 7919) n)
  fs = floatsOf n (i -> Nat.toFloat (Nat.mod (i * 7919) 1000) Float./ 7.0)
  gs = floatsOf n (i -> Nat.toFloat (Nat.mod (i * 104729) 1000) Float./ 3.0)
  gs1 = floatsOf (Nat.drop n 1) (i -> Nat.toFloat (Nat.mod (i * 104729) 1000) Float./ 3.0)
  parents = n / 16
  len16 = natsOf parents (_ -> 16)
  len15 = natsOf parents (i -> if Nat.mod i 2 == 0 then 16 else 15)
  rowPtr = natsOf (n / 8 + 1) (i -> i * 8)
  cols = natsOf n (i -> Nat.mod (i * 7919) (n / 8))
  x = floatsOf (n / 8) (i -> Nat.toFloat i)
  sorted = natsOf 1024 (i -> i)
  dst = MutablePrimitiveArray.Nats.IO.new n
  counts = MutablePrimitiveArray.Nats.IO.new 1024
  sumNat l = sink (Loop.run (Loop.reduce 0 (+) l))
  sumFloat l = sink (Loop.run (Loop.reduce -0.0 (Float.+) l))
  [ bench "range" n do sumNat (Loop.range 0 n),
    bench "expand" n do sumNat (Loop.reduce 0 (+) (Loop.expand (Loop.fromArray len16))),
    bench "read" n do sumNat (Loop.fromArray ns),
    bench "gather" n do sumNat (Loop.read ns (Loop.fromArray idx)),
    bench "search" n do
      sumNat (Loop.searchSorted sorted (Loop.map (x -> Nat.mod x 1024) (Loop.fromArray idx))),
    bench "map" n do sumNat (Loop.map (x -> x * 2 + 1) (Loop.fromArray ns)),
    bench "mapCollect" n do
      sink (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Nats.IO.new (Loop.map (x -> x * 2 + 1) (Loop.fromArray ns)))),
    bench "filter" n do
      sumNat (Loop.map (x -> x * 2) (Loop.filter (x -> Nat.mod x 2 == 0) (Loop.fromArray ns))),
    bench "somes" n do sumNat (Loop.somes (Loop.map half (Loop.fromArray ns))),
    bench "takeThrough" n do
      bound = Nat.drop n 2
      sumNat (Loop.filter (x -> x > bound) (Loop.takeThrough (x -> x > bound) (Loop.fromArray asc))),
    bench "scan" n do
      sink (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Floats.IO.new (Loop.scan -0.0 (Float.+) (Loop.fromArray fs)))),
    bench "scanLeft" n do
      sumNat (Loop.map (cases (a, _) -> a) (Loop.scanLeft (0, 1) (cases (a, b), _ -> (b, a + b)) (Loop.range 0 n))),
    bench "dot" n do sumFloat (Loop.zipWith (Float.*) (Loop.fromArray fs) (Loop.fromArray gs)),
    bench "dotShorter" n do sumFloat (Loop.zipWith (Float.*) (Loop.fromArray fs) (Loop.fromArray gs1)),
    bench "zipRows" n do
      sumNat (Loop.reduce 0 (+) (Loop.zipWith (+) (Loop.expand (Loop.fromArray len16)) (Loop.expand (Loop.fromArray len15)))),
    bench "align" n do
      sumFloat (Loop.alignWith (x -> x) (y -> y) (Float.+) (Loop.fromArray fs) (Loop.fromArray gs)),
    bench "alignLonger" n do
      sumFloat (Loop.alignWith (x -> x) (y -> y) (Float.+) (Loop.fromArray fs) (Loop.fromArray gs1)),
    bench "orElse" n do
      xs = Loop.fromArray ns
      small = Loop.filter (x -> x < 500) xs
      big = Loop.map (x -> x * 10) (Loop.filter (x -> x >= 500) xs)
      sumNat (Loop.orElse small big),
    bench "exact" n do sumFloat (Loop.zipExactWith (Float.*) (Loop.fromArray fs) (Loop.fromArray gs)),
    bench "reduce" n do sumFloat (Loop.fromArray fs),
    bench "reduceRows" n do
      i = Loop.range 0 parents
      j = Loop.expand (Loop.map (_ -> 16) i)
      vals = Loop.read fs (Loop.zipWith (+) (Loop.broadcast (Loop.map (r -> r * 16) i) j) j)
      sink (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Floats.IO.new (Loop.reduce -0.0 (Float.+) vals))),
    bench "fold" n do
      sink (Loop.run (Loop.foldLeft (0, 0) (cases (c, s), x -> (c + 1, s + x)) (Loop.filter (x -> x > 1) (Loop.fromArray ns)))),
    bench "foldText" n do
      sink (Loop.run (Loop.foldLeft "" (acc x -> acc Text.++ Nat.toText x) (Loop.fromArray ns))),
    bench "generic" n do
      -- a function that captured a list is not compiled: the generic path
      ys = [1, 2, 3]
      sumNat (Loop.map (x -> x + List.size ys) (Loop.fromArray ns)),
    bench "centered" n do
      l = Loop.fromArray fs
      sink (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Floats.IO.new (Loop.zipWith (Float.-) l (Loop.spread (mean l) l)))),
    bench "expandWith" (n / 3 * 3) do
      sumNat (Loop.reduce 0 (+) (Loop.expandWith (_ -> 3) (x j -> x * 10 + j) (Loop.read ns (Loop.range 0 (n / 3))))),
    bench "filterCollect" n do
      sink (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Nats.IO.new (Loop.filter (x -> Nat.mod x 2 == 0) (Loop.fromArray ns)))),
    bench "into" n do
      sink (Loop.Sink.run (Loop.Sink.into dst 0 (Loop.map (x -> x * 2 + 1) (Loop.fromArray ns)))),
    bench "histogram" n do
      values = Loop.map (x -> Nat.mod x 1024) (Loop.fromArray idx)
      Loop.Sink.run (Loop.Sink.scatterWith (+) counts values (Loop.map (_ -> 1) values)),
    bench "twoResults" n do
      xs = Loop.map (x -> x * 3) (Loop.fromArray ns)
      above = Loop.Sink.collect MutablePrimitiveArray.Nats.IO.new (Loop.filter (x -> x > 1500) xs)
      total = Loop.Sink.value (Loop.reduce 0 (+) xs)
      sink (Loop.Sink.run (Loop.Sink.map2 (arr s -> (arr, s)) above total)),
    bench "simpleExample" 10000000 do sink (simpleExample()),
    bench "mean" n do sink (Loop.run (mean (Loop.fromArray fs))),
    bench "slidingMean" (Nat.drop n 7 * 8) do
      sink (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Floats.IO.new (slidingMean 8 fs))),
    bench "csr" n do
      sink (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Floats.IO.new (csrTimes rowPtr fs cols x))),
    bench "minIndex" n do sink (Loop.run (minIndex (Loop.fromArray ns)))
  ]
```

``` ucm
scratch/main> update

scratch/main> run rows
```
