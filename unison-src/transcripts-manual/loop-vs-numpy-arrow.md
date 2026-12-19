# Loops beside NumPy and Apache Arrow

The same pipelines written with `Loop`, with NumPy and with Apache Arrow (`pyarrow.compute`),
on the same data: chosen to show where a pipeline compiled to one loop does well (several
operations with no array between them, a total of several values, rows of different lengths,
a `fold` of any function, a loop that stops early, small arrays), with one where NumPy
calls a library written for that one operation (a dot product, by BLAS) for comparison.

The Python side is [loop-vs-numpy-arrow.py](loop-vs-numpy-arrow.py); it times each pipeline
the same way as `bench` here (untimed for 2 s, so that the JIT has compiled it, then until about 20 million elements have
gone by, at least 4 times) and prints the same rows. Use an optimized build, with the JIT on:

```
stack build --work-dir .stack-work-opt unison-cli-main:exe:unison
unison-runtime/scripts/loop-fuzz/limit.pl 900 8000 env UNISON_JIT=on stack exec --work-dir .stack-work-opt unison -- transcript unison-src/transcripts-manual/loop-vs-numpy-arrow.md
python3 unison-src/transcripts-manual/loop-vs-numpy-arrow.py
```

Each row is the time of one run of the pipeline, in nanoseconds, and its result (so that the
three can be seen to compute the same thing; a sum of Floats in another order differs in its
last digits). Every input is a `Float` of 64 bits: `x_i = (i * 7919 mod 1000003) / 1000003`.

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

-- nanoseconds per run, and the result's text (worked out once: the text of a
-- Float takes longer than a small run)
bench : Text -> Nat -> (a -> Text) -> '{IO, Exception} a ->{IO, Exception} (Text, Nat, Text)
bench name elements shown act =
  r = 20000000 / elements
  reps = if r < 4 then 4 else r
  value = shown act()
  w0 = now()
  warm _ = if Nat.drop now() w0 < 2000000000 then
      _ = act()
      warm ()
    else ()
  warm ()
  t0 = now()
  repeat reps do
    _ = act()
    ()
  t1 = now()
  (name, Nat.drop t1 t0 / reps, value)

floatsBy : Nat -> (Nat -> Float) ->{IO, Exception} PrimitiveArray Float
floatsBy n f = MutablePrimitiveArray.freeze (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Floats.IO.new (Loop.map f (Loop.range 0 n))))

natsBy : Nat -> (Nat -> Nat) ->{IO, Exception} PrimitiveArray Nat
natsBy n f = MutablePrimitiveArray.freeze (Loop.Sink.run (Loop.Sink.collect MutablePrimitiveArray.Nats.IO.new (Loop.map f (Loop.range 0 n))))

xOf : Nat -> Float
xOf i = Nat.toFloat (Nat.mod (i * 7919) 1000003) Float./ 1000003.0

-- where each of r rows starts (and, last, where they end), each row of 1 to 20 elements
rowStarts : Nat ->{IO, Exception} PrimitiveArray Nat
rowStarts r =
  a = MutablePrimitiveArray.Nats.IO.new (r + 1)
  go i at = if i > r then () else
    MutablePrimitiveArray.write a i at
    go (i + 1) (at + Nat.mod (i * 37) 20 + 1)
  go 0 0
  MutablePrimitiveArray.freeze a

-- the rows of an array, by where each starts
rowsOf : PrimitiveArray Nat -> PrimitiveArray a -> Loop p (Nest (Nest One)) a
rowsOf starts vals =
  r = Loop.range 0 (Nat.drop (PrimitiveArray.size starts) 1)
  s = Loop.read starts r
  js = Loop.expand (Loop.zipWith Nat.drop (Loop.read starts (Loop.map Nat.increment r)) s)
  Loop.read vals (Loop.zipWith (+) (Loop.broadcast s js) js)

-- each row's variance (of its elements about its mean)
variance : Loop p (Nest d) Float -> Loop p d Float
variance l =
  n = Loop.reduce 0.0 (Float.+) (Loop.map (_ -> 1.0) l)
  m = Loop.zipWith (Float./) (Loop.reduce 0.0 (Float.+) l) n
  d = Loop.zipWith (x mu -> (x Float.- mu) Float.* (x Float.- mu)) l (Loop.broadcast m l)
  Loop.zipWith (Float./) (Loop.reduce 0.0 (Float.+) d) n

-- (Float.lt and Float.gt: IEEE comparisons, as NumPy's. Universal.< and the others
-- are a total order of Floats, NaNs and the two zeros in places of their own, which
-- takes a few more steps)
minMaxSum : (Float, Float, Float) -> (Float, Float, Float) -> (Float, Float, Float)
minMaxSum = cases
  (a, b, c), (d, e, f) -> (if Float.lt d a then d else a, if Float.gt e b then e else b, c Float.+ f)

rows : '{IO, Exception} [(Text, Nat, Text)]
rows = do
  n = 10000000
  x = floatsBy n xOf
  y = floatsBy n (i -> xOf (i + 12345))
  xs = Loop.fromArray x
  small = floatsBy 1000 xOf
  -- rows: a million, of 1 to 20 elements
  starts = rowStarts 1000000
  m = PrimitiveArray.read starts 1000000
  vals = floatsBy m xOf
  cols = natsBy m (j -> Nat.mod (j * 7919) 1000000)
  v = floatsBy 1000000 (i -> xOf (i + 777))
  showF = Float.toText
  chain l = Loop.reduce 0.0 (Float.+) (Loop.map (x -> (x Float.* 3.0 Float.+ 1.0) Float.* (x Float.* 3.0 Float.+ 1.0)) (Loop.filter (x -> Float.gt x 0.5) l))
  -- (the first run of a transcript's pipelines takes longer, the collector's
  -- doing: not a row)
  _ = bench "" n showF do Loop.run (Loop.reduce 0.0 (Float.+) xs)
  [ bench "filter, map, sum (10M)" n showF do Loop.run (chain xs),
    bench "filter, map, sum (1,000)" 1000 showF do Loop.run (chain (Loop.fromArray small)),
    bench "dot product (10M)" n showF do Loop.run (Loop.reduce 0.0 (Float.+) (Loop.zipWith (Float.*) xs (Loop.fromArray y))),
    bench "min, max and sum (10M)" n (cases (a, b, c) -> showF a Text.++ " " Text.++ showF b Text.++ " " Text.++ showF c) do
      Loop.run (Loop.reduce (1.0e300, -1.0e300, 0.0) minMaxSum (Loop.map (x -> (x, x, x)) xs)),
    bench "variance of each of 1M rows of 1-20, summed" m showF do
      Loop.run (Loop.reduce 0.0 (Float.+) (variance (rowsOf starts vals))),
    bench "sparse matrix (CSR, 1M rows of 1-20) times a vector, summed" m showF do
      Loop.run (Loop.reduce 0.0 (Float.+) (Loop.reduce 0.0 (Float.+) (Loop.zipWith (Float.*) (rowsOf starts vals) (Loop.read v (rowsOf starts cols))))),
    bench "exponential moving average (fold, 10M)" n showF do
      Loop.run (Loop.foldLeft 0.0 (s x -> s Float.* 0.99 Float.+ x Float.* 0.01) xs),
    bench "elements until the running sum passes 50,000 (10M)" n Nat.toText do
      Loop.run (Loop.reduce 0 (+) (Loop.map (_ -> 1) (Loop.takeThrough (s -> Float.gt s 50000.0) (Loop.scanLeft 0.0 (Float.+) xs))))
  ]
```

``` ucm
scratch/main> update

scratch/main> run rows
```
