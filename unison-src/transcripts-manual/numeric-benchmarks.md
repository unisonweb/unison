# Numeric array benchmarks

The operations on packed numeric arrays (`docs/design/numeric.md`), each three ways: a
recognized builtin (a kernel), the same function wrapped in a lambda (the generic loop, one
call per element), and a loop written in Unison over `read` and `write`. Results are in
picoseconds per element, at 1,000 elements (in L1) and 100,000 (beyond it).

It uses only builtins, so it runs in a fresh codebase. Use an optimized build, with the JIT
off and on:

```
stack build --work-dir .stack-work-opt
UNISON_JIT=off stack exec --work-dir .stack-work-opt unison -- -C /tmp/nb transcript.fork unison-src/transcripts-manual/numeric-benchmarks.md
UNISON_JIT=on stack exec --work-dir .stack-work-opt unison -- -C /tmp/nb transcript.fork unison-src/transcripts-manual/numeric-benchmarks.md
```

Each row runs its operation until about 20 million elements have gone by (at least 4 times),
after one untimed run to warm up the JIT.

``` ucm :hide
scratch/main> builtins.mergeio
```

``` unison :hide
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
  act()
  t0 = now()
  repeat reps act
  t1 = now()
  (name, n, (t1 - t0) * 1000 / (reps * n))

floats : Nat -> MutablePrimitiveArray {} Float
floats n =
  a = MutablePrimitiveArray.Floats.new n
  go i = if i == n then () else
    MutablePrimitiveArray.write a i (Nat.toFloat (Nat.mod (i * 7919) 1000) Float./ 7.0)
    go (i + 1)
  match catch '(go 0) with _ -> ()
  a

catch : '{Exception} a -> Either Failure a
catch c = handle c() with cases
  { a } -> Right a
  { Exception.raise f -> _ } -> Left f

sink : a -> ()
sink _ = ()

handSum : MutablePrimitiveArray {} Float -> Nat ->{Exception} Float
handSum a n =
  go acc i = if i == n then acc else go (acc Float.+ MutablePrimitiveArray.read a i) (i + 1)
  go 0.0 0

handScale : MutablePrimitiveArray {} Float -> MutablePrimitiveArray {} Float -> Nat ->{Exception} ()
handScale d a n =
  go i = if i == n then () else
    MutablePrimitiveArray.write d i (2.0 Float.* MutablePrimitiveArray.read a i)
    go (i + 1)
  go 0

-- a function the compiler can't see through: lambdas calling it run the generic loop
opaque : Float -> Float
opaque x = x

rows : Nat ->{IO, Exception} [(Text, Nat, Nat)]
rows n =
  use MutablePrimitiveArray reduce foldLeft map zipWith scan convolve filter scatterWith
  a = floats n
  b = floats n
  d = MutablePrimitiveArray.Floats.new n
  is = MutablePrimitiveArray.Ints.new n
  ks = floats 5
  idx = MutablePrimitiveArray.Nats.new n
  _ = map (x -> Nat.mod (Int.truncate0 (Float.truncate x)) 64) idx 0 a 0 n
  e = floats n
  nd = MutablePrimitiveArray.Nats.new n
  c = 3.0
  [ bench "reduce Float.+, kernel" n do sink (reduce -0.0 (Float.+) a 0 n),
    bench "reduce Float.+, generic" n do sink (reduce -0.0 (x y -> opaque x Float.+ y) a 0 n),
    bench "foldLeft Float.+, generic" n do sink (foldLeft 0.0 (Float.+) a 0 n),
    bench "sum, by hand" n do sink (handSum a n),
    bench "map (2.0 *), kernel" n do map ((Float.*) 2.0) d 0 a 0 n,
    bench "map (x -> 2.0 * x), compiled" n do map (x -> 2.0 Float.* x) d 0 a 0 n,
    bench "map (x -> 2.0 * x + c), compiled" n do map (x -> 2.0 Float.* x Float.+ c) d 0 a 0 n,
    bench "map (x -> 2.0 * x + c) in place, compiled" n do map (x -> 2.0 Float.* x Float.+ c) e 0 e 0 n,
    bench "map (x -> Nat.mod x 7 + 1), compiled" n do map (x -> Nat.mod x 7 Nat.+ 1) nd 0 idx 0 n,
    bench "map (2.0 *), generic" n do map (x -> 2.0 Float.* opaque x) d 0 a 0 n,
    bench "map (2.0 *), by hand" n do handScale d a n,
    bench "map Float.truncate, kernel" n do map Float.truncate is 0 a 0 n,
    bench "zipWith Float.+, kernel" n do zipWith (Float.+) d 0 a 0 b 0 n,
    bench "zipWith (x y -> x * y + c), compiled" n do zipWith (x y -> x Float.* y Float.+ c) d 0 a 0 b 0 n,
    bench "zipWith Float.+, generic" n do zipWith (x y -> opaque x Float.+ y) d 0 a 0 b 0 n,
    bench "scan Float.+, kernel" n do scan -0.0 (Float.+) d 0 a 0 n,
    bench "scan Float.+, generic" n do scan -0.0 (x y -> opaque x Float.+ y) d 0 a 0 n,
    bench "filter (x -> x < c), compiled" n do sink (filter (x -> Float.lt x c) d 0 a 0 n),
    bench "convolve mulAdd 5 taps, compiled" n do convolve (acc k x -> Float.mulAdd k x acc) 0.0 d 0 ks 0 5 a 0 (n Nat.- 4),
    bench "convolve mulAdd 5 taps, generic" n do convolve (acc k x -> Float.mulAdd k (opaque x) acc) 0.0 d 0 ks 0 5 a 0 (n Nat.- 4),
    bench "scatterWith Float.+ into 64, kernel" n do scatterWith (Float.+) d 0 64 a 0 idx 0 n,
    bench "sort Floats" n do MutablePrimitiveArray.Floats.sort d 0 a 0 n ]

main : '{IO, Exception} [(Text, Nat, Nat)]
main = do rows 1000 List.++ rows 100000
```

``` ucm
scratch/main> run main
```
