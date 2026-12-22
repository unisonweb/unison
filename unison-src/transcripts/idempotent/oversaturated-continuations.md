# Continuations captured in a call with more arguments than the function takes

A call that passes a function more arguments than it takes, `f a b` where `f` takes one, is
compiled as a call of `f a`, then a call of what it gave with `b`. While `f a` runs, the first
call has a frame the unoptimized code doesn't have: there, `b` waits as a pending argument of
`f`'s frame. A continuation captured inside `f a` is written out as the unoptimized code's
frames, so that any process can resume it (JIT/design.md, "Continuations across processes").

Each case below captures a continuation inside such a call, after zero, one and two requests,
writes it out and reads it back, resumes it, and checks the result against resuming it
without the round trip.

``` ucm :hide
scratch/main> builtins.mergeio
```

``` unison
structural ability Ask where
  ask : Nat
  -- a request that gives a function
  askFn : Nat ->{Ask} (Nat -> Nat)

structural ability Other where
  other : Nat

answer : Nat -> Request {Ask} r -> r
answer x = cases
  { r } -> r
  { Ask.ask -> k } -> handle k x with answer (x Nat.+ 1)
  { Ask.askFn n -> k } -> handle k (j -> n Nat.+ j Nat.+ x) with answer (x Nat.+ 1)

structural type Outcome = Done Nat | Suspended (Nat ->{Ask} Nat) | SuspendedFn ((Nat -> Nat) ->{Ask} Nat)

-- runs c, answering requests 0, 1, ... until the m-th, where it stops
suspendAt : Nat -> '{Ask} Nat -> Outcome
suspendAt m c =
  h : Nat -> Request {Ask} Nat -> Outcome
  h j = cases
    { r } -> Done r
    { Ask.ask -> k } -> if Nat.eq j m then Suspended k else handle k (j Nat.+ 1) with h (j Nat.+ 1)
    { Ask.askFn n -> k } ->
      if Nat.eq j m then SuspendedFn k else handle k (i -> n Nat.+ i Nat.+ j Nat.+ 1) with h (j Nat.+ 1)
  handle c() with h 0

finish : Outcome -> Nat
finish = cases
  Done r -> r
  Suspended k -> handle k 100 with answer 101
  SuspendedFn k -> handle k (i -> i Nat.+ 100) with answer 101

-- the continuation written out and read back
roundTripped : Outcome ->{IO} Either Text Outcome
roundTripped = cases
  Done r -> Right (Done r)
  Suspended k -> match ##Value.deserialize (##Value.serialize (##Value.value k)) with
    Left err -> Left ("deserialize: " Text.++ err)
    Right v -> match ##Value.load v with
      Left _ -> Left "load: missing dependencies"
      Right k' -> Right (Suspended k')
  SuspendedFn k -> match ##Value.deserialize (##Value.serialize (##Value.value k)) with
    Left err -> Left ("deserialize: " Text.++ err)
    Right v -> match ##Value.load v with
      Left _ -> Left "load: missing dependencies"
      Right k' -> Right (SuspendedFn k')

check : Text -> '{Ask} Nat ->{IO} Text
check name c =
  results = List.map (m -> match suspendAt m c with
    Done r -> "done " Text.++ Nat.toText r
    o -> match roundTripped o with
      Left err -> err
      Right o' ->
        direct = finish o
        r = finish o'
        (if Nat.eq r direct then "" else "DIFFERENT ") Text.++ Nat.toText r) [0, 1, 2]
  name Text.++ ": " Text.++ joinWith ", " results

joinWith : Text -> [Text] -> Text
joinWith sep = cases
  [] -> ""
  [t] -> t
  t +: ts -> t Text.++ sep Text.++ joinWith sep ts

-- Each of these takes one argument and gives a function. A let keeps it
-- from being inlined.

-- requests inside a let of the function
askInLet : Nat ->{Ask} Nat -> Nat
askInLet n =
  m = ask
  m2 = ask
  k -> n Nat.+ m Nat.* 10 Nat.+ m2 Nat.* 100 Nat.+ k Nat.* 1000

-- a request that is the function's tail: no frame of its own above the caller's
askAtTail : Nat ->{Ask} Nat -> Nat
askAtTail n = askFn n

-- three arguments to a function that takes one
sum3 : Nat ->{Ask} Nat -> Nat -> Nat
sum3 a =
  m = ask
  b c -> a Nat.+ b Nat.* 10 Nat.+ c Nat.* 100 Nat.+ m Nat.* 1000

-- a call of `inner` with two arguments inside `outer`, itself called with two
inner : Nat ->{Ask} Nat -> Nat -> Nat
inner n =
  m = ask
  m2 = ask
  a b -> n Nat.+ a Nat.* 10 Nat.+ b Nat.* 100 Nat.+ m Nat.* 1000 Nat.+ m2 Nat.* 10000

outer : Nat ->{Ask} Nat -> Nat
outer x = inner x 5

-- a function value called with more arguments than it takes: `outer` runs
-- with a pending argument of its own, under its call of `inner`
applyTwo : (Nat ->{Ask} Nat -> Nat) -> Nat ->{Ask} Nat
applyTwo g x = g x 7

-- a handler the function installs, with the request under it
withOther : Nat ->{Ask} Nat -> Nat
withOther n =
  h : Request {Other} r -> r
  h = cases
    { r } -> r
    { Other.other -> k } -> handle k 3 with h
  handle
    m = ask
    o = other
    k -> n Nat.+ m Nat.* 10 Nat.+ o Nat.* 100 Nat.+ k Nat.* 1000
  with h

tests : '{IO} [Text]
tests = do
  [ check "tail" do askInLet 1 2,
    check "binding" do
      r = askInLet 1 2
      r Nat.+ 1000000,
    check "request at the tail" do askAtTail 1 2,
    check "request at the tail, in a binding" do
      a = askAtTail 1 2
      b = askAtTail 2 30
      a Nat.+ b Nat.* 1000,
    check "three arguments" do sum3 1 2 3,
    check "two calls" do outer 1 2,
    check "pending arguments of its own" do applyTwo outer 1,
    check "a handler inside" do withOther 1 2 ]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural ability Ask
  + structural ability Other
  + structural type Outcome

  + answer       : Nat -> Request {Ask} r -> r
  + applyTwo     : (Nat ->{Ask} Nat -> Nat) -> Nat ->{Ask} Nat
  + askAtTail    : Nat ->{Ask} Nat -> Nat
  + askInLet     : Nat ->{Ask} Nat -> Nat
  + check        : Text -> '{Ask} Nat ->{IO} Text
  + finish       : Outcome -> Nat
  + inner        : Nat ->{Ask} Nat -> Nat -> Nat
  + joinWith     : Text -> [Text] -> Text
  + outer        : Nat ->{Ask} Nat -> Nat
  + roundTripped : Outcome ->{IO} Either Text Outcome
  + sum3         : Nat ->{Ask} Nat -> Nat -> Nat
  + suspendAt    : Nat -> '{Ask} Nat -> Outcome
  + tests        : '{IO} [Text]
  + withOther    : Nat ->{Ask} Nat -> Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run tests

  [ "tail: 13101, 12011, done 2211"
  , "binding: 1013101, 1012011, done 1002211"
  , "request at the tail: 102, done 4, done 4"
  , "request at the tail, in a binding: 133102, 130004, done 34004"
  , "three arguments: 100321, done 1321, done 1321"
  , "two calls: 1110251, 1001251, done 21251"
  , "pending arguments of its own: 1110751, 1001751, done 21751"
  , "a handler inside: 3301, done 2311, done 2311"
  ]
```
