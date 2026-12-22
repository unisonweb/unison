# Calls with more arguments than the function takes

A function defined with fewer parameters than its type has arguments, like `addTo` below,
gives a function when it's applied to its own. A call that passes it more arguments is
optimized into two calls: the function with its own arguments, then what it gave with the
rest. Compiled code makes both calls itself; the single call it replaces was left to the
interpreter.

``` ucm :hide
scratch/main> builtins.mergeio
```

``` unison :hide
-- (the let keeps it from being inlined, as a function of one expression is)
addTo : Nat -> Nat -> Nat
addTo n =
  doubled = n Nat.* 2
  m -> doubled Nat.+ m

addTwo : Nat -> Nat
addTwo x = addTo x 2
```

``` ucm :hide
scratch/main> update
```

`ir.optimized` shows the two calls: `addTo x` is bound to a variable, which is then applied
to `2`.

``` ucm
scratch/main> ir.optimized addTwo

  addTwo x =
    v1 = 2
    eta1 = addTo x
    eta1 v1
```

The results are those of applying the function to every argument at once, whatever the first
call does before it gives its function: use an ability, capture a continuation that is resumed
more than once, or raise.

``` unison
structural ability Ask where ask : Nat

structural ability Choose where choose : Boolean

askThen : Nat ->{Ask} Nat -> Nat
askThen n =
  m = ask
  k -> n Nat.+ m Nat.+ k

pick : Nat ->{Choose} Nat -> Nat
pick n = if choose then (k -> n Nat.+ k) else (k -> n Nat.* k)

boom : Nat ->{Exception} Nat -> Nat
boom n = if Nat.gt n 5 then Exception.raise (Failure (typeLink Nat) "too big" (Any n)) else (k -> n Nat.+ k)

-- every ask answered with n
answer : Nat -> '{Ask} a -> a
answer n f = handle f() with cases
  { ask -> resume } -> answer n do resume n
  { r } -> r

-- the sum of both choices, at every choice
both : '{Choose} Nat -> Nat
both f = handle f() with cases
  { choose -> resume } -> both (do resume true) Nat.+ both (do resume false)
  { r } -> r

catchE : '{Exception} a -> Either Failure a
catchE f = handle f() with cases
  { a } -> Right a
  { Exception.raise e -> _ } -> Left e

-- three arguments to a function that takes one
sum3 : Nat -> Nat -> Nat -> Nat
sum3 a = b c -> a Nat.+ b Nat.+ c

-- a tail call that passes more arguments, a hundred thousand deep: the
-- stack doesn't grow
step : Nat -> Nat -> Nat
step _ = countDown

countDown : Nat -> Nat
countDown n = if Nat.eq n 0 then 0 else step n (Nat.drop n 1)

> addTwo 3
> sum3 1 2 3
> answer 10 do askThen 1 2
> both do pick 3 4
> (catchE do boom 1 2, catchE do boom 9 2)
> countDown 100000
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural ability Ask
  + structural ability Choose

  + answer    : Nat -> '{Ask} a -> a
  + askThen   : Nat ->{Ask} Nat -> Nat
  + boom      : Nat ->{Exception} Nat -> Nat
  + both      : '{Choose} Nat -> Nat
  + catchE    : '{Exception} a -> Either Failure a
  + countDown : Nat -> Nat
  + pick      : Nat ->{Choose} Nat -> Nat
  + step      : Nat -> Nat -> Nat
  + sum3      : Nat -> Nat -> Nat -> Nat

  Run `update` to apply these changes to your codebase.

    45 | > addTwo 3
           ⧩
           8

    46 | > sum3 1 2 3
           ⧩
           6

    47 | > answer 10 do askThen 1 2
           ⧩
           13

    48 | > both do pick 3 4
           ⧩
           19

    49 | > (catchE do boom 1 2, catchE do boom 9 2)
           ⧩
           ( Right 3
           , Left (Failure (typeLink Nat) "too big" (Any 9))
           )

    50 | > countDown 100000
           ⧩
           0
```
