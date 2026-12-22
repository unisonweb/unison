# Inlining a function whose body is a request, called with more arguments

`f1`'s body is a request whose result is a function, so `f1 1 2` makes the request and applies
what it gives to `2`. The optimizer inlines a function whose body is a single application, and
for a call with more arguments than the function takes it used to add the extra ones to that
application. For a request, that made `2` a second argument of the request, which crashed
the runtime ("Discard called with bad handler reference"). Only a call of a function can take
more arguments that way; anything else is left where it is.

``` ucm :hide
scratch/main> builtins.mergeio
```

``` unison
structural ability A1 where
  askFn : Nat ->{A1} (Nat -> Nat)

f1 : Nat ->{A1} Nat -> Nat
f1 n = askFn n

run1 : '{A1} Nat -> Text
run1 c = handle c() with cases
  { r } -> "done " Text.++ Nat.toText r
  { askFn n -> k } -> "asked " Text.++ Nat.toText n

answered : '{A1} Nat -> Nat
answered c = handle c() with cases
  { r } -> r
  { askFn n -> k } -> answered do k (m -> n Nat.+ m Nat.* 10)

viaVar : (Nat ->{A1} Nat -> Nat) -> Nat ->{A1} Nat
viaVar g x = g x 2

> run1 do f1 1 2
> run1 do (f1 1) 2
> run1 do viaVar f1 1
> answered do f1 1 2
> answered do viaVar f1 1
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural ability A1

  + answered : '{A1} Nat -> Nat
  + f1       : Nat ->{A1} Nat -> Nat
  + run1     : '{A1} Nat -> Text
  + viaVar   : (Nat ->{A1} Nat -> Nat) -> Nat ->{A1} Nat

  Run `update` to apply these changes to your codebase.

    20 | > run1 do f1 1 2
           ⧩
           "asked 1"

    21 | > run1 do (f1 1) 2
           ⧩
           "asked 1"

    22 | > run1 do viaVar f1 1
           ⧩
           "asked 1"

    23 | > answered do f1 1 2
           ⧩
           21

    24 | > answered do viaVar f1 1
           ⧩
           21
```
