# Persisted aliases in GADT indices

``` ucm :hide
scratch/main> builtins.merge lib.builtins
```

``` unison
type alias N = Nat
type Expr a where
  Lit : Nat -> Expr N
unique ability Eff a where
  emit : Nat ->{Eff N} ()
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type alias N = Nat
  + ability Eff a
  + type Expr a

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

Aliases in stored constructor types cannot make reachable branches vacuous.

``` unison :error
bad : Expr Nat -> Nat
bad = cases Expr.Lit _ -> "wrong"
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  I found a value  of type:  Text
  where I expected to find:  Nat

      1 | bad : Expr Nat -> Nat
      2 | bad = cases Expr.Lit _ -> "wrong"

    from right here:

      2 | bad = cases Expr.Lit _ -> "wrong"
```

``` unison :error
badHandler : Request {Eff Nat} r -> Nat
badHandler = cases
  { _ } -> 0
  { Eff.emit _ -> _ } -> "wrong"
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  I found a value  of type:  Text
  where I expected to find:  Nat

      1 | badHandler : Request {Eff Nat} r -> Nat
      2 | badHandler = cases
      3 |   { _ } -> 0
      4 |   { Eff.emit _ -> _ } -> "wrong"

    from right here:

      4 |   { Eff.emit _ -> _ } -> "wrong"
```

``` unison
eval : Expr Nat -> Nat
eval = cases Expr.Lit n -> n
handler : Request {Eff Nat} r -> Nat
handler = cases
  { _ } -> 0
  { Eff.emit n -> _ } -> n
> eval (Expr.Lit 42)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + eval    : Expr Nat -> Nat
  + handler : Request {Eff Nat} r -> Nat

  Run `update` to apply these changes to your codebase.

    7 | > eval (Expr.Lit 42)
          ⧩
          42
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view N Expr eval handler

  type Expr a where
    Lit : Nat -> Expr N

  type alias N = Nat

  eval : Expr Nat -> Nat
  eval = cases Lit n -> n

  handler : Request {Eff Nat} r -> Nat
  handler = cases
    { _ }           -> 0
    { emit n -> _ } -> n
```
