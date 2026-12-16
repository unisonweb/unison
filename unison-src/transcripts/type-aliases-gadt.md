# Persisted aliases in GADT indices

```ucm:hide
scratch/main> builtins.merge lib.builtins
```

```unison
type alias N = Nat
type Expr a where
  Lit : Nat -> Expr N
unique ability Eff a where
  emit : Nat ->{Eff N} ()
```

```ucm
scratch/main> add
```

Aliases in stored constructor types cannot make reachable branches vacuous.

```unison:error
bad : Expr Nat -> Nat
bad = cases Expr.Lit _ -> "wrong"
```

```unison:error
badHandler : Request {Eff Nat} r -> Nat
badHandler = cases
  { _ } -> 0
  { Eff.emit _ -> _ } -> "wrong"
```

```unison
eval : Expr Nat -> Nat
eval = cases Expr.Lit n -> n
handler : Request {Eff Nat} r -> Nat
handler = cases
  { _ } -> 0
  { Eff.emit n -> _ } -> n
> eval (Expr.Lit 42)
```

```ucm
scratch/main> add
scratch/main> view N Expr eval handler
```
