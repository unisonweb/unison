# Match expressions inside `$unison` templates (literal-mtl migration of `meta-quote-match.md`)

Up to now `$unison{{ ... }}` templates accepted lambdas, applications, literals,
and references — enough to write a lot of useful macros, but not the
control-flow construct that drives most non-trivial Unison code. This
transcript exercises match expressions inside quotes, including:

* literal patterns, constructor patterns, wildcards
* `As` patterns (`m@(...)`)
* guards
* sequence patterns (`[]`, `+:`, `:+`)
* splicing into the scrutinee and into case bodies

Quoted terms are first-order `meta.Term` values, so `view` shows
the constructor tree directly.

```ucm :hide
scratch/main> builtins.mergeio
```

## Basic match — constructor patterns

```unison
opt : meta.Term meta.TermF
opt = $unison{{ match Some 41 with
           None -> 0
           Some y -> y Nat.+ 1 }}
```

```ucm
scratch/main> add
scratch/main> view opt
```

The quoted term typechecks and stores as a real `Link.Term`:

```unison
runOpt : '{IO} Either Text Link.Term
runOpt _ = Meta.store opt
```

```ucm
scratch/main> add
scratch/main> run runOpt
```

## Cases shorthand — literal patterns and wildcards

```unison
classify : meta.Term meta.TermF
classify = $unison{{ n -> match n with
                     0 -> "zero"
                     1 -> "one"
                     _ -> "many" }}
```

```ucm
scratch/main> add
scratch/main> view classify
```

## Guards and `As` patterns

```unison
withGuard : meta.Term meta.TermF
withGuard = $unison{{ n -> match n with
                      m | Nat.gt m 10 -> "big"
                      _ -> "small" }}

reuseScrut : meta.Term meta.TermF
reuseScrut = $unison{{ x -> match x with
                       m@(Some _) -> m
                       _ -> None }}
```

```ucm
scratch/main> add
scratch/main> view withGuard
scratch/main> view reuseScrut
```

## Sequence patterns

```unison
firstOrZero : meta.Term meta.TermF
firstOrZero = $unison{{ xs -> match xs with
                         []     -> 0
                         h +: _ -> h
                         _ :+ z -> z }}
```

```ucm
scratch/main> add
scratch/main> view firstOrZero
```

## Antiquoting into a match — `{{ ... }}`

The scrutinee and case bodies are expression positions, so `{{ ... }}` antiquotations
slots in naturally. (Pattern positions don't have an expression
there to splice into.) A useful pattern: a `withDefault` macro that
takes a default value and an Optional-producing expression, and
expands to the match that unpacks it.

```unison
withDefault :
  meta.Term meta.TermF
  -> meta.Term meta.TermF
  -> meta.Term meta.TermF
withDefault defVal optExpr =
  $unison{{ match {{optExpr}} with
       None -> {{defVal}}
       Some y -> y }}

useDefault : meta.Term meta.TermF
useDefault = withDefault $unison{{ 999 }} $unison{{ Some 42 }}

storeDefault : '{IO} Either Text Link.Term
storeDefault _ = Meta.store useDefault
```

```ucm
scratch/main> add
scratch/main> run storeDefault
```

Aliasing the stored term and viewing it shows the fully expanded
match — the `$unison{{ match {{optExpr}} with ... }}` template, with the
antiquotation slots filled in, has produced an ordinary Unison program:

```ucm
scratch/main> alias.term #kf5u9i38v6 derived
scratch/main> view derived
```
