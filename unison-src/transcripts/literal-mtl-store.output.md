# Meta.store writes a typechecked meta.Term back to the codebase (literal-mtl migration of `meta-store.md`)

`Meta.store : meta.Term meta.TermF -> {IO} Either Text Link.Term`
typechecks a meta term against the live codebase, hashes the result,
persists the @(Reference.Id, Term, Type)@ triple via the runtime's
write callback, and returns a `Link.Term` to the freshly-stored hash.

``` ucm :hide
scratch/main> builtins.mergeio
```

Decompile a user-defined term, then store the result. Then load it
back via `Meta.load` to confirm the term is actually persisted at the
hash `Meta.store` reported.

``` unison
helper : Nat -> Nat
helper n = n + 1
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + helper : Nat -> Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

``` unison
roundTrip : '{IO} Either Text Boolean
roundTrip _ =
  metaTerm = Meta.decompile helper
  match Meta.store metaTerm with
    Left e -> Left e
    Right newLink ->
      -- If store wrote the term, load should find it back at the
      -- new Link.Term.
      Right (match Meta.load newLink with
        None -> false
        Some _ -> true)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + roundTrip : '{IO} Either Text Boolean

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run roundTrip

  Right true
```

## Ordinary and generated definitions agree

``` unison
ordinary : Nat
ordinary = 42
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + ordinary : Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

``` unison
sameDefinition : '{IO} Either Text Boolean
sameDefinition _ = match Meta.store $unison{{ 42 }} with
  Left e -> Left e
  Right link -> match Meta.load link with
    None -> Left "missing stored source"
    Some source -> match Meta.store source with
      Left e -> Left e
      Right again -> Right (Meta.lookup "ordinary" == Some link && link == again)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + sameDefinition : '{IO} Either Text Boolean

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run sameDefinition

  Right true
```
