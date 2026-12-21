# Quote-built typeclass instance, stored as a given

A complete macro pipeline:

1.  Define a typeclass.
2.  Write a *macro* — a Unison function that, given a method
    implementation, builds the meta-term of an instance using
    `[| ... |]` quasiquote and `${ Meta.decompile m }` to lift the
    method.
3.  `Meta.store` the AST. It returns a `Link.Term` whose payload is
    the canonical codebase hash, ready for ucm to consume.
4.  `alias.term` it under a name, then `mark.given` it.
5.  The elaborator now resolves `Show Nat` constraints against it.

``` ucm :hide
scratch/main> config.set experimental.implicits true

scratch/main> builtins.mergeio
```

## The class

A minimal `Show a` typeclass — a record of one method, `a -> Text`.

``` unison
unique type Show a = Show (a -> Text)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type Show a

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

## The macro

`deriveShow` takes any `a -> Text` function and builds the AST of
the corresponding `Show a` instance. After decompilation, `fromTerm`
checks that the method is closed before it can be spliced.

``` unison
deriveShow : (a -> Text) ->{IO} Either Text meta.Builder
deriveShow m = match meta.Builder.fromTerm (Meta.decompile m) with
  Left e -> Left e
  Right method -> Right [| Show.Show ${method} |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + deriveShow : (a ->{g} Text) ->{IO} Either Text Builder

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

## Generate and store

`Meta.store` writes the term to SQLite under its content hash, then
returns a `Link.Term` carrying that codebase hash.

``` unison
storeShowNat : '{IO} Either Text Link.Term
storeShowNat _ =
  match deriveShow Nat.toText with
    Left e -> Left e
    Right instance -> meta.Builder.store instance
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + storeShowNat : '{IO} Either Text Link.Term

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run storeShowNat

  Right (termLink #ot2uv9o6ts)
```

## Alias and mark as given

The hash printed above is now in the codebase. Bring it under the
name `Show.nat` and mark it as a given.

``` ucm
scratch/main> alias.term #ot2uv9o6ts Show.nat

  Done.

scratch/main> view Show.nat

  Show.nat : Show Nat
  Show.nat = give ((give Show) (give Nat.toText))

scratch/main> mark.given Show.nat

  Marked Show.nat as a given.

scratch/main> givens

  Definitions marked as givens (excluding libraries):
    Show.nat#ot2uv9o6ts
```

## Use the instance

The annotation fixes the goal at `Show Nat`. The resolver has to
find the generated instance, since the call never names `Show.nat`.

``` unison
chosen : Show Nat
chosen = summon

greet : '{IO} Text
greet _ = match chosen with
  Show.Show f -> "the answer is " ++ f 42
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + chosen : Show Nat
  + greet  : '{IO} Text

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run greet

  "the answer is 42"

scratch/main> unmark.given Show.nat

  Unmarked Show.nat as a given.
```

Removing the mark leaves the stored term in place. A fresh request for
the same dictionary should now fail.

``` unison :error
missing : Show Nat
missing = summon
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  I couldn't find a given of type:

    Show Nat

      2 | missing = summon
```
