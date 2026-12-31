# Quasiquotation via `$unison` (literal-mtl migration of `meta-quote.md`)

`$unison{{ e }}` produces a `meta.Term meta.TermF` value for the AST
of `e`. `{{ x }}` inside a template antiquotes a `meta.Term` value
into the quoted expression at that position. This transcript is the
`$unison` counterpart of `meta-quote.md`; divergences from the
Builder surface are called out where they arise.

``` ucm :hide
scratch/main> builtins.mergeio
```

A quoted Nat literal.

``` unison
fortyTwo : meta.Term meta.TermF
fortyTwo = $unison{{ 42 }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + fortyTwo : meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view fortyTwo

  fortyTwo : meta.Term TermF
  fortyTwo = $unison{{42}}
```

Antiquote an existing term — `$unison{{ {{fortyTwo}} }}` is just
`fortyTwo`.

``` unison
fortyTwoAgain : meta.Term meta.TermF
fortyTwoAgain = $unison{{ {{fortyTwo}} }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + fortyTwoAgain : meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

A link carries no result type. To get a `Nat`, check that evaluation
produced a natural number literal.

``` unison
evalNat : Link.Term ->{IO} Either Text Nat
evalNat link = readNat (Meta.eval link)

readNat : Either Text (meta.Term meta.TermF) -> Either Text Nat
readNat result = match result with
  Left e -> Left e
  Right (meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitNat n)))) -> Right n
  Right _ -> Left "Expected a Nat literal"

runQuoted : '{IO} Either Text Nat
runQuoted _ = match Meta.store fortyTwo with
  Left e -> Left e
  Right link -> evalNat link
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + evalNat   : Link.Term ->{IO} Either Text Nat
  + readNat   : Either Text (meta.Term TermF) -> Either Text Nat
  + runQuoted : '{IO} Either Text Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run runQuoted

  Right 42
```

Quoted references — `$unison{{ (Nat.+) }}` desugars to a `TermF.Ref`
to the builtin `Nat.+`.

``` unison
plusRef : meta.Term meta.TermF
plusRef = $unison{{ (Nat.+) }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + plusRef : meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view plusRef

  plusRef : meta.Term TermF
  plusRef = $unison{{(Nat.+)}}
```

The quote binds `x` with a host lambda. Reification introduces the
corresponding `meta.ABT.Abs` and `meta.ABT.Var` nodes.

``` unison
idQuoted : meta.Term meta.TermF
idQuoted = $unison{{ x -> x }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + idQuoted : meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view idQuoted

  idQuoted : meta.Term TermF
  idQuoted =
    use meta.Term Term
    $unison{{x -> x}}
```

Evaluate the identity function itself, then antiquote the resulting
syntax into a new application. The typechecker checks the application
before the runtime evaluates it.

``` unison
runId : '{IO} Either Text Nat
runId _ = match Meta.store idQuoted with
  Left e -> Left e
  Right link -> match Meta.eval link with
    Left e -> Left e
    Right syntax -> readNat (Meta.run $unison{{ {{syntax}} 7 }})
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + runId : '{IO} Either Text Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run runId

  Right 7
```

## Result type safety

Neither the raw result nor the success case can be assigned an
arbitrary type by the caller.

``` unison :error
unchecked : Link.Term ->{IO} Text
unchecked link = Meta.eval link
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  I found a value  of type:  Either Text (meta.Term TermF)
  where I expected to find:  Text

      1 | unchecked : Link.Term ->{IO} Text
      2 | unchecked link = Meta.eval link
```

``` unison :error
uncheckedSuccess : Link.Term ->{IO} Either Text Text
uncheckedSuccess link = Meta.eval link
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  I found a value  of type:  Either Text (meta.Term TermF)
  where I expected to find:  Either Text Text

      1 | uncheckedSuccess : Link.Term ->{IO} Either Text Text
      2 | uncheckedSuccess link = Meta.eval link
```

A text literal reaches the fallback in `readNat`.

``` unison
wrongLiteral : '{IO} Either Text Nat
wrongLiteral _ = readNat (Meta.run $unison{{ "hello" }})
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + wrongLiteral : '{IO} Either Text Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run wrongLiteral

  Left "Expected a Nat literal"
```

A constructor has a valid link but no term body for `Meta.eval`.

``` unison
constructorLink : '{IO} Either Text Nat
constructorLink _ = evalNat (termLink Optional.Some)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + constructorLink : '{IO} Either Text Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run constructorLink

  Left "Meta.eval: expected a term link, got a constructor"
```

For record literals, patterns and updates see [anonymous records](literal-mtl-quote-records.md).

## Templates always produce syntax

Antiquotations and plain identifiers are still checked: an antiquoted
value must be a `meta.Term`, and a plain name must resolve to a
template binder, a codebase reference, or a `meta.Term`-valued
provider local.

Type annotations inside a template are preserved as `TermF.Ann`
syntax in the quoted term (issue \#5), so `view` shows them again.
An annotation is not checked against the quoted term when the
template is defined, because the template only produces syntax;
it is enforced later, when that syntax is typechecked or
evaluated. These quote fine, and the annotations survive:

``` unison
annotated = $unison{{ (42 : Nat) }}

nestedAnnotation = $unison{{ 1 Nat.+ (2 : Nat) }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + annotated        : meta.Term TermF
  + nestedAnnotation : meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view annotated nestedAnnotation

  annotated : meta.Term TermF
  annotated =
    use meta.Term Term
    $unison{{42 : Nat}}

  nestedAnnotation : meta.Term TermF
  nestedAnnotation =
    use TermF App Lit
    use meta.Term Term
    $unison{{1 Nat.+ (2 : Nat)}}
```

``` unison :error
invalidSplice : meta.Term meta.TermF
invalidSplice = $unison{{ {{42}} }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  I found a value  of type:  Nat
  where I expected to find:  meta.Term TermF

      1 | invalidSplice : meta.Term meta.TermF
      2 | invalidSplice = $unison{{ {{42}} }}

    from right here:

      1 | invalidSplice : meta.Term meta.TermF
```

``` unison :error
unknownName = $unison{{ missingQuotedDefinition }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  I couldn't figure out what missingQuotedDefinition refers to here:

      1 | unknownName = $unison{{ missingQuotedDefinition }}

  I also don't know what type it should be.

  Some common causes of this error include:
    * Your current namespace is too deep to contain the
      definition in its subtree
    * The definition is part of a library which hasn't been
      added to this project
    * You have a typo in the name
```
