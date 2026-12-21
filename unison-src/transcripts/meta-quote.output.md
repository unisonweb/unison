# Quasiquote / splice syntax

`[| e |]` produces a `meta.Builder` builder for the AST
of `e`. `${ x }` inside a quote splices a `meta.Builder` value
into the quoted expression at that position.

(`[| / |]` rather than the design doc's `'{ / }` to avoid colliding
with Unison's existing thunk-with-effects type syntax `'{Ability} A`.)

``` ucm :hide
scratch/main> builtins.mergeio
```

A quoted Nat literal.

``` unison
fortyTwo : meta.Builder
fortyTwo = [| 42 |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + fortyTwo : Builder

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view fortyTwo

  fortyTwo : Builder
  fortyTwo = [| 42 |]
```

Splice an existing builder — `[| ${fortyTwo} |]` is just
`fortyTwo`.

``` unison
fortyTwoAgain : meta.Builder
fortyTwoAgain = [| ${fortyTwo} |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + fortyTwoAgain : Builder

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
runQuoted _ = match meta.Builder.store fortyTwo with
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

Quoted references — `[| (Nat.+) |]` desugars to a `TermF.Ref` to the
builtin `Nat.+`. Parentheses around `Nat.+` keep it from absorbing the
trailing `|` token.

``` unison
plusRef : meta.Builder
plusRef = [| (Nat.+) |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + plusRef : Builder

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view plusRef

  plusRef : Builder
  plusRef = [| (Nat.+) |]
```

The quote binds `x` with a host lambda. Reification introduces the
corresponding `meta.ABT.Abs` and `meta.ABT.Var` nodes.

``` unison
idQuoted : meta.Builder
idQuoted = [| x -> x |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + idQuoted : Builder

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view idQuoted

  idQuoted : Builder
  idQuoted = [| x -> x |]
```

Evaluate the identity function itself, then splice the resulting
syntax into a new application. The typechecker checks the application
before the runtime evaluates it.

``` unison
runId : '{IO} Either Text Nat
runId _ = match meta.Builder.store idQuoted with
  Left e -> Left e
  Right link -> match Meta.eval link with
    Left e -> Left e
    Right syntax -> match meta.Builder.fromTerm syntax with
      Left e -> Left e
      Right identity -> readNat (meta.Builder.run [| ${identity} 7 |])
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
wrongLiteral _ = readNat (meta.Builder.run [| "hello" |])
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

## Anonymous records

The pinned meta schema predates anonymous records. Unsupported shapes must report a parse error.

``` unison :error
unsupported = [| { x: 3 } |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The parser failed with this message:
  Unsupported expression inside quote.
```

``` unison :error
unsupportedPattern = [| r -> match r with
  { x: v } -> v
  |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The parser failed with this message:
  The meta schema does not support anonymous record patterns.
```

## Quotes always produce syntax

Unsupported nodes must never return an ordinary expression, even inside an application.

``` unison :error
annotated = [| (42 : Nat) |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The parser failed with this message:
  Type annotations are not supported inside quotes.
```

``` unison :error
nestedAnnotation = [| 1 Nat.+ (2 : Nat) |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The parser failed with this message:
  Type annotations are not supported inside quotes.
```

``` unison :error
invalidSplice = [| ${42} |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The 1st argument to `Splice`

            has type:  Nat
      but I expected:  Builder

      1 | invalidSplice = [| ${42} |]
```

``` unison :error
unknownName = [| missingQuotedDefinition |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The parser failed with this message:
  Unknown or ambiguous name in quote: missingQuotedDefinition
```
