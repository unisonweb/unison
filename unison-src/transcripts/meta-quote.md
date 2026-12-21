# Quasiquote / splice syntax

`[| e |]` produces a `meta.Builder` builder for the AST
of `e`. `${ x }` inside a quote splices a `meta.Builder` value
into the quoted expression at that position.

(`[| / |]` rather than the design doc's `'{ / }` to avoid colliding
with Unison's existing thunk-with-effects type syntax `'{Ability} A`.)

```ucm :hide
scratch/main> builtins.mergeio
```

A quoted Nat literal.

```unison
fortyTwo : meta.Builder
fortyTwo = [| 42 |]
```

```ucm
scratch/main> add
scratch/main> view fortyTwo
```

Splice an existing builder — `[| ${fortyTwo} |]` is just
`fortyTwo`.

```unison
fortyTwoAgain : meta.Builder
fortyTwoAgain = [| ${fortyTwo} |]
```

```ucm
scratch/main> add
```

A link carries no result type. To get a `Nat`, check that evaluation
produced a natural number literal.

```unison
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

```ucm
scratch/main> add
scratch/main> run runQuoted
```

Quoted references — `[| (Nat.+) |]` desugars to a `TermF.Ref` to the
builtin `Nat.+`. Parentheses around `Nat.+` keep it from absorbing the
trailing `|` token.

```unison
plusRef : meta.Builder
plusRef = [| (Nat.+) |]
```

```ucm
scratch/main> add
scratch/main> view plusRef
```

The quote binds `x` with a host lambda. Reification introduces the
corresponding `meta.ABT.Abs` and `meta.ABT.Var` nodes.

```unison
idQuoted : meta.Builder
idQuoted = [| x -> x |]
```

```ucm
scratch/main> add
scratch/main> view idQuoted
```

Evaluate the identity function itself, then splice the resulting
syntax into a new application. The typechecker checks the application
before the runtime evaluates it.

```unison
runId : '{IO} Either Text Nat
runId _ = match meta.Builder.store idQuoted with
  Left e -> Left e
  Right link -> match Meta.eval link with
    Left e -> Left e
    Right syntax -> match meta.Builder.fromTerm syntax with
      Left e -> Left e
      Right identity -> readNat (meta.Builder.run [| ${identity} 7 |])
```

```ucm
scratch/main> run runId
```

## Result type safety

Neither the raw result nor the success case can be assigned an
arbitrary type by the caller.

```unison :error
unchecked : Link.Term ->{IO} Text
unchecked link = Meta.eval link
```

```unison :error
uncheckedSuccess : Link.Term ->{IO} Either Text Text
uncheckedSuccess link = Meta.eval link
```

A text literal reaches the fallback in `readNat`.

```unison
wrongLiteral : '{IO} Either Text Nat
wrongLiteral _ = readNat (meta.Builder.run [| "hello" |])
```

```ucm
scratch/main> run wrongLiteral
```

A constructor has a valid link but no term body for `Meta.eval`.

```unison
constructorLink : '{IO} Either Text Nat
constructorLink _ = evalNat (termLink Optional.Some)
```

```ucm
scratch/main> run constructorLink
```

## Anonymous records

The pinned meta schema predates anonymous records. Unsupported shapes must report a parse error.

``` unison :error
unsupported = [| { x: 3 } |]
```

``` unison :error
unsupportedPattern = [| r -> match r with
  { x: v } -> v
  |]
```

## Quotes always produce syntax

Unsupported nodes must never return an ordinary expression, even inside an application.

```unison :error
annotated = [| (42 : Nat) |]
```

```unison :error
nestedAnnotation = [| 1 Nat.+ (2 : Nat) |]
```

```unison :error
invalidSplice = [| ${42} |]
```

```unison :error
unknownName = [| missingQuotedDefinition |]
```
