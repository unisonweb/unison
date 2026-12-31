# Quasiquotation via `$unison` (literal-mtl migration of `meta-quote.md`)

`$unison{{ e }}` produces a `meta.Term meta.TermF` value for the AST
of `e`. `{{ x }}` inside a template antiquotes a `meta.Term` value
into the quoted expression at that position. This transcript is the
`$unison` counterpart of `meta-quote.md`; divergences from the
Builder surface are called out where they arise.

```ucm :hide
scratch/main> builtins.mergeio
```

A quoted Nat literal.

```unison
fortyTwo : meta.Term meta.TermF
fortyTwo = $unison{{ 42 }}
```

```ucm
scratch/main> add
scratch/main> view fortyTwo
```

Antiquote an existing term — `$unison{{ {{fortyTwo}} }}` is just
`fortyTwo`.

```unison
fortyTwoAgain : meta.Term meta.TermF
fortyTwoAgain = $unison{{ {{fortyTwo}} }}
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
runQuoted _ = match Meta.store fortyTwo with
  Left e -> Left e
  Right link -> evalNat link
```

```ucm
scratch/main> add
scratch/main> run runQuoted
```

Quoted references — `$unison{{ (Nat.+) }}` desugars to a `TermF.Ref`
to the builtin `Nat.+`.

```unison
plusRef : meta.Term meta.TermF
plusRef = $unison{{ (Nat.+) }}
```

```ucm
scratch/main> add
scratch/main> view plusRef
```

The quote binds `x` with a host lambda. Reification introduces the
corresponding `meta.ABT.Abs` and `meta.ABT.Var` nodes.

```unison
idQuoted : meta.Term meta.TermF
idQuoted = $unison{{ x -> x }}
```

```ucm
scratch/main> add
scratch/main> view idQuoted
```

Evaluate the identity function itself, then antiquote the resulting
syntax into a new application. The typechecker checks the application
before the runtime evaluates it.

```unison
runId : '{IO} Either Text Nat
runId _ = match Meta.store idQuoted with
  Left e -> Left e
  Right link -> match Meta.eval link with
    Left e -> Left e
    Right syntax -> readNat (Meta.run $unison{{ {{syntax}} 7 }})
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
wrongLiteral _ = readNat (Meta.run $unison{{ "hello" }})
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

For record literals, patterns and updates see [anonymous records](literal-mtl-quote-records.md).

## Templates always produce syntax

Antiquotations and plain identifiers are still checked: an antiquoted
value must be a `meta.Term`, and a plain name must resolve to a
template binder, a codebase reference, or a `meta.Term`-valued
provider local.

Type annotations inside a template are preserved as `TermF.Ann`
syntax in the quoted term (issue #5), so `view` shows them again.
An annotation is not checked against the quoted term when the
template is defined, because the template only produces syntax;
it is enforced later, when that syntax is typechecked or
evaluated. These quote fine, and the annotations survive:

```unison
annotated = $unison{{ (42 : Nat) }}

nestedAnnotation = $unison{{ 1 Nat.+ (2 : Nat) }}
```

```ucm
scratch/main> add
scratch/main> view annotated nestedAnnotation
```


```unison :error
invalidSplice : meta.Term meta.TermF
invalidSplice = $unison{{ {{42}} }}
```

```unison :error
unknownName = $unison{{ missingQuotedDefinition }}
```
