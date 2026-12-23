# Typed literal notation: `$unison` acceptance test

Stage 2 of the TLM prototype: quasiquotation as the ordinary
notation `$unison` at proto-expansion type. The compiler desugars
`$unison{{...}}` template bodies into `meta.Term meta.TermF`
construction terms; `{{...}}` antiquotations embed computed
`meta.Term` values; plain identifiers denote template binders or
codebase references.

``` ucm :hide
scratch/main> builtins.mergeio
```

``` unison
two : meta.Term meta.TermF
two = $unison{{ (Nat.+) 40 2 }}

plusOne : meta.Term meta.TermF -> meta.Term meta.TermF
plusOne t = $unison{{ (Nat.+) {{t}} 1 }}

adder : Request {abilities.Literal Nat} a -> {Exception} a
adder = cases
  { abilities.Literal.expression _body -> k } ->
    handle (k (plusOne two)) with adder
  { a } -> a

inc : Request {abilities.Literal (Nat -> Nat)} a -> {Exception} a
inc = cases
  { abilities.Literal.expression _body -> k } ->
    handle (k $unison{{ x -> (Nat.+) x 1 }}) with inc
  { a } -> a

codebaseAlias = unison

adder2 : Request {abilities.Literal Nat} a -> {Exception} a
adder2 = cases
  { abilities.Literal.expression _body -> k } ->
    handle (k $codebaseAlias{{ (Nat.+) 40 2 }}) with adder2
  { a } -> a
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + adder         : Request {abilities.Literal Nat} a
                    ->{Exception} a
  + adder2        : Request {abilities.Literal Nat} a
                    ->{Exception} a
  + codebaseAlias : Request
                      (abilities.Literal (meta.Term TermF)) a
                    ->{Exception} a
  + inc           : Request
                      {abilities.Literal (Nat ->{g} Nat)} a
                    ->{Exception} a
  + plusOne       : meta.Term TermF -> meta.Term TermF
  + two           : meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm :hide
scratch/main> add
```

Templates with antiquoted computed pieces build the handler's
proto-expansion:

``` unison
> $adder{{ignored}}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > $adder{{ignored}}
          ⧩
          43
```

A template lambda binder quotes as a proto-expansion lambda:

``` unison
> $inc{{ignored}} 41
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > $inc{{ignored}} 41
          ⧩
          42
```

A codebase alias of `$unison` routes to the same desugaring:

``` unison
> $adder2{{ignored}}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > $adder2{{ignored}}
          ⧩
          42
```

A same-file alias of `$unison` also routes to the desugaring, and
the result is a `meta.Term` value:

``` unison
myq = unison

aliasTest : meta.Term meta.TermF
aliasTest = $myq{{ 7 }}

> match aliasTest with
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Lit _)) -> "lit"
    _ -> "other"
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + aliasTest : meta.Term TermF
  + myq       : Request (abilities.Literal (meta.Term TermF)) a
                ->{Exception} a
      (also named codebaseAlias)

  Run `update` to apply these changes to your codebase.

    6 | > match aliasTest with
          ⧩
          "lit"
```
