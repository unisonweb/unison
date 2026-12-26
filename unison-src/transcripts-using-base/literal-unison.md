# Typed literal notation: `$unison` acceptance test

Stage 2 of the TLM prototype: quasiquotation as the ordinary
notation `$unison` at proto-expansion type. The compiler desugars
`$unison{{...}}` template bodies into `meta.Term meta.TermF`
construction terms; `{{...}}` antiquotations embed computed
`meta.Term` values; plain identifiers denote template binders or
codebase references.

```ucm :hide
scratch/main> builtins.mergeio
```

```unison
two : meta.Term meta.TermF
two = $unison{{ (Nat.+) 40 2 }}

plusOne : meta.Term meta.TermF -> meta.Term meta.TermF
plusOne t = $unison{{ (Nat.+) {{t}} 1 }}

adder : Request {abilities.Literal Nat} a -> {Exception} a
adder = cases
  { abilities.Literal.parseExpression _body -> k } ->
    handle (k (plusOne two)) with adder
  { abilities.Literal.formatExpression _term -> k } ->
    handle (k None) with adder
  { abilities.Literal.parsePattern _body -> k } ->
    handle (k meta.Pattern.PUnbound) with adder
  { abilities.Literal.formatPattern _pat -> k } ->
    handle (k None) with adder
  { a } -> a

inc : Request {abilities.Literal (Nat -> Nat)} a -> {Exception} a
inc = cases
  { abilities.Literal.parseExpression _body -> k } ->
    handle (k $unison{{ x -> (Nat.+) x 1 }}) with inc
  { abilities.Literal.formatExpression _term -> k } ->
    handle (k None) with inc
  { abilities.Literal.parsePattern _body -> k } ->
    handle (k meta.Pattern.PUnbound) with inc
  { abilities.Literal.formatPattern _pat -> k } ->
    handle (k None) with inc
  { a } -> a

codebaseAlias = unison

adder2 : Request {abilities.Literal Nat} a -> {Exception} a
adder2 = cases
  { abilities.Literal.parseExpression _body -> k } ->
    handle (k $codebaseAlias{{ (Nat.+) 40 2 }}) with adder2
  { abilities.Literal.formatExpression _term -> k } ->
    handle (k None) with adder2
  { abilities.Literal.parsePattern _body -> k } ->
    handle (k meta.Pattern.PUnbound) with adder2
  { abilities.Literal.formatPattern _pat -> k } ->
    handle (k None) with adder2
  { a } -> a
```

```ucm :hide
scratch/main> add
```

Templates with antiquoted computed pieces build the handler's
proto-expansion:

```unison
> $adder{{ignored}}
```

A template lambda binder quotes as a proto-expansion lambda:

```unison
> $inc{{ignored}} 41
```

A codebase alias of `$unison` routes to the same desugaring:

```unison
> $adder2{{ignored}}
```

A same-file alias of `$unison` also routes to the desugaring, and
the result is a `meta.Term` value:

```unison
myq = unison

aliasTest : meta.Term meta.TermF
aliasTest = $myq{{ 7 }}

> match aliasTest with
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Lit _)) -> "lit"
    _ -> "other"
```

`$unison` definitions print back as templates (stage 2b printer
recovery), with antiquotations restored at splice markers:

```unison
idQ : meta.Term meta.TermF
idQ = $unison{{ x -> x }}

withArg : meta.Term meta.TermF
withArg = $unison{{ {{plusOne two}} }}
```

```ucm
scratch/main> add
scratch/main> view idQ withArg
```

String splices `$s{{...}}` lift a computed `Text` into a
`LitText` leaf, and segment splices `$spliced{{...}}` build a
`Spliced` node from a computed segment and expected-type term.
Both are expression-template forms only, and both print back
through printer recovery:

```unison
greetingText : Text
greetingText = "hi"

greetQ : meta.Term meta.TermF
greetQ = $unison{{ (Text.++) $s{{greetingText}} "!" }}

seg1 : meta.literal.Segment
seg1 = meta.literal.Segment.literal.Segment 0 4

natTyQ : meta.Term meta.TypeF
natTyQ = meta.Term.Term (Set.Set Map.Tip) (meta.ABT.Tm (meta.TypeF.Ref (meta.Reference.ReferenceBuiltin "Nat")))

splicedQ : meta.Term meta.TermF
splicedQ = $unison{{ $spliced{{seg1, natTyQ}} }}

> match greetQ with
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.App _ _)) -> "app"
    _ -> "other"

> match splicedQ with
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Spliced _ _)) -> "spliced"
    _ -> "other"
```

```ucm
scratch/main> add
scratch/main> view greetQ splicedQ
```

Plain free identifiers in an expression template that are
neither template binders nor codebase references fall back to
provider locals, provided the local has type
`meta.Term meta.TermF`; the elaborator enforces that through
the `literal.splice` wrapper, and printing renders the local
back as an ordinary antiquotation. Template binders still win
over a provider local of the same name. List splices
`$list{{...}}` plug a computed `[meta.Term meta.TermF]` into a
`TermF.List` node:

```unison
wrapQ : meta.Term meta.TermF -> meta.Term meta.TermF
wrapQ childTerm = $unison{{ (Text.++) "x" childTerm }}

shadowQ : meta.Term meta.TermF -> meta.Term meta.TermF
shadowQ childTerm = $unison{{ childTerm -> childTerm }}

listQ : [meta.Term meta.TermF] -> meta.Term meta.TermF
listQ childrenTerms = $unison{{ $list{{childrenTerms}} }}

pairQ : meta.Term meta.TermF -> [meta.Term meta.TermF] -> meta.Term meta.TermF
pairQ firstTerm restTerms = $unison{{ (Text.++) firstTerm $list{{restTerms}} }}

> match wrapQ (splicedQ) with
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.App _ _)) -> "app"
    _ -> "other"

> match shadowQ (splicedQ) with
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Lam _)) -> "lam"
    _ -> "other"

> match listQ [splicedQ, greetQ] with
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.List _)) -> "list"
    _ -> "other"
```

```ucm
scratch/main> add
scratch/main> view wrapQ shadowQ listQ pairQ
```
