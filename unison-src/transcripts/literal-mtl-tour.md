# Unison metaprogramming — a tour (literal-mtl migration of `meta-tour.md`)

A single read-through of what this branch adds. Each section is
small and self-contained. For depth on any one feature, see the
focused transcripts (`literal-mtl-quote.md`, `literal-mtl-quote-match.md`,
`literal-mtl-quote-let.md`, `literal-mtl-derive-functor-nested.md`, …).

```ucm :hide
scratch/main> builtins.mergeio
```

## 1. Quotes — `$unison{{ e }}`

A quoted expression is a value of type `meta.Term meta.TermF` —
first-order syntax directly.

```unison
greeting : meta.Term meta.TermF
greeting = $unison{{ "hello, world" }}
```

```ucm
scratch/main> add
scratch/main> view greeting
```

## 2. Antiquotations — `{{ e }}`

An antiquotation plugs a `meta.Term` value into the surrounding
template. The classic macro: `withDefault` builds a `match` that
unpacks an `Optional` with a fallback.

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
useDefault = withDefault $unison{{ 0 }} $unison{{ Some 42 }}
```

```ucm
scratch/main> add
scratch/main> view useDefault
```

## 3. Storing into the codebase — `Meta.store`

`Meta.store` typechecks the syntax and returns the resulting
`Link.Term`.

```unison
storeIt : '{IO} Either Text Link.Term
storeIt _ = Meta.store useDefault
```

```ucm
scratch/main> add
scratch/main> run storeIt
```

Alias the stored term and view it — the macro is fully expanded
into ordinary Unison:

```ucm
scratch/main> alias.term #tr2uqdhmjb derived
scratch/main> view derived
```

## 4. Decompile — runtime values back to AST

`Meta.decompile` is the inverse direction. It pulls the runtime
representation of any value back into a `meta.Term`.

```unison
asTerm : '{IO} meta.Term meta.TermF
asTerm _ = Meta.decompile (Some (Some 7))
```

```ucm
scratch/main> add
scratch/main> run asTerm
```

## 5. Recursion via meta-let

Quotes carry `let` and `let rec`, so generated code can include
local recursion — which is the key ingredient for the recursive
deriving demo in `literal-mtl-derive-functor-nested.md`.

```unison
countdownAst : meta.Term meta.TermF
countdownAst =
  $unison{{ let
       countdown n =
         if n == 0 then 0
         else n Nat.+ countdown (Nat.drop n 1)
       countdown 5 }}

storeCountdown : '{IO} Either Text Link.Term
storeCountdown _ = Meta.store countdownAst
```

```ucm
scratch/main> add
scratch/main> view countdownAst
scratch/main> run storeCountdown
```

## 6. End-to-end: derive Functor for a recursive type

Pulls together every piece — quotes, splices, `Meta.dataDeclShape`,
`Meta.linkRef`, `Meta.store`, `mark.given`.

```unison
unique type Tree a = Leaf | Node a (Tree a) (Tree a)
```

```ucm
scratch/main> add
```

See `literal-mtl-derive-functor-nested.md` for the full deriver — it's
around 80 lines of Unison and produces a Functor instance like:

```
myMap f = cases
  Leaf -> Leaf
  Node x0 x1 x2 -> Node (f x0) (myMap f x1) (myMap f x2)
```

…wrapped in `Functor` and marked `given` so the implicit resolver
uses it for `fmapWith Functor.tree`.
