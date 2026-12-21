# Unison metaprogramming — a tour

A single read-through of what this branch adds. Each section is
small and self-contained. For depth on any one feature, see the
focused transcripts (`meta-quote.md`, `meta-quote-match.md`,
`meta-quote-let.md`, `meta-derive-functor-nested.md`, …).

```ucm :hide
scratch/main> builtins.mergeio
```

## 1. Quotes — `[| e |]`

A quoted expression is a value of type `meta.Builder` — a
builder that produces first-order syntax via `meta.Builder.toTerm`.

```unison
greeting : meta.Builder
greeting = [| "hello, world" |]
```

```ucm
scratch/main> add
scratch/main> view greeting
```

## 2. Splices — `${ e }`

A splice plugs a `meta.Builder` value into the surrounding
quote. The classic macro: `withDefault` builds a `match` that
unpacks an `Optional` with a fallback.

```unison
withDefault :
  meta.Builder
  -> meta.Builder
  -> meta.Builder
withDefault defVal optExpr =
  [| match ${optExpr} with
       None -> ${defVal}
       Some y -> y |]

useDefault : meta.Builder
useDefault = withDefault [| 0 |] [| Some 42 |]
```

```ucm
scratch/main> add
scratch/main> view useDefault
```

## 3. Storing into the codebase — `meta.Builder.store`

`meta.Builder.store` reifies the builder, passes the resulting syntax to
`Meta.store` and returns the resulting `Link.Term`.

```unison
storeIt : '{IO} Either Text Link.Term
storeIt _ = meta.Builder.store useDefault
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
deriving demo in `meta-derive-functor-nested.md`.

```unison
countdownAst : meta.Builder
countdownAst =
  [| let
       countdown n =
         if n == 0 then 0
         else n Nat.+ countdown (Nat.drop n 1)
       countdown 5 |]

storeCountdown : '{IO} Either Text Link.Term
storeCountdown _ = meta.Builder.store countdownAst
```

```ucm
scratch/main> add
scratch/main> view countdownAst
scratch/main> run storeCountdown
```

## 6. End-to-end: derive Functor for a recursive type

Pulls together every piece — quotes, splices, `Meta.dataDeclShape`,
`Meta.linkRef`, `meta.Builder.store`, `mark.given`.

```unison
unique type Tree a = Leaf | Node a (Tree a) (Tree a)
```

```ucm
scratch/main> add
```

See `meta-derive-functor-nested.md` for the full deriver — it's
around 80 lines of Unison and produces a Functor instance like:

```
myMap f = cases
  Leaf -> Leaf
  Node x0 x1 x2 -> Node (f x0) (myMap f x1) (myMap f x2)
```

…wrapped in `Functor` and marked `given` so the implicit resolver
uses it for `fmapWith Functor.tree`.
