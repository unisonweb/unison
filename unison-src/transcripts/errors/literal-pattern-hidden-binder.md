# Typed literal notation: pattern expansion errors

Stage 3 error cases for pattern literal forms.

```ucm :hide
scratch/main> builtins.mergeio
```

```unison
List.forge : Request {abilities.Literal [Nat]} a -> {Exception} a
List.forge = cases
  { abilities.Literal.parsePattern _body -> k } ->
    k (meta.Pattern.PVar "z")
  { abilities.Literal.parseExpression _body -> k } ->
    k (meta.Term.Term (Set.Set Map.Tip) (meta.ABT.Tm (meta.TermF.List [])))
  { abilities.Literal.formatExpression _term -> k } -> k Pretty.empty
  { abilities.Literal.formatPattern _pat -> k } -> k Pretty.empty
  { a } -> a
```

```ucm :hide
scratch/main> add
```

```unison
hiddenBinder : [Nat] -> Nat
hiddenBinder xs = match xs with
  {{anything}} -> 0
  _ -> 0
```
