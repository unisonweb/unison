# literal-fmt: explicit notation heads are removed

```ucm :hide
scratch/main> builtins.mergeio
```

```unison
miniFrees : Set meta.Name
miniFrees =
  match $unison{{ 1 }} with
    meta.Term.Term frees _abt -> frees
    _ -> Set.Set Map.Tip

mini : Request {abilities.Literal Text} a -> {Exception} a
mini = cases
  { abilities.Literal.parseExpression _body -> k } ->
    k (meta.Term.Term miniFrees (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitText "mini"))))
  { abilities.Literal.formatExpression _term -> k } -> k Pretty.empty
  { abilities.Literal.parsePattern _body -> k } -> k meta.Pattern.PUnbound
  { abilities.Literal.formatPattern _pat -> k } -> k Pretty.empty
  { a } -> a

> $mini{{anything}}
```
