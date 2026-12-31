# Typed literal notation: pattern expansion errors

Stage 3 error cases for pattern literal forms.

``` ucm :hide
scratch/main> builtins.mergeio
```

``` unison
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

🛑

The transcript failed due to an error in the stanza above. The error is:

``` 
The expression in red needs the {abilities.Literal [Nat]} ability, but this location only has access to the {Exception} ability,

    4 |     k (meta.Pattern.PVar "z")
```
