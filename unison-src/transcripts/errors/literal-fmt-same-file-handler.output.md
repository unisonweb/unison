# literal-fmt: same-file handler (currently unsupported)

``` ucm :hide
scratch/main> builtins.mergeio
```

``` unison
miniFrees : Set meta.Name
miniFrees =
  match meta.Builder.toTerm [| 1 |] with
    Right (meta.Term.Term frees _abt) -> frees
    Left _ -> fmtEmptyFrees

mini : Request {abilities.Literal Text} a -> {Exception} a
mini = cases
  { abilities.Literal.expression _body -> k } ->
    k (meta.Term.Term miniFrees (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitText "mini"))))
  { a } -> a

> $mini{{anything}}
```

🛑

The transcript failed due to an error in the stanza above. The error is:

``` 
Literal expansion failed: $mini{{...}}: $mini{{...}}: same-file
notation handlers are not yet supported
```
