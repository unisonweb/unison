# literal-typed-directed: type-directed notation selection (issue #1)

A bare `{{...}}` form in a position with a known expected type selects
the handler registered for that type in the type's namespace
(`Text.mini` for `Text`). Explicit provider heads such as
`$mini{{...}}` are no longer supported. A bare form with no known
expected type keeps its existing `Doc` meaning.

```ucm :hide
scratch/main> builtins.mergeio
```

```unison
Text.mini : Request {abilities.Literal Text} a -> {Exception} a
Text.mini = cases
  { abilities.Literal.parseExpression body -> k } ->
    handle (k (meta.Term.Term (Set.Set Map.Tip) (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitText body))))) with Text.mini
  { abilities.Literal.parsePattern _body -> k } ->
    handle (k meta.Pattern.PUnbound) with Text.mini
  { abilities.Literal.formatExpression _term -> k } -> handle (k Pretty.empty) with Text.mini
  { abilities.Literal.formatPattern _pat -> k } -> handle (k Pretty.empty) with Text.mini
  { a } -> a
```

```ucm :hide
scratch/main> add
```

```unison
greeting : Text
greeting = {{Hello}}

shouted : Text
shouted = Text.toUppercase {{Hello}}

docExample = {{Hello **world**}}

isText : Text -> Boolean
isText s = match s with
  {{anything}} -> true
```

```ucm
scratch/main> add
```

```unison
> greeting

> shouted

> isText "hi"
```
