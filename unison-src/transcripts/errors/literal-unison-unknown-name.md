# `$unison` template with an unknown plain identifier

Plain identifiers in a `$unison` template that are neither
template binders nor codebase references fall back to provider
locals (stage 3), so an unknown name is rejected by the
ordinary typechecker as an unbound variable of the expected
`meta.Term TermF` type.

```ucm :hide
scratch/main> builtins.mergeio
```

```unison
badQuote : meta.Term meta.TermF
badQuote = $unison{{ nosuchname }}

> badQuote
```
