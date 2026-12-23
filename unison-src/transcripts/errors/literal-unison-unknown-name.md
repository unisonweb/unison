# `$unison` template with an unknown plain identifier

Stage 2 error case: plain identifiers in a `$unison` template must
denote template binders or codebase references (Q28); an unknown
name is a whole-form expansion error.

```ucm :hide
scratch/main> builtins.mergeio
```

```unison
badQuote : meta.Term meta.TermF
badQuote = $unison{{ nosuchname }}

> badQuote
```
