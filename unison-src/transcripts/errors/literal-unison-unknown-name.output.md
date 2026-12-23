# `$unison` template with an unknown plain identifier

Stage 2 error case: plain identifiers in a `$unison` template must
denote template binders or codebase references (Q28); an unknown
name is a whole-form expansion error.

``` ucm :hide
scratch/main> builtins.mergeio
```

``` unison
badQuote : meta.Term meta.TermF
badQuote = $unison{{ nosuchname }}

> badQuote
```

🛑

The transcript failed due to an error in the stanza above. The error is:

``` 
Literal expansion failed: $unison{{...}}: $unison{{...}}:
Unknown or ambiguous name in $unison template: nosuchname
```
