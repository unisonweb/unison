# `$unison` template with an unknown plain identifier

Plain identifiers in a `$unison` template that are neither
template binders nor codebase references fall back to provider
locals (stage 3), so an unknown name is rejected by the
ordinary typechecker as an unbound variable of the expected
`meta.Term TermF` type.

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
I couldn't figure out what nosuchname refers to here:

    2 | badQuote = $unison{{ nosuchname }}

I think its type should be:

    meta.Term TermF

Some common causes of this error include:
  * Your current namespace is too deep to contain the definition
    in its subtree
  * The definition is part of a library which hasn't been added
    to this project
  * You have a typo in the name
```
