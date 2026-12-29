``` unison
dictionary = 42
text = "a second definition"
nested.dictionary = 13
structural type Token = Token
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural type Token

  + dictionary        : ##Nat
  + nested.dictionary : ##Nat
  + text              : ##Text

  Run `update` to apply these changes to your codebase.
```

``` ucm
> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

> mark.given dictionary

  Marked dictionary as a given.

> mark.given dictionary

  dictionary is already marked as a given.

> alias.term dictionary dictionaryAlias

  Done.

> mark.given dictionaryAlias

  dictionaryAlias is already marked as a given.

> mark.given nested.dictionary

  Marked nested.dictionary as a given.

> mark.given .nested.dictionary

  .nested.dictionary is already marked as a given.

> view dictionary dictionaryAlias

  dictionary : ##Nat
  dictionary = 42
```

``` ucm :error
> mark.given Token.Token

  ⚠️

  Token.Token is a constructor. Create a term using the
  constructor, then mark that term as a given.
```

``` ucm :error
> mark.given missing

  ⚠️

  I don't know about that term.
```

``` ucm :error
> mark.given dictionary text

  ⚠️

  Sorry, I wasn’t sure how to process your request:

    I expected no more than one arguments, but received two.

  You can run `help mark.given` for more information on using
  `mark.given`.
```

``` ucm
> debug.alias.term.force text dictionary

  Done.
```

``` ucm :error
> mark.given dictionary

  🤔

  That name is ambiguous. It could refer to any of the following
  definitions:

    dictionary#o06tmbnjbn
    dictionary#qkhkl0n238
```

``` ucm
> mark.given dictionaryAlias

  dictionaryAlias is already marked as a given.
```

``` ucm
> unmark.given dictionaryAlias

  Unmarked dictionaryAlias as a given.

> unmark.given dictionaryAlias

  dictionaryAlias is not marked as a given.

> mark.given .nested.dictionary

  .nested.dictionary is already marked as a given.

> undo

  Here are the changes I undid

  The namespaces are identical.

> mark.given dictionaryAlias

  dictionaryAlias is already marked as a given.

> unmark.given .nested.dictionary

  Unmarked .nested.dictionary as a given.

> mark.given dictionaryAlias

  dictionaryAlias is already marked as a given.

> view dictionaryAlias

  dictionaryAlias : ##Nat
  dictionaryAlias = 42
```

``` ucm :error
> unmark.given missing

  ⚠️

  I don't know about that term.
```

``` ucm :error
> unmark.given dictionary

  🤔

  That name is ambiguous. It could refer to any of the following
  definitions:

    dictionary#o06tmbnjbn
    dictionary#qkhkl0n238
```

``` ucm :error
> unmark.given Token.Token

  ⚠️

  Token.Token is a constructor. Create a term using the
  constructor, then mark that term as a given.
```

``` ucm
> givens

  Definitions marked as givens (excluding libraries):
    dictionary#qkhkl0n238
    dictionaryAlias#qkhkl0n238

> mark.given text

  Marked text as a given.

> givens

  Definitions marked as givens (excluding libraries):
    dictionary#o06tmbnjbn
    dictionary#qkhkl0n238
    dictionaryAlias#qkhkl0n238
    text#o06tmbnjbn

> alias.term dictionaryAlias lib.example.dictionary

  Done.

> mark.given lib.example.dictionary

  Marked lib.example.dictionary as a given.

> givens

  Definitions marked as givens (excluding libraries):
    dictionary#o06tmbnjbn
    dictionary#qkhkl0n238
    dictionaryAlias#qkhkl0n238
    text#o06tmbnjbn

> unmark.given dictionaryAlias

  Unmarked dictionaryAlias as a given.

> unmark.given text

  Unmarked text as a given.

> givens

  No definitions in the current namespace are marked as givens.
```
