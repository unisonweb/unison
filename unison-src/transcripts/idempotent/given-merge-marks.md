A real three-way merge preserves additions and removals of dictionary marks,
including removal through an alias and isolation between namespaces.

``` unison
dictionary = 42
nested.dictionary = 42
other = 13
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + dictionary        : ##Nat
  + nested.dictionary : ##Nat
  + other             : ##Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> alias.term dictionary dictionaryAlias

  Done.

scratch/main> mark.given dictionary

  Marked dictionary as a given.

scratch/main> mark.given nested.dictionary

  Marked nested.dictionary as a given.

scratch/main> branch alice

  Done. I've created the alice branch based off of main.

  Tip: To merge your work back into the main branch, first
       `switch /main` then `merge /alice`.

scratch/alice> unmark.given dictionaryAlias

  Unmarked dictionaryAlias as a given.

scratch/alice> mark.given other

  Marked other as a given.

scratch/main> branch bob

  Done. I've created the bob branch based off of main.

  Tip: To merge your work back into the main branch, first
       `switch /main` then `merge /bob`.

scratch/bob> move dictionary renamed

  Done.
```

``` unison
unrelated = 99
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + unrelated : ##Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/bob> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/alice> merge /bob

  Loading namespaces...

  Computing diff...

  Loading definitions...

  Computing merge...

  I merged scratch/bob into scratch/alice.

scratch/alice> givens

  Definitions marked as givens (excluding libraries):
    nested.dictionary#qkhkl0n238
    other#7orb7872pg

scratch/alice> view renamed dictionaryAlias nested.dictionary other

  nested.dictionary : ##Nat
  nested.dictionary = 42

  other : ##Nat
  other = 13

scratch/alice> mark.given renamed

  Marked renamed as a given.

scratch/alice> givens

  Definitions marked as givens (excluding libraries):
    nested.dictionary#qkhkl0n238
    dictionaryAlias#qkhkl0n238
    other#7orb7872pg
    renamed#qkhkl0n238

scratch/alice> undo

  Here are the changes I undid

  The namespaces are identical.

scratch/alice> givens

  Definitions marked as givens (excluding libraries):
    nested.dictionary#qkhkl0n238
    other#7orb7872pg
```
