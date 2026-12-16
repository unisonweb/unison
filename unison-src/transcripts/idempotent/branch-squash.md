# `branch.squash`

``` ucm :hide
scratch/main> builtins.merge
```

Build up some history:

``` unison :hide
x = 1
```

``` ucm :hide
scratch/main> add
```

``` unison :hide
x = 2
```

``` ucm :hide
scratch/main> update
```

``` unison :hide
x = 3
```

``` ucm :hide
scratch/main> update
```

``` unison :hide
x = 4
```

``` ucm :hide
scratch/main> update
```

`branch.squash` with both a source and destination.

``` ucm
scratch/empty> branch.squash scratch/main /squashed

  I squashed scratch/main into scratch/squashed

scratch/main> history

  Note: The most recent namespace hash is immediately below this
        message.

  ⊙ 1. #g7p21hmsf8

    + Adds / updates:
    
      x

  ⊙ 2. #hla7m0milp

    + Adds / updates:
    
      x

  ⊙ 3. #6p9tafaqjg

    + Adds / updates:
    
      x

  ⊙ 4. #cpf7o1jp5o

    + Adds / updates:
    
      x

  □ 5. #jgv96eqjti (start of history)

scratch/squashed> history

  Note: The most recent namespace hash is immediately below this
        message.



  □ 1. #g8mh4biom2 (start of history)
```
