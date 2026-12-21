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

  ⊙ 1. #rbfro2stb9

    + Adds / updates:
    
      x

  ⊙ 2. #3d1s5qsrbn

    + Adds / updates:
    
      x

  ⊙ 3. #7rk8na0poj

    + Adds / updates:
    
      x

  ⊙ 4. #up4ksq71of

    + Adds / updates:
    
      x

  □ 5. #48nt23vgvg (start of history)

scratch/squashed> history

  Note: The most recent namespace hash is immediately below this
        message.



  □ 1. #pkpou76o6a (start of history)
```
