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

  ⊙ 1. #c8j1gi9qub

    + Adds / updates:
    
      x

  ⊙ 2. #9crfmnn92n

    + Adds / updates:
    
      x

  ⊙ 3. #7npfstt807

    + Adds / updates:
    
      x

  ⊙ 4. #j7odho5tcr

    + Adds / updates:
    
      x

  □ 5. #b8nr61s5aq (start of history)

scratch/squashed> history

  Note: The most recent namespace hash is immediately below this
        message.



  □ 1. #bhf8lud1la (start of history)
```
