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

  ⊙ 1. #bi756igouv

    + Adds / updates:
    
      x

  ⊙ 2. #3t7ej3efa1

    + Adds / updates:
    
      x

  ⊙ 3. #khdl6atr42

    + Adds / updates:
    
      x

  ⊙ 4. #hnus9m53o1

    + Adds / updates:
    
      x

  □ 5. #j1aj7t4a3k (start of history)

scratch/squashed> history

  Note: The most recent namespace hash is immediately below this
        message.



  □ 1. #hi40bj5rgn (start of history)
```
