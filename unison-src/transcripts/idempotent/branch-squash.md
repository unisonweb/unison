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

  ⊙ 1. #7ed8ne6m4c

    + Adds / updates:
    
      x

  ⊙ 2. #i3k59ru4li

    + Adds / updates:
    
      x

  ⊙ 3. #j7i1g3unju

    + Adds / updates:
    
      x

  ⊙ 4. #o80snqh4ks

    + Adds / updates:
    
      x

  □ 5. #lbmugg2tfu (start of history)

scratch/squashed> history

  Note: The most recent namespace hash is immediately below this
        message.



  □ 1. #6q7l25iete (start of history)
```
