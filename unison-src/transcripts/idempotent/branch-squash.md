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

  ⊙ 1. #isbna6dijd

    + Adds / updates:
    
      x

  ⊙ 2. #ba2uumvl09

    + Adds / updates:
    
      x

  ⊙ 3. #paemk54ohq

    + Adds / updates:
    
      x

  ⊙ 4. #57j00lv2qi

    + Adds / updates:
    
      x

  □ 5. #mmq399v54i (start of history)

scratch/squashed> history

  Note: The most recent namespace hash is immediately below this
        message.



  □ 1. #q9hqiinmta (start of history)
```
