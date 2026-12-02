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

  ⊙ 1. #2kv76522de

    + Adds / updates:
    
      x

  ⊙ 2. #005ts3ne53

    + Adds / updates:
    
      x

  ⊙ 3. #bs7lcf3131

    + Adds / updates:
    
      x

  ⊙ 4. #b9m1mdghaa

    + Adds / updates:
    
      x

  □ 5. #h964gve3i6 (start of history)

scratch/squashed> history

  Note: The most recent namespace hash is immediately below this
        message.



  □ 1. #lt96i31qe7 (start of history)
```
