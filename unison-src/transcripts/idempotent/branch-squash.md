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

  ⊙ 1. #pad178nrim

    + Adds / updates:
    
      x

  ⊙ 2. #pcl2mq113t

    + Adds / updates:
    
      x

  ⊙ 3. #nni67r52gd

    + Adds / updates:
    
      x

  ⊙ 4. #rd0kshbltv

    + Adds / updates:
    
      x

  □ 5. #u1s8hhmgkf (start of history)

scratch/squashed> history

  Note: The most recent namespace hash is immediately below this
        message.



  □ 1. #lr7n5s002i (start of history)
```
