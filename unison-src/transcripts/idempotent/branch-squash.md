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

  ⊙ 1. #oc7mggms96

    + Adds / updates:
    
      x

  ⊙ 2. #b4le98v1lb

    + Adds / updates:
    
      x

  ⊙ 3. #gv5v9ls50i

    + Adds / updates:
    
      x

  ⊙ 4. #99r4daep00

    + Adds / updates:
    
      x

  □ 5. #g2s8nl6cfp (start of history)

scratch/squashed> history

  Note: The most recent namespace hash is immediately below this
        message.



  □ 1. #a47ten7458 (start of history)
```
