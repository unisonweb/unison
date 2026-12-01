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

  ⊙ 1. #99ngqtgbpv

    + Adds / updates:
    
      x

  ⊙ 2. #pseihfm5s8

    + Adds / updates:
    
      x

  ⊙ 3. #jpnp32hvrr

    + Adds / updates:
    
      x

  ⊙ 4. #a87dshmdlf

    + Adds / updates:
    
      x

  □ 5. #flnn5e47k0 (start of history)

scratch/squashed> history

  Note: The most recent namespace hash is immediately below this
        message.



  □ 1. #97quohtdje (start of history)
```
