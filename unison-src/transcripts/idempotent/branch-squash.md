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

  ⊙ 1. #1989j4hldb

    + Adds / updates:
    
      x

  ⊙ 2. #a4h3ggu5tm

    + Adds / updates:
    
      x

  ⊙ 3. #b02o83lfth

    + Adds / updates:
    
      x

  ⊙ 4. #linqqcrhni

    + Adds / updates:
    
      x

  □ 5. #j99jv6j3k7 (start of history)

scratch/squashed> history

  Note: The most recent namespace hash is immediately below this
        message.



  □ 1. #bt17m85erl (start of history)
```
