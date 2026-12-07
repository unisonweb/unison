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

  ⊙ 1. #bskjnfoisb

    + Adds / updates:
    
      x

  ⊙ 2. #fp3ospgjm9

    + Adds / updates:
    
      x

  ⊙ 3. #1jr5urk9hq

    + Adds / updates:
    
      x

  ⊙ 4. #8tf9k7iamq

    + Adds / updates:
    
      x

  □ 5. #uh9p03scq2 (start of history)

scratch/squashed> history

  Note: The most recent namespace hash is immediately below this
        message.



  □ 1. #46onfd5q77 (start of history)
```
