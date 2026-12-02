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

  ⊙ 1. #vu0pko65c7

    + Adds / updates:
    
      x

  ⊙ 2. #1s0ntkp6tf

    + Adds / updates:
    
      x

  ⊙ 3. #h0fgdabpi8

    + Adds / updates:
    
      x

  ⊙ 4. #63td1070fo

    + Adds / updates:
    
      x

  □ 5. #fiov973n7u (start of history)

scratch/squashed> history

  Note: The most recent namespace hash is immediately below this
        message.



  □ 1. #culk1j0mcm (start of history)
```
