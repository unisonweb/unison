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

  ⊙ 1. #3mjjtrkug5

    + Adds / updates:
    
      x

  ⊙ 2. #mb597p9esm

    + Adds / updates:
    
      x

  ⊙ 3. #5i3hmb73dr

    + Adds / updates:
    
      x

  ⊙ 4. #ku1htjdo0k

    + Adds / updates:
    
      x

  □ 5. #tlkaft9joo (start of history)

scratch/squashed> history

  Note: The most recent namespace hash is immediately below this
        message.



  □ 1. #ubh0okbhf8 (start of history)
```
