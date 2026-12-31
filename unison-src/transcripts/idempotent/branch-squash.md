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

  ⊙ 1. #ln27grmek7

    + Adds / updates:
    
      x

  ⊙ 2. #p759ipv0ul

    + Adds / updates:
    
      x

  ⊙ 3. #ip6v006l0s

    + Adds / updates:
    
      x

  ⊙ 4. #oc730tvgpe

    + Adds / updates:
    
      x

  □ 5. #9c5minler3 (start of history)

scratch/squashed> history

  Note: The most recent namespace hash is immediately below this
        message.



  □ 1. #bo7dd6jesq (start of history)
```
