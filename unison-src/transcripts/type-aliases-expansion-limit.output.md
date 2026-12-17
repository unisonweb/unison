# Record alias expansion limit

Record row analysis diagnoses compact signatures whose expanded record tree is
too large, instead of constructing that entire tree. Alias names in stored
signatures remain unchanged. This first implementation visits at most 4096 type
nodes when expanding a signature for row analysis.

``` ucm :hide
> builtins.mergeio
```

``` unison :error
type alias Level0 = Boolean
type alias Level1 = {left: Level0, right: Level0}
type alias Level2 = {left: Level1, right: Level1}
type alias Level3 = {left: Level2, right: Level2}
type alias Level4 = {left: Level3, right: Level3}
type alias Level5 = {left: Level4, right: Level4}
type alias Level6 = {left: Level5, right: Level5}
type alias Level7 = {left: Level6, right: Level6}
type alias Level8 = {left: Level7, right: Level7}
type alias Level9 = {left: Level8, right: Level8}
type alias Level10 = {left: Level9, right: Level9}
type alias Level11 = {left: Level10, right: Level10}
type alias Level12 = {left: Level11, right: Level11}
type alias Level13 = {left: Level12, right: Level12}
type alias Level14 = {left: Level13, right: Level13}
type alias Level15 = {left: Level14, right: Level14}
type alias Level16 = {left: Level15, right: Level15}
type alias Level17 = {left: Level16, right: Level16}
type alias Level18 = {left: Level17, right: Level17}
type alias Level19 = {left: Level18, right: Level18}
type alias Level20 = {left: Level19, right: Level19}
type alias Level21 = {left: Level20, right: Level20}
type alias Level22 = {left: Level21, right: Level21}
type alias Level23 = {left: Level22, right: Level22}
type alias Level24 = {left: Level23, right: Level23}
f : Level24 -> Nat
f = cases _ -> 1
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  Expanding aliases to check record fields exceeds the limit of
  4096 type nodes.

     26 | f : Level24 -> Nat


  Simplify this signature or use a declared data type to keep
  its record structure smaller.
```
