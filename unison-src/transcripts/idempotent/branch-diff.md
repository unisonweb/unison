The `branch.diff` command shows a "diff preview" between two branches - a high-level overview of adds, updates, and
deletes, for each branch, since their LCA.

``` ucm :hide
scratch/main> builtins.mergeio lib.builtin
```

``` unison :hide
foo = 17
bar = foo + foo
baz = 18
```

``` ucm :hide
scratch/main> update

scratch/main> branch alice

scratch/main> switch /alice

scratch/alice> delete bar
```

``` unison :hide
foo = 19
qux = 20
```

``` ucm :hide
scratch/alice> update

scratch/alice> switch /main

scratch/main> branch bob
```

``` unison :hide
baz = 21
bar = foo + foo + foo
```

``` ucm :hide
scratch/bob> update
```

``` ucm
scratch/bob> branch.diff /alice /bob

  Changes on /alice:

  + qux : Nat
  ~ foo : Nat
  - bar : Nat

  Changes on /bob:

  ~ bar : Nat
  ~ baz : Nat

  + (added), ~ (modified), - (deleted)
```

``` unison :added-by-ucm /tmp/unison-25bdfdc7ba552d37/alice-bob-merged.u
bar : Nat
bar =
  use Nat +
  foo + foo

baz : Nat
baz = 18

foo : Nat
foo = 17

```

``` unison :added-by-ucm /tmp/unison-25bdfdc7ba552d37/alice.u
baz : Nat
baz = 18

foo : Nat
foo = 19

qux : Nat
qux = 20

```

``` unison :added-by-ucm /tmp/unison-25bdfdc7ba552d37/bob.u
bar : Nat
bar =
  use Nat +
  foo + foo + foo

baz : Nat
baz = 21

foo : Nat
foo = 17

```

You may also provide reflog entries:

``` ucm
scratch/bob> reflog

  Below is a record of recent changes, you can use
  `reset #abcdef` to reset the current branch to a previous
  state.

  Tip: Use `diff.namespace 1 7` to compare between points in
       history.

       Branch        Hash          Description
  1.   scratch/bob   #suauiq3i53   update
  2.   scratch/bob   #u144oaih5g   Branch created from scratch/main

scratch/bob> branch.diff 2 1

  Changes on
  #suauiq3i53iahdrjq8c1dqikgkenk6veud6u9lbaqsh5q0b9micbkc8dqaum4pq6v3tuuodpip4p2u4d69mca0uu2ekmsnhvf24gf48:

  ~ bar : Nat
  ~ baz : Nat

  ~ (modified)
```

``` unison :added-by-ucm /tmp/unison-ae4290122b529b13/u144oaih5glj03c0rgkic9pfm705s3e4tlv84h67gkr2jmh7rs8fj3a99td8h9l7s7uqdr8sn4ii3tq0mftjeckhd1fj2r8d8799h1o-suauiq3i53iahdrjq8c1dqikgkenk6veud6u9lbaqsh5q0b9micbkc8dqaum4pq6v3tuuodpip4p2u4d69mca0uu2ekmsnhvf24gf48-merged.u
bar : Nat
bar =
  use Nat +
  foo + foo

baz : Nat
baz = 18

```

``` unison :added-by-ucm /tmp/unison-ae4290122b529b13/u144oaih5glj03c0rgkic9pfm705s3e4tlv84h67gkr2jmh7rs8fj3a99td8h9l7s7uqdr8sn4ii3tq0mftjeckhd1fj2r8d8799h1o.u
bar : Nat
bar =
  use Nat +
  foo + foo

baz : Nat
baz = 18

```

``` unison :added-by-ucm /tmp/unison-ae4290122b529b13/suauiq3i53iahdrjq8c1dqikgkenk6veud6u9lbaqsh5q0b9micbkc8dqaum4pq6v3tuuodpip4p2u4d69mca0uu2ekmsnhvf24gf48.u
bar : Nat
bar =
  use Nat +
  foo + foo + foo

baz : Nat
baz = 21

```

``` ucm :hide
scratch/main> project.delete scratch
```

If two branches are identical, we just get a textual message (no diff).

``` ucm :hide
scratch/main> builtins.mergeio lib.builtin
```

``` ucm :hide
scratch/main> branch alice
```

``` ucm
scratch/main> branch.diff /main /alice

  Those branches are the same.
```

``` ucm :hide
scratch/main> project.delete scratch
```

`branch.diff` Also shows changes in `lib.*`:

``` ucm :hide
scratch/main> builtins.mergeio lib.builtin
```

``` unison :hide
foo = 17
bar = 18
```

``` ucm :hide
scratch/main> update

scratch/main> move.term foo lib.foo.foo

scratch/main> move.term bar lib.bar.bar

scratch/main> branch alice

scratch/alice> delete.force lib.foo.foo
```

``` unison :hide
foo = 18
baz = 19
```

``` ucm :hide
scratch/alice> update

scratch/alice> move.term foo lib.foo.foo

scratch/alice> move.term baz lib.baz.baz

scratch/alice> delete.namespace lib.bar
```

``` ucm
scratch/alice> branch.diff /main /alice

  Changes on /alice:

  + lib.baz
  ~ lib.foo
  - lib.bar

  + (added), ~ (modified), - (deleted)
```

``` unison :added-by-ucm /tmp/unison-dec52e3b81d4a0be/main-alice-merged.u
-- lib.bar = #r1ks2q73d5rp0g0v62r71dhhi4ivl408n9f2eqm8fejuh99e5q1lqjjn5mn5tpkl9vulruviapokmfv9snqko67grhd8jssa8c3chhg
-- lib.foo = #gbto4drm7lfleem5fq7ht7lla58u8fa0lmrh5en8ucfgj2dpgenrcoacashkve1rr0esbmpgklpapqou9k83b5o80crjgfl7h63d5lg
```

``` unison :added-by-ucm /tmp/unison-dec52e3b81d4a0be/main.u
-- lib.bar = #r1ks2q73d5rp0g0v62r71dhhi4ivl408n9f2eqm8fejuh99e5q1lqjjn5mn5tpkl9vulruviapokmfv9snqko67grhd8jssa8c3chhg
-- lib.foo = #gbto4drm7lfleem5fq7ht7lla58u8fa0lmrh5en8ucfgj2dpgenrcoacashkve1rr0esbmpgklpapqou9k83b5o80crjgfl7h63d5lg
```

``` unison :added-by-ucm /tmp/unison-dec52e3b81d4a0be/alice.u
-- lib.bar =
-- lib.baz = #ttnmcq0j8b457af49jjl9t8152c9rh4dln9rlfn1al45vlmegu00ai7anteog1annhuluuvqhh2r2l3o2rmfmtaahoi3r6edik5jngg
-- lib.foo = #6a2jvst9arfhcnqbth00uig8g3hcgku3lo6n0967qpmhe1uuvq3l8r82v726pb9t5706ri66todtjrr5h1p2i2jsobctjed247u6be0
```

``` ucm :hide
scratch/main> project.delete scratch
```

If two branches don't share any history, `branch.diff` treats the first argument as the LCA.

``` unison :hide
main = "main"
```

``` ucm :hide
scratch/main> update

scratch/main> branch.create-empty topic
```

``` unison :hide
topic = "topic"
```

``` ucm :hide
scratch/topic> update
```

``` ucm
scratch/topic> branch.diff /main /topic

  Changes on /topic:

  + topic : ##Text
  - main : ##Text

  + (added), - (deleted)

scratch/topic> branch.diff /topic /main

  Changes on /main:

  + main : ##Text
  - topic : ##Text

  + (added), - (deleted)
```

``` unison :added-by-ucm /tmp/unison-55acb809d5071cfd/main-topic-merged.u
main : ##Text
main = "main"

```

``` unison :added-by-ucm /tmp/unison-55acb809d5071cfd/main.u
main : ##Text
main = "main"

```

``` unison :added-by-ucm /tmp/unison-55acb809d5071cfd/topic.u
topic : ##Text
topic = "topic"

```

``` unison :added-by-ucm /tmp/unison-ce2f186a40fcd345/topic-main-merged.u
topic : ##Text
topic = "topic"

```

``` unison :added-by-ucm /tmp/unison-ce2f186a40fcd345/topic.u
topic : ##Text
topic = "topic"

```

``` unison :added-by-ucm /tmp/unison-ce2f186a40fcd345/main.u
main : ##Text
main = "main"

```

``` ucm :hide
scratch/main> project.delete scratch
```

Libdep names are canonicalized, so differences in libdeps often register as propagated changes, not actual changes.

``` ucm :hide
scratch/main> builtins.mergeio lib.builtin
```

``` unison :hide
thing = 17
foo = thing + thing
```

``` ucm :hide
scratch/main> update

scratch/main> move thing lib.dep_1_0_0.thing

scratch/main> branch topic
```

``` unison :hide
thing = 18
```

``` ucm :hide
scratch/topic> update

scratch/topic> move thing lib.dep_2_0_0.thing

scratch/topic> upgrade dep_1_0_0 dep_2_0_0
```

``` ucm
scratch/topic> diff.branch /main /topic

  Changes on /topic:

  + lib.dep_2_0_0
  - lib.dep_1_0_0

  + (added), - (deleted)
```

``` unison :added-by-ucm /tmp/unison-85339f16d97374b9/main-topic-merged.u
-- lib.dep_1_0_0 = #r8trmoqbn5ppu3q3nu9gqu66k4ob5i6fdliv4ks5s2scauau5d6f4ai6hli7fqdmogjl7ikvchv230417gv441ink72amgr3aqe44do

foo : Nat
foo =
  use Nat +
  thing + thing

```

``` unison :added-by-ucm /tmp/unison-85339f16d97374b9/main.u
-- lib.dep_1_0_0 = #r8trmoqbn5ppu3q3nu9gqu66k4ob5i6fdliv4ks5s2scauau5d6f4ai6hli7fqdmogjl7ikvchv230417gv441ink72amgr3aqe44do

foo : Nat
foo =
  use Nat +
  thing + thing

```

``` unison :added-by-ucm /tmp/unison-85339f16d97374b9/topic.u
-- lib.dep_1_0_0 =
-- lib.dep_2_0_0 = #m991gb6t4qphfnb3vp7mmb1pc4pr81sin8fp8hcvlpd142reulu73v9rm58a00g6i010mr0fetcegg8lpji5sr1vgqeutuovf5jqrdo

foo : Nat
foo =
  use Nat +
  thing + thing

```

``` ucm :hide
scratch/main> project.delete scratch
```
