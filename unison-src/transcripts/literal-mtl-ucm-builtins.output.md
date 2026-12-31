# UCM-as-builtins — namespace mutation from inside `{IO}` (literal-mtl migration of `meta-ucm-builtins.md`)

A metaprogram can query the codebase and queue namespace edits in `{IO}`.

| Builtin           | Type                                       |
|-------------------|--------------------------------------------|
| `Meta.aliasTerm`  | `Link.Term -> Text -> {IO} ()`             |
| `Meta.aliasType`  | `Link.Type -> Text -> {IO} ()`             |
| `Meta.deleteTerm` | `Text -> {IO} ()`                          |
| `Meta.moveTerm`   | `Text -> Text -> {IO} ()`                  |
| `Meta.lookup`     | `Text -> {IO} Optional Link.Term`          |
| `Meta.dependents` | `Link.Term -> {IO} [Link.Term]`            |

UCM checks and applies queued edits in order after evaluation succeeds.
An invalid edit stops the queue. Earlier successful edits remain in place.
`Meta.lookup` reads the initial namespace snapshot.

There is no `Meta.dependencies` because the existing
`Code.dependencies : Code -> [Link.Term]` already covers the
direction "what does this depend on" for any value you've staged.

``` ucm :hide
scratch/main> builtins.mergeio
```

## Setup — three terms with a dependency chain

``` unison
seed : Nat
seed = 42

doubled : Nat
doubled = seed Nat.+ seed

quadrupled : Nat
quadrupled = doubled Nat.+ doubled
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + doubled    : Nat
  + quadrupled : Nat
  + seed       : Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

## `Meta.lookup` — resolve a name to a `Link.Term`

``` unison
findSeed : '{IO} Optional Link.Term
findSeed _ = Meta.lookup "seed"
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + findSeed : '{IO} Optional Link.Term

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run findSeed

  Some (termLink seed)
```

## `Meta.dependents` — who points at this?

`doubled` references `seed`; `quadrupled` references `doubled`.
`Meta.dependents (termLink seed)` should return `[termLink doubled]`.

``` unison
deps : '{IO} [Link.Term]
deps _ =
  match Meta.lookup "seed" with
    None -> []
    Some link -> Meta.dependents link
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + deps : '{IO} [Link.Term]

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run deps

  [termLink doubled]
```

## `Meta.aliasTerm` — name a stored term in one step

This helper stores a `meta.Term meta.TermF` and gives the resulting
`Link.Term` a name in the same IO action.

``` unison
storeAt : Text -> meta.Term meta.TermF ->{IO} Either Text Link.Term
storeAt name tm =
  match Meta.store tm with
    Left e -> Left e
    Right link ->
      _ = Meta.aliasTerm link name
      Right link

makeGreeting : '{IO} Either Text Link.Term
makeGreeting _ = storeAt "greeting" $unison{{ "hello, world" }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + makeGreeting : '{IO} Either Text Link.Term
  + storeAt      : Text
                   -> meta.Term TermF
                   ->{IO} Either Text Link.Term

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run makeGreeting

  Right (termLink #2b7uoqvnc7)

scratch/main> view greeting

  greeting : Text
  greeting = "hello, world"
```

## `Meta.aliasType` — same idea for types

`Link.Type` references are produced by `typeLink`. Aliasing them
binds a new name to an existing type in the current namespace.

``` unison
unique type Pair a b = Pair a b
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type Pair a b

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

``` unison
makePairAlias : '{IO} ()
makePairAlias _ = Meta.aliasType (typeLink Pair) "Couple"
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + makePairAlias : '{IO} ()

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run makePairAlias

  Done.

  ()

scratch/main> view Couple

  type Couple a b = Pair a b
```

## `Meta.moveTerm` and `Meta.deleteTerm` — rename and remove

``` unison
shuffle : '{IO} ()
shuffle _ =
  _ = Meta.moveTerm "doubled" "twice"
  _ = Meta.deleteTerm "quadrupled"
  ()
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + shuffle : '{IO} ()

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run shuffle

  Done.

  I deleted these terms:

    1. quadrupled

  Tip: You can use `undo` or use a hash from `reflog` to undo
       this change.

  ()

scratch/main> view twice

  twice : Nat
  twice =
    use Nat +
    seed + seed
```

After `shuffle`, `doubled` is gone (renamed to `twice`), and
`quadrupled` is gone (deleted). The codebase still contains the
hashes, of course — they aren't *removed*, just unbound from those
names.

## Failed evaluations discard queued edits

``` unison
failAfterMove : '{IO} ()
failAfterMove _ =
  _ = Meta.moveTerm "twice" "unexpected"
  bug "abort after queuing a move"
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + failAfterMove : '{IO} ()

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

``` ucm :error
scratch/main> run failAfterMove

  💔💥

  I've encountered a call to builtin.bug with the following
  value:

    "abort after queuing a move"

  Stack trace:
    #n1hlorr3vp
    #85l8t7l2q8
```

``` ucm
scratch/main> view twice

  twice : Nat
  twice =
    use Nat +
    seed + seed
```

## Rejected edits preserve the original names

``` unison
moveOntoSeed : '{IO} ()
moveOntoSeed _ = Meta.moveTerm "twice" "seed"

aliasOntoSeed : '{IO} ()
aliasOntoSeed _ = Meta.aliasTerm (termLink twice) "seed"

deleteSeed : '{IO} ()
deleteSeed _ = Meta.deleteTerm "seed"

missingSource : '{IO} ()
missingSource _ = Meta.moveTerm "absentSource" "newTarget"
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + aliasOntoSeed : '{IO} ()
  + deleteSeed    : '{IO} ()
  + missingSource : '{IO} ()
  + moveOntoSeed  : '{IO} ()

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

``` ucm :error
scratch/main> run moveOntoSeed

  ⚠️

  A term named seed already exists.
```

``` ucm :error
scratch/main> run aliasOntoSeed

  ⚠️

  A term named seed already exists.
```

``` ucm :error
scratch/main> run deleteSeed

  ⚠️

  Meta.deleteTerm would leave unnamed dependencies. Use delete.term to review the affected definitions.
```

``` ucm :error
scratch/main> run missingSource

  ⚠️

  I don't know about that term.
```

``` ucm
scratch/main> view seed twice

  seed : Nat
  seed = 42

  twice : Nat
  twice =
    use Nat +
    seed + seed
```
