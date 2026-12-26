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

```ucm :hide
scratch/main> builtins.mergeio
```

## Setup — three terms with a dependency chain

```unison
seed : Nat
seed = 42

doubled : Nat
doubled = seed Nat.+ seed

quadrupled : Nat
quadrupled = doubled Nat.+ doubled
```

```ucm
scratch/main> add
```

## `Meta.lookup` — resolve a name to a `Link.Term`

```unison
findSeed : '{IO} Optional Link.Term
findSeed _ = Meta.lookup "seed"
```

```ucm
scratch/main> add
scratch/main> run findSeed
```

## `Meta.dependents` — who points at this?

`doubled` references `seed`; `quadrupled` references `doubled`.
`Meta.dependents (termLink seed)` should return `[termLink doubled]`.

```unison
deps : '{IO} [Link.Term]
deps _ =
  match Meta.lookup "seed" with
    None -> []
    Some link -> Meta.dependents link
```

```ucm
scratch/main> add
scratch/main> run deps
```

## `Meta.aliasTerm` — name a stored term in one step

This helper stores a `meta.Term meta.TermF` and gives the resulting
`Link.Term` a name in the same IO action.

```unison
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

```ucm
scratch/main> add
scratch/main> run makeGreeting
scratch/main> view greeting
```

## `Meta.aliasType` — same idea for types

`Link.Type` references are produced by `typeLink`. Aliasing them
binds a new name to an existing type in the current namespace.

```unison
unique type Pair a b = Pair a b
```

```ucm
scratch/main> add
```

```unison
makePairAlias : '{IO} ()
makePairAlias _ = Meta.aliasType (typeLink Pair) "Couple"
```

```ucm
scratch/main> add
scratch/main> run makePairAlias
scratch/main> view Couple
```

## `Meta.moveTerm` and `Meta.deleteTerm` — rename and remove

```unison
shuffle : '{IO} ()
shuffle _ =
  _ = Meta.moveTerm "doubled" "twice"
  _ = Meta.deleteTerm "quadrupled"
  ()
```

```ucm
scratch/main> add
scratch/main> run shuffle
scratch/main> view twice
```

After `shuffle`, `doubled` is gone (renamed to `twice`), and
`quadrupled` is gone (deleted). The codebase still contains the
hashes, of course — they aren't *removed*, just unbound from those
names.

## Failed evaluations discard queued edits

```unison
failAfterMove : '{IO} ()
failAfterMove _ =
  _ = Meta.moveTerm "twice" "unexpected"
  bug "abort after queuing a move"
```

```ucm
scratch/main> add
```

```ucm :error
scratch/main> run failAfterMove
```

```ucm
scratch/main> view twice
```

## Rejected edits preserve the original names

```unison
moveOntoSeed : '{IO} ()
moveOntoSeed _ = Meta.moveTerm "twice" "seed"

aliasOntoSeed : '{IO} ()
aliasOntoSeed _ = Meta.aliasTerm (termLink twice) "seed"

deleteSeed : '{IO} ()
deleteSeed _ = Meta.deleteTerm "seed"

missingSource : '{IO} ()
missingSource _ = Meta.moveTerm "absentSource" "newTarget"
```

```ucm
scratch/main> add
```

```ucm :error
scratch/main> run moveOntoSeed
```

```ucm :error
scratch/main> run aliasOntoSeed
```

```ucm :error
scratch/main> run deleteSeed
```

```ucm :error
scratch/main> run missingSource
```

```ucm
scratch/main> view seed twice
```
