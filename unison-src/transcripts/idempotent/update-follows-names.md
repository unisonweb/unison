# A dependent of an updated definition follows its name

A dependent refers to a definition by its hash, and `update` moves that reference to whatever now has the name the
definition had. The hash alone can't say where to go: after an update, it may belong to something else in the file.

``` ucm :hide
scratch/main> builtins.merge lib.builtin
```

## Values that shift along

The old `m` is the new `n`. Changing the type of `pick` has its dependents typechecked again, while the others are
substituted, and both kinds follow the names.

``` unison
n : Nat
n = 1

m : Nat
m = 2

pick : Nat -> Nat
pick x = x

usesN : Nat
usesN = n + 10

usesM : Nat
usesM = m + 10

picksN : Nat
picksN = pick n + 100

picksM : Nat
picksM = pick m + 100
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + m      : Nat
  + n      : Nat
  + pick   : Nat -> Nat
  + picksM : Nat
  + picksN : Nat
  + usesM  : Nat
  + usesN  : Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

``` unison
n : Nat
n = 2

m : Nat
m = 3

pick : a -> a
pick x = x
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  ~ m    : Nat
  ~ n    : Nat
  ~ pick : a -> a

  ~ (modified)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  That's done. Some of that code uses a type that changed, so
  I'm typechecking those parts again...

  Everything typechecks, so I'm saving the results...

  Done.

scratch/main> view usesN usesM picksN picksM

  picksM : Nat
  picksM =
    use Nat +
    pick m + 100

  picksN : Nat
  picksN =
    use Nat +
    pick n + 100

  usesM : Nat
  usesM =
    use Nat +
    m + 10

  usesN : Nat
  usesN =
    use Nat +
    n + 10
```

``` unison
> (usesN, usesM, picksN, picksM)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > (usesN, usesM, picksN, picksM)
          ⧩
          (12, 13, 102, 103)
```

## The old value under a new name

``` unison
timeout : Nat
timeout = 30

wait : Nat
wait = timeout + 1
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + timeout : Nat
  + wait    : Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

``` unison
timeout : Nat
timeout = 60

oldTimeout : Nat
oldTimeout = 30
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + oldTimeout : Nat
  ~ timeout : Nat

  + (added), ~ (modified)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  That's done. Nothing that code uses changed its type, so I'm
  saving the results without typechecking it again...

  Done.

scratch/main> view wait

  wait : Nat
  wait =
    use Nat +
    timeout + 1
```

## Constructors that trade places

Constructors of the same shape can trade places without changing the hash of their type.

``` unison
type Light = Red | Amber | Green

mayGo : Light -> Boolean
mayGo = cases
  Green -> true
  _ -> false

start : Light
start = Red
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type Light

  + mayGo : Light -> Boolean
  + start : Light

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

``` unison
type Light = Green | Amber | Red
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  That's done. Now I'm making sure everything typechecks...

  Everything typechecks, so I'm saving the results...

  Done.

scratch/main> view Light mayGo start

  type Light = Green | Amber | Red

  mayGo : Light -> Boolean
  mayGo = cases
    Green -> true
    _     -> false

  start : Light
  start = Red
```

## A constructor that becomes a function

A pattern can't use a function, so this is a case where the name isn't followed: the dependents keep the constructor,
under its new name.

``` unison
type Percent = Percent Nat

half : Percent
half = Percent 50

toNat : Percent -> Nat
toNat = cases Percent n -> n
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type Percent

  + half  : Percent
  + toNat : Percent -> Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

``` unison
type Percent = internal.Percent Nat

Percent.Percent : Nat -> Percent
Percent.Percent n = internal.Percent (if n > 100 then 100 else n)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  ~ Percent.Percent : Nat -> Percent

  (and 1 unchanged type)

  ~ (modified)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  That's done. Now I'm making sure everything typechecks...

  Everything typechecks, so I'm saving the results...

  Done.

scratch/main> view half toNat

  half : Percent
  half = internal.Percent 50

  toNat : Percent -> Nat
  toNat = cases internal.Percent n -> n
```

## Types that trade definitions

The new `Meters` has the hash that `Label` had, and the other way around.

``` unison
structural type Meters = Meters Nat
structural type Label = Label Text

isMeters : Meters -> Boolean
isMeters = cases Meters _ -> true

isLabel : Label -> Boolean
isLabel = cases Label _ -> true

sameMeters : Meters -> Meters
sameMeters x = x

sameLabel : Label -> Label
sameLabel x = x
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural type Label
  + structural type Meters

  + isLabel    : Label -> Boolean
  + isMeters   : Meters -> Boolean
  + sameLabel  : Label -> Label
  + sameMeters : Meters -> Meters

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

``` unison
structural type Meters = Meters Text
structural type Label = Label Nat
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  ~ structural type Label
  ~ structural type Meters

  ~ (modified)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  That's done. Some of that code uses a type that changed, so
  I'm typechecking those parts again...

  Everything typechecks, so I'm saving the results...

  Done.

scratch/main> view isMeters isLabel sameMeters sameLabel

  isLabel : Label -> Boolean
  isLabel = cases Label _ -> true

  isMeters : Meters -> Boolean
  isMeters = cases Meters _ -> true

  sameLabel : Label -> Label
  sameLabel x = x

  sameMeters : Meters -> Meters
  sameMeters x = x
```

The definitions typecheck as they are shown.

``` unison
isMeters : Meters -> Boolean
isMeters = cases Meters _ -> true

isLabel : Label -> Boolean
isLabel = cases Label _ -> true

sameMeters : Meters -> Meters
sameMeters x = x

sameLabel : Label -> Label
sameLabel x = x
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.
```

## A type that becomes equal to another one

`Radius` and `Diameter` end up with the same hash, and each keeps its own constructor.

``` unison
structural type Radius = Radius Int Int
structural type Diameter = Diameter Int

diameters : [Diameter] -> Nat
diameters ds = List.size ds
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural type Diameter
  + structural type Radius

  + diameters : [Diameter] -> Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

``` unison
structural type Radius = Radius Int Int
structural type Diameter = Diameter Int Int
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  ~ structural type Diameter

  (and 1 unchanged type)

  ~ (modified)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  That's done. None of that code looks inside the types that
  changed, so I'm saving the results without typechecking it
  again...

  Done.

scratch/main> ls Diameter

  1. Diameter (Int -> Int -> Diameter)
```

## A definition that's also in `lib`

A library can't be updated, so a dependent of a definition that has the same hash as one in a library follows the one
that was updated.

``` unison
greeting.helper : Nat -> Nat
greeting.helper n = n + 1

my.own.greeting.helper : Nat -> Nat
my.own.greeting.helper n = n + 1

greet : Nat
greet = my.own.greeting.helper 1
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + greet                  : Nat
  + greeting.helper        : Nat -> Nat
  + my.own.greeting.helper : Nat -> Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> move greeting lib.greeting

  Done.
```

``` unison
my.own.greeting.helper : Nat -> Nat
my.own.greeting.helper n = n + 2
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  ~ my.own.greeting.helper : Nat -> Nat
      (was also named lib.greeting.helper)

  ~ (modified)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  That's done. Nothing that code uses changed its type, so I'm
  saving the results without typechecking it again...

  Done.

scratch/main> view greet

  greet : Nat
  greet = own.greeting.helper 1
```
