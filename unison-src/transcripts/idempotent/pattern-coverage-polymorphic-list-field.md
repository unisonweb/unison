``` ucm :hide
scratch/main> builtins.merge lib.builtins
```

A record literal gave a field the type its value synthesizes to, so a
value whose type has a leading `forall` made a polymorphic field with no
signature asking for one: `b` in `{a: 0, b: []}` was `forall a. [a]`
(an empty list literal, an annotation, a record update and the last line
of a block all give such a type). Pattern-match coverage checking then
classified the field without looking under the `forall`, as a plain
constructor, while the constructor lookup, which looks under it, found a
list or a record. Matching on the record, as a getter does, crashed with
`impossible: constraint for sequence type not a list root` for a list,
`list type is not an application?` for a list pattern on the field, and
`impossible: posRecord called on something other than Vc'Record` for a
record. A field's inferred type is now a monotype, so none of these has a
polymorphic field.

``` unison
getter : Nat
getter = {a: 0, b: []}@a

nested : Nat
nested = match {a: 0, b: {c: []}} with {a: x} -> x

annotated : Nat
annotated = {a: 0, b: ([] : [a])}@a

updated : Nat
updated = ({a: 0, b: [1]}@b.set [])@a

block : Nat
block =
  {a: 0, b: (let
    x = 1
    [])}@a

polymorphicRecord : Nat
polymorphicRecord = {a: 0, b: ({c: []} : {c: [a]})}@a

complete : Nat
complete = match {a: 0, b: []} with
  {b: []} -> 0
  {b: _ +: _} -> 1

> getter
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + annotated         : Nat
  + block             : Nat
  + complete          : Nat
  + getter            : Nat
  + nested            : Nat
  + polymorphicRecord : Nat
  + updated           : Nat

  Run `update` to apply these changes to your codebase.

    27 | > getter
           ⧩
           0
```

A field is polymorphic only when a signature makes it so, as a type's
constructor does. A record literal checked against such a field type
checks each field against it, so the lambdas below are checked against
`forall a . a -> f a` and `forall a b . (a -> f b) -> f a -> f b`.
Coverage checking looks under the `forall` of such a field, so the list
patterns on `Holder`'s polymorphic field are checked, not a crash.

``` unison
type Monad f = Monad { pure : forall a . a -> f a, bind : forall a b . (a -> f b) -> f a -> f b }

List.flatMap : (a -> [b]) -> [a] -> [b]
List.flatMap f = cases
  [] -> []
  x +: rest -> f x List.++ List.flatMap f rest

listMonad : Monad List
listMonad = Monad { pure : a -> [a], bind : f as -> List.flatMap f as }

twice : Monad f -> f Nat
twice = cases Monad {pure: p, bind: b} -> b (x -> p (x Nat.+ 1)) (p 1)

type Holder = Holder { xs : forall a . [a] }

holder : Holder
holder = Holder { xs : [] }

holderSize : Holder -> Nat
holderSize = cases
  Holder {xs: []} -> 0
  Holder {xs: _ +: _} -> 1

> twice listMonad
> holderSize holder
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type Holder
  + type Monad f

  + holder       : Holder
  + holderSize   : Holder -> Nat
  + List.flatMap : (a ->{g} [b]) -> [a] ->{g} [b]
  + listMonad    : Monad List
  + twice        : Monad f -> f Nat

  Run `update` to apply these changes to your codebase.

    24 | > twice listMonad
           ⧩
           [2]

    25 | > holderSize holder
           ⧩
           0
```

A list pattern on the field is checked like any other list.

``` unison :error
incomplete : Nat
incomplete = match {a: 0, b: []} with
  {b: []} -> 0
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  Pattern match doesn't cover all possible cases:
        2 | incomplete = match {a: 0, b: []} with
        3 |   {b: []} -> 0
    

  Patterns not matched:
   * {a: _, b: _ +: _}
```

``` unison :error
redundant : Nat
redundant = match {a: 0, b: []} with
  {b: _} -> 0
  {b: []} -> 1
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  This case would be ignored because it's already covered by the preceding case(s):
        4 |   {b: []} -> 1
    
```
