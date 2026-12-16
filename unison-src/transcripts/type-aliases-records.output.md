# Type aliases for structural records

``` ucm :hide
> builtins.mergeio
```

Record patterns and projections must inspect an alias's underlying record.

``` unison
type alias Point = { x: Nat, y: Nat }

point : Point
point = { x: 20, y: 22 }

sumPoint : Point -> Nat
sumPoint = cases
  { x: x, y: y } -> x + y

getX : Point -> Nat
getX p = p@x

> sumPoint point
> getX point
> point@y.set 23
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type alias Point = {x: Nat, y: Nat}

  + getX     : Point -> Nat
  + point    : Point
  + sumPoint : Point -> Nat

  Run `update` to apply these changes to your codebase.

    13 | > sumPoint point
           ⧩
           42

    14 | > getX point
           ⧩
           20

    15 | > point@y.set 23
           ⧩
           {x: 20, y: 23}
```

``` ucm
> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

> view Point

  type alias Point = {x: Nat, y: Nat}

> view sumPoint

  sumPoint : Point -> Nat
  sumPoint = cases {x: x, y: y} -> x Nat.+ y
```

The same operations must work through stored aliases and nested fields.

``` unison
type alias Wrapped = { point: Point }
wrapped : Wrapped
wrapped = { point: point }

> sumPoint { x: 1, y: 2 }
> wrapped@point@x
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type alias Wrapped = {point: Point}

  + wrapped : Wrapped

  Run `update` to apply these changes to your codebase.

    5 | > sumPoint { x: 1, y: 2 }
          ⧩
          3

    6 | > wrapped@point@x
          ⧩
          20
```

Polymorphic fields need contextual checking after expanding the alias.

``` unison
type alias Poly = { identity: forall a. a -> a }

poly : Poly
poly = { identity: x -> x }

> (poly@identity 42, poly@identity "text")
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type alias Poly = {identity: a -> a}

  + poly : Poly

  Run `update` to apply these changes to your codebase.

    6 | > (poly@identity 42, poly@identity "text")
          ⧩
          (42, "text")
```

A missing field must still be rejected.

``` unison :error
missing : Point -> Nat
missing p = p@z
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  This record has no field called z here:

      2 | missing p = p@z


  It has type:
    {x: Nat, y: Nat | _rest4}
```

Stored function signatures retain their aliases and accept the same extra fields
as their expanded record types.

``` unison
> getX {x: 1, y: 2, extra: 3}
> sumPoint {x: 1, y: 2, extra: 3}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > getX {x: 1, y: 2, extra: 3}
          ⧩
          1

    2 | > sumPoint {x: 1, y: 2, extra: 3}
          ⧩
          3
```

An input record that also appears as the result remains exact.

``` unison :error
identityPoint : Point -> Point
identityPoint p = p
> identityPoint {x: 1, y: 2, extra: 3}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  I didn't expect this record:

      3 | > identityPoint {x: 1, y: 2, extra: 3}


  to have the field
    extra: Nat

  because it should have the type:
    
    {x: Nat, y: Nat}
    

  derived from here:

```

Higher-order parameters keep their enclosing polarity.

``` unison :error
useGetter : (Point -> Nat) -> Nat
useGetter get = get {x: 1, y: 2, extra: 3}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  I didn't expect this record:

      2 | useGetter get = get {x: 1, y: 2, extra: 3}


  to have the field
    extra: Nat

  because it should have the type:
    
    {x: Nat, y: Nat}
    

  derived from here:

```
