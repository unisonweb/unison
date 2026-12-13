# Type aliases for structural records

```ucm:hide
> builtins.mergeio
```

Record patterns and projections must inspect an alias's underlying record.

```unison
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

```ucm
> add
> view Point
> view sumPoint
```

The same operations must work through stored aliases and nested fields.

```unison
type alias Wrapped = { point: Point }
wrapped : Wrapped
wrapped = { point: point }

> sumPoint { x: 1, y: 2 }
> wrapped@point@x
```

Polymorphic fields need contextual checking after expanding the alias.

```unison
type alias Poly = { identity: forall a. a -> a }

poly : Poly
poly = { identity: x -> x }

> (poly@identity 42, poly@identity "text")
```

A missing field must still be rejected.

```unison:error
missing : Point -> Nat
missing p = p@z
```
