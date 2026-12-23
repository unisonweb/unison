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

Stored function signatures retain their aliases and accept the same extra fields
as their expanded record types.

```unison
> getX {x: 1, y: 2, extra: 3}
> sumPoint {x: 1, y: 2, extra: 3}
```

An input record that also appears as the result remains exact.

```unison:error
identityPoint : Point -> Point
identityPoint p = p
> identityPoint {x: 1, y: 2, extra: 3}
```

Higher-order parameters keep their enclosing polarity.

```unison:error
useGetter : (Point -> Nat) -> Nat
useGetter get = get {x: 1, y: 2, extra: 3}
```
