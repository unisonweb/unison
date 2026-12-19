# The region of a new array

A `MutablePrimitiveArray g a` can be read and written only where `g` is available. The
constructors fix `g`, as `IO.arrayOf` and `Scope.arrayOf` do: each comes in an `IO` version
and a `Scope` version, such as `MutablePrimitiveArray.Nats.IO.new` and
`MutablePrimitiveArray.Nats.Scope.new`. So do `thaw` and `unsafeThaw`, as
`MutablePrimitiveArray.IO.thaw` and `MutablePrimitiveArray.Scope.thaw`. A constructor free in
`g` would let the caller tie a new array to any ability, or to none.

``` ucm :hide
scratch/main> builtins.mergeio
```

Each has the type its region gives it, called directly or through a definition with a
signature.

``` unison
natsIO : Nat ->{IO} MutablePrimitiveArray {IO} Nat
natsIO = MutablePrimitiveArray.Nats.IO.new

natsIn : Nat ->{Scope s} MutablePrimitiveArray (Scope s) Nat
natsIn = MutablePrimitiveArray.Nats.Scope.new

thawIO : PrimitiveArray a ->{IO} MutablePrimitiveArray {IO} a
thawIO = MutablePrimitiveArray.IO.thaw

thawIn : PrimitiveArray a ->{Scope s} MutablePrimitiveArray (Scope s) a
thawIn = MutablePrimitiveArray.Scope.thaw

unsafeThawIO : PrimitiveArray a ->{IO} MutablePrimitiveArray {IO} a
unsafeThawIO = MutablePrimitiveArray.IO.unsafeThaw

unsafeThawIn : PrimitiveArray a ->{Scope s} MutablePrimitiveArray (Scope s) a
unsafeThawIn = MutablePrimitiveArray.Scope.unsafeThaw

sizes : (Nat ->{g} MutablePrimitiveArray g a) ->{g} (Nat, Nat)
sizes new = let
  a = new 3
  (MutablePrimitiveArray.size a, MutablePrimitiveArray.elementBits a)

inIO : '{IO, Exception} [(Nat, Nat)]
inIO = do
  use MutablePrimitiveArray
  [ sizes Floats.IO.new, sizes Floats.IO.new16, sizes Floats.IO.new32,
    sizes Ints.IO.new, sizes Ints.IO.new8, sizes Ints.IO.new16, sizes Ints.IO.new32,
    sizes Nats.IO.new, sizes Nats.IO.new8, sizes Nats.IO.new16, sizes Nats.IO.new32,
    sizes Bits.IO.new ]

inScope : '[(Nat, Nat)]
inScope = do
  Scope.run do
    use MutablePrimitiveArray
    [ sizes Floats.Scope.new, sizes Floats.Scope.new16, sizes Floats.Scope.new32,
      sizes Ints.Scope.new, sizes Ints.Scope.new8, sizes Ints.Scope.new16, sizes Ints.Scope.new32,
      sizes Nats.Scope.new, sizes Nats.Scope.new8, sizes Nats.Scope.new16, sizes Nats.Scope.new32,
      sizes Bits.Scope.new ]

writes : '{IO, Exception} (Nat, Nat, Nat)
writes = do
  a = natsIO 3
  MutablePrimitiveArray.write a 1 7
  copied = thawIO (PrimitiveArray.Nats.fromList [1, 2])
  shared = unsafeThawIO (PrimitiveArray.Nats.fromList [3, 4])
  ( MutablePrimitiveArray.read a 1,
    MutablePrimitiveArray.read copied 1,
    MutablePrimitiveArray.read shared 0 )

scoped : '{Exception} (Nat, Nat)
scoped = do
  Scope.run do
    a = natsIn 2
    MutablePrimitiveArray.write a 0 5
    b = thawIn (PrimitiveArray.Nats.fromList [8, 9])
    (MutablePrimitiveArray.read a 0, MutablePrimitiveArray.read b 1)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + inIO         : '{IO, Exception} [(Nat, Nat)]
  + inScope      : '[(Nat, Nat)]
  + natsIn       : Nat
                   ->{Scope s} MutablePrimitiveArray
                     (Scope s) Nat
  + natsIO       : Nat ->{IO} MutablePrimitiveArray {IO} Nat
  + scoped       : '{Exception} (Nat, Nat)
  + sizes        : (Nat ->{g} MutablePrimitiveArray g a)
                   ->{g} (Nat, Nat)
  + thawIn       : PrimitiveArray a
                   ->{Scope s} MutablePrimitiveArray (Scope s) a
  + thawIO       : PrimitiveArray a
                   ->{IO} MutablePrimitiveArray {IO} a
  + unsafeThawIn : PrimitiveArray a
                   ->{Scope s} MutablePrimitiveArray (Scope s) a
  + unsafeThawIO : PrimitiveArray a
                   ->{IO} MutablePrimitiveArray {IO} a
  + writes       : '{IO, Exception} (Nat, Nat, Nat)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run inIO

  [ (3, 64)
  , (3, 16)
  , (3, 32)
  , (3, 64)
  , (3, 8)
  , (3, 16)
  , (3, 32)
  , (3, 64)
  , (3, 8)
  , (3, 16)
  , (3, 32)
  , (3, 1)
  ]

scratch/main> run inScope

  [ (3, 64)
  , (3, 16)
  , (3, 32)
  , (3, 64)
  , (3, 8)
  , (3, 16)
  , (3, 32)
  , (3, 64)
  , (3, 8)
  , (3, 16)
  , (3, 32)
  , (3, 1)
  ]

scratch/main> run writes

  (7, 2, 3)

scratch/main> run scoped

  (5, 9)
```

A new array can't be given no region at all, so it can't be written from code without `IO`
or a `Scope`.

``` unison :error
noRegion : Nat -> MutablePrimitiveArray {} Nat
noRegion n = MutablePrimitiveArray.Nats.Scope.new n
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  I found an ability mismatch when checking the expression in red
      1 | noRegion : Nat -> MutablePrimitiveArray {} Nat
      2 | noRegion n = MutablePrimitiveArray.Nats.Scope.new n

  The check that

      MutablePrimitiveArray (Scope s6) Nat

  is a subtype of

      MutablePrimitiveArray {} Nat

  failed because

      {Scope s6}

  is not a subtype of

      {}

```

``` unison :error
noRegionIO : Nat ->{IO} MutablePrimitiveArray {} Nat
noRegionIO = MutablePrimitiveArray.Nats.IO.new
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  I found an ability mismatch when checking the expression in red
      1 | noRegionIO : Nat ->{IO} MutablePrimitiveArray {} Nat
      2 | noRegionIO = MutablePrimitiveArray.Nats.IO.new

  When trying to match

      Nat ->{IO} MutablePrimitiveArray {IO} Nat

  with

      Nat ->{IO} MutablePrimitiveArray {} Nat

  the left hand side contained extra abilities: {IO}

```
