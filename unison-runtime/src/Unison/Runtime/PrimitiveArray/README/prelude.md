# Prelude of the PrimitiveArray README

This transcript is run before [`../README.md`](../README.md) and [`../API.md`](../API.md), in
the same codebase. It puts the builtins under `lib.builtins`, loads the Loop operations
derived from them ([`library.u`](../../Loop/library.u), such as `Loop.map`), and defines these
helpers, which the examples use. None of them is a builtin.

| Helper | What it gives |
| --- | --- |
| `a \|> f` | `f a`, base's pipe operator. |
| `noFail` | Runs a computation, treating a failure (an index out of bounds) as a bug. |
| `try` | Runs a computation, giving `Left` and the failure's message if it raises, or `Right` and its result. |
| `elements` | The elements of a mutable array, as a list. |
| `withTempDirectory` | Runs a function on a new temporary directory, then removes the directory and everything in it. |

``` ucm :hide
scratch/main> builtins.mergeio lib.builtins

scratch/main> move lib.builtins.Nat.drop lib.builtins.Nat.-

scratch/main> load unison-runtime/src/Unison/Runtime/Loop/library.u

scratch/main> update
```

``` unison :hide
(|>) : a -> (a ->{g} b) ->{g} b
a |> f = f a

-- In these examples a failure (an index out of bounds) is a bug.
noFail : '{g, Exception} a ->{g} a
noFail f = handle f() with cases
  { a } -> a
  { Exception.raise e -> _ } -> bug e

-- The failure's message, or the result.
try : '{g, Exception} a ->{g} Either Text a
try f = handle f() with cases
  { a } -> Right a
  { Exception.raise e -> _ } -> match e with Failure _ message _ -> Left message

-- The elements of a mutable array, as a list.
elements : MutablePrimitiveArray g a ->{g} [a]
elements a = PrimitiveArray.toList (MutablePrimitiveArray.freeze a)

-- Runs f on a new temporary directory, then removes the directory and everything in it.
withTempDirectory : (Text ->{IO, Exception} a) ->{IO, Exception} a
withTempDirectory f =
  orRaise = cases
    Right a -> a
    Left e -> Exception.raise e
  dir = orRaise (IO.createTempDirectory.impl "primitive-array")
  result = handle f dir with cases
    { a } -> Right a
    { Exception.raise e -> _ } -> Left e
  orRaise (IO.removeDirectory.impl dir)
  orRaise result
```

``` ucm :hide
scratch/main> update
```
