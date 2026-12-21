# Run a quote directly, no codebase write

`Meta.run` checks and evaluates syntax and returns the result as syntax.
The prepared code stays in the runtime. No temporary link can escape to
a namespace command.

```ucm :hide
scratch/main> builtins.mergeio
```

Give the codebase an unrelated definition named `y` before parsing the
generator. The inner quote should still use the outer lambda's argument.

```unison
y = 3
```

```ucm
scratch/main> add
```

Re-run the staged-power example without `Meta.store`. Builds the
quoted AST of `\y -> y^7`, runs it on `2`, gets `128`.

```unison
power : Nat -> meta.Term meta.TermF -> meta.Term meta.TermF
power n x =
  if n == 0 then
    [| 1 |]
  else if (Nat.mod n 2) == 0 then
    let
      half = power ((Nat./) n 2) x
      [| ${half} Nat.* ${half} |]
  else
    [| ${x} Nat.* ${power (Nat.drop n 1) x} |]

power7 : meta.Term meta.TermF
power7 = [| y -> ${power 7 [| y |]} |]

runDirect : '{IO} Either Text Nat
runDirect _ = match Meta.run [| ${power7} 2 |] with
  Left e -> Left e
  Right (meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitNat n)))) -> Right n
  Right _ -> Left "Expected a Nat literal"
```

```ucm
scratch/main> add
scratch/main> run runDirect
```

That's a complete build-and-evaluate cycle with no `Meta.store` call
and no new hash committed to the codebase. The quote lives only as a
runtime value, useful when the result is throwaway (a JIT-style code
generator, a one-shot rewrite check, a REPL evaluator).

| Operation | Result |
|-----------|--------|
| `Meta.typecheck mt` | Check the term and return its type as syntax. |
| `Meta.run mt` | Check and evaluate the term, returning syntax. |
| `Meta.store mt` | Persist the typed definition and return a `Link.Term`. |
| `Meta.eval link` | Evaluate a cached link and return syntax. |

A checked type cannot be aliased as if it were a stored definition.

```unison :error
aliasTemporary : '{IO} ()
aliasTemporary _ = match Meta.typecheck [| 127 Nat.+ 31 |] with
  Left _ -> ()
  Right checked -> Meta.aliasTerm checked "temporary"
```

A failed check returns `Left` without evaluating anything.

```unison
rejectBadApplication : '{IO} Boolean
rejectBadApplication _ = match Meta.run [| 1 2 |] with
  Left _ -> true
  Right _ -> false
```

```ucm
scratch/main> run rejectBadApplication
```

A helper can introduce its own `x` without capturing the `x` supplied
by its caller. The generated function returns its first argument.

```unison
wrap : meta.Term meta.TermF -> meta.Term meta.TermF
wrap z = [| x -> ${z} |]

firstArgument = [| x -> ${wrap [| x |]} |]

testCapture : '{IO} Either Text (meta.Term meta.TermF)
testCapture _ = Meta.run [| ${firstArgument} 7 9 |]
```

```ucm
scratch/main> run testCapture
```

Nesting two invocations of one template can make a reference ambiguous.
An error is safer than silently choosing the second argument.

```unison
gen : (meta.Term meta.TermF -> meta.Term meta.TermF) -> meta.Term meta.TermF
gen k = [| x -> ${k [| x |]} |]

pickFirst = gen (z -> gen (_ -> z))
checkFirst : '{IO} Either Text (meta.Term meta.TermF)
checkFirst _ = Meta.run [| ${pickFirst} 7 9 |]

shadow : '{IO} Either Text (meta.Term meta.TermF)
shadow _ = Meta.run [| (x -> x -> x -> x -> x) 1 2 3 4 |]
```

```ucm
scratch/main> run checkFirst
scratch/main> run shadow
```
