# Run a quote directly, no codebase write

`meta.Builder.run` checks and evaluates syntax and returns the result as syntax.
The prepared code stays in the runtime. No temporary link can escape to
a namespace command.

``` ucm :hide
scratch/main> builtins.mergeio
```

Give the codebase an unrelated definition named `y` before parsing the
generator. The inner quote should still use the outer lambda's argument.

``` unison
y = 3
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + y : Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

Re-run the staged-power example without `meta.Builder.store`. Builds the
quoted AST of `\y -> y^7`, runs it on `2`, gets `128`.

``` unison
power : Nat -> meta.Builder -> meta.Builder
power n x =
  if n == 0 then
    [| 1 |]
  else if (Nat.mod n 2) == 0 then
    let
      half = power ((Nat./) n 2) x
      [| ${half} Nat.* ${half} |]
  else
    [| ${x} Nat.* ${power (Nat.drop n 1) x} |]

power7 : meta.Builder
power7 = [| y -> ${power 7 [| y |]} |]

runDirect : '{IO} Either Text Nat
runDirect _ = match meta.Builder.run [| ${power7} 2 |] with
  Left e -> Left e
  Right (meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitNat n)))) -> Right n
  Right _ -> Left "Expected a Nat literal"
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + power     : Nat -> Builder -> Builder
  + power7    : Builder
  + runDirect : '{IO} Either Text Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run runDirect

  Right 128
```

That's a complete build-and-evaluate cycle with no `meta.Builder.store` call
and no new hash committed to the codebase. The quote lives only as a
runtime value, useful when the result is throwaway (a JIT-style code
generator, a one-shot rewrite check, a REPL evaluator).

| Operation | Result |
|-----------|--------|
| `meta.Builder.typecheck mt` | Check the term and return its type as syntax. |
| `meta.Builder.run mt` | Check and evaluate the term, returning syntax. |
| `meta.Builder.store mt` | Persist the typed definition and return a `Link.Term`. |
| `Meta.eval link` | Evaluate a cached link and return syntax. |

A checked type cannot be aliased as if it were a stored definition.

``` unison :error
aliasTemporary : '{IO} ()
aliasTemporary _ = match meta.Builder.typecheck [| 127 Nat.+ 31 |] with
  Left _ -> ()
  Right checked -> Meta.aliasTerm checked "temporary"
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  The 1st argument to `aliasTerm`

            has type:  meta.Term TypeF
      but I expected:  Link.Term

      4 |   Right checked -> Meta.aliasTerm checked "temporary"
```

A failed check returns `Left` without evaluating anything.

``` unison
rejectBadApplication : '{IO} Boolean
rejectBadApplication _ = match meta.Builder.run [| 1 2 |] with
  Left _ -> true
  Right _ -> false
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + rejectBadApplication : '{IO} Boolean

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run rejectBadApplication

  true
```

A helper can introduce its own `x` without capturing the `x` supplied
by its caller. The generated function returns its first argument.

``` unison
wrap : meta.Builder -> meta.Builder
wrap z = [| x -> ${z} |]

firstArgument = [| x -> ${wrap [| x |]} |]

testCapture : '{IO} Either Text (meta.Term meta.TermF)
testCapture _ = meta.Builder.run [| ${firstArgument} 7 9 |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + firstArgument : Builder
  + testCapture   : '{IO} Either Text (meta.Term TermF)
  + wrap          : Builder -> Builder

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run testCapture

  Right
    (meta.Term.Term
      (Set (#apmvhl40hl [])) (Tm (TermF.Lit (LitNat 7))))
```

Each call to the same template binds its own variable. Applying the
result to `7` and `9` distinguishes the two possible references.

``` unison
gen : (meta.Builder -> meta.Builder) -> meta.Builder
gen k = [| x -> ${k [| x |]} |]

pickFirst = gen (z -> gen (_ -> z))
pickSecond = gen (_ -> gen (z -> z))

checkSecond : '{IO} Either Text (meta.Term meta.TermF)
checkSecond _ = meta.Builder.run [| ${pickSecond} 7 9 |]

checkFirst : '{IO} Either Text (meta.Term meta.TermF)
checkFirst _ = meta.Builder.run [| ${pickFirst} 7 9 |]

shadow : '{IO} Either Text (meta.Term meta.TermF)
shadow _ = meta.Builder.run [| (x -> x -> x -> x -> x) 1 2 3 4 |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + checkFirst  : '{IO} Either Text (meta.Term TermF)
  + checkSecond : '{IO} Either Text (meta.Term TermF)
  + gen         : (Builder -> Builder) -> Builder
  + pickFirst   : Builder
  + pickSecond  : Builder
  + shadow      : '{IO} Either Text (meta.Term TermF)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view gen

  gen : (Builder -> Builder) -> Builder
  gen k = [| x -> ${k [| x |]} |]

scratch/main> run checkFirst

  Right
    (meta.Term.Term
      (Set (#apmvhl40hl [])) (Tm (TermF.Lit (LitNat 7))))

scratch/main> run checkSecond

  Right
    (meta.Term.Term
      (Set (#apmvhl40hl [])) (Tm (TermF.Lit (LitNat 9))))

scratch/main> run shadow

  Right
    (meta.Term.Term
      (Set (#apmvhl40hl [])) (Tm (TermF.Lit (LitNat 4))))
```

## Scope and reification

An open variable cannot escape into a separate reification, even if
both builders introduce an `x` at the same depth. The inner attempt
must return `Left`. The enclosing generator can still use its argument.

``` unison
probe x = match meta.Builder.toTerm (gen (_ -> x)) with
  Left _ -> x
  Right _ -> [| 0 |]

scopeCheck : '{IO} Either Text (meta.Term meta.TermF)
scopeCheck _ = meta.Builder.run [| ${gen probe} 17 |]

roundTripCode : '{IO} Either Text (meta.Term meta.TermF)
roundTripCode _ = match meta.Builder.toTerm pickFirst with
  Left e -> Left e
  Right t -> match meta.Builder.fromTerm t with
    Left e -> Left e
    Right code -> meta.Builder.run [| ${code} 7 9 |]

hostShadow : meta.Builder -> meta.Builder
hostShadow x = [| x -> ${x} |]

checkHost : '{IO} Either Text (meta.Term meta.TermF)
checkHost _ = meta.Builder.run [| ${hostShadow [| 11 |]} 12 |]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + checkHost     : '{IO} Either Text (meta.Term TermF)
  + hostShadow    : Builder -> Builder
  + probe         : Builder -> Builder
  + roundTripCode : '{IO} Either Text (meta.Term TermF)
  + scopeCheck    : '{IO} Either Text (meta.Term TermF)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run scopeCheck

  Right
    (meta.Term.Term
      (Set (#apmvhl40hl [])) (Tm (TermF.Lit (LitNat 17))))

scratch/main> run roundTripCode

  Right
    (meta.Term.Term
      (Set (#apmvhl40hl [])) (Tm (TermF.Lit (LitNat 7))))

scratch/main> run checkHost

  Right
    (meta.Term.Term
      (Set (#apmvhl40hl [])) (Tm (TermF.Lit (LitNat 11))))
```

A hand-built open term claims it has no free variables. The conversion
checks the actual tree before admitting it as a splice.

``` unison
rejectOpen : 'Boolean
rejectOpen _ =
  t = meta.Term.Term (Set.Set Map.Tip) (meta.ABT.Var (meta.Name.Name "x"))
  match meta.Builder.fromTerm t with
    Left _ -> true
    Right _ -> false
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + rejectOpen : 'Boolean

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run rejectOpen

  true
```

An abstraction belongs under a lambda. A malformed tree that uses a
literal in that position is closed but must still fail validation.

``` unison
rejectMalformed : 'Boolean
rejectMalformed _ =
  raw tf = meta.Term.Term (Set.Set Map.Tip) (meta.ABT.Tm tf)
  bad = raw (meta.TermF.Lam (raw (meta.TermF.Lit (meta.Literal.LitNat 3))))
  match meta.Builder.fromTerm bad with
    Left _ -> true
    Right _ -> false
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + rejectMalformed : 'Boolean

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run rejectMalformed

  true
```

A quote and the equivalent hand-written builder reify to the same
syntax. Storing either must produce the same content address.

``` unison
sameCode : '{IO} Boolean
sameCode _ =
  manual = meta.Builder.lam (x -> meta.Builder.lam (_ -> x))
  a = meta.Builder.store manual
  b = meta.Builder.store pickFirst
  match (a, b) with
    (Right r, Right s) -> r == s && meta.Builder.toTerm manual == meta.Builder.toTerm pickFirst
    _ -> false
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + sameCode : '{IO} Boolean

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run sameCode

  true
```

## Public constructors

The constructors are ordinary Unison definitions. A newly created key
does not refer to the enclosing binder. A `Closed` node must also be
checked before it is placed under a binder with the same name.

``` unison
rejectForeignKey : 'Boolean
rejectForeignKey _ = Scope.run do
  unrelated = Scope.ref ()
  key = meta.Builder.Key.Key (k -> k unrelated)
  match meta.Builder.toTerm (gen (_ -> meta.Builder.Var key)) with
    Left _ -> true
    Right _ -> false

rejectForgedClosed : 'Boolean
rejectForgedClosed _ =
  open = meta.Term.Term (Set.Set Map.Tip) (meta.ABT.Var (meta.Name.Name "x"))
  match meta.Builder.toTerm (gen (_ -> meta.Builder.Closed open)) with
    Left _ -> true
    Right _ -> false
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + rejectForeignKey   : 'Boolean
  + rejectForgedClosed : 'Boolean

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run rejectForeignKey

  true

scratch/main> run rejectForgedClosed

  true
```

Pattern and local binders also keep their meaning through splices.
The guard and body share the pattern binding, and the outer variable
survives the nested generator.

``` unison
patternGen k = [| match Some 5 with
  Some x | Nat.gt x 0 -> ${k [| x |]}
  _ -> 0 |]

letGen k = [| let
  x = 6
  ${k [| x |]} |]

patternResult : '{IO} Either Text (meta.Term meta.TermF)
patternResult _ = meta.Builder.run (patternGen (x -> letGen (_ -> x)))

letResult : '{IO} Either Text (meta.Term meta.TermF)
letResult _ = meta.Builder.run (letGen (x -> patternGen (_ -> x)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + letGen        : (Builder -> Builder) -> Builder
  + letResult     : '{IO} Either Text (meta.Term TermF)
  + patternGen    : (Builder -> Builder) -> Builder
  + patternResult : '{IO} Either Text (meta.Term TermF)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run patternResult

  Right
    (meta.Term.Term
      (Set (#apmvhl40hl [])) (Tm (TermF.Lit (LitNat 5))))

scratch/main> run letResult

  Right
    (meta.Term.Term
      (Set (#apmvhl40hl [])) (Tm (TermF.Lit (LitNat 6))))
```
