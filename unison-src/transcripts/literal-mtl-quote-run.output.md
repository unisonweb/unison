# Run a `$unison` term directly, no codebase write

(literal-mtl migration of `meta-quote-run.md`)

`Meta.run` checks and evaluates syntax and returns the result as
syntax. The prepared code stays in the runtime. No temporary link
can escape to a namespace command.

Unlike `meta.Builder`, `$unison` templates have no HOAS keys:
binders are `meta.ABT.Abs`/`meta.ABT.Var` name pairs, so a generator
that must refer to an enclosing template binder passes an explicit
variable term, and nested generators must use distinct binder names
per level. Transfers of open variable terms fail at typecheck time
instead, as shown below.

``` ucm :hide
scratch/main> builtins.mergeio
```

Give the codebase an unrelated definition named `y` before parsing
the generator. The explicit variable term for the generated lambda
argument should still denote that argument, not the codebase `y`.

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

Re-run the staged-power example without `Meta.store`. Builds the
quoted AST of `\y -> y^7`, runs it on `2`, gets `128`.

``` unison
varTerm : Text -> meta.Term meta.TermF
varTerm nm =
  meta.Term.Term (Set.Set Map.Tip)
    (meta.ABT.Var (meta.Name.Name nm))

power : Nat -> meta.Term meta.TermF -> meta.Term meta.TermF
power n x =
  if n == 0 then
    $unison{{ 1 }}
  else if (Nat.mod n 2) == 0 then
    let
      half = power ((Nat./) n 2) x
      $unison{{ {{half}} Nat.* {{half}} }}
  else
    $unison{{ {{x}} Nat.* {{power (Nat.drop n 1) x}} }}

power7 : meta.Term meta.TermF
power7 = $unison{{ y -> {{power 7 (varTerm "y")}} }}

runDirect : '{IO} Either Text Nat
runDirect _ = match Meta.run $unison{{ {{power7}} 2 }} with
  Left e -> Left e
  Right (meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitNat n)))) -> Right n
  Right _ -> Left "Expected a Nat literal"
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + power     : Nat -> meta.Term TermF -> meta.Term TermF
  + power7    : meta.Term TermF
  + runDirect : '{IO} Either Text Nat
  + varTerm   : Text -> meta.Term TermF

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

That's a complete build-and-evaluate cycle with no `Meta.store` call
and no new hash committed to the codebase. The term lives only as a
runtime value, useful when the result is throwaway (a JIT-style code
generator, a one-shot rewrite check, a REPL evaluator).

| Operation | Result |
|-----------|--------|
| `Meta.typecheck mt` | Check the term and return its type as syntax. |
| `Meta.run mt` | Check and evaluate the term, returning syntax. |
| `Meta.store mt` | Persist the typed definition and return a `Link.Term`. |
| `Meta.eval link` | Evaluate a cached link and return syntax. |

A checked type cannot be aliased as if it were a stored definition.

``` unison :error
aliasTemporary : '{IO} ()
aliasTemporary _ = match Meta.typecheck $unison{{ 127 Nat.+ 31 }} with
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
rejectBadApplication _ = match Meta.run $unison{{ 1 2 }} with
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
wrap : meta.Term meta.TermF -> meta.Term meta.TermF
wrap z = $unison{{ x -> {{z}} }}

firstArgument = $unison{{ x -> {{wrap (varTerm "x")}} }}

testCapture : '{IO} Either Text (meta.Term meta.TermF)
testCapture _ = Meta.run $unison{{ {{firstArgument}} 7 9 }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + firstArgument : meta.Term TermF
  + testCapture   : '{IO} Either Text (meta.Term TermF)
  + wrap          : meta.Term TermF -> meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run testCapture

  Right
    (meta.Term.Term
      (Set (#apmvhl40hl [])) (Tm (TermF.Lit (LitNat 9))))
```

Each call to the same template binds its own variable. Applying the
result to `7` and `9` distinguishes the two possible references.
Under name-based binding, the two nesting levels must use distinct
binder names (`x` at the outer level, `y` at the inner level), hence
`genX` and `genY`.

``` unison
genX : (meta.Term meta.TermF -> meta.Term meta.TermF) -> meta.Term meta.TermF
genX k = $unison{{ x -> {{k (varTerm "x")}} }}

genY : (meta.Term meta.TermF -> meta.Term meta.TermF) -> meta.Term meta.TermF
genY k = $unison{{ y -> {{k (varTerm "y")}} }}

pickFirst = genX (x -> genY (_ -> x))
pickSecond = genX (_ -> genY (z -> z))

checkSecond : '{IO} Either Text (meta.Term meta.TermF)
checkSecond _ = Meta.run $unison{{ {{pickSecond}} 7 9 }}

checkFirst : '{IO} Either Text (meta.Term meta.TermF)
checkFirst _ = Meta.run $unison{{ {{pickFirst}} 7 9 }}

shadow : '{IO} Either Text (meta.Term meta.TermF)
shadow _ = Meta.run $unison{{ (x -> x -> x -> x -> x) 1 2 3 4 }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + checkFirst  : '{IO} Either Text (meta.Term TermF)
  + checkSecond : '{IO} Either Text (meta.Term TermF)
  + genX        : (meta.Term TermF ->{g} meta.Term TermF)
                  ->{g} meta.Term TermF
  + genY        : (meta.Term TermF ->{g} meta.Term TermF)
                  ->{g} meta.Term TermF
  + pickFirst   : meta.Term TermF
  + pickSecond  : meta.Term TermF
  + shadow      : '{IO} Either Text (meta.Term TermF)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view genX

  genX :
    (meta.Term TermF ->{g} meta.Term TermF)
    ->{g} meta.Term TermF
  genX k =
    use meta.Term Term
    Term
      (Set Tip)
      (Tm
        (Lam (Term (Set Tip) (Abs (Name "x") (k (varTerm "x"))))))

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

A variable term whose name has no enclosing binder cannot be
checked: `Meta.typecheck` rejects it with `Left` rather than
admitting it as a splice. There are no builder keys to forge or to
escape from a separate reification, because templates are closed
constructions and nested templates cannot refer to outer binders.

``` unison
rejectOpen : '{IO} Boolean
rejectOpen _ =
  match Meta.typecheck (varTerm "x") with
    Left _ -> true
    Right _ -> false

hostShadow : meta.Term meta.TermF -> meta.Term meta.TermF
hostShadow t = $unison{{ x -> {{t}} }}

checkHost : '{IO} Either Text (meta.Term meta.TermF)
checkHost _ = Meta.run $unison{{ {{hostShadow $unison{{ 11 }}}} 12 }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + checkHost  : '{IO} Either Text (meta.Term TermF)
  + hostShadow : meta.Term TermF -> meta.Term TermF
  + rejectOpen : '{IO} Boolean

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run rejectOpen

  true

scratch/main> run checkHost

  Right
    (meta.Term.Term
      (Set (#apmvhl40hl [])) (Tm (TermF.Lit (LitNat 11))))
```

An abstraction belongs under a lambda. A malformed tree that uses a
literal in that position is closed but must still fail validation.
Under `meta.Builder` this was `meta.Builder.fromTerm` rejecting the
shape; here the equivalent check is `Meta.typecheck`:

``` unison
rejectMalformed : '{IO} Boolean
rejectMalformed _ =
  raw tf = meta.Term.Term (Set.Set Map.Tip) (meta.ABT.Tm tf)
  bad = raw (meta.TermF.Lam (raw (meta.TermF.Lit (meta.Literal.LitNat 3))))
  match Meta.typecheck bad with
    Left _ -> true
    Right _ -> false
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + rejectMalformed : '{IO} Boolean

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run rejectMalformed

  true
```

A quote and the equivalent hand-written term are the same syntax.
Storing either must produce the same content address.

``` unison
sameCode : '{IO} Boolean
sameCode _ =
  manual =
    meta.Term.Term (Set.Set Map.Tip)
      (meta.ABT.Tm
        (meta.TermF.Lam
          (meta.Term.Term (Set.Set Map.Tip)
            (meta.ABT.Abs (meta.Name.Name "x")
              (meta.Term.Term (Set.Set Map.Tip)
                (meta.ABT.Tm
                  (meta.TermF.Lam
                    (meta.Term.Term (Set.Set Map.Tip)
                      (meta.ABT.Abs (meta.Name.Name "y") (varTerm "x"))))))))))
  a = Meta.store manual
  b = Meta.store pickFirst
  match (a, b) with
    (Right r, Right s) -> r == s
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

## Foreign variables

The constructors are ordinary Unison definitions. A variable term
with a name bound by no enclosing template binder is foreign to
every scope; placing it under a generated binder does not capture
it, and checking fails:

``` unison
rejectForeign : '{IO} Boolean
rejectForeign _ =
  match Meta.typecheck (genX (_ -> varTerm "zzz")) with
    Left _ -> true
    Right _ -> false
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + rejectForeign : '{IO} Boolean

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run rejectForeign

  true
```

Pattern and local binders also keep their meaning through
antiquotations, provided each nesting level uses a distinct binder
name. The guard and body share the pattern binding, and the outer
variable survives the nested generator.

``` unison
patternGen k = $unison{{ match Some 5 with
  Some x | Nat.gt x 0 -> {{k (varTerm "x")}}
  _ -> 0 }}

letGen k = $unison{{ let
  y = 6
  {{k (varTerm "y")}} }}

patternResult : '{IO} Either Text (meta.Term meta.TermF)
patternResult _ = Meta.run (patternGen (x -> letGen (_ -> x)))

letResult : '{IO} Either Text (meta.Term meta.TermF)
letResult _ = Meta.run (letGen (x -> patternGen (_ -> x)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + letGen        : (meta.Term TermF ->{g} meta.Term TermF)
                    ->{g} meta.Term TermF
  + letResult     : '{IO} Either Text (meta.Term TermF)
  + patternGen    : (meta.Term TermF ->{g} meta.Term TermF)
                    ->{g} meta.Term TermF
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
