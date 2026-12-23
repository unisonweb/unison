# Staged power: the canonical Oleg example (literal-mtl migration of `meta-quote-power.md`)

Oleg Kiselyov's classic MetaOCaml staged power function:

``` ocaml
let rec power n x =
  if n = 0 then .<1>.
  else if n mod 2 = 0 then .<square .~(power (n/2) x)>.
  else .<.~x * .~(power (n-1) x)>.
```

<https://okmij.org/ftp/meta-programming/tutorial/power.ml>

`power n x` is a Unison-level function that runs at quote-construction
time. Given a literal `n` and a quoted expression `x : meta.Term meta.TermF`,
it produces the quoted AST of `x^n`, unrolling the multiplications and
exploiting `square` when `n` is even — same shape, transcribed to Unison
quasiquote.

``` ucm :hide
scratch/main> builtins.mergeio
```

The staged power function. Each `$unison{{ ... }}` builds an AST
node; each `{{ ... }}` antiquotes the recursive result. The even-`n`
branch uses the standard squaring trick by binding `r = x^(n/2)` once
and squaring the resulting value at runtime, instead of unrolling two
recursive calls.

``` unison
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
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + power : Nat -> meta.Term TermF -> meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view power

  power : Nat -> meta.Term TermF -> meta.Term TermF
  power n x =
    use Nat /
    use TermF App Ref
    use meta.Term Term
    if n == 0 then Term (Set Tip) (Tm (TermF.Lit (LitNat 1)))
    else
      if Nat.mod n 2 == 0 then
        half = power (n / 2) x
        Term
          (Set Tip)
          (Tm
            (App
              (Term
                (Set Tip)
                (Tm
                  (App
                    (Term
                      (Set Tip)
                      (Tm (Ref (ReferenceBuiltin "Nat.*"))))
                    half)))
              half))
      else
        Term
          (Set Tip)
          (Tm
            (App
              (Term
                (Set Tip)
                (Tm
                  (App
                    (Term
                      (Set Tip)
                      (Tm (Ref (ReferenceBuiltin "Nat.*"))))
                    x)))
              (power (Nat.drop n 1) x)))
```

Unlike `meta.Builder` HOAS, a `$unison` template binder cannot be
referred to from a nested template: each template is desugared
independently, and plain identifiers denote template binders of that
template or codebase references (Q28). The generated-lambda argument
is therefore passed to `power` as an explicit `meta.ABT.Var` term:

``` unison
varTerm : Text -> meta.Term meta.TermF
varTerm nm =
  meta.Term.Term (Set.Set Map.Tip)
    (meta.ABT.Var (meta.Name.Name nm))

power7 : meta.Term meta.TermF
power7 = $unison{{ y -> {{power 7 (varTerm "y")}} }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + power7  : meta.Term TermF
  + varTerm : Text -> meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view power7

  power7 : meta.Term TermF
  power7 =
    use meta.Term Term
    Term
      (Set Tip)
      (Tm
        (Lam
          (Term
            (Set Tip) (Abs (Name "y") (power 7 (varTerm "y"))))))
```

Antiquote the argument into the application before compiling it.
Check the result of `2^7` by matching the evaluated syntax.

``` unison
natTerm : Nat -> meta.Term meta.TermF
natTerm n =
  meta.Term.Term (Set.Set Map.Tip)
    (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitNat n)))

runAt : Nat ->{IO} Either Text Nat
runAt x =
  arg = natTerm x
  match Meta.store $unison{{ {{power7}} {{arg}} }} with
    Left e -> Left e
    Right link -> match Meta.eval link with
      Left e -> Left e
      Right (meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitNat n)))) -> Right n
      Right _ -> Left "Expected a Nat literal"

runPower7 : '{IO} Either Text Nat
runPower7 _ = runAt 2
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + natTerm   : Nat -> meta.Term TermF
  + runAt     : Nat ->{IO} Either Text Nat
  + runPower7 : '{IO} Either Text Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

``` ucm
scratch/main> run runPower7

  Right 128
```

Cross-check against a naïve runtime `power'`:

``` unison
power' : Nat -> Nat -> Nat
power' n x =
  if n == 0 then 1
  else x Nat.* power' (Nat.drop n 1) x

agrees : '{IO} Boolean
agrees _ =
  runAt 2 == Right (power' 7 2)
    && runAt 3 == Right (power' 7 3)
    && runAt 10 == Right (power' 7 10)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + agrees : '{IO} Boolean
  + power' : Nat -> Nat -> Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run agrees

  true
```
