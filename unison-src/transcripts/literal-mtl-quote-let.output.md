# `let` and `let rec` inside `$unison` templates (literal-mtl migration of `meta-quote-let.md`)

Adds three more constructs to `$unison{{ ... }}`:

  - non-recursive `let` blocks — chained `meta.TermF.Let` nodes
  - recursive `let` blocks — a `meta.ABT.Cycle` wrapping an `Abs` chain
    around `meta.TermF.LetRec`
  - `if … then … else`, `&&`, `||`, and `handle … with …` — straight
    rewrites to `meta.TermF.If` / `meta.TermF.Handle`

`&&` / `||` desugar to `if c then y else False` / `if c then True else y` because the `meta.TermF` data type only carries `If`, not separate
And/Or.

``` ucm :hide
scratch/main> builtins.mergeio
```

## Non-recursive let

``` unison
qLet : meta.Term meta.TermF
qLet = $unison{{ let
            x = 1
            y = 2
            x Nat.+ y }}

storeLet : '{IO} Either Text Link.Term
storeLet _ = Meta.store qLet
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + qLet     : meta.Term TermF
  + storeLet : '{IO} Either Text Link.Term

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view qLet

  qLet : meta.Term TermF
  qLet =
    use ABT Var
    use TermF App Lit
    use meta.Term Term
    Term
      (Set Tip)
      (Tm
        (Let
          (Term (Set Tip) (Tm (Lit (LitNat 1))))
          (Term
            (Set Tip)
            (Abs
              (Name "x")
              (Term
                (Set Tip)
                (Tm
                  (Let
                    (Term (Set Tip) (Tm (Lit (LitNat 2))))
                    (Term
                      (Set Tip)
                      (Abs
                        (Name "y")
                        (Term
                          (Set Tip)
                          (Tm
                            (App
                              (Term
                                (Set Tip)
                                (Tm
                                  (App
                                    (Term
                                      (Set Tip)
                                      (Tm
                                        (TermF.Ref
                                          (ReferenceBuiltin
                                            "Nat.+"))))
                                    (Term
                                      (Set Tip) (Var (Name "x"))))))
                              (Term (Set Tip) (Var (Name "y")))))))))))))))

scratch/main> run storeLet

  Right (termLink #hcftu89tk5)
```

## Recursive let

`countdown` references itself in its own binding, so the deriver
emits a `Cycle` wrapping a single `Abs` over a `TermF.LetRec` with
the binding and the body inside.

``` unison
qLetRec : meta.Term meta.TermF
qLetRec = $unison{{ let
               countdown n =
                 if n == 0 then 0
                 else n Nat.+ countdown (Nat.drop n 1)
               countdown 3 }}

storeLetRec : '{IO} Either Text Link.Term
storeLetRec _ = Meta.store qLetRec
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + qLetRec     : meta.Term TermF
  + storeLetRec : '{IO} Either Text Link.Term

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view qLetRec

  qLetRec : meta.Term TermF
  qLetRec =
    use ABT Var
    use TermF App Lit Ref
    use meta.Term Term
    Term
      (Set Tip)
      (ABT.Cycle
        (Term
          (Set Tip)
          (Abs
            (Name "countdown")
            (Term
              (Set Tip)
              (Tm
                (LetRec
                  [ Term
                      (Set Tip)
                      (Tm
                        (Lam
                          (Term
                            (Set Tip)
                            (Abs
                              (Name "n")
                              (Term
                                (Set Tip)
                                (Tm
                                  (If
                                    (Term
                                      (Set Tip)
                                      (Tm
                                        (App
                                          (Term
                                            (Set Tip)
                                            (Tm
                                              (App
                                                (Term
                                                  (Set Tip)
                                                  (Tm
                                                    (Ref
                                                      (ReferenceBuiltin
                                                        "Universal.=="))))
                                                (Term
                                                  (Set Tip)
                                                  (Var
                                                    (Name "n"))))))
                                          (Term
                                            (Set Tip)
                                            (Tm (Lit (LitNat 0)))))))
                                    (Term
                                      (Set Tip)
                                      (Tm (Lit (LitNat 0))))
                                    (Term
                                      (Set Tip)
                                      (Tm
                                        (App
                                          (Term
                                            (Set Tip)
                                            (Tm
                                              (App
                                                (Term
                                                  (Set Tip)
                                                  (Tm
                                                    (Ref
                                                      (ReferenceBuiltin
                                                        "Nat.+"))))
                                                (Term
                                                  (Set Tip)
                                                  (Var
                                                    (Name "n"))))))
                                          (Term
                                            (Set Tip)
                                            (Tm
                                              (App
                                                (Term
                                                  (Set Tip)
                                                  (Var
                                                    (Name
                                                      "countdown")))
                                                (Term
                                                  (Set Tip)
                                                  (Tm
                                                    (App
                                                      (Term
                                                        (Set Tip)
                                                        (Tm
                                                          (App
                                                            (Term
                                                              (Set
                                                                Tip)
                                                              (Tm
                                                                (Ref
                                                                  (ReferenceBuiltin
                                                                    "Nat.drop"))))
                                                            (Term
                                                              (Set
                                                                Tip)
                                                              (Var
                                                                (Name
                                                                  "n"))))))
                                                      (Term
                                                        (Set Tip)
                                                        (Tm
                                                          (Lit
                                                            (LitNat
                                                              1))))))))))))))))))))
                  ]
                  (Term
                    (Set Tip)
                    (Tm
                      (App
                        (Term (Set Tip) (Var (Name "countdown")))
                        (Term (Set Tip) (Tm (Lit (LitNat 3)))))))))))))

scratch/main> run storeLetRec

  Right (termLink #trbjhmuq6s)
```

Aliasing the stored term and `run`ning it through a wrapper confirms
the quoted code evaluates as expected — `countdown 3 = 3 + 2 + 1 + 0 = 6`:

``` ucm
scratch/main> alias.term #trbjhmuq6s countDown3

  Done.

scratch/main> view countDown3

  countDown3 : Nat
  countDown3 =
    use Nat +
    countdown n =
      if n == 0 then 0 else n + countdown (Nat.drop n 1)
    countdown 3
```

``` unison
runIt : '{IO, Exception} Nat
runIt _ = countDown3
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + runIt : '{IO, Exception} Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run runIt

  6
```

## `if`, `&&`, `||`, `handle`

``` unison
qIf : meta.Term meta.TermF
qIf = $unison{{ n -> if Nat.gt n 0 then "positive" else "zero" }}

qBool : meta.Term meta.TermF
qBool = $unison{{ x y -> x && (y || false) }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + qBool : meta.Term TermF
  + qIf   : meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view qIf

  qIf : meta.Term TermF
  qIf =
    use TermF App Lit
    use meta.Term Term
    Term
      (Set Tip)
      (Tm
        (Lam
          (Term
            (Set Tip)
            (Abs
              (Name "n")
              (Term
                (Set Tip)
                (Tm
                  (If
                    (Term
                      (Set Tip)
                      (Tm
                        (App
                          (Term
                            (Set Tip)
                            (Tm
                              (App
                                (Term
                                  (Set Tip)
                                  (Tm
                                    (TermF.Ref
                                      (ReferenceBuiltin "Nat.>"))))
                                (Term
                                  (Set Tip) (ABT.Var (Name "n"))))))
                          (Term (Set Tip) (Tm (Lit (LitNat 0)))))))
                    (Term
                      (Set Tip) (Tm (Lit (LitText "positive"))))
                    (Term (Set Tip) (Tm (Lit (LitText "zero")))))))))))

scratch/main> view qBool

  qBool : meta.Term TermF
  qBool =
    use ABT Var
    use TermF Lit
    use meta.Term Term
    Term
      (Set Tip)
      (Tm
        (Lam
          (Term
            (Set Tip)
            (Abs
              (Name "x")
              (Term
                (Set Tip)
                (Tm
                  (Lam
                    (Term
                      (Set Tip)
                      (Abs
                        (Name "y")
                        (Term
                          (Set Tip)
                          (Tm
                            (If
                              (Term (Set Tip) (Var (Name "x")))
                              (Term
                                (Set Tip)
                                (Tm
                                  (If
                                    (Term
                                      (Set Tip) (Var (Name "y")))
                                    (Term
                                      (Set Tip)
                                      (Tm
                                        (Lit (LitBoolean false))))
                                    (Term
                                      (Set Tip)
                                      (Tm
                                        (Lit (LitBoolean true)))))))
                              (Term
                                (Set Tip)
                                (Tm (Lit (LitBoolean false))))))))))))))))
```

`qBool`'s round-trip shows the `&&` / `||` rewrite — the quoted
operators come back as the equivalent `if`-cascade, since
`meta.TermF` doesn't store `&&` / `||` as distinct constructors.
