# Match expressions inside `$unison` templates (literal-mtl migration of `meta-quote-match.md`)

Up to now `$unison{{ ... }}` templates accepted lambdas, applications, literals,
and references — enough to write a lot of useful macros, but not the
control-flow construct that drives most non-trivial Unison code. This
transcript exercises match expressions inside quotes, including:

  - literal patterns, constructor patterns, wildcards
  - `As` patterns (`m@(...)`)
  - guards
  - sequence patterns (`[]`, `+:`, `:+`)
  - splicing into the scrutinee and into case bodies

Quoted terms are first-order `meta.Term` values, so `view` shows
the constructor tree directly.

``` ucm :hide
scratch/main> builtins.mergeio
```

## Basic match — constructor patterns

``` unison
opt : meta.Term meta.TermF
opt = $unison{{ match Some 41 with
           None -> 0
           Some y -> y Nat.+ 1 }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + opt : meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view opt

  opt : meta.Term TermF
  opt =
    use TermF App Lit
    use meta.Term Term
    Term
      (Set Tip)
      (Tm
        (Match
          (Term
            (Set Tip)
            (Tm
              (App
                (Term
                  (Set Tip)
                  (Tm
                    (Constructor
                      (ConstructorReference
                        (ReferenceDerived
                          (Hash
                            0xsbcb792e380d19382383e4e47d35ada354d8ed7ce7c874e58ed8d80d949b3fd290aa3095feefaae60e2afefb7dc78c8f0eb72bf074eb150ae59afa71eb705caf2)
                          0)
                        0))))
                (Term (Set Tip) (Tm (Lit (LitNat 41)))))))
          [ MatchCase
              (PConstructor
                (ReferenceDerived
                  (Hash
                    0xsbcb792e380d19382383e4e47d35ada354d8ed7ce7c874e58ed8d80d949b3fd290aa3095feefaae60e2afefb7dc78c8f0eb72bf074eb150ae59afa71eb705caf2)
                  0)
                1
                [])
              None
              (Term (Set Tip) (Tm (Lit (LitNat 0))))
          , MatchCase
              (PConstructor
                (ReferenceDerived
                  (Hash
                    0xsbcb792e380d19382383e4e47d35ada354d8ed7ce7c874e58ed8d80d949b3fd290aa3095feefaae60e2afefb7dc78c8f0eb72bf074eb150ae59afa71eb705caf2)
                  0)
                0
                [PVar])
              None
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
                                    (ReferenceBuiltin "Nat.+"))))
                              (Term
                                (Set Tip) (ABT.Var (Name "y"))))))
                        (Term (Set Tip) (Tm (Lit (LitNat 1)))))))))
          ]))
```

The quoted term typechecks and stores as a real `Link.Term`:

``` unison
runOpt : '{IO} Either Text Link.Term
runOpt _ = Meta.store opt
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + runOpt : '{IO} Either Text Link.Term

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run runOpt

  Right (termLink #9a9cmb67pd)
```

## Cases shorthand — literal patterns and wildcards

``` unison
classify : meta.Term meta.TermF
classify = $unison{{ n -> match n with
                     0 -> "zero"
                     1 -> "one"
                     _ -> "many" }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + classify : meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view classify

  classify : meta.Term TermF
  classify =
    use TermF Lit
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
                  (Match
                    (Term (Set Tip) (ABT.Var (Name "n")))
                    [ MatchCase
                        (PNat 0)
                        None
                        (Term
                          (Set Tip) (Tm (Lit (LitText "zero"))))
                    , MatchCase
                        (PNat 1)
                        None
                        (Term
                          (Set Tip) (Tm (Lit (LitText "one"))))
                    , MatchCase
                        PUnbound
                        None
                        (Term
                          (Set Tip) (Tm (Lit (LitText "many"))))
                    ])))))))
```

## Guards and `As` patterns

``` unison
withGuard : meta.Term meta.TermF
withGuard = $unison{{ n -> match n with
                      m | Nat.gt m 10 -> "big"
                      _ -> "small" }}

reuseScrut : meta.Term meta.TermF
reuseScrut = $unison{{ x -> match x with
                       m@(Some _) -> m
                       _ -> None }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + reuseScrut : meta.Term TermF
  + withGuard  : meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view withGuard

  withGuard : meta.Term TermF
  withGuard =
    use ABT Var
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
                  (Match
                    (Term (Set Tip) (Var (Name "n")))
                    [ MatchCase
                        PVar
                        (Some
                          (Term
                            (Set Tip)
                            (Abs
                              (Name "m")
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
                                                  "Nat.>"))))
                                          (Term
                                            (Set Tip)
                                            (Var (Name "m"))))))
                                    (Term
                                      (Set Tip)
                                      (Tm (Lit (LitNat 10))))))))))
                        (Term
                          (Set Tip)
                          (Abs
                            (Name "m")
                            (Term
                              (Set Tip)
                              (Tm (Lit (LitText "big"))))))
                    , MatchCase
                        PUnbound
                        None
                        (Term
                          (Set Tip) (Tm (Lit (LitText "small"))))
                    ])))))))

scratch/main> view reuseScrut

  reuseScrut : meta.Term TermF
  reuseScrut =
    use ABT Var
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
                  (Match
                    (Term (Set Tip) (Var (Name "x")))
                    [ MatchCase
                        (PAs
                          (PConstructor
                            (ReferenceDerived
                              (Hash
                                0xsbcb792e380d19382383e4e47d35ada354d8ed7ce7c874e58ed8d80d949b3fd290aa3095feefaae60e2afefb7dc78c8f0eb72bf074eb150ae59afa71eb705caf2)
                              0)
                            0
                            [PUnbound]))
                        None
                        (Term
                          (Set Tip)
                          (Abs
                            (Name "m")
                            (Term (Set Tip) (Var (Name "m")))))
                    , MatchCase
                        PUnbound
                        None
                        (Term
                          (Set Tip)
                          (Tm
                            (Constructor
                              (ConstructorReference
                                (ReferenceDerived
                                  (Hash
                                    0xsbcb792e380d19382383e4e47d35ada354d8ed7ce7c874e58ed8d80d949b3fd290aa3095feefaae60e2afefb7dc78c8f0eb72bf074eb150ae59afa71eb705caf2)
                                  0)
                                1))))
                    ])))))))
```

## Sequence patterns

``` unison
firstOrZero : meta.Term meta.TermF
firstOrZero = $unison{{ xs -> match xs with
                         []     -> 0
                         h +: _ -> h
                         _ :+ z -> z }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + firstOrZero : meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view firstOrZero

  firstOrZero : meta.Term TermF
  firstOrZero =
    use ABT Var
    use meta.Term Term
    Term
      (Set Tip)
      (Tm
        (Lam
          (Term
            (Set Tip)
            (Abs
              (Name "xs")
              (Term
                (Set Tip)
                (Tm
                  (Match
                    (Term (Set Tip) (Var (Name "xs")))
                    [ MatchCase
                        (PSequenceLiteral [])
                        None
                        (Term
                          (Set Tip) (Tm (TermF.Lit (LitNat 0))))
                    , MatchCase
                        (PSequenceOp PVar PCons PUnbound)
                        None
                        (Term
                          (Set Tip)
                          (Abs
                            (Name "h")
                            (Term (Set Tip) (Var (Name "h")))))
                    , MatchCase
                        (PSequenceOp PUnbound PSnoc PVar)
                        None
                        (Term
                          (Set Tip)
                          (Abs
                            (Name "z")
                            (Term (Set Tip) (Var (Name "z")))))
                    ])))))))
```

## Antiquoting into a match — `{{ ... }}`

The scrutinee and case bodies are expression positions, so `{{ ... }}` antiquotations
slots in naturally. (Pattern positions don't have an expression
there to splice into.) A useful pattern: a `withDefault` macro that
takes a default value and an Optional-producing expression, and
expands to the match that unpacks it.

``` unison
withDefault :
  meta.Term meta.TermF
  -> meta.Term meta.TermF
  -> meta.Term meta.TermF
withDefault defVal optExpr =
  $unison{{ match {{optExpr}} with
       None -> {{defVal}}
       Some y -> y }}

useDefault : meta.Term meta.TermF
useDefault = withDefault $unison{{ 999 }} $unison{{ Some 42 }}

storeDefault : '{IO} Either Text Link.Term
storeDefault _ = Meta.store useDefault
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + storeDefault : '{IO} Either Text Link.Term
  + useDefault   : meta.Term TermF
  + withDefault  : meta.Term TermF
                   -> meta.Term TermF
                   -> meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run storeDefault

  Right (termLink #kf5u9i38v6)
```

Aliasing the stored term and viewing it shows the fully expanded
match — the `$unison{{ match {{optExpr}} with ... }}` template, with the
antiquotation slots filled in, has produced an ordinary Unison program:

``` ucm
scratch/main> alias.term #kf5u9i38v6 derived

  Done.

scratch/main> view derived

  derived : Nat
  derived = match Some 42 with
    None   -> 999
    Some y -> y
```
