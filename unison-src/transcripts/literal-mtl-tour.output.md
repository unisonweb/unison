# Unison metaprogramming — a tour (literal-mtl migration of `meta-tour.md`)

A single read-through of what this branch adds. Each section is
small and self-contained. For depth on any one feature, see the
focused transcripts (`literal-mtl-quote.md`, `literal-mtl-quote-match.md`,
`literal-mtl-quote-let.md`, `literal-mtl-derive-functor-nested.md`, …).

``` ucm :hide
scratch/main> builtins.mergeio
```

## 1\. Quotes — `$unison{{ e }}`

A quoted expression is a value of type `meta.Term meta.TermF` —
first-order syntax directly.

``` unison
greeting : meta.Term meta.TermF
greeting = $unison{{ "hello, world" }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + greeting : meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view greeting

  greeting : meta.Term TermF
  greeting =
    meta.Term.Term
      (Set Tip) (Tm (TermF.Lit (LitText "hello, world")))
```

## 2\. Antiquotations — `{{ e }}`

An antiquotation plugs a `meta.Term` value into the surrounding
template. The classic macro: `withDefault` builds a `match` that
unpacks an `Optional` with a fallback.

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
useDefault = withDefault $unison{{ 0 }} $unison{{ Some 42 }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + useDefault  : meta.Term TermF
  + withDefault : meta.Term TermF
                  -> meta.Term TermF
                  -> meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view useDefault

  useDefault : meta.Term TermF
  useDefault =
    use TermF Lit
    use meta.Term Term
    withDefault
      (Term (Set Tip) (Tm (Lit (LitNat 0))))
      (Term
        (Set Tip)
        (Tm
          (TermF.App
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
            (Term (Set Tip) (Tm (Lit (LitNat 42)))))))
```

## 3\. Storing into the codebase — `Meta.store`

`Meta.store` typechecks the syntax and returns the resulting
`Link.Term`.

``` unison
storeIt : '{IO} Either Text Link.Term
storeIt _ = Meta.store useDefault
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + storeIt : '{IO} Either Text Link.Term

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run storeIt

  Right (termLink #tr2uqdhmjb)
```

Alias the stored term and view it — the macro is fully expanded
into ordinary Unison:

``` ucm
scratch/main> alias.term #tr2uqdhmjb derived

  Done.

scratch/main> view derived

  derived : Nat
  derived = match Some 42 with
    None   -> 0
    Some y -> y
```

## 4\. Decompile — runtime values back to AST

`Meta.decompile` is the inverse direction. It pulls the runtime
representation of any value back into a `meta.Term`.

``` unison
asTerm : '{IO} meta.Term meta.TermF
asTerm _ = Meta.decompile (Some (Some 7))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + asTerm : '{IO} meta.Term TermF

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> run asTerm

  meta.Term.Term
    (Set (#apmvhl40hl []))
    (Tm
      (TermF.App
        (meta.Term.Term
          (Set (#apmvhl40hl []))
          (Tm
            (Constructor
              (ConstructorReference
                (ReferenceDerived
                  (Hash
                    0xsbcb792e380d19382383e4e47d35ada354d8ed7ce7c874e58ed8d80d949b3fd290aa3095feefaae60e2afefb7dc78c8f0eb72bf074eb150ae59afa71eb705caf2)
                  0)
                0))))
        (meta.Term.Term
          (Set (#apmvhl40hl []))
          (Tm
            (TermF.App
              (meta.Term.Term
                (Set (#apmvhl40hl []))
                (Tm
                  (Constructor
                    (ConstructorReference
                      (ReferenceDerived
                        (Hash
                          0xsbcb792e380d19382383e4e47d35ada354d8ed7ce7c874e58ed8d80d949b3fd290aa3095feefaae60e2afefb7dc78c8f0eb72bf074eb150ae59afa71eb705caf2)
                        0)
                      0))))
              (meta.Term.Term
                (Set (#apmvhl40hl []))
                (Tm (TermF.Lit (LitNat 7)))))))))
```

## 5\. Recursion via meta-let

Quotes carry `let` and `let rec`, so generated code can include
local recursion — which is the key ingredient for the recursive
deriving demo in `literal-mtl-derive-functor-nested.md`.

``` unison
countdownAst : meta.Term meta.TermF
countdownAst =
  $unison{{ let
       countdown n =
         if n == 0 then 0
         else n Nat.+ countdown (Nat.drop n 1)
       countdown 5 }}

storeCountdown : '{IO} Either Text Link.Term
storeCountdown _ = Meta.store countdownAst
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + countdownAst   : meta.Term TermF
  + storeCountdown : '{IO} Either Text Link.Term

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view countdownAst

  countdownAst : meta.Term TermF
  countdownAst =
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
                        (Term (Set Tip) (Tm (Lit (LitNat 5)))))))))))))

scratch/main> run storeCountdown

  Right (termLink #umj8kc44ik)
```

## 6\. End-to-end: derive Functor for a recursive type

Pulls together every piece — quotes, splices, `Meta.dataDeclShape`,
`Meta.linkRef`, `Meta.store`, `mark.given`.

``` unison
unique type Tree a = Leaf | Node a (Tree a) (Tree a)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type Tree a

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

See `literal-mtl-derive-functor-nested.md` for the full deriver — it's
around 80 lines of Unison and produces a Functor instance like:

``` 
myMap f = cases
  Leaf -> Leaf
  Node x0 x1 x2 -> Node (f x0) (myMap f x1) (myMap f x2)
```

…wrapped in `Functor` and marked `given` so the implicit resolver
uses it for `fmapWith Functor.tree`.
