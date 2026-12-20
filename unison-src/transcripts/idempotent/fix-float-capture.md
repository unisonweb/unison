A lambda floated out of `t = JT` was named after its binder, `t`, and an identical lambda later in the same load
group reused that variable. Inside `victim`, whose `value` takes a parameter also named `t`, the reuse was captured:
`Opt.map JT t` was loaded as `Opt.map t t`, and running it failed with `applying non-function`. The namers are many
so that, whatever their hashes, one is floated before `victim`.

``` ucm :hide
scratch/main> builtins.mergeio lib.builtins
```

``` unison :hide
type J = JT Text | JN
type Opt a = No | Yes a

Opt.map : (a -> b) -> Opt a -> Opt b
Opt.map f = cases
  No -> No
  Yes a -> Yes (f a)

Opt.getOr : a -> Opt a -> a
Opt.getOr d = cases
  No -> d
  Yes a -> a

namer0 : Text -> J
namer0 x =
  t = JT
  t (x ++ "0")

namer1 : Text -> J
namer1 x =
  t = JT
  t (x ++ "1")

namer2 : Text -> J
namer2 x =
  t = JT
  t (x ++ "2")

namer3 : Text -> J
namer3 x =
  t = JT
  t (x ++ "3")

namer4 : Text -> J
namer4 x =
  t = JT
  t (x ++ "4")

namer5 : Text -> J
namer5 x =
  t = JT
  t (x ++ "5")

namer6 : Text -> J
namer6 x =
  t = JT
  t (x ++ "6")

namer7 : Text -> J
namer7 x =
  t = JT
  t (x ++ "7")

namer8 : Text -> J
namer8 x =
  t = JT
  t (x ++ "8")

namer9 : Text -> J
namer9 x =
  t = JT
  t (x ++ "9")

namer10 : Text -> J
namer10 x =
  t = JT
  t (x ++ "10")

namer11 : Text -> J
namer11 x =
  t = JT
  t (x ++ "11")

victim : Opt Text -> J
victim o =
  value t = Opt.getOr JN (Opt.map JT t)
  value o

main : '{IO, Exception} J
main _ =
  _ = [namer0 "n", namer1 "n", namer2 "n", namer3 "n", namer4 "n", namer5 "n", namer6 "n", namer7 "n", namer8 "n", namer9 "n", namer10 "n", namer11 "n"]
  victim (Yes "inspected")
```

``` ucm
scratch/main> run main

  JT "inspected"
```
