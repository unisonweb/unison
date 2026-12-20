# Typed literal notation: `fmt` acceptance test

Stage 1 of the TLM prototype (`prototype/tlm`): generalized literal
forms `$name{{...}}` with the `fmt` notation handler defined in
Unison against the pinned `abilities.Literal` / `literal.Segment`
builtin surface and the `meta.Term meta.TermF` proto-expansion type.

``` ucm :hide
scratch/main> builtins.mergeio
```

``` unison
use io2

type FmtPart = FmtLit Text | FmtTextHole Nat Nat | FmtNatHole Nat Nat

raiseParseError : Nat -> Nat -> Text -> {Exception} x
raiseParseError start end msg =
  Exception.raise
    (io2.Failure.Failure (typeLink literal.Segment) msg (Any (meta.literal.Segment.literal.Segment start end)))

fmtReverse : [a] -> [a]
fmtReverse xs = fmtReverseGo xs []

fmtReverseGo : [a] -> [a] -> [a]
fmtReverseGo xs acc =
  match xs with
    [] -> acc
    y +: ys -> fmtReverseGo ys (y +: acc)

fmtScanHole : Nat -> [Char] -> [Char] -> ([Char], [Char], Boolean)
fmtScanHole depth chars acc =
  match chars with
    [] -> (fmtReverse acc, [], false)
    c1 +: (c2 +: rest) ->
      if c1 == ?} && c2 == ?}
        then
          if depth == 0
            then (fmtReverse acc, rest, true)
            else fmtScanHole (Nat.drop depth 1) rest (?} +: (?} +: acc))
        else if c1 == ?{ && c2 == ?{
          then fmtScanHole (depth Nat.+ 1) rest (?{ +: (?{ +: acc))
          else fmtScanHole depth (c2 +: rest) (c1 +: acc)
    c1 +: [] -> fmtScanHole depth [] (c1 +: acc)

fmtHole : Boolean -> Nat -> [Char] -> {Exception} [FmtPart]
fmtHole isNat offset chars =
  match fmtScanHole 0 chars [] with
    (holeChars, _rest2, false) ->
      raiseParseError offset (offset Nat.+ 4)
        "printf: directive without a following hole"
    (holeChars, rest2, true) ->
      let contentLen = lengthOf holeChars
          start = offset Nat.+ 4
          end = start Nat.+ contentLen
          part = if isNat then FmtNatHole start end else FmtTextHole start end
          part +: fmtParseChars rest2 (end Nat.+ 2)

lengthOf : [a] -> Nat
lengthOf xs =
  match xs with
    [] -> 0
    _ +: rest -> 1 Nat.+ lengthOf rest

fmtParseChars : [Char] -> Nat -> {Exception} [FmtPart]
fmtParseChars chars offset =
  match chars with
    [] -> []
    c1 +: [] ->
      if c1 == ?%
        then raiseParseError offset (offset Nat.+ 1) "printf: '%' must be followed by 'i', 's', or '%'"
        else FmtLit (Text.fromCharList [c1]) +: fmtParseChars [] (offset Nat.+ 1)
    c1 +: (c2 +: rest2) ->
      if c1 == ?% && c2 == ?%
        then FmtLit "%" +: fmtParseChars rest2 (offset Nat.+ 2)
        else if c1 == ?% && (c2 == ?s || c2 == ?i)
          then
            match rest2 with
              c3 +: (c4 +: rest4) ->
                if c3 == ?{ && c4 == ?{
                  then fmtHole (c2 == ?i) offset rest4
                  else raiseParseError offset (offset Nat.+ 2) "printf: directive without a following hole"
              _ -> raiseParseError offset (offset Nat.+ 2) "printf: directive without a following hole"
        else if c1 == ?%
          then raiseParseError offset (offset Nat.+ 1) "printf: '%' must be followed by 'i', 's', or '%'"
          else if c1 == ?{ && c2 == ?{
            then raiseParseError offset (offset Nat.+ 2) "printf: hole without a preceding %i or %s directive"
            else FmtLit (Text.fromCharList [c1]) +: fmtParseChars (c2 +: rest2) (offset Nat.+ 1)

fmtEmptyFrees : Set meta.Name
fmtEmptyFrees =
  match [| 1 |] with
    meta.Term.Term frees _abt -> frees

fmtTextRef : meta.Reference
fmtTextRef = meta.Reference.ReferenceBuiltin "Text"

fmtNatRef : meta.Reference
fmtNatRef = meta.Reference.ReferenceBuiltin "Nat"

fmtTypeF : meta.Reference -> meta.Term meta.TypeF
fmtTypeF r =
  meta.Term.Term fmtEmptyFrees (meta.ABT.Tm (meta.TypeF.Ref r))

fmtLitTerm : Text -> meta.Term meta.TermF
fmtLitTerm t =
  meta.Term.Term fmtEmptyFrees
    (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitText t)))

fmtHoleTerm : Nat -> Nat -> meta.Term meta.TypeF -> meta.Term meta.TermF
fmtHoleTerm start end expected =
  meta.Term.Term fmtEmptyFrees
    (meta.ABT.Tm
      (meta.TermF.Spliced (meta.literal.Segment.literal.Segment start end) expected))

fmtAppendTerm : meta.Term meta.TermF -> meta.Term meta.TermF -> meta.Term meta.TermF
fmtAppendTerm l r =
  meta.Term.Term fmtEmptyFrees
    (meta.ABT.Tm
      (meta.TermF.App
         (meta.Term.Term fmtEmptyFrees
            (meta.ABT.Tm
               (meta.TermF.App
                  (meta.Term.Term fmtEmptyFrees
                     (meta.ABT.Tm
                        (meta.TermF.Ref
                           (meta.Reference.ReferenceBuiltin "Text.++"))))
                  l)))
         r))

fmtProto : [FmtPart] -> meta.Term meta.TermF
fmtProto parts =
  match parts with
    [] -> fmtLitTerm ""
    FmtLit t +: rest -> fmtAppendTerm (fmtLitTerm t) (fmtProto rest)
    FmtTextHole s e +: rest ->
      fmtAppendTerm (fmtHoleTerm s e (fmtTypeF fmtTextRef)) (fmtProto rest)
    FmtNatHole s e +: rest ->
      fmtAppendTerm (fmtNatToTextTerm (fmtHoleTerm s e (fmtTypeF fmtNatRef))) (fmtProto rest)

fmtNatToTextTerm : meta.Term meta.TermF -> meta.Term meta.TermF
fmtNatToTextTerm tm =
  meta.Term.Term fmtEmptyFrees
    (meta.ABT.Tm
       (meta.TermF.App
          (meta.Term.Term fmtEmptyFrees
             (meta.ABT.Tm
                (meta.TermF.Ref
                   (meta.Reference.ReferenceBuiltin "Nat.toText"))))
          tm))

fmtExpand : Text -> {Exception} meta.Term meta.TermF
fmtExpand body = fmtProto (fmtParseChars (Text.toCharList body) 0)

fmt : Request {abilities.Literal Text} a -> {Exception} a
fmt = cases
  { abilities.Literal.expression body -> k } ->
    handle (k (fmtExpand body)) with fmt
  { a } -> a

name : Text
name = "Ada"

count : Nat
count = 42
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type FmtPart

  + count            : Nat
  + fmt              : Request {abilities.Literal Text} a
                       ->{Exception} a
  + fmtAppendTerm    : meta.Term TermF
                       -> meta.Term TermF
                       -> meta.Term TermF
  + fmtEmptyFrees    : Set Name
  + fmtExpand        : Text ->{Exception} meta.Term TermF
  + fmtHole          : Boolean
                       -> Nat
                       -> [Char]
                       ->{Exception} [FmtPart]
  + fmtHoleTerm      : Nat
                       -> Nat
                       -> meta.Term TypeF
                       -> meta.Term TermF
  + fmtLitTerm       : Text -> meta.Term TermF
  + fmtNatRef        : Reference
  + fmtNatToTextTerm : meta.Term TermF -> meta.Term TermF
  + fmtParseChars    : [Char] -> Nat ->{Exception} [FmtPart]
  + fmtProto         : [FmtPart] -> meta.Term TermF
  + fmtReverse       : [a] -> [a]
  + fmtReverseGo     : [a] -> [a] -> [a]
  + fmtScanHole      : Nat
                       -> [Char]
                       -> [Char]
                       -> ([Char], [Char], Boolean)
  + fmtTextRef       : Reference
  + fmtTypeF         : Reference -> meta.Term TypeF
  + lengthOf         : [a] -> Nat
  + name             : Text
  + raiseParseError  : Nat -> Nat -> Text ->{Exception} x

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

``` unison
> $fmt{{Hello %s{{name}}! You have %i{{count}} messages. 100%% sure.}}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > $fmt{{Hello %s{{name}}! You have %i{{count}} messages. 100%% sure.}}
          ⧩
          "Hello Ada! You have 42 messages. 100% sure."
```

``` unison
> $fmt{{  <p>%s{{name}}</p>  }}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > $fmt{{  <p>%s{{name}}</p>  }}
          ⧩
          "  <p>Ada</p>  "
```

Nested forms expand to a fixpoint:

``` unison
> $fmt{{outer: %s{{$fmt{{inner %i{{count}}}}}}}}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > $fmt{{outer: %s{{$fmt{{inner %i{{count}}}}}}}}
          ⧩
          "outer: inner 42"
```

A splice may mention an enclosing local binder:

``` unison
localTest : Text
localTest =
  let greeting = "hi"
      $fmt{{%s{{greeting}} world}}

> localTest
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + localTest : Text

  Run `update` to apply these changes to your codebase.

    6 | > localTest
          ⧩
          "hi world"
```
