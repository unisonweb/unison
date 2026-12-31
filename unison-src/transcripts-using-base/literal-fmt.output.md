# Typed literal notation: `fmt` acceptance test

Stage 1 of the TLM prototype (`prototype/tlm`): generalized literal
forms `{{...}}`, selected by expected type, with the `fmt` notation handler defined in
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
              c3 +: rest3 ->
                if (Universal.==) (Char.toNat c3) 32
                  then
                    match rest3 with
                      c4 +: (c5 +: rest4) ->
                        if c4 == ?{ && c5 == ?{
                          then fmtHole (c2 == ?i) (offset Nat.+ 1) rest4
                          else raiseParseError offset (offset Nat.+ 2) "printf: directive without a following hole"
                      _ -> raiseParseError offset (offset Nat.+ 2) "printf: directive without a following hole"
                  else
                    match rest3 with
                      c4 +: rest4 ->
                        if c3 == ?{ && c4 == ?{
                          then fmtHole (c2 == ?i) offset rest4
                          else raiseParseError offset (offset Nat.+ 2) "printf: directive without a following hole"
                      _ -> raiseParseError offset (offset Nat.+ 2) "printf: directive without a following hole"
              _ -> raiseParseError offset (offset Nat.+ 2) "printf: directive without a following hole"
        else if c1 == ?%
          then raiseParseError offset (offset Nat.+ 1) "printf: '%' must be followed by 'i', 's', or '%'"
          else if c1 == ?{ && c2 == ?{
            then raiseParseError offset (offset Nat.+ 2) "printf: hole without a preceding %i or %s directive"
            else FmtLit (Text.fromCharList [c1]) +: fmtParseChars (c2 +: rest2) (offset Nat.+ 1)

fmtEmptyFrees : Set meta.Name
fmtEmptyFrees = Set.Set Map.Tip

fmtTextRef : meta.Reference
fmtTextRef = meta.Reference.ReferenceBuiltin "Text"

fmtNatRef : meta.Reference
fmtNatRef = meta.Reference.ReferenceBuiltin "Nat"

fmtTypeF : meta.Reference -> meta.Term meta.TypeF
fmtTypeF r =
  meta.Term.Term fmtEmptyFrees (meta.ABT.Tm (meta.TypeF.Ref r))

fmtLitTerm : Text -> meta.Term meta.TermF
fmtLitTerm t = $unison{{ $s{{t}} }}

fmtHoleTerm : Nat -> Nat -> meta.Term meta.TypeF -> meta.Term meta.TermF
fmtHoleTerm start end expected =
  $unison{{ $spliced{{meta.literal.Segment.literal.Segment start end, expected}} }}

fmtAppendTerm : meta.Term meta.TermF -> meta.Term meta.TermF -> meta.Term meta.TermF
fmtAppendTerm l r =
  $unison{{ (Text.++) {{l}} {{r}} }}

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
  $unison{{ Nat.toText {{tm}} }}

fmtExpand : Text -> {Exception} meta.Term meta.TermF
fmtExpand body = fmtProto (fmtParseChars (Text.toCharList body) 0)

fmtEscapeChars : [Char] -> [Char]
fmtEscapeChars chars =
  match chars with
    [] -> []
    c +: rest ->
      if (Universal.==) (Char.toNat c) 37 then ?% +: (?% +: fmtEscapeChars rest)
      else c +: fmtEscapeChars rest

fmtEscapePercent : Text -> Text
fmtEscapePercent t =
  Text.fromCharList (fmtEscapeChars (Text.toCharList t))

fmtIsRefBuiltin : Text -> meta.Term meta.TermF -> Boolean
fmtIsRefBuiltin expected term =
  match term with
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Ref (meta.Reference.ReferenceBuiltin name))) ->
      (Universal.==) name expected
    _ -> false

fmtAppParts : meta.Term meta.TermF -> Optional (meta.Term meta.TermF, meta.Term meta.TermF)
fmtAppParts term =
  match term with
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.App f x)) -> Some (f, x)
    _ -> None

fmtDiv16 : Nat -> Nat
fmtDiv16 n =
  match n with
    0 -> 0
    1 -> 0
    2 -> 0
    3 -> 0
    4 -> 0
    5 -> 0
    6 -> 0
    7 -> 0
    8 -> 0
    9 -> 0
    10 -> 0
    11 -> 0
    12 -> 0
    13 -> 0
    14 -> 0
    15 -> 0
    _ -> 1 + fmtDiv16 (Nat.drop n 16)

fmtMod16 : Nat -> Nat
fmtMod16 n =
  if (Universal.==) (fmtDiv16 n) 0 then n
  else fmtMod16 (Nat.drop n 16)

fmtHexDigit : Nat -> Text
fmtHexDigit d =
  match d with
    0 -> "0"
    1 -> "1"
    2 -> "2"
    3 -> "3"
    4 -> "4"
    5 -> "5"
    6 -> "6"
    7 -> "7"
    8 -> "8"
    9 -> "9"
    10 -> "a"
    11 -> "b"
    12 -> "c"
    13 -> "d"
    14 -> "e"
    15 -> "f"
    _ -> "0"

fmtHexBytes : [Nat] -> Text
fmtHexBytes ns =
  match ns with
    [] -> ""
    n +: rest -> fmtHexDigit (fmtDiv16 n) ++ fmtHexDigit (fmtMod16 n) ++ fmtHexBytes rest

fmtHashText : meta.Hash -> Text
fmtHashText hash =
  match hash with
    meta.Hash.Hash bytes -> fmtHexBytes (Bytes.toList bytes)

fmtUnparseLit : meta.Literal -> Optional Text
fmtUnparseLit lit =
  match lit with
    meta.Literal.LitNat n -> Some (Nat.toText n)
    meta.Literal.LitText t -> Some ("\"" ++ t ++ "\"")
    meta.Literal.LitBoolean b -> if b then Some "true" else Some "false"
    meta.Literal.LitChar c -> Some ("?" ++ Text.fromCharList [c])
    _ -> None

fmtUnparseTerm : meta.Term meta.TermF -> Optional Text
fmtUnparseTerm term =
  match term with
    meta.Term.Term _ (meta.ABT.Var (meta.Name.Name n)) -> Some n
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Ref (meta.Reference.ReferenceBuiltin name))) -> Some name
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Ref (meta.Reference.ReferenceDerived hash _ix))) ->
      Some ("#" ++ fmtHashText hash)
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Ann tm _ty)) -> fmtUnparseTerm tm
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Lit lit)) -> fmtUnparseLit lit
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.App f x)) ->
      match fmtUnparseTerm f with
        Some fs ->
          match fmtAppParts f with
            Some _ ->
              match fmtUnparseTerm x with
                Some xs -> Some ("(" ++ fs ++ ") " ++ xs)
                None -> None
            None ->
              match fmtUnparseTerm x with
                Some xs -> Some (fs ++ " " ++ xs)
                None -> None
        None -> None
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Lam (meta.Term.Term _ (meta.ABT.Abs (meta.Name.Name n) body)))) ->
      match fmtUnparseTerm body with
        Some b -> Some (n ++ " -> " ++ b)
        None -> None
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.If c t e)) ->
      match fmtUnparseTerm c with
        Some cs ->
          match fmtUnparseTerm t with
            Some ts ->
              match fmtUnparseTerm e with
                Some es -> Some ("if " ++ cs ++ " then " ++ ts ++ " else " ++ es)
                None -> None
            None -> None
        None -> None
    _ -> None

fmtAsAppend : meta.Term meta.TermF -> Optional (meta.Term meta.TermF, meta.Term meta.TermF)
fmtAsAppend term =
  match fmtAppParts term with
    Some (f, x) ->
      match fmtAppParts f with
        Some (refTerm, left) ->
          if fmtIsRefBuiltin "Text.++" refTerm then Some (left, x) else None
        None -> None
    None -> None

fmtFormatNatHole : meta.Term meta.TermF -> Optional Text
fmtFormatNatHole term =
  match fmtAppParts term with
    Some (f, x) ->
      match fmtAppParts f with
        Some (refTerm, hole) ->
          if fmtIsRefBuiltin "Nat.toText" refTerm then
            match fmtUnparseTerm hole with
              Some src -> Some ("%i {{" ++ src ++ "}}")
              None -> None
          else None
        None -> None
    None -> None

fmtFormatTerm : meta.Term meta.TermF -> Optional Text
fmtFormatTerm term =
  match fmtAsAppend term with
    Some (left, right) ->
      match fmtFormatTerm left with
        Some l ->
          match fmtFormatTerm right with
            Some r -> Some (l ++ r)
            None -> None
        None -> None
    None ->
      match term with
        meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitText t))) ->
          Some (fmtEscapePercent t)
        meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Ann tm _ty)) -> fmtFormatTerm tm
        _ ->
          match fmtFormatNatHole term with
            Some s -> Some s
            None ->
              match fmtUnparseTerm term with
                Some src -> Some ("%s {{" ++ src ++ "}}")
                None -> None

fmtFormatText : meta.Term meta.TermF -> Optional Text
fmtFormatText term =
  match term with
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitText t))) ->
      Some (fmtEscapePercent t)
    _ -> fmtFormatTerm term

-- Issue #13: format operations return a mandatory `Pretty Text`;
-- `Pretty.empty` declines to format.
fmtFormat : meta.Term meta.TermF -> Pretty Text
fmtFormat term =
  match fmtFormatText term with
    Some s -> Pretty.lit s
    None -> Pretty.empty

Text.fmt : Request {abilities.Literal Text} a -> {Exception} a
Text.fmt = cases
  { abilities.Literal.parseExpression body -> k } ->
    handle (k (fmtExpand body)) with Text.fmt
  { abilities.Literal.formatExpression term -> k } ->
    handle (k (fmtFormat term)) with Text.fmt
  { abilities.Literal.parsePattern _body -> k } ->
    handle (k (raiseParseError 0 0 "fmt: pattern forms are not supported")) with Text.fmt
  { abilities.Literal.formatPattern _pat -> k } ->
    handle (k Pretty.empty) with Text.fmt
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
  + fmtAppendTerm    : meta.Term TermF
                       -> meta.Term TermF
                       -> meta.Term TermF
  + fmtAppParts      : meta.Term TermF
                       -> Optional
                         (meta.Term TermF, meta.Term TermF)
  + fmtAsAppend      : meta.Term TermF
                       -> Optional
                         (meta.Term TermF, meta.Term TermF)
  + fmtDiv16         : Nat -> Nat
  + fmtEmptyFrees    : Set Name
  + fmtEscapeChars   : [Char] -> [Char]
  + fmtEscapePercent : Text -> Text
  + fmtExpand        : Text ->{Exception} meta.Term TermF
  + fmtFormat        : meta.Term TermF -> Pretty Text
  + fmtFormatNatHole : meta.Term TermF -> Optional Text
  + fmtFormatTerm    : meta.Term TermF -> Optional Text
  + fmtFormatText    : meta.Term TermF -> Optional Text
  + fmtHashText      : Hash -> Text
  + fmtHexBytes      : [Nat] -> Text
  + fmtHexDigit      : Nat -> Text
  + fmtHole          : Boolean
                       -> Nat
                       -> [Char]
                       ->{Exception} [FmtPart]
  + fmtHoleTerm      : Nat
                       -> Nat
                       -> meta.Term TypeF
                       -> meta.Term TermF
  + fmtIsRefBuiltin  : Text -> meta.Term TermF -> Boolean
  + fmtLitTerm       : Text -> meta.Term TermF
  + fmtMod16         : Nat -> Nat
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
  + fmtUnparseLit    : meta.Literal -> Optional Text
  + fmtUnparseTerm   : meta.Term TermF -> Optional Text
  + lengthOf         : [a] -> Nat
  + name             : Text
  + raiseParseError  : Nat -> Nat -> Text ->{Exception} x
  + Text.fmt         : Request {abilities.Literal Text} a
                       ->{Exception} a

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

``` unison
fmtHello : Text
fmtHello = {{Hello %s {{name}}! You have %i {{count}} messages. 100%% sure.}}

> fmtHello
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + fmtHello : Text

  Run `update` to apply these changes to your codebase.

    4 | > fmtHello
          ⧩
          "Hello Ada! You have 42 messages. 100% sure."
```

``` unison
fmtHtml : Text
fmtHtml = {{  <p>%s {{name}}</p>  }}

> fmtHtml
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + fmtHtml : Text

  Run `update` to apply these changes to your codebase.

    4 | > fmtHtml
          ⧩
          "  <p>Ada</p>  "
```

Nested forms expand to a fixpoint:

``` unison
fmtNested : Text
fmtNested = {{outer: %s {{{{inner %i {{count}}}}}}}}

> fmtNested
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + fmtNested : Text

  Run `update` to apply these changes to your codebase.

    4 | > fmtNested
          ⧩
          "outer: inner 42"
```

A splice may mention an enclosing local binder:

Stored definitions print back through the provider's
`formatExpression` (stage 2b): markers in the stored term
identify the producing handler, and spliced locals render by
name.

``` unison
viewable : Text
viewable =
  let greeting = "hi"
      {{ %s {{greeting}} world%%!}}

viewable2 : Text -> Text
viewable2 greeting =
  {{ %s {{greeting}} world}}
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + viewable  : Text
  + viewable2 : Text -> Text

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> add

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.

scratch/main> view viewable viewable2

  viewable : Text
  viewable =
    use Text ++
    greeting = "hi"
    ({{ %s {{greeting}} world%%!}} : Text)

  viewable2 : Text -> Text
  viewable2 greeting =
    use Text ++
    ({{ %s {{greeting}} world}} : Text)
```

``` unison
localTest : Text
localTest =
  let greeting = "hi"
      {{ %s {{greeting}} world}}

> localTest
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + localTest : Text

  Run `update` to apply these changes to your codebase.

    6 | > localTest
          ⧩
          " hi world"
```

The printed form reloads as a bare form:

``` unison
viewable3 : Text -> Text
viewable3 greeting =
  use Text ++
  ({{ %s {{greeting}} world}} : Text)

> viewable3 "hi"
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + viewable3 : Text -> Text
      (also named viewable2)

  Run `update` to apply these changes to your codebase.

    6 | > viewable3 "hi"
          ⧩
          " hi world"
```
