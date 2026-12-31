# Typed literal notation: pattern forms acceptance test

Stage 3 of the TLM prototype (`prototype/tlm-stage3`): generalized
literal forms in pattern position, with the `twice` notation handler
defined in Unison against the four-constructor `abilities.Literal`
surface. The same handler serves both sorts: in expression position
`{{3, 4}}` denotes the list `[3, 4]`, and in pattern position
`{{{{x}}, {{y}}}}` matches a two-element list, binding `x` and
`y` from the spliced patterns. The pattern body grammar here is two
spliced patterns separated by a comma, claimed by the provider's own
segmentation of the body text.

``` ucm :hide
scratch/main> builtins.mergeio
```

``` unison
use io2

raiseParseError : Nat -> Nat -> Text -> {Exception} x
raiseParseError start end msg =
  Exception.raise
    (io2.Failure.Failure (typeLink literal.Segment) msg (Any (meta.literal.Segment.literal.Segment start end)))

emptyFrees : Set meta.Name
emptyFrees = Set.Set Map.Tip

revList : [a] -> [a]
revList xs = revGo xs []

revGo : [a] -> [a] -> [a]
revGo rest acc =
  match rest with
    [] -> acc
    y +: ys -> revGo ys (y +: acc)

scanClose : Nat -> [Char] -> (Nat, [Char], Boolean)
scanClose offset chars =
  match chars with
    [] -> (offset, [], false)
    c1 +: (c2 +: rest) ->
      if c1 == ?} && c2 == ?}
        then (offset, rest, true)
        else scanClose (offset Nat.+ 1) (c2 +: rest)
    _ +: [] -> (offset Nat.+ 1, [], false)

findSegments : Text -> [(Nat, Nat)]
findSegments body = findSegGo 0 (Text.toCharList body) []

findSegGo : Nat -> [Char] -> [(Nat, Nat)] -> [(Nat, Nat)]
findSegGo offset chars acc =
  match chars with
    [] -> revList acc
    c1 +: (c2 +: rest) ->
      if c1 == ?{ && c2 == ?{
        then
          match scanClose (offset Nat.+ 2) rest with
            (endOffset, rest2, true) ->
              findSegGo (endOffset Nat.+ 2) rest2 (((offset Nat.+ 2), endOffset) +: acc)
            (_o, _r, false) -> revList acc
        else findSegGo (offset Nat.+ 1) (c2 +: rest) acc
    _ +: [] -> revList acc

natTypeTerm : meta.Term meta.TypeF
natTypeTerm =
  meta.Term.Term emptyFrees
    (meta.ABT.Tm (meta.TypeF.Ref (meta.Reference.ReferenceBuiltin "Nat")))

splicedPat : Nat -> Nat -> meta.Pattern
splicedPat start end =
  meta.Pattern.PSpliced (meta.literal.Segment.literal.Segment start end) natTypeTerm

natTerm : Nat -> meta.Term meta.TermF
natTerm n =
  meta.Term.Term emptyFrees
    (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitNat n)))

digitValue : Char -> Optional Nat
digitValue c =
  match c with
    ?0 -> Some 0
    ?1 -> Some 1
    ?2 -> Some 2
    ?3 -> Some 3
    ?4 -> Some 4
    ?5 -> Some 5
    ?6 -> Some 6
    ?7 -> Some 7
    ?8 -> Some 8
    ?9 -> Some 9
    _ -> None

parseNatText : Text -> Nat
parseNatText t = parseNatGo 0 (Text.toCharList t)

parseNatGo : Nat -> [Char] -> Nat
parseNatGo acc chars =
  match chars with
    [] -> acc
    c +: rest ->
      match digitValue c with
        Some d -> parseNatGo ((acc Nat.* 10) Nat.+ d) rest
        None -> parseNatGo acc rest

mapOptList : (a -> Optional b) -> [a] -> Optional [b]
mapOptList f xs =
  match xs with
    [] -> Some []
    x +: rest ->
      match (f x, mapOptList f rest) with
        (Some y, Some ys) -> Some (y +: ys)
        _ -> None

joinText : Text -> [Text] -> Text
joinText sep parts =
  match parts with
    [] -> ""
    p +: [] -> p
    p +: rest -> (Text.++) p ((Text.++) sep (joinText sep rest))

natsIn : Text -> [Nat]
natsIn body = natsGo 0 false [] (Text.toCharList body)

natsGo : Nat -> Boolean -> [Nat] -> [Char] -> [Nat]
natsGo cur hasDigit acc chars =
  match chars with
    [] -> revList (if hasDigit then cur +: acc else acc)
    c +: rest ->
      match digitValue c with
        Some d -> natsGo ((cur Nat.* 10) Nat.+ d) true acc rest
        None ->
          if hasDigit
            then natsGo 0 false (cur +: acc) rest
            else natsGo cur hasDigit acc rest

twiceExpand : Text -> {Exception} meta.Term meta.TermF
twiceExpand body =
  match natsIn body with
    [a, b] ->
      meta.Term.Term emptyFrees
        (meta.ABT.Tm (meta.TermF.List [natTerm a, natTerm b]))
    _ -> raiseParseError 0 0 "twice: expression body must be two comma-separated naturals"

twiceParsePattern : Text -> {Exception} meta.Pattern
twiceParsePattern body =
  match findSegments body with
    [(s1, e1), (s2, e2)] ->
      meta.Pattern.PSequenceLiteral [splicedPat s1 e1, splicedPat s2 e2]
    _ -> raiseParseError 0 0 "twice: pattern body must contain exactly two spliced patterns"

unparsePat : meta.Pattern -> Optional Text
unparsePat pat =
  match pat with
    meta.Pattern.PNat n -> Some (Nat.toText n)
    meta.Pattern.PVar name -> Some name
    meta.Pattern.PUnbound -> Some "_"
    _ -> None

twiceFormatPatternText : meta.Pattern -> Optional Text
twiceFormatPatternText pat =
  match pat with
    meta.Pattern.PSequenceLiteral [p1, p2] ->
      match unparsePat p1 with
        Some s1 ->
          match unparsePat p2 with
            Some s2 -> Some ((Text.++) "{{" ((Text.++) s1 ((Text.++) "}}, {{" ((Text.++) s2 "}}"))))
            None -> None
        None -> None
    _ -> None

-- Issue #13: format operations return a mandatory `Pretty Text`;
-- `Pretty.empty` declines to format.
twiceFormatPattern : meta.Pattern -> Pretty Text
twiceFormatPattern pat =
  match twiceFormatPatternText pat with
    Some s -> Pretty.lit s
    None -> Pretty.empty

unparseNatTerm : meta.Term meta.TermF -> Optional Text
unparseNatTerm tm =
  match tm with
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Ann inner _ty)) -> unparseNatTerm inner
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Lit (meta.Literal.LitNat n))) -> Some (Nat.toText n)
    _ -> None

twiceFormatText : meta.Term meta.TermF -> Optional Text
twiceFormatText tm =
  match tm with
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.Ann inner _ty)) -> twiceFormatText inner
    meta.Term.Term _ (meta.ABT.Tm (meta.TermF.List xs)) ->
      match mapOptList unparseNatTerm xs with
        Some parts -> Some (joinText ", " parts)
        None -> None
    _ -> None

twiceFormat : meta.Term meta.TermF -> Pretty Text
twiceFormat tm =
  match twiceFormatText tm with
    Some s -> Pretty.lit s
    None -> Pretty.empty

List.twice : Request {abilities.Literal [Nat]} a -> {Exception} a
List.twice = cases
  { abilities.Literal.parseExpression body -> k } ->
    handle (k (twiceExpand body)) with List.twice
  { abilities.Literal.parsePattern body -> k } ->
    handle (k (twiceParsePattern body)) with List.twice
  { abilities.Literal.formatExpression term -> k } ->
    handle (k (twiceFormat term)) with List.twice
  { abilities.Literal.formatPattern pat -> k } ->
    handle (k (twiceFormatPattern pat)) with List.twice
  { a } -> a

```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + digitValue             : Char -> Optional Nat
  + emptyFrees             : Set Name
  + findSegGo              : Nat
                             -> [Char]
                             -> [(Nat, Nat)]
                             -> [(Nat, Nat)]
  + findSegments           : Text -> [(Nat, Nat)]
  + joinText               : Text -> [Text] -> Text
  + List.twice             : Request {abilities.Literal [Nat]} a
                             ->{Exception} a
  + mapOptList             : (a ->{g} Optional b)
                             -> [a]
                             ->{g} Optional [b]
  + natsGo                 : Nat
                             -> Boolean
                             -> [Nat]
                             -> [Char]
                             -> [Nat]
  + natsIn                 : Text -> [Nat]
  + natTerm                : Nat -> meta.Term TermF
  + natTypeTerm            : meta.Term TypeF
  + parseNatGo             : Nat -> [Char] -> Nat
  + parseNatText           : Text -> Nat
  + raiseParseError        : Nat -> Nat -> Text ->{Exception} x
  + revGo                  : [a] -> [a] -> [a]
  + revList                : [a] -> [a]
  + scanClose              : Nat
                             -> [Char]
                             -> (Nat, [Char], Boolean)
  + splicedPat             : Nat -> Nat -> meta.Pattern
  + twiceExpand            : Text ->{Exception} meta.Term TermF
  + twiceFormat            : meta.Term TermF -> Pretty Text
  + twiceFormatPattern     : meta.Pattern -> Pretty Text
  + twiceFormatPatternText : meta.Pattern -> Optional Text
  + twiceFormatText        : meta.Term TermF -> Optional Text
  + twiceParsePattern      : Text ->{Exception} meta.Pattern
  + unparseNatTerm         : meta.Term TermF -> Optional Text
  + unparsePat             : meta.Pattern -> Optional Text

  Run `update` to apply these changes to your codebase.
```

``` ucm :hide
scratch/main> add
```

``` unison
sumFirstTwo : [Nat] -> Nat
sumFirstTwo xs = match xs with
  {{{{x}}, {{y}}}} -> x Nat.+ y
  _ -> 0

literalPair : [Nat]
literalPair = {{3, 4}}

matchLit : [Nat] -> Nat
matchLit xs = match xs with
  {{{{5}}, {{6}}}} -> 56
  {{{{x}}, {{_}}}} -> x Nat.+ 100
  _ -> 0

unisonPat : [Nat] -> Nat
unisonPat xs = match xs with
  $unison{{[a, b]}} -> a Nat.+ b
  _ -> 0

```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + literalPair : [Nat]
  + matchLit    : [Nat] -> Nat
  + sumFirstTwo : [Nat] -> Nat
  + unisonPat   : [Nat] -> Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm :hide
scratch/main> add
```

``` unison
> sumFirstTwo [10, 20, 30]
> sumFirstTwo [10]
> literalPair
> matchLit [5, 6]
> matchLit [7, 8, 9]
> unisonPat [3, 4]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > sumFirstTwo [10, 20, 30]
          ⧩
          0

    2 | > sumFirstTwo [10]
          ⧩
          0

    3 | > literalPair
          ⧩
          [3, 4]

    4 | > matchLit [5, 6]
          ⧩
          56

    5 | > matchLit [7, 8, 9]
          ⧩
          0

    6 | > unisonPat [3, 4]
          ⧩
          7
```

``` ucm
scratch/main> view sumFirstTwo literalPair matchLit unisonPat

  literalPair : [Nat]
  literalPair = {{3, 4}}

  matchLit : [Nat] -> Nat
  matchLit = cases
    {{{{5}}, {{6}}}} -> 56
    {{{{x}}, {{_}}}} -> x Nat.+ 100
    _                -> 0

  sumFirstTwo : [Nat] -> Nat
  sumFirstTwo = cases
    {{{{x}}, {{y}}}} -> x Nat.+ y
    _                -> 0

  unisonPat : [Nat] -> Nat
  unisonPat = cases
    $unison{{[a, b]}} -> a Nat.+ b
    _                 -> 0
```
