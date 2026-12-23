# JIT tests

Programs that exercise the parts of the runtime the JIT compiles. Each one is small and has a
known answer. The transcript is run with the JIT off and on, and the output must be the same.
See `docs/jit/implementation-plan.md`.

This transcript uses only builtins, so it runs in an empty codebase.

``` ucm :hide
scratch/main> builtins.mergeio
```

A few definitions the base library would normally provide.

``` unison :hide
(Nat.-) : Nat -> Nat -> Nat
(Nat.-) a b = Nat.drop a b

(Nat.==) : Nat -> Nat -> Boolean
(Nat.==) a b = Nat.eq a b

(Nat.<) : Nat -> Nat -> Boolean
(Nat.<) a b = Nat.lt a b

(Nat.>) : Nat -> Nat -> Boolean
(Nat.>) a b = Nat.gt a b

(Nat.<=) : Nat -> Nat -> Boolean
(Nat.<=) a b = Nat.lteq a b

(Nat.>=) : Nat -> Nat -> Boolean
(Nat.>=) a b = Nat.gteq a b
```

``` ucm :hide
scratch/main> update
```

## Arithmetic and loops

Self tail calls, arithmetic and comparisons on unboxed values.

``` unison
use Nat + - * / == < > <= >=

sumTo : Nat -> Nat
sumTo n =
  go acc i = if i > n then acc else go (acc + i) (i + 1)
  go 0 0

countDown : Nat -> Nat
countDown n = if n == 0 then 0 else countDown (n - 1)

collatz : Nat -> Nat
collatz n =
  go steps k =
    if k == 1 then steps
    else if Nat.mod k 2 == 0 then go (steps + 1) (k / 2)
    else go (steps + 1) (3 * k + 1)
  go 0 n

intLoop : Int -> Int
intLoop n =
  go acc i = if Int.gt i n then acc else go (acc Int.- i Int.* i) (i Int.+ +1)
  go +0 -10

floatLoop : Nat -> Float
floatLoop n =
  go acc i = if i == n then acc else go (acc Float.+ (Nat.toFloat i Float./ 2.0)) (i + 1)
  go 0.0 0

-- mutual recursion through tail calls to known functions
isEven : Nat -> Boolean
isEven n = if n == 0 then true else isOdd (n - 1)

isOdd : Nat -> Boolean
isOdd n = if n == 0 then false else isEven (n - 1)

> sumTo 1000000
> countDown 1000000
> collatz 27
> intLoop +10
> floatLoop 1000
> (isEven 100000, isOdd 100000)
> (Nat.shiftLeft 1 40, Nat.and 255 1023, Nat.xor 5 3, Nat.pow 3 20, 0 - 1)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + collatz   : Nat -> Nat
  + countDown : Nat -> Nat
  + floatLoop : Nat -> Float
  + intLoop   : Int -> Int
  + isEven    : Nat -> Boolean
  + isOdd     : Nat -> Boolean
  + sumTo     : Nat -> Nat

  Run `update` to apply these changes to your codebase.

    36 | > sumTo 1000000
           ⧩
           500000500000

    37 | > countDown 1000000
           ⧩
           0

    38 | > collatz 27
           ⧩
           111

    39 | > intLoop +10
           ⧩
           -770

    40 | > floatLoop 1000
           ⧩
           249750.0

    41 | > (isEven 100000, isOdd 100000)
           ⧩
           (true, false)

    42 | > (Nat.shiftLeft 1 40, Nat.and 255 1023, Nat.xor 5 3, Nat.pow 3 20, 0 - 1)
           ⧩
           (1099511627776, 255, 6, 3486784401, 0)
```

## Non-tail recursion

``` unison
use Nat + - * / == < > <= >=

fib : Nat -> Nat
fib n = if n < 2 then n else fib (n - 1) + fib (n - 2)

-- deep recursion: must not overflow the C stack
depth : Nat -> Nat
depth n = if n == 0 then 0 else 1 + depth (n - 1)

ackermann : Nat -> Nat -> Nat
ackermann m n =
  if m == 0 then n + 1
  else if n == 0 then ackermann (m - 1) 1
  else ackermann (m - 1) (ackermann m (n - 1))

-- mutual non-tail recursion across two definitions
evenDepth : Nat -> Nat
evenDepth n = if n == 0 then 0 else 1 + oddDepth (n - 1)

oddDepth : Nat -> Nat
oddDepth n = if n == 0 then 1 else 1 + evenDepth (n - 1)

-- three calls deep; only the innermost hands over to the interpreter
inner : Nat -> Nat
inner n = Text.size (Nat.toText n) + n

middle : Nat -> Nat
middle n = inner n + 1

outer : Nat -> Nat
outer n = middle n + 1

-- a call inside a `let` binding's own `let`: its frame is not the function's
letInBinding : Nat -> Nat
letInBinding n =
  x =
    y = inner n
    y + 1
  x * 2

> fib 20
> depth 1000000
> ackermann 2 10
> evenDepth 100001
> outer 41
> letInBinding 41
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + ackermann    : Nat -> Nat -> Nat
  + depth        : Nat -> Nat
  + evenDepth    : Nat -> Nat
  + fib          : Nat -> Nat
  + inner        : Nat -> Nat
  + letInBinding : Nat -> Nat
  + middle       : Nat -> Nat
  + oddDepth     : Nat -> Nat
  + outer        : Nat -> Nat

  Run `update` to apply these changes to your codebase.

    41 | > fib 20
           ⧩
           6765

    42 | > depth 1000000
           ⧩
           1000000

    43 | > ackermann 2 10
           ⧩
           23

    44 | > evenDepth 100001
           ⧩
           100002

    45 | > outer 41
           ⧩
           45

    46 | > letInBinding 41
           ⧩
           88
```

## Data: allocation and pattern matching

``` unison
use Nat + - * / == < > <= >=

structural type Cons a = Nil | Cons a (Cons a)

Cons.range : Nat -> Nat -> Cons Nat
Cons.range lo hi =
  go acc i = if i == lo then Cons.Cons i acc else go (Cons.Cons i acc) (i - 1)
  if hi <= lo then Cons.Nil else go Cons.Nil (hi - 1)

Cons.map : (a ->{g} b) -> Cons a ->{g} Cons b
Cons.map f = cases
  Cons.Nil -> Cons.Nil
  Cons.Cons h t -> Cons.Cons (f h) (Cons.map f t)

Cons.foldLeft : (b ->{g} a ->{g} b) -> b -> Cons a ->{g} b
Cons.foldLeft f z = cases
  Cons.Nil -> z
  Cons.Cons h t -> Cons.foldLeft f (f z h) t

Cons.size : Cons a -> Nat
Cons.size c = Cons.foldLeft (n _ -> n + 1) 0 c

structural type Tree = Leaf | Node Tree Nat Nat Tree

Tree.insert : Nat -> Nat -> Tree -> Tree
Tree.insert k v = cases
  Tree.Leaf -> Tree.Node Tree.Leaf k v Tree.Leaf
  Tree.Node l k2 v2 r ->
    if k < k2 then Tree.Node (Tree.insert k v l) k2 v2 r
    else if k > k2 then Tree.Node l k2 v2 (Tree.insert k v r)
    else Tree.Node l k v r

Tree.lookup : Nat -> Tree -> Optional Nat
Tree.lookup k = cases
  Tree.Leaf -> None
  Tree.Node l k2 v r ->
    if k < k2 then Tree.lookup k l
    else if k > k2 then Tree.lookup k r
    else Some v

Tree.size : Tree -> Nat
Tree.size = cases
  Tree.Leaf -> 0
  Tree.Node l _ _ r -> Tree.size l + 1 + Tree.size r

-- inserts keys in a scrambled order, so the tree is reasonably balanced
Tree.build : Nat -> Tree
Tree.build n =
  go t i =
    if i == n then t
    else go (Tree.insert (Nat.mod (i * 7919) 10007) i t) (i + 1)
  go Tree.Leaf 0

structural type Shape = Circle Nat | Rect Nat Nat | Tri Nat Nat Nat | Dot

area : Shape -> Nat
area = cases
  Shape.Circle r -> 3 * r * r
  Shape.Rect w h -> w * h
  Shape.Tri a b c -> a + b + c
  Shape.Dot -> 0

shapes : Nat -> Nat
shapes n =
  go acc i =
    if Nat.eq i n then acc
    else
      s = match Nat.mod i 4 with
        0 -> Shape.Circle i
        1 -> Shape.Rect i 2
        2 -> Shape.Tri i i i
        _ -> Shape.Dot
      go (acc + area s) (i + 1)
  go 0 0

-- sums a fresh list of n cells, k times: allocates far more than the
-- nursery, so it needs many collections while native code holds the loop
Cons.sum : Cons Nat -> Nat
Cons.sum = cases
  Cons.Nil -> 0
  Cons.Cons h t -> h + Cons.sum t

churn : Nat -> Nat -> Nat
churn k n =
  go i acc = if i == 0 then acc else go (i - 1) (acc + Cons.sum (Cons.range 0 n))
  go k 0

> Cons.size (Cons.range 0 100000)
> Cons.foldLeft (+) 0 (Cons.map (x -> x * 2) (Cons.range 0 1000))
> Tree.size (Tree.build 5000)
> (Tree.lookup 7919 (Tree.build 5000), Tree.lookup 10008 (Tree.build 5000))
> shapes 10000
> (1, "two", 3.0, ?4, +5, (6, 7))
> churn 40 50000
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural type Cons a
  + structural type Shape
  + structural type Tree

  + area          : Shape -> Nat
  + churn         : Nat -> Nat -> Nat
  + Cons.foldLeft : (b ->{g} a ->{g} b) -> b -> Cons a ->{g} b
  + Cons.map      : (a ->{g} b) -> Cons a ->{g} Cons b
  + Cons.range    : Nat -> Nat -> Cons Nat
  + Cons.size     : Cons a -> Nat
  + Cons.sum      : Cons Nat -> Nat
  + shapes        : Nat -> Nat
  + Tree.build    : Nat -> Tree
  + Tree.insert   : Nat -> Nat -> Tree -> Tree
  + Tree.lookup   : Nat -> Tree -> Optional Nat
  + Tree.size     : Tree -> Nat

  Run `update` to apply these changes to your codebase.

    88 | > Cons.size (Cons.range 0 100000)
           ⧩
           100000

    89 | > Cons.foldLeft (+) 0 (Cons.map (x -> x * 2) (Cons.range 0 1000))
           ⧩
           999000

    90 | > Tree.size (Tree.build 5000)
           ⧩
           5000

    91 | > (Tree.lookup 7919 (Tree.build 5000), Tree.lookup 10008 (Tree.build 5000))
           ⧩
           (Some 1, None)

    92 | > shapes 10000
           ⧩
           249912515000

    93 | > (1, "two", 3.0, ?4, +5, (6, 7))
           ⧩
           (1, "two", 3.0, ?4, +5, (6, 7))

    94 | > churn 40 50000
           ⧩
           49999000000
```

## Delayed data construction

Small constructors travel between a return and a match in stack slots
(`UNISON_OPTIMIZATIONS=wide`, Unison.Runtime.Wide): a constructor returned by an unknown
callee and matched by the caller, a state tuple threaded through calls, and
every way a value can escape, which boxes it.

``` unison
use Nat + - * / == < > <= >=

structural type Cons a = Nil | Cons a (Cons a)

Cons.fromList : [a] -> Cons a
Cons.fromList = cases
  [] -> Cons.Nil
  x +: xs -> Cons.Cons x (Cons.fromList xs)

Cons.toList : Cons a -> [a]
Cons.toList = cases
  Cons.Nil -> []
  Cons.Cons h t -> h +: Cons.toList t

-- the motivating case: an unknown f returns an Optional, matched at once
Cons.filterMap : (a ->{g} Optional b) -> Cons a ->{g} Cons b
Cons.filterMap f = cases
  Cons.Nil -> Cons.Nil
  Cons.Cons h t -> match f h with
    None -> Cons.filterMap f t
    Some b -> Cons.Cons b (Cons.filterMap f t)

Cons.head : Cons a -> Optional a
Cons.head = cases
  Cons.Nil -> None
  Cons.Cons h _ -> Some h

evens : Nat -> Optional Nat
evens n = if Nat.mod n 2 == 0 then Some (n * 10) else None

-- a state tuple returned by a non-tail call, matched later
step : Nat -> Nat -> (Nat, Nat)
step acc i = (acc + i, i + 1)

sumTo : Nat -> Nat
sumTo n =
  go acc i =
    if i > n then acc
    else
      p = step acc i
      match p with (acc', i') -> go acc' i'
  go 0 0

structural type Res = Ok Nat | Err Text

parse : Nat -> Res
parse n = if n < 100 then Res.Ok (n * 2) else Res.Err "too big"

results : [Nat] -> (Nat, Text)
results = cases
  [] -> (0, "")
  n +: ns -> match results ns with
    (oks, errs) -> match parse n with
      Res.Ok v -> (oks + v, errs)
      Res.Err e -> (oks, errs ++ e ++ ";")

-- a bound constructor that is only returned, and one that is matched and
-- then returned
pair : Nat -> (Nat, Nat)
pair n =
  p = (n, n + 1)
  p

both : Nat -> (Nat, Nat)
both n =
  p = (n, n * 3)
  match p with (a, b) -> if a < b then p else (b, a)

-- escapes: into a list, a closure, a reference, a constructor, a record,
-- a comparison, a hash, and twice on one path
escapeList : Nat -> [(Nat, Nat)]
escapeList n =
  p = step n 1
  [p, p]

escapeClosure : Nat -> '(Nat, Nat)
escapeClosure n =
  p = step n 2
  'p

escapeRef : Nat -> (Nat, Nat)
escapeRef n = Scope.run do
  r = Scope.ref (0, 0)
  p = step n 3
  Ref.write r p
  Ref.read r

escapeNested : Nat -> Optional (Nat, Nat)
escapeNested n =
  p = step n 4
  Some p

escapeRecord : Nat -> { p: (Nat, Nat), q: Optional Nat }
escapeRecord n = { p: step n 5, q: evens n }

escapeCompare : Nat -> (Boolean, Boolean, Int)
escapeCompare n =
  p = step n 6
  q = step n 6
  (p Universal.== q, p Universal.< (n, 0), Universal.compare p (step n 7))

escapeTwice : Nat -> (Nat, (Nat, Nat), (Nat, Nat))
escapeTwice n =
  p = step n 8
  first = match p with (a, _) -> a
  (first, p, p)

-- nullary constructors in flight and escaping
nullary : Nat -> (Optional Nat, [Optional Nat], Boolean)
nullary n =
  o = if n == 0 then None else Some n
  flag = match o with
    None -> false
    Some _ -> true
  (o, [o, None], flag)

-- a let-bound function value applied to pending arguments
same : a -> a
same a = a

adder : Nat -> (Nat -> Nat)
adder x =
  f = same (y -> x + y)
  f

applyAdder : Nat -> Nat -> Nat
applyAdder x y = adder x y

-- a continuation captured inside a frame that holds an unboxed pair, and
-- resumed twice
structural ability Ask where
  ask : Nat

twice : '{Ask} Nat -> Nat
twice body =
  h = cases
    { Ask.ask -> k } -> (handle k 1 with h) + (handle k 2 with h)
    { x } -> x
  handle !body with h

askPair : Nat -> Nat
askPair n =
  twice do
    p = step n 9
    a = Ask.ask
    match p with (acc, i) -> acc + i + a

> Cons.toList (Cons.filterMap evens (Cons.fromList [1, 2, 3, 4, 5, 6]))
> Cons.head (Cons.fromList [7, 8])
> Cons.head (Cons.fromList [])
> sumTo 100
> results [1, 200, 3, 400]
> pair 5
> both 5
> both 0
> escapeList 1
> !(escapeClosure 1)
> escapeRef 1
> escapeNested 1
> escapeRecord 2
> escapeCompare 3
> escapeTwice 4
> nullary 0
> nullary 5
> applyAdder 3 4
> askPair 10
> Universal.murmurHashUntyped (step 1 2) == Universal.murmurHashUntyped (3, 3)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural ability Ask
  + structural type Cons a
  + structural type Res

  + adder          : Nat -> Nat -> Nat
  + applyAdder     : Nat -> Nat -> Nat
  + askPair        : Nat -> Nat
  + both           : Nat -> (Nat, Nat)
  + Cons.filterMap : (a ->{g} Optional b) -> Cons a ->{g} Cons b
  + Cons.fromList  : [a] -> Cons a
  + Cons.head      : Cons a -> Optional a
  + Cons.toList    : Cons a -> [a]
  + escapeClosure  : Nat -> '(Nat, Nat)
  + escapeCompare  : Nat -> (Boolean, Boolean, Int)
  + escapeList     : Nat -> [(Nat, Nat)]
  + escapeNested   : Nat -> Optional (Nat, Nat)
  + escapeRecord   : Nat -> {p: (Nat, Nat), q: Optional Nat}
  + escapeRef      : Nat -> (Nat, Nat)
  + escapeTwice    : Nat -> (Nat, (Nat, Nat), (Nat, Nat))
  + evens          : Nat -> Optional Nat
  + nullary        : Nat
                     -> (Optional Nat, [Optional Nat], Boolean)
  + pair           : Nat -> (Nat, Nat)
  + parse          : Nat -> Res
  + results        : [Nat] -> (Nat, Text)
  + same           : a -> a
  + step           : Nat -> Nat -> (Nat, Nat)
  + sumTo          : Nat -> Nat
  + twice          : '{Ask} Nat -> Nat

  Run `update` to apply these changes to your codebase.

    148 | > Cons.toList (Cons.filterMap evens (Cons.fromList [1, 2, 3, 4, 5, 6]))
            ⧩
            [20, 40, 60]

    149 | > Cons.head (Cons.fromList [7, 8])
            ⧩
            Some 7

    150 | > Cons.head (Cons.fromList [])
            ⧩
            None

    151 | > sumTo 100
            ⧩
            5050

    152 | > results [1, 200, 3, 400]
            ⧩
            (8, "too big;too big;")

    153 | > pair 5
            ⧩
            (5, 6)

    154 | > both 5
            ⧩
            (5, 15)

    155 | > both 0
            ⧩
            (0, 0)

    156 | > escapeList 1
            ⧩
            [(2, 2), (2, 2)]

    157 | > !(escapeClosure 1)
            ⧩
            (3, 3)

    158 | > escapeRef 1
            ⧩
            (4, 4)

    159 | > escapeNested 1
            ⧩
            Some (5, 5)

    160 | > escapeRecord 2
            ⧩
            {p: (7, 6), q: Some 20}

    161 | > escapeCompare 3
            ⧩
            (true, false, -1)

    162 | > escapeTwice 4
            ⧩
            (12, (12, 9), (12, 9))

    163 | > nullary 0
            ⧩
            (None, [None, None], false)

    164 | > nullary 5
            ⧩
            (Some 5, [Some 5, None], true)

    165 | > applyAdder 3 4
            ⧩
            7

    166 | > askPair 10
            ⧩
            61

    167 | > Universal.murmurHashUntyped (step 1 2) == Universal.murmurHashUntyped (3, 3)
            ⧩
            true
```

## Small constructors passed to calls

A small constructor the caller holds unboxed (the result of a call, or a
let) is boxed at the call that takes it, once, so two callees given the
same value share one object; the callee matches on the object as usual.
The same through a function value, a partial application, a local loop
whose state is a tuple, and a request raised inside the callee. (The
section was written for workers that took such an argument as its slots,
built and reverted on 2026-10-28, `JIT/benchmarks/2026-10-28-wide-arguments.md`;
the cases stand on their own.)

``` unison
use Nat + - * / == < > <= >=

structural type Cons a = Nil | Cons a (Cons a)

Cons.fromList : [a] -> Cons a
Cons.fromList = cases
  [] -> Cons.Nil
  x +: xs -> Cons.Cons x (Cons.fromList xs)

-- returns a small constructor, so the call delivers a wide value
Cons.head : Cons a -> Optional a
Cons.head = cases
  Cons.Nil -> None
  Cons.Cons h _ -> Some h

-- matched only: wide
isNone : Optional a -> Boolean
isNone = cases
  None -> true
  Some _ -> false

-- matched, then returned on one path: wide (a return is not an escape)
orZero : Optional Nat -> Nat
orZero = cases
  None -> 0
  Some n -> n

-- escapes into a list on one path: boxed, the caller boxes
keep : Optional Nat -> [Optional Nat]
keep = cases
  None -> []
  o -> [o]

-- a local loop whose state is a pair, matched each round
countdown : Nat -> Nat
countdown n =
  go st = match st with
    (acc, 0) -> acc
    (acc, i) -> go (acc + i, i - 1)
  go (0, n)

-- two callees given the same wide value, one taking it boxed
both : Nat -> (Boolean, [Optional Nat], Nat)
both n =
  o = Cons.head (Cons.fromList [n])
  (isNone o, keep o, orZero o)

-- an unknown call reaches the boxed entry
applyTo : (Optional Nat ->{g} r) -> Optional Nat ->{g} r
applyTo f o = f o

-- a request inside a worker, with the wide argument live across it
structural ability Ask where
  ask : Nat

askOr : Optional Nat ->{Ask} Nat
askOr = cases
  None -> Ask.ask
  Some n -> n + Ask.ask

withTwo : '{Ask} a -> a
withTwo c = handle c() with cases
  { r } -> r
  { Ask.ask -> k } -> handle k 2 with cases
    { r } -> r
    { Ask.ask -> k } -> withTwo '(k 2)

wideArgs : (Boolean, Boolean, Nat, [Optional Nat], Nat, (Boolean, [Optional Nat], Nat), Boolean, Nat, [Boolean], Nat, Nat)
wideArgs =
  xs = Cons.fromList [5, 6]
  (isNone (Cons.head xs),
   isNone (Cons.head (Cons.fromList [])),
   orZero (Cons.head xs),
   keep (Cons.head xs),
   countdown 10,
   both 7,
   applyTo isNone (Cons.head xs),
   applyTo orZero None,
   List.map isNone [Some 1, None],
   withTwo '(askOr (Cons.head xs)),
   withTwo '(askOr None))

> wideArgs
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural ability Ask
  + structural type Cons a

  + applyTo       : (Optional Nat ->{g} r)
                    -> Optional Nat
                    ->{g} r
  + askOr         : Optional Nat ->{Ask} Nat
  + both          : Nat -> (Boolean, [Optional Nat], Nat)
  + Cons.fromList : [a] -> Cons a
  + Cons.head     : Cons a -> Optional a
  + countdown     : Nat -> Nat
  + isNone        : Optional a -> Boolean
  + keep          : Optional Nat -> [Optional Nat]
  + orZero        : Optional Nat -> Nat
  + wideArgs      : ( Boolean,
                      Boolean,
                      Nat,
                      [Optional Nat],
                      Nat,
                      (Boolean, [Optional Nat], Nat),
                      Boolean,
                      Nat,
                      [Boolean],
                      Nat,
                      Nat)
  + withTwo       : '{Ask} a -> a

  Run `update` to apply these changes to your codebase.

    83 | > wideArgs
           ⧩
           ( false
           , true
           , 5
           , [Some 5]
           , 55
           , (false, [Some 7], 7)
           , false
           , 0
           , [false, true]
           , 7
           , 2
           )
```

## Loop state exploded

A function whose every call in its batch passes a constructor built for the
call, and whose body only takes it apart, takes the fields as parameters
(`Unison.Runtime.MCode.Explode`): a loop whose state is a tuple or a record
allocates nothing per round. Callers the batch cannot see, a function value
or a later definition, go through the entry, which unpacks and calls the
worker.

``` unison
use Nat + - * == < 

-- a tuple state, nested as tuples are
sumTo : Nat -> Nat
sumTo n =
  go st = match st with
    (acc, i) -> if i == n then acc else go (acc + i, i + 1)
  go (0, 0)

-- a record-like constructor with three fields
structural type Pos = Pos Nat Nat Nat

walk : Nat -> Pos
walk n =
  go st = match st with
    Pos i line col ->
      if i == n then st
      else if Nat.mod i 10 == 0 then go (Pos (i + 1) (line + 1) 0)
      else go (Pos (i + 1) line (col + 1))
  go (Pos 0 0 0)

-- the state escapes on one path (returned): the position stays plain
-- and the loop is correct either way
lastPair : Nat -> (Nat, Nat)
lastPair n =
  go st = match st with
    (a, b) -> if a == n then st else go (a + 1, b * 2)
  go (0, 1)

-- two functions calling each other with a tuple
ping : (Nat, Nat) -> Nat
ping = cases (a, b) -> if a == 0 then b else pong (a - 1, b + 1)

pong : (Nat, Nat) -> Nat
pong = cases (a, b) -> if a == 0 then b + 100 else ping (a - 1, b + 2)

-- a call that passes a variable rather than a constructor it built:
-- the position is plain for every caller
through : (Nat, Nat) -> Nat
through p = ping p

-- a function value reaches the entry
applyTo : ((Nat, Nat) ->{g} r) -> (Nat, Nat) ->{g} r
applyTo f p = f p

-- the state is also used after the call: the constructor is still built
keepState : Nat -> ((Nat, Nat), Nat)
keepState n =
  st = (n, n + 1)
  (st, ping st)

-- a request inside the worker, with the exploded state live across it
structural ability Ask where
  ask : Nat

askLoop : Nat ->{Ask} Nat
askLoop n =
  go st = match st with
    (acc, i) -> if i == n then acc else go (acc + Ask.ask, i + 1)
  go (0, 0)

withTwo : '{Ask} a -> a
withTwo c = handle c() with cases
  { r } -> r
  { Ask.ask -> k } -> handle k 2 with cases
    { r } -> r
    { Ask.ask -> k } -> withTwo '(k 2)

-- a record state, stepped by updates and read by a getter and a pattern
cursor : Nat -> Nat
cursor n =
  go : { i: Nat, line: Nat, col: Nat } -> Nat
  go st = if st@i == n then st@line * 1000 + st@col
          else if Nat.mod (st@i) 10 == 0 then go (((st@i.set (st@i + 1))@line.set (st@line + 1))@col.set 0)
          else go ((st@i.set (st@i + 1))@col.set (st@col + 1))
  go { i: 0, line: 0, col: 0 }

-- a sum state: one worker per constructor, mutually recursive
sumState : Nat -> Nat
sumState n =
  go st = match st with
    Left acc -> if acc == n then acc else go (Right (acc + 1))
    Right acc -> go (Left (acc + 1))
  go (Left 0)

-- the sum is built in the branches of a match and passed at once
branchy : Nat -> Nat
branchy n =
  go st = match st with
    None -> 0
    Some i -> i + go (if i == n then None else Some (i + 1))
  go (Some 0)

-- a state machine with a nullary stop state and a two-field running state
structural type Machine = Running Nat Nat | Stopped

machine : Nat -> Nat
machine n =
  step st = match st with
    Machine.Stopped -> 0
    Machine.Running i acc -> if i == n then acc else step (if Nat.mod i 7 == 6 then Machine.Stopped else Machine.Running (i + 1) (acc + i))
  step (Machine.Running 0 0)

-- the record is returned on one path: plain
cursorEnd : Nat -> { i: Nat, acc: Nat }
cursorEnd n =
  go : { i: Nat, acc: Nat } -> { i: Nat, acc: Nat }
  go st = match st with { i: i, acc: acc } -> if i == n then st else go { i: i + 1, acc: acc + i }
  go { i: 0, acc: 0 }

exploded : (Nat, Pos, (Nat, Nat), Nat, Nat, Nat, Nat, ((Nat, Nat), Nat), Nat, Nat, { i: Nat, acc: Nat }, Nat, Nat, Nat, Nat)
exploded =
  (sumTo 100,
   walk 25,
   lastPair 5,
   ping (7, 0),
   pong (6, 0),
   through (4, 1),
   applyTo ping (3, 3),
   keepState 9,
   withTwo '(askLoop 5),
   cursor 25,
   cursorEnd 5,
   sumState 10,
   branchy 10,
   machine 5,
   machine 100)

> exploded
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural ability Ask
  + structural type Machine
  + structural type Pos

  + applyTo   : ((Nat, Nat) ->{g} r) -> (Nat, Nat) ->{g} r
  + askLoop   : Nat ->{Ask} Nat
  + branchy   : Nat -> Nat
  + cursor    : Nat -> Nat
  + cursorEnd : Nat -> {acc: Nat, i: Nat}
  + exploded  : ( Nat,
                  Pos,
                  (Nat, Nat),
                  Nat,
                  Nat,
                  Nat,
                  Nat,
                  ((Nat, Nat), Nat),
                  Nat,
                  Nat,
                  {acc: Nat, i: Nat},
                  Nat,
                  Nat,
                  Nat,
                  Nat)
  + keepState : Nat -> ((Nat, Nat), Nat)
  + lastPair  : Nat -> (Nat, Nat)
  + machine   : Nat -> Nat
  + ping      : (Nat, Nat) -> Nat
  + pong      : (Nat, Nat) -> Nat
  + sumState  : Nat -> Nat
  + sumTo     : Nat -> Nat
  + through   : (Nat, Nat) -> Nat
  + walk      : Nat -> Pos
  + withTwo   : '{Ask} a -> a

  Run `update` to apply these changes to your codebase.

    129 | > exploded
            ⧩
            ( 4950
            , Pos 25 3 4
            , (5, 32)
            , 110
            , 109
            , 7
            , 107
            , ((9, 10), 123)
            , 10
            , 3004
            , {acc: 10, i: 5}
            , 10
            , 55
            , 10
            , 0
            )
```

## Results exploded

A function whose every tail builds a product gets a worker that yields the
product's leaves as several values (`Unison.Runtime.MCode.Explode`), and a
caller of the batch that takes the result apart at once calls that worker
instead of the entry: a loop and its step function exchange a tuple with
nothing allocated in either direction. A result that escapes, a function
value and a later definition get the product from the entry as before.

``` unison
use Nat + - * == < >

-- a pair, nested as tuples are
step : Nat -> Nat -> (Nat, Nat)
step acc i = (acc + i, i + 1)

stateLoop : Nat -> Nat
stateLoop n =
  go acc i =
    if i > n then acc
    else match step acc i with (acc', i') -> go acc' i'
  go 0 0

-- a record result, matched and read by field
type Cursor = { line : Nat, col : Nat }

advance : Cursor -> Nat -> Cursor
advance c ch = if ch == 10 then Cursor (line c + 1) 0 else Cursor (line c) (col c + 1)

lines : Nat -> Nat
lines n =
  go c i =
    if i == n then line c
    else match advance c (Nat.mod i 7 + 5) with Cursor l k -> go (Cursor l k) (i + 1)
  go (Cursor 0 0) 0

cols : Nat -> Nat
cols n =
  go c i = if i == n then col c else go (advance c (Nat.mod i 7 + 5)) (i + 1)
  go (Cursor 0 0) 0

-- a result that escapes keeps the entry
escaping : Nat -> [(Nat, Nat)]
escaping n = List.map (i -> step i i) [n, n + 1, n + 2]

-- a result with only a field read, through a function the optimizer inlines
fst1 : (Nat, Nat) -> Nat
fst1 = cases (a, _) -> a

firstOnly : Nat -> Nat
firstOnly n = fst1 (step n n)

-- a result passed straight to a loop whose state is exploded
loopPair : (Nat, Nat) -> Nat
loopPair = cases
  (acc, i) -> if i == 0 then acc else loopPair (acc + i, i - 1)

viaExploded : Nat -> Nat
viaExploded n = loopPair (step 0 n)

-- a tail call of another function returning the same product
stepTwice : Nat -> Nat -> (Nat, Nat)
stepTwice acc i = if i > 1000000 then (acc, i) else step (acc + 2) i

twiceLoop : Nat -> Nat
twiceLoop n =
  go acc i = if i > n then acc else match stepTwice acc i with (a, j) -> go (a + 1) j
  go 0 0

-- a product with a nested product and a unit, taken apart to the leaves,
-- and with the inner product used as a whole
nested : Nat -> ((Nat, Nat), Nat)
nested i = ((i, i + 1), i + 2)

nestedLoop : Nat -> Nat
nestedLoop n =
  go acc i =
    if i > n then acc
    else match nested i with ((a, b), c) -> go (acc + a + b + c) (i + 1)
  go 0 0

nestedWhole : Nat -> Nat
nestedWhole n =
  go acc i =
    if i > n then acc
    else match nested i with (ab, c) -> go (acc + fst1 ab + c) (i + 1)
  go 0 0

-- a result matched twice, and once without an arm for its constructor shape
twiceMatched : Nat -> Nat
twiceMatched n =
  p = step n n
  a = match p with (x, _) -> x
  b = match p with (_, y) -> y
  a + b

-- different products on different paths keep the entry
either : Nat -> Either Nat Nat
either n = if n == 0 then Left n else Right n

eitherLoop : Nat -> Nat
eitherLoop n =
  go acc i = if i > n then acc else match either i with
    Left x -> go (acc + x) (i + 1)
    Right y -> go (acc + y * 2) (i + 1)
  go 0 0

-- a function value and a partial application get the product
applied : Nat -> (Nat, Nat)
applied = step 5

results =
  (stateLoop 100,
   lines 100,
   cols 100,
   List.size (escaping 10),
   firstOnly 7,
   viaExploded 100,
   twiceLoop 100,
   nestedLoop 100,
   nestedWhole 100,
   twiceMatched 21,
   eitherLoop 10,
   applied 6,
   List.map (f -> f 10) (List.map step [1, 2]))

> results
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type Cursor

  + advance            : Cursor -> Nat -> Cursor
  + applied            : Nat -> (Nat, Nat)
  + cols               : Nat -> Nat
  + Cursor.col         : Cursor -> Nat
  + Cursor.col.modify  : (Nat ->{g} Nat) -> Cursor ->{g} Cursor
  + Cursor.col.set     : Nat -> Cursor -> Cursor
  + Cursor.line        : Cursor -> Nat
  + Cursor.line.modify : (Nat ->{g} Nat) -> Cursor ->{g} Cursor
  + Cursor.line.set    : Nat -> Cursor -> Cursor
  + either             : Nat -> Either Nat Nat
  + eitherLoop         : Nat -> Nat
  + escaping           : Nat -> [(Nat, Nat)]
  + firstOnly          : Nat -> Nat
  + fst1               : (Nat, Nat) -> Nat
  + lines              : Nat -> Nat
  + loopPair           : (Nat, Nat) -> Nat
  + nested             : Nat -> ((Nat, Nat), Nat)
  + nestedLoop         : Nat -> Nat
  + nestedWhole        : Nat -> Nat
  + results            : ( Nat,
                           Nat,
                           Nat,
                           Nat,
                           Nat,
                           Nat,
                           Nat,
                           Nat,
                           Nat,
                           Nat,
                           Nat,
                           (Nat, Nat),
                           [(Nat, Nat)])
  + stateLoop          : Nat -> Nat
  + step               : Nat -> Nat -> (Nat, Nat)
  + stepTwice          : Nat -> Nat -> (Nat, Nat)
  + twiceLoop          : Nat -> Nat
  + twiceMatched       : Nat -> Nat
  + viaExploded        : Nat -> Nat

  Run `update` to apply these changes to your codebase.

    117 | > results
            ⧩
            ( 5050
            , 14
            , 3
            , 3
            , 14
            , 5251
            , 5353
            , 15453
            , 10302
            , 64
            , 110
            , (11, 7)
            , [(11, 11), (12, 11)]
            )
```

## Known constructors and case of case

A product or sum built and matched in the same body is matched where it is
built (`Unison.Runtime.MCode.Explode`, design.md "Known constructors and
case of case"): the let is dropped and the arm's variables are the fields,
so a match on several arguments at once, which builds a tuple, allocates
nothing and tests no tag. A match on the value of a match whose every tail
builds a constructor is moved into those tails, each outer arm as a join
point of the group that the tails call with the fields; an arm that is a
single expression is copied instead. Every optimization setting computes
the same results.

``` unison
use Nat + - * == < >

-- a match on two arguments at once, with a guard and a default row
classify : Nat -> Nat -> Text
classify a b = match (a, b) with
  (0, _) -> "zero first"
  (_, 0) -> "zero second"
  (x, y) | x == y -> "equal"
  _ -> "other"

countPairs : Nat -> Nat
countPairs n =
  go acc i =
    if i == n then acc
    else match (Nat.mod i 3, Nat.mod i 5) with
      (0, 0) -> go (acc + 3) (i + 1)
      (0, _) -> go (acc + 1) (i + 1)
      (_, 0) -> go (acc + 2) (i + 1)
      _ -> go acc (i + 1)
  go 0 0

-- a sum built and matched at once, and one whose constructor has no arm
knownSum : Nat -> Nat
knownSum i =
  e = if i > 2 then Left i else Right (i + 1)
  match e with
    Left a -> a * 2
    Right b -> b * 3

defaultOnly : Nat -> Nat
defaultOnly i =
  p = Some i
  match p with
    None -> 0
    _ -> i + 1

-- the product still used after the match keeps its let
keepPair : Nat -> (Nat, Nat)
keepPair n =
  p = (n, n + 1)
  match p with (a, b) -> if a + b > 10 then p else (b, a)

-- an Optional built in the branches of a match and matched at once: the
-- outer arms become join points, called from the branch that builds each
-- constructor
optLoop : Nat -> Nat
optLoop n =
  go acc i =
    if i == n then acc
    else
      p = if Nat.mod i 2 == 0 then Some i else None
      match p with
        Some k -> go (acc + k) (i + 1)
        None -> go acc (i + 1)
  go 0 0

-- a tail that names a product built earlier
viaVar : Nat -> Nat
viaVar i =
  some = Some (i + 2)
  p = if i > 2 then some else None
  match p with
    Some k -> k * 2
    None -> 1

-- arms with lets of their own, a leaf arm that is copied, and a default
-- arm shared by two constructors
structural type Shape = Circle Nat | Rect Nat Nat | Tri Nat Nat Nat

area : Nat -> Nat
area i =
  s = if Nat.mod i 3 == 0 then Circle i
      else if Nat.mod i 3 == 1 then Rect i (i + 1)
      else Tri i i i
  match s with
    Circle r ->
      sq = r * r
      sq * 3
    Rect w h -> w * h
    _ ->
      t = i * 2
      t + 1

areaSum : Nat -> Nat
areaSum n =
  go acc i = if i == n then acc else go (acc + area i) (i + 1)
  go 0 0

-- a site inside an arm of another site
nestedCase : Nat -> Nat
nestedCase i =
  p = if i > 5 then Some i else None
  match p with
    Some k ->
      q = if k > 7 then Left k else Right (k + 1)
      match q with
        Left a -> a * 2
        Right b ->
          c = b + 3
          c * 4
    None -> 0

-- a site inside a let's binding
inBinding : Nat -> Nat
inBinding i =
  r =
    p = if i > 3 then Some (i + 1) else None
    match p with
      Some k ->
        m = k * 2
        m + 1
      None -> 7
  r + i

-- a site inside the copied arm of another: the outer pair is built by a
-- binding with lets of its own and one tail, so its arm is copied with
-- its variables renamed to the fields, and the inner site's join point
-- reads two of them (a library shape; the join point named the arm's
-- variable instead of the field until 2026-11-02)
innerUsesOuter : Nat -> Nat
innerUsesOuter i =
  p =
    a = i + 1
    b = a * 2
    (a, b)
  match p with (x, y) ->
    q = if y > 10 then Some x else if y > 4 then Some y else None
    match q with
      Some k ->
        m = k + x
        m * y
      None -> x

-- a record literal matched, and one updated and then matched
type Point = { px : Nat, py : Nat }

recMatch : Nat -> Nat
recMatch i =
  c = Point i (i + 1)
  match c with Point x y -> x + y

anonMatch : Nat -> Nat
anonMatch i =
  c = { x: i, y: i + 1 }
  d = c@x.set (i * 10)
  d@x + d@y

results =
  ( List.map (cases (a, b) -> classify a b) [(0, 5), (5, 0), (4, 4), (1, 2)],
    countPairs 100,
    List.map knownSum [1, 5],
    defaultOnly 3,
    keepPair 7,
    keepPair 3,
    optLoop 100,
    List.map viaVar [1, 9],
    areaSum 30,
    List.map nestedCase [2, 6, 9],
    List.map inBinding [2, 5],
    List.map innerUsesOuter [1, 2, 6],
    recMatch 4,
    anonMatch 4 )

> results
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type Point
  + structural type Shape

  + anonMatch       : Nat -> Nat
  + area            : Nat -> Nat
  + areaSum         : Nat -> Nat
  + classify        : Nat -> Nat -> Text
  + countPairs      : Nat -> Nat
  + defaultOnly     : Nat -> Nat
  + inBinding       : Nat -> Nat
  + innerUsesOuter  : Nat -> Nat
  + keepPair        : Nat -> (Nat, Nat)
  + knownSum        : Nat -> Nat
  + nestedCase      : Nat -> Nat
  + optLoop         : Nat -> Nat
  + Point.px        : Point -> Nat
  + Point.px.modify : (Nat ->{g} Nat) -> Point ->{g} Point
  + Point.px.set    : Nat -> Point -> Point
  + Point.py        : Point -> Nat
  + Point.py.modify : (Nat ->{g} Nat) -> Point ->{g} Point
  + Point.py.set    : Nat -> Point -> Point
  + recMatch        : Nat -> Nat
  + results         : ( [Text],
                        Nat,
                        [Nat],
                        Nat,
                        (Nat, Nat),
                        (Nat, Nat),
                        Nat,
                        [Nat],
                        Nat,
                        [Nat],
                        [Nat],
                        [Nat],
                        Nat,
                        Nat)
  + viaVar          : Nat -> Nat

  Run `update` to apply these changes to your codebase.

    164 | > results
            ⧩
            ( ["zero first", "zero second", "equal", "other"]
            , 74
            , [6, 10]
            , 4
            , (7, 8)
            , (4, 3)
            , 2450
            , [1, 22]
            , 11005
            , [0, 40, 18]
            , [9, 18]
            , [2, 54, 196]
            , 9
            , 45
            )
```

## Calls to function values

``` unison
use Nat + - * / == < > <= >=

applyN : Nat -> (a ->{g} a) -> a ->{g} a
applyN n f a = if n == 0 then a else applyN (n - 1) f (f a)

compose : (b ->{g} c) -> (a ->{g} b) -> a ->{g} c
compose f g a = f (g a)

add3 : Nat -> Nat -> Nat -> Nat
add3 a b c = a + b + c

-- a closure that captures a variable
adder : Nat -> (Nat -> Nat)
adder k = x -> x + k

-- too few arguments, then the rest
partial : Nat
partial =
  f = add3 1
  g = f 2
  g 3

-- too many arguments: `pick` takes one argument and returns a function
pick : Boolean -> (Nat -> Nat -> Nat)
pick b = if b then (Nat.+) else (Nat.*)

> applyN 100000 (x -> x + 3) 0
> applyN 1000 (adder 7) 1
> applyN 10 (compose (adder 1) (x -> x * 2)) 1
> partial
> (pick true 6 7, pick false 6 7)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + add3    : Nat -> Nat -> Nat -> Nat
  + adder   : Nat -> Nat -> Nat
  + applyN  : Nat -> (a ->{g} a) -> a ->{g} a
  + compose : (b ->{g} c) -> (a ->{g} b) -> a ->{g} c
  + partial : Nat
  + pick    : Boolean -> Nat -> Nat -> Nat

  Run `update` to apply these changes to your codebase.

    27 | > applyN 100000 (x -> x + 3) 0
           ⧩
           300000

    28 | > applyN 1000 (adder 7) 1
           ⧩
           7001

    29 | > applyN 10 (compose (adder 1) (x -> x * 2)) 1
           ⧩
           2047

    30 | > partial
           ⧩
           6

    31 | > (pick true 6 7, pick false 6 7)
           ⧩
           (13, 42)
```

## Builtins implemented in Haskell

Lists, text and bytes are handled by the interpreter, in the middle of compiled code.

``` unison
use Nat + - * / == < > <= >=

listSum : [Nat] -> Nat
listSum = cases
  [] -> 0
  h +: t -> h + listSum t

listRange : Nat -> [Nat]
listRange n =
  go acc i = if i == n then acc else go (acc :+ i) (i + 1)
  go [] 0

listRev : [a] -> [a]
listRev xs =
  go acc = cases
    [] -> acc
    init :+ last -> go (acc :+ last) init
  go [] xs

lastTwo : [Nat] -> Nat
lastTwo = cases
  _ ++ [a, b] -> a + b
  _ -> 0

textLoop : Nat -> Text
textLoop n =
  go acc i = if i == n then acc else go (acc Text.++ Nat.toText i) (i + 1)
  go "" 0

> listSum (listRange 1000)
> listRev (listRange 10)
> lastTwo (listRange 100)
> List.size (listRange 100000)
> textLoop 20
> Text.size (textLoop 1000)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + lastTwo   : [Nat] -> Nat
  + listRange : Nat -> [Nat]
  + listRev   : [a] -> [a]
  + listSum   : [Nat] -> Nat
  + textLoop  : Nat -> Text

  Run `update` to apply these changes to your codebase.

    30 | > listSum (listRange 1000)
           ⧩
           499500

    31 | > listRev (listRange 10)
           ⧩
           [9, 8, 7, 6, 5, 4, 3, 2, 1, 0]

    32 | > lastTwo (listRange 100)
           ⧩
           197

    33 | > List.size (listRange 100000)
           ⧩
           100000

    34 | > textLoop 20
           ⧩
           "012345678910111213141516171819"

    35 | > Text.size (textLoop 1000)
           ⧩
           2890
```

## Abilities and continuations

These run in the interpreter. Compiled code has to hand over to it and take control back
correctly.

``` unison
use Nat + - * / == < > <= >=

structural ability Counter where
  next : Nat

structural ability Abort where
  abort : a

structural ability Choose where
  choose : Boolean

runCounter : Nat -> '{Counter, g} a ->{g} a
runCounter start thunk =
  h : Nat -> Request {Counter} a -> a
  h n = cases
    { a } -> a
    { Counter.next -> k } -> handle k n with h (n + 1)
  handle !thunk with h start

runAbort : '{Abort, g} a ->{g} Optional a
runAbort thunk =
  h : Request {Abort} a -> Optional a
  h = cases
    { a } -> Some a
    { Abort.abort -> _ } -> None
  handle !thunk with h

-- resumes each continuation twice
runChoose : '{Choose, g} a ->{g} [a]
runChoose thunk =
  h : Request {Choose} a -> [a]
  h = cases
    { a } -> [a]
    { Choose.choose -> k } -> (handle k true with h) List.++ (handle k false with h)
  handle !thunk with h

-- an ability operation below several frames of ordinary recursion
sumNext : Nat ->{Counter} Nat
sumNext n = if n == 0 then 0 else Counter.next + sumNext (n - 1)

findFirst : Nat -> Nat ->{Abort} Nat
findFirst target i =
  if i > 1000 then Abort.abort
  else if i * i == target then i
  else findFirst target (i + 1)

bits : Nat ->{Choose} Nat
bits n =
  if n == 0 then 0
  else
    b = if Choose.choose then 1 else 0
    b + 2 * bits (n - 1)

-- a non-tail call whose callee performs an operation: the caller's frame is
-- captured by the handler and resumed twice
pick : Nat ->{Choose} Nat
pick n = if Choose.choose then n else n + 1

addPicked : Nat ->{Choose} Nat
addPicked n =
  x = pick n
  x + 100

-- inline bindings (an `if` bound by a `let`), one of which performs an
-- operation from inside the binding
picky : Nat ->{Choose} Nat
picky n =
  x = if n == 0 then 1 else n
  y = if x > 10 then Nat.drop x 10 else x + 100
  z = if Choose.choose then y else x
  x + y + z

> runCounter 0 '(sumNext 1000)
> (runAbort '(findFirst 144 0), runAbort '(findFirst 145 0))
> runChoose '(bits 3)
> runCounter 10 '(runChoose '(Counter.next + bits 2))
> runChoose '(addPicked 5)
> (runChoose '(picky 5), runChoose '(picky 50))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural ability Abort
  + structural ability Choose
  + structural ability Counter

  + addPicked  : Nat ->{Choose} Nat
  + bits       : Nat ->{Choose} Nat
  + findFirst  : Nat -> Nat ->{Abort} Nat
  + pick       : Nat ->{Choose} Nat
  + picky      : Nat ->{Choose} Nat
  + runAbort   : '{g, Abort} a ->{g} Optional a
  + runChoose  : '{g, Choose} a ->{g} [a]
  + runCounter : Nat -> '{g, Counter} a ->{g} a
  + sumNext    : Nat ->{Counter} Nat

  Run `update` to apply these changes to your codebase.

    73 | > runCounter 0 '(sumNext 1000)
           ⧩
           499500

    74 | > (runAbort '(findFirst 144 0), runAbort '(findFirst 145 0))
           ⧩
           (Some 12, None)

    75 | > runChoose '(bits 3)
           ⧩
           [7, 3, 5, 1, 6, 2, 4, 0]

    76 | > runCounter 10 '(runChoose '(Counter.next + bits 2))
           ⧩
           [13, 11, 12, 10]

    77 | > runChoose '(addPicked 5)
           ⧩
           [105, 106]

    78 | > (runChoose '(picky 5), runChoose '(picky 50))
           ⧩
           ([215, 115], [130, 140])
```

An affine handler (one that resumes the continuation at most once, in tail position) runs
natively: the request finds the handler in the environment and calls it like any function,
and the handler's case returns the value to the requester ("Ability requests" in internals.md).
Requests with fields, in a let and in tail position; the same ability handled twice; a handler
whose case performs an outer ability's operation, and one whose case raises an exception; a
handler installed per iteration.

``` unison
use Nat + - * / == < > <= >=

structural ability Counter where
  next : Nat

structural ability Store a where
  get : a
  put : a -> ()

runCounter : Nat -> '{Counter, g} a ->{g} a
runCounter start thunk =
  h : Nat -> Request {Counter} a -> a
  h n = cases
    { a } -> a
    { Counter.next -> k } -> handle k n with h (n + 1)
  handle !thunk with h start

runStore : s -> '{Store s, g} a ->{g} a
runStore s thunk =
  h : s -> Request {Store s} a -> a
  h s = cases
    { a } -> a
    { Store.get -> k } -> handle k s with h s
    { Store.put s' -> k } -> handle k () with h s'
  handle !thunk with h s

-- a request in a let and one in tail position
loopStore : Nat ->{Store Nat} Nat
loopStore n = if n == 0 then Store.get else
  Store.put (Store.get + 1)
  loopStore (n - 1)

-- the same ability handled twice: the inner handler shadows the outer
nested : '{Store Nat} Nat
nested _ =
  Store.put 5
  inner = runStore 2 '(Store.get + Store.get)
  inner + Store.get

-- a handler whose case performs an operation of an outer ability
countingStore : s -> '{Store s, Counter, g} a ->{Counter, g} a
countingStore s thunk =
  h : s -> Request {Store s} a ->{Counter} a
  h s = cases
    { a } -> a
    { Store.get -> k } -> handle k s with h s
    { Store.put s' -> k } ->
      _ = Counter.next
      handle k () with h s'
  handle !thunk with h s

-- a handler whose case raises an exception
boundedStore : Nat -> '{Store Nat, g} a ->{Exception, g} a
boundedStore s thunk =
  h : Nat -> Request {Store Nat} a ->{Exception} a
  h s = cases
    { a } -> a
    { Store.get -> k } -> handle k s with h s
    { Store.put s' -> k } ->
      if s' > 100 then Exception.raise (Failure (typeLink Store) "too big" (Any s'))
      else handle k () with h s'
  handle !thunk with h s

catchE : '{Exception} a -> Either Text a
catchE c = handle c() with cases
  { a } -> Right a
  { Exception.raise f -> _ } -> match f with Failure _ msg _ -> Left msg

counted : '{Counter} (Nat, Nat)
counted _ =
  r = countingStore 0 '(loopStore 10)
  (r, Counter.next)

-- a handler installed per iteration
handleLoop : Nat -> Nat -> Nat
handleLoop acc n = if n == 0 then acc else
  r = runStore 1 '(Store.get + Store.get)
  handleLoop (acc + r) (n - 1)

unique ability Ask where
  ask : Nat

-- the outermost handler answers with a constant
constAsk : Nat -> '{Ask, g} a ->{g} a
constAsk v thunk =
  h : Request {Ask} a -> a
  h = cases
    { a } -> a
    { Ask.ask -> k } -> handle k v with h
  handle !thunk with h

-- a handler whose case asks the handler outside it and adds one: nested
-- n deep, n environment switches are in force at the innermost request
relay : '{Ask, g} a ->{Ask, g} a
relay thunk =
  h : Request {Ask} a ->{Ask} a
  h = cases
    { a } -> a
    { Ask.ask -> k } ->
      v = Ask.ask + 1
      handle k v with h
  handle !thunk with h

nestAsk : Nat -> '{Ask, g} a ->{Ask, g} a
nestAsk n thunk = if n == 0 then !thunk else relay '(nestAsk (n - 1) thunk)

sumAsk : Nat -> Nat ->{Ask} Nat
sumAsk acc n = if n == 0 then acc else sumAsk (acc + Ask.ask) (n - 1)

structural ability Choose where
  choose : Boolean

runChoose : '{Choose, g} a ->{g} [a]
runChoose thunk =
  h : Request {Choose} a -> [a]
  h = cases
    { a } -> [a]
    { Choose.choose -> k } -> (handle k true with h) List.++ (handle k false with h)
  handle !thunk with h

-- a case whose switch is in force when something exits to the
-- interpreter: a request to a non-affine handler (Choose resumes twice)
chooseAsk : '{Ask, g} a ->{Ask, Choose, g} a
chooseAsk thunk =
  h : Request {Ask} a ->{Ask, Choose} a
  h = cases
    { a } -> a
    { Ask.ask -> k } ->
      v = if Choose.choose then Ask.ask else Ask.ask + 10
      handle k v with h
  handle !thunk with h

> constAsk 5 '(nestAsk 3 '(Ask.ask))
> constAsk 5 '(nestAsk 40 '(sumAsk 0 100))
> constAsk 0 '(runChoose '(chooseAsk '(Ask.ask + Ask.ask)))
> runStore 0 '(loopStore 1000)
> runStore 1 nested
> runCounter 100 counted
> (catchE '(boundedStore 0 '(loopStore 50)), catchE '(boundedStore 0 '(loopStore 200)))
> handleLoop 0 100
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + ability Ask
  + structural ability Choose
  + structural ability Counter
  + structural ability Store a

  + boundedStore  : Nat -> '{g, Store Nat} a ->{g, Exception} a
  + catchE        : '{Exception} a -> Either Text a
  + chooseAsk     : '{g, Ask} a ->{g, Choose, Ask} a
  + constAsk      : Nat -> '{g, Ask} a ->{g} a
  + counted       : '{Counter} (Nat, Nat)
  + countingStore : s
                    -> '{g, Counter, Store s} a
                    ->{g, Counter} a
  + handleLoop    : Nat -> Nat -> Nat
  + loopStore     : Nat ->{Store Nat} Nat
  + nestAsk       : Nat -> '{g, Ask} a ->{g, Ask} a
  + nested        : '{Store Nat} Nat
  + relay         : '{g, Ask} a ->{g, Ask} a
  + runChoose     : '{g, Choose} a ->{g} [a]
  + runCounter    : Nat -> '{g, Counter} a ->{g} a
  + runStore      : s -> '{g, Store s} a ->{g} a
  + sumAsk        : Nat -> Nat ->{Ask} Nat

  Run `update` to apply these changes to your codebase.

    133 | > constAsk 5 '(nestAsk 3 '(Ask.ask))
            ⧩
            8

    134 | > constAsk 5 '(nestAsk 40 '(sumAsk 0 100))
            ⧩
            4500

    135 | > constAsk 0 '(runChoose '(chooseAsk '(Ask.ask + Ask.ask)))
            ⧩
            [0, 10, 10, 20]

    136 | > runStore 0 '(loopStore 1000)
            ⧩
            1000

    137 | > runStore 1 nested
            ⧩
            9

    138 | > runCounter 100 counted
            ⧩
            (10, 110)

    139 | > (catchE '(boundedStore 0 '(loopStore 50)), catchE '(boundedStore 0 '(loopStore 200)))
            ⧩
            (Right 50, Left "too big")

    140 | > handleLoop 0 100
            ⧩
            200
```

A continuation serialized and loaded back in the same process, captured
under a handler installed inside the computation with a request to the
outer handler pending under it: the continuation holds the handled block,
a closure with exactly its function's arguments, which the loader refused
until 2026-11-01 ("a partial application of 1 arguments to a function of
1"). Both a top-level and a local recursive inner handler; the resumed
result must equal the one without serialization.

``` unison
use Nat + - * == < >

structural ability Ask where
  ask : Nat

answer : Nat -> Request {Ask} Nat -> Nat
answer x = cases
  { r } -> r
  { Ask.ask -> k } -> handle k x with answer (x + 1)

innerHandled : Nat ->{Ask} Nat
innerHandled n =
  go acc i =
    if i > n then acc
    else
      inner = handle
                x = Ask.ask
                x + 1
              with answer (i * 7)
      outer = Ask.ask
      go (acc + inner + outer) (i + 1)
  go 0 0

localHandled : Nat ->{Ask} Nat
localHandled n =
  go acc i =
    if i > n then acc
    else
      h : Request {Ask} Nat -> Nat
      h = cases
        { r } -> r
        { Ask.ask -> k } -> handle k (i * 7) with h
      inner = handle
                x = Ask.ask
                x + 1
              with h
      outer = Ask.ask
      go (acc + inner + outer) (i + 1)
  go 0 0

structural type Outcome = Done Nat | Suspended (Nat ->{Ask} Nat)

suspendAt : Nat -> '{Ask} Nat -> Outcome
suspendAt m c =
  h : Nat -> Request {Ask} Nat -> Outcome
  h j = cases
    { r } -> Done r
    { Ask.ask -> k } -> if j == m then Suspended k else handle k (j + 1) with h (j + 1)
  handle !c with h 0

finish : Outcome -> Nat
finish = cases
  Done r -> r
  Suspended k -> handle k 100 with answer 101

roundTrip : Nat -> '{Ask} Nat ->{IO, Exception} Text
roundTrip m c =
  direct = finish (suspendAt m c)
  match suspendAt m c with
    Done _ -> "no request to suspend at"
    Suspended k ->
      match ##Value.deserialize (##Value.serialize (##Value.value k)) with
        Left err -> "deserialize: " ++ err
        Right v -> match ##Value.load v with
          Left _ -> "load: missing dependencies"
          Right k' ->
            r = finish (Suspended k')
            (if r == direct then "same, " else "DIFFERENT, ") ++ Nat.toText r ++ " and " ++ Nat.toText direct

serialTest : '{IO, Exception} [Text]
serialTest = do
  [ roundTrip 0 '(innerHandled 3),
    roundTrip 1 '(innerHandled 3),
    roundTrip 2 '(innerHandled 3),
    roundTrip 0 '(localHandled 3),
    roundTrip 1 '(localHandled 3),
    roundTrip 2 '(localHandled 3) ]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural ability Ask
  + structural type Outcome

  + answer       : Nat -> Request {Ask} Nat -> Nat
  + finish       : Outcome -> Nat
  + innerHandled : Nat ->{Ask} Nat
  + localHandled : Nat ->{Ask} Nat
  + roundTrip    : Nat -> '{Ask} Nat ->{IO, Exception} Text
  + serialTest   : '{IO, Exception} [Text]
  + suspendAt    : Nat -> '{Ask} Nat -> Outcome

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run serialTest

  [ "same, 452 and 452"
  , "same, 350 and 350"
  , "same, 250 and 250"
  , "same, 452 and 452"
  , "same, 350 and 350"
  , "same, 250 and 250"
  ]
```

A handler shaped like base's `Random.splitmix`: a local recursive handler
whose every arm installs itself again around the continuation. The
normalizer floats each such arm out and the optimizer inlines it back, so
the arms' indirect lets come numbered alike (the `split` arm's 1 and 2, the
`bytes` arm's 1 again), and until 2026-11-01 the emitter numbered sections
by those numbers: a `Let` instruction holds its own section, so the
interpreter ran, but the section table that a serialized continuation and
the deoptimization tables look sections up in kept one of the two, and
loading such a handler stopped on `deoptOf: no source for seed''`. Lets are
numbered per lambda now. The handler is run under an outer handler that
captures and serializes a continuation at each request; the third, made
inside the function the `split` arm returns, has nine slots in its frame,
which the loader miscounted until 2026-11-01 (every loaded continuation got
1 minus its frame size as its pending-argument count, since a segment is a
pair of arrays and `length` of a pair is 1), so resuming it ran off the
stack.

``` unison
use Nat + * - ==

structural ability Ask where
  ask : Nat

answer : Nat -> Request {Ask} Nat -> Nat
answer x = cases
  { r } -> r
  { Ask.ask -> k } -> handle k x with answer (x + 1)

structural type Outcome = Done Nat | Suspended (Nat ->{Ask} Nat)

suspendAt : Nat -> '{Ask} Nat -> Outcome
suspendAt m c =
  h : Nat -> Request {Ask} Nat -> Outcome
  h j = cases
    { r } -> Done r
    { Ask.ask -> k } -> if j == m then Suspended k else handle k (j + 1) with h (j + 1)
  handle !c with h 0

finish : Outcome -> Nat
finish = cases
  Done r -> r
  Suspended k -> handle k 100 with answer 101

roundTrip : Nat -> '{Ask} Nat ->{IO, Exception} Text
roundTrip m c =
  direct = finish (suspendAt m c)
  match suspendAt m c with
    Done _ -> "no request to suspend at"
    Suspended k ->
      match ##Value.deserialize (##Value.serialize (##Value.value k)) with
        Left err -> "deserialize: " ++ err
        Right v -> match ##Value.load v with
          Left _ -> "load: missing dependencies"
          Right k' ->
            r = finish (Suspended k')
            (if r == direct then "same, " else "DIFFERENT, ") ++ Nat.toText r ++ " and " ++ Nat.toText direct

structural ability Gen where
  bytes : Nat ->{Gen} [Nat]
  next : {Gen} Nat
  split : {Gen} (∀ g a. '{g, Gen} a ->{g} a)

natsFrom : '{g} Nat -> Nat ->{g} [Nat]
natsFrom g n = if n == 0 then [] else !g +: natsFrom g (n - 1)

total : [Nat] -> Nat
total = cases
  [] -> 0
  x +: rest -> x + total rest

mix : Nat -> Nat
mix x = if Nat.mod x 2 == 0 then x * 31 + 7 else x * 17 + 3

-- base's Random.splitmix handler: each arm installs the handler again
-- around the continuation, which the normalizer floats and the optimizer
-- inlines back, so the arms' lets come numbered alike
gen : Nat -> Nat -> Request {Gen} a -> a
gen seed gamma =
  go : ∀ x. Nat -> Nat -> Request {Gen} x -> x
  go seed gamma = cases
    { r } -> r
    { Gen.split -> k } ->
      seed' = seed + gamma
      seed'' = seed' + gamma
      handle k (c -> (handle c() with go seed'' gamma))
      with go (mix seed') (mix seed'')
    { Gen.next -> k } ->
      seed' = seed + gamma
      handle k (mix seed') with go seed' gamma
    { Gen.bytes n -> k } ->
      handle k (natsFrom (do Gen.next) n) with go seed gamma
  go seed gamma

genUse : Nat ->{Ask} Nat
genUse n =
  handle
    a = Gen.next
    b = Gen.split '(Gen.next + Ask.ask)
    xs = Gen.bytes n
    x = Ask.ask
    y = Gen.split '(Ask.ask)
    a + b + x + y + total xs
  with gen 1 2

genTest : '{IO, Exception} [Text]
genTest = do
  [ roundTrip 0 '(genUse 3),
    roundTrip 1 '(genUse 3),
    roundTrip 2 '(genUse 3) ]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural ability Ask
  + structural ability Gen
  + structural type Outcome

  + answer    : Nat -> Request {Ask} Nat -> Nat
  + finish    : Outcome -> Nat
  + gen       : Nat -> Nat -> Request {Gen} a -> a
  + genTest   : '{IO, Exception} [Text]
  + genUse    : Nat ->{Ask} Nat
  + mix       : Nat -> Nat
  + natsFrom  : '{g} Nat -> Nat ->{g} [Nat]
  + roundTrip : Nat -> '{Ask} Nat ->{IO, Exception} Text
  + suspendAt : Nat -> '{Ask} Nat -> Outcome
  + total     : [Nat] -> Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run genTest

  [ "same, 31410 and 31410"
  , "same, 31309 and 31309"
  , "same, 31210 and 31210"
  ]
```

A continuation captured where a loop's worker has dropped a value the
unoptimized frame still holds (unisonweb/unison\#6354). The call `go found false rest` gets a worker for `atStart = false`; in it the scrutinee
`if atStart then pairAt ns else None` is the `None` arm, a product let the
known-constructor rewrite then matches and drops. The unoptimized frame of
the let of `pairAt rest` holds both the scrutinee and `atStart`, so a
continuation captured inside that `pairAt` is written out with `None` and
`false` packed into those slots. The loader stopped on `deoptOf: no source for` the scrutinee, since nothing recorded the dropped let. Each `pairAt`
asks, and the second and third asks are inside the worker.

``` unison
use Nat + - * == < >

structural ability Ask where
  ask : Nat

answer : Nat -> Request {Ask} Nat -> Nat
answer x = cases
  { r } -> r
  { Ask.ask -> k } -> handle k x with answer (x + 1)

structural type Outcome = Done Nat | Suspended (Nat ->{Ask} Nat)

suspendAt : Nat -> '{Ask} Nat -> Outcome
suspendAt m c =
  h : Nat -> Request {Ask} Nat -> Outcome
  h j = cases
    { r } -> Done r
    { Ask.ask -> k } -> if j == m then Suspended k else handle k (j + 1) with h (j + 1)
  handle !c with h 0

finish : Outcome -> Nat
finish = cases
  Done r -> r
  Suspended k -> handle k 100 with answer 101

roundTrip : Nat -> '{Ask} Nat ->{IO, Exception} Text
roundTrip m c =
  direct = finish (suspendAt m c)
  match suspendAt m c with
    Done _ -> "no request to suspend at"
    Suspended k ->
      match ##Value.deserialize (##Value.serialize (##Value.value k)) with
        Left err -> "deserialize: " ++ err
        Right v -> match ##Value.load v with
          Left _ -> "load: missing dependencies"
          Right k' ->
            r = finish (Suspended k')
            (if r == direct then "same, " else "DIFFERENT, ") ++ Nat.toText r ++ " and " ++ Nat.toText direct

total : [Nat] -> Nat
total = cases
  [] -> 0
  x +: rest -> x + total rest

pairAt : [Nat] ->{Ask} Optional (Nat, [Nat])
pairAt = cases
  n +: rest -> Some (n + Ask.ask, rest)
  [] -> None

pairsAfterZeros : [Nat] ->{Ask} [Nat]
pairsAfterZeros xs =
  go found atStart ns = match (if atStart then pairAt ns else None) with
    Some (n, remaining) -> go (found :+ n) false remaining
    None -> match ns with
      [] -> found
      0 +: rest -> match pairAt rest with
        Some (n, remaining) -> go (found :+ n) false remaining
        None -> go found false rest
      _ +: rest -> go found false rest
  go [] true xs

droppedTest : '{IO, Exception} [Text]
droppedTest = do
  [ roundTrip 0 '(total (pairsAfterZeros [1, 0, 2, 3, 0, 4])),
    roundTrip 1 '(total (pairsAfterZeros [1, 0, 2, 3, 0, 4])),
    roundTrip 2 '(total (pairsAfterZeros [1, 0, 2, 3, 0, 4])) ]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural ability Ask
  + structural type Outcome

  + answer          : Nat -> Request {Ask} Nat -> Nat
  + droppedTest     : '{IO, Exception} [Text]
  + finish          : Outcome -> Nat
  + pairAt          : [Nat] ->{Ask} Optional (Nat, [Nat])
  + pairsAfterZeros : [Nat] ->{Ask} [Nat]
  + roundTrip       : Nat -> '{Ask} Nat ->{IO, Exception} Text
  + suspendAt       : Nat -> '{Ask} Nat -> Outcome
  + total           : [Nat] -> Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run droppedTest

  [ "same, 310 and 310"
  , "same, 209 and 209"
  , "same, 110 and 110"
  ]
```

## Preemption

A thread stuck in a loop that never allocates must still be killable. Compiled code polls at
every function entry for this.

``` unison
use Nat + - * / == < > <= >=

spin : Nat -> Nat
spin n = spin (n + 1)

killTest : '{IO} Text
killTest = do
  t = IO.forkComp '(spin 0)
  _ = IO.delay.impl 200000
  match IO.kill.impl t with
    Right _ -> "killed"
    Left _ -> "could not kill"
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + killTest : '{IO} Text
  + spin     : Nat -> Nat

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run killTest

  "killed"
```

## Mutable state and errors

``` unison
use Nat + - * / == < > <= >=

refLoop : Nat ->{IO} Nat
refLoop n =
  r = IO.ref 0
  go i =
    if i == n then Ref.read r
    else
      Ref.write r (Ref.read r + i)
      go (i + 1)
  go 0

safeDiv : Nat -> Nat -> Either Text Nat
safeDiv a b = if b == 0 then Left "divide by zero" else Right (a / b)

refTest : '{IO} Nat
refTest = do refLoop 10000

> (safeDiv 10 2, safeDiv 1 0)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + refLoop : Nat ->{IO} Nat
  + refTest : '{IO} Nat
  + safeDiv : Nat -> Nat -> Either Text Nat

  Run `update` to apply these changes to your codebase.

    19 | > (safeDiv 10 2, safeDiv 1 0)
           ⧩
           (Right 5, Left "divide by zero")
```

``` ucm
scratch/main> run refTest

  49995000
```

## Call-outs

Instructions native code has no version of are run by the interpreter, which then re-enters
native code after them. A foreign call that fails goes to the current `Exception` handler
instead, and a call-out inside an inline `let` binding re-enters in the middle of that binding.
A `let` inside such a binding gets its own re-entry point too.

``` unison
use Nat + - * / == < > <= >=

catchFailure : '{IO, Exception} a ->{IO} Either Text a
catchFailure c = handle c() with cases
  { a } -> Right a
  { Exception.raise f -> _ } -> match f with Failure _ msg _ -> Left msg

readPlus : MutableArray {IO} Nat -> Nat ->{IO, Exception} Nat
readPlus arr i = MutableArray.read arr i + 1

catching : '{IO} (Either Text Nat, Either Text Nat)
catching = do
  arr = IO.arrayOf 7 3
  (catchFailure '(readPlus arr 1), catchFailure '(readPlus arr 5))

callOutInBinding : Nat ->{IO} Nat
callOutInBinding n =
  r = IO.ref n
  x = if n == 0 then 1 else Ref.read r + 1
  y = if x > 100 then Ref.read r else x * 2
  y + 1

callOutTest : '{IO} (Nat, Nat, Nat)
callOutTest = do (callOutInBinding 0, callOutInBinding 20, callOutInBinding 200)

sizePlus : Nat -> Nat
sizePlus n = Text.size (Nat.toText n) + n

letInIf : Nat -> Nat
letInIf n =
  x = if n > 0 then
        y = sizePlus n
        y + 1
      else 0
  x * 2

> (letInIf 0, letInIf 41)

fill : MutableArray {IO} Nat -> Nat ->{IO, Exception} ()
fill arr i =
  if Nat.eq i (MutableArray.size arr) then ()
  else
    MutableArray.write arr i (i * i)
    fill arr (i + 1)

sumArr : MutableArray {IO} Nat -> Nat -> Nat ->{IO, Exception} Nat
sumArr arr i acc =
  if Nat.eq i (MutableArray.size arr) then acc
  else sumArr arr (i + 1) (acc + MutableArray.read arr i)

arrayTest : '{IO} (Either Text Nat, Either Text Nat, Either Text ())
arrayTest = do
  arr = IO.arrayOf 0 1000
  (catchFailure do
     fill arr 0
     sumArr arr 0 0,
   catchFailure '(MutableArray.read arr 1000),
   catchFailure '(MutableArray.write arr 1000 7))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + arrayTest        : '{IO} ( Either Text Nat,
                         Either Text Nat,
                         Either Text ())
  + callOutInBinding : Nat ->{IO} Nat
  + callOutTest      : '{IO} (Nat, Nat, Nat)
  + catchFailure     : '{IO, Exception} a ->{IO} Either Text a
  + catching         : '{IO} (Either Text Nat, Either Text Nat)
  + fill             : MutableArray {IO} Nat
                       -> Nat
                       ->{IO, Exception} ()
  + letInIf          : Nat -> Nat
  + readPlus         : MutableArray {IO} Nat
                       -> Nat
                       ->{IO, Exception} Nat
  + sizePlus         : Nat -> Nat
  + sumArr           : MutableArray {IO} Nat
                       -> Nat
                       -> Nat
                       ->{IO, Exception} Nat

  Run `update` to apply these changes to your codebase.

    37 | > (letInIf 0, letInIf 41)
           ⧩
           (0, 88)
```

``` ucm
scratch/main> run catching

  (Right 8, Left "MutableArray.read: array index out of bounds")

scratch/main> run callOutTest

  (3, 43, 201)

scratch/main> run arrayTest

  ( Right 332833500
  , Left "MutableArray.read: array index out of bounds"
  , Left "MutableArray.write: array index out of bounds"
  )
```

## Function values

A call to a function value is native when the value is a closure with compiled code and the
call is exactly saturated. Over-application (`mk 1 2`, where `mk 1` returns a function) and
under-application (`adder 5`, which builds a closure) are left to the interpreter.

``` unison
use Nat + - * / < > <= >=

applyN : Nat -> (a -> a) -> a -> a
applyN n f a = if Nat.eq n 0 then a else applyN (Nat.drop n 1) f (f a)

twice : (Nat -> Nat) -> Nat -> Nat
twice f x =
  y = f x
  f y

adder : Nat -> Nat -> Nat
adder k x = x + k

mk : Nat -> (Nat -> Nat)
mk k = adder (k * 10)

compose2 : (Nat -> Nat) -> (Nat -> Nat) -> Nat -> Nat
compose2 f g x = f (g x)

sumWith : (Nat -> Nat) -> Nat -> Nat
sumWith f n =
  go acc i = if Nat.eq i n then acc else go (acc + f i) (i + 1)
  go 0 0

> applyN 10000 (x -> x + 3) 0
> twice (adder 5) 10
> applyN 3 (adder 7) 1
> compose2 (adder 1) (adder 2) 3
> applyN 5 (twice (adder 1)) 0
> mk 1 2
> applyN 4 (mk 2) 0
> sumWith (x -> x * x) 100
> sumWith (compose2 (mk 1) (adder 1)) 10
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + adder    : Nat -> Nat -> Nat
  + applyN   : Nat -> (a ->{g} a) -> a ->{g} a
  + compose2 : (Nat ->{g1} Nat)
               -> (Nat ->{g} Nat)
               -> Nat
               ->{g, g1} Nat
  + mk       : Nat -> Nat -> Nat
  + sumWith  : (Nat ->{g} Nat) -> Nat ->{g} Nat
  + twice    : (Nat ->{g} Nat) -> Nat ->{g} Nat

  Run `update` to apply these changes to your codebase.

    25 | > applyN 10000 (x -> x + 3) 0
           ⧩
           30000

    26 | > twice (adder 5) 10
           ⧩
           20

    27 | > applyN 3 (adder 7) 1
           ⧩
           22

    28 | > compose2 (adder 1) (adder 2) 3
           ⧩
           6

    29 | > applyN 5 (twice (adder 1)) 0
           ⧩
           10

    30 | > mk 1 2
           ⧩
           12

    31 | > applyN 4 (mk 2) 0
           ⧩
           80

    32 | > sumWith (x -> x * x) 100
           ⧩
           328350

    33 | > sumWith (compose2 (mk 1) (adder 1)) 10
           ⧩
           155
```

## Bits, booleans, numeric matches and top-level values

Counting bits, `not` on booleans that are values rather than branch conditions, a function
whose body starts with a match on a number, and top-level values that are evaluated once
when they are loaded.

``` unison
use Nat + - * / == < > <= >=

bits : Nat -> Nat
bits n =
  go acc i =
    if Nat.eq i n then acc
    else go (acc + Nat.leadingZeros i + Nat.trailingZeros i + Nat.popCount i) (i + 1)
  go 0 0

structural type Flags = Flags Boolean Boolean

countFlags : Nat -> Nat
countFlags n =
  step = cases Flags a b -> Flags (Boolean.not b) a
  go f acc i =
    if Nat.eq i n then acc
    else match f with
      Flags a b -> go (step f) (if Boolean.not a then acc + 1 else if b then acc + 2 else acc) (i + 1)
  go (Flags true false) 0 0

fibMatch : Nat -> Nat
fibMatch = cases
  0 -> 0
  1 -> 1
  n -> fibMatch (n - 1) + fibMatch (n - 2)

limit : Nat
limit = 3 * 1000 + 7

banner : Text
banner = "ab" Text.++ "cd"

useTop : Nat -> Nat
useTop n =
  go acc i = if i == n then acc else go (acc + limit + Text.size banner) (i + 1)
  go 0 0

-- a function that returns a function, called with more arguments than it
-- takes: the extra one is applied to its result
choose : Nat -> Nat -> Nat
choose x = if x == 0 then (y -> y + 1) else (y -> y * 2)

overApply : Nat -> Nat
overApply n =
  go acc i = if i == n then acc else go (acc + choose (Nat.mod i 2) i) (i + 1)
  go 0 0

> bits 1000
> countFlags 1000
> fibMatch 20
> useTop 1000
> (limit, banner)
> overApply 1000
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural type Flags

  + banner     : Text
  + bits       : Nat -> Nat
  + choose     : Nat -> Nat -> Nat
  + countFlags : Nat -> Nat
  + fibMatch   : Nat -> Nat
  + limit      : Nat
  + overApply  : Nat -> Nat
  + useTop     : Nat -> Nat

  Run `update` to apply these changes to your codebase.

    48 | > bits 1000
           ⧩
           61010

    49 | > countFlags 1000
           ⧩
           1000

    50 | > fibMatch 20
           ⧩
           6765

    51 | > useTop 1000
           ⧩
           3011000

    52 | > (limit, banner)
           ⧩
           (3007, "abcd")

    53 | > overApply 1000
           ⧩
           750000
```

## Lists

List primitives are native (C helpers that read and build the list's structure directly):
size, the views at both ends that pattern matching uses, cons, snoc, `List.at`, append,
take, drop, the patterns that split off a fixed number of elements, and list literals.

``` unison
use Nat + - * / == < > <= >=
use List +: :+

build : Nat -> [Nat]
build n =
  go acc i = if i == n then acc else go (acc :+ i) (i + 1)
  go [] 0

buildFront : Nat -> [Nat]
buildFront n =
  go acc i = if i == n then acc else go (i +: acc) (i + 1)
  go [] 0

sumFront : [Nat] -> Nat
sumFront l =
  go acc = cases
    [] -> acc
    h +: t -> go (acc + h) t
  go 0 l

sumBack : [Nat] -> Nat
sumBack l =
  go acc = cases
    [] -> acc
    i :+ x -> go (acc + x) i
  go 0 l

sumAt : [Nat] -> Nat
sumAt l =
  n = List.size l
  go acc i =
    if Nat.eq i n then acc
    else match List.at i l with
      Some x -> go (acc + x * (Nat.mod i 3)) (i + 1)
      None -> acc
  go 0 0

-- a queue: add at the back, take from the front, at a steady size
queue : Nat -> Nat -> Nat
queue size n =
  go q acc i =
    if i == n then acc + List.size q
    else match q :+ i with
      h +: t -> go t (acc + h) (i + 1)
      [] -> acc
  go (build size) 0 0

-- small lists, both ends at once, and indices out of range
edges : Nat -> Nat
edges n =
  one = cases
    [] -> 0
    [x] -> x
    x +: (rest :+ y) -> x * 2 + y + List.size rest
  go acc i =
    if Nat.eq i n then acc
    else
      l = build (Nat.mod i 13)
      missing = match List.at i l with
        None -> 1
        Some _ -> 0
      go (acc + one l + missing) (i + 1)
  go 0 0

-- lists the interpreter made in other ways: appended and cut
mixed : Nat -> Nat
mixed n =
  l = build n List.++ buildFront n
  m = List.drop 37 (List.take (n + 100) l)
  sumFront m + sumBack m + sumAt m + List.size m

-- elements that are boxed values
pairs : Nat -> Nat
pairs n =
  go acc i = if i == n then acc else go (acc :+ ("ab", i)) (i + 1)
  walk acc = cases
    [] -> acc
    (t, k) +: rest -> walk (acc + Text.size t + k) rest
  walk 0 (go [] 0)

-- take, drop and append in a loop, each on the result of the last
chop : Nat -> Nat
chop n =
  go l acc i =
    if i == n then acc + List.size l
    else
      k = Nat.mod (i * 7) (List.size l + 1)
      a = List.take k l
      b = List.drop k l
      l' = (b :+ i) List.++ a
      next = if List.size l' > 600 then List.drop 100 l' List.++ List.take 3 l' else l'
      go next (acc + List.size a * 3 + sumFront (List.take 2 b)) (i + 1)
  go (build 50) 0 0

-- doubling by append, then cuts in the middle
doubled : Nat -> Nat
doubled n =
  go l i = if i == n then l else go (l List.++ (i +: l)) (i + 1)
  l = go [1, 2, 3] 0
  m = List.take (List.size l / 2 + 17) (List.drop (List.size l / 3) l)
  List.size l + sumFront m + sumBack m + sumAt (List.take 5000 m)

-- patterns that split off a fixed number of elements, and literals
splits : Nat -> Nat
splits n =
  step = cases
    [a, b, c] ++ rest -> (a + b * 2 + c * 3, rest)
    rest -> (List.size rest, [])
  back = cases
    rest ++ [y, z] -> y * 5 + z + List.size rest
    _ -> 0
  go l acc =
    match step l with
      (v, []) -> acc + v
      (v, rest) -> go rest (acc + v + back rest)
  go (build n List.++ [n, n + 1, n + 2, n + 3]) 0

> sumFront (build 100000)
> sumBack (buildFront 100000)
> sumAt (build 30000)
> queue 10 100000
> queue 3000 100000
> edges 2000
> mixed 5000
> pairs 20000
> (sumFront [], sumBack [], sumAt [], List.at 0 [1, 2, 3], List.at 3 [1, 2, 3])
> chop 20000
> doubled 14
> splits 30000
> (List.take 2 [1, 2, 3], List.drop 2 [1, 2, 3], [1, 2] List.++ [3], List.take 0 [1], List.drop 5 [1], [] List.++ [7])
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + build      : Nat -> [Nat]
  + buildFront : Nat -> [Nat]
  + chop       : Nat -> Nat
  + doubled    : Nat -> Nat
  + edges      : Nat -> Nat
  + mixed      : Nat -> Nat
  + pairs      : Nat -> Nat
  + queue      : Nat -> Nat -> Nat
  + splits     : Nat -> Nat
  + sumAt      : [Nat] -> Nat
  + sumBack    : [Nat] -> Nat
  + sumFront   : [Nat] -> Nat

  Run `update` to apply these changes to your codebase.

    118 | > sumFront (build 100000)
            ⧩
            4999950000

    119 | > sumBack (buildFront 100000)
            ⧩
            4999950000

    120 | > sumAt (build 30000)
            ⧩
            450005000

    121 | > queue 10 100000
            ⧩
            4998950110

    122 | > queue 3000 100000
            ⧩
            4708953000

    123 | > edges 2000
            ⧩
            20594

    124 | > mixed 5000
            ⧩
            38978757

    125 | > pairs 20000
            ⧩
            200030000

    126 | > (sumFront [], sumBack [], sumAt [], List.at 0 [1, 2, 3], List.at 3 [1, 2, 3])
            ⧩
            (0, 0, 0, Some 1, None)

    127 | > chop 20000
            ⧩
            394214577

    128 | > doubled 14
            ⧩
            189028

    129 | > splits 30000
            ⧩
            2850305009

    130 | > (List.take 2 [1, 2, 3], List.drop 2 [1, 2, 3], [1, 2] List.++ [3], List.take 0 [1], List.drop 5 [1], [] List.++ [7])
            ⧩
            ([1, 2], [3], [1, 2, 3], [], [], [7])
```

## Text

Text primitives with native versions (C helpers that read and build the rope directly):
size, `++`, take, drop and equality.

``` unison
use Nat + - * / == < > <= >=
use Text ++

grow : Nat -> Text
grow n =
  go acc i = if i == n then acc else go (acc ++ "ab") (i + 1)
  go "" 0

growFront : Nat -> Text
growFront n =
  go acc i = if i == n then acc else go (Nat.toText i ++ acc) (i + 1)
  go "" 0

-- drop a character at a time
eat : Text -> Nat
eat t =
  go acc t = if Text.size t == 0 then acc else go (acc + Text.size t) (Text.drop 1 t)
  go 0 t

-- take all but the last character, until nothing is left
chop : Text -> Nat
chop t =
  go acc t = if Text.eq t "" then acc else go (acc + 1) (Text.take (Text.size t - 1) t)
  go 0 t

-- a text cut in two and put together again is the same text, in other chunks
recut : Text -> Nat
recut t =
  n = Text.size t
  go acc i =
    if i > n then acc
    else
      u = Text.take i t ++ Text.drop i t
      go (if Text.eq u t then acc + 1 else acc) (i + 7)
  go 0 0

-- characters of more than one byte
wide : Nat -> Nat
wide n =
  go acc t i =
    if i == n then acc + Text.size t
    else go (acc + Text.size (Text.take 3 t)) (Text.drop 1 (t ++ "é€😀")) (i + 1)
  go 0 "λx" 0

-- texts of many chunks appended to each other and cut in the middle
weave : Nat -> Nat
weave n =
  go acc t i =
    if i == n then acc + Text.size t
    else
      u = t ++ Nat.toText i ++ t
      m = Text.size u / 3
      mid = Text.take m (Text.drop m u)
      same = Text.eq (Text.take m u ++ Text.drop m u) u
      go (acc + Text.size mid + (if same then 1 else 0)) (if Text.size u > 100000 then mid else u) (i + 1)
  go 0 (grow 100) 0

-- for printing the results of the operations that return structures
restSize : Optional (Char, Text) -> Nat
restSize = cases
  None -> 0
  Some (c, rest) -> Text.size rest

floatOpt : Optional Float -> Text
floatOpt = cases
  None -> "none"
  Some f -> Float.toText f

decodedSize : Either Failure Text -> Int
decodedSize = cases
  Left _ -> -1
  Right t -> Nat.toInt (Text.size t)

> Text.size (grow 20000)
> Text.size (growFront 3000)
> weave 60
> eat (grow 2000)
> chop (growFront 500)
> recut (grow 3000)
> wide 5000
> (Text.eq (grow 3) "ababab", Text.eq (grow 3) "ababa", Text.take 2 (grow 40), Text.drop 77 (grow 40), "" ++ "", Text.size "")
> (Text.uncons "", Text.uncons "héllo", Text.unsnoc "héllo", restSize (Text.uncons (grow 100)))
> (Text.toCharList "a€😀", Text.fromCharList (List.cons ?a (Text.toCharList (grow 40))), Text.size (Text.fromCharList (Text.toCharList (grow 1000))))
> (Nat.toText 0, Nat.toText 18446744073709551615, Int.toText -9223372036854775808, Int.toText +42, Float.toText 0.1, Float.toText 1.0e7, Float.toText 123456.789, Float.toText -0.0, Float.toText (Float.fromRepresentation 9218868437227405312))
> (Nat.fromText "42", Nat.fromText "-1", Nat.fromText "x", Int.fromText "-42", Int.fromText "+7", Int.fromText "9223372036854775808", Float.fromText "1.5e3", Float.fromText "1.", floatOpt (Float.fromText "NaN"))
> (Text.indexOf "lo" "héllo", Text.indexOf "z" "héllo", Text.indexOf "" "abc", Text.indexOf "ba" (grow 2000), "abc" Universal.< "abd", "b" Universal.<= "abc", Universal.compare "abc" "abd", Universal.compare (grow 3) (grow 3))
> (Text.repeat 3 "ab", Text.size (Text.repeat 1000 "héllo"), Text.reverse "héllo", Text.eq (Text.reverse (Text.drop 1 (grow 100))) (Text.take 198 (grow 100)), Text.toUppercase "héllo wörld", Text.toUppercase "hello", Text.toLowercase "HELLO", Char.toText ?€)
> (Text.toUtf8 "héllo", decodedSize (Text.fromUtf8.impl (Text.toUtf8 (grow 100))), decodedSize (Text.fromUtf8.impl 0xsff))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + chop        : Text -> Nat
  + decodedSize : Either Failure Text -> Int
  + eat         : Text -> Nat
  + floatOpt    : Optional Float -> Text
  + grow        : Nat -> Text
  + growFront   : Nat -> Text
  + recut       : Text -> Nat
  + restSize    : Optional (Char, Text) -> Nat
  + weave       : Nat -> Nat
  + wide        : Nat -> Nat

  Run `update` to apply these changes to your codebase.

    74 | > Text.size (grow 20000)
           ⧩
           40000

    75 | > Text.size (growFront 3000)
           ⧩
           10890

    76 | > weave 60
           ⧩
           2142964

    77 | > eat (grow 2000)
           ⧩
           8002000

    78 | > chop (growFront 500)
           ⧩
           1390

    79 | > recut (grow 3000)
           ⧩
           858

    80 | > wide 5000
           ⧩
           25001

    81 | > (Text.eq (grow 3) "ababab", Text.eq (grow 3) "ababa", Text.take 2 (grow 40), Text.drop 77 (grow 40), "" ++ "", Text.size "")
           ⧩
           (true, false, "ab", "bab", "", 0)

    82 | > (Text.uncons "", Text.uncons "héllo", Text.unsnoc "héllo", restSize (Text.uncons (grow 100)))
           ⧩
           (None, Some (?h, "éllo"), Some ("héll", ?o), 199)

    83 | > (Text.toCharList "a€😀", Text.fromCharList (List.cons ?a (Text.toCharList (grow 40))), Text.size (Text.fromCharList (Text.toCharList (grow 1000))))
           ⧩
           ( [?a, ?€, ?😀]
           , "aabababababababababababababababababababababababababababababababababababababababab"
           , 2000
           )

    84 | > (Nat.toText 0, Nat.toText 18446744073709551615, Int.toText -9223372036854775808, Int.toText +42, Float.toText 0.1, Float.toText 1.0e7, Float.toText 123456.789, Float.toText -0.0, Float.toText (Float.fromRepresentation 9218868437227405312))
           ⧩
           ( "0"
           , "18446744073709551615"
           , "-9223372036854775808"
           , "42"
           , "0.1"
           , "1.0e7"
           , "123456.789"
           , "-0.0"
           , "Infinity"
           )

    85 | > (Nat.fromText "42", Nat.fromText "-1", Nat.fromText "x", Int.fromText "-42", Int.fromText "+7", Int.fromText "9223372036854775808", Float.fromText "1.5e3", Float.fromText "1.", floatOpt (Float.fromText "NaN"))
           ⧩
           ( Some 42
           , None
           , None
           , Some -42
           , Some +7
           , None
           , Some 1500.0
           , None
           , "NaN"
           )

    86 | > (Text.indexOf "lo" "héllo", Text.indexOf "z" "héllo", Text.indexOf "" "abc", Text.indexOf "ba" (grow 2000), "abc" Universal.< "abd", "b" Universal.<= "abc", Universal.compare "abc" "abd", Universal.compare (grow 3) (grow 3))
           ⧩
           (Some 3, None, Some 0, Some 1, true, false, -1, +0)

    87 | > (Text.repeat 3 "ab", Text.size (Text.repeat 1000 "héllo"), Text.reverse "héllo", Text.eq (Text.reverse (Text.drop 1 (grow 100))) (Text.take 198 (grow 100)), Text.toUppercase "héllo wörld", Text.toUppercase "hello", Text.toLowercase "HELLO", Char.toText ?€)
           ⧩
           ( "ababab"
           , 5000
           , "olléh"
           , false
           , "HÉLLO WÖRLD"
           , "HELLO"
           , "hello"
           , "€"
           )

    88 | > (Text.toUtf8 "héllo", decodedSize (Text.fromUtf8.impl (Text.toUtf8 (grow 100))), decodedSize (Text.fromUtf8.impl 0xsff))
           ⧩
           (0xs68c3a96c6c6f, +200, -1)
```

## Bytes

Bytes is the same rope as Text with chunks of bytes, and has native versions of the same
operations (size, `++`, take, drop) plus `Bytes.at`, `Bytes.flatten` and `==` on two Bytes or
two Text values (universal equality, `Universal.==`).

``` unison
use Nat + - * / == < > <= >=
use Bytes ++

bgrow : Nat -> Bytes
bgrow n =
  go acc i = if i == n then acc else go (acc ++ Bytes.fromList [Nat.mod i 251, 255]) (i + 1)
  go Bytes.empty 0

bgrowFront : Nat -> Bytes
bgrowFront n =
  go acc i = if i == n then acc else go (Bytes.fromList [Nat.mod i 251, Nat.mod (i + 1) 251, Nat.mod (i + 2) 251] ++ acc) (i + 1)
  go Bytes.empty 0

-- drop a byte at a time, adding up the bytes seen
beat : Bytes -> Nat
beat b =
  go acc b = match Bytes.at 0 b with
    None -> acc
    Some x -> go (acc + x) (Bytes.drop 1 b)
  go 0 b

-- take all but the last byte, until nothing is left
bchop : Bytes -> Nat
bchop b =
  go acc b = if b Universal.== Bytes.empty then acc else go (acc + Bytes.size b) (Bytes.take (Bytes.size b - 1) b)
  go 0 b

-- a bytes cut in two and put together again is the same bytes, in other chunks
brecut : Bytes -> Nat
brecut b =
  n = Bytes.size b
  go acc i =
    if i > n then acc
    else
      u = Bytes.take i b ++ Bytes.drop i b
      go (if u Universal.== b then acc + 1 else acc) (i + 7)
  go 0 0

-- bytes of many chunks appended to each other and cut in the middle
bweave : Nat -> Nat
bweave n =
  go acc b i =
    if i == n then acc + Bytes.size b
    else
      u = b ++ Bytes.fromList [i] ++ b
      m = Bytes.size u / 3
      mid = Bytes.take m (Bytes.drop m u)
      same = (Bytes.take m u ++ Bytes.drop m u) Universal.== u
      go (acc + Bytes.size mid + (if same then 1 else 0)) (if Bytes.size u > 100000 then mid else u) (i + 1)
  go 0 (bgrow 100) 0

-- every byte of a flattened bytes, weighted by its position
bsum : Bytes -> Nat
bsum b =
  f = Bytes.flatten b
  byte i = match Bytes.at i f with
    None -> 0
    Some x -> x
  go acc i = if i == Bytes.size f then acc else go (acc + byte i * (i + 1)) (i + 1)
  go 0 0

decodedBytes : Either Text Bytes -> Int
decodedBytes = cases
  Left _ -> -1
  Right b -> Nat.toInt (Bytes.size b)

> Bytes.size (bgrow 20000)
> Bytes.size (bgrowFront 3000)
> bweave 60
> beat (bgrow 2000)
> bchop (bgrowFront 500)
> brecut (bgrow 3000)
> bsum (bgrow 1000)
> bsum (bgrowFront 1000)
> (bgrow 3 Universal.== Bytes.fromList [0, 255, 1, 255, 2, 255], bgrow 3 Universal.== Bytes.fromList [0, 255, 1, 255, 2], Bytes.toList (Bytes.take 3 (bgrow 40)), Bytes.toList (Bytes.drop 77 (bgrow 40)))
> (Bytes.at 5 (bgrow 3), Bytes.at 6 (bgrow 3), Bytes.size (Bytes.flatten (bgrow 400)), Bytes.flatten (bgrow 400) Universal.== bgrow 400, ("ab" Text.++ "c") Universal.== "abc", "abc" Universal.== "abd", Bytes.empty Universal.== Bytes.empty)
> (##Bytes.toList (bgrow 3), ##Bytes.fromList (##Bytes.toList (bgrow 300)) Universal.== bgrow 300, ##Bytes.indexOf 0xs01ff (bgrow 3), ##Bytes.indexOf 0xsffff (bgrow 3), Universal.compare 0xs0102 0xs0103, Universal.compare (bgrow 5) (bgrow 5), 0xs01 Universal.< 0xs0100)
> (##Bytes.decodeNat16be 0xs0102ff, ##Bytes.decodeNat32le 0xs01020304, ##Bytes.decodeNat64be (bgrow 2), ##Bytes.decodeNat64be 0xs01, ##Bytes.encodeNat16be 258, ##Bytes.encodeNat64le 1, ##Bytes.encodeNat32be 4294967295)
> (##Bytes.toBase16 0xs00ff10, ##Bytes.toBase32 0xs68656c6c6f, ##Bytes.toBase64 0xs68656c6c6f, ##Bytes.toBase64UrlUnpadded 0xsfbff, ##Bytes.fromBase16 0xs30306666, ##Bytes.fromBase16 0xs303066, decodedBytes (##Bytes.fromBase64 (##Bytes.toBase64 (bgrow 50))), decodedBytes (##Bytes.fromBase32 (##Bytes.toBase32 (bgrow 7))))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + bchop        : Bytes -> Nat
  + beat         : Bytes -> Nat
  + bgrow        : Nat -> Bytes
  + bgrowFront   : Nat -> Bytes
  + brecut       : Bytes -> Nat
  + bsum         : Bytes -> Nat
  + bweave       : Nat -> Nat
  + decodedBytes : Either Text Bytes -> Int

  Run `update` to apply these changes to your codebase.

    67 | > Bytes.size (bgrow 20000)
           ⧩
           40000

    68 | > Bytes.size (bgrowFront 3000)
           ⧩
           9000

    69 | > bweave 60
           ⧩
           2142485

    70 | > beat (bgrow 2000)
           ⧩
           759028

    71 | > bchop (bgrowFront 500)
           ⧩
           1125750

    72 | > brecut (bgrow 3000)
           ⧩
           858

    73 | > bsum (bgrow 1000)
           ⧩
           389807014

    74 | > bsum (bgrowFront 1000)
           ⧩
           516376967

    75 | > (bgrow 3 Universal.== Bytes.fromList [0, 255, 1, 255, 2, 255], bgrow 3 Universal.== Bytes.fromList [0, 255, 1, 255, 2], Bytes.toList (Bytes.take 3 (bgrow 40)), Bytes.toList (Bytes.drop 77 (bgrow 40)))
           ⧩
           (true, false, [0, 255, 1], [255, 39, 255])

    76 | > (Bytes.at 5 (bgrow 3), Bytes.at 6 (bgrow 3), Bytes.size (Bytes.flatten (bgrow 400)), Bytes.flatten (bgrow 400) Universal.== bgrow 400, ("ab" Text.++ "c") Universal.== "abc", "abc" Universal.== "abd", Bytes.empty Universal.== Bytes.empty)
           ⧩
           (Some 255, None, 800, true, true, false, true)

    77 | > (##Bytes.toList (bgrow 3), ##Bytes.fromList (##Bytes.toList (bgrow 300)) Universal.== bgrow 300, ##Bytes.indexOf 0xs01ff (bgrow 3), ##Bytes.indexOf 0xsffff (bgrow 3), Universal.compare 0xs0102 0xs0103, Universal.compare (bgrow 5) (bgrow 5), 0xs01 Universal.< 0xs0100)
           ⧩
           ( [0, 255, 1, 255, 2, 255]
           , true
           , Some 2
           , None
           , -1
           , +0
           , true
           )

    78 | > (##Bytes.decodeNat16be 0xs0102ff, ##Bytes.decodeNat32le 0xs01020304, ##Bytes.decodeNat64be (bgrow 2), ##Bytes.decodeNat64be 0xs01, ##Bytes.encodeNat16be 258, ##Bytes.encodeNat64le 1, ##Bytes.encodeNat32be 4294967295)
           ⧩
           ( Some (258, 0xsff)
           , Some (67305985, 0xs)
           , None
           , None
           , 0xs0102
           , 0xs0100000000000000
           , 0xsffffffff
           )

    79 | > (##Bytes.toBase16 0xs00ff10, ##Bytes.toBase32 0xs68656c6c6f, ##Bytes.toBase64 0xs68656c6c6f, ##Bytes.toBase64UrlUnpadded 0xsfbff, ##Bytes.fromBase16 0xs30306666, ##Bytes.fromBase16 0xs303066, decodedBytes (##Bytes.fromBase64 (##Bytes.toBase64 (bgrow 50))), decodedBytes (##Bytes.fromBase32 (##Bytes.toBase32 (bgrow 7))))
           ⧩
           ( 0xs303066663130
           , 0xs4e42535759334450
           , 0xs614756736247383d
           , 0xs2d5f38
           , Right 0xs00ff
           , Left "base16: input: invalid length"
           , +100
           , +14
           )
```

## Partial applications

A function with some of its arguments supplied is a value built natively (the `Name`
instruction): a copy of the function's closure with the arguments added.

``` unison
use Nat + - * / == < > <= >=

add3 : Nat -> Nat -> Nat -> Nat
add3 a b c = a + b * 2 + c * 3

applyAll : (Nat -> Nat) -> Nat -> Nat -> Nat
applyAll f n acc = if n == 0 then acc else applyAll f (n - 1) (f acc)

-- a closure made fresh in every iteration, from a known function
fresh : Nat -> Nat
fresh n =
  go acc i = if i == n then acc else
    f = add3 i (i + 1)
    go (acc + f 1 + f 2) (i + 1)
  go 0 0

-- more arguments added to a function value that already holds some
more : Nat -> Nat
more n =
  go acc i = if i == n then acc else
    f = add3 i
    g = f (i + 1)
    go (acc + g i + applyAll g 3 0) (i + 1)
  go 0 0

-- five captured values (once more than the helper took as arguments)
five : Nat -> Nat
five n =
  go acc i = if i == n then acc else
    a = i + 1
    b = i + 2
    c = i + 3
    d = i + 4
    f x = a + b + c + d + i + x
    go (acc + applyAll f 2 0) (i + 1)
  go 0 0

-- a captured value that arrived wide (a pair from a call) is boxed just
-- before the partial application, so the binding is not the application
-- alone; the library suite's Remote.Ref handler has this shape
pairOf : Nat -> Nat -> (Nat, Nat)
pairOf a b = (a + b, b + 1)

sumPair : (Nat, Nat) -> Nat -> Nat -> Nat -> Nat
sumPair p x y z = match p with (a, b) -> a + b + x + y + z

captured : Nat -> Nat
captured n =
  go acc i = if i == n then acc else
    p = pairOf i (i + 1)
    f = sumPair p i
    go (acc + f 1 2 + f 2 3) (i + 1)
  go 0 0

> fresh 20000
> more 5000
> five 3000
> captured 3000
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + add3     : Nat -> Nat -> Nat -> Nat
  + applyAll : (Nat ->{g} Nat) -> Nat -> Nat ->{g} Nat
  + captured : Nat -> Nat
  + five     : Nat -> Nat
  + fresh    : Nat -> Nat
  + more     : Nat -> Nat
  + pairOf   : Nat -> Nat -> (Nat, Nat)
  + sumPair  : (Nat, Nat) -> Nat -> Nat -> Nat -> Nat

  Run `update` to apply these changes to your codebase.

    55 | > fresh 20000
           ⧩
           1200200000

    56 | > more 5000
           ⧩
           562527500

    57 | > five 3000
           ⧩
           45045000

    58 | > captured 3000
           ⧩
           36030000
```

### Every arity and argument count

`f2` to `f6` take two to six arguments and return them as the digits of a number, the
first argument in the units: `f3 1 2 3` is 321, so arguments in the wrong order or the
wrong slot show in the result. For each arity, each number of arguments is supplied first,
to the known function (`knownN_M`, built in place from the function's closure in the pool),
to the same function passed in as a value (`valueN_M`, the helper copying the closure with
the arguments on the Unison stack), and one at a time to a closure that already holds the
earlier ones (`chainN`). Every combination runs 300 times, so that `on` mode compiles it.

``` unison
use Nat + - * / == < > <= >=

f2 : Nat -> Nat -> Nat
f2 a b = a + 10*b

f3 : Nat -> Nat -> Nat -> Nat
f3 a b c = a + 10*b + 100*c

f4 : Nat -> Nat -> Nat -> Nat -> Nat
f4 a b c d = a + 10*b + 100*c + 1000*d

f5 : Nat -> Nat -> Nat -> Nat -> Nat -> Nat
f5 a b c d e = a + 10*b + 100*c + 1000*d + 10000*e

f6 : Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat
f6 a b c d e f = a + 10*b + 100*c + 1000*d + 10000*e + 100000*f

known2_1 : Nat -> Nat
known2_1 n =
  go acc i = if i == n then acc else
    p = f2 (i + 1)
    go (acc + p (i + 2)) (i + 1)
  go 0 0

value2_1 : (Nat -> Nat -> Nat) -> Nat -> Nat
value2_1 f n =
  go acc i = if i == n then acc else
    q = f (i + 1)
    go (acc + q (i + 2)) (i + 1)
  go 0 0

chain2 : Nat -> Nat
chain2 n =
  go acc i = if i == n then acc else
    p1 = f2 (i + 1)
    go (acc + p1 (i + 2)) (i + 1)
  go 0 0

known3_1 : Nat -> Nat
known3_1 n =
  go acc i = if i == n then acc else
    p = f3 (i + 1)
    go (acc + p (i + 2) (i + 3)) (i + 1)
  go 0 0

value3_1 : (Nat -> Nat -> Nat -> Nat) -> Nat -> Nat
value3_1 f n =
  go acc i = if i == n then acc else
    q = f (i + 1)
    go (acc + q (i + 2) (i + 3)) (i + 1)
  go 0 0

known3_2 : Nat -> Nat
known3_2 n =
  go acc i = if i == n then acc else
    p = f3 (i + 1) (i + 2)
    go (acc + p (i + 3)) (i + 1)
  go 0 0

value3_2 : (Nat -> Nat -> Nat -> Nat) -> Nat -> Nat
value3_2 f n =
  go acc i = if i == n then acc else
    q = f (i + 1) (i + 2)
    go (acc + q (i + 3)) (i + 1)
  go 0 0

chain3 : Nat -> Nat
chain3 n =
  go acc i = if i == n then acc else
    p1 = f3 (i + 1)
    p2 = p1 (i + 2)
    go (acc + p2 (i + 3)) (i + 1)
  go 0 0

known4_1 : Nat -> Nat
known4_1 n =
  go acc i = if i == n then acc else
    p = f4 (i + 1)
    go (acc + p (i + 2) (i + 3) (i + 4)) (i + 1)
  go 0 0

value4_1 : (Nat -> Nat -> Nat -> Nat -> Nat) -> Nat -> Nat
value4_1 f n =
  go acc i = if i == n then acc else
    q = f (i + 1)
    go (acc + q (i + 2) (i + 3) (i + 4)) (i + 1)
  go 0 0

known4_2 : Nat -> Nat
known4_2 n =
  go acc i = if i == n then acc else
    p = f4 (i + 1) (i + 2)
    go (acc + p (i + 3) (i + 4)) (i + 1)
  go 0 0

value4_2 : (Nat -> Nat -> Nat -> Nat -> Nat) -> Nat -> Nat
value4_2 f n =
  go acc i = if i == n then acc else
    q = f (i + 1) (i + 2)
    go (acc + q (i + 3) (i + 4)) (i + 1)
  go 0 0

known4_3 : Nat -> Nat
known4_3 n =
  go acc i = if i == n then acc else
    p = f4 (i + 1) (i + 2) (i + 3)
    go (acc + p (i + 4)) (i + 1)
  go 0 0

value4_3 : (Nat -> Nat -> Nat -> Nat -> Nat) -> Nat -> Nat
value4_3 f n =
  go acc i = if i == n then acc else
    q = f (i + 1) (i + 2) (i + 3)
    go (acc + q (i + 4)) (i + 1)
  go 0 0

chain4 : Nat -> Nat
chain4 n =
  go acc i = if i == n then acc else
    p1 = f4 (i + 1)
    p2 = p1 (i + 2)
    p3 = p2 (i + 3)
    go (acc + p3 (i + 4)) (i + 1)
  go 0 0

known5_1 : Nat -> Nat
known5_1 n =
  go acc i = if i == n then acc else
    p = f5 (i + 1)
    go (acc + p (i + 2) (i + 3) (i + 4) (i + 5)) (i + 1)
  go 0 0

value5_1 : (Nat -> Nat -> Nat -> Nat -> Nat -> Nat) -> Nat -> Nat
value5_1 f n =
  go acc i = if i == n then acc else
    q = f (i + 1)
    go (acc + q (i + 2) (i + 3) (i + 4) (i + 5)) (i + 1)
  go 0 0

known5_2 : Nat -> Nat
known5_2 n =
  go acc i = if i == n then acc else
    p = f5 (i + 1) (i + 2)
    go (acc + p (i + 3) (i + 4) (i + 5)) (i + 1)
  go 0 0

value5_2 : (Nat -> Nat -> Nat -> Nat -> Nat -> Nat) -> Nat -> Nat
value5_2 f n =
  go acc i = if i == n then acc else
    q = f (i + 1) (i + 2)
    go (acc + q (i + 3) (i + 4) (i + 5)) (i + 1)
  go 0 0

known5_3 : Nat -> Nat
known5_3 n =
  go acc i = if i == n then acc else
    p = f5 (i + 1) (i + 2) (i + 3)
    go (acc + p (i + 4) (i + 5)) (i + 1)
  go 0 0

value5_3 : (Nat -> Nat -> Nat -> Nat -> Nat -> Nat) -> Nat -> Nat
value5_3 f n =
  go acc i = if i == n then acc else
    q = f (i + 1) (i + 2) (i + 3)
    go (acc + q (i + 4) (i + 5)) (i + 1)
  go 0 0

known5_4 : Nat -> Nat
known5_4 n =
  go acc i = if i == n then acc else
    p = f5 (i + 1) (i + 2) (i + 3) (i + 4)
    go (acc + p (i + 5)) (i + 1)
  go 0 0

value5_4 : (Nat -> Nat -> Nat -> Nat -> Nat -> Nat) -> Nat -> Nat
value5_4 f n =
  go acc i = if i == n then acc else
    q = f (i + 1) (i + 2) (i + 3) (i + 4)
    go (acc + q (i + 5)) (i + 1)
  go 0 0

chain5 : Nat -> Nat
chain5 n =
  go acc i = if i == n then acc else
    p1 = f5 (i + 1)
    p2 = p1 (i + 2)
    p3 = p2 (i + 3)
    p4 = p3 (i + 4)
    go (acc + p4 (i + 5)) (i + 1)
  go 0 0

known6_1 : Nat -> Nat
known6_1 n =
  go acc i = if i == n then acc else
    p = f6 (i + 1)
    go (acc + p (i + 2) (i + 3) (i + 4) (i + 5) (i + 6)) (i + 1)
  go 0 0

value6_1 : (Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat) -> Nat -> Nat
value6_1 f n =
  go acc i = if i == n then acc else
    q = f (i + 1)
    go (acc + q (i + 2) (i + 3) (i + 4) (i + 5) (i + 6)) (i + 1)
  go 0 0

known6_2 : Nat -> Nat
known6_2 n =
  go acc i = if i == n then acc else
    p = f6 (i + 1) (i + 2)
    go (acc + p (i + 3) (i + 4) (i + 5) (i + 6)) (i + 1)
  go 0 0

value6_2 : (Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat) -> Nat -> Nat
value6_2 f n =
  go acc i = if i == n then acc else
    q = f (i + 1) (i + 2)
    go (acc + q (i + 3) (i + 4) (i + 5) (i + 6)) (i + 1)
  go 0 0

known6_3 : Nat -> Nat
known6_3 n =
  go acc i = if i == n then acc else
    p = f6 (i + 1) (i + 2) (i + 3)
    go (acc + p (i + 4) (i + 5) (i + 6)) (i + 1)
  go 0 0

value6_3 : (Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat) -> Nat -> Nat
value6_3 f n =
  go acc i = if i == n then acc else
    q = f (i + 1) (i + 2) (i + 3)
    go (acc + q (i + 4) (i + 5) (i + 6)) (i + 1)
  go 0 0

known6_4 : Nat -> Nat
known6_4 n =
  go acc i = if i == n then acc else
    p = f6 (i + 1) (i + 2) (i + 3) (i + 4)
    go (acc + p (i + 5) (i + 6)) (i + 1)
  go 0 0

value6_4 : (Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat) -> Nat -> Nat
value6_4 f n =
  go acc i = if i == n then acc else
    q = f (i + 1) (i + 2) (i + 3) (i + 4)
    go (acc + q (i + 5) (i + 6)) (i + 1)
  go 0 0

known6_5 : Nat -> Nat
known6_5 n =
  go acc i = if i == n then acc else
    p = f6 (i + 1) (i + 2) (i + 3) (i + 4) (i + 5)
    go (acc + p (i + 6)) (i + 1)
  go 0 0

value6_5 : (Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat) -> Nat -> Nat
value6_5 f n =
  go acc i = if i == n then acc else
    q = f (i + 1) (i + 2) (i + 3) (i + 4) (i + 5)
    go (acc + q (i + 6)) (i + 1)
  go 0 0

chain6 : Nat -> Nat
chain6 n =
  go acc i = if i == n then acc else
    p1 = f6 (i + 1)
    p2 = p1 (i + 2)
    p3 = p2 (i + 3)
    p4 = p3 (i + 4)
    p5 = p4 (i + 5)
    go (acc + p5 (i + 6)) (i + 1)
  go 0 0

> known2_1 300
> value2_1 f2 300
> chain2 300
> known3_1 300
> value3_1 f3 300
> known3_2 300
> value3_2 f3 300
> chain3 300
> known4_1 300
> value4_1 f4 300
> known4_2 300
> value4_2 f4 300
> known4_3 300
> value4_3 f4 300
> chain4 300
> known5_1 300
> value5_1 f5 300
> known5_2 300
> value5_2 f5 300
> known5_3 300
> value5_3 f5 300
> known5_4 300
> value5_4 f5 300
> chain5 300
> known6_1 300
> value6_1 f6 300
> known6_2 300
> value6_2 f6 300
> known6_3 300
> value6_3 f6 300
> known6_4 300
> value6_4 f6 300
> known6_5 300
> value6_5 f6 300
> chain6 300
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + chain2   : Nat -> Nat
  + chain3   : Nat -> Nat
  + chain4   : Nat -> Nat
  + chain5   : Nat -> Nat
  + chain6   : Nat -> Nat
  + f2       : Nat -> Nat -> Nat
  + f3       : Nat -> Nat -> Nat -> Nat
  + f4       : Nat -> Nat -> Nat -> Nat -> Nat
  + f5       : Nat -> Nat -> Nat -> Nat -> Nat -> Nat
  + f6       : Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat
  + known2_1 : Nat -> Nat
  + known3_1 : Nat -> Nat
  + known3_2 : Nat -> Nat
  + known4_1 : Nat -> Nat
  + known4_2 : Nat -> Nat
  + known4_3 : Nat -> Nat
  + known5_1 : Nat -> Nat
  + known5_2 : Nat -> Nat
  + known5_3 : Nat -> Nat
  + known5_4 : Nat -> Nat
  + known6_1 : Nat -> Nat
  + known6_2 : Nat -> Nat
  + known6_3 : Nat -> Nat
  + known6_4 : Nat -> Nat
  + known6_5 : Nat -> Nat
  + value2_1 : (Nat ->{g1} Nat ->{g} Nat) -> Nat ->{g, g1} Nat
  + value3_1 : (Nat ->{g2} Nat ->{g1} Nat ->{g} Nat)
               -> Nat
               ->{g, g1, g2} Nat
  + value3_2 : (Nat ->{g2} Nat ->{g1} Nat ->{g} Nat)
               -> Nat
               ->{g, g1, g2} Nat
  + value4_1 : (Nat ->{g3} Nat ->{g2} Nat ->{g1} Nat ->{g} Nat)
               -> Nat
               ->{g, g1, g2, g3} Nat
  + value4_2 : (Nat ->{g3} Nat ->{g2} Nat ->{g1} Nat ->{g} Nat)
               -> Nat
               ->{g, g1, g2, g3} Nat
  + value4_3 : (Nat ->{g3} Nat ->{g2} Nat ->{g1} Nat ->{g} Nat)
               -> Nat
               ->{g, g1, g2, g3} Nat
  + value5_1 : (Nat
                ->{g4} Nat
                ->{g3} Nat
                ->{g2} Nat
                ->{g1} Nat
                ->{g} Nat)
               -> Nat
               ->{g, g1, g2, g3, g4} Nat
  + value5_2 : (Nat
                ->{g4} Nat
                ->{g3} Nat
                ->{g2} Nat
                ->{g1} Nat
                ->{g} Nat)
               -> Nat
               ->{g, g1, g2, g3, g4} Nat
  + value5_3 : (Nat
                ->{g4} Nat
                ->{g3} Nat
                ->{g2} Nat
                ->{g1} Nat
                ->{g} Nat)
               -> Nat
               ->{g, g1, g2, g3, g4} Nat
  + value5_4 : (Nat
                ->{g4} Nat
                ->{g3} Nat
                ->{g2} Nat
                ->{g1} Nat
                ->{g} Nat)
               -> Nat
               ->{g, g1, g2, g3, g4} Nat
  + value6_1 : (Nat
                ->{g5} Nat
                ->{g4} Nat
                ->{g3} Nat
                ->{g2} Nat
                ->{g1} Nat
                ->{g} Nat)
               -> Nat
               ->{g, g1, g2, g3, g4, g5} Nat
  + value6_2 : (Nat
                ->{g5} Nat
                ->{g4} Nat
                ->{g3} Nat
                ->{g2} Nat
                ->{g1} Nat
                ->{g} Nat)
               -> Nat
               ->{g, g1, g2, g3, g4, g5} Nat
  + value6_3 : (Nat
                ->{g5} Nat
                ->{g4} Nat
                ->{g3} Nat
                ->{g2} Nat
                ->{g1} Nat
                ->{g} Nat)
               -> Nat
               ->{g, g1, g2, g3, g4, g5} Nat
  + value6_4 : (Nat
                ->{g5} Nat
                ->{g4} Nat
                ->{g3} Nat
                ->{g2} Nat
                ->{g1} Nat
                ->{g} Nat)
               -> Nat
               ->{g, g1, g2, g3, g4, g5} Nat
  + value6_5 : (Nat
                ->{g5} Nat
                ->{g4} Nat
                ->{g3} Nat
                ->{g2} Nat
                ->{g1} Nat
                ->{g} Nat)
               -> Nat
               ->{g, g1, g2, g3, g4, g5} Nat

  Run `update` to apply these changes to your codebase.

    273 | > known2_1 300
            ⧩
            499650

    274 | > value2_1 f2 300
            ⧩
            499650

    275 | > chain2 300
            ⧩
            499650

    276 | > known3_1 300
            ⧩
            5074650

    277 | > value3_1 f3 300
            ⧩
            5074650

    278 | > known3_2 300
            ⧩
            5074650

    279 | > value3_2 f3 300
            ⧩
            5074650

    280 | > chain3 300
            ⧩
            5074650

    281 | > known4_1 300
            ⧩
            51124650

    282 | > value4_1 f4 300
            ⧩
            51124650

    283 | > known4_2 300
            ⧩
            51124650

    284 | > value4_2 f4 300
            ⧩
            51124650

    285 | > known4_3 300
            ⧩
            51124650

    286 | > value4_3 f4 300
            ⧩
            51124650

    287 | > chain4 300
            ⧩
            51124650

    288 | > known5_1 300
            ⧩
            514624650

    289 | > value5_1 f5 300
            ⧩
            514624650

    290 | > known5_2 300
            ⧩
            514624650

    291 | > value5_2 f5 300
            ⧩
            514624650

    292 | > known5_3 300
            ⧩
            514624650

    293 | > value5_3 f5 300
            ⧩
            514624650

    294 | > known5_4 300
            ⧩
            514624650

    295 | > value5_4 f5 300
            ⧩
            514624650

    296 | > chain5 300
            ⧩
            514624650

    297 | > known6_1 300
            ⧩
            5179624650

    298 | > value6_1 f6 300
            ⧩
            5179624650

    299 | > known6_2 300
            ⧩
            5179624650

    300 | > value6_2 f6 300
            ⧩
            5179624650

    301 | > known6_3 300
            ⧩
            5179624650

    302 | > value6_3 f6 300
            ⧩
            5179624650

    303 | > known6_4 300
            ⧩
            5179624650

    304 | > value6_4 f6 300
            ⧩
            5179624650

    305 | > known6_5 300
            ⧩
            5179624650

    306 | > value6_5 f6 300
            ⧩
            5179624650

    307 | > chain6 300
            ⧩
            5179624650
```

## Floats, pow and representation casts

Every Float operation is native, as are `pow` on Int and Nat and the type-tag casts behind
`Nat.toInt`, `Char.toNat` and `Float.toRepresentation`. The results must be bit-for-bit the
interpreter's (Haskell's), including signed zeros, NaN, Haskell's half-to-even `round`, its
`min`/`max` with NaN, and its own `atan2`.

``` unison
use Nat + - * / == < > <= >=

fsum : Nat -> Float
fsum n =
  go acc i = if i == n then acc else go (acc Float.+ Float.sqrt (Nat.toFloat i)) (i + 1)
  go 0.0 0

-- the transcendental functions come from the platform's libm, whose last
-- digit differs between macOS and glibc, so they are compared to nine places
r9 : Float -> Int
r9 x = Float.truncate (x Float.* 1.0e9)

> (1.5 Float.+ 2.25, 1.5 Float.- 2.25, 1.5 Float.* 2.25, 1.5 Float./ 2.25, 1.0 Float./ 0.0, -1.0 Float./ 0.0, 0.0 Float./ 0.0, -0.0 Float.* 1.0)
> (Float.lt 1.0 2.0, Float.gt 1.0 2.0, Float.lteq 2.0 2.0, Float.gteq 1.0 2.0, Float.eq 2.0 2.0, Float.eq (0.0 Float./ 0.0) (0.0 Float./ 0.0), Float.lteq (0.0 Float./ 0.0) 1.0, Float.gt (0.0 Float./ 0.0) 1.0)
> (Float.min 1.0 2.0, Float.max 1.0 2.0, Float.min (0.0 Float./ 0.0) 1.0, Float.min 1.0 (0.0 Float./ 0.0), Float.max (0.0 Float./ 0.0) 1.0, Float.max 1.0 (0.0 Float./ 0.0), Float.min -0.0 0.0, Float.max 0.0 -0.0)
> (Float.ceiling 2.3, Float.ceiling -2.3, Float.floor 2.3, Float.floor -2.3, Float.truncate 2.7, Float.truncate -2.7, Float.round 2.5, Float.round 3.5, Float.round -2.5, Float.round 0.5, Float.round -0.4, Float.round 2.4999)
> (Float.abs -3.5, Float.abs 3.5, Float.abs -0.0, Float.sqrt 2.0, Float.sqrt -1.0, Float.exp 1.0, Float.log 10.0, Float.log 0.0, Float.logBase 2.0 1024.0, Float.logBase 10.0 0.001, Float.pow 2.0 0.5, Float.pow -8.0 (1.0 Float./ 3.0))
> (r9 (Float.cos 1.0), r9 (Float.sin 1.0), r9 (Float.tan 1.0), r9 (Float.acos 0.5), r9 (Float.asin 0.5), r9 (Float.atan 0.5), r9 (Float.cosh 0.5), r9 (Float.sinh 0.5), r9 (Float.tanh 0.5), r9 (Float.asinh 1.0), r9 (Float.acosh 2.0), r9 (Float.atanh 0.5))
> (Float.atan2 1.0 1.0, Float.atan2 1.0 -1.0, Float.atan2 -1.0 -1.0, Float.atan2 -1.0 1.0, Float.atan2 1.0 0.0, Float.atan2 -1.0 0.0, Float.atan2 0.0 -1.0, Float.atan2 -0.0 -1.0, Float.atan2 0.0 0.0, Float.atan2 -0.0 0.0, Float.atan2 0.0 -0.0, Float.atan2 -0.0 -0.0, Float.atan2 (0.0 Float./ 0.0) 1.0)
> (Nat.toFloat 3, Nat.toFloat 18446744073709551615, Int.toFloat -3, Int.toFloat +9007199254740993, fsum 1000)
> (Int.pow +3 4, Int.pow -2 3, Int.pow -2 63, Int.pow +7 0, Int.pow +0 0, Nat.pow 3 4, Nat.pow 2 63, Nat.pow 2 64, Nat.pow 3 41, Nat.pow 0 0)
> (Nat.toInt 5, Nat.toInt 18446744073709551615, Int.toRepresentation -1, Int.fromRepresentation 18446744073709551615, Char.toNat ?a, Char.fromNat 955, Float.toRepresentation 1.0, Float.toRepresentation -0.0, Float.fromRepresentation 4611686018427387904)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + fsum : Nat -> Float
  + r9   : Float -> Int

  Run `update` to apply these changes to your codebase.

    13 | > (1.5 Float.+ 2.25, 1.5 Float.- 2.25, 1.5 Float.* 2.25, 1.5 Float./ 2.25, 1.0 Float./ 0.0, -1.0 Float./ 0.0, 0.0 Float./ 0.0, -0.0 Float.* 1.0)
           ⧩
           ( 3.75
           , -0.75
           , 3.375
           , 0.6666666666666666
           , Infinity
           , -Infinity
           , NaN
           , -0.0
           )

    14 | > (Float.lt 1.0 2.0, Float.gt 1.0 2.0, Float.lteq 2.0 2.0, Float.gteq 1.0 2.0, Float.eq 2.0 2.0, Float.eq (0.0 Float./ 0.0) (0.0 Float./ 0.0), Float.lteq (0.0 Float./ 0.0) 1.0, Float.gt (0.0 Float./ 0.0) 1.0)
           ⧩
           (true, false, true, false, true, false, false, false)

    15 | > (Float.min 1.0 2.0, Float.max 1.0 2.0, Float.min (0.0 Float./ 0.0) 1.0, Float.min 1.0 (0.0 Float./ 0.0), Float.max (0.0 Float./ 0.0) 1.0, Float.max 1.0 (0.0 Float./ 0.0), Float.min -0.0 0.0, Float.max 0.0 -0.0)
           ⧩
           (1.0, 2.0, 1.0, NaN, NaN, 1.0, -0.0, -0.0)

    16 | > (Float.ceiling 2.3, Float.ceiling -2.3, Float.floor 2.3, Float.floor -2.3, Float.truncate 2.7, Float.truncate -2.7, Float.round 2.5, Float.round 3.5, Float.round -2.5, Float.round 0.5, Float.round -0.4, Float.round 2.4999)
           ⧩
           (+3, -2, +2, -3, +2, -2, +2, +4, -2, +0, +0, +2)

    17 | > (Float.abs -3.5, Float.abs 3.5, Float.abs -0.0, Float.sqrt 2.0, Float.sqrt -1.0, Float.exp 1.0, Float.log 10.0, Float.log 0.0, Float.logBase 2.0 1024.0, Float.logBase 10.0 0.001, Float.pow 2.0 0.5, Float.pow -8.0 (1.0 Float./ 3.0))
           ⧩
           ( 3.5
           , 3.5
           , 0.0
           , 1.4142135623730951
           , NaN
           , 2.718281828459045
           , 2.302585092994046
           , -Infinity
           , 10.0
           , -2.9999999999999996
           , 1.4142135623730951
           , NaN
           )

    18 | > (r9 (Float.cos 1.0), r9 (Float.sin 1.0), r9 (Float.tan 1.0), r9 (Float.acos 0.5), r9 (Float.asin 0.5), r9 (Float.atan 0.5), r9 (Float.cosh 0.5), r9 (Float.sinh 0.5), r9 (Float.tanh 0.5), r9 (Float.asinh 1.0), r9 (Float.acosh 2.0), r9 (Float.atanh 0.5))
           ⧩
           ( +540302305
           , +841470984
           , +1557407724
           , +1047197551
           , +523598775
           , +463647609
           , +1127625965
           , +521095305
           , +462117157
           , +881373587
           , +1316957896
           , +549306144
           )

    19 | > (Float.atan2 1.0 1.0, Float.atan2 1.0 -1.0, Float.atan2 -1.0 -1.0, Float.atan2 -1.0 1.0, Float.atan2 1.0 0.0, Float.atan2 -1.0 0.0, Float.atan2 0.0 -1.0, Float.atan2 -0.0 -1.0, Float.atan2 0.0 0.0, Float.atan2 -0.0 0.0, Float.atan2 0.0 -0.0, Float.atan2 -0.0 -0.0, Float.atan2 (0.0 Float./ 0.0) 1.0)
           ⧩
           ( 0.7853981633974483
           , 2.356194490192345
           , -2.356194490192345
           , -0.7853981633974483
           , 1.5707963267948966
           , -1.5707963267948966
           , 3.141592653589793
           , -3.141592653589793
           , 0.0
           , -0.0
           , 3.141592653589793
           , -3.141592653589793
           , NaN
           )

    20 | > (Nat.toFloat 3, Nat.toFloat 18446744073709551615, Int.toFloat -3, Int.toFloat +9007199254740993, fsum 1000)
           ⧩
           ( 3.0
           , 1.8446744073709552e19
           , -3.0
           , 9.007199254740992e15
           , 21065.833110879048
           )

    21 | > (Int.pow +3 4, Int.pow -2 3, Int.pow -2 63, Int.pow +7 0, Int.pow +0 0, Nat.pow 3 4, Nat.pow 2 63, Nat.pow 2 64, Nat.pow 3 41, Nat.pow 0 0)
           ⧩
           ( +81
           , -8
           , -9223372036854775808
           , +1
           , +1
           , 81
           , 9223372036854775808
           , 0
           , 18026252303461234787
           , 1
           )

    22 | > (Nat.toInt 5, Nat.toInt 18446744073709551615, Int.toRepresentation -1, Int.fromRepresentation 18446744073709551615, Char.toNat ?a, Char.fromNat 955, Float.toRepresentation 1.0, Float.toRepresentation -0.0, Float.fromRepresentation 4611686018427387904)
           ⧩
           ( +5
           , -1
           , 18446744073709551615
           , -1
           , 97
           , ?λ
           , 4607182418800017408
           , 9223372036854775808
           , 2.0
           )
```

## Arrays, byte arrays, refs and tickets

Every array builtin is native (mutable and immutable, pointer and byte arrays: sizes, reads
of all widths and both byte orders, writes, `copyTo!`, `freeze` and `freeze!`, `toBytes` and
`fromBytes`, the `Scope` and `IO` constructors), as are `Scope.ref`/`IO.ref`, `Ref.readForCas`,
`Ticket.read` and `Ref.cas`. The bounds checks are the interpreter's (the failing calls below
are left to it, which raises).

``` unison
use Nat + - * / == < > <= >=

catchF : '{IO, Exception} a ->{IO} Either Text a
catchF c = handle c() with cases
  { a } -> Right a
  { Exception.raise f -> _ } -> match f with Failure _ msg _ -> Left msg

fillSq : MutableArray {IO} Nat -> Nat ->{IO, Exception} ()
fillSq arr i =
  if i == MutableArray.size arr then ()
  else
    MutableArray.write arr i (i * i)
    fillSq arr (i + 1)

sumM : MutableArray {IO} Nat -> Nat -> Nat ->{IO, Exception} Nat
sumM arr i acc =
  if i == MutableArray.size arr then acc else sumM arr (i + 1) (acc + MutableArray.read arr i)

sumI : ImmutableArray Nat -> Nat -> Nat ->{Exception} Nat
sumI arr i acc =
  if i == ImmutableArray.size arr then acc else sumI arr (i + 1) (acc + ImmutableArray.read arr i)

pointerArrays : '{IO} (Either Text (Nat, Nat, Nat, Nat, Nat, Nat, Nat), Either Text Nat, Either Text (), Either Text Nat, Either Text Nat)
pointerArrays = do
  m = IO.arrayOf 0 8
  big = IO.arrayOf 99 12
  (catchF do
     fillSq m 0
     im = MutableArray.freeze m 2 4
     MutableArray.copyTo! big 1 m 0 8
     ImmutableArray.copyTo! big 9 im 1 3
     im2 = MutableArray.freeze! m
     empty = MutableArray.freeze m 5 0
     (MutableArray.size m, ImmutableArray.size im, sumI im 0 0, sumM big 0 0, ImmutableArray.read im2 7, ImmutableArray.size empty, ImmutableArray.size im2),
   catchF '(MutableArray.read m 8),
   catchF '(MutableArray.copyTo! big 5 m 0 8),
   catchF '(ImmutableArray.size (MutableArray.freeze m 6 3)),
   catchF '(ImmutableArray.read (MutableArray.freeze m 0 2) 2))

byteReads : MutableByteArray {IO} ->{IO, Exception} [Nat]
byteReads b =
  [ MutableByteArray.read8 b 0, MutableByteArray.read16be b 0, MutableByteArray.read16le b 0,
    MutableByteArray.read24be b 1, MutableByteArray.read24le b 1, MutableByteArray.read32be b 2,
    MutableByteArray.read32le b 2, MutableByteArray.read40be b 3, MutableByteArray.read40le b 3,
    MutableByteArray.read64be b 0, MutableByteArray.read64le b 0, MutableByteArray.read8 b 31 ]

immReads : ImmutableByteArray ->{Exception} [Nat]
immReads b =
  [ ImmutableByteArray.read8 b 0, ImmutableByteArray.read16be b 0, ImmutableByteArray.read16le b 0,
    ImmutableByteArray.read24be b 1, ImmutableByteArray.read24le b 1, ImmutableByteArray.read32be b 2,
    ImmutableByteArray.read32le b 2, ImmutableByteArray.read40be b 3, ImmutableByteArray.read40le b 3,
    ImmutableByteArray.read64be b 0, ImmutableByteArray.read64le b 0, ImmutableByteArray.size b ]

byteArrays : '{IO} (Either Text ([Nat], [Nat], Nat, Bytes, Bytes, [Nat]), Either Text Nat, Either Text Nat, Either Text (), Either Text (), Either Text Bytes, Either Text Nat)
byteArrays = do
  b = IO.bytearrayOf 170 32
  (catchF do
     MutableByteArray.write8 b 0 1
     MutableByteArray.write16be b 1 515
     MutableByteArray.write32le b 3 67305985
     MutableByteArray.write64be b 8 1234605616436508552
     MutableByteArray.write16le b 16 65535
     MutableByteArray.write32be b 18 305419896
     MutableByteArray.write64le b 24 18446744073709551615
     rs = byteReads b
     c = IO.bytearray 16
     MutableByteArray.copyTo! c 4 b 0 12
     MutableByteArray.copyTo! c 0 c 2 4
     frozen = MutableByteArray.freeze b 0 32
     snap = MutableByteArray.freeze c 2 10
     bs = ImmutableByteArray.toBytes frozen 5 11
     back = ImmutableByteArray.fromBytes (bs Bytes.++ ImmutableByteArray.toBytes snap 0 10)
     frozen2 = MutableByteArray.freeze! c
     ImmutableByteArray.copyTo! b 20 frozen2 0 6
     (rs, immReads frozen, MutableByteArray.size b, bs, ImmutableByteArray.toBytes back 0 (ImmutableByteArray.size back), immReads (MutableByteArray.freeze! b)),
   catchF '(MutableByteArray.read64le b 25),
   catchF '(MutableByteArray.read8 b 18446744073709551615),
   catchF '(MutableByteArray.write16be b 31 1),
   catchF '(MutableByteArray.copyTo! b 30 b 0 3),
   catchF '(ImmutableByteArray.toBytes (MutableByteArray.freeze b 0 8) 4 5),
   catchF '(ImmutableByteArray.size (MutableByteArray.freeze b 30 3)))

scoped : '{IO} (Either Text (Nat, Nat, Nat, Nat, Nat, Nat))
scoped = do
  catchF do
    Scope.run do
      a = Scope.array 3
      r = Scope.ref 10
      MutableArray.write a 0 (Ref.read r)
      Ref.write r 20
      MutableArray.write a 1 (Ref.read r)
      MutableArray.write a 2 (MutableArray.read a 0 + MutableArray.read a 1)
      z = Scope.arrayOf 7 4
      ba = Scope.bytearrayOf 9 6
      MutableByteArray.write8 ba 5 200
      p = Scope.pinnedByteArrayOf 1 8
      pm = PinnedByteArray.cast p
      MutableByteArray.write32be pm 0 4278255360
      -- new byte arrays are zeroed, so the reads add nothing
      zero = Scope.bytearray 4
      pinnedZero = PinnedByteArray.cast (Scope.pinnedByteArray 4)
      zeros = MutableByteArray.read32le zero 0 + MutableByteArray.read32le pinnedZero 0
      (MutableArray.read a 2, MutableArray.read z 3, MutableByteArray.read8 ba 5 + MutableByteArray.read8 ba 0, MutableByteArray.read16be pm 1, MutableByteArray.read32be pm 4, MutableByteArray.size zero + zeros)

tickets : '{IO} (Nat, Boolean, Nat, Boolean, Nat, Boolean, Nat)
tickets = do
  r = IO.ref 5
  t = Ref.readForCas r
  ok1 = Ref.cas r t 6
  v1 = Ref.read r
  ok2 = Ref.cas r t 7
  t2 = Ref.readForCas r
  ok3 = Ref.cas r t2 8
  (Ref.Ticket.read t, ok1, v1, ok2, Ref.Ticket.read t2, ok3, Ref.read r)

casLoop : Nat ->{IO} Nat
casLoop n =
  r = IO.ref 0
  go i =
    if i == n then Ref.read r
    else
      t = Ref.readForCas r
      if Ref.cas r t (Ref.Ticket.read t + i) then go (i + 1) else go i
  go 0

casTest : '{IO} Nat
casTest = do casLoop 10000
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + byteArrays    : '{IO} ( Either
                      Text
                      ([Nat], [Nat], Nat, Bytes, Bytes, [Nat]),
                      Either Text Nat,
                      Either Text Nat,
                      Either Text (),
                      Either Text (),
                      Either Text Bytes,
                      Either Text Nat)
  + byteReads     : MutableByteArray {IO}
                    ->{IO, Exception} [Nat]
  + casLoop       : Nat ->{IO} Nat
  + casTest       : '{IO} Nat
  + catchF        : '{IO, Exception} a ->{IO} Either Text a
  + fillSq        : MutableArray {IO} Nat
                    -> Nat
                    ->{IO, Exception} ()
  + immReads      : ImmutableByteArray ->{Exception} [Nat]
  + pointerArrays : '{IO} ( Either
                      Text (Nat, Nat, Nat, Nat, Nat, Nat, Nat),
                      Either Text Nat,
                      Either Text (),
                      Either Text Nat,
                      Either Text Nat)
  + scoped        : '{IO} Either
                      Text (Nat, Nat, Nat, Nat, Nat, Nat)
  + sumI          : ImmutableArray Nat
                    -> Nat
                    -> Nat
                    ->{Exception} Nat
  + sumM          : MutableArray {IO} Nat
                    -> Nat
                    -> Nat
                    ->{IO, Exception} Nat
  + tickets       : '{IO} ( Nat,
                      Boolean,
                      Nat,
                      Boolean,
                      Nat,
                      Boolean,
                      Nat)

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run pointerArrays

  ( Right (8, 4, 54, 289, 49, 0, 8)
  , Left "MutableArray.read: array index out of bounds"
  , Left "MutableArray.copyTo!: array index out of bounds"
  , Left "MutableArray.freeze: array index out of bounds"
  , Left "ImmutableArray.read: array index out of bounds"
  )

scratch/main> run byteArrays

  ( Right
      ( [ 1
        , 258
        , 513
        , 131841
        , 66306
        , 50397699
        , 50462979
        , 4328719530
        , 730211746305
        , 72623846854952106
        , 12250920193496384001
        , 255
        ]
      , [ 1
        , 258
        , 513
        , 131841
        , 66306
        , 50397699
        , 50462979
        , 4328719530
        , 730211746305
        , 72623846854952106
        , 12250920193496384001
        , 32
        ]
      , 32
      , 0xs0304aa1122334455667788
      , 0xs0304aa1122334455667788010201020301020304aa
      , [ 1
        , 258
        , 513
        , 131841
        , 66306
        , 50397699
        , 50462979
        , 4328719530
        , 730211746305
        , 72623846854952106
        , 12250920193496384001
        , 32
        ]
      )
  , Left "MutableByteArray.read64le: array index out of bounds"
  , Left "MutableByteArray.read8: array index out of bounds"
  , Left "MutableByteArray.write16be: array index out of bounds"
  , Left "MutableByteArray.copyTo!: array index out of bounds"
  , Left "ImmutableByteArray_toBytes: array index out of bounds"
  , Left "MutableByteArray.freeze: array index out of bounds"
  )

scratch/main> run scoped

  Right (30, 7, 209, 255, 16843009, 4)

scratch/main> run tickets

  (5, true, 6, false, 6, true, 8)

scratch/main> run casTest

  49995000
```

Byte reads and writes at the edge of the array: each width and byte order at the last
in-bounds index, then one past it, then an index so large that adding the width wraps.
These take the generated checks' both branches (see "Data representations and the C
helpers" in internals.md).

``` unison
use Nat + - * / == < > <= >=

catchE : '{IO, Exception} a ->{IO} Either Text a
catchE c = handle c() with cases
  { a } -> Right a
  { Exception.raise f -> _ } -> match f with Failure _ msg _ -> Left msg

byteEdges : '{IO} ([Either Text Nat], [Either Text Nat], [Either Text ()], Either Text [Nat])
byteEdges = do
  b = IO.bytearrayOf 255 16
  f = MutableByteArray.freeze (IO.bytearrayOf 255 16) 0 16
  big = 18446744073709551615
  rd : (Nat, MutableByteArray {IO} -> Nat ->{IO, Exception} Nat) ->{IO} Either Text Nat
  rd = cases (i, k) -> catchE '(k b i)
  ri : (Nat, ImmutableByteArray -> Nat ->{Exception} Nat) ->{IO} Either Text Nat
  ri = cases (i, k) -> catchE '(k f i)
  wr : (Nat, MutableByteArray {IO} -> Nat -> Nat ->{IO, Exception} ()) ->{IO} Either Text ()
  wr = cases (i, k) -> catchE '(k b i 0)
  mut = List.map rd [ (15, MutableByteArray.read8), (16, MutableByteArray.read8),
      (14, MutableByteArray.read16be), (15, MutableByteArray.read16be),
      (14, MutableByteArray.read16le), (15, MutableByteArray.read16le),
      (13, MutableByteArray.read24be), (14, MutableByteArray.read24be),
      (13, MutableByteArray.read24le), (14, MutableByteArray.read24le),
      (12, MutableByteArray.read32be), (13, MutableByteArray.read32be),
      (12, MutableByteArray.read32le), (13, MutableByteArray.read32le),
      (11, MutableByteArray.read40be), (12, MutableByteArray.read40be),
      (11, MutableByteArray.read40le), (12, MutableByteArray.read40le),
      (8, MutableByteArray.read64be), (9, MutableByteArray.read64be),
      (8, MutableByteArray.read64le), (9, MutableByteArray.read64le),
      (big, MutableByteArray.read8), (big, MutableByteArray.read64le) ]
  imm = List.map ri [ (15, ImmutableByteArray.read8), (16, ImmutableByteArray.read8),
      (14, ImmutableByteArray.read16be), (15, ImmutableByteArray.read16le),
      (13, ImmutableByteArray.read24le), (14, ImmutableByteArray.read24be),
      (12, ImmutableByteArray.read32le), (13, ImmutableByteArray.read32be),
      (11, ImmutableByteArray.read40be), (12, ImmutableByteArray.read40le),
      (8, ImmutableByteArray.read64le), (9, ImmutableByteArray.read64be),
      (big, ImmutableByteArray.read16be) ]
  writes = List.map wr [ (15, MutableByteArray.write8), (16, MutableByteArray.write8),
      (14, MutableByteArray.write16be), (15, MutableByteArray.write16le),
      (12, MutableByteArray.write32le), (13, MutableByteArray.write32be),
      (8, MutableByteArray.write64be), (9, MutableByteArray.write64le),
      (big, MutableByteArray.write16be) ]
  -- the writes above zeroed bytes 8..15; a mixed-endian round trip over the zeros
  after = catchE do
    MutableByteArray.write32be b 8 2864434397
    MutableByteArray.write16le b 12 51966
    [ MutableByteArray.read64le b 8, MutableByteArray.read32le b 8, MutableByteArray.read16be b 12,
      MutableByteArray.read24be b 9, MutableByteArray.read40le b 7, MutableByteArray.read8 b 15 ]
  (mut, imm, writes, after)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + byteEdges : '{IO} ( [Either Text Nat],
                  [Either Text Nat],
                  [Either Text ()],
                  Either Text [Nat])
  + catchE    : '{IO, Exception} a ->{IO} Either Text a

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run byteEdges

  ( [ Right 255
    , Left "MutableByteArray.read8: array index out of bounds"
    , Right 65535
    , Left
        "MutableByteArray.read16be: array index out of bounds"
    , Right 65535
    , Left
        "MutableByteArray.read16le: array index out of bounds"
    , Right 16777215
    , Left
        "MutableByteArray.read24be: array index out of bounds"
    , Right 16777215
    , Left
        "MutableByteArray.read24le: array index out of bounds"
    , Right 4294967295
    , Left
        "MutableByteArray.read32be: array index out of bounds"
    , Right 4294967295
    , Left
        "MutableByteArray.read32le: array index out of bounds"
    , Right 1099511627775
    , Left
        "MutableByteArray.read40be: array index out of bounds"
    , Right 1099511627775
    , Left
        "MutableByteArray.read40le: array index out of bounds"
    , Right 18446744073709551615
    , Left
        "MutableByteArray.read64be: array index out of bounds"
    , Right 18446744073709551615
    , Left
        "MutableByteArray.read64le: array index out of bounds"
    , Left "MutableByteArray.read8: array index out of bounds"
    , Left
        "MutableByteArray.read64le: array index out of bounds"
    ]
  , [ Right 255
    , Left "ImmutableByteArray.read8: array index out of bounds"
    , Right 65535
    , Left
        "ImmutableByteArray.read16le: array index out of bounds"
    , Right 16777215
    , Left
        "ImmutableByteArray.read24be: array index out of bounds"
    , Right 4294967295
    , Left
        "ImmutableByteArray.read32be: array index out of bounds"
    , Right 1099511627775
    , Left
        "ImmutableByteArray.read40le: array index out of bounds"
    , Right 18446744073709551615
    , Left
        "ImmutableByteArray.read64be: array index out of bounds"
    , Left
        "ImmutableByteArray.read16be: array index out of bounds"
    ]
  , [ Right()
    , Left "MutableByteArray.write8: array index out of bounds"
    , Right()
    , Left
        "MutableByteArray.write16le: array index out of bounds"
    , Right()
    , Left
        "MutableByteArray.write32be: array index out of bounds"
    , Right()
    , Left
        "MutableByteArray.write64le: array index out of bounds"
    , Left
        "MutableByteArray.write16be: array index out of bounds"
    ]
  , Right
      [ 223195991686058
      , 3721182122
      , 65226
      , 12307677
      , 952622623487
      , 0
      ]
  )
```

## Universal.murmurHashUntyped

The hash walks the closures natively for numbers, characters, data constructors, text, bytes,
lists, arrays and byte arrays, and gives the interpreter's result bit for bit; a function, a
map or a link is left to the interpreter.

``` unison
use Nat + - * / == < > <= >=

structural type Shape = Dot | Line Nat Nat | Tri Nat Nat Nat

hashes : '{IO, Exception} [Nat]
hashes = do
  arr = IO.arrayOf 3 4
  MutableArray.write arr 0 (Universal.murmurHashUntyped "seed")
  frozen = MutableArray.freeze! arr
  b = IO.bytearrayOf 7 5
  fb = MutableByteArray.freeze! b
  [ Universal.murmurHashUntyped 0, Universal.murmurHashUntyped 42, Universal.murmurHashUntyped +42,
    Universal.murmurHashUntyped -42, Universal.murmurHashUntyped 1.5, Universal.murmurHashUntyped ?z,
    Universal.murmurHashUntyped Dot, Universal.murmurHashUntyped (Line 1 2), Universal.murmurHashUntyped (Tri 1 2 3),
    Universal.murmurHashUntyped (Some (Line 3 4)), Universal.murmurHashUntyped (None : Optional Nat),
    Universal.murmurHashUntyped "", Universal.murmurHashUntyped "héllo wörld ✓", Universal.murmurHashUntyped 0xs,
    Universal.murmurHashUntyped 0xsdeadbeef, Universal.murmurHashUntyped ([] : [Nat]), Universal.murmurHashUntyped [1, 2, 3],
    Universal.murmurHashUntyped [Some "a", None], Universal.murmurHashUntyped (1, "two", 3.0),
    Universal.murmurHashUntyped frozen, Universal.murmurHashUntyped fb,
    Universal.murmurHashUntyped (x -> x + 1) ]

hashLoop : Nat -> Nat
hashLoop n =
  go acc i = if i == n then acc else go (acc + Universal.murmurHashUntyped (Some (i, "x"))) (i + 1)
  go 0 0

> hashLoop 10000
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural type Shape

  + hashes   : '{IO, Exception} [Nat]
  + hashLoop : Nat -> Nat

  Run `update` to apply these changes to your codebase.

    27 | > hashLoop 10000
           ⧩
           1345311805824347027
```

``` ucm
scratch/main> run hashes

  [ 6258706058885595179
  , 18339396765014686940
  , 18339396765014686940
  , 13508695160205268227
  , 14075555906852158245
  , 6853419648900567049
  , 14433742370595405518
  , 2413176120755755857
  , 6932268299374374561
  , 316041837696717613
  , 14433742370595405518
  , 13706802057387761162
  , 7199862675967212214
  , 6466841387522386278
  , 11995810339273904597
  , 1330906865450270697
  , 3347809220357464684
  , 5588272521198093502
  , 8249573216398372469
  , 9655031862619216264
  , 9566300282615928163
  , 12727184073911490092
  ]
```

## FFI pointers

Reads and writes through `Ptr` values: every element type, at the pointer and at an index,
with the sign extension, zero extension and truncation of the interpreter; a pointer stored
in and read back from a pointer to pointers; a pointer into a pinned byte array, whose writes
the array sees; and a cast pointer that reads the bytes of what another one wrote.

``` unison :hide
ptrInts : '{IO} [Int]
ptrInts = do
  i8 = FFI.Ptr.Int8.allocate 4
  FFI.Ptr.Int8.set i8 -5
  FFI.Ptr.Int8.setAt i8 1 +127
  FFI.Ptr.Int8.setAt i8 2 +200
  FFI.Ptr.Int8.setAt i8 3 -129
  i16 = FFI.Ptr.Int16.allocate 2
  FFI.Ptr.Int16.set i16 -300
  FFI.Ptr.Int16.setAt i16 1 +70000
  i32 = FFI.Ptr.Int32.allocate 2
  FFI.Ptr.Int32.set i32 -70000
  FFI.Ptr.Int32.setAt i32 1 +5000000000
  i64 = FFI.Ptr.Int.allocate 2
  FFI.Ptr.Int.set i64 -9000000000
  FFI.Ptr.Int.setAt i64 1 +42
  r = [ FFI.Ptr.Int8.get i8, FFI.Ptr.Int8.getAt i8 1, FFI.Ptr.Int8.getAt i8 2, FFI.Ptr.Int8.getAt i8 3,
        FFI.Ptr.Int16.get i16, FFI.Ptr.Int16.getAt i16 1,
        FFI.Ptr.Int32.get i32, FFI.Ptr.Int32.getAt i32 1,
        FFI.Ptr.Int.get i64, FFI.Ptr.Int.getAt i64 1 ]
  FFI.Ptr.free i8
  FFI.Ptr.free i16
  FFI.Ptr.free i32
  FFI.Ptr.free i64
  r

ptrNats : '{IO} [Nat]
ptrNats = do
  n8 = FFI.Ptr.Nat8.allocate 3
  FFI.Ptr.Nat8.set n8 255
  FFI.Ptr.Nat8.setAt n8 1 300
  FFI.Ptr.Nat8.setAt n8 2 18446744073709551615
  n16 = FFI.Ptr.Nat16.allocate 2
  FFI.Ptr.Nat16.set n16 65535
  FFI.Ptr.Nat16.setAt n16 1 70000
  n32 = FFI.Ptr.Nat32.allocate 2
  FFI.Ptr.Nat32.set n32 4294967295
  FFI.Ptr.Nat32.setAt n32 1 5000000000
  n64 = FFI.Ptr.Nat.allocate 2
  FFI.Ptr.Nat.set n64 18446744073709551615
  FFI.Ptr.Nat.setAt n64 1 42
  r = [ FFI.Ptr.Nat8.get n8, FFI.Ptr.Nat8.getAt n8 1, FFI.Ptr.Nat8.getAt n8 2,
        FFI.Ptr.Nat16.get n16, FFI.Ptr.Nat16.getAt n16 1,
        FFI.Ptr.Nat32.get n32, FFI.Ptr.Nat32.getAt n32 1,
        FFI.Ptr.Nat.get n64, FFI.Ptr.Nat.getAt n64 1 ]
  FFI.Ptr.free n8
  FFI.Ptr.free n16
  FFI.Ptr.free n32
  FFI.Ptr.free n64
  r

ptrFloats : '{IO} [Float]
ptrFloats = do
  f32 = FFI.Ptr.Float32.allocate 3
  FFI.Ptr.Float32.set f32 1.5
  FFI.Ptr.Float32.setAt f32 1 0.1
  FFI.Ptr.Float32.setAt f32 2 -3.0e38
  f64 = FFI.Ptr.Float.allocate 2
  FFI.Ptr.Float.set f64 2.25
  FFI.Ptr.Float.setAt f64 1 -0.1
  r = [ FFI.Ptr.Float32.get f32, FFI.Ptr.Float32.getAt f32 1, FFI.Ptr.Float32.getAt f32 2,
        FFI.Ptr.Float.get f64, FFI.Ptr.Float.getAt f64 1 ]
  FFI.Ptr.free f32
  FFI.Ptr.free f64
  r

ptrPtrs : '{IO} (Nat, Nat, Nat, Nat)
ptrPtrs = do
  a = FFI.Ptr.Nat.allocate 2
  FFI.Ptr.Nat.set a 7
  FFI.Ptr.Nat.setAt a 1 8
  b = FFI.Ptr.Nat.allocate 1
  FFI.Ptr.Nat.set b 9
  pp = FFI.Ptr.Ptr.allocate 2
  FFI.Ptr.Ptr.set pp a
  FFI.Ptr.Ptr.setAt pp 1 b
  a' = FFI.Ptr.Ptr.get pp
  b' = FFI.Ptr.Ptr.getAt pp 1
  r = (FFI.Ptr.Nat.get a', FFI.Ptr.Nat.getAt a' 1, FFI.Ptr.Nat.get b', FFI.Ptr.Nat.getAt (FFI.Ptr.Ptr.get pp) 1)
  FFI.Ptr.free a
  FFI.Ptr.free b
  FFI.Ptr.free pp
  r

-- a pointer into a pinned byte array, and a cast pointer: the two views
-- see the same bytes (little-endian on the machines this runs on)
ptrViews : '{IO, Exception} ([Nat], Nat, Nat, Int)
ptrViews = do
  arr = IO.pinnedByteArrayOf 0 8
  p = PinnedByteArray.contents arr
  FFI.Ptr.Nat8.setAt p 0 1
  FFI.Ptr.Nat8.setAt p 1 2
  p32 : Ptr Nat32
  p32 = FFI.Ptr.cast p
  FFI.Ptr.Nat32.setAt p32 1 16909060
  bytes = [ MutableByteArray.read8 (PinnedByteArray.cast arr) 0, MutableByteArray.read8 (PinnedByteArray.cast arr) 1,
            MutableByteArray.read8 (PinnedByteArray.cast arr) 4, MutableByteArray.read8 (PinnedByteArray.cast arr) 7 ]
  p16 : Ptr Nat16
  p16 = FFI.Ptr.cast p
  pi8 : Ptr Int8
  pi8 = FFI.Ptr.cast p
  (bytes, FFI.Ptr.Nat16.get p16, FFI.Ptr.Nat32.getAt p32 1, FFI.Ptr.Int8.getAt pi8 7)

-- the loop the benchmark runs, small
ptrLoop : Nat ->{IO} Nat
ptrLoop n =
  p = FFI.Ptr.Nat.allocate 4
  go acc i =
    if Nat.eq i n then acc
    else
      FFI.Ptr.Nat.setAt p 1 i
      FFI.Ptr.Nat.setAt p 2 (i + 1)
      go (acc + FFI.Ptr.Nat.getAt p 1 + FFI.Ptr.Nat.getAt p 2) (i + 1)
  r = go 0 0
  FFI.Ptr.free p
  r

catchP : '{IO, Exception} a ->{IO} Either Text a
catchP c = handle c() with cases
  { a } -> Right a
  { Exception.raise f -> _ } -> match f with Failure _ msg _ -> Left msg

pointers : '{IO} ([Int], [Nat], [Float], (Nat, Nat, Nat, Nat), Either Text ([Nat], Nat, Nat, Int), Nat)
pointers = do
  (ptrInts(), ptrNats(), ptrFloats(), ptrPtrs(), catchP ptrViews, ptrLoop 1000)
```

``` ucm
scratch/main> run pointers

  ( [ -5
    , +127
    , -56
    , +127
    , -300
    , +4464
    , -70000
    , +705032704
    , -9000000000
    , +42
    ]
  , [ 255
    , 44
    , 255
    , 65535
    , 4464
    , 4294967295
    , 705032704
    , 18446744073709551615
    , 42
    ]
  , [ 1.5
    , 0.10000000149011612
    , -3.0000000054977558e38
    , 2.25
    , -0.1
    ]
  , (7, 8, 9, 8)
  , Right ([1, 2, 4, 1], 513, 16909060, +1)
  , 1000000
  )
```

## Universal equality and ordering on every kind of value

`Universal.==`, `<`, `<=`, `>`, `>=` and `compare` are native for every value: two numbers of
the same type inline, everything else through a walker over the closures (`unison_jit_ueq`,
`unison_jit_ucmp`) that gives the interpreter's answer, including its quirks: a `Nat` and an
`Int` of the same value are equal, ordering compares constructor indices only while equality
compares the type too, `-0.0` and `0.0` are equal under ordering but not under equality (the
bits differ). Functions of different definitions and maps are still left to the interpreter.

``` unison
use Nat + - * / == < > <= >=

structural type Shape = Dot | Line Nat Nat | Tri Nat Nat Nat

cmpAll : a -> a -> (Boolean, Boolean, Boolean, Boolean, Boolean, Int)
cmpAll x y = (x Universal.== y, x Universal.< y, x Universal.<= y, x Universal.> y, x Universal.>= y, Universal.compare x y)

-- an insertion sort by Universal.<=, so that the comparisons are in compiled code
insertSorted : a -> [a] -> [a]
insertSorted x = cases
  [] -> [x]
  y +: ys -> if x Universal.<= y then x +: (y +: ys) else y +: insertSorted x ys

sortU : [a] -> [a]
sortU xs =
  go acc = cases
    [] -> acc
    x +: rest -> go (insertSorted x acc) rest
  go [] xs

addOne : Nat -> Nat
addOne x = x + 1

addN : Nat -> Nat -> Nat
addN a b = a + b

-- how many of the pairs (i, i * 7 % 13) order below (n / 2, 6), n times
countBelow : Nat -> Nat
countBelow n =
  go acc i = if i == n then acc else
    go (if (i, Nat.mod (i * 7) 13) Universal.< (n / 2, 6) then acc + 1 else acc) (i + 1)
  go 0 0

> cmpAll (1, "a") (1, "b")
> cmpAll (1, "b") (1, "a")
> cmpAll (2, "a") (2, "a")
> cmpAll (Line 1 2) (Line 1 3)
> cmpAll (Tri 1 2 3) (Tri 1 2 3)
> cmpAll Dot (Line 0 0)
> cmpAll (Some 1) None
> cmpAll (Some (Some 1)) (Some (Some 2))
> cmpAll [1, 2, 3] [1, 2]
> cmpAll [(1, "x"), (2, "y")] [(1, "x"), (2, "z")]
> cmpAll ([] : [Nat]) []
> cmpAll [Some "a", None] [Some "a", None]
> cmpAll (Any +1) (Any 1)
> cmpAll (Any -1) (Any 1)
> cmpAll (Any ?a) (Any 97)
> cmpAll 1.5 2.5
> cmpAll -1.0 -2.0
> cmpAll -1.0 2.0
> cmpAll 0.0 -0.0
> cmpAll 0.0 -1.0
> cmpAll -1.0e10 0.0
> cmpAll (0.0 Float./ 0.0) (0.0 Float./ 0.0)
> cmpAll ?a ?b
> cmpAll true false
> cmpAll false false
> cmpAll +3 -3
> cmpAll 18446744073709551615 1
> cmpAll "abc" "abd"
> cmpAll 0xs01 0xs0100
> cmpAll (1, 0xs01, "a", ?c, 2.0) (1, 0xs01, "a", ?c, 2.0)
> cmpAll addOne addOne
> cmpAll (addN 1) (addN 2)
> cmpAll (addN 2) (addN 2)
> sortU [(3, "c"), (1, "b"), (2, "a"), (1, "a"), (3, "a")]
> sortU [Some 3, None, Some 1, None, Some 2]
> sortU [[2, 1], [1, 2, 3], [], [1, 2]]
> sortU [-1.5, 2.0, -0.0, 0.0, 1e10, -1e10]
> countBelow 100000

cmpArrays : '{IO, Exception} (Boolean, Int, Boolean, Int, Boolean, Int)
cmpArrays = do
  a = IO.arrayOf 1 3
  b = IO.arrayOf 1 3
  MutableArray.write b 2 5
  fa = MutableArray.freeze! a
  fb = MutableArray.freeze! b
  ba = IO.bytearrayOf 7 4
  bb = IO.bytearrayOf 7 5
  fba = MutableByteArray.freeze! ba
  fbb = MutableByteArray.freeze! bb
  (fa Universal.== fb, Universal.compare fa fb, fa Universal.== fa, Universal.compare fb fa, fba Universal.== fbb, Universal.compare fba fbb)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural type Shape

  + addN         : Nat -> Nat -> Nat
  + addOne       : Nat -> Nat
  + cmpAll       : a
                   -> a
                   -> ( Boolean,
                     Boolean,
                     Boolean,
                     Boolean,
                     Boolean,
                     Int)
  + cmpArrays    : '{IO, Exception} ( Boolean,
                     Int,
                     Boolean,
                     Int,
                     Boolean,
                     Int)
  + countBelow   : Nat -> Nat
  + insertSorted : a -> [a] -> [a]
  + sortU        : [a] -> [a]

  Run `update` to apply these changes to your codebase.

    34 | > cmpAll (1, "a") (1, "b")
           ⧩
           (false, true, true, false, false, -1)

    35 | > cmpAll (1, "b") (1, "a")
           ⧩
           (false, false, false, true, true, +1)

    36 | > cmpAll (2, "a") (2, "a")
           ⧩
           (true, false, true, false, true, +0)

    37 | > cmpAll (Line 1 2) (Line 1 3)
           ⧩
           (false, true, true, false, false, -1)

    38 | > cmpAll (Tri 1 2 3) (Tri 1 2 3)
           ⧩
           (true, false, true, false, true, +0)

    39 | > cmpAll Dot (Line 0 0)
           ⧩
           (false, true, true, false, false, -1)

    40 | > cmpAll (Some 1) None
           ⧩
           (false, true, true, false, false, -1)

    41 | > cmpAll (Some (Some 1)) (Some (Some 2))
           ⧩
           (false, true, true, false, false, -1)

    42 | > cmpAll [1, 2, 3] [1, 2]
           ⧩
           (false, false, false, true, true, +1)

    43 | > cmpAll [(1, "x"), (2, "y")] [(1, "x"), (2, "z")]
           ⧩
           (false, true, true, false, false, -1)

    44 | > cmpAll ([] : [Nat]) []
           ⧩
           (true, false, true, false, true, +0)

    45 | > cmpAll [Some "a", None] [Some "a", None]
           ⧩
           (true, false, true, false, true, +0)

    46 | > cmpAll (Any +1) (Any 1)
           ⧩
           (true, false, true, false, true, +0)

    47 | > cmpAll (Any -1) (Any 1)
           ⧩
           (false, true, true, false, false, -1)

    48 | > cmpAll (Any ?a) (Any 97)
           ⧩
           (false, true, true, false, false, -1)

    49 | > cmpAll 1.5 2.5
           ⧩
           (false, true, true, false, false, -1)

    50 | > cmpAll -1.0 -2.0
           ⧩
           (false, false, false, true, true, +1)

    51 | > cmpAll -1.0 2.0
           ⧩
           (false, true, true, false, false, -1)

    52 | > cmpAll 0.0 -0.0
           ⧩
           (false, false, true, false, true, +0)

    53 | > cmpAll 0.0 -1.0
           ⧩
           (false, false, false, true, true, +1)

    54 | > cmpAll -1.0e10 0.0
           ⧩
           (false, true, true, false, false, -1)

    55 | > cmpAll (0.0 Float./ 0.0) (0.0 Float./ 0.0)
           ⧩
           (true, false, true, false, true, +0)

    56 | > cmpAll ?a ?b
           ⧩
           (false, true, true, false, false, -1)

    57 | > cmpAll true false
           ⧩
           (false, false, false, true, true, +1)

    58 | > cmpAll false false
           ⧩
           (true, false, true, false, true, +0)

    59 | > cmpAll +3 -3
           ⧩
           (false, false, false, true, true, +1)

    60 | > cmpAll 18446744073709551615 1
           ⧩
           (false, false, false, true, true, +1)

    61 | > cmpAll "abc" "abd"
           ⧩
           (false, true, true, false, false, -1)

    62 | > cmpAll 0xs01 0xs0100
           ⧩
           (false, true, true, false, false, -1)

    63 | > cmpAll (1, 0xs01, "a", ?c, 2.0) (1, 0xs01, "a", ?c, 2.0)
           ⧩
           (true, false, true, false, true, +0)

    64 | > cmpAll addOne addOne
           ⧩
           (true, false, true, false, true, +0)

    65 | > cmpAll (addN 1) (addN 2)
           ⧩
           (false, true, true, false, false, -1)

    66 | > cmpAll (addN 2) (addN 2)
           ⧩
           (true, false, true, false, true, +0)

    67 | > sortU [(3, "c"), (1, "b"), (2, "a"), (1, "a"), (3, "a")]
           ⧩
           [(1, "a"), (1, "b"), (2, "a"), (3, "a"), (3, "c")]

    68 | > sortU [Some 3, None, Some 1, None, Some 2]
           ⧩
           [Some 1, Some 2, Some 3, None, None]

    69 | > sortU [[2, 1], [1, 2, 3], [], [1, 2]]
           ⧩
           [[], [1, 2], [1, 2, 3], [2, 1]]

    70 | > sortU [-1.5, 2.0, -0.0, 0.0, 1e10, -1e10]
           ⧩
           [-1.0e10, -1.5, 0.0, -0.0, 2.0, 1.0e10]

    71 | > countBelow 100000
           ⧩
           50001
```

``` ucm
scratch/main> run cmpArrays

  (false, -1, true, +1, false, -1)
```

## Records

A record literal (`RecPack`), a record pattern or a field read (`RecUnpack`) and a field update
(`RecSet`) are native. The slot of a field is read from the value's own shape, so one function
works on records of every shape its row type admits; `Universal.==`, `compare` and the hash walk
records like data. Two records of different shapes inside an `Any` order by their field names,
which is left to the interpreter.

``` unison
use Nat + - * / == < > <= >=

type Point = Point { x: Nat, y: Nat }

cmpAll : a -> a -> (Boolean, Boolean, Boolean, Boolean, Boolean, Int)
cmpAll x y = (x Universal.== y, x Universal.< y, x Universal.<= y, x Universal.> y, x Universal.>= y, Universal.compare x y)

insertSorted : a -> [a] -> [a]
insertSorted x = cases
  [] -> [x]
  y +: ys -> if x Universal.<= y then x +: (y +: ys) else y +: insertSorted x ys

sortU : [a] -> [a]
sortU xs =
  go acc = cases
    [] -> acc
    x +: rest -> go (insertSorted x acc) rest
  go [] xs

mapList : (a -> b) -> [a] -> [b]
mapList f = cases
  [] -> []
  x +: xs -> f x +: mapList f xs

mkPair : Nat -> Text -> { n: Nat, s: Text }
mkPair n s = { n: n, s: s }

-- row polymorphic: the slot of n differs between the shapes it is applied to
getN : { n: Nat | r } -> Nat
getN r = r@n

sumXY : { x: Nat, y: Nat | r } -> Nat
sumXY = cases { x: x, y: y } -> x + y

bump : { x: Nat | r } -> { x: Nat | r }
bump r = r@x.set (r@x + 1)

five : Nat -> { a: Nat, b: Nat, c: Nat, d: Nat, e: Nat }
five n = { a: n, b: n + 1, c: n + 2, d: n + 3, e: n + 4 }

sumFive : { a: Nat, b: Nat, c: Nat, d: Nat, e: Nat } -> Nat
sumFive = cases { a: a, b: b, c: c, d: d, e: e } -> a + b + c + d + e

nested : Nat -> { inner: { x: Nat, y: Nat }, name: Text }
nested n = { inner: { x: n, y: n * 2 }, name: "n" }

pointY : Point -> Nat
pointY = cases Point { y: y } -> y

-- a refutable field pattern, and a destructuring bind
classify : { x: Nat, y: Nat } -> Nat
classify = cases
  { x: 0, y: y } -> y
  { x: x } -> x * 100

firstX : { x: Nat, y: Nat } -> Nat
firstX r =
  { x: x } = r
  x

-- builds, updates and reads records in a loop, so that the instructions run many times
recordLoop : Nat -> Nat
recordLoop n =
  go i acc = if i == n then acc else
    r = bump { x: i, y: i * 2, tag: "t" }
    go (i + 1) (acc + sumXY r + getN { m: i, n: r@x })
  go 0 0

-- a record update chain
shift : { x: Nat, y: Nat, z: Nat } -> { x: Nat, y: Nat, z: Nat }
shift r = ((r@x.set r@y)@y.set r@z)@z.set r@x

> mkPair 3 "three"
> getN (mkPair 3 "three")
> getN { n: 7 }
> getN { m: "a", n: 8, o: 9.0 }
> getN { a: 1, b: 2, c: 3, n: 4 }
> sumXY { x: 1, y: 2 }
> sumXY { w: 0, x: 1, y: 2, z: 3 }
> sumXY { y: 10, x: 5 }
> bump { x: 1, y: 2 }
> bump { a: "a", x: 10 }
> five 1
> sumFive (five 1)
> nested 4
> (nested 4)@inner@y
> (nested 4)@inner@{x: @x + 100, y: @y * 10}
> shift { x: 1, y: 2, z: 3 }
> { }
> pointY (Point { x: 3, y: 4 })
> Point { x: 3, y: 4 }
> classify { x: 0, y: 7 }
> classify { x: 2, y: 7 }
> firstX { x: 11, y: 12 }
> mapList (@x) [{x: 1, y: 2}, {x: 3, y: 4}]
> mapList (r -> r@x.set 0) [{x: 1, y: 2}, {x: 3, y: 4}]
> mapList (r -> r@n + Text.size r@s) [mkPair 1 "a", mkPair 2 "bc"]
> recordLoop 10000
> cmpAll { x: 1, y: 2 } { x: 1, y: 3 }
> cmpAll { x: 1, y: 2 } { x: 1, y: 2 }
> cmpAll { x: "b" } { x: "a" }
> cmpAll { x: 2, y: 0 } { x: 1, y: 9 }
> cmpAll { } { }
> cmpAll (nested 4) (nested 5)
> cmpAll (Any { x: 1, y: 2 }) (Any { x: 1, y: 3 })
> cmpAll (Any { x: 1 }) (Any { x: 1, y: 2 })
> cmpAll (Any { b: 1 }) (Any { a: 1 })
> sortU [{k: 3, v: "c"}, {k: 1, v: "a"}, {k: 2, v: "b"}, {k: 1, v: "0"}]
> Universal.murmurHashUntyped { x: 1, y: "two" }
> Universal.murmurHashUntyped { y: "two", x: 1 } == Universal.murmurHashUntyped { x: 1, y: "two" }
> Universal.murmurHashUntyped { }
> Universal.murmurHashUntyped (five 3)
> Universal.murmurHashUntyped (nested 1)
> Universal.murmurHashUntyped [{ a: 1 }, { a: 2 }]
> Value.value { x: 1, y: "two" } Universal.== Value.value { y: "two", x: 1 }
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + type Point

  + bump         : {x: Nat | r} -> {x: Nat | r}
  + classify     : {x: Nat, y: Nat} -> Nat
  + cmpAll       : a
                   -> a
                   -> ( Boolean,
                     Boolean,
                     Boolean,
                     Boolean,
                     Boolean,
                     Int)
  + firstX       : {x: Nat, y: Nat} -> Nat
  + five         : Nat
                   -> {a: Nat, b: Nat, c: Nat, d: Nat, e: Nat}
  + getN         : {n: Nat} -> Nat
  + insertSorted : a -> [a] -> [a]
  + mapList      : (a ->{g} b) -> [a] ->{g} [b]
      (also named builtin.meta.Builder.mapList)
  + mkPair       : Nat -> Text -> {n: Nat, s: Text}
  + nested       : Nat -> {inner: {x: Nat, y: Nat}, name: Text}
  + pointY       : Point -> Nat
  + recordLoop   : Nat -> Nat
  + shift        : {x: Nat, y: Nat, z: Nat}
                   -> {x: Nat, y: Nat, z: Nat}
  + sortU        : [a] -> [a]
  + sumFive      : {a: Nat, b: Nat, c: Nat, d: Nat, e: Nat}
                   -> Nat
  + sumXY        : {x: Nat, y: Nat} -> Nat

  Run `update` to apply these changes to your codebase.

    73 | > mkPair 3 "three"
           ⧩
           {n: 3, s: "three"}

    74 | > getN (mkPair 3 "three")
           ⧩
           3

    75 | > getN { n: 7 }
           ⧩
           7

    76 | > getN { m: "a", n: 8, o: 9.0 }
           ⧩
           8

    77 | > getN { a: 1, b: 2, c: 3, n: 4 }
           ⧩
           4

    78 | > sumXY { x: 1, y: 2 }
           ⧩
           3

    79 | > sumXY { w: 0, x: 1, y: 2, z: 3 }
           ⧩
           3

    80 | > sumXY { y: 10, x: 5 }
           ⧩
           15

    81 | > bump { x: 1, y: 2 }
           ⧩
           {x: 2, y: 2}

    82 | > bump { a: "a", x: 10 }
           ⧩
           {a: "a", x: 11}

    83 | > five 1
           ⧩
           {a: 1, b: 2, c: 3, d: 4, e: 5}

    84 | > sumFive (five 1)
           ⧩
           15

    85 | > nested 4
           ⧩
           {inner: {x: 4, y: 8}, name: "n"}

    86 | > (nested 4)@inner@y
           ⧩
           8

    87 | > (nested 4)@inner@{x: @x + 100, y: @y * 10}
           ⧩
           {inner: {x: 104, y: 80}, name: "n"}

    88 | > shift { x: 1, y: 2, z: 3 }
           ⧩
           {x: 2, y: 3, z: 1}

    89 | > { }
           ⧩
           {}

    90 | > pointY (Point { x: 3, y: 4 })
           ⧩
           4

    91 | > Point { x: 3, y: 4 }
           ⧩
           Point {x: 3, y: 4}

    92 | > classify { x: 0, y: 7 }
           ⧩
           7

    93 | > classify { x: 2, y: 7 }
           ⧩
           200

    94 | > firstX { x: 11, y: 12 }
           ⧩
           11

    95 | > mapList (@x) [{x: 1, y: 2}, {x: 3, y: 4}]
           ⧩
           [1, 3]

    96 | > mapList (r -> r@x.set 0) [{x: 1, y: 2}, {x: 3, y: 4}]
           ⧩
           [{x: 0, y: 2}, {x: 0, y: 4}]

    97 | > mapList (r -> r@n + Text.size r@s) [mkPair 1 "a", mkPair 2 "bc"]
           ⧩
           [2, 4]

    98 | > recordLoop 10000
           ⧩
           200000000

    99 | > cmpAll { x: 1, y: 2 } { x: 1, y: 3 }
           ⧩
           (false, true, true, false, false, -1)

    100 | > cmpAll { x: 1, y: 2 } { x: 1, y: 2 }
            ⧩
            (true, false, true, false, true, +0)

    101 | > cmpAll { x: "b" } { x: "a" }
            ⧩
            (false, false, false, true, true, +1)

    102 | > cmpAll { x: 2, y: 0 } { x: 1, y: 9 }
            ⧩
            (false, false, false, true, true, +1)

    103 | > cmpAll { } { }
            ⧩
            (true, false, true, false, true, +0)

    104 | > cmpAll (nested 4) (nested 5)
            ⧩
            (false, true, true, false, false, -1)

    105 | > cmpAll (Any { x: 1, y: 2 }) (Any { x: 1, y: 3 })
            ⧩
            (false, true, true, false, false, -1)

    106 | > cmpAll (Any { x: 1 }) (Any { x: 1, y: 2 })
            ⧩
            (false, true, true, false, false, -1)

    107 | > cmpAll (Any { b: 1 }) (Any { a: 1 })
            ⧩
            (false, false, false, true, true, +1)

    108 | > sortU [{k: 3, v: "c"}, {k: 1, v: "a"}, {k: 2, v: "b"}, {k: 1, v: "0"}]
            ⧩
            [ {k: 1, v: "0"}
            , {k: 1, v: "a"}
            , {k: 2, v: "b"}
            , {k: 3, v: "c"}
            ]

    109 | > Universal.murmurHashUntyped { x: 1, y: "two" }
            ⧩
            4393921531997892843

    110 | > Universal.murmurHashUntyped { y: "two", x: 1 } == Universal.murmurHashUntyped { x: 1, y: "two" }
            ⧩
            true

    111 | > Universal.murmurHashUntyped { }
            ⧩
            18141272173630156384

    112 | > Universal.murmurHashUntyped (five 3)
            ⧩
            17374375190455785819

    113 | > Universal.murmurHashUntyped (nested 1)
            ⧩
            6686457496765184676

    114 | > Universal.murmurHashUntyped [{ a: 1 }, { a: 2 }]
            ⧩
            6187858042067279575

    115 | > Value.value { x: 1, y: "two" } Universal.== Value.value { y: "two", x: 1 }
            ⧩
            false
```

## Wide constructors and values of different types inside Any

Constructors with up to six fields are flat closures (one per field count); seven or more
hold their fields in two arrays. Each shape is built, matched, compared and hashed here, and
two values of different types inside `Any` order by their type references, as before.

``` unison
use Nat + - * ==

structural type Wide5 = Wide5 Nat Text Nat Nat Nat
structural type Wide6 = Wide6 Nat Nat Text Nat Nat Nat
structural type Wide7 = Wide7 Nat Nat Nat Text Nat Nat Nat
structural type Wide8 = Wide8 Nat Nat Nat Nat Text Nat Nat Nat | Narrow Nat

sum5 : Wide5 -> Nat
sum5 = cases Wide5 a t b c d -> a + b + c + d + Text.size t

sum6 : Wide6 -> Nat
sum6 = cases Wide6 a b t c d e -> a + b + c + d + e + Text.size t

sum7 : Wide7 -> Nat
sum7 = cases Wide7 a b c t d e f -> a + b + c + d + e + f + Text.size t

sum8 : Wide8 -> Nat
sum8 = cases
  Wide8 a b c d t e f g -> a + b + c + d + e + f + g + Text.size t
  Narrow n -> n

mk8 : Nat -> Wide8
mk8 i = if Nat.mod i 2 == 0 then Wide8 i 1 2 3 "four" 5 6 7 else Narrow i

wideLoop : Nat -> Nat
wideLoop n =
  go acc i =
    if i == n then acc
    else go (acc + sum5 (Wide5 i "a" 1 2 3) + sum6 (Wide6 i 1 "bb" 2 3 4) + sum7 (Wide7 i 1 2 "ccc" 3 4 5) + sum8 (mk8 i)) (i + 1)
  go 0 0

last8 : Wide8 -> Nat
last8 = cases
  Wide8 _ _ _ _ _ _ _ g -> g
  Narrow n -> n

cmpAll : a -> a -> (Boolean, Boolean, Boolean, Boolean, Boolean, Int)
cmpAll x y = (x Universal.== y, x Universal.< y, x Universal.<= y, x Universal.> y, x Universal.>= y, Universal.compare x y)

> wideLoop 1000
> sum5 (Wide5 1 "xy" 2 3 4)
> sum7 (Wide7 1 2 3 "" 4 5 6)
> last8 (Wide8 1 2 3 4 "t" 5 6 7)
> last8 (Narrow 9)
> List.map sum8 [mk8 0, mk8 1, mk8 2]
> cmpAll (Wide5 1 "a" 2 3 4) (Wide5 1 "a" 2 3 4)
> cmpAll (Wide6 1 2 "a" 3 4 5) (Wide6 1 2 "a" 3 4 6)
> cmpAll (Wide7 1 2 3 "a" 4 5 6) (Wide7 1 2 3 "b" 4 5 6)
> cmpAll (Wide8 1 2 3 4 "a" 5 6 7) (Wide8 1 2 3 4 "a" 5 6 7)
> cmpAll (Wide8 1 2 3 4 "a" 5 6 7) (Narrow 1)
> cmpAll (Any (Wide5 1 "a" 2 3 4)) (Any (Wide6 1 2 "a" 3 4 5))
> cmpAll (Any (Wide6 1 2 "a" 3 4 5)) (Any (Wide5 1 "a" 2 3 4))
> cmpAll (Any (Narrow 1)) (Any (Some 1))
> cmpAll (Any 1) (Any (Wide7 1 2 3 "a" 4 5 6))
> Universal.murmurHashUntyped (Wide5 1 "a" 2 3 4)
> Universal.murmurHashUntyped (Wide7 1 2 3 "a" 4 5 6)
> Universal.murmurHashUntyped (Wide8 1 2 3 4 "a" 5 6 7)
> Value.value (Wide7 1 2 3 "a" 4 5 6) Universal.== Value.value (Wide7 1 2 3 "a" 4 5 6)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural type Wide5
  + structural type Wide6
  + structural type Wide7
  + structural type Wide8

  + cmpAll   : a
               -> a
               -> ( Boolean,
                 Boolean,
                 Boolean,
                 Boolean,
                 Boolean,
                 Int)
  + last8    : Wide8 -> Nat
  + mk8      : Nat -> Wide8
  + sum5     : Wide5 -> Nat
  + sum6     : Wide6 -> Nat
  + sum7     : Wide7 -> Nat
  + sum8     : Wide8 -> Nat
  + wideLoop : Nat -> Nat

  Run `update` to apply these changes to your codebase.

    40 | > wideLoop 1000
           ⧩
           2049000

    41 | > sum5 (Wide5 1 "xy" 2 3 4)
           ⧩
           12

    42 | > sum7 (Wide7 1 2 3 "" 4 5 6)
           ⧩
           21

    43 | > last8 (Wide8 1 2 3 4 "t" 5 6 7)
           ⧩
           7

    44 | > last8 (Narrow 9)
           ⧩
           9

    45 | > List.map sum8 [mk8 0, mk8 1, mk8 2]
           ⧩
           [28, 1, 30]

    46 | > cmpAll (Wide5 1 "a" 2 3 4) (Wide5 1 "a" 2 3 4)
           ⧩
           (true, false, true, false, true, +0)

    47 | > cmpAll (Wide6 1 2 "a" 3 4 5) (Wide6 1 2 "a" 3 4 6)
           ⧩
           (false, true, true, false, false, -1)

    48 | > cmpAll (Wide7 1 2 3 "a" 4 5 6) (Wide7 1 2 3 "b" 4 5 6)
           ⧩
           (false, true, true, false, false, -1)

    49 | > cmpAll (Wide8 1 2 3 4 "a" 5 6 7) (Wide8 1 2 3 4 "a" 5 6 7)
           ⧩
           (true, false, true, false, true, +0)

    50 | > cmpAll (Wide8 1 2 3 4 "a" 5 6 7) (Narrow 1)
           ⧩
           (false, true, true, false, false, -1)

    51 | > cmpAll (Any (Wide5 1 "a" 2 3 4)) (Any (Wide6 1 2 "a" 3 4 5))
           ⧩
           (false, true, true, false, false, -1)

    52 | > cmpAll (Any (Wide6 1 2 "a" 3 4 5)) (Any (Wide5 1 "a" 2 3 4))
           ⧩
           (false, false, false, true, true, +1)

    53 | > cmpAll (Any (Narrow 1)) (Any (Some 1))
           ⧩
           (false, false, false, true, true, +1)

    54 | > cmpAll (Any 1) (Any (Wide7 1 2 3 "a" 4 5 6))
           ⧩
           (false, true, true, false, false, -1)

    55 | > Universal.murmurHashUntyped (Wide5 1 "a" 2 3 4)
           ⧩
           11652843823105925464

    56 | > Universal.murmurHashUntyped (Wide7 1 2 3 "a" 4 5 6)
           ⧩
           13388258010007196895

    57 | > Universal.murmurHashUntyped (Wide8 1 2 3 4 "a" 5 6 7)
           ⧩
           7694229926377012766

    58 | > Value.value (Wide7 1 2 3 "a" 4 5 6) Universal.== Value.value (Wide7 1 2 3 "a" 4 5 6)
           ⧩
           false
```

## Texts and lists as closure constructors

A text and a list are closure constructors of their own (one object each, since
2026-10-15), not foreign values. They still reflect, decompile, hash and compare as they
did: inside `Any` a text or a list orders after data and after an unboxed value, as the
foreign values they were, and two texts or two lists compare by contents.

``` unison
use Nat + ==

textsAndLists : Nat -> (Text, [Nat], Nat)
textsAndLists n =
  go acc t i =
    if i == n then (t, acc, List.size acc + Text.size t)
    else go (i +: acc) (t ++ Nat.toText i) (i + 1)
  go [] "" 0

cmpAll : a -> a -> (Boolean, Boolean, Boolean, Boolean, Boolean, Int)
cmpAll x y = (x Universal.== y, x Universal.< y, x Universal.<= y, x Universal.> y, x Universal.>= y, Universal.compare x y)

> textsAndLists 12
> cmpAll (Any "ab") (Any "b")
> cmpAll (Any [1, 2]) (Any [1, 3])
> cmpAll (Any "a") (Any (Some 1))
> cmpAll (Any [1]) (Any (Some 1))
> cmpAll (Any 1) (Any "a")
> cmpAll (Any 1) (Any [1])
> cmpAll (Some "a") (Some "a")
> cmpAll ["a", "b"] ["a", "c"]
> Universal.murmurHashUntyped "hello"
> Universal.murmurHashUntyped (1, "two", [3])
> Value.serialize (Value.value ("a", [1, 2])) Universal.== Value.serialize (Value.value ("a", [1, 2]))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + cmpAll        : a
                    -> a
                    -> ( Boolean,
                      Boolean,
                      Boolean,
                      Boolean,
                      Boolean,
                      Int)
  + textsAndLists : Nat -> (Text, [Nat], Nat)

  Run `update` to apply these changes to your codebase.

    13 | > textsAndLists 12
           ⧩
           ( "01234567891011"
           , [11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1, 0]
           , 26
           )

    14 | > cmpAll (Any "ab") (Any "b")
           ⧩
           (false, true, true, false, false, -1)

    15 | > cmpAll (Any [1, 2]) (Any [1, 3])
           ⧩
           (false, true, true, false, false, -1)

    16 | > cmpAll (Any "a") (Any (Some 1))
           ⧩
           (false, false, false, true, true, +1)

    17 | > cmpAll (Any [1]) (Any (Some 1))
           ⧩
           (false, false, false, true, true, +1)

    18 | > cmpAll (Any 1) (Any "a")
           ⧩
           (false, true, true, false, false, -1)

    19 | > cmpAll (Any 1) (Any [1])
           ⧩
           (false, true, true, false, false, -1)

    20 | > cmpAll (Some "a") (Some "a")
           ⧩
           (true, false, true, false, true, +0)

    21 | > cmpAll ["a", "b"] ["a", "c"]
           ⧩
           (false, true, true, false, false, -1)

    22 | > Universal.murmurHashUntyped "hello"
           ⧩
           4369220150815630094

    23 | > Universal.murmurHashUntyped (1, "two", [3])
           ⧩
           5775252499904138194

    24 | > Value.serialize (Value.value ("a", [1, 2])) Universal.== Value.serialize (Value.value ("a", [1, 2]))
           ⧩
           true
```

## Bytes as a closure constructor

A bytes value is a closure constructor of its own (one object, since 2026-10-16), after
the six tagged ones, like texts and lists the day before. It still reflects, decompiles,
hashes and compares as it did: inside `Any` it orders after data and after an unboxed
value, as the foreign value it was, and two bytes values compare by contents.

``` unison
use Nat + ==

bytesRound : Nat -> (Nat, Optional Nat, Bytes, Bytes, [Nat])
bytesRound n =
  go acc i = if i == n then acc else go (acc ++ Bytes.fromList [Nat.mod (i * 7) 256]) (i + 1)
  bs = go 0xs 0
  (Bytes.size bs, Bytes.at 3 bs, Bytes.take 4 bs, Bytes.drop (n - 2) bs, Bytes.toList (Bytes.take 3 (Bytes.drop 5 bs)))

cmpB : a -> a -> (Boolean, Boolean, Boolean, Boolean, Boolean, Int)
cmpB x y = (x Universal.== y, x Universal.< y, x Universal.<= y, x Universal.> y, x Universal.>= y, Universal.compare x y)

> bytesRound 12
> (0xs0102, [0xsff, 0xs], Some 0xsdeadbeef)
> cmpB (Any 0xs01) (Any 0xs0102)
> cmpB (Any 0xs02) (Any 0xs0102)
> cmpB (Any 0xs01) (Any (Some 1))
> cmpB (Any 1) (Any 0xs01)
> cmpB (Some 0xs01) (Some 0xs01)
> cmpB [0xs01, 0xs02] [0xs01, 0xs03]
> Universal.murmurHashUntyped 0xs68656c6c6f
> Universal.murmurHashUntyped (1, "two", 0xs03)
> Value.serialize (Value.value (0xs0102, [1, 2])) Universal.== Value.serialize (Value.value (0xs0102, [1, 2]))
> Text.toUtf8 "héllo"
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + bytesRound : Nat -> (Nat, Optional Nat, Bytes, Bytes, [Nat])
  + cmpB       : a
                 -> a
                 -> ( Boolean,
                   Boolean,
                   Boolean,
                   Boolean,
                   Boolean,
                   Int)

  Run `update` to apply these changes to your codebase.

    12 | > bytesRound 12
           ⧩
           (12, Some 21, 0xs00070e15, 0xs464d, [35, 42, 49])

    13 | > (0xs0102, [0xsff, 0xs], Some 0xsdeadbeef)
           ⧩
           (0xs0102, [0xsff, 0xs], Some 0xsdeadbeef)

    14 | > cmpB (Any 0xs01) (Any 0xs0102)
           ⧩
           (false, true, true, false, false, -1)

    15 | > cmpB (Any 0xs02) (Any 0xs0102)
           ⧩
           (false, false, false, true, true, +1)

    16 | > cmpB (Any 0xs01) (Any (Some 1))
           ⧩
           (false, false, false, true, true, +1)

    17 | > cmpB (Any 1) (Any 0xs01)
           ⧩
           (false, true, true, false, false, -1)

    18 | > cmpB (Some 0xs01) (Some 0xs01)
           ⧩
           (true, false, true, false, true, +0)

    19 | > cmpB [0xs01, 0xs02] [0xs01, 0xs03]
           ⧩
           (false, true, true, false, false, -1)

    20 | > Universal.murmurHashUntyped 0xs68656c6c6f
           ⧩
           10357903394089648079

    21 | > Universal.murmurHashUntyped (1, "two", 0xs03)
           ⧩
           13437705009603678780

    22 | > Value.serialize (Value.value (0xs0102, [1, 2])) Universal.== Value.serialize (Value.value (0xs0102, [1, 2]))
           ⧩
           true

    23 | > Text.toUtf8 "héllo"
           ⧩
           0xs68c3a96c6c6f
```

## Bounds and limits

Cases from the security review of 2026-10-24. The offsets here wrap around when a length is added to
them, so a check of the sum alone would pass and the copy would run with a negative offset; native
code and the interpreter both check the offset and the length against the size separately and raise.

``` unison
catchL : '{IO, Exception} a ->{IO} Either Text a
catchL c = handle c() with cases
  { a } -> Right a
  { Exception.raise f -> _ } -> match f with Failure _ msg _ -> Left msg

wrapped : '{IO} (Either Text (), Either Text Nat, Either Text Nat, Either Text (), Either Text (), Either Text Bytes, Either Text ())
wrapped = do
  b = IO.bytearrayOf 7 16
  m = IO.arrayOf 1 8
  frozen = MutableByteArray.freeze! (IO.bytearrayOf 3 16)
  (catchL '(MutableByteArray.copyTo! b 18446744073709551615 b 0 1),
   catchL '(ImmutableByteArray.size (MutableByteArray.freeze b 18446744073709551552 64)),
   catchL '(ImmutableArray.size (MutableArray.freeze m 18446744073709551611 6)),
   catchL '(MutableArray.copyTo! m 18446744073709551611 m 0 6),
   catchL '(MutableByteArray.copyTo! b 1 b 0 18446744073709551615),
   catchL '(ImmutableByteArray.toBytes frozen 18446744073709551552 64),
   catchL '(ImmutableArray.copyTo! m 18446744073709551611 (MutableArray.freeze! (IO.arrayOf 2 8)) 0 6))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + catchL  : '{IO, Exception} a ->{IO} Either Text a
  + wrapped : '{IO} ( Either Text (),
                Either Text Nat,
                Either Text Nat,
                Either Text (),
                Either Text (),
                Either Text Bytes,
                Either Text ())

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run wrapped

  ( Left "MutableByteArray.copyTo!: array index out of bounds"
  , Left "MutableByteArray.freeze: array index out of bounds"
  , Left "MutableArray.freeze: array index out of bounds"
  , Left "MutableArray.copyTo!: array index out of bounds"
  , Left "MutableByteArray.copyTo!: array index out of bounds"
  , Left "ImmutableByteArray_toBytes: array index out of bounds"
  , Left "ImmutableArray.copyTo!: array index out of bounds"
  )
```

A closure that captured many variables, called in `Let` position from a deep frame while the stack
is growing (the matrix runs this under `ustack=4`): the check that the captured arguments fit has to
measure from the call's own frame base, not the function's.

``` unison
use Nat + - * / == < > <= >=

wide : Nat -> (Nat -> Nat)
wide k =
  a1 = k + 1
  a2 = k + 2
  a3 = k + 3
  a4 = k + 4
  a5 = k + 5
  a6 = k + 6
  a7 = k + 7
  a8 = k + 8
  a9 = k + 9
  a10 = k + 10
  a11 = k + 11
  a12 = k + 12
  a13 = k + 13
  a14 = k + 14
  a15 = k + 15
  a16 = k + 16
  a17 = k + 17
  a18 = k + 18
  a19 = k + 19
  a20 = k + 20
  x -> x + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10 + a11 + a12 + a13 + a14 + a15 + a16 + a17 + a18 + a19 + a20

deepCalls : Nat -> (Nat -> Nat) -> Nat
deepCalls n f =
  if n == 0 then 0
  else
    b1 = n * 2
    b2 = b1 + 1
    b3 = b2 + 1
    b4 = b3 + 1
    b5 = b4 + 1
    b6 = b5 + 1
    rest = deepCalls (n - 1) f
    here = f n
    rest + here + b6 - b1

> deepCalls 300 (wide 3)
> deepCalls 7 (wide 100)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + deepCalls : Nat -> (Nat ->{g} Nat) ->{g} Nat
  + wide      : Nat -> Nat -> Nat

  Run `update` to apply these changes to your codebase.

    41 | > deepCalls 300 (wide 3)
           ⧩
           127650

    42 | > deepCalls 7 (wide 100)
           ⧩
           15533
```

A non-tail call nested in many inline bindings, recursing deeply: each native frame that unwinds
through an exit writes one frame record per enclosing binding, and the record buffer's bound is
checked before the records are written (the matrix runs this under `cstack=2048` and `cstack=4096`,
small budgets that make the recursion exit and re-enter many times).

``` unison
use Nat + - * / == < > <= >=

nested : Nat -> Nat
nested n =
  if n == 0 then 0
  else
    a =
      b =
        c =
          d =
            e =
              f =
                g =
                  h =
                    i =
                      j =
                        k =
                          l = nested (n - 1)
                          l + 1
                        k + 1
                      j + 1
                    i + 1
                  h + 1
                g + 1
              f + 1
            e + 1
          d + 1
        c + 1
      b + 1
    a + 1

> nested 200
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + nested : Nat -> Nat

  Run `update` to apply these changes to your codebase.

    32 | > nested 200
           ⧩
           2400
```

A case mapping that changes the character count: "ß" uppercases to "SS", so the text's size is
recomputed rather than carried over (the native helper takes only ASCII; this one is the
interpreter's).

``` unison
> Text.size (Text.toUppercase "straße")
> Text.toUppercase "straße"
> Text.toLowercase "İ"
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Text.size (Text.toUppercase "straße")
          ⧩
          7

    2 | > Text.toUppercase "straße"
          ⧩
          "STRASSE"

    3 | > Text.toLowercase "İ"
          ⧩
          "i̇"
```

## Field counts come from the object

A match arm reads the fields its constructor has, and the count it reads comes from the value
being matched, not from any declaration of the type: the pointer tag for constructors of up to
six fields, the lengths of the two field arrays for wider ones. A value that reaches a match
with another type's shape (which only `Any.unsafeExtract` can arrange) is handled the same way
in both modes: one of another type with the same number of fields is taken apart as if it were
this one, and one with a different number of fields is a runtime error, raised by the
interpreter before any field is pushed (native code exits to it at the match).

``` unison
use Nat +

structural type Seven = Seven Nat Nat Nat Nat Nat Nat Nat
structural type Eight = Eight Nat Nat Nat Nat Nat Nat Nat Nat
unique type Other7 = Other7 Nat Nat Nat Nat Nat Nat Nat

sumSeven : Seven -> Nat
sumSeven = cases Seven a b c d e f g -> a + b + c + d + e + f + g

firstEight : Eight -> Nat
firstEight = cases Eight a _ _ _ _ _ _ _ -> a

asSeven : a -> Seven
asSeven x = Any.unsafeExtract (Any x)

asEight : a -> Eight
asEight x = Any.unsafeExtract (Any x)

> sumSeven (Seven 1 2 3 4 5 6 7)
> sumSeven (asSeven (Other7 1 1 1 1 1 1 1))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural type Eight
  + type Other7
  + structural type Seven

  + asEight    : a -> Eight
  + asSeven    : a -> Seven
  + firstEight : Eight -> Nat
  + sumSeven   : Seven -> Nat

  Run `update` to apply these changes to your codebase.

    19 | > sumSeven (Seven 1 2 3 4 5 6 7)
           ⧩
           28

    20 | > sumSeven (asSeven (Other7 1 1 1 1 1 1 1))
           ⧩
           7
```

``` ucm :hide
scratch/main> add
```

A value with fewer fields than the arm binds, and one with more:

``` unison :error
> firstEight (asEight (Seven 10 2 3 4 5 6 7))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

  ❗️

  Sorry – I’ve encountered a Unison runtime error.

    dataBranch: a value with the wrong number of fields
        type: #apdap1h2t8
        data tag: 0
        the arm binds 8 fields, the value has 7

  Please report it at
  https://github.com/unisonweb/unison/issues/new/choose.
```

``` unison :error
> sumSeven (asSeven (Eight 1 2 3 4 5 6 7 800))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

  ❗️

  Sorry – I’ve encountered a Unison runtime error.

    dataBranch: a value with the wrong number of fields
        type: #2r0v3aeaif
        data tag: 0
        the arm binds 7 fields, the value has 8

  Please report it at
  https://github.com/unisonweb/unison/issues/new/choose.
```

## Stack arguments and an early return

`go` has four arguments (its two parameters and the two it captures), one pair more than arm64
passes in registers, and returns before any call when `i == n`. A worker entered by a real call on
that path, which the stress rows force (`callee`, which sends calls through the interpreter and in
through the wrapper, and `poll`, whose re-entry function calls the worker through its register
entry on the last iteration), returned without popping its stack argument under LLVM's shrink
wrapping and crashed the caller's return (2026-11-05; `-enable-shrink-wrap=false` in `jit_llvm.c`).

``` unison
use Nat + ==

structural type Cons a = Nil | Cons a (Cons a)

Cons.range : Nat -> Nat -> Cons Nat
Cons.range lo hi =
  go acc i = if i == lo then Cons.Cons i acc else go (Cons.Cons i acc) (Nat.drop i 1)
  if Nat.lteq hi lo then Cons.Nil else go Cons.Nil (Nat.drop hi 1)

Cons.head : Cons a -> Optional a
Cons.head = cases
  Cons.Nil -> None
  Cons.Cons h _ -> Some h

headLoop : Nat -> Cons Nat -> Nat
headLoop n c =
  go acc i =
    if i == n then acc
    else match Cons.head c with
      None -> go acc (i + 1)
      Some h -> go (acc + h) (i + 1)
  go 0 0

> headLoop 10000 (Cons.range 5 10)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural type Cons a

  + Cons.head  : Cons a -> Optional a
  + Cons.range : Nat -> Nat -> Cons Nat
  + headLoop   : Nat -> Cons Nat -> Nat

  Run `update` to apply these changes to your codebase.

    24 | > headLoop 10000 (Cons.range 5 10)
           ⧩
           50000
```

## Arguments past the registers

On arm64 a worker's first three argument pairs travel in registers and the rest through the
context, never on the C stack (design.md, "The register entry"): after a call to a function that
pops its own stack arguments, LLVM's arm64 backend can reload a spilled value from the wrong slot
(2026-12-01, `transcripts-manual/jit-loops-crash.md`). Here every argument's position shows in
the result: `wide8` rotates its eight on each step and is called twice, not in tail position,
with values live across the calls; `ping` (five) and `pong` (seven) tail call each other, so each
puts its arguments where the other's were; and `many` has 67, more than registers and context
hold, so it has no worker there.

``` unison
use Nat + * ==

wide8 : Nat -> Text -> Nat -> Text -> Nat -> Text -> Nat -> Text -> (Nat, Text)
wide8 a s b t c u d v =
  if a == 0 then (b + (10 * c) + (100 * d), s Text.++ t Text.++ u Text.++ v)
  else wide8 (Nat.drop a 1) t c u d v (b + 1) s

wideCalls : Nat -> [(Nat, Text)]
wideCalls n =
  go i acc =
    if i == n then acc
    else
      p = wide8 i "a" 1 "b" 2 "c" 3 "d"
      q = wide8 (i + 1) "w" 4 "x" 5 "y" 6 "z"
      go (i + 1) (List.snoc (List.snoc acc p) q)
  go 0 []

ping : Nat -> Nat -> Nat -> Nat -> Nat -> Nat
ping n a b c d =
  if n == 0 then a + (10 * b) + (100 * c) + (1000 * d)
  else pong (Nat.drop n 1) d a b c 7 "x"

pong : Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Text -> Nat
pong n a b c d e t =
  if n == 0 then e + Text.size t + a + (10 * b) + (100 * c) + (1000 * d)
  else ping (Nat.drop n 1) b c d a

many : Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat
many n a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16 a17 a18 a19 a20 a21 a22 a23 a24 a25 a26 a27 a28 a29 a30 a31 a32 a33 a34 a35 a36 a37 a38 a39 a40 a41 a42 a43 a44 a45 a46 a47 a48 a49 a50 a51 a52 a53 a54 a55 a56 a57 a58 a59 a60 a61 a62 a63 a64 a65 a66 =
  if n == 0 then a1 + (1000 * a2) + (1000000 * a34) + (1000000000 * a66)
  else many (Nat.drop n 1) a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16 a17 a18 a19 a20 a21 a22 a23 a24 a25 a26 a27 a28 a29 a30 a31 a32 a33 a34 a35 a36 a37 a38 a39 a40 a41 a42 a43 a44 a45 a46 a47 a48 a49 a50 a51 a52 a53 a54 a55 a56 a57 a58 a59 a60 a61 a62 a63 a64 a65 a66 a1

manyFrom : Nat -> Nat
manyFrom n = many n 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66

each : (Nat -> a) -> [Nat] -> [a]
each f = cases
  [] -> []
  h +: t -> List.cons (f h) (each f t)

> wideCalls 6
> each (n -> ping n 1 2 3 4) [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
> each manyFrom [0, 1, 2, 33, 65, 66, 67, 1000]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + each      : (Nat ->{g} a) -> [Nat] ->{g} [a]
  + many      : Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
  + manyFrom  : Nat -> Nat
  + ping      : Nat -> Nat -> Nat -> Nat -> Nat -> Nat
  + pong      : Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Nat
                -> Text
                -> Nat
  + wide8     : Nat
                -> Text
                -> Nat
                -> Text
                -> Nat
                -> Text
                -> Nat
                -> Text
                -> (Nat, Text)
  + wideCalls : Nat -> [(Nat, Text)]

  Run `update` to apply these changes to your codebase.

    41 | > wideCalls 6
           ⧩
           [ (321, "abcd")
           , (565, "xyzw")
           , (232, "bcda")
           , (656, "yzwx")
           , (323, "cdab")
           , (765, "zwxy")
           , (432, "dabc")
           , (676, "wxyz")
           , (343, "abcd")
           , (767, "xyzw")
           , (434, "bcda")
           , (876, "yzwx")
           ]

    42 | > each (n -> ping n 1 2 3 4) [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
           ⧩
           [ 4321
           , 3222
           , 4321
           , 3222
           , 4321
           , 3222
           , 4321
           , 3222
           , 4321
           , 3222
           ]

    43 | > each manyFrom [0, 1, 2, 33, 65, 66, 67, 1000]
           ⧩
           [ 66034002001
           , 1035003002
           , 2036004003
           , 33001035034
           , 65033001066
           , 66034002001
           , 1035003002
           , 10044012011
           ]
```

## A small constructor yielded to a callback

A handler's pure case returns `Some a` or `Right a` wide (the witness in the value slot, the
field below it), and the handled thunk is forced by `tryEval`, whose nested evaluation reads its
result through a callback frame. The frame handed the slot to the hook as it was, so the hook saw
the witness (unisonweb/unison\#6333 and \#6334, 2026-11-07: `Threads.run` returned a closure, and a
`Failure` reached a match as a witness); it boxes the slot first now, as a handler frame does.
The interpreter alone showed it, with the convention on.

``` unison
structural ability Ask where
  ask : Nat

handled : '{g, Ask} a ->{g} Optional a
handled p = handle p() with cases
  { Ask.ask -> k } -> handled do k 1
  { a } -> Some a

eitherHandled : '{g, Ask} a ->{g} Either Text a
eitherHandled p = handle p() with cases
  { Ask.ask -> k } -> eitherHandled do k 1
  { a } -> Right a

forcedTest : '{IO, Exception} [Nat]
forcedTest = do
  a = match ##IO.tryEval do handled do Ask.ask + 10 with
    Some x -> x
    None -> 0
  b = match ##IO.tryEval do eitherHandled do Ask.ask + 20 with
    Right x -> x
    Left _ -> 0
  [a, b]
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural ability Ask

  + eitherHandled : '{g, Ask} a ->{g} Either Text a
  + forcedTest    : '{IO, Exception} [Nat]
  + handled       : '{g, Ask} a ->{g} Optional a

  Run `update` to apply these changes to your codebase.
```

``` ucm
scratch/main> run forcedTest

  [11, 21]
```
