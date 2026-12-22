# Continuations across optimization settings

A continuation captured inside code the explosion rewrote is written out as the frames the unoptimized code has at that point (JIT/design.md, "Continuations across processes"), so that any process can resume it whatever its own settings. This transcript is one side of that: run with `UNISON_CONT_ROLE=send`, it captures a continuation inside each rewritten shape, after 0, 1 and 2 requests, serializes it to `UNISON_CONT_DIR/<shape>-<n>-<UNISON_CONT_LABEL>.bin` and checks its own round trip; run with `UNISON_CONT_ROLE=recv`, it reads every sender's files, resumes each continuation and checks the result against a run without serialization. `scripts/jit-continuation-matrix.sh` runs every sender against every recipient, under each optimization setting (`UNISON_OPTIMIZATIONS`), in the interpreter and under the JIT; a line that says `FAIL` is a failure, and so is a transcript that does not finish.

Run against the `jit` testing codebase (`scripts/testing-codebase.sh jit`), which has base.

``` unison
use Nat + - * < >= >

structural ability Ask where
  ask : Nat
  -- a request whose answer is a function
  askFn : Nat ->{Ask} (Nat -> Nat)

-- a product-return worker whose body is suspended at a request
step : Nat -> Nat ->{Ask} (Nat, Nat)
step acc i =
  x = Ask.ask
  (acc + x, i + 1)

stateLoop : Nat ->{Ask} Nat
stateLoop n =
  go acc i =
    if i > n then acc
    else match step acc i with (acc', i') -> go acc' i'
  go 0 0

-- a nested product result, taken apart in full
nested : Nat ->{Ask} ((Nat, Nat), Nat)
nested i =
  x = Ask.ask
  ((i + x, i + 1), i + 2)

nestedLoop : Nat ->{Ask} Nat
nestedLoop n =
  go acc i =
    if i > n then acc
    else match nested i with ((a, b), c) -> go (acc + a + b + c) (i + 1)
  go 0 0

-- the inner product of a result still named as a whole
nestedWhole : Nat ->{Ask} Nat
nestedWhole n =
  go acc i =
    if i > n then acc
    else match nested i with (ab, c) -> go (acc + at1 ab + c) (i + 1)
  go 0 0

-- a loop whose tuple state is passed as fields, suspended inside the worker
tupleLoop : Nat ->{Ask} Nat
tupleLoop n =
  go st = match st with
    (acc, i) ->
      if i > n then acc
      else
        x = Ask.ask
        go (acc + x, i + 1)
  go (0, 0)

-- the state taken apart again inside a let's binding, where the arm's
-- variables are the worker's parameters in the enclosing frame
tupleInner : Nat ->{Ask} Nat
tupleInner n =
  go st = match st with
    (acc, i) ->
      if i > n then acc
      else
        y = match st with
          (a, _) ->
            x = Ask.ask
            a + x
        go (y, i + 1)
  go (0, 0)

-- a three-field constructor
structural type Pos = Pos Nat Nat Nat

walk : Nat ->{Ask} Nat
walk n =
  go st = match st with
    Pos i line col ->
      if i > n then line * 100 + col
      else
        x = Ask.ask
        if Nat.mod x 2 == 0 then go (Pos (i + 1) (line + 1) 0)
        else go (Pos (i + 1) line (col + x))
  go (Pos 0 0 0)

-- a record state updated each round
recLoop : Nat ->{Ask} Nat
recLoop n =
  go : { i: Nat, line: Nat, col: Nat } ->{Ask} Nat
  go st = if st@i > n then st@line * 100 + st@col
          else
            x = Ask.ask
            if Nat.mod x 2 == 0 then go (((st@i.set (st@i + 1))@line.set (st@line + x))@col.set 0)
            else go ((st@i.set (st@i + 1))@col.set (st@col + x))
  go { i: 0, line: 0, col: 0 }

-- a sum state built in the branches of a match, each branch calling
sumLoop : Nat ->{Ask} Nat
sumLoop n =
  go st = match st with
    Left acc ->
      if acc > n then acc
      else
        x = Ask.ask
        go (if Nat.mod x 2 == 0 then Left (acc + x) else Right (acc + x))
    Right acc -> go (Left (acc + 1))
  go (Left 0)

-- a product that is both a worker's result and a worker's argument
stepPair : (Nat, Nat) ->{Ask} (Nat, Nat)
stepPair = cases
  (acc, i) ->
    x = Ask.ask
    (acc + x, i + 1)

pairLoop : Nat ->{Ask} Nat
pairLoop n =
  go st = match st with
    (acc, i) -> if i > n then acc else go (stepPair (acc, i))
  go (0, 0)

-- the state kept as a whole after the call: the constructor still built
keepState : Nat ->{Ask} Nat
keepState n =
  go acc i =
    if i > n then acc
    else
      st = (acc, i)
      r = tupleLoop (Nat.mod (at1 st + at2 st) 3)
      x = Ask.ask
      go (r + x) (i + 1)
  go 0 0

-- answers every request with x, x + 1, ...
answer : Nat -> Request {Ask} Nat -> Nat
answer x = cases
  { r } -> r
  { Ask.ask -> k } -> handle k x with answer (x + 1)
  { Ask.askFn n -> k } -> handle k (j -> n + j + x) with answer (x + 1)

-- a handler installed inside the rewritten code, with a request to the
-- outer handler under it: the continuation holds the handled block and
-- the handler as closures (until 2026-11-01 the loader refused the
-- block, a closure holding exactly its function's arguments)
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
      match step (acc + inner) outer with (acc', i') -> go acc' (i' + i)
  go 0 0

-- the same with a local recursive handler
localHandled : Nat ->{Ask} Nat
localHandled n =
  go acc i =
    if i > n then acc
    else
      h : Request {Ask} Nat -> Nat
      h = cases
        { r } -> r
        { Ask.ask -> k } -> handle k (i * 7) with h
        -- (a request this shape never makes)
        { Ask.askFn _ -> k } -> handle k (j -> j) with h
      inner = handle
                x = Ask.ask
                x + 1
              with h
      outer = Ask.ask
      match step (acc + inner) outer with (acc', i') -> go acc' (i' + i)
  go 0 0

-- a match on the value of a match (design.md "Known constructors and case
-- of case"): a request inside the binding, whose lets lose the let's frame
-- and get it back as an unoptimized frame, and one inside the arm, which
-- is a join point of the group, with the loop's variables as parameters
joinArm : Nat ->{Ask} Nat
joinArm n =
  go acc i =
    if i > n then acc
    else
      p = if Nat.mod i 2 == 0 then Some (Ask.ask + i) else None
      match p with
        Some k ->
          y = Ask.ask
          go (acc + k + y) (i + 1)
        None -> go acc (i + 1)
  go 0 0

-- the site inside a let's binding: the join point's unoptimized frames
-- stop at that let's
joinInBinding : Nat ->{Ask} Nat
joinInBinding n =
  go acc i =
    if i > n then acc
    else
      r =
        p = if i > 1 then Some i else None
        match p with
          Some k ->
            y = Ask.ask
            k + y
          None -> Ask.ask
      go (acc + r) (i + 1)
  go 0 0

-- the default arm as a join point, which never reads the matched value
joinDefault : Nat ->{Ask} Nat
joinDefault n =
  go acc i =
    if i > n then acc
    else
      s = if Nat.mod i 3 == 0 then Left i else Right (i + 1)
      match s with
        Left a ->
          x = Ask.ask
          go (acc + a + x) (i + 1)
        _ ->
          y = Ask.ask
          go (acc + y) (i + 1)
  go 0 0

-- a tuple built and matched at once, with a request after the match: the
-- unoptimized frame holds the pair, packed from the fields
knownPair : Nat ->{Ask} Nat
knownPair n =
  go acc i =
    if i > n then acc
    else match (i, acc) with
      (0, _) -> go (acc + Ask.ask) (i + 1)
      (a, b) ->
        x = Ask.ask
        go (a + b + x) (i + 1)
  go 0 0

-- calls that pass a function more arguments than it takes (Explode's
-- splitCalls): the let around such a call has no frame in the unoptimized
-- code, where the extra arguments are pending on the callee's frame
askThen : Nat ->{Ask} Nat -> Nat
askThen n =
  m = Ask.ask
  m2 = Ask.ask
  m3 = Ask.ask
  k -> n + m * 10 + m2 * 100 + m3 * 1000 + k * 10000

overTail : Nat ->{Ask} Nat
overTail n = askThen n 2

overBinding : Nat ->{Ask} Nat
overBinding n =
  r = askThen n 2
  r + 100000000

-- three arguments to a function that takes one
askThen3 : Nat ->{Ask} Nat -> Nat -> Nat
askThen3 n =
  m = Ask.ask
  m2 = Ask.ask
  m3 = Ask.ask
  a b -> n + a * 10 + b * 100 + m * 1000 + m2 * 10000 + m3 * 100000

overThree : Nat ->{Ask} Nat
overThree n = askThen3 n 2 3

-- a call of askThen3 with two arguments inside outerOver, itself called
-- with two: two lets with no unoptimized frame, one inside the other
outerOver : Nat ->{Ask} Nat -> Nat
outerOver x = askThen3 x 5

overTwice : Nat ->{Ask} Nat
overTwice n = outerOver n 2

-- outerOver called through a function value with an extra argument: it
-- runs with a pending argument of its own under its call of askThen3
applyTwo : (Nat ->{Ask} Nat -> Nat) -> Nat ->{Ask} Nat
applyTwo g x = g x 7

overPending : Nat ->{Ask} Nat
overPending n = applyTwo outerOver n

-- the request is the callee's tail, so the callee has no frame of its
-- own: the extra argument is pending on the continuation itself, in a
-- tail position and inside a let's binding (three calls, for three
-- requests)
askFnTail : Nat ->{Ask} Nat -> Nat
askFnTail n = Ask.askFn n

overAtTail : Nat ->{Ask} Nat
overAtTail n =
  a = askFnTail n 2
  b = askFnTail (n + 1) 30
  c = askFnTail (n + 2) 400
  a + b * 1000 + c * 1000000

structural type Outcome = Done Nat | Suspended (Nat ->{Ask} Nat) | SuspendedFn ((Nat -> Nat) ->{Ask} Nat)

-- answers the first m requests with 1, 2, ... and stops at the next with its continuation
suspendAt : Nat -> '{Ask} Nat -> Outcome
suspendAt m c =
  h : Nat -> Request {Ask} Nat -> Outcome
  h j = cases
    { r } -> Done r
    { Ask.ask -> k } -> if j == m then Suspended k else handle k (j + 1) with h (j + 1)
    { Ask.askFn n -> k } -> if j == m then SuspendedFn k else handle k (i -> n + i + j + 1) with h (j + 1)
  handle !c with h 0

finish : Outcome -> Nat
finish = cases
  Done r -> r
  Suspended k -> handle k 100 with answer 101
  SuspendedFn k -> handle k (i -> i + 100) with answer 101

shapes : [(Text, '{Ask} Nat)]
shapes =
  [ ("state", '(stateLoop 5)),
    ("nested", '(nestedLoop 5)),
    ("nestedWhole", '(nestedWhole 5)),
    ("tuple", '(tupleLoop 5)),
    ("tupleInner", '(tupleInner 5)),
    ("walk", '(walk 5)),
    ("rec", '(recLoop 5)),
    ("sum", '(sumLoop 5)),
    ("pair", '(pairLoop 5)),
    ("keep", '(keepState 3)),
    ("innerHandled", '(innerHandled 3)),
    ("localHandled", '(localHandled 3)),
    ("joinArm", '(joinArm 5)),
    ("joinInBinding", '(joinInBinding 5)),
    ("joinDefault", '(joinDefault 5)),
    ("knownPair", '(knownPair 5)),
    ("overTail", '(overTail 1)),
    ("overBinding", '(overBinding 1)),
    ("overThree", '(overThree 1)),
    ("overTwice", '(overTwice 1)),
    ("overPending", '(overPending 1)),
    ("overAtTail", '(overAtTail 1)) ]

each : [a] -> (a ->{IO, Exception} ()) ->{IO, Exception} ()
each xs f = match xs with
  [] -> ()
  x +: rest -> f x
               each rest f

main : '{IO, Exception} ()
main = do
  dir = IO.getEnv "UNISON_CONT_DIR"
  role = IO.getEnv "UNISON_CONT_ROLE"
  label = IO.getEnv "UNISON_CONT_LABEL"
  path name m s = FilePath (dir ++ "/" ++ name ++ "-" ++ Nat.toText m ++ "-" ++ s ++ ".bin")
  -- (the continuation of a request like the one `like` stopped at)
  resumeBytes : Outcome -> Bytes ->{IO, Exception} Nat
  resumeBytes like bs = match ##Value.deserialize bs with
    Left err -> bug ("deserialize: " ++ err)
    Right v -> match like with
      SuspendedFn _ -> match ##Value.load v with
        Left missing -> bug ("load: missing " ++ Nat.toText (List.size missing))
        Right k -> finish (SuspendedFn k)
      _ -> match ##Value.load v with
        Left missing -> bug ("load: missing " ++ Nat.toText (List.size missing))
        Right k -> finish (Suspended k)
  verdict r direct = (if r == direct then "OK" else "FAIL") ++ " " ++ Nat.toText r ++ " expected " ++ Nat.toText direct
  runShape : (Text, '{Ask} Nat) ->{IO, Exception} ()
  runShape = cases
    (name, c) ->
      runCase : Nat ->{IO, Exception} ()
      runCase m =
        stopped = suspendAt m c
        direct = finish stopped
        fromSender : Text ->{IO, Exception} ()
        fromSender s = printLine (name ++ " " ++ Nat.toText m ++ " from " ++ s ++ ": " ++ verdict (resumeBytes stopped (readFile (path name m s))) direct)
        sent bs =
          writeFile (path name m label) bs
          printLine (name ++ " " ++ Nat.toText m ++ " sent by " ++ label ++ ", own round trip " ++ verdict (resumeBytes stopped bs) direct)
        if role == "send" then
          match stopped with
            Done _ -> printLine (name ++ " " ++ Nat.toText m ++ ": FAIL, no request to suspend at")
            Suspended k -> sent (##Value.serialize (##Value.value k))
            SuspendedFn k -> sent (##Value.serialize (##Value.value k))
        else each ["all", "none", "args", "returns", "known", "split"] fromSender
      each [0, 1, 2] runCase
  each shapes runShape
```

``` ucm
jit-tests/main> run main
```
