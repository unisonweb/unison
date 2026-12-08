# One intermediate representation for loops

Status: proposed (2026-12-03); built, and the engines it replaces deleted (2026-12-04). The plan's
[L11 section](loops-plan.md) has the current state and the benchmark numbers.

**Where the implementation differs from this document.** The sections below are the
proposal as it was approved. The code follows its structure (one IR, an evaluator that
defines the meaning, a lowering with one rule per operation, backends with one case per
construct, speed from rewrites), but these details changed while building it:

- *Types* (4.4). A variable is a word or a Boolean (`TWord`, `TBool`). Whether a word is a
  Nat, an Int or a Float is not in the IR: it is in the shape of each result, which the
  lowering returns beside the program.
- *Lambdas* (5). There is no `Prim`. An expression `Apply lam atoms` applies a planned
  lambda's plan (the planner's existing output) to atoms: first the numbers the lambda
  captured, then its arguments. So the planner, its C runner and its LLVM emitter are
  reused unchanged.
- *Failures* (4.4, 7). A failed `Check` does not raise. It abandons the run: nothing the
  program did is visible (its stores go to buffers until it finishes), and the slow path
  computes the results and raises what the program should.
- *Sinks* (4.4). `Emit` has three: `Store` (at the slot's place, which is what `into`
  means), `Append` (after the last present slot, which is what `collect` means), and
  `StoreAt` (into an array itself, produced only by a rewrite). A scatter appends pairs of
  index and value, which are applied when the run's writes are.
- *Inputs* (4.4). A program's inputs include words (`InWord`): the run's scalars, captured
  numbers and offsets are parameters, not literals. This is what lets one program serve
  every run of the same shape.
- *Orders* (9.2). There is no `Order` field yet. Reduce is always in the order of
  numeric.md and fold always left to right.
- *The LLVM backend* (8). It does not compile a whole program. It compiles the statements
  of a block into functions that the C interpreter calls for a batch: a run of `Let`s
  that only compute (in the code: a *kernel*), and a total together with the statements
  that only it reads (a *stage*), which handles every piece of every segment of the batch
  in numeric.md's orders. The interpreter still makes the batches and stores into
  buffers. Which statements go into which function is a rewrite of the IR (`IR/Pieces.hs`,
  9.5), as this document has it.
- *Statements that mean nothing* (9.5). Four statements define nothing and change no
  result; each is how one rewrite tells a later one, or a backend, what it found: `Cut`
  (from the lowering of `takeThrough`: after this count isn't 0, this Boolean is false),
  `Leave` (the loop may leave the rest of a segment), `Piece` (the next so many
  statements are one kernel or one stage) and `Note` (what a backend that runs a batch at
  a time can skip). The evaluator ignores all four.
- *Extra expressions.* `LoadRun arr base` (the element at `base` plus the slot's number,
  for a run whose bounds were checked once outside the loop), `LoadStep arr base step`
  (the element at `base` plus the slot's number times `step`), `Fits` (whether such a run
  is in bounds) and `Add`, all produced by rewrites; `Select`, `Eq`, `Lt`, `ToWord`,
  `Truthy`, `And`, `Or`, `Not` for what the lowering needs of gaps and sums.

This document proposes replacing the code that makes `Loop` programs fast with a simpler
design. It defines every term before using it. A reader who knows the `Loop` API
([numeric-loops.md](../numeric-loops.md)) should need nothing else.

## 1. Terms from the Loop design

These come from numeric-loops.md and are used throughout.

- **Loop.** A value of type `Loop d a`, built with `Loop.range`, `Loop.map` and the rest.
  It describes a computation over many positions. Nothing runs until `Loop.run`.
- **Slot.** One position of a loop. `Loop.range 5` has five slots.
- **Gap.** A slot that holds no value. `Loop.filter` doesn't remove slots; it turns the
  slots that fail the test into gaps. A slot that isn't a gap is **present**.
- **Segment.** `Loop.expand` takes a loop of lengths and gives a loop one level deeper:
  under each slot holding a length `L` there is a run of `L` new slots. That run is a
  segment. The slot it sits under is its **parent**. A parent that is a gap has no segment.
- **Depth.** How many times `expand` has been applied. `Loop.range n` has depth 1 (it is
  `expand` of a single number); `expand` of that has depth 2; and so on. A loop of depth 0
  holds one value.
- **Space.** The arrangement of slots a loop has: how many segments, and how long each is.
  `Loop.zipWith` and the other operations that combine two loops require both to have the
  same space. (Loops of different spaces combine too, by the shorter or longer of two
  segments or with a parent gap: numeric-loops.md, Combining spaces. Lowering gives such a
  combination a space of its own, section 6.5.)
- **Graph.** `Loop.map f l` doesn't compute anything; it records "a map of `f` over `l`".
  A loop value is therefore a graph of such records, which we call **nodes**. `Loop.run`
  receives the whole graph.
- **Operation.** One of the functions of the Loop API that makes a node: `scalar`,
  `expand`, `index`, `read`, `map`, `zipWith`, `orElse`, `somes`, `filter`, `scan`,
  `scanLeft`, `broadcast`, `spread`, `reduce`, `fold`, and the functions that write
  results (`into`, `collect`, `collectBoxed`, `scatterWith`, `value`).
- **Word.** A 64-bit value. A `Nat`, an `Int`, the bits of a `Float`, a `Char`, or a
  `Boolean` (0 or 1) each fit in one word.

## 2. What exists today, and what is wrong with it

`Loop.run` has to turn a graph into a computation. Today six separate pieces of code can do
that. This document calls each one an **engine**.

| Engine (source file) | How it runs a graph |
| --- | --- |
| `Loop.hs` | One slot at a time, calling the user's Unison functions on ordinary Unison values. Handles every graph. Slow. This document calls it the **slow path**. |
| `Loop/Fast.hs` | Hand-written code for a few very common small graphs. |
| `Loop/Blocks.hs` | Processes a few thousand slots at a time. For each node it calls a C function that computes that node for all those slots. |
| `Loop/Fuse.hs` | Generates machine code for the whole graph, as one loop. Only for graphs of depth 1. |
| `Loop/Nest.hs` | Generates machine code for graphs of depth 2. |
| `Loop/Across.hs` | Generates machine code for depth 2 in a different arrangement that is faster when segments are short. |

The last three need the JIT (the runtime's compiler to machine code) to be turned on.

Each engine contains its own implementation of each operation. `scan`, for example, is
implemented five times, in five different ways, for different combinations of engine,
depth, and kind of value. A graph runs fast only if every operation in it has been
implemented in some engine for the particular combination the graph needs. If not, the
graph falls back to the slow path. Examples of combinations nobody implemented:

- Any graph of depth 3 or more.
- A `scan` at depth 2 with a function other than addition, when the JIT is off.

The results are always correct, because the slow path handles everything. But nobody can
tell from a program whether it will be fast, and every fix so far has been one more
special case in one engine.

## 3. The proposal in brief

Three definitions first.

- An **intermediate representation**, **IR** from here on, is a data structure that
  describes a computation at a level between the user's program and machine code. Here
  the user's program is a graph; the IR will describe explicit loops over slots.
- **Lowering** is translating a graph into the IR.
- A **backend** is code that takes the IR and runs it. There will be two: one that
  interprets it in C, used when the JIT is off, and one that generates machine code
  (through LLVM, the compiler library the JIT uses).

The proposal:

1. Define one IR, small enough to list completely (section 4).
2. Lower every graph into it by a fixed rule per operation (section 6). The rule for an
   operation never depends on which other operations produced its inputs, so it cannot
   fail for some combinations and succeed for others.
3. Write the two backends as a fixed rule per IR construct (sections 7 and 8). A backend
   makes no choices: the same IR always produces the same code.
4. Express every speed improvement as a function from IR to IR (section 9). Such a function
   is optional: the IR runs correctly without it.

The consequence, argued in section 10: a graph runs fast unless one of its *lambdas* or
*values* is outside what the IR handles, and that depends on nothing else. Not on depth,
not on which operations are combined, not on whether the JIT is on.

This follows the approach of Strymonas, a stream-processing library by Kiselyov and others
([2017](https://arxiv.org/abs/1612.06668), [2022](https://arxiv.org/abs/2211.13461),
[2024](https://arxiv.org/abs/2412.15768)). Strymonas guarantees that every combination of
its operations compiles to a tight loop. It gets that guarantee the same way: every
program is translated to one small standard form, and code is generated from that form by
fixed rules.

## 4. The IR

### 4.1 An example first

Take this Unison program, where `xs` is an array of `Nat` and `n` is a `Nat`:

```unison
Loop.run
  (Loop.reduce 0 (Nat.+)
    (Loop.map (x -> x * 2)
      (Loop.filter (x -> x < 10)
        (Loop.read xs (Loop.range n)))))
```

It reads `xs[0]` through `xs[n-1]`, keeps the elements below 10, doubles them, and adds
them up. In the IR, written here in an informal notation, it is:

```
program (xs : array of Nat, n : Nat)
  loop n times                          -- one iteration per slot
    i    = index                        -- which slot this is: 0, 1, 2, ...
    size = size of xs
    inb  = i < size
    check inb, else fail "Loop.read: index out of bounds"
    x    = xs[i]
    keep = x < 10
    y    = x * 2
    finish with
      total = reduce (a, b -> a + b), starting from 0, over y, where keep
  result total
```

The rest of this section defines the pieces of that notation and gives their Haskell types.

### 4.2 Blocks, statements, variables

- A **block** is a sequence of statements followed by an ending. In the example, the lines
  under `loop n times` form a block, and the whole program is a block too (it contains the
  loop).
- A **statement** is one step of a block. It may define variables. `x = xs[i]` is a
  statement that defines `x`. `check ...` is a statement that defines nothing.
- A **variable** names a value that a statement defined. Inside a loop's block, a variable
  stands for one word *per slot*: `x` is "the element read at this slot".
- An **ending** is the last thing in a block. It says what the block produces. `finish
  with ...` and `result ...` are endings.
- A block **runs once per slot** of the loop it belongs to. The outermost block (the
  program's) runs once.

Statements have no hidden state and no order dependence beyond "a variable must be defined
before it is used". Each defining statement computes its variable for every slot.

### 4.3 How gaps are represented

The IR has no special notion of a gap. Whether a slot is present is an ordinary Boolean
variable. In the example it is `keep`. Statements compute their results for every slot,
present or not; this is harmless, because the computations have no effects and cannot
fail. The statements where presence matters take the Boolean as an explicit argument: the
`reduce` above says `where keep`.

### 4.4 The types

The IR is represented with the project's existing library for trees with variables,
`Unison.ABT.Normalized` (imported below as `ABTN`). Three facts about that library are
needed here:

- A tree is either `TAbs v t`, meaning "variable `v` is defined for use inside tree `t`",
  or `TTm x`, where `x` is one node of our own type. Our node type gets two type
  parameters: `v`, the type of variables, and `e`, the type of subtrees.
- `TAbss [v1, v2] t` abbreviates `TAbs v1 (TAbs v2 t)`.
- The library tracks which variables each tree uses but does not define. These are called
  the tree's **free variables**. It also renames variables safely.

We use `TAbs` wherever a statement defines a variable: the statement is followed by the
rest of its block, and the rest is wrapped in a `TAbs` for each variable the statement
defines.

```haskell
-- | A block: statements and then an ending.
type Block v = ABTN.Term BlockF v

data BlockF v e
  = Then (Stmt v e) e   -- a statement, then the rest of the block.
                        -- The rest is a TAbs for each variable the statement defines.
  | End (Ending v e)    -- the block's ending
```

The type of a word:

```haskell
data Ty = TNat | TInt | TFloat | TChar | TBool
```

An **atom** is what can appear as an argument: a variable or a constant.

```haskell
data Atom v
  = Var v
  | Lit Ty Word64
```

An **expression** is the right-hand side of a defining statement. It has no effects and
cannot fail.

```haskell
data Exp v
  = Prim PrimOp [Atom v]  -- arithmetic, comparison, conversion, and/or/not, or
                          -- "select c a b" (a if c is true, else b)
  | Index                 -- the number of this slot within its segment, from 0
  | Size v                -- the length of the array named by the variable
  | Load v (Atom v)       -- element i of the array. An earlier Check must have
                          -- established that i is in bounds.
```

The statements. Each comment says what the statement defines.

```haskell
data Stmt v e
  = Let Ty (Exp v)
      -- Defines one variable: the expression's value.

  | Check {present :: Atom v, ok :: Atom v, failure :: Fail}
      -- Defines nothing. If, at some slot, `present` is true and `ok` is false,
      -- the whole run fails with `failure`.

  | Nested {len :: Atom v, open :: Atom v, body :: e}
      -- A loop inside this block. For each slot of this block where `open` is
      -- true, run `body` once for each of `len` new slots (a segment). `body` is
      -- a block ending in `Finish`, and this statement defines the variables
      -- that the `Finish` produces. `open` false means the parent is a gap.

  | Scan {combine :: e, initial :: [Atom v], inputs :: [Atom v], present :: Atom v}
  | ScanLeft {combine :: e, initial :: [Atom v], inputs :: [Atom v], present :: Atom v}
      -- A running total along the segment (see 4.5). Defines as many variables
      -- as `initial` has atoms: the running value at each slot.

  | Emit {sink :: Sink v e, words :: [Atom v], present :: Atom v}
      -- Defines nothing. Sends this slot's `words` to an output, if `present`.
```

`Fail` is the error to raise: the name of the operation and a message, as today.

The endings:

```haskell
data Ending v e
  = Finish [Close v e]
      -- Ends the body of a Nested loop. Each Close computes one value per
      -- segment (see 4.5), which becomes a variable in the enclosing block.
  | Return [Atom v]
      -- Ends a combining function (see 4.5): its results.
  | Results [Result v]
      -- Ends the program: what Loop.run returns.

data Close v e
  = Reduce {combine :: e, initial :: [Atom v], inputs :: [Atom v], present :: Atom v}
  | Fold {combine :: e, initial :: [Atom v], inputs :: [Atom v], present :: Atom v}
```

Outputs and results:

```haskell
-- | Where an Emit sends words.
data Sink v e
  = Append v     -- to the next free position of an output buffer (a variable)
  | Scatter v e  -- into an array at a computed index: the first word is the
                 -- index i, the rest are a value x, and the array becomes
                 -- dst[i] = combine dst[i] x

-- | One thing Loop.run returns.
data Result v
  = Value Shape [Atom v] (Atom v)  -- a value built from words (4.6); the last
                                   -- atom says whether it is present
  | Count v                        -- how many slots were appended to a buffer
  | Contents v                     -- the array a buffer was collected into
```

And the program. Its inputs (arrays, numbers captured by lambdas, output buffers) are
variables like any others; they are the outermost `TAbs`s of the top block.

```haskell
data Program v = Program
  { inputs :: [InputTy],  -- the type of each input, in order
    top :: Block v }      -- TAbss inputVariables block; the block ends in Results

data InputTy
  = InWord Ty             -- a number
  | InArray Kind          -- an array to read; Kind is its element type
  | InBuffer Kind         -- an output buffer that Emit appends to
```

The example from 4.1, in these types (with `=>` written for "then, defining"):

```haskell
Program [InArray Nats, InWord TNat] $ TAbss [xs, n] $
  Then (Nested {len = Var n, open = Lit TBool 1, body =
      Then (Let TNat Index)                              $ TAbs i    $
      Then (Let TNat (Size xs))                          $ TAbs size $
      Then (Let TBool (Prim LtNat [Var i, Var size]))    $ TAbs inb  $
      Then (Check {present = Lit TBool 1, ok = Var inb, failure = readOutOfBounds}) $
      Then (Let TNat (Load xs (Var i)))                  $ TAbs x    $
      Then (Let TBool (Prim LtNat [Var x, Lit TNat 10])) $ TAbs keep $
      Then (Let TNat (Prim MulNat [Var x, Lit TNat 2]))  $ TAbs y    $
      End (Finish [Reduce {combine = add, initial = [Lit TNat 0], inputs = [Var y], present = Var keep}])
    }) $ TAbs total $
  End (Results [Value natShape [Var total] (Lit TBool 1)])
```

(`TTm` wrappers omitted. `add` is defined in 4.5.)

### 4.5 Totals: Scan, ScanLeft, Reduce, Fold

Four constructs combine values along a segment. Each takes:

- `combine`: a **combining function**. It is a small block of its own, written `TAbss
  [a, b] body`, whose statements are only `Let` and `Check`, ending in `Return`. For
  addition: `add = TAbss [a, b] (Then (Let TNat (Prim AddNat [Var a, Var b])) (TAbs c (End
  (Return [Var c]))))`.
- `initial`: the starting value.
- `inputs`: the value at each slot to combine in.
- `present`: whether the slot is present.

They differ in what they produce and in what order they combine:

| Construct | Produces | Order of combining | A slot that is not present |
| --- | --- | --- | --- |
| `Fold` (a `Close`) | one value per segment | left to right | is skipped |
| `Reduce` (a `Close`) | one value per segment | the fixed grouping that numeric.md defines for `reduce` (it allows 8 values at a time to be combined) | counts as `initial` |
| `ScanLeft` (a statement) | one value per slot: the total so far | left to right | is skipped |
| `Scan` (a statement) | one value per slot: the total so far | the fixed grouping that numeric.md defines for `scan` | counts as `initial` |

These are exactly the four totalling operations of the Loop API; the IR adds no new
behavior. `initial`, `inputs` and the results are lists because a value may take several
words (4.6).

### 4.6 Values of more than one word

A Unison value such as a pair `(Nat, Float)` or an `Optional Nat` is represented by several
variables, one per word. A pair is two words. An `Optional Nat` is two words: a tag (0 for
`None`, 1 for `Some`) and the contents. The IR never sees pairs or `Optional`s, only the
words.

A **`Shape`** records how to assemble words back into a Unison value. It is only needed in
a `Result`, when `Loop.run` hands a value back. (This type exists today as `VShape` in
`PrimitiveArray/Lambda.hs`.)

### 4.7 Loops inside loops

`Nested` may appear in any block, including the body of another `Nested`. That is how
depth is represented: a graph of depth 3 becomes a `Nested` inside a `Nested` inside a
`Nested`. Nothing in the types mentions depth.

A block may use variables defined in a block that encloses it. Such a variable means "the
value at the enclosing slot". Example: for each `i` below `n`, add up `i * j` for `j`
below `lens[i]`.

```
program (lens : array of Nat, n : Nat)
  loop n times
    i   = index
    ...                              -- bounds check as before
    len = lens[i]
    loop len times
      j = index
      p = i * j                      -- i is the enclosing slot's variable
      finish with
        rowTotal = reduce (+), starting from 0, over p, where true
    finish with
      total = reduce (+), starting from 0, over rowTotal, where true
  result total
```

The inner block uses `i`, which the outer block defined. In the terms of 4.4, `i` is a
free variable of the inner block. This is how the Loop operations `broadcast` and
`spread`, which copy a parent's value to the slots under it, are represented: by using
the variable.

Variables flow outward only through `Finish`: the inner block cannot define a variable
the outer block sees except as the result of a `Close`.

### 4.8 What a program means

The meaning of an IR program is defined by an **evaluator**: a Haskell function

```haskell
eval :: Program v -> [InputValue] -> Either Fail [ResultValue]
```

written in the most obvious way possible. A block is a Haskell loop over its slots; a
`Nested` is a loop inside that loop; `Reduce` and `Scan` follow the orders written in
numeric.md step by step. It will be a few hundred lines and slow. It is never used to run
user programs. Its purpose is to be the definition that the backends and the IR-to-IR
functions are tested against.

A second function checks that a program is sensible:

```haskell
validate :: Program v -> Either Text ()
```

It checks that every atom has the type its position requires (a `present` must be a
`TBool`, an array variable must be an array, and so on), that a `Nested`'s body ends in
`Finish`, a combining function in `Return`, and the top block in `Results`, and that each
`Then` defines as many variables as its statement produces. A program that passes is
called **valid**. Tests run `validate` on every program produced by lowering or by an
IR-to-IR function.

## 5. Lambdas

The Loop operations take Unison functions: `Loop.map (x -> x * 2)`. To lower a graph we
must turn each such function into IR statements.

The runtime already has a component that does most of this, in `PrimitiveArray/Lambda.hs`.
This document calls it the **planner**. Given a function and a description of its
arguments, the planner reads the function's compiled code and produces a list of primitive
operations on words (multiply these two, compare these two, select between these two).
It handles arithmetic, comparisons, `if`, pattern matching on tuples and on data types such
as `Optional`, and calls to other functions it can read. It fails, returning nothing, for
a function that does something else: one that builds `Text`, say, or calls an unknown
function.

In the new design the planner's output is IR statements: each primitive operation becomes
a `Let`, and each operation that can fail (division by zero) becomes a `Let` preceded by
a `Check`. Below, `planned f args` means "the statements the planner gives for function
`f` applied to arguments `args`, and the atoms holding the result".

## 6. Lowering: from a graph to the IR

### 6.1 What is recorded for each node

Lowering visits each node of the graph once, inputs before the nodes that use them. For
each node it records:

```haskell
data Lowered v = Lowered
  { block :: BlockId,     -- which block the node's value lives in
    words :: [Atom v],    -- the atoms holding its value, one per word
    present :: Atom v,    -- a TBool atom: true at the slots where it has a value
    shape :: Shape }      -- how the words form a Unison value
```

and it appends statements to blocks. The blocks under construction are kept in a table
indexed by `BlockId`; at the end they are assembled into one `Program`.

### 6.2 The example, step by step

Lowering the program of 4.1, innermost node first:

1. `Loop.range n` is `expand (scalar n)`. `scalar n` records: in the top block, words
   `[n]`, present `true`. `expand` appends a `Nested {len = n, open = true}` to the top
   block, creating a new block for its body, and appends `i = index` there. It records:
   in the new block, words `[i]`, present `true`.
2. `Loop.read xs` of that appends `size = size of xs`, `inb = i < size`, the `check`, and
   `x = xs[i]`. Records words `[x]`, present `true`.
3. `Loop.filter (x -> x < 10)` appends `planned (x -> x < 10) [x]`, which is `keep = x <
   10`. Its value is the same words as its input, `[x]`, but its present is `keep`. No
   slots are removed.
4. `Loop.map (x -> x * 2)` appends `y = x * 2`. Records words `[y]`, present `keep`.
5. `Loop.reduce 0 (+)` adds a `Reduce` to the `Finish` of the block it reads from, and
   records its result `total` in the block that encloses it.
6. `Loop.run` makes `total` a `Result`.

### 6.3 How operations chain: a map, then a filter

There is never an "IR for the map" and an "IR for the filter" that are then joined. There
is one block under construction, and each operation appends a few statements to its end.
What one operation hands to the next is only the record of 6.1: which variables hold its
value, and which Boolean variable says whether a slot is present.

Take

```unison
Loop.filter (y -> y > 5) (Loop.map (x -> x * 2) (Loop.read xs (Loop.range n)))
```

After `read`, the loop's block is (bounds check omitted)

```
loop n times
  i = index
  x = xs[i]
```

and the record for the `read` node is `words = [x]`, `present = true`.

`map (x -> x * 2)` looks only at that record. It appends the lambda's statements, applied
to `x`:

```
loop n times
  i = index
  x = xs[i]
  y = x * 2          <- appended by map
```

Its record is `words = [y]` (the lambda's result) and `present = true` (copied from its
input: a map never changes which slots are present).

`filter (y -> y > 5)` looks only at the map's record. It appends the test, applied to `y`:

```
loop n times
  i = index
  x = xs[i]
  y = x * 2
  keep = y > 5       <- appended by filter
```

Its record is `words = [y]` (a filter passes its input's value through) and `present =
keep` (its input's `present`, which was `true`, and-ed with the test). The filter added no
`if` and no loop, and removed no slots. It computed a Boolean and recorded it as the new
`present`.

Whatever comes next uses that record. A `collect` appends

```
  emit y to buffer, where keep
```

and a `reduce 0 (+)` ends the block with

```
  finish with
    total = reduce (+), starting from 0, over y, where keep
```

In the other order, filter then map, the same two rules give

```
loop n times
  i = index
  x = xs[i]
  keep = x > 5       <- filter: words = [x], present = keep
  y = x * 2          <- map:    words = [y], present = keep (carried along)
```

Here `y` is computed even at slots where `keep` is false. That is harmless: the
multiplication cannot fail and has no effect, and whatever uses `y` is told `where keep`.

Two filters in a row and their tests together:

```
  keep1 = x > 5
  keep2 = x < 100
  m = keep1 and keep2    <- the second filter's present
```

This is why any combination of operations lowers: a rule never asks what produced its
input. It reads the record and appends to the block. A pipeline of any length is that step
repeated, and the result is one flat list of statements inside one loop.

### 6.4 The rule for every operation

The table gives, for each operation, the statements appended and what is recorded for the
new node. `a.words` and `a.present` refer to what was recorded for input `a`. Unless
stated, statements are appended to the block of the node's input, and the new node is
recorded in that same block.

| Operation | Statements appended | Recorded for the new node |
| --- | --- | --- |
| `scalar x` | none | in the top block: words = the program input holding `x`; present = `true` |
| `expand l` | to `l`'s block: `Nested {len = l.words, open = l.present}` with a new body block. To the body: `i = Index` | in the body block: words `[i]`; present `true` |
| `index l` | `i = Index` | words `[i]`; present `true` |
| `read arr l` | `n = Size arr`; `ok = l.words < n`; `Check {present = l.present, ok}`; `x = Load arr l.words` | words `[x]`; present `l.present` |
| `map f l` | `planned f [l]` | words: the planned result; present `l.present` |
| `zipWith f a b` | `planned f [a, b]`; `m = a.present and b.present` | words: the planned result; present `m` |
| `filter p l` | `planned p [l]`, giving a Boolean `b`; `m = l.present and b` | words `l.words`; present `m` |
| `orElse a b` | for each word: `w = select a.present a.word b.word`; `m = a.present or b.present` | words: the `w`s; present `m` |
| `somes l` (where `l` holds `Optional`s: a tag word and a contents word) | `t = (tag == 1)`; `m = l.present and t` | words: the contents; present `m` |
| `broadcast p c`, `spread s t` (copy a parent's value down) | `m = p.present and c.present` | in the child's block: words `p.words` (the enclosing block's variables); present `m` |
| `scan z f l` | `Scan {combine = planned f, initial = z, inputs = l.words, present = l.present}` defining `outs` | words `outs`; present `l.present` |
| `scanLeft z f l` | the same with `ScanLeft` | the same |
| `reduce z f l` | adds `Reduce {combine = planned f, initial = z, inputs = l.words, present = l.present}` to the `Finish` of `l`'s block | in the enclosing block: words = the variables the `Nested` defines for it; present = that `Nested`'s `open` |
| `fold z f l` | the same with `Fold` | the same |
| `into`, `collect`, `collectBoxed` (write a loop's present slots to an array) | `Emit {sink = Append buf, words = l.words, present = l.present}` | a `Result`: `Count buf` or `Contents buf` |
| `scatterWith f dst i x` | `n = Size dst`; `ok = i.words < n`; `m = i.present and x.present`; `Check {present = m, ok}`; `Emit {sink = Scatter dst (planned f), words = i.words ++ x.words, present = m}` | a `Result` |
| `value l` | none | a `Result`: `Value l.shape l.words l.present` |

No rule asks what kind of node its input is. Each uses only the four recorded fields.

### 6.5 Two details

**Two loops with the same space.** `zipWith f a b` needs `a` and `b` in the same block.
If they were made by different `expand` nodes, they are in two different body blocks. The
Loop design says they may be combined only if their spaces are equal, and that this is
checked at run time. So lowering merges the two `Nested` statements into one, and appends
to the enclosing block a `Check` that the two lengths are equal (and that the two `open`
Booleans are equal). That is now only for the loops of one space (several expands that a
`broadcast` made one). A `zipWith`, `alignWith` or `zipExactWith` of two spaces makes a
third (`derive`): one `Nested` statement whose length is the shorter of the two lengths,
the longer, or theirs with no segment where they differ, each a `Select` or an `Eq` in
the enclosing block, and whose body computes both sides' nodes. Nothing is checked. The
two spaces' own `Nested` statements remain for what reads one of them alone
(loops-plan.md, Decisions).
Lowering decides which `expand` nodes to merge before it starts appending statements, by
going over the graph and noting every pair that some operation combines.

**A total used inside the loop that produced it.** Example: subtract a segment's mean
from each of its elements. The mean is a `Reduce`, available only after the loop over the
segment has finished, and then the subtraction needs the elements again. Lowering makes
two `Nested` statements over the same lengths, one after the other. The first computes the
mean. The second recomputes the elements (the statements that define them are appended
again) and subtracts the mean, which is by then a variable of the enclosing block.

### 6.6 When lowering fails

Lowering fails in exactly two situations:

- The planner cannot plan one of the graph's lambdas (section 5).
- Some node's values are not made of words: `Text`, lists, functions.

Then the whole graph runs on the slow path, as today. The environment variable
`UNISON_LOOP_TRACE` makes the runtime print which node caused it.

## 7. The C backend

The C backend is an interpreter: a C function that receives a valid program (encoded as an
array of numbers) and the inputs, and carries out the program.

To be fast it does not process one slot at a time. A **batch** is a group of up to 4,096
consecutive slots of one block. The interpreter processes a block one batch at a time, and
within a batch it carries out each statement for all the slots before going on to the next
statement. Each variable of the block is held as an array with one word per slot of the
batch.

The interpreter is a `switch` over the constructors of the IR. For each constructor, this
is everything it does:

| IR construct | What the interpreter does for a batch |
| --- | --- |
| `Let` with `Prim op args` | Calls the existing C routine for `op` (in `plan.c`), which loops over the batch. |
| `Let` with `Index` | Fills the variable's array with 0, 1, 2, ..., starting again from 0 where a new segment begins. |
| `Let` with `Size arr` | Fills the array with the array's length. |
| `Let` with `Load arr i` | For each slot, copies `arr[i]`. |
| `Check` | Scans the batch; at the first slot with `present` true and `ok` false, stops the run with the failure. |
| `Nested` | Goes through the batch's slots in order. Collects the segments of the slots where `open` is true into batches for the body block (up to 4,096 slots each; a longer segment is split across batches). For each such batch, first copies down each variable of the enclosing block that the body uses (the body's free variables, 4.4), repeating a parent's word once per slot of its segment. Then runs the body's statements on the batch. |
| `Finish` with `Reduce` or `Fold` | As the body's batches are processed, keeps the running state of each segment's total. When a segment ends, writes its total into the enclosing batch at the parent's slot. |
| `Scan`, `ScanLeft` | Loops over each segment in the batch, writing the running value at each slot. If a segment continues into the next batch, keeps the running value for it. |
| `Emit` with `Append` | Copies the batch's present slots to the end of the buffer. |
| `Emit` with `Scatter` | Loops over the batch's present slots in order, updating the array. |
| `Results` | Hands back the listed variables and buffers. |

Because the rule for `Nested` is stated for "a block and the block inside it", it applies
unchanged when the inside block itself contains a `Nested`. Depth 3 is the same rule
applied three times.

## 8. The LLVM backend

The LLVM backend generates machine code for a valid program. It is used when the JIT is
on.

Modern processors can apply one instruction to several values at once. The generated code
processes 8 slots at a time; this document calls such a group of 8 a **vector**. A block
becomes a machine loop that advances 8 slots per iteration, and each variable of the block
becomes a vector register. When a segment's length is not a multiple of 8, the positions
past its end are ignored.

The backend is a function with one case per constructor of the IR. For each constructor,
this is everything it generates:

| IR construct | Code generated |
| --- | --- |
| `Let` with `Prim op args` | The instruction for `op` on vectors. |
| `Let` with `Index` | The loop counter plus the constants 0 to 7. |
| `Let` with `Size arr` | The array's length, repeated 8 times. |
| `Let` with `Load arr i` | A vector load of the 8 elements at the 8 indices. |
| `Check` | Computes `present and not ok` for the 8 slots; if any is true, jumps to code that reports the failure. |
| `Nested` | For each of the 8 slots of the enclosing vector in turn, if `open` is true for it: an inner machine loop over that slot's segment, 8 slots at a time, containing the code for the body. A variable of the enclosing block used in the body is that slot's word repeated 8 times. |
| `Finish` with `Reduce` or `Fold` | Registers holding the total's running state during the inner loop. After the inner loop, the total is put into the enclosing vector at that slot's position. |
| `Scan`, `ScanLeft` | A register holding the running value, updated in the loop. |
| `Emit` with `Append` | Stores the vector's present slots at the buffer's end and advances the end. |
| `Emit` with `Scatter` | A loop over the vector's 8 slots, updating the array for those present. |
| `Results` | Returns the listed values. |

As with the C backend, the rule for `Nested` refers only to a block and the block inside
it, so it covers any depth.

Neither backend inspects a program beyond the construct it is translating, with one
exception: `Nested` asks for the body's free variables, which the tree library of 4.4 has
already computed.

## 9. Making it fast: functions from IR to IR

The code produced by section 8 is correct but not always the fastest possible. Each speed
improvement is a Haskell function

```haskell
rewrite :: Program v -> Program v
```

that returns a program with the same meaning. This document calls such a function a
**rewrite**. "The same meaning" is precise: `eval` (4.8) gives the same results, bit for
bit, for every input. Each rewrite has a **condition**: a property of the program that
must hold for the rewrite to preserve the meaning. If the condition does not hold, the
rewrite returns the program unchanged.

Rewrites run after lowering and before a backend. A program runs correctly with none of
them applied.

### 9.1 Rewrites that need nothing new in the IR

**Remove unused statements.** A `Let` whose variable is never used is deleted. Condition:
none. (A `Let` has no effects.)

**Share repeated statements.** Two `Let`s in a block with the same expression become one.
Condition: none.

**Move a statement out of a loop.** A statement inside a `Nested` body that would compute
the same thing for every slot of the segment is moved to the enclosing block, so it runs
once per segment. Condition: the statement is a `Let` (other than `Index`) or a `Check`,
and every variable it uses is a free variable of the body (4.4), meaning it was defined
outside the loop.

**Turn a Fold into a Reduce.** `Fold` must go left to right, one slot after another,
which prevents processing 8 slots at once. `Reduce` allows it. If the combining function
has the form `acc ⊕ g(x)`, the `Fold` is replaced by a `Reduce` with operation `⊕` over
the values `g(x)`. Condition: `⊕` gives the same result in any order and grouping, which
is true of integer addition (which wraps on overflow), `and`, `or`, `xor`, `min` and
`max` on words. It is not true of `Float` addition, where rounding depends on the order.
The same rewrite turns a `ScanLeft` into a `Scan`.

**Unroll a short loop.** A `Nested` whose `len` is a small constant `k` is replaced by
`k` copies of its body's statements placed directly in the enclosing block, with `Index`
replaced by 0, 1, ..., `k - 1`, and its `Finish` replaced by `k` uses of the combining
function. Condition: `len` is a `Lit`. This is what makes a small convolution (multiply 5
neighboring elements by 5 weights and add) fast: after unrolling there is no inner loop,
and the enclosing loop processes 8 output positions at a time.

**Merge two loops.** Two `Nested` statements in the same block with the same `len` and
`open` become one, with both bodies' statements. Condition: neither body uses a variable
that the other's `Finish` defines.

### 9.2 Rewrites that add a construct to the IR

Two improvements cannot be expressed with the constructs of section 4. Each adds one
constructor, and with it one row in each backend's table and one case in `eval`.

**Read consecutive elements directly.** `Load arr i` with an arbitrary index `i` is slow
in generated code. Very often the index is `base + Index`: consecutive elements. Add to
`Exp`:

```haskell
  | LoadRun v (Atom v)   -- element (base + Index) of the array
```

The rewrite replaces `Load arr (base + Index)` by `LoadRun arr base`, and replaces the
per-slot bounds `Check` by one `Check` in the enclosing block that the whole run `base ..
base + len` is in bounds. Condition: `base` is a constant or a free variable of the
body. Backend rows: C copies a run of the array; LLVM does an ordinary vector load.

**Process 8 short segments together.** The rule for `Nested` in section 8 handles one
parent slot at a time. When segments are shorter than 8, most of each vector is wasted.
The alternative is to take 8 parents together and step through their segments in
parallel: at step `k`, compute slot `k` of each of the 8 segments (for those that have a
slot `k`). Add a field to `Nested`:

```haskell
  | Nested {len :: Atom v, open :: Atom v, body :: e, order :: Order}

data Order
  = OneParentAtATime          -- section 8's rule
  | EightParentsTogether      -- the alternative just described
  | Choose Int                -- for each group of 8 parents: together if their
                              -- lengths add up to at most this number, else one at a time
```

Lowering always produces `OneParentAtATime`. The rewrite changes it. Condition: the body
contains no `Emit` and no `Nested` (their slots would be visited in a different order,
which matters for them). The LLVM backend gets a rule for each `Order`. The C backend
ignores `Order`: its batches already contain many segments. `eval` ignores it too, because
it does not change results.

### 9.5 The last rewrites: what a backend is told (built)

The backends decide nothing. What they would have to work out about a program is worked
out by rewrites and written into the program as statements that mean nothing, which a
backend follows. In the order they run:

1. **`leaves`** (`IR/Rewrite.hs`). The lowering of `takeThrough` leaves a `Cut count
   kept`: after `count` isn't 0, `kept` is false at every slot. Where every store, inner
   loop and fold of the block is only of slots where `kept` (or an `And` with it) is
   true, the `Cut` becomes `Leave count`: the loop may leave the rest of the segment. Any
   other `Cut` is removed. (A reduce has its starting value at a slot that isn't kept,
   which isn't nothing, so a block that ends in one doesn't leave.)
2. **`pieces`** (`IR/Pieces.hs`), only where there is a compiler. It reorders the
   statements of each loop's block (every statement stays after what it reads, and the
   stores stay in order) and puts a `Piece kind n` before each group of `n` statements
   that compiled code can take together: `OfLets` (a kernel: `Let`s that only compute,
   one function over a batch), `OfRunning` (a stage: the statements only a `Scan` or
   `ScanLeft` reads, then the total, one loop over a segment), `OfCloses is` (a stage:
   the statements that only the closes at places `is` of the block's `Finish` read; the
   closes of one kind are one stage). A stage is made only if the LLVM backend can
   compile it, which it says without compiling.
3. **`resolve`** (`IR/C.hs`), each time an instance of the program is made for the
   interpreter. Code is compiled in the background, so a piece's code may not be ready:
   then its `Piece` is dropped, and its statements run as they are. What is left is a
   program in which every `Piece` has code.
4. **`notes`** (`IR/Notes.hs`), on that program. `Note (Straight v)`, before a `StoreAt`
   of `v`: what defines `v` (a function's result, a kernel's, a running total's) can
   write the array itself, so no column is filled and then copied. `Note NoColumns`, at
   the start of a block: every variable of the block is the enclosing block's, a run of
   an array, or written straight to an array or to the enclosing block, so a batch that
   is one piece of a segment needs no column and can be of any length. `Note AnyOrder`,
   at the start of a block: it stores nothing and has no loop in it, so its segments can
   be taken in any order (the interpreter takes eight columns of equal short segments at
   a time).

A loop of `endless` slots (2^62: `Loop.nats`'s segment, which has no last slot) is an
ordinary `Nested`, which only a `Leave` ends; a program that has such a loop with no
`Leave` is not run.

The encoder then writes the program out as words: a statement its kind and parts, a
`Piece` a call of its code, a `Leave` and a note of a store a flag of the statement, a
note of a block a flag in the block's header. What the interpreter still decides is what
depends on a run's numbers, which a rewrite can't see: how many segments fit a batch, and
that segments of one length that is a small number are taken in strips.

### 9.3 Writing results directly

Section 6 says `into` appends to a buffer. Today the Loop API promises that a run reads
all of its input arrays before writing any output, so that a program may write into an
array it also reads. The simple way to honor that is for a buffer to be separate memory
that is copied to the destination array when the run ends. The rewrite "write directly"
makes the buffer be the destination array. Condition: the program contains no `Load` (or
`LoadRun`) from that array, or only loads of positions that have not yet been written.
This needs no new construct, only a flag on `InBuffer` saying which of the two it is.

### 9.4 How today's special cases map onto these

| Today | Becomes |
| --- | --- |
| `Loop/Across.hs` (8 parents at once) | the `EightParentsTogether` rewrite |
| "Strips" (rows of equal length processed together) | `Choose` |
| The convolution runner; windows shorter than 8 | Unroll a short loop |
| Counting and summing specially inside folds | Turn a Fold into a Reduce |
| Reading an array "at an offset" without computing indices | `LoadRun` |
| Writing results straight into the destination | Write directly |
| `Loop/Fast.hs` | expected to be unnecessary; to be confirmed by measurement |

## 10. Why this has no gaps

A graph runs through the new path if lowering succeeds and the backend accepts the result.

- **Lowering succeeds** whenever the planner can plan every lambda in the graph and every
  node's values are words. Section 6.4 has a rule for every operation, and no rule has a
  precondition about its inputs.
- **Lowering produces a valid program.** This is checked in tests by `validate`.
- **Each backend accepts every valid program.** Each has a rule for every constructor,
  stated for a block regardless of what encloses it.
- **A rewrite cannot break anything.** It returns either a valid program with the same
  meaning or its input.

Therefore: a graph falls back to the slow path only when one of its lambdas cannot be
planned or one of its values is not made of words. Depth, the combination of operations,
and whether the JIT is on do not enter into it.

The Haskell compiler helps keep this true. `eval`, `validate`, and both backends are
written as a `case` over the IR's constructors. Adding a constructor without handling it
in all four is a compile error.

## 11. Testing

The existing tests include a generator of random Loop graphs, which runs each graph both
on the runtime and on the reference implementation (`docs/design/numeric-loops.u`, a plain
Unison definition of every operation) and compares the results.

1. **Lowering and `eval` against the reference.** Lower each random graph and evaluate it
   with `eval`; compare with the reference. The generator is extended to depth 4 and to
   values of several words (pairs, `Optional`s) in every position.
2. **Each backend against `eval`,** on the same programs.
3. **Each rewrite against `eval`:** for a program `p` and rewrite `r`, `validate (r p)`
   succeeds and `eval (r p)` equals `eval p`.
4. **No unexplained fallbacks.** Running the test graphs with `UNISON_LOOP_TRACE` shows
   the slow path used only for the two reasons in 6.6.
5. **Speed.** The existing benchmarks (`numeric-benchmarks.md` and the timings in
   loops-plan.md) are run before any engine is deleted.

## 12. Order of work

Each step keeps everything working. The existing engines stay until step 5.

1. **The IR types, `validate`, `eval`, and lowering.** Finished when test 1 of section 11
   passes. Nothing is faster yet. This step establishes that the IR can express every
   graph.
2. **The C backend.** Finished when test 2 passes for it and the existing test transcripts
   pass with the JIT off using it in place of `Blocks`.
3. **The LLVM backend.** Finished when test 2 passes for it.
4. **The rewrites of section 9,** one at a time, each with test 3 and the benchmark it is
   meant to improve.
5. **Delete** `Blocks`, `Fuse`, `Nest`, `Across` and `Fast`, once the benchmarks are no
   worse.

Kept: the planner (its output format changes to IR statements), the C routines for
primitive operations, the C code for reduce's and scan's orders, the reference
implementation, the graph generator.

## 13. Open questions

- **Speed.** Today's engines contain tuning that section 9 may not fully cover. Step 5
  waits on measurements.
- **Failures and partial output.** If a run fails after some output has been written
  directly (9.3), what is left in the destination array? `eval` must define this, and it
  should match what happens today, which needs to be established first.
- **Graphs with one unplannable lambda.** Today, and in this proposal, such a graph runs
  entirely on the slow path. Running the rest of the graph fast and only that node slowly
  is possible but not designed here.
