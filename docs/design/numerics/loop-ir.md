# One IR for loops

Status: proposed (2026-12-03). Replaces the compiled paths of
[numeric-loops.md](../numeric-loops.md) (L2 to L10 of [loops-plan.md](loops-plan.md)). The
basis, the reference implementation (`docs/design/numeric-loops.u`), the generic path, the
planner of lambdas and the orders of `reduce` and `scan` (numeric.md) don't change.

## The problem

A `Loop` graph runs on one of six engines (`Loop.hs`, `Fast`, `Blocks`, `Fuse`, `Nest`,
`Across`; about 10,000 lines), and each engine implements each operation for itself. Whether
a graph compiles is whether its cell of operation × depth × engine × shape of value was
written. The empty cells are the plan's limitations: depth 3 is the generic path's (`Blocks`
and `Nest` know one child space); a word `scan` within segments by any function but `+` has a
fused description and no pass; the nested loop stores child slots only if it stores nothing
of the parents; `orElse` was written four times. The answers are right, because the generic
path catches everything, but what runs fast can't be predicted from the program.

## The shape of the fix

Strymonas ([Kiselyov et al. 2017](https://arxiv.org/abs/1612.06668),
[2022](https://arxiv.org/abs/2211.13461), [2024](https://arxiv.org/abs/2412.15768)) fuses every
pipeline of its combinators, with no exceptions, by construction: every pipeline has a
normal form, the normal form is small, and code is generated from it by rules that make no
decisions. We want the same three properties:

1. **A normal form**: the IR below, a typed loop nest with five kinds of statement.
2. **A total lowering** into it: one equation per operation of the basis, none of which
   looks at how its arguments were made.
3. **Mechanical backends**: one rule per IR constructor for C and one for LLVM, with no
   analysis and no choices. Everything that is a choice (how a loop runs, what is hoisted,
   what is written in place) is an IR-to-IR rewrite that happens before, and leaving every
   rewrite out still gives a program both backends take.

Our normal form is simpler than Strymonas's, because of two facts about the basis. A
`filter` makes gaps and never shortens a loop, so a filtered loop zips like any other (their
hard case, zipping filtered and nested streams, needs linearization; ours doesn't arise).
And the only iteration structure is the space: combinators take loops of one space, checked
when the run starts or as it goes. So the normal form of a graph is the tree of its spaces,
each a counted loop, and every value is a word per slot with a Boolean beside it.

## The IR

The IR is an abstract binding tree over `Unison.ABT.Normalized`, the representation the
runtime's ANF already uses (`Unison.Runtime.ANF`). Its base functor takes the type of
variables as well as the type of subterms, so "an operand is a variable or a number, never
an expression" is in the types, and a binder is an `Abs`, not a number someone has to keep
unique. Scoping, free variables (kept at every node), renaming and alpha-equivalence come
from the library.

```haskell
import Unison.ABT.Normalized qualified as ABTN

-- | A loop program, or a part of one. A variable is a value of the block that binds it:
-- one word, or one Boolean, per slot.
type Loop v = ABTN.Term LoopF v

data Ty = TNat | TInt | TFloat | TChar | TBool

data Atom v
  = Var v
  | Lit Ty Word64      -- a number that is part of the loop itself (a tag, an unrolled index)

-- | Pure and total. Every slot of a block computes every Let, live or not.
data Exp v
  = Op Prim [Atom v]   -- arithmetic, comparisons, conversions, and/or/not, select
  | Index              -- the slot's index in its segment
  | Load v (Atom v)    -- arr[i], where a Check has said i is in bounds
  | Slice v (Atom v)   -- arr[base + Index], base free in the segment's body
  | Size v             -- an array's length

-- | v at operands, e at subterms. A subterm that binds is an Abs (or several: TAbss).
data LoopF v e
  -- statements: each ends in the rest of its block
  = Let Ty (Exp v) e
      -- ^ rest binds the value
  | Check {live :: Atom v, ok :: Atom v, failure :: Fail, rest :: e}
      -- ^ the run fails if some slot has live and not ok
  | Scan {fn :: e, zs :: [Atom v], xs :: [Atom v], live :: Atom v, rest :: e}
      -- ^ running values along the segment in scan's order (numeric.md), z where not
      -- live; rest binds them
  | ScanLeft {fn :: e, zs :: [Atom v], xs :: [Atom v], live :: Atom v, rest :: e}
      -- ^ left to right, skipping slots not live; rest binds them
  | Seg {len :: Atom v, open :: Atom v, form :: Form, body :: e, rest :: e}
      -- ^ under each slot, a segment of len slots running body (none where open is
      -- false: a parent gap); body ends in Closes, whose values rest binds, in order
  | Emit {sink :: Sink v e, vals :: [Atom v], live :: Atom v, rest :: e}
      -- ^ a slot's words to a sink, in path order, where live
  -- endings
  | Closes [Close v e]   -- of a Seg's body
  | Ret [Atom v]         -- of a combining function
  | Results [Result v]   -- of the program: the scalar level's block

-- | A segment's value in its parent's slot. fn binds its parameters (the accumulator's
-- words, then the element's) and ends in Ret.
data Close v e
  = Reduce {fn :: e, zs :: [Atom v], xs :: [Atom v], live :: Atom v}
      -- ^ in reduce's order (numeric.md), z where not live
  | Fold {fn :: e, zs :: [Atom v], xs :: [Atom v], live :: Atom v}
      -- ^ left to right, skipping slots not live

data Form
  = PerParent               -- a parent at a time, vectors along its segment (the default)
  | Across                  -- eight parents at once, step k of each
  | Adaptive Int            -- Across where eight parents' lengths sum to at most this
  | Unrolled Int            -- len is this constant: the body that many times, in the parent's block

data Sink v e
  = Append v                -- the next place of a buffer (collect, into, collectBoxed's words)
  | Scatter v e             -- dst[i] = f dst[i] v: vals are i then v's words; e is f

-- | What a run supplies: the program's parameters, which its outermost binders name.
data ParamTy
  = PWord Ty                -- a captured value, an offset, a scalar's value
  | PArray Kind             -- an array the run reads
  | PBuffer Kind Staging    -- where Appends go: a new array, or an array from an offset,
                            -- written directly or staged and copied when the run ends

data Program v = Program
  { params :: [ParamTy],    -- one for each of top's outermost binders, in order
    top :: Loop v }         -- TAbss ps block: the scalar level, a block of one slot,
                            -- ending in Results
```

**A run's values are variables too.** A captured number, an array, a buffer: each is bound
by the program's outermost `Abs`s and supplied when it runs. There is no table of numbered
parameters, and nothing in the IR tells a parameter from any other variable that is free in
a loop's body. Two runs of the same graph with different arrays and captured values give
the same term.

So `let x = a + b` in a block is `TTm (Let TNat (Op Add [Var a, Var b]) (TAbs x rest))`,
and a root loop that sums is

```haskell
Seg {len = n, open = true, form = PerParent,
     body = Let TNat Index (TAbs i (... (Closes [Reduce {fn = add, zs = [zero], xs = [Var y], live = true}]))),
     rest = TAbs s (Results [...Var s...])}
```

**Scope is the nesting.** A variable bound in a block is in scope in the segments under it,
and used there it means the enclosing slot's value: that is `broadcast` and `spread`, with no
constructor. A segment's body can't leak a variable to its parent except through `Closes`.
The free variables of `body`, which the library keeps on the term, are exactly the values
that cross into the loop.

**Well-formed** is then little more than well-typed: `validate :: Program v -> Either Text
()` checks the types of atoms, that each block ends in the ending its place requires
(`Closes` in a `Seg`'s body, `Ret` in a function, `Results` at the top), that binders are as
many as the values bound, and that a function's statements are `Let` and `Check`. It runs
on every program the lowering or a rewrite produces, in tests.

**What it means** is given by an evaluator in Haskell, `eval :: Program v -> Run -> Either
Fail [Value]`, a few hundred lines, one slot at a time with no cleverness: a block is a loop
over its slots, a `Seg` is a nested loop, `Reduce` and `Scan` follow numeric.md's orders
literally. It is never used to run programs. It is what the two backends and every rewrite
are tested against.

**Alpha-equivalence** (`ABTN.alpha`, through an `Align` instance) is when two programs are
the same loop. The shape cache is keyed by a program up to renaming; what differs between runs is
only what its parameters are bound to. That replaces today's hand-written shape keys (the
`descKey`s of each engine).

Three things the IR deliberately lacks:

- **No masks on statements.** A gap is a `TBool` value like any other, named where it
  matters (`Check`, `Scan`, `Emit`, `Close`). Pure statements run on every slot, which is
  safe because they are total; the planner already makes a checked step's operands safe
  outside its guard (2026-12-03).
- **No tuples or sums.** A value of a typed shape (`VShape`) is its words, an atom each.
  The shape is kept beside a `Result`, to build values from at the end.
- **No depth.** A block doesn't know its level. Every rule below is stated for a block and
  the block inside it, so it holds at every depth.

## Lowering

The lowering walks the graph once and gives each node a *value*: the block it is in, its
words, and a `TBool` atom that is true where it holds a value.

```haskell
data Val v = Val {space :: Space, leaves :: [Atom v], live :: Atom v, shape :: VShape}
```

One equation per operation. A lambda is the planner's typed plan for its arguments' shapes,
whose steps are already `Let`s and `Check`s (`plan f args` below gives the result's atoms).
Fresh variables are the library's (`ABTN.freshen`); nothing in the lowering numbers them.

| Operation | Statements | The node's value |
| --- | --- | --- |
| `scalar x` | none | a parameter, live `true`, in `top` |
| `expand l` | `Seg {len = l.leaf, open = l.live, body}` in `l`'s block; in `body`, `Let i TNat Index` | `i`, live `true`, in `body` |
| `index l` | `Let i TNat Index` | `i`, live `true` |
| `read a l` | `Let n (Size a)`; `Check l.live (l.leaf < n) outOfBounds`; `Let v (Load a l.leaf)` | `v`, live `l.live` |
| `map f l` | `plan f [l]` | its atoms, live `l.live` |
| `zipWith f a b` | `plan f [a, b]`; `Let m (and a.live b.live)` | its atoms, live `m` |
| `filter p l` | `plan p [l]` giving `b`; `Let m (and l.live b)` | `l.leaves`, live `m` |
| `orElse a b` | `Let w (select a.live x y)` for each pair of leaves; `Let m (or a.live b.live)` | the `w`s, live `m` |
| `somes l` | `Let t (eq l.tag someTag)`; `Let m (and l.live t)` | `l`'s `Some` field, live `m` |
| `broadcast p c`, `spread s t` | `Let m (and p.live c.live)` (the parent's variables, used in the child's block) | `p.leaves`, live `m` |
| `scan z f l` | `Scan {outs, fn = plan f, zs, xs = l.leaves, live = l.live}` | `outs`, live `l.live` |
| `scanLeft z f l` | `ScanLeft {...}` likewise | `outs`, live `l.live` |
| `reduce z f l` | `Reduce {...}` added to the `closes` of `l`'s `Seg` | `outs`, in the enclosing block, live the `Seg`'s `open` |
| `fold z f l` | `Fold {...}` likewise | likewise |
| `into`, `collect`, `collectBoxed` | `Emit (Append buf) l.leaves l.live` | a `Result`: the buffer's count, or its array |
| `scatterWith f dst i v` | `Check m (i.leaf < size dst) outOfBounds`; `Emit (Scatter dst (plan f)) (i.leaf : v.leaves) m`, `m = and i.live v.live` | a `Result` |
| `value l`, `run l` | none | a `Result` of `l`'s atoms |

No equation has a side condition on its arguments. What remains is where statements go:

- **Spaces.** Each `expand` node opens a space. `zipWith`, `orElse` and `broadcast` say two
  spaces are one; the classes of that relation are the `Seg`s. Where a class has two
  different length atoms, their block gets `Check (and (eq len1 len2) (eq open1 open2))
  differentSpaces`: equality by shape, as numeric-loops.md defines it. A statement goes in
  the block of its space.
- **Order.** Statements of a block are in the graph's order.
- **A value read after its own loop closes** (`centered`: a segment's mean spread back over
  it). The class gets a second `Seg` over the same lengths after the first, and the pure
  statements the second needs are lowered into it again. Nothing new is needed in the IR.
- **Staging.** A buffer over an array that the program also `Load`s is staged: a run reads
  everything before it writes anything.

**What doesn't lower**: a lambda the planner refuses, or a value that isn't a typed shape of
words (`Text`, a closure, a recursive type). Then the run is the generic path's, and
`UNISON_LOOP_TRACE` names the node. That is the only refusal there is: it concerns one
node's lambda or values, never a combination of operations, a depth, or a mode.

## The backends

A backend is a function of a well-formed `Program`, by cases on its constructors. It does
no analysis: the one fact it reads beyond the constructor in hand is a body's free
variables, which the term carries. If two programs differ only in a `Form`, they give the same results.

### C: an interpreter over batches

`Program` is encoded as a flat array (as plans are now) and passed to C once per run. A
block runs over a *batch*: all the slots of some consecutive segments, at most `B` of them
(4,096). A `V` is an array of `B` words in the block's frame.

| Constructor | The interpreter does |
| --- | --- |
| `Let v (Op p as)` | the kernel of `p` over the batch (the kernels of `plan.c` and `ops.h`) |
| `Let v Index` | counts up, restarting at each segment of the batch |
| a free variable `u` of a `Seg`'s `body` | at the `Seg`: the enclosing batch's `u` repeated by its segments' lengths |
| `Let v (Load a i)`, `Slice` | a gather; a copy, restarting at each segment |
| `Check` | any slot `live` and not `ok`: stop, with the failure |
| `Scan`, `ScanLeft` | the order's loop over each segment of the batch, the running values kept in the frame when a segment continues in the next batch |
| `Seg` | takes the batch's slots' segments in order, as many as fit `B` at a time (a segment longer than `B` in pieces), runs `body` over each such batch, then each `Close` |
| `Reduce`, `Fold` | per segment: the order's state (reduce's accumulator vector and pending trees; fold's accumulator) kept in the enclosing frame until the segment ends, then written to `outs` at its parent's slot |
| `Emit (Append b)` | compress the batch by `live` onto the buffer |
| `Emit (Scatter a f)` | a loop over the live slots, in order |
| `Form` | ignored: a batch is already many segments at once |

### LLVM: an emitter

A block is a loop over vectors of 8 slots; a `V` is an SSA value of `<8 x i64>` or
`<8 x i1>`. Lanes past a segment's end are masked by the loop itself.

| Constructor | The emitter writes |
| --- | --- |
| `Let v (Op p as)` | `p`'s instructions |
| `Let v Index` | the loop counter plus `<0, ..., 7>` |
| a free variable `u` of a `Seg`'s `body` | under `PerParent`, lane `p` of `u` splatted; under `Across`, `u` |
| `Load`, `Slice` | a masked gather; a load at the counter |
| `Check` | `or`-reduce of `live & ~ok`, a branch to the failure exit |
| `Scan`, `ScanLeft` | the order's code, the running value in a phi |
| `Seg` with `PerParent` | for each lane `p` of the enclosing vector whose `open` is set: a loop of `len[p]` in vectors of 8 running `body`; each `Close`'s result inserted at lane `p` |
| `Seg` with `Across` | a loop of step `k` while any lane has `k < len`: `body` with lane `p` live where `k < len[p]` and `open[p]`; each `Close` a vector accumulator |
| `Seg` with `Adaptive t` | both, and a branch on the eight lengths' sum |
| `Seg` with `Unrolled n` | `body` `n` times in the enclosing block, `Index` the constant |
| `Reduce`, `Fold` | the order's state in registers (phis) |
| `Emit (Append b)` | a compress-store and the cursor's advance |
| `Emit (Scatter a f)` | a scalar loop over the vector's live lanes |

The rule for `Seg` mentions only a block and the block inside it, so a loop inside a loop
inside a loop is the same rule three times.

## Rewrites

Every optimization is a function `Program v -> Program v` with a condition under which
`eval` gives the same result, to the bit. None is needed for a program to run. Most
conditions are about free variables, which are on the terms; moving a statement out of a
loop is moving its binder, and unrolling is substitution (`Index` by a literal) with the
library's renaming, so a rewrite can't capture a variable or leave one dangling.

| Rewrite | Condition |
| --- | --- |
| **Dead code, common subexpressions** | always (statements are pure, or named by what they affect) |
| **Checks hoisted**: a `Check` whose atoms don't vary in the segment moves to the enclosing block | its variables are free in the segment's body |
| **Loads as slices**: `Load a (Index + c)` becomes `Slice a c`, its `Check` one check per segment | `c` is free in the segment's body, or a `Lit` |
| **Fold to reduce**: `Fold` with step `acc ⊕ g(x)` becomes `Reduce ⊕` over `g(x)`, the identity where not live | `⊕` is associative and commutative on words (wrapping `+`, `and`, `or`, `xor`, `min`, `max`; not `Float.+`) |
| **ScanLeft to scan** | the same |
| **`Across`, `Adaptive`** | the body has no `Emit` and no `Seg`; its `Scan`s and `Close`s are per segment already |
| **`Unrolled n`** | `len` is the literal `n`, small; `Fold` closes become `n` applications of `fn`, `Reduce` closes the order's tree for `n` |
| **Writes in place**: a staged buffer writes its array directly | no `Load` or `Slice` of the array reads a place after it is written |
| **Segments joined**: two `Seg`s over one space become one | neither reads the other's `closes` |
| **Loop-invariant `Let`s hoisted** | its variables are free in the segment's body, and it isn't `Index` |

Today's special machinery is these, applied: eight parents at once and strips are `Across`
and `Adaptive`; the convolve runner and windows shorter than a vector are `Unrolled`; counts
and sums peeled out of folds are fold-to-reduce; views of arrays are slices; retargeted
writes are in place. A rewrite that needs a new constructor (a new `Form`, say) adds its row
to both backend tables and its case to `eval`, or it doesn't compile.

## Why there are no gaps

- **Lowering is total** on graphs whose lambdas plan and whose values are words: one
  equation per operation, no conditions on arguments, and placement by the spaces'
  equivalence, which every graph has.
- **The backends are total** on well-formed programs: one row per constructor, each stated
  for any block.
- **Rewrites can't lose anything**: each returns a well-formed program with the same `eval`,
  or leaves the program alone.

So a graph compiles exactly when each of its lambdas plans and its values are words,
whatever the operations, their combination or the depth, with the JIT off or on. Adding an
operation to the basis is one row of the lowering table; adding a constructor to the IR is
a case of `eval`, `validate`, the `Align` instance and each backend, all checked by the
compiler for exhaustiveness.

## Testing

- **`eval` against the reference** (`numeric-loops.u`): the random pipelines, lowered and
  evaluated, at depths 1 to 4, with tuples and sums in every position.
- **Each backend against `eval`** on the same programs, and on random well-formed programs
  generated directly (which reach shapes the lowering doesn't produce).
- **Each rewrite against `eval`**: `eval (r p) == eval p` on both sets, `validate (r p)`.
- **Coverage, measured**: with `UNISON_LOOP_TRACE`, the only refusals in the transcripts
  are lambdas that don't plan and values that aren't words. Any other is a bug.
- **Speed**: `numeric-benchmarks.md` and the timings in loops-plan.md, before an engine goes.

## Phases

Each behind a switch until it replaces what it covers; the old engines run until then.

1. **`Program`, `validate`, `eval`, the lowering.** Done when the random pipelines agree
   with the reference through `eval`, to depth 4. No speed yet, and nothing replaced: this
   phase is the proof that the normal form and the lowering are complete.
2. **The C interpreter.** Done when it agrees with `eval`, the transcripts give their
   answers with the JIT off, and timings are no worse than `Blocks`' without any rewrite
   that phase 4 lists as needed for them.
3. **The LLVM emitter**, `PerParent` only. Done when it agrees with `eval`.
4. **Rewrites**, one at a time, each with its test against `eval` and the benchmark it is
   for: slices and hoisted checks, in place, fold to reduce, `Across` and `Adaptive`,
   `Unrolled`.
5. **Deletion** of `Blocks`, `Fuse`, `Nest`, `Across` and `Fast`.

Kept as they are: the planner (`PrimArray/Lambda.hs`), whose steps become `Let`s; the
kernels and the orders' code in `plan.c`; the reference and the generator; the shape cache,
keyed by the program.

## Risks and open questions

- **Speed of the tuned paths.** Each piece of tuning in today's engines has to reappear as
  a rewrite, or be shown unnecessary. Phase 5 waits for the benchmarks.
- **A parent's value used in a segment** is copied across the segment by the interpreter,
  where `Blocks` sometimes shares; hoisting and slices should cover it, to be measured.
- **Failures.** Today a failing block is rerun on the generic path for the exact failure and
  writes. `Check` gives a failure directly; whether partial writes before a failure match
  today's has to be pinned down in `eval` first.
- **A per-node fallback** (one boxed node inside a compiled walk) is not in this design; a
  graph with such a node is the generic path's, as now.
- **Sums of more than six fields** at a result: `Result`'s shapes should lift the limit.
