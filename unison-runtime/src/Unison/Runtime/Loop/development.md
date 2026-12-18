# Developing the loops

What a person changing the `Loop` implementation should know: how its three implementations
relate, how to check a change, how to find what went wrong, and what adding an operation
takes. The [README](README.md) describes the model and gives a tour of the code; this file
assumes it.

## Three implementations, and what must agree

  - **The reference implementation**, [`reference.u`](reference.u), is the definition. It is
    Unison, lazy (a segment is a function from a slot's number to its value, with a test of
    where it has ended), short, and complete: every well-typed program has a result there, or
    a failure the API specifies. When the other two disagree with it, they are wrong.
  - **The generic path**, [`../Loop.hs`](../Loop.hs), computes every run, one slot at a time
    through the functions' closures. It is what the compiled path falls back to, so it must
    take **every** program the reference does. It holds loops as arrays of segment sizes and
    values, so a loop with no last slot (from `Loop.nats`) is worked out as far as a cap, with
    its *open* segments (ones that go on past the cap) and *ended* ones (a `takeThrough`'s
    cut) recorded; a result that needs more starts the run again with twice the cap
    (`needMore`). A case that is hard in this representation is still a case to implement,
    never a failure: a message like "not on the generic path" is a bug.
  - **The compiled path**, [`IR/`](IR/), is the fast one. It may refuse any graph (`refuse`),
    and the generic path then computes the run; it may abandon a program at run time (a
    failed `Check`), with the same result. Where it does run, it must give the same bits as
    the generic path, except that `reduce`, `scan` and `fold` may group differently (their
    functions promise it can't be seen, but a float's last bits can show it). An `error` in the
    lowering (a `bug`) is caught where the walk builds a program and treated as a refusal,
    so a case the lowering doesn't expect costs speed, not correctness; it is still a bug,
    and the fuzzer reports where it happened.

The only failures a run may raise are the ones the API specifies: an index out of bounds, two
writes that overlap, a constructor that doesn't give an array, and a loop with no last slot
that nothing ends read as a whole (that program asks for an infinite result).

## Checking a change

| What | When | How long |
| --- | --- | --- |
| The README and [`API.md`](API.md) | a change to them, or to what they show | a minute: `stack exec transcripts -- README`, `-- API` |
| [`numeric-loops.md`](../../../../../unison-src/transcripts/idempotent/numeric-loops.md) | any change to the loops | 2 to 5 minutes: `stack exec transcripts -- numeric-loops` |
| A small round of random pipelines | while working on the loops; CI runs it on Linux and macOS | under a minute: `round.sh --ci` |
| The full round | before pushing a change to the loops | 20 to 25 minutes: `round.sh` |
| `scripts/check.sh` | before pushing anything (it attests) | most of an hour, less what is cached |

**The round**, [`scripts/loop-fuzz/round.sh`](../../../../scripts/loop-fuzz/round.sh), builds the
sources with `--fast` (or takes `--ucm PATH`), then:

  1. writes transcripts of random pipelines ([`gen.py`](../../../../scripts/loop-fuzz/gen.py):
     every operation, levels made and joined, `takeThrough`s and loops with no last slot), runs
     each on the generic path and compiled, and compares them pipeline by pipeline: 4 seeds
     with the JIT off and 5 with it on, 400 pipelines each by default;
  2. runs `numeric-loops.md` plain, under `UNISON_LOOP_IR=check` (every program also run by
     the IR's evaluator), with the JIT on, and with kernels off; then the other numeric
     transcripts and the README. Each must come out the same.

It writes `.loop-fuzz/round.log` and exits 1 if anything differed, failed or was killed by the
watchdog. `--count N`, `--seeds 2,3`, `--jit-seeds 6` and `--fuzz-only` size it; `--ci` is 150
pipelines with one seed each way, the seeds taken from the commit, so CI covers new pipelines
on each one and a failure can be reproduced from the log's seed.

**What the round can't see.** It compares the compiled path with the generic path, so a case
that both get wrong the same way (or that both refuse with the same message) passes. Every
operation therefore also needs comparisons with the reference: tests in `reference.u` (its
watches run when `numeric-loops.md` loads it), and a case in the random comparison of
`numeric-loops.md`'s "Against the reference implementation", which builds each node twice
(`Both`: a `builtin.Loop` and a `ref.Loop`) and compares every node's slots. A case that
involves loops with no last slot or rows of different shapes belongs there too: those are
where the generic path is hardest.

**Everything runs under a watchdog**, [`limit.pl`](../../../../scripts/loop-fuzz/limit.pl): a
time and a memory limit, since a mistake in a loop can run forever or take all the memory.
Use it for any run you aren't sure ends.

## Finding what went wrong

  - `UNISON_LOOP_TRACE=1` prints each run that took the generic path; `=where` also prints
    where the lowering refused, as a call stack (or the internal check that failed).
  - `UNISON_LOOP_IR_TRACE=1` prints each program as it is lowered.
  - `UNISON_LOOP_IR=off` runs everything on the generic path: what a compiled result must
    equal. `=check` runs each program on the C interpreter and the evaluator and fails on a
    difference; `=eval` runs the evaluator alone.
  - A pipeline the round reports (`DIFF t2x181`) is test `x181` of `.loop-fuzz/s2.md`. Copy
    the file's header (the definitions up to `showF`) and the one test into a transcript of
    its own, and run it each way.
  - To tell a new bug from an old one, run the same transcript on a build from before the
    change (the optimized build in `.stack-work-opt` is often one).
  - A result that disagrees: work it out by hand from `reference.u`. `reduce`, `scan` and
    `fold` may group their elements any way, so of floats only a result within rounding
    counts as agreeing (`check` mode skips runs with float totals).

## Adding an operation

Everything a builtin touches, in order:

  1. its type in [`parser-typechecker/src/Unison/Builtin.hs`](../../../../../parser-typechecker/src/Unison/Builtin.hs);
  2. a `ForeignFunc` constructor and its name, at the end
     ([`../Foreign/Function/Type.hs`](../Foreign/Function/Type.hs)), its `declareForeign`
     ([`../Builtin.hs`](../Builtin.hs)), and the node it makes
     ([`../Foreign/Function.hs`](../Foreign/Function.hs)); the general guide is
     [`docs/adding-builtins.markdown`](../../../../../docs/adding-builtins.markdown);
  3. the node in [`Graph.hs`](Graph.hs): the constructor, `children`, `withChildren`, its
     depth if it changes it (`depthIn`), `opName`;
  4. the generic path in [`../Loop.hs`](../Loop.hs): `evalOp`, and each analysis that matches
     on operations (`endlessOf`, `rootGap`, `ends`, the slot-at-a-time `slot` for an operation
     over a loop with no last slot), with open and ended segments handled;
  5. [`IR/Inline.hs`](IR/Inline.hs), and a shape code in [`IR/Survey.hs`](IR/Survey.hs) that
     no other operation has (shapes key the cache of compiled programs);
  6. the lowering in [`IR/Producer.hs`](IR/Producer.hs), refusing what it doesn't take yet;
     if it lines two loops' levels up as far as the longer, it must be in `aligns` in
     [`IR/Walk.hs`](IR/Walk.hs), so that the program for different shapes is tried;
  7. the definition and tests in [`reference.u`](reference.u), and the operation in the
     random comparison against the reference in `numeric-loops.md`;
  8. the operation in [`gen.py`](../../../../scripts/loop-fuzz/gen.py);
  9. the docs: a section in [`API.md`](API.md), and its row in the tables of `API.md` and the
     README.

A new builtin's name can make an unqualified name ambiguous in the runtime's own Unison
source ([`ucm/Unison/Runtime/IOSource.hs`](../../../../ucm/Unison/Runtime/IOSource.hs)):
`Loop.append` did that to `append`, and ucm then fails at startup. Qualify the name there.

## What the compiled path relies on

  - **Two programs for two shapes.** A combination of two loops is lowered first as if their
    segments line up, with a `Check` that they do; if it fails, the walk lowers it again
    (`eAligned`) for segments of different lengths. Only graphs with an operation in
    `aligns` get the second try.
  - **Whole and stepped producers.** A level of a loop is a producer: *whole* (a length and
    a slot by its number), *stepped* (a state and a step giving a run of slots at a time), or
    a nest of rows. A consumer decides how it lowers from the form of the producer it is
    given, and some places take only whole producers (a nest's rows). A producer offered only
    in stepped form must be one those places never see: `takeThrough`'s, a root loop's
    `append`, and the run-by-run `alignWith` of two root loops of different lengths
    (`pStepFirst`, applied by `zipped` at depth 1). A stepped `scan` or `scanLeft` carries
    its running value from run to run through the backends (a reach of 1), starting again
    where no run of it has been (`anew`): the stepping loop can go over pieces of several
    segments. Under a parent, a row of an `alignWith`
    of different lengths has a third form: two runs end to end (`pSplit`), each a whole
    producer, which `map` and gating keep and everything else drops. The `reduce` of each
    row by a function whose order can't be seen (`total`) runs them as two plain loops. A
    `fold`, or a `reduce` in its own order, takes the stepped form where the row is long
    enough to repay a stepped row's cost (`steppedRowMin`) and the whole one elsewhere: both
    are in the program, and each row picks one as it runs.
  - **A total's starting value** is read once for a batch of segments by the C interpreter
    and the compiled stages, though the evaluator takes one for each segment. A total that
    starts from something computed for each segment (the result of a loop before it) is
    wrong there, and `UNISON_LOOP_IR=check` shows it.
  - **Reads.** A read whose index is affine in the slot's number becomes a run with one check
    of the whole run, hoisted out of the loop (`runs` in [`IR/Rewrite.hs`](IR/Rewrite.hs)).
    The check covers the reads wherever their slots are used. A side whose reads are not used
    (a side of an `alignWith` or `append` that has ended) may read past its array: the C
    interpreter and the evaluator read zeros there, and so does compiled code, from a block of
    zeros of its own, rather than abandoning the run. An index with a `Nat.drop` in it is a
    run only where the drop never stops at 0 (its guards, checked with the run's); a program
    abandoned for that is lowered again with those reads one slot at a time, each checked on
    its own (`rewriteWith` in [`IR/Rewrite.hs`](IR/Rewrite.hs), the `Entry`'s flag in
    [`IR/Walk.hs`](IR/Walk.hs)), and the next run of that shape goes there at once.
  - **Leaving early.** A `takeThrough`'s cut ends its segment, so its producer is stepped only
    (`cutP`): a whole one's length would be the segment's before the cut. Each run's loop
    leaves at the slot after the cut (`Leave`), and the stepping loop stops on a count of the
    slots that passed.
  - **The enum of foreign functions** is append-only once released, since serialized code
    names a function by its position. Constructors that only this branch has can still be
    removed or reordered.

## Benchmarks

Measure with an optimized build (`stack build --work-dir .stack-work-opt
unison-cli-main:exe:unison`), on a quiet machine: nothing building, and nothing else timing.
The benchmark transcripts are in
[`unison-src/transcripts-manual/`](../../../../../unison-src/transcripts-manual/)
(`loop-readme-benchmarks.md`, `loop-levels-benchmarks.md`, `numeric-benchmarks.md` and others);
each says how to run it. Record a run in [benchmarks/](benchmarks/README.md), one file a run,
with the commit it measured. Comparisons with NumPy and Apache Arrow are in the
[unison-numerics-benchmarks](https://github.com/pchiusano/unison-numerics-benchmarks)
repository.
