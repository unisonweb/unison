#!/usr/bin/env python3
"""Random well-typed Loop pipelines over numbers, as a transcript.

usage: gen.py SEED COUNT [SIZE] > out.md

Each test tN gives its result as text. The transcript's one command runs them
all, writing "## tN" to stderr before each and "== tN result" after, so the
runtime's trace lines (UNISON_LOOP_TRACE=where) fall between a test's two lines.
"""
import random
import sys

seed = int(sys.argv[1])
count = int(sys.argv[2])
size = int(sys.argv[3]) if len(sys.argv) > 3 else 7
rnd = random.Random(seed)
MAXD = 3
counter = [0]


class Ctx:
    def __init__(self, scalars, outer):
        self.scalars = scalars  # [(expr, type)]: the arguments of enclosing flatMap functions
        self.outer = outer  # [(name, depth, type)]: bound loops that need Loop.capture here
        self.pool = []  # [(name, depth, type)]: bound loops usable as they are
        self.lets = []


def fresh(prefix):
    counter[0] += 1
    return f"{prefix}{counter[0]}"


def lit(t):
    if t == "N":
        return str(rnd.choice([0, 1, 2, 3, 5, 7, 11]))
    return rnd.choice(["0.0", "0.5", "1.25", "-0.0", "3.0", "0.1"])


F2N = "Nat.mod (Int.toRepresentation (Float.truncate (Float.abs ({})))) 6"


def fn1(a, b):
    if a == "N" and b == "N":
        return rnd.choice(["(x -> x + 1)", "(x -> x * 3)", "(x -> Nat.mod (x * 7 + 3) 5)", "(x -> Nat.mod x 4)", "(x -> Nat.drop x 2)"])
    if a == "N" and b == "F":
        return rnd.choice(["(x -> Nat.toFloat x Float./ 3.0)", "(x -> Nat.toFloat x Float.* 0.1)"])
    if a == "F" and b == "N":
        return "(x -> " + F2N.format("x") + ")"
    return rnd.choice(["(x -> x Float.* 1.1)", "(x -> x Float.+ 0.1)", "(x -> x Float./ 3.0)"])


def rowlen(a):
    """A row's length from a value: small, whatever the value (a row of 10^18 slots isn't run)."""
    if a == "N":
        return rnd.choice(["(x -> Nat.mod (x * 7 + 3) 5)", "(x -> Nat.mod x 4)", "(x -> Nat.mod (x + 1) 3)"])
    return "(x -> Nat.mod (" + F2N.format("x") + ") 5)"


def fn2(a, b, c):
    yy = {("N", "N"): "y", ("F", "N"): "Nat.toFloat y", ("N", "F"): F2N.format("y"), ("F", "F"): "y"}[(a, b)]
    if a == "N":
        body = rnd.choice([f"x + {yy}", f"x * 3 + {yy}", f"Nat.mod (x + {yy}) 5"])
    else:
        body = rnd.choice([f"x Float.+ {yy}", f"x Float.* 0.5 Float.+ {yy}", f"x Float.- {yy}"])
    if c != a:
        body = f"Nat.toFloat ({body})" if c == "F" else F2N.format(body)
    return f"(x y -> {body})"


def pred(t):
    if t == "N":
        return rnd.choice(["(x -> Nat.mod x 3 Universal.== 1)", "(x -> x Universal.>= 3)", "(x -> Nat.mod x 2 Universal.== 0)", "(x -> x Universal.>= 40)"])
    return rnd.choice(["(x -> x Universal.>= 1.0)", "(x -> x Universal.< 0.5)", "(x -> x Universal.>= 30.0)"])


def monoid(t):
    """A start and a step for scanLeft: any function, any start."""
    if t == "N":
        return lit("N"), rnd.choice(["(Nat.+)", "(Nat.*)", "(a b -> a * 1000003 + b)", "(a b -> Nat.mod (a + b * 3) 1000)"])
    return lit("F"), rnd.choice(["(Float.+)", "(a b -> a Float.* 0.999 Float.+ b)", "(Float.*)"])


def lawful(t, commutative):
    """An identity and an associative function, for scan, fold and reduce, which may group
    in any order (reduce: commutative too, any order of elements). Exact under any grouping:
    no float addition or multiplication, which round differently in different groupings."""
    if t == "N":
        ms = [("0", "(Nat.+)"), ("1", "(Nat.*)"), ("0", "(a b -> if a Universal.> b then a else b)"), ("0", "Nat.xor")]
        if not commutative:
            # the later nonzero: associative, 0 its identity on both sides, not commutative
            ms.append(("0", "(a b -> if b Universal.== 0 then a else b)"))
        return rnd.choice(ms)
    return rnd.choice([("-1.0e300", "(a b -> if Float.gt a b then a else b)"), ("1.0e300", "(a b -> if Float.lt a b then a else b)")])


def other(t):
    return "F" if t == "N" else "N"


def anyt():
    return rnd.choice(["N", "N", "F"])


def pick(opts):
    tot = sum(w for w, _ in opts)
    r = rnd.random() * tot
    for w, f in opts:
        r -= w
        if r <= 0:
            return f
    return opts[-1][1]


def leaf(ctx, d, t):
    if d == 0:
        cands = [e for (e, tt) in ctx.scalars if tt == t]
        if cands and rnd.random() < 0.7:
            return rnd.choice(cands)
        return f"Loop.scalar {lit(t)}"
    if d == 1:
        if t == "N":
            return f"range 0 {rnd.choice([0, 2, size, size + 2])}"
        return f"Loop.read arrF (range 0 {rnd.choice([1, size, 16])})"
    e = f"Loop.expand (Loop.map (x -> Nat.mod (x * 5 + 2) 4) ({leaf(ctx, d - 1, 'N')}))"
    if t == "F":
        e = f"Loop.map (x -> Nat.toFloat x Float./ 3.0) ({e})"
    return e


def flatmap(ctx, d, t, fuel):
    a = anyt()
    x = fresh("x")
    sub = Ctx(ctx.scalars + [(x, a)], ctx.outer + ctx.pool)
    body = gen(sub, 1, t, fuel // 2)
    src = gen(ctx, d - 1, a, fuel // 2)
    if sub.lets:
        fname = fresh("f")
        lines = [f"{fname} {x} ="]
        for l in sub.lets + [body]:
            lines.extend("  " + ln for ln in l.split("\n"))
        ctx.lets.append("\n".join(lines))
        return f"Loop.flatMap {fname} ({src})"
    return f"Loop.flatMap ({x} -> {body}) ({src})"


def gen(ctx, d, t, fuel):
    """An expression of depth d (0: a scalar) and element type t."""
    fuel -= 1
    opts = []
    add = lambda w, f: opts.append((w, f))
    for (nm, dd, tt) in ctx.pool:
        if dd == d and tt == t:
            add(4, lambda nm=nm: nm)
    for (nm, dd, tt) in ctx.outer:
        if dd == d and tt == t:
            add(2, lambda nm=nm: f"Loop.capture {nm}")
    if d == 0:
        for (e, tt) in ctx.scalars:
            if tt == t:
                add(6, lambda e=e: e)
            else:
                add(3, lambda e=e, tt=tt: f"Loop.map {fn1(tt, t)} {e}")
        add(2, lambda: f"Loop.scalar {lit(t)}")
    if d == 1:
        if t == "N":
            add(3, lambda: f"range {rnd.choice([0, 0, 1, 3])} {rnd.choice([0, 1, 2, size, size + 3, 2 * size])}")
            add(1, lambda: f"Loop.takeThrough (x -> x Universal.>= {rnd.choice([0, 2, size])}) Loop.nats")
            add(2, lambda: f"Loop.read arrN (range 0 {rnd.choice([1, size, 16])})")
        else:
            add(3, lambda: f"Loop.read arrF (range 0 {rnd.choice([1, size, 16])})")
    if fuel <= 0:
        if not opts or rnd.random() < 0.5:
            return leaf(ctx, d, t)
        return pick(opts)()
    add(3, lambda: f"Loop.map {fn1(t, t)} ({gen(ctx, d, t, fuel)})")
    add(2, lambda: (lambda a: f"Loop.map {fn1(a, t)} ({gen(ctx, d, a, fuel)})")(other(t)))
    add(3, lambda: (lambda a, b: f"Loop.zipWith {fn2(a, b, t)} ({gen(ctx, d, a, fuel // 2)}) ({gen(ctx, d, b, fuel // 2)})")(anyt(), anyt()))
    if d >= 1:
        add(3, lambda: f"Loop.filter {pred(t)} ({gen(ctx, d, t, fuel)})")
        add(2, lambda: f"Loop.takeThrough {pred(t)} ({gen(ctx, d, t, fuel)})")

        def scan(kind):
            z, f = lawful(t, False) if kind == "scan" else monoid(t)
            return f"Loop.{kind} {z} {f} ({gen(ctx, d, t, fuel)})"

        add(2, lambda: scan("scan"))
        add(2, lambda: scan("scanLeft"))

        def transduce():
            k = rnd.choice([0, 3, 7, 40])
            if t == "N":
                z, f = rnd.choice([
                    # a running sum, out before it, Last once it passes k
                    ("0", f"(s x -> if s + x Universal.> {k} then Loop.Step.Last (s + x) else Loop.Step.Emit (s + x) s)"),
                    # a gap at an even slot
                    ("0", "(s x -> if Nat.mod x 2 Universal.== 0 then Loop.Step.Skip (s + 1) else Loop.Step.Emit (s + 1) (x + s))"),
                    # Stop at a slot of k or more
                    ("1", f"(s x -> if x Universal.>= {k} then Loop.Step.Stop else Loop.Step.Emit (s * 3 + x) (s + x))"),
                    # no state: a map and a filter
                    ("()", "(_ x -> if Nat.mod x 3 Universal.== 1 then Loop.Step.Skip () else Loop.Step.Emit () (x * 2))"),
                    # a pair of state, and an Optional one, each a different width from the value
                    ("(0, 1)", "(cases (a, b), x -> Loop.Step.Emit (b, a + x) (a * 5 + b))"),
                    ("None", "prevStep")])
            else:
                z, f = rnd.choice([
                    ("0.0", "(s x -> Loop.Step.Emit (s Float.+ x) s)"),
                    ("0.0", f"(s x -> if Float.gt s {k}.0 then Loop.Step.Last x else Loop.Step.Emit (s Float.+ 1.0) (x Float.* s))")])
            return f"Loop.transduce {z} {f} ({gen(ctx, d, t, fuel)})"

        add(2, transduce)
        if t == "N":
            add(2, lambda: f"Loop.index ({gen(ctx, d, anyt(), fuel)})")
            add(3, lambda: (lambda a: f"Loop.expand (Loop.map {rowlen(a)} ({gen(ctx, d - 1, a, fuel)}))")(anyt()))
        add(2, lambda: f"Loop.alignWith {fn1(t, t)} {fn1(t, t)} {fn2(t, t, t)} ({gen(ctx, d, t, fuel // 2)}) ({gen(ctx, d, t, fuel // 2)})")
        add(2, lambda: (lambda a, b: f"Loop.zipExactWith {fn2(a, b, t)} ({gen(ctx, d, a, fuel // 2)}) ({gen(ctx, d, b, fuel // 2)})")(anyt(), anyt()))
        add(2, lambda: f"Loop.append ({gen(ctx, d, t, fuel // 2)}) ({gen(ctx, d, t, fuel // 2)})")
        add(2, lambda: f"Loop.broadcast ({gen(ctx, d - 1, t, fuel // 2)}) ({gen(ctx, d, anyt(), fuel // 2)})")
        add(1, lambda: f"Loop.spread ({gen(ctx, 0, t, fuel // 2)}) ({gen(ctx, d, anyt(), fuel // 2)})")
        add(4, lambda: flatmap(ctx, d, t, fuel))
        # rows under the slots of any loop of this depth (often loops combined), joined
        if d + 1 <= MAXD and t == "N":
            add(2, lambda: (lambda a: f"Loop.flatten (Loop.expand (Loop.map {rowlen(a)} ({gen(ctx, d, a, fuel)})))")(anyt()))
    if d + 1 <= MAXD:
        if d >= 1:
            add(4, lambda: f"Loop.flatten ({gen(ctx, d + 1, t, fuel)})")

        def close(kind):
            z, f = lawful(t, kind == "reduce")
            return f"Loop.{kind} {z} {f} ({gen(ctx, d + 1, t, fuel)})"

        add(3, lambda: close("reduce"))
        # rows of lengths made from a loop's own values, taken from that loop
        if d >= 1:
            def unflatten():
                x = fresh("u")
                ctx.lets.append(f"{x} = {gen(ctx, d, t, fuel)}")
                a = "N" if t == "N" else "F"
                return f"Loop.unflatten (Loop.map {rowlen(a)} {x}) {x}"
            def unflattened():
                u = unflatten()
                if rnd.random() < 0.5:
                    return f"Loop.flatten ({u})"
                z, f = lawful(t, True)
                return f"Loop.reduce {z} {f} ({u})"
            add(2, unflattened)
        add(2, lambda: close("fold"))
        add(1, lambda: f"Loop.map (_ -> {lit(t)}) (Loop.parents ({gen(ctx, d + 1, anyt(), fuel)}))")
    e = pick(opts)()
    # sometimes bound, so that it can be used twice
    if d >= 1 and rnd.random() < 0.25:
        nm = fresh("v")
        ctx.lets.append(f"{nm} = {e}")
        ctx.pool.append((nm, d, t))
        return nm
    return e


PRELUDE = r"""``` ucm :hide
scratch/main> builtins.mergeio

scratch/main> load unison-runtime/src/Unison/Runtime/Loop/library.u

scratch/main> update
```

``` unison
use Nat + *

-- a transduce's step whose state (an Optional) is a different width from its value: the
-- slot before, ending after the first that is greater than the one after it
prevStep : Optional Nat -> Nat -> Loop.Step (Optional Nat) Nat
prevStep = cases
  None, x -> Loop.Step.Skip (Some x)
  Some p, x -> if p Universal.> x then Loop.Step.Last p else Loop.Step.Emit (Some x) p

range : Nat -> Nat -> Loop p (Loop.Nest Loop.One) Nat
range start stop = Loop.map (i -> i + start) (Loop.expand (Loop.scalar (Nat.drop stop start)))

arrN : PrimitiveArray Nat
arrN = PrimitiveArray.Nats.fromList [3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5, 8, 9, 7, 9, 3, 2, 3, 8, 4, 6, 2, 6, 4, 3, 3, 8, 3, 2, 7, 9, 5]

arrF : PrimitiveArray Float
arrF = PrimitiveArray.Floats.fromList [0.5, 1.25, 3.0, 0.1, 2.5, 0.75, 1.0, 4.5, 0.2, 0.3, 1.5, 2.25, 0.6, 0.9, 3.5, 1.1, 0.5, 1.25, 3.0, 0.1, 2.5, 0.75, 1.0, 4.5, 0.2, 0.3, 1.5, 2.25, 0.6, 0.9, 3.5, 1.1]

listOf : (a -> Text) -> ImmutableArray (Optional a) -> Text
listOf shown a =
  go i acc = if i Universal.>= ImmutableArray.size a then acc else
    match ImmutableArray.read a i with
      Some x -> go (i + 1) (acc Text.++ " " Text.++ shown x)
      None -> go (i + 1) (acc Text.++ " _")
  go 0 ""

-- every slot of a loop, a gap as None: a segment of one under each slot
slots : Loop () d a -> Loop () Loop.One (ImmutableArray (Optional a))
slots l =
  one = Loop.expand (Loop.map (_ -> 1) (Loop.index l))
  pick a b = match b with
    None -> a
    _ -> b
  Loop.collectBoxed (Loop.reduce None pick (Loop.broadcast (Loop.map Some l) one))

shown : (a -> Text) -> Loop () Loop.One a -> Text
shown f l = match Loop.runOptional l with
  Some x -> f x
  None -> "none"

showN = shown Nat.toText
showF = shown Float.toText
slotsN l = shown (listOf Nat.toText) (slots l)
slotsF l = shown (listOf Float.toText) (slots l)
valuesN l = shown (listOf Nat.toText) (Loop.collectBoxed (Loop.map Some l))
valuesF l = shown (listOf Float.toText) (Loop.collectBoxed (Loop.map Some l))

note : Text ->{IO} ()
note t =
  _ = IO.putBytes.impl (IO.stdHandle StdErr) (Text.toUtf8 (t Text.++ "\n"))
  ()

guard : Text -> '{IO, Exception} Text ->{IO} Text
guard name t =
  note ("## " Text.++ name)
  r = handle t() with cases
    { x } -> x
    { Exception.raise (Failure _ msg _) -> _ } -> "raised: " Text.++ msg
  note ("== " Text.++ name Text.++ " " Text.++ r)
  r
"""


def main():
    out = [PRELUDE]
    names = []
    for i in range(count):
        ctx = Ctx([], [])
        t = anyt()
        kind = rnd.choice(["scalar", "scalar", "slots", "values"])
        if kind == "scalar":
            call = f"show{t} ({gen(ctx, 0, t, rnd.choice([3, 4, 5, 6]))})"
        else:
            call = f"{kind}{t} ({gen(ctx, rnd.choice([1, 1, 2, 3]), t, rnd.choice([3, 4, 5]))})"
        name = f"t{seed}x{i}"
        names.append(name)
        lines = [f"{name} : '{{IO, Exception}} Text", f"{name} = do"]
        for l in ctx.lets:
            lines.extend("  " + ln for ln in l.split("\n"))
        lines.append("  " + call)
        out.append("\n".join(lines) + "\n")
    out.append("all : '{IO} ()\nall = do")
    for n in names:
        out.append(f'  _ = guard "{n}" {n}')
    out.append("  ()\n```\n\n``` ucm\nscratch/main> run all\n```")
    print("\n".join(out))


main()
