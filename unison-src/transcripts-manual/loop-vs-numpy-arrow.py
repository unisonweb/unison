"""The pipelines of loop-vs-numpy-arrow.md, written with NumPy and with Apache Arrow
(pyarrow.compute), each the way its documentation would have it. Timed as `bench` is
there: untimed for 2 s, then until about 20 million elements have gone by (at least 4
times). Prints, for each, the nanoseconds a run takes and its result.

    python3 loop-vs-numpy-arrow.py [scale]

(scale divides the sizes, for a quick check.)
"""

import sys
import time

import numpy as np
import pyarrow as pa
import pyarrow.compute as pc

scale = int(sys.argv[1]) if len(sys.argv) > 1 else 1


def bench(name, elements, act):
    reps = max(4, 20_000_000 // elements)
    value = act()
    w0 = time.perf_counter()
    while time.perf_counter() - w0 < 2.0:
        act()
    t0 = time.perf_counter_ns()
    for _ in range(reps):
        act()
    t1 = time.perf_counter_ns()
    return (name, (t1 - t0) // reps, value)


def x_of(i):
    return ((i * 7919) % 1000003).astype(np.float64) / 1000003.0


n = 10_000_000 // scale
idx = np.arange(n, dtype=np.uint64)
x = x_of(idx)
y = x_of(idx + 12345)
small = x_of(np.arange(1000, dtype=np.uint64))

# a million rows of 1 to 20 elements: where each starts, and each element's row
r = 1_000_000 // scale
lengths = (np.arange(r, dtype=np.int64) * 37) % 20 + 1
starts = np.zeros(r + 1, dtype=np.int64)
np.cumsum(lengths, out=starts[1:])
m = int(starts[-1])
vals = x_of(np.arange(m, dtype=np.uint64))
cols = (np.arange(m, dtype=np.int64) * 7919) % r
v = x_of(np.arange(r, dtype=np.uint64) + 777)
row_of = np.repeat(np.arange(r), lengths)
lens_f = lengths.astype(np.float64)

xa, ya, smalla = pa.array(x), pa.array(y), pa.array(small)
vals_a, cols_a, v_a = pa.array(vals), pa.array(cols), pa.array(v)
rows_a = pa.ListArray.from_arrays(pa.array(starts.astype(np.int32)), vals_a)
row_of_a = pa.array(row_of)


def np_chain(a):
    s = a[a > 0.5]
    t = s * 3.0 + 1.0
    return float((t * t).sum())


def pa_chain(a):
    s = pc.filter(a, pc.greater(a, 0.5))
    t = pc.add(pc.multiply(s, 3.0), 1.0)
    return pc.sum(pc.multiply(t, t)).as_py()


def np_variance():
    sums = np.bincount(row_of, weights=vals, minlength=r)
    means = sums / lens_f
    d = vals - means[row_of]
    return float((np.bincount(row_of, weights=d * d, minlength=r) / lens_f).sum())


def pa_variance():
    t = pa.table({"r": pc.list_parent_indices(rows_a), "v": pc.list_flatten(rows_a)})
    g = t.group_by("r").aggregate([("v", "variance", pc.VarianceOptions(ddof=0))])
    return pc.sum(g["v_variance"]).as_py()


def np_csr():
    return float(np.bincount(row_of, weights=vals * v[cols], minlength=r).sum())


def pa_csr():
    t = pa.table({"r": row_of_a, "p": pc.multiply(vals_a, pc.take(v_a, cols_a))})
    return pc.sum(t.group_by("r").aggregate([("p", "sum")])["p_sum"]).as_py()


def py_ema(a):
    # (NumPy has no vectorized form of this recurrence: a loop over the elements)
    s = 0.0
    for e in a.tolist():
        s = s * 0.99 + e * 0.01
    return s


def np_until(a):
    return int(np.searchsorted(np.cumsum(a), 50000.0, side="right")) + 1


def pa_until(a):
    c = pc.cumulative_sum(a)
    return pc.index(pc.greater(c, 50000.0), True).as_py() + 1


rows = [
    ("filter, map, sum (10M)", n, lambda: np_chain(x), lambda: pa_chain(xa)),
    ("filter, map, sum (1,000)", 1000, lambda: np_chain(small), lambda: pa_chain(smalla)),
    ("dot product (10M)", n, lambda: float(np.dot(x, y)), lambda: pc.sum(pc.multiply(xa, ya)).as_py()),
    (
        "min, max and sum (10M)",
        n,
        lambda: (float(x.min()), float(x.max()), float(x.sum())),
        lambda: (lambda mm: (mm["min"].as_py(), mm["max"].as_py(), pc.sum(xa).as_py()))(pc.min_max(xa)),
    ),
    ("variance of each of 1M rows of 1-20, summed", m, np_variance, pa_variance),
    ("sparse matrix (CSR, 1M rows of 1-20) times a vector, summed", m, np_csr, pa_csr),
    ("exponential moving average (fold, 10M)", n, lambda: py_ema(x), None),
    ("elements until the running sum passes 50,000 (10M)", n, lambda: np_until(x), lambda: pa_until(xa)),
]

print(f"numpy {np.__version__}, pyarrow {pa.__version__}")
for name, elements, f_np, f_pa in rows:
    _, t_np, v_np = bench(name, elements, f_np)
    if f_pa is None:
        print(f"{name}\n  numpy: {t_np} ns  {v_np}\n  arrow: (none)")
    else:
        _, t_pa, v_pa = bench(name, elements, f_pa)
        print(f"{name}\n  numpy: {t_np} ns  {v_np}\n  arrow: {t_pa} ns  {v_pa}")
