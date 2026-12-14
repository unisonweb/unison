# Loops beside NumPy and Apache Arrow

The pipelines of
[loop-vs-numpy-arrow.md](../../../../../../unison-src/transcripts-manual/loop-vs-numpy-arrow.md),
and the same written with NumPy 2.5.5 and with Apache Arrow (`pyarrow.compute`) 26.0.1 in
[loop-vs-numpy-arrow.py](../../../../../../unison-src/transcripts-manual/loop-vs-numpy-arrow.py),
each the way its documentation would have it. They were chosen to show where a pipeline
compiled to one loop does well, with one (the dot product) where NumPy calls a library written
for that operation alone.

Optimized build, Apple M6, `UNISON_JIT=on`; Python 3.15, NumPy with Accelerate. One thread
everywhere. Every input is 64-bit Floats in memory, `x_i = (i * 7919 mod 1000003) / 1000003`;
the rows are a million, of 1 to 20 elements (10.5 million in all). Each pipeline runs untimed
for 2 s (so that the JIT has compiled it), then until about 20 million elements have gone by,
at least 4 times. The three give the same results (a sum in another order differs in its last
digits).

| Pipeline | Loop | NumPy | Arrow | Loop's speedup over NumPy |
| --- | --- | --- | --- | --- |
| filter, map, sum (10M) | 2.20 ms | 7.66 ms | 6.93 ms | 3.5× |
| filter, map, sum (1,000) | 1.50 µs | 1.56 µs | 45.4 µs | 1.0× |
| dot product (10M) | 1.37 ms | 1.06 ms | 3.61 ms | 0.77× |
| min, max and sum (10M) | 1.40 ms | 2.92 ms | 5.97 ms | 2.1× |
| variance of each of 1M rows of 1–20, summed | 15.4 ms | 64.5 ms | 43.9 ms | 4.2× |
| sparse matrix (CSR, 1M rows of 1–20) times a vector, summed | 13.7 ms | 37.1 ms | 43.7 ms | 2.7× |
| exponential moving average (`fold`, 10M) | 11.4 ms | 215 ms (a Python loop) | none | 19× |
| elements until the running sum passes 50,000 (10M) | 0.056 ms | 5.69 ms | 15.4 ms | 101× |

What each shows:

- **filter, map, sum**: NumPy and Arrow make an array for each step (the mask, the kept
  elements, each arithmetic result); the loop makes none, and reads the input once.
- **On 1,000 elements** the loop's cost of a run (finding the compiled program for the
  pipeline's shape, binding its values) is about NumPy's for its four calls; Arrow's calls
  cost more.
- **The dot product**: NumPy's is BLAS (`np.dot`, Accelerate), one pass at the memory's
  speed; the loop's is within a third of it. Arrow multiplies into a new array, then sums it.
- **Min, max and sum**: NumPy reads the array three times (`min`, `max`, `sum`); the loop is
  one `reduce` of a triple. (With `Float.lt` and `Float.gt`, IEEE comparisons as NumPy's;
  `Universal.<` is a total order of Floats, NaNs and the two zeros in places of their own,
  and takes about twice as long here.)
- **Ragged rows**: each row's mean, subtracted from its elements, the squares summed: NumPy
  with `bincount` over the rows' numbers (a pass for the sums, an array of the means for each
  element, another for the deviations, another `bincount`), Arrow with a group-by. The loop is
  two loops over each row, nested in the loop over the rows, with nothing in between.
- **Sparse matrix times a vector**: NumPy gathers `v[cols]`, multiplies into a new array and
  sums by row (`bincount`); Arrow takes, multiplies and groups. The loop reads each nonzero
  and its column's element where it adds them up.
- **A `fold` of any function**: `s = 0.99 s + 0.01 x` has no vectorized form in NumPy (SciPy's
  `lfilter` would be one, for this recurrence only) or in Arrow; the loop compiles the
  function and runs it at the speed of its chain of multiplies and adds.
- **A loop that stops**: NumPy and Arrow compute the whole running sum and then search it;
  the loop stops at the slot where the sum passes (1% of the way in).

The last row is new with this record: a `takeThrough` of a loop with a last slot now says
where it cuts (a `Cut`, in `IR/Producer.hs`), so a loop of only what it keeps leaves there
(`IR/Rewrite.hs`'s `leaves`), and a `reduce` whose order can't be seen (a wrapping sum of
words) may leave too. It took 7.3 ms before, a pass over the whole array.
