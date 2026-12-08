# Against NumPy

Loops beside the same computations in NumPy 2.5.5 (on Accelerate), on an Apple M6, at
1,000,000 elements, with `UNISON_JIT=on`. Nanoseconds per element. This run predates the
loop IR: the loops were then compiled by an earlier engine, so the Unison column is a
record of that day, not of the current code.

| Computation | Unison | NumPy |
| --- | --- | --- |
| `a * b + c` | 0.25 | 0.35 |
| an `if` on each element | 0.12 | 0.52 |
| a filtered sum | 0.09 | 0.71 |
| a greatest and a sum, as two runs | 0.14 | 0.17 |
| a cumulative sum | 0.20 | 0.55 |
| a sliding mean of 5, written as a convolution | 0.34 | 0.49 |
| a sliding mean of 5, written as a `reduce` and a divide (NumPy: `np.convolve`) | 0.63 | 0.49 |
| row norms | 0.12 | 0.15 |
| a histogram | 1.06 | 1.22 |
| a dot product (NumPy: `np.dot`) | 0.08 | 0.02 |

What it showed:

- **A fused loop is ahead wherever NumPy makes an intermediate array:** the arithmetic of
  several arrays, the conditional, the filtered sum.
- **`np.dot` is four times faster.** It is Accelerate's, which fuses the multiply and the
  add; a `reduce (+)` of a `zipWith (*)` may not, because every result here is the same
  bits on every machine.
- **A matrix product by `reduce`** was 12 to 26 times behind `a @ b`.
  `MutablePrimitiveArray.Floats.matrixMultiply` calls the machine's BLAS for that.
