# `append`, and `alignWith` of different lengths split in two

`Loop.append` of two root loops, and `alignWith` of two root loops of different lengths now
stepped as a run where both have slots, then one where only the longer does (`zipP`'s
stepped form), in place of one loop with each side checked at every slot. Optimized build,
Apple M6, `UNISON_JIT=on`, 100,000 elements of Nats; picoseconds per element, as the
harness of `loop-levels-benchmarks.md` measures them (300 ms untimed, then about 20 million
elements).

| Pipeline | ps |
| --- | --- |
| sum of one array of 100,007 | 97 |
| sum of an `append` of 100,000 and 7 | 140 |
| sum of an `append` of 7 and 100,000 | 140 |
| `alignWith`, same lengths, summed | 221 |
| `alignWith`, lengths `n` and `n - 1`, summed | 296 |
| `alignWith`, lengths `n - 1` and `n`, summed | 290 |

What it showed:

- **`alignWith` of different lengths is 1.3 times the same lengths,** from 3.8 times (817 ps,
  measured the same way before the change): its reads are runs again.
- **An `append` is 1.4 times one array of its length:** its run is two pieces, and its step
  carries both sides' state.
- Rows of different lengths under a parent still take the checked form (see
  [scratch.md](../scratch.md)).
