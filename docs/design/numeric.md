# Numeric arrays

> **The higher-order operations here are loops now** (2026-12-01). `map`, `zipWith`,
> `zipWith3`, `filter`, `filter.indices`, `foldLeft`, `reduce`, `scan`, `convolve` and
> `scatterWith` were builtins of `MutablePrimitiveArray` as this document describes them;
> they are deleted, and each is a few lines over `Loop` ([numeric-loops.md](numeric-loops.md),
> and `unison-src/transcripts/idempotent/numeric-arrays.md` for the definitions). What
> this document says of their results still holds of the loops: `reduce`'s and `scan`'s
> orders, the same bits on every target. The arrays themselves, and the sorts, searches,
> gathers and `compress`, are builtins as described.

Packed arrays of `Float`, `Int`, `Nat` and `Boolean`, with a few higher-order operations
that take ordinary pure Unison functions. There is no builtin per operation: the runtime
recognizes common functions, such as `Float.+` or `x -> x * 2.0`, and runs a vector kernel in
place of the closure calls. Either way the result is the same bits.

## Goals

- **Speed:** a recognized operation runs at the limit of the hardware's vector units on
  arrays that fit in cache.
- **One result everywhere:** an operation returns the same bits on every target, whether or
  not its function is recognized. Where float additions are reordered, the order is part of
  the operation's definition.
- **Except the bits of a NaN.** Whether a result is a NaN is the same everywhere; its sign
  and payload are not. A NaN the hardware creates (`inf + -inf`) is `7ff8000000000000` on
  arm64 and `fff8000000000000` on x86, and which payload survives an add of two NaNs also
  differs. Nothing canonicalizes.
- **Except `Floats.matrixMultiply`,** which hands the product to the machine's BLAS library
  when it has one ([Matrix product](#matrix-product)): the last bits of its result are the
  library's.
- **Multiply-add is fused only where the user asks for it.** `Float.mulAdd a b c` computes
  `a * b + c` with one rounding. It is a new scalar builtin,
  `Float.mulAdd : Float -> Float -> Float -> Float`, the same bits on every target (in
  software on x86 without FMA). Elsewhere `a * b + c` is a multiply and an add, each
  rounded.
- **Parallelism from SIMD lanes only.** No threads.

## Types and basic operations

```unison
builtin type MutablePrimitiveArray g a     -- written MPA below
builtin type PrimitiveArray a              -- immutable

-- create: zero-filled (false for Bits). The constructor fixes the region, IO or a Scope,
-- as IO.arrayOf and Scope.arrayOf do: a constructor free in g would let the caller tie the
-- array to any ability, or to none.
MPA.Floats.IO.new    : Nat ->{IO} MPA {IO} Float
MPA.Floats.Scope.new : Nat ->{Scope s} MPA (Scope s) Float
MPA.Ints.IO.new      : Nat ->{IO} MPA {IO} Int          -- and Ints.Scope.new
MPA.Nats.IO.new      : Nat ->{IO} MPA {IO} Nat          -- and Nats.Scope.new
MPA.Bits.IO.new      : Nat ->{IO} MPA {IO} Boolean      -- and Bits.Scope.new; one bit per element

MPA.size   : MPA g a -> Nat
MPA.read   : MPA g a -> Nat ->{g, Exception} a
MPA.write  : MPA g a -> Nat -> a ->{g, Exception} ()
MPA.copyTo : MPA g a -> Nat -> MPA g a -> Nat -> Nat ->{g, Exception} ()
             -- dst dstOff src srcOff len
MPA.fill   : MPA g a -> Nat -> Nat -> a ->{g, Exception} ()
             -- dst dstOff len value
MPA.freeze       : MPA g a ->{g} PrimitiveArray a      -- copies
MPA.unsafeFreeze : MPA g a ->{g} PrimitiveArray a      -- shares
MPA.IO.thaw          : PrimitiveArray a ->{IO} MPA {IO} a              -- copies
MPA.Scope.thaw       : PrimitiveArray a ->{Scope s} MPA (Scope s) a    -- copies
MPA.IO.unsafeThaw    : PrimitiveArray a ->{IO} MPA {IO} a              -- shares
MPA.Scope.unsafeThaw : PrimitiveArray a ->{Scope s} MPA (Scope s) a    -- shares

-- how many bits are true in mask[mOff], ..., mask[mOff + len - 1]
MPA.Bits.count : MPA g Boolean -> Nat -> Nat ->{g, Exception} Nat
                 -- mask mOff len

-- an array's words as another kind (a copy: the kind is in the header)
PrimitiveArray.Floats.toRepresentation   : PrimitiveArray Float -> PrimitiveArray Nat
PrimitiveArray.Floats.fromRepresentation : PrimitiveArray Nat -> PrimitiveArray Float
PrimitiveArray.Ints.toRepresentation     : PrimitiveArray Int -> PrimitiveArray Nat
PrimitiveArray.Ints.fromRepresentation   : PrimitiveArray Nat -> PrimitiveArray Int

-- 8 bytes to a Nat, most significant first (be) or last (le); the length a multiple of 8
PrimitiveArray.Nats.fromBytes64be : Bytes ->{Exception} PrimitiveArray Nat
PrimitiveArray.Nats.fromBytes64le : Bytes ->{Exception} PrimitiveArray Nat
Bytes.fromNats64be                : PrimitiveArray Nat -> Bytes
Bytes.fromNats64le                : PrimitiveArray Nat -> Bytes
```

- **Only the four constructors create an array,** so the element type is always a primitive.
- **`g` is the scope,** as for `MutableArray`: `IO` or a `Scope`.
- **The operations read and write `MPA` only.** `PrimitiveArray` is for passing results
  around; `unsafeThaw` reads one without a copy.
- **`freeze` and `thaw` copy; `unsafeFreeze` and `unsafeThaw` share.** Nothing checks the
  unsafe ones: writing to an array after `unsafeFreeze`, or to the result of `unsafeThaw`,
  changes the immutable array.
- **Every array argument comes with an offset,** and one length covers them all. The
  destination comes first, as in `copyTo`.
- **Bounds are checked before anything is written.** An out-of-range slice raises and leaves
  the destination untouched.
- **Overlap:** a destination is either exactly one of the input ranges (in place) or
  disjoint from all of them. A partial overlap raises. `copyTo` allows any overlap, as
  `memmove` does.
- **A `Bits` offset counts bits.** A slice that does not start on a word boundary costs
  shifts.
- **`Bits.count`** is a population count over packed words, for sizing the result of
  `filter` or `compress`.

## Higher-order operations

These are superseded by [loops](numeric-loops.md), which fuse across operations, and are to
be removed ([loops-plan.md](numerics/loops-plan.md), L7). The orders of `reduce` and `scan`
below stay: loops use them.

```unison
-- dst[dOff + i] = f src[sOff + i]
MPA.map : (a -> b) -> MPA g b -> Nat -> MPA g a -> Nat -> Nat ->{g, Exception} ()
          -- f dst dOff src sOff len

-- dst[dOff + i] = f a[aOff + i] b[bOff + i]
MPA.zipWith : (a -> b -> c) -> MPA g c -> Nat -> MPA g a -> Nat -> MPA g b -> Nat -> Nat
              ->{g, Exception} ()

-- dst[dOff + i] = f a[aOff + i] b[bOff + i] c[cOff + i]
MPA.zipWith3 : (a -> b -> c -> d) -> MPA g d -> Nat -> MPA g a -> Nat -> MPA g b -> Nat
               -> MPA g c -> Nat -> Nat ->{g, Exception} ()

-- the elements that pass, in order; returns how many were written
MPA.filter : (a -> Boolean) -> MPA g a -> Nat -> MPA g a -> Nat -> Nat ->{g, Exception} Nat

-- left to right
MPA.foldLeft : b -> (b -> a -> b) -> MPA g a -> Nat -> Nat ->{g, Exception} b

-- in the tree order defined below
MPA.reduce : a -> (a -> a -> a) -> MPA g a -> Nat -> Nat ->{g, Exception} a

-- inclusive: dst[dOff + i] combines z and src[sOff], ..., src[sOff + i], in the order below
MPA.scan : a -> (a -> a -> a) -> MPA g a -> Nat -> MPA g a -> Nat -> Nat ->{g, Exception} ()
           -- z f dst dOff src sOff len

-- dst[dOff + i] = step (... (step (step z k[kOff] x[xOff + i]) k[kOff + 1] x[xOff + i + 1]) ...)
--                      k[kOff + kLen - 1] x[xOff + i + kLen - 1],  for i < len
MPA.convolve : (b -> k -> a -> b) -> b -> MPA g b -> Nat -> MPA g k -> Nat -> Nat
               -> MPA g a -> Nat -> Nat ->{g, Exception} ()
               -- step z dst dOff kernel kOff kLen x xOff len
```

- **`map`, `zipWith` and `zipWith3`:** each output is one call of `f`, so every evaluation
  order gives the same bits.
- **Comparisons and select** are `zipWith Float.lt` into a `Bits` array and
  `zipWith3 (m x y -> if m then x else y)`.
- **`filter`** needs room for `len` elements at the destination.
- **`reduce`** is defined [below](#the-order-of-reduce). `z` should be an identity for `f`,
  since it enters once per lane; any other `z` gives a defined result with `z` in it several
  times. `reduce -0.0 Float.+` is the float sum.
- **`scan`** is defined [below](#the-order-of-scan). It never reorders: every call of `f`
  joins two neighbouring runs, the earlier on the left, so for an associative `f` it equals
  the left scan, and `z` enters each output once. `scan -0.0 Float.+` is the float prefix
  sum. It may work exactly in place.
- **`convolve`** adds each output's terms in kernel order through the user's step. It reads
  `len + kLen - 1` input elements and has no boundary mode: pad the input for one.
  `convolve (acc k x -> Float.mulAdd k x acc) 0.0` rounds once per term;
  `convolve (acc k x -> acc + k * x) 0.0` rounds the product and the add separately.
- **If `f` fails** (`bug`, a `Nat` divided by zero), the destination may be partly written.

## Compress, gather and scatter

```unison
-- the elements of src whose mask bit is true, in order; returns how many were written
MPA.compress : MPA g a -> Nat -> MPA g Boolean -> Nat -> MPA g a -> Nat -> Nat
               ->{g, Exception} Nat
               -- dst dOff mask mOff src sOff len

-- dst[dOff + i] = src[sOff + index[iOff + i]],  for i < len; every index < sLen
MPA.gather : MPA g a -> Nat -> MPA g a -> Nat -> Nat -> MPA g Nat -> Nat -> Nat
             ->{g, Exception} ()
             -- dst dOff src sOff sLen index iOff len

-- dst[dOff + i] = if j < sLen then src[sOff + j] else d,  where j = index[iOff + i]
MPA.gatherOr : a -> MPA g a -> Nat -> MPA g a -> Nat -> Nat -> MPA g Nat -> Nat -> Nat
               ->{g, Exception} ()
               -- d dst dOff src sOff sLen index iOff len

-- for i = 0, 1, ..., len - 1 in order, with j = index[iOff + i] and every j < dLen:
--   dst[dOff + j] = f dst[dOff + j] src[sOff + i]
MPA.scatterWith : (a -> b -> a) -> MPA g a -> Nat -> Nat -> MPA g b -> Nat
                  -> MPA g Nat -> Nat -> Nat ->{g, Exception} ()
                  -- f dst dOff dLen src sOff index iOff len
```

- **`compress` selects by a separate mask;** `filter` tests each element itself, and is
  `map p` into `Bits` followed by `compress`, in one pass. The destination needs room for
  `len` elements; `Bits.count` on the mask gives the exact size first. AVX-512's
  `vcompresspd` takes 8 mask bits, the packed `Bits` layout, as its selector; SVE has
  `compact`; NEON looks up a shuffle per mask byte in a table.
- **Plain scatter is `scatterWith (_ x -> x)`,** which is recognized. `scatterWith Float.+`
  and `scatterWith Nat.+` are scatter-add: histograms and sums by group.
- **Indices are relative to a slice.** A gather's source and a scatter's destination take an
  offset and a length, and every index must be less than that length.
- **An index out of range raises before anything is written,** in `gather` and
  `scatterWith`. The check is one vectorized pass over the indices, small next to the random
  accesses.
- **`gatherOr` writes `d` for an index out of range** and never raises on one: a lookup
  table with a fallback, a sentinel for "no match", padding past the edges of an input. It
  needs no bounds pass, and on AVX-512 and SVE it is one masked gather. Clamping is
  userland: `map (Nat.min (n - 1))` over the indices.
- **Duplicate indices in a scatter apply in index order.** With plain scatter the later
  element wins; with `scatterWith` the updates to each element combine left to right.
  Updates to different elements are independent, so a vector kernel only keeps the order
  per element: AVX-512's conflict detection (`vpconflict`) does that, and its scatter writes
  overlapping lanes from lowest to highest. The bits are the serial loop's. NEON has no
  conflict detection, so there `scatterWith` is scalar.
- **Overlap.** `compress` and `filter` may work exactly in place, since the k-th element
  written comes from position k or later; the mask is disjoint from the destination. The
  destination of `gather` and `gatherOr` is disjoint from the source; it may be exactly the
  index range, since each output reads its own index first. A scatter's destination is
  disjoint from its source and its indices. Any other overlap raises.
- **`Bits` works on either side.** Scattering into a `Bits` array updates packed words, one
  read-modify-write per index, in index order.
- **Indices are 64-bit `Nat`s.** AVX2, AVX-512 and SVE gather with 64-bit indices; NEON
  uses scalar loads. Where the hardware gather is slow (Intel parts with the Gather Data
  Sampling mitigation), the kernel uses scalar loads. The bits are the same either way.
- **Recognized `scatterWith` functions** are the numeric builtins of the shape
  `a -> b -> a`. A lambda runs the generic loop: two updates to the same element must apply
  in order, which [passes](#compiling-lambdas) over blocks would not keep.

## Sorting and indices

For each element type, written for `Floats`; `Ints`, `Nats` and `Bits` have the same:

```unison
-- stable sort, ascending or descending; may be exactly in place
MPA.Floats.sort            : MPA g Float -> Nat -> MPA g Float -> Nat -> Nat ->{g, Exception} ()
MPA.Floats.sort.descending : MPA g Float -> Nat -> MPA g Float -> Nat -> Nat ->{g, Exception} ()
                             -- dst dOff src sOff len

-- dst[dOff + r] = the index, relative to sOff, of the element of rank r
MPA.Floats.sort.indices            : MPA g Nat -> Nat -> MPA g Float -> Nat -> Nat
                                     ->{g, Exception} ()
MPA.Floats.sort.descending.indices : MPA g Nat -> Nat -> MPA g Float -> Nat -> Nat
                                     ->{g, Exception} ()
                                     -- dst dOff src sOff len

-- the index, relative to sOff, of the first element of rank 0; raises when len is 0
MPA.Floats.min.index : MPA g Float -> Nat -> Nat ->{g, Exception} Nat
MPA.Floats.max.index : MPA g Float -> Nat -> Nat ->{g, Exception} Nat
                       -- src sOff len

-- dst[dOff + i] = the insertion position of queries[qOff + i] in sorted[sOff ...],
-- by the search defined below
MPA.Floats.search.indices : MPA g Nat -> Nat -> MPA g Float -> Nat -> Nat -> MPA g Float
                            -> Nat -> Nat ->{g, Exception} ()
                            -- dst dOff sorted sOff sLen queries qOff len

-- the first k entries of sort.indices and of sort.descending.indices; raises if k > len
MPA.Floats.smallest.indices : Nat -> MPA g Nat -> Nat -> MPA g Float -> Nat -> Nat
                              ->{g, Exception} ()
MPA.Floats.largest.indices  : Nat -> MPA g Nat -> Nat -> MPA g Float -> Nat -> Nat
                              ->{g, Exception} ()
                              -- k dst dOff src sOff len
```

And for every type:

```unison
-- the positions of the true bits, relative to mOff, in order; returns how many were written
MPA.Bits.indices : MPA g Nat -> Nat -> MPA g Boolean -> Nat -> Nat ->{g, Exception} Nat
                   -- dst dOff mask mOff len

-- the positions, relative to sOff, of the elements that pass, in order; returns how many
MPA.filter.indices : (a -> Boolean) -> MPA g Nat -> Nat -> MPA g a -> Nat -> Nat
                     ->{g, Exception} Nat
                     -- p dst dOff src sOff len

-- dst[dOff + i] = start + i * step, wrapping
MPA.Nats.range : MPA g Nat -> Nat -> Nat -> Nat -> Nat ->{g, Exception} ()
                 -- dst dOff start step len
```

- **Stable:** equal elements keep their index order, ascending and descending alike.
  Descending is not the reverse of ascending, which would reverse equal elements.
- **`sort.indices` composes with `gather`:** gathering `src` through it gives `sort`'s result.
  Because the sort is stable, a sort by several keys is a sort by the last key, then a sort of
  the next key gathered through those indices, the index arrays composed with `gather`.
- **The float order** is the same on every target:
  - `-0.0` sorts before `+0.0`;
  - every NaN is equal to every other and greater than `+inf`, so NaNs come last ascending
    and first descending, in their original order. The sign of a NaN differs between
    targets, so the IEEE total order, which sorts by it, would put NaNs in different places.
- **`min.index` and `max.index`** follow the same order: `min.index` is the first index of
  the ascending sort, `max.index` the first of the descending sort. `max.index` of an array
  with a NaN is the first NaN's index.
- **`search.indices`** is this binary search, in the sort's order, for each query `q`: `lo`
  starts at 0 and `n` at `sLen`; while `n > 0`, with `h = n / 2`, if
  `sorted[sOff + lo + h] < q` then `lo = lo + h + 1` and `n = n - h - 1`, else `n = h`; the
  result is `lo`. On sorted input that is the first position whose element is not less than
  `q`; on any input it is defined by those steps. It vectorizes across queries. With
  `scatterWith Nat.+` it counts a histogram over any bin edges.
- **`smallest.indices k` and `largest.indices k`** return exactly the first `k` entries of
  the corresponding sort's indices, ties included, by a selection in linear time plus a sort
  of the `k`.
- **`Bits`:** `sort` counts and fills; `sort.indices` is a stable partition, the false
  positions then the true ones. `min.index` is the first false, `max.index` the first true.
- **`Bits.indices` and `filter.indices`** need room for `len` indices; `Bits.count` gives the
  exact number for a mask.
- **`Nats.range`** builds the indices of strided access, and the inverse of a permutation
  `perm`: scattering `range 0 1` through `perm` gives `inv[perm[i]] = i`, which turns
  `sort.indices` into ranks.
- **Implementation:** a radix sort over keys that map each type onto ordered integers (for
  floats, the sign bit flipped, every NaN mapped to one key). It is stable, linear, and the
  same on every target.

## Matrix product

```unison
-- c = a . b: a is m by k, b is k by n, c is m by n, each row-major from its offset
MPA.Floats.matrixMultiply : MPA g Float -> Nat -> MPA g Float -> Nat -> MPA g Float -> Nat
                            -> Nat -> Nat -> Nat ->{g, Exception} ()
                            -- c cOff a aOff b bOff m k n
```

- **By a BLAS library when there is one.** The runtime links none. On the first product it
  looks for one and loads it (`cbits/numeric/matmul.c`): Accelerate on macOS; OpenBLAS, MKL
  or BLIS elsewhere, by their usual file names. `UNISON_BLAS` names a library to load
  instead (a path), or is `off`. The product is the library's `cblas_dgemm`, on as many
  cores as the library uses.
- **Otherwise a loop,** in one order on every machine: each output is
  `Float.mulAdd a[i, t] b[t, j] acc` from `0.0`, `t` ascending. That is the fold a program
  can write with `Loop` (`Loop.fold 0.0` by `Float.mulAdd` over a row and a column), and
  the same bits.
- **So the result is not the same bits everywhere,** which no other operation here allows:
  a library sums each output in an order of its own, and that order can change with the
  library's version, the CPU and the number of cores. A program that needs the same bits
  everywhere writes the fold. This is why the operation is not a `Loop`: a product a
  library computes has nothing to fuse with.
- **Checks:** each matrix lies inside its array (a size that overflows a word is out of
  bounds), and `c` is disjoint from `a` and from `b`; `a` and `b` may be the same. A
  dimension of 0 is allowed: with `k` 0, `c` is zeros.
- **Speed** (an M6, ns a multiply-add; 2026-12-02): with Accelerate 0.010 at n = 64, 0.004
  at 200 and 0.003 from 500 to 2,000, which is what numpy's `a @ b` gets from the same
  library; the loop 0.05 to 0.08, about the `Loop` fold's 0.07. At n = 8 a call is about
  250 ns either way.
- **Not done:** the call does not let other threads' garbage collections run while it
  works (an unsafe foreign call; the arrays are not pinned), which a product of 2,000 by
  2,000 without a library holds for half a second. Only `Floats`. No transposes, scaling
  or accumulation into `c` (`dgemm`'s other arguments).

## Recognized functions

- **Specialized code returns the bits of the generic loop,** so recognizing a function is
  visible only in time. For `map`, `zipWith`, `zipWith3`, `filter` and `convolve` that holds
  for any vectorization. For the folds it is why there are two:
  - `foldLeft 0.0 Float.+` adds left to right, so even when recognized it runs at the
    serial add's speed (about 0.94 ns per element on an M1, against 0.05 for `reduce`).
  - `reduce` defines its order as a tree for every `f`, so its recognized kernel and its
    generic loop agree.
- **No automatic multiply-add.** A recognized `x y z -> x * y + z` is a multiply and an add,
  each rounded.
- **Purity is in the types,** so reordering and vectorizing calls is safe.

What is recognized:

- **Every numeric builtin:** arithmetic, comparisons, min and max, `sqrt`, `abs`, the bit
  operations on `Int` and `Nat`, `Float.mulAdd`, and the conversions between primitive types.
- **A builtin applied to scalars,** such as `Float.* 2.0`: the scalars go into every lane.
- **A lambda whose body uses only those builtins,** its arguments, literals and captured
  scalars, such as `x y -> Nat.toFloat x * y + c`. It runs as a sequence of passes, one per
  step of its body; see [Compiling lambdas](#compiling-lambdas).
- **For `reduce` and `scan`:** builtins only, since `f` combines inside the tree and cannot
  be split into passes: `Float.+`, `Float.min`, `Float.max`, and integer `+`, `*`, `min`, `max`,
  `and`, `or`, `xor`.
- **For `filter`:** a recognized comparison, and a recognized lambda that returns `Boolean`.
- **For `convolve`:** a step whose body is a recognized lambda, such as
  `acc k x -> Float.mulAdd k x acc`.
- **Anything else** runs the generic loop, one closure call per element.

Conversions in recognized code compute what the scalar builtins compute, which is not what
every vector instruction does:

- **`Float.truncate`** saturates: values beyond the range of `Int` give its minimum or
  maximum, and NaN gives 0. That is arm64's conversion (`fcvtzs`) and LLVM's saturating
  `fptosi.sat`, which the JIT uses; x86's `cvttpd2qq` gives the minimum for NaN and for every
  value out of range, so x86 kernels fix those lanes.
- **`Float.round`** is round half to even (`rint`), then the saturating conversion.
- **`Float.ceiling` and `Float.floor`** are the saturating truncation, then plus or minus one,
  wrapping, when the remainder `x - n` has the right sign (GHC's `ceilingDoubleInt` and
  `floorDoubleInt`). Out of range that differs from a saturating `ceil`: `Float.ceiling 1e300`
  is the minimum `Int`.
- **`Int.toFloat` and `Nat.toFloat`** round to nearest, ties to even.
- **`Int.truncate0`** gives 0 for a negative `Int`; **`Nat.toInt`** keeps the bits, so a
  `Nat` of 2^63 or more becomes negative.

Seeing what was recognized uses the existing tools:

- **A call site that passes a known function** is rewritten in the intermediate code, so
  `ir.optimized` in ucm shows the kernel call in place of the closure.
- **A closure built at run time** is recognized when the operation is called, from its code
  and captured values. `runtime.ir f` prints that code, so it shows whether `f` is within
  the recognized forms. `specialize` can turn a generic function into one that is, for
  example by fixing an operator argument: `runtime.ir (specialize g Float.+)`.

## Compiling lambdas

A recognized lambda runs as a series of passes over blocks, each pass a builtin's kernel.
Nothing is fused.

- **The body is already in A-normal form:** a sequence of lets, each a builtin applied to
  variables and literals, ending in a variable. Each let becomes one pass, in order. A let
  whose operands are all scalars (literals, captured values, earlier scalar lets) is computed
  once before the passes; a let with an array operand is a pass.
- **The base case is a recognized builtin.** A pass is that builtin's kernel, chosen by its
  operands: array and array, array and scalar, or scalar and array. Lambda arguments are the
  input slices; scalars go into every lane.
- **All or nothing.** If any let calls something unrecognized, captures something that is not
  a scalar, or branches, the whole lambda runs the generic loop.
- **Blocks.** The operation runs the passes on one block of 1,024 to 2,048 elements, then the
  next, so the intermediates stay in the first-level cache. Beyond the cache that runs at
  the speed of one fused loop; in cache it is about 1.3 to 1.7 times slower.
- **Scratch buffers are allocated by liveness.** A temporary's buffer is free after its last
  use. A pass writes in place into an operand buffer that dies at that pass, since every
  elementwise kernel allows its output to be exactly one of its inputs; otherwise into a free
  buffer. The last pass writes straight into the destination. The number of buffers is the
  most temporaries live at once, often one.
- **The same bits.** Each element goes through the same builtins, in the same order, as one
  call of the lambda would, so passes return the generic loop's bits.
- **Failure:** a pass that fails (a `Nat` divided by zero) raises with earlier blocks, and
  earlier passes of this block, already written.
- **The plan is made once per lambda,** keyed by its code, and cached; a call binds the
  captured scalars and runs it.
- **With the other operations:**
  - `map`, `zipWith`, `zipWith3`: the passes write the destination.
  - `filter`: the passes produce a block of `Bits`, which `compress` applies.
  - `convolve`: for each tap, the step's passes over the block, with `acc` the output block,
    `k` the tap's scalar and `x` the input shifted by the tap.

For `x y -> Nat.toFloat x * y + c`:

```
t1 = Nat.toFloat x      s0  = toFloat(x)         -- scratch buffer s0
t2 = t1 Float.* y       s0  = s0 * y             -- in place: t1 dies here
t3 = t2 Float.+ c       dst = s0 + c             -- c in every lane
```

## The order of `reduce`

### Terms

- **Lane:** one element's position inside a vector.
- **Vector:** 8 lanes. For `Float` that is 512 bits, which the compiler maps onto the
  target's registers: four on NEON, two on AVX2, one on AVX-512. Lane `j` of a vector loaded
  at index `i` is element `i + j`.
- **`f` on vectors** applies `f` lane by lane.

### Definition

`tree(k, i)` is a vector, for `k` a power of two:

- `tree(1, i)` is the vector at index `i`.
- `tree(2k, i)` is `f(tree(k, i), tree(k, i + 8k))`.

`reduce z f` over `n` elements:

1. An accumulator vector `a` starts with `z` in every lane, and `i` starts at 0.
2. **Rounds.** While at least 128 elements remain: `a = f(a, tree(16, i))`, and `i` advances
   by 128.
3. **Step down.** For `k` = 8, 4, 2, 1 in that order: if at least `8k` elements remain,
   `a = f(a, tree(k, i))`, and `i` advances by `8k`.
4. **Lanes.** `s = f(f(f(a0, a4), f(a2, a6)), f(f(a1, a5), f(a3, a7)))`.
5. **Last elements.** The remaining 0 to 7 elements are combined into `s` one at a time, in
   order: `s = f(s, x[i])`.

Consequences:

- An array of fewer than 8 elements gets the plain left fold from `z`, after `z` has been
  combined with itself in step 4.
- Lane `j` only ever holds elements whose index is `j` mod 8, so this reorders the elements
  as well as regrouping them. That is exact for float addition, which is commutative, and
  differs from a left fold for an `f` that is not.
- With `Float.+` and `-0.0`, which is its identity (`x + -0.0` is `x` for every `x`), the sum
  of the empty array is `-0.0`.

### Reference kernel: `reduce -0.0 Float.+`

Checked against a scalar implementation of the definition for every length from 0 to 3,000;
the arm64, AVX2 and SSE2 builds return identical bits.

```c
#include <stddef.h>
#include <string.h>

typedef double v8 __attribute__((vector_size(64)));   // 8 lanes of double

#define NZ (-0.0)
#define Z  (v8){NZ, NZ, NZ, NZ, NZ, NZ, NZ, NZ}

// Load 8 doubles from any address.
static inline v8 ld(const double *p) {
  v8 v;
  memcpy(&v, p, 64);
  return v;
}

// Trees over 1, 2, 4, ... consecutive vectors, added lane by lane.
// Each is the sum of its two halves, so only one partial sum per level is live.
static inline v8 tree1(const double *p)  { return ld(p); }
static inline v8 tree2(const double *p)  { return tree1(p)  + tree1(p + 8); }
static inline v8 tree4(const double *p)  { return tree2(p)  + tree2(p + 16); }
static inline v8 tree8(const double *p)  { return tree4(p)  + tree4(p + 32); }
static inline v8 tree16(const double *p) { return tree8(p)  + tree8(p + 64); }

// Add the 8 lanes of one vector in a fixed tree.
static inline double red8(v8 v) {
  return ((v[0] + v[4]) + (v[2] + v[6])) + ((v[1] + v[5]) + (v[3] + v[7]));
}

double sum(const double *x, size_t n) {
  v8 a = Z;
  size_t i = 0;

  // Full rounds: 16 vectors (128 elements) each.
  for (; i + 128 <= n; i += 128) a += tree16(x + i);

  // Step down: at most one round each of 8, 4, 2 and 1 vectors.
  if (i + 64  <= n) { a += tree8(x + i);  i += 64;  }
  if (i + 32  <= n) { a += tree4(x + i);  i += 32;  }
  if (i + 16  <= n) { a += tree2(x + i);  i += 16;  }
  if (i + 8   <= n) { a += tree1(x + i);  i += 8;   }

  // Combine the lanes, then add the last 0-7 elements in order.
  double s = red8(a);
  for (; i < n; i++) s += x[i];
  return s;
}
```

Build: `clang -O3 -mcpu=native -ffp-contract=off`. The vector type is a Clang and GCC
extension. Contraction stays off because the compiler is free to fuse a multiply and an add
or not; the source calls `fma` explicitly where the definition asks for it.

The shape:

- **One accumulator, a tree per round.** Only the combine into `a` links one round to the
  next, so the CPU overlaps rounds.
- **Depth-first trees.** Written as nested halves, a tree keeps one partial result per level
  live, so the registers needed grow with log2 of the round size.
- **16 vectors per round.** A round has to take at least as long as the accumulator's add
  (3 to 4 cycles); 16 covers the M1 and AVX-512 machines with a factor of two to spare.
- **Step-down tail.** Without it, up to 127 leftover elements would be combined one at a
  time.

On an M1 this runs at 0.052 ns per element in cache, 6 doubles per cycle, which is the load
limit.

## The order of `scan`

The scan of each block of 8, then a running value across blocks: Conal Elliott's scan over a
composition of shapes. `f(l, r)` always has the earlier run on the left.

1. **Blocks of 8.** Within a block `p`, a top-down tree in three steps, each on the values
   the previous step left:
   - lanes 1, 3, 5, 7: `p[j] = f(p[j - 1], p[j])`;
   - lanes 2, 3: `p[j] = f(p[1], p[j])`; lanes 6, 7: `p[j] = f(p[5], p[j])`;
   - lanes 4 to 7: `p[j] = f(p[3], p[j])`.

   The other lanes are unchanged in each step. Lane 7 is then the block's total.
2. **Running value.** `c` starts at `z`. A block's output lane `j` is `f(c, p[j])`; then `c`
   becomes output lane 7.
3. **Last elements.** The remaining 0 to 7 elements continue serially: `c = f(c, x[i])`,
   and the output is `c`.

### Reference kernel: `scan -0.0 Float.+`

Checked against a scalar implementation of the definition; the arm64, AVX2 and SSE2 builds
return identical bits. The kernel adds `-0.0` in the lanes a step leaves unchanged, which is
exact, and adds `c` on the right, which gives the same bits since addition is commutative.
`__builtin_shufflevector(p, z, ...)` picks lanes: 0 to 7 from `p`, 8 from `z`.

```c
#include <stddef.h>
#include <string.h>

typedef double v8 __attribute__((vector_size(64)));   // 8 lanes of double
#define NZ (-0.0)

static inline v8   ld(const double *p)  { v8 v; memcpy(&v, p, 64); return v; }
static inline void st(double *p, v8 v)  { memcpy(p, &v, 64); }
static inline v8   bc(double c)         { return (v8){c, c, c, c, c, c, c, c}; }

void prefix_sum(const double *x, double *o, size_t n) {
  const v8 z = bc(NZ);
  double c = NZ;                       // running total of earlier blocks
  size_t i = 0;
  for (; i + 8 <= n; i += 8) {
    v8 p = ld(x + i);
    // lanes 1, 3, 5, 7 add their left neighbour
    p += __builtin_shufflevector(p, z, 8, 0, 8, 2, 8, 4, 8, 6);
    // lanes 2-3 add lane 1; lanes 6-7 add lane 5
    p += __builtin_shufflevector(p, z, 8, 8, 1, 1, 8, 8, 5, 5);
    // lanes 4-7 add lane 3
    p += __builtin_shufflevector(p, z, 8, 8, 8, 8, 3, 3, 3, 3);
    st(o + i, p + bc(c));
    c += p[7];                         // lane 7 is the block's total
  }
  for (; i < n; i++) { c += x[i]; o[i] = c; }
}
```

- **A block is loaded whole before it is stored,** so the kernel works in place.
- **The running value is one combine per block,** so no implementation beats one block per
  add latency: 0.375 cycles per element on the M1, 0.5 on x86. The shuffles are the limit
  today, about 1.5 times above that: 0.217 ns per element in cache on the M1, against 0.94
  for the plain loop.
