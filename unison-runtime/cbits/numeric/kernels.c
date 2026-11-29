// Vector kernels for the operations on packed numeric arrays
// (docs/design/numeric.md, docs/design/numerics/plan.md).
//
// Every kernel returns the bits of the operation's definition, the generic
// loop in Unison.Runtime.Builtin.Numeric, on every target. Two things make
// that hold:
//
// - Each lane of the 8-lane vector type is one IEEE operation, the same
//   one the scalar builtin does. The compiler may map the type onto any
//   registers (four on NEON, two on AVX2, one on AVX-512) but may not
//   change the operations.
// - The compiler must not contract a multiply and an add into a fused
//   multiply-add, nor reorder anything: contraction is off below, for
//   clang and for gcc, and fast math is refused.
//
// Arrays are passed as the address of their byte array (the header word,
// then the data, Unison.Runtime.PrimArray) and an offset in elements.
//
// The kernels that vectorize are in vector.inc. On x86-64 they are compiled
// three times, for AVX-512, for AVX2 with FMA and for the baseline (SSE2),
// and each exported name dispatches on the CPU, found once
// (unison_numeric_level); UNISON_NUMERIC_ISA=base, avx2 or avx512 caps the
// choice, for testing every copy on one machine. The copies return the same
// bits, so the choice is visible only in time. On arm64 the baseline (NEON)
// is the only copy.

#if defined(__FAST_MATH__)
#error "the numeric kernels must not be built with fast math: their results would depend on the compiler"
#endif

#if defined(__clang__)
#pragma clang fp contract(off)
#elif defined(__GNUC__)
#pragma GCC optimize("fp-contract=off")
#else
#pragma STDC FP_CONTRACT OFF
#endif

#include <math.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

typedef double v8 __attribute__((vector_size(64))); // 8 lanes of double

// shuffle two v8 by 8 indices into their concatenation (0 to 15): clang's
// builtin, which gcc has only from version 12, else gcc's
#if defined(__clang__) || (defined(__GNUC__) && __GNUC__ >= 12)
#define SHUF8(a, b, i0, i1, i2, i3, i4, i5, i6, i7) __builtin_shufflevector(a, b, i0, i1, i2, i3, i4, i5, i6, i7)
#else
typedef int64_t v8i __attribute__((vector_size(64)));
#define SHUF8(a, b, i0, i1, i2, i3, i4, i5, i6, i7) __builtin_shuffle(a, b, (v8i){i0, i1, i2, i3, i4, i5, i6, i7})
#endif

// ---------------------------------------------------------------------------
// Scalar helpers, shared by every copy (inlined into each).

// the first element of an array's data
static inline const double *f64s(const uint8_t *arr, int64_t off) { return (const double *)(arr + 8) + off; }
static inline double *f64sw(uint8_t *arr, int64_t off) { return (double *)(arr + 8) + off; }
static inline const uint64_t *u64s(const uint8_t *arr, int64_t off) { return (const uint64_t *)(arr + 8) + off; }
static inline uint64_t *u64sw(uint8_t *arr, int64_t off) { return (uint64_t *)(arr + 8) + off; }

static inline double asd(uint64_t w) { double d; memcpy(&d, &w, 8); return d; }
static inline uint64_t asw(double d) { uint64_t w; memcpy(&w, &d, 8); return w; }

// Float to Int as the scalar builtins (numeric.md, "Recognized functions"):
// truncate saturates, NaN gives 0, on every target (as LLVM's fptosi.sat in
// the JIT); round is rint then that; ceiling and floor are the truncation,
// then plus or minus one, wrapping, when the remainder x - n has that sign.
static inline int64_t d2i(double x) {
  if (x != x) return 0;
  if (x >= 0x1p63) return INT64_MAX;
  if (x < -0x1p63) return INT64_MIN;
  return (int64_t)x;
}

static inline uint64_t ceil_d2i(double x) {
  int64_t n = d2i(x);
  return x - (double)n > 0 ? (uint64_t)n + 1 : (uint64_t)n;
}

static inline uint64_t floor_d2i(double x) {
  int64_t n = d2i(x);
  return x - (double)n < 0 ? (uint64_t)n - 1 : (uint64_t)n;
}

static inline uint64_t sgn_i64(uint64_t w) {
  int64_t v = (int64_t)w;
  return v > 0 ? 1 : v < 0 ? UINT64_MAX : 0;
}

// bit pos of a Bits array's words
static inline void put_bit(uint64_t *words, int64_t pos, int b) {
  uint64_t m = 1ull << (pos & 63);
  if (b) words[pos >> 6] |= m; else words[pos >> 6] &= ~m;
}

// ---------------------------------------------------------------------------
// The vectorizing kernels, once per instruction set (see vector.inc).

#define VCAT_(a, b) a##b
#define VCAT(a, b) VCAT_(a, b)

#if defined(__x86_64__) && (defined(__clang__) || defined(__GNUC__)) && !defined(UNISON_NUMERIC_NO_DISPATCH)
#define UNISON_NUMERIC_DISPATCH 1
#endif

#if defined(UNISON_NUMERIC_DISPATCH)

// 0: the baseline, 1: AVX2 and FMA, 2: AVX-512 (F, DQ, VL, BW). The CPU's
// level, capped by UNISON_NUMERIC_ISA. Found once; a race only finds the
// same answer twice.
static int unison_numeric_level_value = -1;

int unison_numeric_level(void) {
  int l = unison_numeric_level_value;
  if (l >= 0) return l;
  __builtin_cpu_init();
  if (__builtin_cpu_supports("avx512f") && __builtin_cpu_supports("avx512dq") &&
      __builtin_cpu_supports("avx512vl") && __builtin_cpu_supports("avx512bw"))
    l = 2;
  else if (__builtin_cpu_supports("avx2") && __builtin_cpu_supports("fma"))
    l = 1;
  else
    l = 0;
  const char *cap = getenv("UNISON_NUMERIC_ISA");
  if (cap) {
    int c = strcmp(cap, "base") == 0 ? 0 : strcmp(cap, "avx2") == 0 ? 1 : 2;
    if (c < l) l = c;
  }
  unison_numeric_level_value = l;
  return l;
}

// a copy: the names suffixed, the functions compiled for the set
#define VFN(ret, name, params, args) VATTR ret VCAT(name, VARIANT) params
#define VFNV(name, params, args) VATTR void VCAT(name, VARIANT) params
#define VS(name) VCAT(name, VARIANT)

#define VARIANT _avx512
#define VATTR __attribute__((target("avx512f,avx512dq,avx512vl,avx512bw,avx2,fma")))
#include "vector.inc"
#undef VARIANT
#undef VATTR

#define VARIANT _avx2
#define VATTR __attribute__((target("avx2,fma")))
#include "vector.inc"
#undef VARIANT
#undef VATTR

#define VARIANT _base
#define VATTR
#include "vector.inc"
#undef VARIANT
#undef VATTR
#undef VFN
#undef VFNV
#undef VS

// The dispatchers: each exported name calls the CPU's copy. The body that
// follows each declaration in vector.inc becomes an unused function.
#define VFN(ret, name, params, args) \
  ret name params { \
    switch (unison_numeric_level()) { \
    case 2: return VCAT(name, _avx512) args; \
    case 1: return VCAT(name, _avx2) args; \
    default: return VCAT(name, _base) args; \
    } \
  } \
  __attribute__((unused)) static ret VCAT(name, _unused) params
#define VFNV(name, params, args) \
  void name params { \
    switch (unison_numeric_level()) { \
    case 2: VCAT(name, _avx512) args; return; \
    case 1: VCAT(name, _avx2) args; return; \
    default: VCAT(name, _base) args; return; \
    } \
  } \
  __attribute__((unused)) static void VCAT(name, _unused) params
#define VS(name) VCAT(name, _unused)
#define VATTR __attribute__((unused))
#include "vector.inc"
#undef VFN
#undef VFNV
#undef VS
#undef VATTR

#else

#define VFN(ret, name, params, args) ret name params
#define VFNV(name, params, args) void name params
#define VS(name) name
#define VATTR
#include "vector.inc"
#undef VFN
#undef VFNV
#undef VS
#undef VATTR

#endif

// ---------------------------------------------------------------------------
// Unary maps through libm (each element one call of the function the
// scalar builtin calls, so no vectorization), the conversions that keep the
// bits, and isEven and isOdd into Bits.

#define MAP1_LIBM_OPS(X) \
  X(exp_f64, exp) X(log_f64, log) X(sin_f64, sin) X(cos_f64, cos) X(tan_f64, tan) \
  X(asin_f64, asin) X(acos_f64, acos) X(atan_f64, atan) X(sinh_f64, sinh) X(cosh_f64, cosh) \
  X(tanh_f64, tanh) X(asinh_f64, asinh) X(acosh_f64, acosh) X(atanh_f64, atanh)

#define MAP1_LIBM_KERNEL(name, fn) \
  void unison_numeric_map_##name(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n) { \
    double *o = f64sw(d, doff); const double *xs = f64s(a, aoff); \
    for (int64_t i = 0; i < n; i++) o[i] = fn(xs[i]); \
  }

MAP1_LIBM_OPS(MAP1_LIBM_KERNEL)

// Boolean.not over Bits: dst bit dOff + i = not src bit aOff + i (the
// result of a compiled lambda's not, in a block of its own).
void unison_numeric_not_bits(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n) {
  uint64_t *o = (uint64_t *)(d + 8); const uint64_t *xs = (const uint64_t *)(a + 8);
  for (int64_t i = 0; i < n; i++) {
    int64_t p = aoff + i;
    put_bit(o, doff + i, !((xs[p >> 6] >> (p & 63)) & 1));
  }
}

// Nat.toInt, the representations: a copy; dst may overlap src.
void unison_numeric_map_copy(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n) {
  memmove(u64sw(d, doff), u64s(a, aoff), sizeof(uint64_t) * (size_t)n);
}

void unison_numeric_map_even_bits(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n) {
  uint64_t *o = (uint64_t *)(d + 8); const uint64_t *xs = u64s(a, aoff);
  for (int64_t i = 0; i < n; i++) put_bit(o, doff + i, !(xs[i] & 1));
}

void unison_numeric_map_odd_bits(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n) {
  uint64_t *o = (uint64_t *)(d + 8); const uint64_t *xs = u64s(a, aoff);
  for (int64_t i = 0; i < n; i++) put_bit(o, doff + i, (int)(xs[i] & 1));
}

// ---------------------------------------------------------------------------
// Binary operations that can fail (division by zero, an Int division that
// overflows, a shift by a Nat of 2^63 or more): the kernel checks every
// operand pair first, and returns 0 without writing anything if any would
// fail, so the generic loop runs and raises at the right element; otherwise
// it writes every result and returns 1. Haskell's div and mod round toward
// negative infinity; mod by -1 is 0; shifts by 64 or more give 0, or the
// sign for Int.shiftRight.

static inline int64_t idiv_floor(int64_t x, int64_t y) {
  int64_t q = x / y;
  return (x % y != 0 && ((x < 0) != (y < 0))) ? q - 1 : q;
}

static inline int64_t imod_floor(int64_t x, int64_t y) {
  if (y == -1) return 0;
  int64_t r = x % y;
  return (r != 0 && ((r < 0) != (y < 0))) ? r + y : r;
}

#define CHK_OPS(X) \
  X(div_u64, y == 0, x / y) \
  X(mod_u64, y == 0, x % y) \
  X(div_i64, y == 0 || (x == (1ull << 63) && y == UINT64_MAX), (uint64_t)idiv_floor((int64_t)x, (int64_t)y)) \
  X(mod_i64, y == 0, (uint64_t)imod_floor((int64_t)x, (int64_t)y)) \
  X(shl_u64, y >> 63, y >= 64 ? 0 : x << y) \
  X(shr_u64, y >> 63, y >= 64 ? 0 : x >> y) \
  X(shr_i64, y >> 63, (uint64_t)((int64_t)x >> (y >= 64 ? 63 : y)))

#define CHK_KERNELS(name, bad, expr) \
  int64_t unison_numeric_zip_##name(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, \
                                    const uint8_t *b, int64_t boff, int64_t n) { \
    uint64_t *o = u64sw(d, doff); const uint64_t *xs = u64s(a, aoff); const uint64_t *ys = u64s(b, boff); \
    int any = 0; \
    for (int64_t i = 0; i < n; i++) { uint64_t x = xs[i], y = ys[i]; (void)x; any |= (bad); } \
    if (any) return 0; \
    for (int64_t i = 0; i < n; i++) { uint64_t x = xs[i], y = ys[i]; o[i] = (expr); } \
    return 1; \
  } \
  int64_t unison_numeric_kmap_##name(uint8_t *d, int64_t doff, uint64_t y0, const uint8_t *a, int64_t aoff, \
                                     int64_t n) { \
    uint64_t *o = u64sw(d, doff); const uint64_t *xs = u64s(a, aoff); \
    int any = 0; \
    for (int64_t i = 0; i < n; i++) { uint64_t x = y0, y = xs[i]; (void)x; any |= (bad); } \
    if (any) return 0; \
    for (int64_t i = 0; i < n; i++) { uint64_t x = y0, y = xs[i]; o[i] = (expr); } \
    return 1; \
  }

CHK_OPS(CHK_KERNELS)

// ---------------------------------------------------------------------------
// Sorting: numeric.md, "Sorting and indices". A stable LSD radix sort over
// 64-bit keys that map each element type onto the doc's order:
//   Floats: -0.0 before +0.0, every NaN equal to every other and after +inf
//           (the sign bit flipped for positive numbers, every bit flipped
//           for negative ones, every NaN the largest key)
//   Ints:   the sign bit flipped;  Nats: the value
// Descending sorts complement the keys, so equal elements still keep their
// index order. Digits are 11 bits, six passes; a pass whose digit is the
// same in every key is skipped.

enum { KIND_FLOATS = 0, KIND_INTS = 1, KIND_NATS = 2 };

static inline uint64_t sort_key(uint64_t w, int64_t kind) {
  switch (kind) {
  case KIND_FLOATS:
    if ((w & 0x7ff0000000000000ull) == 0x7ff0000000000000ull && (w & 0x000fffffffffffffull) != 0)
      return UINT64_MAX;
    return (w >> 63) ? ~w : (w ^ (1ull << 63));
  case KIND_INTS:
    return w ^ (1ull << 63);
  default:
    return w;
  }
}

// The order of src[sOff .. sOff + n - 1]: idx[r] is the index (relative to
// sOff) of the element of rank r. idx has room for n; returns 0, or -1 if
// memory ran out.
static int radix_order(const uint64_t *x, int64_t n, int64_t kind, int64_t desc, uint64_t *idx) {
  // 11-bit digits: six passes over a key, each histogram 16 KB (in L1)
  enum { DIG = 11, RADIX = 1 << DIG, PASSES = (64 + DIG - 1) / DIG };
  if (n == 0) return 0;
  uint64_t *keys = malloc(sizeof(uint64_t) * (size_t)n);
  uint64_t *keys2 = malloc(sizeof(uint64_t) * (size_t)n);
  uint64_t *idx2 = malloc(sizeof(uint64_t) * (size_t)n);
  size_t (*counts)[RADIX] = calloc(PASSES, sizeof *counts);
  if (!keys || !keys2 || !idx2 || !counts) {
    free(keys); free(keys2); free(idx2); free(counts);
    return -1;
  }
  for (int64_t i = 0; i < n; i++) {
    uint64_t k = sort_key(x[i], kind);
    if (desc) k = ~k;
    keys[i] = k;
    idx[i] = (uint64_t)i;
    for (int b = 0; b < PASSES; b++) counts[b][(k >> (DIG * b)) & (RADIX - 1)]++;
  }
  uint64_t *cur = idx, *alt = idx2;
  for (int b = 0; b < PASSES; b++) {
    // skip a digit every key shares
    if (counts[b][(keys[0] >> (DIG * b)) & (RADIX - 1)] == (size_t)n) continue;
    size_t *pos = counts[b], total = 0;
    for (int v = 0; v < RADIX; v++) { size_t c = pos[v]; pos[v] = total; total += c; }
    for (int64_t i = 0; i < n; i++) {
      size_t p = pos[(keys[i] >> (DIG * b)) & (RADIX - 1)]++;
      keys2[p] = keys[i];
      alt[p] = cur[i];
    }
    uint64_t *t = keys; keys = keys2; keys2 = t;
    t = cur; cur = alt; alt = t;
  }
  if (cur != idx) memcpy(idx, cur, sizeof(uint64_t) * (size_t)n);
  free(keys); free(keys2); free(idx2); free(counts);
  return 0;
}

// sort, sort.descending, sort.indices and sort.descending.indices, and the
// first `count` of them (smallest.indices, largest.indices). With indices
// == 0 the output is the elements themselves, their bits unchanged; dst may
// be exactly src. Returns 0, or -1 if memory ran out.
int64_t unison_numeric_sort(uint8_t *darr, int64_t doff, const uint8_t *sarr, int64_t soff, int64_t n,
                            int64_t kind, int64_t desc, int64_t indices, int64_t count) {
  const uint64_t *x = u64s(sarr, soff);
  uint64_t *o = u64sw(darr, doff);
  if (n == 0) return 0;
  uint64_t *idx = malloc(sizeof(uint64_t) * (size_t)n);
  if (!idx || radix_order(x, n, kind, desc, idx) != 0) { free(idx); return -1; }
  if (indices) {
    memcpy(o, idx, sizeof(uint64_t) * (size_t)count);
  } else {
    // the elements are copied first, so dst may be src
    uint64_t *w = malloc(sizeof(uint64_t) * (size_t)n);
    if (!w) { free(idx); return -1; }
    memcpy(w, x, sizeof(uint64_t) * (size_t)n);
    for (int64_t r = 0; r < count; r++) o[r] = w[idx[r]];
    free(w);
  }
  free(idx);
  return 0;
}

// min.index (max == 0) or max.index: the first index of rank 0 in the
// ascending or descending order. n > 0.
int64_t unison_numeric_extreme_index(const uint8_t *sarr, int64_t soff, int64_t n, int64_t kind, int64_t max) {
  const uint64_t *x = u64s(sarr, soff);
  int64_t best = 0;
  uint64_t bk = sort_key(x[0], kind);
  for (int64_t i = 1; i < n; i++) {
    uint64_t k = sort_key(x[i], kind);
    if (max ? k > bk : k < bk) { best = i; bk = k; }
  }
  return best;
}

// search.indices: for each query q, numeric.md's binary search in the
// sort's order. dst may be exactly the queries.
void unison_numeric_search(uint8_t *darr, int64_t doff, const uint8_t *sarr, int64_t soff, int64_t slen,
                           const uint8_t *qarr, int64_t qoff, int64_t n, int64_t kind) {
  const uint64_t *s = u64s(sarr, soff);
  const uint64_t *q = u64s(qarr, qoff);
  uint64_t *o = u64sw(darr, doff);
  for (int64_t i = 0; i < n; i++) {
    uint64_t qk = sort_key(q[i], kind);
    int64_t lo = 0, m = slen;
    while (m > 0) {
      int64_t h = m / 2;
      if (sort_key(s[lo + h], kind) < qk) { lo = lo + h + 1; m = m - h - 1; }
      else m = h;
    }
    o[i] = (uint64_t)lo;
  }
}

// compress for word elements: the elements whose mask bit is set, in
// order; the count. dst may be exactly src; the mask is disjoint from dst.
int64_t unison_numeric_compress(uint8_t *d, int64_t doff, const uint8_t *m, int64_t moff, const uint8_t *s,
                                int64_t soff, int64_t n) {
  uint64_t *o = u64sw(d, doff); const uint64_t *mw = (const uint64_t *)(m + 8); const uint64_t *xs = u64s(s, soff);
  int64_t c = 0;
  for (int64_t i = 0; i < n; i++) {
    int64_t pos = moff + i;
    if ((mw[pos >> 6] >> (pos & 63)) & 1) o[c++] = xs[i];
  }
  return c;
}

// gather and gatherOr for word elements: dst[i] = src[index[i]], or def for
// an index out of [0, sLen) (gather has checked every index first). dst may
// be exactly the index range: each output reads its own index first.
void unison_numeric_gather(uint8_t *d, int64_t doff, const uint8_t *s, int64_t soff, uint64_t slen, uint64_t def,
                           const uint8_t *ix, int64_t ioff, int64_t n) {
  uint64_t *o = u64sw(d, doff); const uint64_t *xs = u64s(s, soff); const uint64_t *js = u64s(ix, ioff);
  for (int64_t i = 0; i < n; i++) { uint64_t j = js[i]; o[i] = j < slen ? xs[j] : def; }
}

// ---------------------------------------------------------------------------
// scatterWith f for a recognized f, and plain scatter (f = _ x -> x): for
// i = 0, 1, ... in order, dst[index[i]] = f dst[index[i]] src[i]. Every
// index has been checked (< dLen), and dst is disjoint from src and the
// indices. In order, so duplicate indices combine left to right.

#define SCATTER_OPS(X) \
  X(set_u64, uint64_t, y) \
  X(add_f64, double, x + y) X(sub_f64, double, x - y) X(mul_f64, double, x * y) \
  X(div_f64, double, x / y) X(min_f64, double, (x <= y) ? x : y) X(max_f64, double, (x <= y) ? y : x) \
  X(add_u64, uint64_t, x + y) X(sub_u64, uint64_t, x - y) X(mul_u64, uint64_t, x * y) \
  X(drop_u64, uint64_t, x > y ? x - y : 0) \
  X(and_u64, uint64_t, x & y) X(or_u64, uint64_t, x | y) X(xor_u64, uint64_t, x ^ y)

#define SCATTER_KERNEL(name, T, expr) \
  void unison_numeric_scatter_##name(uint8_t *d, int64_t doff, const uint8_t *s, int64_t soff, \
                                     const uint8_t *ix, int64_t ioff, int64_t n) { \
    T *o = (T *)(d + 8) + doff; const T *ys = (const T *)(s + 8) + soff; \
    const uint64_t *js = u64s(ix, ioff); \
    for (int64_t i = 0; i < n; i++) { T x = o[js[i]], y = ys[i]; (void)x; o[js[i]] = (expr); } \
  }

SCATTER_OPS(SCATTER_KERNEL)

// The first i with index[i] >= bound, or -1.
int64_t unison_numeric_first_index_at_least(const uint8_t *ix, int64_t ioff, int64_t n, uint64_t bound) {
  const uint64_t *js = u64s(ix, ioff);
  for (int64_t i = 0; i < n; i++)
    if (js[i] >= bound) return i;
  return -1;
}

// fill n words with w (the broadcast operand of a compiled lambda)
void unison_numeric_fill_u64(uint8_t *d, int64_t doff, uint64_t w, int64_t n) {
  uint64_t *o = u64sw(d, doff);
  for (int64_t i = 0; i < n; i++) o[i] = w;
}

