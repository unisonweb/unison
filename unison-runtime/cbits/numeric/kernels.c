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

#if defined(__FAST_MATH__)
#error "the numeric kernels must not be built with fast math: their results would depend on the compiler"
#endif

#if defined(__clang__)
#pragma clang fp contract(off)
#elif defined(__GNUC__)
#pragma GCC optimize("fp-contract=off")
#endif
#pragma STDC FP_CONTRACT OFF

#include <stddef.h>
#include <stdint.h>
#include <string.h>

typedef double v8 __attribute__((vector_size(64))); // 8 lanes of double

// the first element of an array's data
static inline const double *f64s(const uint8_t *arr, int64_t off) {
  return (const double *)(arr + 8) + off;
}

static inline double *f64sw(uint8_t *arr, int64_t off) {
  return (double *)(arr + 8) + off;
}

// Load and store 8 doubles at any address.
static inline v8 ld(const double *p) {
  v8 v;
  memcpy(&v, p, 64);
  return v;
}

static inline void st(double *p, v8 v) { memcpy(p, &v, 64); }

static inline v8 bc(double c) { return (v8){c, c, c, c, c, c, c, c}; }

// ---------------------------------------------------------------------------
// reduce z Float.+: numeric.md, "The order of reduce"

// Trees over 1, 2, 4, ... consecutive vectors, added lane by lane: tree(2k,
// i) = tree(k, i) + tree(k, i + 8k). Each is the sum of its two halves, so
// only one partial sum per level is live.
static inline v8 tree1(const double *p) { return ld(p); }
static inline v8 tree2(const double *p) { return tree1(p) + tree1(p + 8); }
static inline v8 tree4(const double *p) { return tree2(p) + tree2(p + 16); }
static inline v8 tree8(const double *p) { return tree4(p) + tree4(p + 32); }
static inline v8 tree16(const double *p) { return tree8(p) + tree8(p + 64); }

// The 8 lanes of one vector in the fixed tree.
static inline double red8(v8 v) {
  return ((v[0] + v[4]) + (v[2] + v[6])) + ((v[1] + v[5]) + (v[3] + v[7]));
}

double unison_numeric_reduce_add_f64(const uint8_t *arr, int64_t off, int64_t n, double z) {
  const double *x = f64s(arr, off);
  v8 a = bc(z);
  int64_t i = 0;

  // full rounds: 16 vectors (128 elements) each
  for (; i + 128 <= n; i += 128) a += tree16(x + i);

  // step down: at most one round each of 8, 4, 2 and 1 vectors
  if (i + 64 <= n) { a += tree8(x + i); i += 64; }
  if (i + 32 <= n) { a += tree4(x + i); i += 32; }
  if (i + 16 <= n) { a += tree2(x + i); i += 16; }
  if (i + 8 <= n) { a += tree1(x + i); i += 8; }

  // the lanes, then the last 0 to 7 elements in order
  double s = red8(a);
  for (; i < n; i++) s += x[i];
  return s;
}

// ---------------------------------------------------------------------------
// scan z Float.+: numeric.md, "The order of scan"
//
// The kernel adds -0.0 in the lanes a step leaves unchanged, which is
// exact, and adds c on the right, which gives the same bits since addition
// is commutative. A block is loaded whole before it is stored, so dst may
// be exactly src.

void unison_numeric_scan_add_f64(uint8_t *darr, int64_t doff, const uint8_t *sarr, int64_t soff, int64_t n, double z) {
  const double *x = f64s(sarr, soff);
  double *o = f64sw(darr, doff);
  const v8 nz = bc(-0.0);
  double c = z; // the running value
  int64_t i = 0;
  for (; i + 8 <= n; i += 8) {
    v8 p = ld(x + i);
    // lanes 1, 3, 5, 7 add their left neighbour
    p += __builtin_shufflevector(p, nz, 8, 0, 8, 2, 8, 4, 8, 6);
    // lanes 2, 3 add lane 1; lanes 6, 7 add lane 5
    p += __builtin_shufflevector(p, nz, 8, 8, 1, 1, 8, 8, 5, 5);
    // lanes 4 to 7 add lane 3
    p += __builtin_shufflevector(p, nz, 8, 8, 8, 8, 3, 3, 3, 3);
    v8 out = p + bc(c);
    st(o + i, out);
    c = out[7];
  }
  for (; i < n; i++) {
    c += x[i];
    o[i] = c;
  }
}

// ---------------------------------------------------------------------------
// Elementwise operations: dst[dOff + i] = op(a[aOff + i], b[bOff + i]), or
// with a scalar k in place of one operand. Each is the scalar builtin's
// operation, lane by lane, so any vectorization gives its bits. dst may be
// exactly an input (each element is read before it is written).
//
// The operations, by the builtin they stand for:
//   f64: Float.+ - * / and Float.min, Float.max, which are Haskell's
//        (min x y = if x <= y then x else y), not fmin or the hardware's
//   u64: Nat.+ Int.+, Nat.- Nat.sub Int.- (wrapping), Nat.* Int.*,
//        Nat.drop (saturating), Nat.and/or/xor, Int.and/or/xor

#define F64_OPS(X) \
  X(add_f64, x + y) \
  X(sub_f64, x - y) \
  X(mul_f64, x * y) \
  X(div_f64, x / y) \
  X(min_f64, (x <= y) ? x : y) \
  X(max_f64, (x <= y) ? y : x)

#define U64_OPS(X) \
  X(add_u64, x + y) \
  X(sub_u64, x - y) \
  X(mul_u64, x * y) \
  X(drop_u64, (y >= x) ? 0 : x - y) \
  X(and_u64, x & y) \
  X(or_u64, x | y) \
  X(xor_u64, x ^ y)

static inline uint64_t *u64sw(uint8_t *arr, int64_t off) { return (uint64_t *)(arr + 8) + off; }
static inline const uint64_t *u64s(const uint8_t *arr, int64_t off) { return (const uint64_t *)(arr + 8) + off; }

#define ZIP_F64(name, expr) \
  void unison_numeric_zip_##name(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, \
                                 const uint8_t *b, int64_t boff, int64_t n) { \
    double *o = f64sw(d, doff); const double *xs = f64s(a, aoff); const double *ys = f64s(b, boff); \
    for (int64_t i = 0; i < n; i++) { double x = xs[i], y = ys[i]; o[i] = (expr); } \
  } \
  /* op(k, a[i]): the scalar is the first operand */ \
  void unison_numeric_kmap_##name(uint8_t *d, int64_t doff, double y0, const uint8_t *a, int64_t aoff, \
                                  int64_t n) { \
    double *o = f64sw(d, doff); const double *xs = f64s(a, aoff); \
    for (int64_t i = 0; i < n; i++) { double x = y0, y = xs[i]; o[i] = (expr); } \
  }

#define ZIP_U64(name, expr) \
  void unison_numeric_zip_##name(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, \
                                 const uint8_t *b, int64_t boff, int64_t n) { \
    uint64_t *o = u64sw(d, doff); const uint64_t *xs = u64s(a, aoff); const uint64_t *ys = u64s(b, boff); \
    for (int64_t i = 0; i < n; i++) { uint64_t x = xs[i], y = ys[i]; o[i] = (expr); } \
  } \
  void unison_numeric_kmap_##name(uint8_t *d, int64_t doff, uint64_t y0, const uint8_t *a, int64_t aoff, \
                                  int64_t n) { \
    uint64_t *o = u64sw(d, doff); const uint64_t *xs = u64s(a, aoff); \
    for (int64_t i = 0; i < n; i++) { uint64_t x = y0, y = xs[i]; o[i] = (expr); } \
  }

F64_OPS(ZIP_F64)
U64_OPS(ZIP_U64)

// Unary maps: Float.sqrt (IEEE sqrt, correctly rounded everywhere),
// Int.toFloat and Nat.toFloat (round to nearest, ties to even).
#include <math.h>

void unison_numeric_map_sqrt_f64(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n) {
  double *o = f64sw(d, doff); const double *xs = f64s(a, aoff);
  for (int64_t i = 0; i < n; i++) o[i] = sqrt(xs[i]);
}

void unison_numeric_map_i2f(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n) {
  double *o = f64sw(d, doff); const uint64_t *xs = u64s(a, aoff);
  for (int64_t i = 0; i < n; i++) o[i] = (double)(int64_t)xs[i];
}

void unison_numeric_map_n2f(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n) {
  double *o = f64sw(d, doff); const uint64_t *xs = u64s(a, aoff);
  for (int64_t i = 0; i < n; i++) o[i] = (double)xs[i];
}

// ---------------------------------------------------------------------------
// More unary maps, each computing what the scalar builtin computes
// (Unison.Runtime.Machine.Primops). Elements are words; the expression
// takes the word w and gives the result's word.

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

#define MAP1_OPS(X) \
  X(trunc_f2i, (uint64_t)d2i(asd(w))) \
  X(round_f2i, (uint64_t)d2i(rint(asd(w)))) \
  X(ceil_f2i, ceil_d2i(asd(w))) \
  X(floor_f2i, floor_d2i(asd(w))) \
  X(abs_f64, asw(fabs(asd(w)))) \
  X(exp_f64, asw(exp(asd(w)))) \
  X(log_f64, asw(log(asd(w)))) \
  X(sin_f64, asw(sin(asd(w)))) \
  X(cos_f64, asw(cos(asd(w)))) \
  X(tan_f64, asw(tan(asd(w)))) \
  X(asin_f64, asw(asin(asd(w)))) \
  X(acos_f64, asw(acos(asd(w)))) \
  X(atan_f64, asw(atan(asd(w)))) \
  X(sinh_f64, asw(sinh(asd(w)))) \
  X(cosh_f64, asw(cosh(asd(w)))) \
  X(tanh_f64, asw(tanh(asd(w)))) \
  X(asinh_f64, asw(asinh(asd(w)))) \
  X(acosh_f64, asw(acosh(asd(w)))) \
  X(atanh_f64, asw(atanh(asd(w)))) \
  X(neg_i64, 0 - w) \
  X(sgn_i64, sgn_i64(w)) \
  X(inc_u64, w + 1) \
  X(compl_u64, ~w) \
  X(trunc0_i64, (int64_t)w < 0 ? 0 : w) \
  X(pop_u64, (uint64_t)__builtin_popcountll(w)) \
  X(clz_u64, w == 0 ? 64 : (uint64_t)__builtin_clzll(w)) \
  X(ctz_u64, w == 0 ? 64 : (uint64_t)__builtin_ctzll(w))

#define MAP1_KERNEL(name, expr) \
  void unison_numeric_map_##name(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n) { \
    uint64_t *o = u64sw(d, doff); const uint64_t *xs = u64s(a, aoff); \
    for (int64_t i = 0; i < n; i++) { uint64_t w = xs[i]; o[i] = (expr); } \
  }

MAP1_OPS(MAP1_KERNEL)

// The conversions that keep the bits (Nat.toInt, the representations):
// a copy; dst may overlap src.
void unison_numeric_map_copy(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n) {
  memmove(u64sw(d, doff), u64s(a, aoff), sizeof(uint64_t) * (size_t)n);
}

// isEven and isOdd into Bits
void unison_numeric_map_even_bits(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n);
void unison_numeric_map_odd_bits(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n);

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

// Float.pow (C's pow, which the scalar builtin calls) and Float.logBase
// (log y / log x, as Haskell's logBase).
ZIP_F64(pow_f64, pow(x, y))
ZIP_F64(logbase_f64, log(y) / log(x))

// reduce and scan of the integer operations that are associative and
// commutative: any order gives the generic loop's result. (reduce combines z
// once per lane, eight times; scan once per output.)
uint64_t unison_numeric_sum_u64(const uint8_t *arr, int64_t off, int64_t n) {
  const uint64_t *x = u64s(arr, off);
  uint64_t s = 0;
  for (int64_t i = 0; i < n; i++) s += x[i];
  return s;
}

uint64_t unison_numeric_product_u64(const uint8_t *arr, int64_t off, int64_t n) {
  const uint64_t *x = u64s(arr, off);
  uint64_t s = 1;
  for (int64_t i = 0; i < n; i++) s *= x[i];
  return s;
}

void unison_numeric_scan_add_u64(uint8_t *darr, int64_t doff, const uint8_t *sarr, int64_t soff, int64_t n, uint64_t z) {
  const uint64_t *x = u64s(sarr, soff);
  uint64_t *o = u64sw(darr, doff);
  uint64_t c = z;
  for (int64_t i = 0; i < n; i++) { c += x[i]; o[i] = c; }
}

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

#include <stdlib.h>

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

// ---------------------------------------------------------------------------
// reduce z f for any recognized f, in the tree order of numeric.md exactly
// (so also for an f that is not associative, such as Float.min with NaN):
// eight lanes, rounds of tree(16), a step-down, the lanes in a fixed tree,
// then the last elements in order. tree(1, p) is the 8 elements at p;
// tree(2k, p) = f(tree(k, p), tree(k, p + 8k)).

#define TREE_REDUCE(name, T, OP) \
  static void tree_##name(const T *p, int64_t k, T out[8]) { \
    if (k == 1) { for (int j = 0; j < 8; j++) out[j] = p[j]; return; } \
    T l[8], r[8]; \
    tree_##name(p, k / 2, l); \
    tree_##name(p + 4 * k, k / 2, r); \
    for (int j = 0; j < 8; j++) { T x = l[j], y = r[j]; out[j] = (OP); } \
  } \
  static inline T op_##name(T x, T y) { return (OP); } \
  T unison_numeric_reduce_##name(const uint8_t *arr, int64_t off, int64_t n, T z) { \
    const T *xs = (const T *)(arr + 8) + off; \
    T a[8], t[8]; \
    for (int j = 0; j < 8; j++) a[j] = z; \
    int64_t i = 0; \
    for (; i + 128 <= n; i += 128) { \
      tree_##name(xs + i, 16, t); \
      for (int j = 0; j < 8; j++) a[j] = op_##name(a[j], t[j]); \
    } \
    for (int64_t k = 8; k >= 1; k /= 2) \
      if (i + 8 * k <= n) { \
        tree_##name(xs + i, k, t); \
        for (int j = 0; j < 8; j++) a[j] = op_##name(a[j], t[j]); \
        i += 8 * k; \
      } \
    T s = op_##name(op_##name(op_##name(a[0], a[4]), op_##name(a[2], a[6])), \
                    op_##name(op_##name(a[1], a[5]), op_##name(a[3], a[7]))); \
    for (; i < n; i++) s = op_##name(s, xs[i]); \
    return s; \
  }

TREE_REDUCE(min_f64, double, (x <= y) ? x : y)
TREE_REDUCE(max_f64, double, (x <= y) ? y : x)
TREE_REDUCE(add_u64, uint64_t, x + y)
TREE_REDUCE(mul_u64, uint64_t, x * y)
TREE_REDUCE(and_u64, uint64_t, x & y)
TREE_REDUCE(or_u64, uint64_t, x | y)
TREE_REDUCE(xor_u64, uint64_t, x ^ y)

// ---------------------------------------------------------------------------
// Comparisons into a Bits array: dst bit dOff + i = cmp(a[i], b[i]), or
// cmp(k, a[i]) with a scalar first operand. Float comparisons are IEEE (a
// comparison with NaN is false, except !=), as the scalar builtins.

static inline void put_bit(uint64_t *words, int64_t pos, int b) {
  uint64_t m = 1ull << (pos & 63);
  if (b) words[pos >> 6] |= m; else words[pos >> 6] &= ~m;
}

#define CMP_OPS(X) \
  X(lt_f64, double, x < y) X(gt_f64, double, x > y) X(le_f64, double, x <= y) \
  X(ge_f64, double, x >= y) X(eq_f64, double, x == y) X(ne_f64, double, x != y) \
  X(lt_u64, uint64_t, x < y) X(gt_u64, uint64_t, x > y) X(le_u64, uint64_t, x <= y) \
  X(ge_u64, uint64_t, x >= y) X(eq_u64, uint64_t, x == y) \
  X(lt_i64, int64_t, x < y) X(gt_i64, int64_t, x > y) X(le_i64, int64_t, x <= y) \
  X(ge_i64, int64_t, x >= y)

#define CMP_KERNELS(name, T, expr) \
  void unison_numeric_cmp_##name(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, \
                                 const uint8_t *b, int64_t boff, int64_t n) { \
    uint64_t *o = (uint64_t *)(d + 8); const T *xs = (const T *)(a + 8) + aoff; \
    const T *ys = (const T *)(b + 8) + boff; \
    for (int64_t i = 0; i < n; i++) { T x = xs[i], y = ys[i]; put_bit(o, doff + i, (expr)); } \
  } \
  void unison_numeric_kcmp_##name(uint8_t *d, int64_t doff, T y0, const uint8_t *a, int64_t aoff, \
                                  int64_t n) { \
    uint64_t *o = (uint64_t *)(d + 8); const T *xs = (const T *)(a + 8) + aoff; \
    for (int64_t i = 0; i < n; i++) { T x = y0, y = xs[i]; put_bit(o, doff + i, (expr)); } \
  } \
  /* filter (cmp k): the elements x with cmp(k, x), in order; the count. dst may be exactly src. */ \
  int64_t unison_numeric_kfilter_##name(uint8_t *d, int64_t doff, T y0, const uint8_t *a, int64_t aoff, \
                                        int64_t n) { \
    T *o = (T *)(d + 8) + doff; const T *xs = (const T *)(a + 8) + aoff; \
    int64_t c = 0; \
    for (int64_t i = 0; i < n; i++) { T x = y0, y = xs[i]; if (expr) o[c++] = y; } \
    return c; \
  }

CMP_OPS(CMP_KERNELS)

void unison_numeric_map_even_bits(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n) {
  uint64_t *o = (uint64_t *)(d + 8); const uint64_t *xs = u64s(a, aoff);
  for (int64_t i = 0; i < n; i++) put_bit(o, doff + i, !(xs[i] & 1));
}

void unison_numeric_map_odd_bits(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n) {
  uint64_t *o = (uint64_t *)(d + 8); const uint64_t *xs = u64s(a, aoff);
  for (int64_t i = 0; i < n; i++) put_bit(o, doff + i, (int)(xs[i] & 1));
}

// zipWith3 Float.mulAdd: a * b + c with one rounding (C99 fma, which the
// scalar builtin calls too).
void unison_numeric_zip3_muladd_f64(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, const uint8_t *b,
                                    int64_t boff, const uint8_t *c, int64_t coff, int64_t n) {
  double *o = f64sw(d, doff); const double *xs = f64s(a, aoff), *ys = f64s(b, boff), *zs = f64s(c, coff);
  for (int64_t i = 0; i < n; i++) o[i] = fma(xs[i], ys[i], zs[i]);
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

// zipWith3 Float.mulAdd with the first operand a scalar: k * b + c (the
// step of convolve (acc k x -> Float.mulAdd k x acc) is k * x + acc)
void unison_numeric_kzip3_muladd_f64(uint8_t *d, int64_t doff, double k, const uint8_t *b, int64_t boff,
                                     const uint8_t *c, int64_t coff, int64_t n) {
  double *o = f64sw(d, doff); const double *ys = f64s(b, boff), *zs = f64s(c, coff);
  for (int64_t i = 0; i < n; i++) o[i] = fma(k, ys[i], zs[i]);
}
