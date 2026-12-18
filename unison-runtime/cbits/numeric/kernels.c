// Vector kernels for the operations on packed numeric arrays
// (unison-runtime/src/Unison/Runtime/PrimitiveArray/README.md).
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
// then the data, Unison.Runtime.PrimitiveArray) and an offset in elements.
//
// The kernels that vectorize are in vector.inc, compiled here once per
// instruction set and once more by the JIT for the host (see below).
// (The build recompiles this file only when its own text changes: after
// a change to vector.inc, remove this file's object.)

#include "common.h"

// ---------------------------------------------------------------------------
// The vectorizing kernels, once per instruction set (see vector.inc), and
// the exported names that pick one.
//
// Each exported kernel first calls the copy the JIT compiled for the host
// CPU, when the JIT has installed one (unison_numeric_jit_install, from
// Unison.Runtime.JIT once LLVM is loaded): jit.c is vector.inc as LLVM IR
// (jit.ll), compiled with the host's features, so it uses whatever the CPU
// has (AVX-512 or AVX10 on x86-64, SVE where LLVM is told the width) with
// no copy here. The copies return the same bits, so which one runs, and
// when the JIT's arrive, shows only in time. Without the JIT, on x86-64,
// the copy is the CPU's: AVX-512, AVX2 with FMA or the baseline, found once
// (unison_numeric_level); UNISON_NUMERIC_ISA=base, avx2 or avx512 caps the
// choice, for testing every copy on one machine. Elsewhere the baseline
// (NEON on arm64) is the only copy.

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

#define VARIANT _avx512
#define VATTR __attribute__((target("avx512f,avx512dq,avx512vl,avx512bw,avx2,fma")))
#define VFN(ret, name, params, args) VATTR static ret VCAT(name, VARIANT) params
#define VFNV(name, params, args) VATTR static void VCAT(name, VARIANT) params
#define VS(name) VCAT(name, VARIANT)
#include "vector.inc"
#undef VARIANT
#undef VATTR

#define VARIANT _avx2
#define VATTR __attribute__((target("avx2,fma")))
#include "vector.inc"
#undef VARIANT
#undef VATTR
#undef VFN
#undef VFNV
#undef VS

#define STATIC_COPY(name, args) \
  (unison_numeric_level() == 2 ? VCAT(name, _avx512) args \
   : unison_numeric_level() == 1 ? VCAT(name, _avx2) args : VCAT(name, _base) args)

#else

#define STATIC_COPY(name, args) VCAT(name, _base) args

#endif

#define VARIANT _base
#define VATTR
#define VFN(ret, name, params, args) static ret VCAT(name, VARIANT) params
#define VFNV(name, params, args) static void VCAT(name, VARIANT) params
#define VS(name) VCAT(name, VARIANT)
#include "vector.inc"
#undef VARIANT
#undef VATTR
#undef VFN
#undef VFNV
#undef VS

// The JIT's copies, by name: each exported kernel's slot, null until
// installed. Each slot registers itself before main (a constructor per
// kernel), so that the list is vector.inc's and needs no upkeep.
typedef struct {
  const char *name;
  void **slot;
} unison_numeric_jit_entry;

static unison_numeric_jit_entry unison_numeric_jit_table[256];
static int unison_numeric_jit_count = 0;
static int unison_numeric_jit_installed_count = 0;

static void unison_numeric_jit_register(const char *name, void **slot) {
  if (unison_numeric_jit_count < (int)(sizeof unison_numeric_jit_table / sizeof unison_numeric_jit_table[0]))
    unison_numeric_jit_table[unison_numeric_jit_count++] = (unison_numeric_jit_entry){name, slot};
}

// Makes the exported kernel `name` call the code at `addr` (the JIT's
// compilation of name_jit, from jit.ll). Returns 0, or -1 for a name that is
// not a kernel. Called before any kernel runs under the JIT's copies or
// while kernels run: the slot is one word, and either copy gives the same bits.
int unison_numeric_jit_install(const char *name, void *addr) {
  for (int i = 0; i < unison_numeric_jit_count; i++)
    if (strcmp(unison_numeric_jit_table[i].name, name) == 0) {
      if (!*unison_numeric_jit_table[i].slot) unison_numeric_jit_installed_count++;
      __atomic_store_n(unison_numeric_jit_table[i].slot, addr, __ATOMIC_RELEASE);
      return 0;
    }
  return -1;
}

// The number of kernels (the exported names of vector.inc), and how many
// have a JIT copy installed.
int unison_numeric_jit_kernels(void) { return unison_numeric_jit_count; }
int unison_numeric_jit_installed(void) { return unison_numeric_jit_installed_count; }

// 1 for the first caller only: the JIT's module of kernels is added once
// per process, whichever runtime starts first.
static int unison_numeric_jit_claimed = 0;
int unison_numeric_jit_claim(void) { return __atomic_exchange_n(&unison_numeric_jit_claimed, 1, __ATOMIC_ACQ_REL) == 0; }

// The exported names: the JIT's copy when there is one, else the static
// copy for the CPU. The body that follows each declaration in vector.inc
// becomes an unused function.
#define VFN(ret, name, params, args) \
  static void *VCAT(name, _slot) = NULL; \
  __attribute__((constructor)) static void VCAT(name, _reg)(void) { \
    unison_numeric_jit_register(#name, &VCAT(name, _slot)); \
  } \
  ret name params { \
    ret(*f) params = (ret(*) params)__atomic_load_n(&VCAT(name, _slot), __ATOMIC_ACQUIRE); \
    if (f) return f args; \
    return STATIC_COPY(name, args); \
  } \
  __attribute__((unused)) static ret VCAT(name, _unused) params
#define VFNV(name, params, args) \
  static void *VCAT(name, _slot) = NULL; \
  __attribute__((constructor)) static void VCAT(name, _reg)(void) { \
    unison_numeric_jit_register(#name, &VCAT(name, _slot)); \
  } \
  void name params { \
    void(*f) params = (void(*) params)__atomic_load_n(&VCAT(name, _slot), __ATOMIC_ACQUIRE); \
    if (f) { f args; return; } \
    STATIC_COPY(name, args); \
  } \
  __attribute__((unused)) static void VCAT(name, _unused) params
#define VS(name) VCAT(name, _unused)
#define VATTR __attribute__((unused))
#include "vector.inc"
#undef VFN
#undef VFNV
#undef VS
#undef VATTR

// ---------------------------------------------------------------------------
// Unary maps through libm (each element one call of the function the
// scalar builtin calls, so no vectorization), the conversions that keep the
// bits, and isEven and isOdd into Bits.


#define MAP1_LIBM_KERNEL(name, fn) \
  void unison_numeric_map_##name(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n) { \
    double *o = f64sw(d, doff); const double *xs = f64s(a, aoff); \
    for (int64_t i = 0; i < n; i++) o[i] = fn(xs[i]); \
  }

MAP1_LIBM_OPS(MAP1_LIBM_KERNEL)

// Boolean.not over Bits: dst bit dOff + i = not src bit aOff + i (the
// result of a compiled lambda's not, in a block of its own).
void unison_numeric_not_bits(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n) {
  uint64_t *o = (uint64_t *)arr_bytes(d); const uint64_t *xs = (const uint64_t *)arr_bytes(a);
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
  uint64_t *o = (uint64_t *)arr_bytes(d); const uint64_t *xs = u64s(a, aoff);
  for (int64_t i = 0; i < n; i++) put_bit(o, doff + i, !(xs[i] & 1));
}

void unison_numeric_map_odd_bits(uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n) {
  uint64_t *o = (uint64_t *)arr_bytes(d); const uint64_t *xs = u64s(a, aoff);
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
// Sorting: the PrimitiveArray README. A stable LSD radix sort over
// 64-bit keys that map each element type onto the doc's order:
//   Floats: -0.0 before +0.0, every NaN equal to every other and after +inf
//           (the sign bit flipped for positive numbers, every bit flipped
//           for negative ones, every NaN the largest key)
//   Ints:   the sign bit flipped;  Nats: the value
// Descending sorts complement the keys, so equal elements still keep their
// index order. Digits are 11 bits, six passes; a pass whose digit is the
// same in every key is skipped. A sort of the elements themselves moves the
// keys alone and turns each back into its element (the key is one-to-one,
// except for a Float NaN: Floats with a NaN are sorted by index, so every
// NaN keeps its bits).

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

// 11-bit digits: six passes over a key, each histogram 16 KB (in L1)
enum { SORT_DIG = 11, SORT_RADIX = 1 << SORT_DIG, SORT_PASSES = (64 + SORT_DIG - 1) / SORT_DIG };

// the element a key (of sort_key, complemented if descending) came from;
// not for a NaN's key
static inline uint64_t sort_unkey(uint64_t k, int64_t kind, int64_t desc) {
  if (desc) k = ~k;
  switch (kind) {
  case KIND_FLOATS:
    return (k >> 63) ? (k ^ (1ull << 63)) : ~k;
  case KIND_INTS:
    return k ^ (1ull << 63);
  default:
    return k;
  }
}

static inline int is_nan_bits(uint64_t w) {
  return (w & 0x7ff0000000000000ull) == 0x7ff0000000000000ull && (w & 0x000fffffffffffffull) != 0;
}

// The first `count` of x[0 .. n - 1] in order, into o (which may be x), by
// their keys alone. Returns 0, or -1 if memory ran out.
static int radix_elements(const uint64_t *x, int64_t n, int64_t kind, int64_t desc, uint64_t *o, int64_t count) {
  enum { DIG = SORT_DIG, RADIX = SORT_RADIX, PASSES = SORT_PASSES };
  uint64_t *keys = malloc(sizeof(uint64_t) * (size_t)n);
  uint64_t *keys2 = malloc(sizeof(uint64_t) * (size_t)n);
  size_t (*counts)[RADIX] = calloc(PASSES, sizeof *counts);
  if (!keys || !keys2 || !counts) {
    free(keys); free(keys2); free(counts);
    return -1;
  }
  // the keys, and the bits where some key differs from the first: a digit
  // with none of them is the same in every key, and needs no pass
  uint64_t first = sort_key(x[0], kind) ^ (desc ? ~0ull : 0), differ = 0;
  for (int64_t i = 0; i < n; i++) {
    uint64_t k = sort_key(x[i], kind) ^ (desc ? ~0ull : 0);
    keys[i] = k;
    differ |= k ^ first;
  }
  int passes[PASSES], np = 0;
  for (int b = 0; b < PASSES; b++)
    if ((differ >> (DIG * b)) & (RADIX - 1)) passes[np++] = b;
  // the histograms of those digits, in one read
  for (int64_t i = 0; i < n; i++) {
    uint64_t k = keys[i];
    for (int j = 0; j < np; j++) counts[j][(k >> (DIG * passes[j])) & (RADIX - 1)]++;
  }
  // the last pass, when all n are wanted, places the elements themselves in o
  // (the keys are a copy, so o may be x)
  int direct = np > 0 && count == n;
  for (int j = 0; j < np; j++) {
    int sh = DIG * passes[j];
    size_t *pos = counts[j], total = 0;
    for (int v = 0; v < RADIX; v++) { size_t c = pos[v]; pos[v] = total; total += c; }
    if (direct && j == np - 1) {
      for (int64_t i = 0; i < n; i++) {
        uint64_t k = keys[i];
        o[pos[(k >> sh) & (RADIX - 1)]++] = sort_unkey(k, kind, desc);
      }
    } else {
      for (int64_t i = 0; i < n; i++) {
        uint64_t k = keys[i];
        keys2[pos[(k >> sh) & (RADIX - 1)]++] = k;
      }
      uint64_t *t = keys; keys = keys2; keys2 = t;
    }
  }
  if (!direct)
    for (int64_t r = 0; r < count; r++) o[r] = sort_unkey(keys[r], kind, desc);
  free(keys); free(keys2); free(counts);
  return 0;
}

// The order of src[sOff .. sOff + n - 1]: idx[r] is the index (relative to
// sOff) of the element of rank r. idx has room for n; returns 0, or -1 if
// memory ran out.
static int radix_order(const uint64_t *x, int64_t n, int64_t kind, int64_t desc, uint64_t *idx) {
  enum { DIG = SORT_DIG, RADIX = SORT_RADIX, PASSES = SORT_PASSES };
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
  if (!indices) {
    int nan = 0;
    if (kind == KIND_FLOATS)
      for (int64_t i = 0; i < n && !nan; i++) nan = is_nan_bits(x[i]);
    if (!nan) return radix_elements(x, n, kind, desc, o, count);
  }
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

// search.indices: for each query q, the PrimitiveArray README's binary search in the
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
  uint64_t *o = u64sw(d, doff); const uint64_t *mw = (const uint64_t *)arr_bytes(m); const uint64_t *xs = u64s(s, soff);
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

// (Each at a fixed place in its cache line: the loop is a few instructions
// that wait on each other through memory, and its speed moved by 40% with
// where the linker happened to put it.)
#define SCATTER_KERNEL(name, T, expr) \
  __attribute__((aligned(64))) void unison_numeric_scatter_##name(uint8_t *d, int64_t doff, const uint8_t *s, int64_t soff, \
                                     const uint8_t *ix, int64_t ioff, int64_t n) { \
    T *o = (T *)arr_bytes(d) + doff; const T *ys = (const T *)arr_bytes(s) + soff; \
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


// ---------------------------------------------------------------------------
// Each kernel's operation, by the kernel's address: the name of its scalar
// function in ops.c (unison_op_<name>), for the JIT's fused loops, which
// get a compiled lambda's plan as kernel addresses
// (Unison.Runtime.PrimitiveArray.Lambda). Null for an address that is no
// elementwise kernel.

typedef struct {
  void *kernel;
  const char *op;
} unison_numeric_op_entry;

#define OP_ZIP(name, ...) {(void *)unison_numeric_zip_##name, #name}, {(void *)unison_numeric_kmap_##name, #name},
#define OP_MAP(name, ...) {(void *)unison_numeric_map_##name, #name},
#define OP_CMP(name, ...) {(void *)unison_numeric_cmp_##name, #name}, {(void *)unison_numeric_kcmp_##name, #name},

static const unison_numeric_op_entry unison_numeric_ops[] = {
    F64_OPS(OP_ZIP) U64_OPS(OP_ZIP) CHK_OPS(OP_ZIP) MAP1_VEC_OPS(OP_MAP) MAP1_LIBM_OPS(OP_MAP) CMP_OPS(OP_CMP)
    {(void *)unison_numeric_zip3_muladd_f64, "fma"},
    {(void *)unison_numeric_kzip3_muladd_f64, "fma"},
    {(void *)unison_numeric_not_bits, "not"},
};

#undef OP_ZIP
#undef OP_MAP
#undef OP_CMP

const char *unison_numeric_op_of(void *kernel) {
  for (size_t i = 0; i < sizeof unison_numeric_ops / sizeof unison_numeric_ops[0]; i++)
    if (unison_numeric_ops[i].kernel == kernel) return unison_numeric_ops[i].op;
  return NULL;
}
