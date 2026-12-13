// The numeric kernels that vectorize (included by kernels.c).
//
// On x86-64 kernels.c includes this file once per instruction set, each
// copy's names suffixed and its functions compiled for that set, and once
// more for the dispatchers, which have the plain names and pick a copy by
// the CPU; elsewhere it is included once, with the plain names. So:
//
// - an exported kernel is declared with VFN(ret, name, (params), (args))
//   or, returning nothing, VFNV(name, (params), (args)), then its body;
// - a helper is VATTR static inline, its name wrapped in VS(...).
//
// Every copy computes the same bits: each lane is the scalar builtin's IEEE
// operation, contraction is off, and the order of every reduction is fixed
// by its definition, not by the width of the vectors.

// ---------------------------------------------------------------------------
// Load and store 8 doubles at any address.

VATTR static inline v8 VS(ld)(const double *p) {
  v8 v;
  memcpy(&v, p, 64);
  return v;
}

VATTR static inline void VS(st)(double *p, v8 v) { memcpy(p, &v, 64); }

VATTR static inline v8 VS(bc)(double c) { return (v8){c, c, c, c, c, c, c, c}; }

// ---------------------------------------------------------------------------
// reduce z Float.+: the Loop README

// Trees over 1, 2, 4, ... consecutive vectors, added lane by lane: tree(2k,
// i) = tree(k, i) + tree(k, i + 8k). Each is the sum of its two halves, so
// only one partial sum per level is live.
VATTR static inline v8 VS(tree1)(const double *p) { return VS(ld)(p); }
VATTR static inline v8 VS(tree2)(const double *p) { return VS(tree1)(p) + VS(tree1)(p + 8); }
VATTR static inline v8 VS(tree4)(const double *p) { return VS(tree2)(p) + VS(tree2)(p + 16); }
VATTR static inline v8 VS(tree8)(const double *p) { return VS(tree4)(p) + VS(tree4)(p + 32); }
VATTR static inline v8 VS(tree16)(const double *p) { return VS(tree8)(p) + VS(tree8)(p + 64); }

// The 8 lanes of one vector in the fixed tree.
VATTR static inline double VS(red8)(v8 v) {
  return ((v[0] + v[4]) + (v[2] + v[6])) + ((v[1] + v[5]) + (v[3] + v[7]));
}

VFN(double, unison_numeric_reduce_add_f64, (const uint8_t *arr, int64_t off, int64_t n, double z), (arr, off, n, z)) {
  const double *x = f64s(arr, off);
  v8 a = VS(bc)(z);
  int64_t i = 0;

  // full rounds: 16 vectors (128 elements) each
  for (; i + 128 <= n; i += 128) a += VS(tree16)(x + i);

  // step down: at most one round each of 8, 4, 2 and 1 vectors
  if (i + 64 <= n) { a += VS(tree8)(x + i); i += 64; }
  if (i + 32 <= n) { a += VS(tree4)(x + i); i += 32; }
  if (i + 16 <= n) { a += VS(tree2)(x + i); i += 16; }
  if (i + 8 <= n) { a += VS(tree1)(x + i); i += 8; }

  // the lanes, then the last 0 to 7 elements in order
  double s = VS(red8)(a);
  for (; i < n; i++) s += x[i];
  return s;
}

// ---------------------------------------------------------------------------
// scan z Float.+: the Loop README
//
// The kernel adds -0.0 in the lanes a step leaves unchanged, which is
// exact, and adds c on the right, which gives the same bits since addition
// is commutative. A block is loaded whole before it is stored, so dst may
// be exactly src.

VFNV(unison_numeric_scan_add_f64, (uint8_t *darr, int64_t doff, const uint8_t *sarr, int64_t soff, int64_t n, double z),
     (darr, doff, sarr, soff, n, z)) {
  const double *x = f64s(sarr, soff);
  double *o = f64sw(darr, doff);
  const v8 nz = VS(bc)(-0.0);
  double c = z; // the running value
  int64_t i = 0;
  for (; i + 8 <= n; i += 8) {
    v8 p = VS(ld)(x + i);
    // lanes 1, 3, 5, 7 add their left neighbour
    p += SHUF8(p, nz, 8, 0, 8, 2, 8, 4, 8, 6);
    // lanes 2, 3 add lane 1; lanes 6, 7 add lane 5
    p += SHUF8(p, nz, 8, 8, 1, 1, 8, 8, 5, 5);
    // lanes 4 to 7 add lane 3
    p += SHUF8(p, nz, 8, 8, 8, 8, 3, 3, 3, 3);
    v8 out = p + VS(bc)(c);
    VS(st)(o + i, out);
    c = out[7];
  }
  // the last elements, fewer than 8: the same tree as far as it goes
  double prev = 0, p1 = 0, p3 = 0, p5 = 0, v = 0;
  for (int64_t j = 0; i + j < n; j++) {
    double e = x[i + j];
    switch (j) {
    case 0: v = e; prev = e; break;
    case 1: v = prev + e; p1 = v; break;
    case 2: v = p1 + e; prev = e; break;
    case 3: v = p1 + (prev + e); p3 = v; break;
    case 4: v = p3 + e; prev = e; break;
    case 5: p5 = prev + e; v = p3 + p5; break;
    default: v = p3 + (p5 + e); break;
    }
    o[i + j] = v + c;
  }
}

// scan z (Nat.+ or Int.+): wrapping addition is associative, so the serial
// scan is every order's result.
VFNV(unison_numeric_scan_add_u64, (uint8_t *darr, int64_t doff, const uint8_t *sarr, int64_t soff, int64_t n, uint64_t z),
     (darr, doff, sarr, soff, n, z)) {
  const uint64_t *x = u64s(sarr, soff);
  uint64_t *o = u64sw(darr, doff);
  uint64_t c = z;
  for (int64_t i = 0; i < n; i++) { c += x[i]; o[i] = c; }
}

// ---------------------------------------------------------------------------
// Elementwise operations: dst[dOff + i] = op(a[aOff + i], b[bOff + i]), or
// op(k, a[aOff + i]) with a scalar first operand (kmap). Each is the scalar
// builtin's operation, lane by lane, so any vectorization gives its bits.
// dst may be exactly an input (each element is read before it is written).
//
// The operations, by the builtin they stand for:
//   f64: Float.+ - * / and Float.min, Float.max, which are Haskell's
//        (min x y = if x <= y then x else y), not fmin or the hardware's;
//        Float.pow (C's pow) and Float.logBase (log y / log x)
//   u64: Nat.+ Int.+, Nat.sub Int.- (wrapping), Nat.* Int.*,
//        Nat.drop (saturating), Nat.and/or/xor, Int.and/or/xor



#define ZIP_F64(name, expr) \
  VFNV(unison_numeric_zip_##name, \
       (uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, const uint8_t *b, int64_t boff, int64_t n), \
       (d, doff, a, aoff, b, boff, n)) { \
    double *o = f64sw(d, doff); const double *xs = f64s(a, aoff); const double *ys = f64s(b, boff); \
    for (int64_t i = 0; i < n; i++) { double x = xs[i], y = ys[i]; o[i] = (expr); } \
  } \
  VFNV(unison_numeric_kmap_##name, (uint8_t *d, int64_t doff, double y0, const uint8_t *a, int64_t aoff, int64_t n), \
       (d, doff, y0, a, aoff, n)) { \
    double *o = f64sw(d, doff); const double *xs = f64s(a, aoff); \
    for (int64_t i = 0; i < n; i++) { double x = y0, y = xs[i]; o[i] = (expr); } \
  }

#define ZIP_U64(name, expr) \
  VFNV(unison_numeric_zip_##name, \
       (uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, const uint8_t *b, int64_t boff, int64_t n), \
       (d, doff, a, aoff, b, boff, n)) { \
    uint64_t *o = u64sw(d, doff); const uint64_t *xs = u64s(a, aoff); const uint64_t *ys = u64s(b, boff); \
    for (int64_t i = 0; i < n; i++) { uint64_t x = xs[i], y = ys[i]; o[i] = (expr); } \
  } \
  VFNV(unison_numeric_kmap_##name, (uint8_t *d, int64_t doff, uint64_t y0, const uint8_t *a, int64_t aoff, int64_t n), \
       (d, doff, y0, a, aoff, n)) { \
    uint64_t *o = u64sw(d, doff); const uint64_t *xs = u64s(a, aoff); \
    for (int64_t i = 0; i < n; i++) { uint64_t x = y0, y = xs[i]; o[i] = (expr); } \
  }

F64_OPS(ZIP_F64)
U64_OPS(ZIP_U64)

#undef ZIP_F64
#undef ZIP_U64

// ---------------------------------------------------------------------------
// Unary maps that vectorize: Float.sqrt (IEEE sqrt, correctly rounded
// everywhere), Int.toFloat and Nat.toFloat (round to nearest, ties to
// even), the float to int conversions, and the integer operations. The
// expression takes the element's word w and gives the result's word.


#define MAP1_KERNEL(name, expr) \
  VFNV(unison_numeric_map_##name, (uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, int64_t n), \
       (d, doff, a, aoff, n)) { \
    uint64_t *o = u64sw(d, doff); const uint64_t *xs = u64s(a, aoff); \
    for (int64_t i = 0; i < n; i++) { uint64_t w = xs[i]; o[i] = (expr); } \
  }

MAP1_VEC_OPS(MAP1_KERNEL)

#undef MAP1_KERNEL

// ---------------------------------------------------------------------------
// reduce z f for any recognized f, in the tree order of the Loop README exactly
// (so also for an f that is not associative, such as Float.min with NaN):
// eight lanes, rounds of tree(16), a step-down, the lanes in a fixed tree,
// then the last elements in order. tree(1, p) is the 8 elements at p;
// tree(2k, p) = f(tree(k, p), tree(k, p + 8k)).

// (A round of 128 is done on eight-lane vectors, straight through its
// tree: VOP is OP on vectors x and y, lane by lane. A choice between the
// two is by the comparison's mask.)
typedef int64_t VS(tr_mask) __attribute__((vector_size(64)));
#define TREE_PICK(VT, c, a, b) ((VT)(((VS(tr_mask))(a) & (VS(tr_mask))(c)) | ((VS(tr_mask))(b) & ~(VS(tr_mask))(c))))

#define TREE_REDUCE(name, T, OP, VOP) \
  typedef T VS(trv_##name) __attribute__((vector_size(64))); \
  VATTR static inline void VS(tree_##name)(const T *p, int64_t k, T out[8]) { \
    /* level by level, neighbouring vectors paired, into a buffer (in \
       place after the first level) */ \
    T buf[64]; \
    const T *cur = p; \
    for (int64_t len = 8 * k; len > 8; len /= 2) { \
      for (int64_t v = 0; v < len / 16; v++) \
        for (int j = 0; j < 8; j++) { T x = cur[16 * v + j], y = cur[16 * v + 8 + j]; buf[8 * v + j] = (OP); } \
      cur = buf; \
    } \
    for (int j = 0; j < 8; j++) out[j] = cur[j]; \
  } \
  VATTR static inline T VS(op_##name)(T x, T y) { return (OP); } \
  VATTR static inline VS(trv_##name) VS(vop_##name)(VS(trv_##name) x, VS(trv_##name) y) { \
    typedef VS(trv_##name) VT; \
    (void)sizeof(VT); \
    return (VOP); \
  } \
  VATTR static inline VS(trv_##name) VS(vld_##name)(const T *p) { VS(trv_##name) r; memcpy(&r, p, 64); return r; } \
  VFN(T, unison_numeric_reduce_##name, (const uint8_t *arr, int64_t off, int64_t n, T z), (arr, off, n, z)) { \
    const T *xs = (const T *)arr_bytes(arr) + off; \
    T a[8], t[8]; \
    VS(trv_##name) av; \
    for (int j = 0; j < 8; j++) a[j] = z; \
    memcpy(&av, a, 64); \
    int64_t i = 0; \
    for (; i + 128 <= n; i += 128) { \
      const T *p = xs + i; \
      VS(trv_##name) h[2]; \
      for (int g = 0; g < 2; g++, p += 64) \
        h[g] = VS(vop_##name)( \
            VS(vop_##name)(VS(vop_##name)(VS(vld_##name)(p), VS(vld_##name)(p + 8)), \
                           VS(vop_##name)(VS(vld_##name)(p + 16), VS(vld_##name)(p + 24))), \
            VS(vop_##name)(VS(vop_##name)(VS(vld_##name)(p + 32), VS(vld_##name)(p + 40)), \
                           VS(vop_##name)(VS(vld_##name)(p + 48), VS(vld_##name)(p + 56)))); \
      av = VS(vop_##name)(av, VS(vop_##name)(h[0], h[1])); \
    } \
    memcpy(a, &av, 64); \
    for (int64_t k = 8; k >= 1; k /= 2) \
      if (i + 8 * k <= n) { \
        VS(tree_##name)(xs + i, k, t); \
        for (int j = 0; j < 8; j++) a[j] = VS(op_##name)(a[j], t[j]); \
        i += 8 * k; \
      } \
    T s = VS(op_##name)(VS(op_##name)(VS(op_##name)(a[0], a[4]), VS(op_##name)(a[2], a[6])), \
                        VS(op_##name)(VS(op_##name)(a[1], a[5]), VS(op_##name)(a[3], a[7]))); \
    for (; i < n; i++) s = VS(op_##name)(s, xs[i]); \
    return s; \
  }

TREE_REDUCE(min_f64, double, (x <= y) ? x : y, TREE_PICK(VT, x <= y, x, y))
TREE_REDUCE(max_f64, double, (x <= y) ? y : x, TREE_PICK(VT, x <= y, y, x))
TREE_REDUCE(add_u64, uint64_t, x + y, x + y)
TREE_REDUCE(mul_u64, uint64_t, x * y, x * y)
TREE_REDUCE(and_u64, uint64_t, x & y, x & y)
TREE_REDUCE(or_u64, uint64_t, x | y, x | y)
TREE_REDUCE(xor_u64, uint64_t, x ^ y, x ^ y)

#undef TREE_PICK
#undef TREE_REDUCE

// ---------------------------------------------------------------------------
// Comparisons into a Bits array: dst bit dOff + i = cmp(a[i], b[i]), or
// cmp(k, a[i]) with a scalar first operand; and filter by a comparison with
// a scalar. Float comparisons are IEEE (a comparison with NaN is false,
// except !=), as the scalar builtins.


#define CMP_KERNELS(name, T, expr) \
  VFNV(unison_numeric_cmp_##name, \
       (uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, const uint8_t *b, int64_t boff, int64_t n), \
       (d, doff, a, aoff, b, boff, n)) { \
    uint64_t *o = (uint64_t *)arr_bytes(d); const T *xs = (const T *)arr_bytes(a) + aoff; \
    const T *ys = (const T *)arr_bytes(b) + boff; \
    for (int64_t i = 0; i < n; i++) { T x = xs[i], y = ys[i]; put_bit(o, doff + i, (expr)); } \
  } \
  VFNV(unison_numeric_kcmp_##name, (uint8_t *d, int64_t doff, T y0, const uint8_t *a, int64_t aoff, int64_t n), \
       (d, doff, y0, a, aoff, n)) { \
    uint64_t *o = (uint64_t *)arr_bytes(d); const T *xs = (const T *)arr_bytes(a) + aoff; \
    for (int64_t i = 0; i < n; i++) { T x = y0, y = xs[i]; put_bit(o, doff + i, (expr)); } \
  } \
  /* filter (cmp k): the elements x with cmp(k, x), in order; the count. dst may be exactly src. */ \
  VFN(int64_t, unison_numeric_kfilter_##name, (uint8_t *d, int64_t doff, T y0, const uint8_t *a, int64_t aoff, int64_t n), \
      (d, doff, y0, a, aoff, n)) { \
    T *o = (T *)arr_bytes(d) + doff; const T *xs = (const T *)arr_bytes(a) + aoff; \
    int64_t c = 0; \
    for (int64_t i = 0; i < n; i++) { T x = y0, y = xs[i]; if (expr) o[c++] = y; } \
    return c; \
  }

CMP_OPS(CMP_KERNELS)

#undef CMP_KERNELS

// ---------------------------------------------------------------------------
// zipWith3 Float.mulAdd: a * b + c with one rounding (C99 fma, which the
// scalar builtin calls too, and which is exact on every target); and with
// the first operand a scalar, k * b + c (the step of convolve
// (acc k x -> Float.mulAdd k x acc) is k * x + acc).

VFNV(unison_numeric_zip3_muladd_f64,
     (uint8_t *d, int64_t doff, const uint8_t *a, int64_t aoff, const uint8_t *b, int64_t boff, const uint8_t *c,
      int64_t coff, int64_t n),
     (d, doff, a, aoff, b, boff, c, coff, n)) {
  double *o = f64sw(d, doff); const double *xs = f64s(a, aoff), *ys = f64s(b, boff), *zs = f64s(c, coff);
  for (int64_t i = 0; i < n; i++) o[i] = fma(xs[i], ys[i], zs[i]);
}

VFNV(unison_numeric_kzip3_muladd_f64,
     (uint8_t *d, int64_t doff, double k, const uint8_t *b, int64_t boff, const uint8_t *c, int64_t coff, int64_t n),
     (d, doff, k, b, boff, c, coff, n)) {
  double *o = f64sw(d, doff); const double *ys = f64s(b, boff), *zs = f64s(c, coff);
  for (int64_t i = 0; i < n; i++) o[i] = fma(k, ys[i], zs[i]);
}
