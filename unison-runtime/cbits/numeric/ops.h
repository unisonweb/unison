// The elementwise operations of the numeric kernels, each as an expression,
// listed once: kernels.c and vector.inc make the kernels from these lists,
// and ops.c makes one scalar function of each, the operations the JIT's
// fused loops for compiled lambdas call (Unison.Runtime.PrimitiveArray.Fused).
// So every path computes an element with the same C expression.
//
// Binary operations take x and y (x the scalar of a kernel with the scalar
// first); unary ones w; all as words, a Float as its bits.

#ifndef UNISON_NUMERIC_OPS_H
#define UNISON_NUMERIC_OPS_H

#include "array.h"

// Float.atan2 as the interpreter computes it, which is Haskell's atan2
// for a Double (GHC.Float: by atan of the quotient, not libm's atan2,
// which differs from it in the last bit for some arguments)
static inline double hs_atan2_rest(double y, double x) {
  const double pi = 3.141592653589793;
  if (x > 0) return atan(y / x);
  if (x == 0 && y > 0) return pi / 2;
  if (x < 0 && y > 0) return pi + atan(y / x);
  if (y == 0 && (x < 0 || (x == 0 && signbit(x)))) return pi;
  if (x == 0 && y == 0) return y;
  return x + y;
}

static inline double hs_atan2(double y, double x) {
  int ynz = y == 0 && signbit(y), xnz = x == 0 && signbit(x);
  if (x > 0) return atan(y / x);
  if (x == 0 && y > 0) return 3.141592653589793 / 2;
  if (x < 0 && y > 0) return 3.141592653589793 + atan(y / x);
  if ((x <= 0 && y < 0) || (x < 0 && ynz) || (xnz && ynz)) return -hs_atan2_rest(-y, x);
  return hs_atan2_rest(y, x);
}

// Nat.pow and Int.pow: the product of so many of x, wrapping (the same
// bits for both)
static inline uint64_t pow_wrap(uint64_t x, uint64_t n) {
  uint64_t r = 1;
  while (n) {
    if (n & 1) r *= x;
    x *= x;
    n >>= 1;
  }
  return r;
}

// Float.+ - * / and Float.min, Float.max, which are Haskell's
// (min x y = if x <= y then x else y), not fmin or the hardware's;
// Float.pow (C's pow) and Float.logBase (log y / log x)
#define F64_OPS(X) \
  X(add_f64, x + y) \
  X(sub_f64, x - y) \
  X(mul_f64, x * y) \
  X(div_f64, x / y) \
  X(min_f64, (x <= y) ? x : y) \
  X(max_f64, (x <= y) ? y : x) \
  X(pow_f64, pow(x, y)) \
  X(logbase_f64, log(y) / log(x)) \
  X(atan2_f64, hs_atan2(x, y))

// Nat.+ Int.+, Nat.sub Int.- (wrapping), Nat.* Int.*, Nat.drop
// (saturating), Nat.and/or/xor, Int.and/or/xor
#define U64_OPS(X) \
  X(add_u64, x + y) \
  X(sub_u64, x - y) \
  X(mul_u64, x * y) \
  X(drop_u64, (y >= x) ? 0 : x - y) \
  X(and_u64, x & y) \
  X(or_u64, x | y) \
  X(xor_u64, x ^ y) \
  X(pow_u64, pow_wrap(x, y))

// Float.round32 and Float.round16 are the Float nearest the argument that
// 32 or 16 bits hold (what a write into an array of that width stores, and
// a read of it gives back), so that an operation followed by one is that
// operation of 32-bit or 16-bit floats.
// Unary operations that vectorize: Float.sqrt, Int.toFloat and
// Nat.toFloat, the float to int conversions, and the integer operations,
// from the element's word w to the result's word.
#define MAP1_VEC_OPS(X) \
  X(sqrt_f64, asw(sqrt(asd(w)))) \
  X(i2f, asw((double)(int64_t)w)) \
  X(n2f, asw((double)w)) \
  X(trunc_f2i, (uint64_t)d2i(asd(w))) \
  X(round_f2i, (uint64_t)d2i(rint(asd(w)))) \
  X(ceil_f2i, ceil_d2i(asd(w))) \
  X(floor_f2i, floor_d2i(asd(w))) \
  X(abs_f64, asw(fabs(asd(w)))) \
  X(round32_f64, asw((double)(float)asd(w))) \
  X(round16_f64, arr_double_of_half(arr_half_of_double(w))) \
  X(neg_i64, 0 - w) \
  X(sgn_i64, sgn_i64(w)) \
  X(inc_u64, w + 1) \
  X(compl_u64, ~w) \
  X(trunc0_i64, (int64_t)w < 0 ? 0 : w) \
  X(pop_u64, (uint64_t)__builtin_popcountll(w)) \
  X(clz_u64, w == 0 ? 64 : (uint64_t)__builtin_clzll(w)) \
  X(ctz_u64, w == 0 ? 64 : (uint64_t)__builtin_ctzll(w))

// Comparisons, into Bits: name, element type, expression.
#define CMP_OPS(X) \
  X(lt_f64, double, x < y) X(gt_f64, double, x > y) X(le_f64, double, x <= y) \
  X(ge_f64, double, x >= y) X(eq_f64, double, x == y) X(ne_f64, double, x != y) \
  X(lt_u64, uint64_t, x < y) X(gt_u64, uint64_t, x > y) X(le_u64, uint64_t, x <= y) \
  X(ge_u64, uint64_t, x >= y) X(eq_u64, uint64_t, x == y) X(ne_u64, uint64_t, x != y) \
  X(lt_i64, int64_t, x < y) X(gt_i64, int64_t, x > y) X(le_i64, int64_t, x <= y) \
  X(ge_i64, int64_t, x >= y)

// Binary operations that can fail: name, the operands that fail, the
// result. Haskell's div and mod round toward negative infinity; mod by -1
// is 0; shifts by 64 or more give 0, or the sign for Int.shiftRight.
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

// Unary maps through libm: name, function.
#define MAP1_LIBM_OPS(X) \
  X(exp_f64, exp) X(log_f64, log) X(sin_f64, sin) X(cos_f64, cos) X(tan_f64, tan) \
  X(asin_f64, asin) X(acos_f64, acos) X(atan_f64, atan) X(sinh_f64, sinh) X(cosh_f64, cosh) \
  X(tanh_f64, tanh) X(asinh_f64, asinh) X(acosh_f64, acosh) X(atanh_f64, atanh)

#endif
