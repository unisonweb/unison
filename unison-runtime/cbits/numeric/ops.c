// The elementwise operations of ops.h as scalar functions on words, for
// the JIT's fused loops (Unison.Runtime.PrimitiveArray.Fused): cbits/gen-helpers.sh
// compiles this file to LLVM IR (ops.ll), and each fused loop's module
// carries that IR, its definitions made internal, so that LLVM inlines the
// operations into the loop and vectorizes it. Not compiled into the runtime.
//
// unison_op_<name> computes an element as the kernels do, from the same
// expression; for an operation that can fail, unison_bad_<name> says
// whether its operands would (the fused loop stops there, and the generic
// loop raises). A Boolean is the word 0 or 1. Contraction is off (common.h),
// so the IR carries no license to fuse or reorder.

#include "common.h"

#define F(name, expr) \
  uint64_t unison_op_##name(uint64_t a, uint64_t b) { double x = asd(a), y = asd(b); return asw(expr); }
F64_OPS(F)
#undef F

#define U(name, expr) \
  uint64_t unison_op_##name(uint64_t x, uint64_t y) { return expr; }
U64_OPS(U)
#undef U

#define M(name, expr) \
  uint64_t unison_op_##name(uint64_t w) { return expr; }
MAP1_VEC_OPS(M)
#undef M

#define C(name, T, expr) \
  uint64_t unison_op_##name(uint64_t a, uint64_t b) { \
    T x, y; \
    memcpy(&x, &a, 8); \
    memcpy(&y, &b, 8); \
    return (expr) ? 1 : 0; \
  }
CMP_OPS(C)
#undef C

#define K(name, bad, expr) \
  uint64_t unison_bad_##name(uint64_t x, uint64_t y) { (void)x; return (bad) ? 1 : 0; } \
  uint64_t unison_op_##name(uint64_t x, uint64_t y) { return expr; }
CHK_OPS(K)
#undef K

#define L(name, fn) \
  uint64_t unison_op_##name(uint64_t w) { return asw(fn(asd(w))); }
MAP1_LIBM_OPS(L)
#undef L

// Float.mulAdd: one rounding, as the kernels (C99 fma)
uint64_t unison_op_fma(uint64_t a, uint64_t b, uint64_t c) { return asw(fma(asd(a), asd(b), asd(c))); }

// Boolean.not
uint64_t unison_op_not(uint64_t w) { return w ^ 1; }
