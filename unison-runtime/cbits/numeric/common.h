// What every compilation of the numeric kernels shares: the rules on
// floating point, the vector type, and the scalar helpers. Included by
// kernels.c (the kernels compiled with the runtime) and by jit.c (the
// vectorizing kernels as LLVM IR, which the JIT compiles for the host CPU).

#ifndef UNISON_NUMERIC_COMMON_H
#define UNISON_NUMERIC_COMMON_H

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

#include "array.h"

// The bytes of the elements of the array whose byte array starts at arr
// (arr_data, array.h).
static inline uint8_t *arr_bytes(const uint8_t *arr) { return (uint8_t *)arr_data((const uint64_t *)arr); }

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
static inline const double *f64s(const uint8_t *arr, int64_t off) { return (const double *)arr_bytes(arr) + off; }
static inline double *f64sw(uint8_t *arr, int64_t off) { return (double *)arr_bytes(arr) + off; }
static inline const uint64_t *u64s(const uint8_t *arr, int64_t off) { return (const uint64_t *)arr_bytes(arr) + off; }
static inline uint64_t *u64sw(uint8_t *arr, int64_t off) { return (uint64_t *)arr_bytes(arr) + off; }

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

#include "ops.h"

#define VCAT_(a, b) a##b
#define VCAT(a, b) VCAT_(a, b)

#endif
