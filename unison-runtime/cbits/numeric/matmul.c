// MutablePrimitiveArray.Floats.matrixMultiply
// (unison-runtime/src/Unison/Runtime/PrimitiveArray/README.md): c = a . b, the matrices row-major in arrays of Floats.
//
// By a BLAS library's cblas_dgemm when one is found: Accelerate on macOS,
// OpenBLAS, MKL or BLIS elsewhere. Nothing is linked: the library is
// loaded on the first product (as jit_llvm.c loads LLVM), and a machine
// without one runs the loop below. UNISON_BLAS names the library to load
// (a path), or is "off" for the loop.
//
// This is the one numeric operation whose result is not the same bits
// everywhere: a library sums each output in an order of its own (and on
// several cores). The loop is one order: each output is
// fma(a[i,k], b[k,j], acc) from 0.0, k ascending, which is what a fold by
// Float.mulAdd gives.

#include <math.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "array.h"

static inline uint8_t *arr_bytes(const uint8_t *arr) { return (uint8_t *)arr_data((const uint64_t *)arr); }

#if defined(_WIN32)
#include <windows.h>
static void *lib_open(const char *path) { return (void *)LoadLibraryA(path); }
static void *lib_sym(void *lib, const char *name) { return (void *)GetProcAddress((HMODULE)lib, name); }
#else
#include <dlfcn.h>
static void *lib_open(const char *path) { return dlopen(path, RTLD_NOW | RTLD_LOCAL); }
static void *lib_sym(void *lib, const char *name) { return dlsym(lib, name); }
#endif

// cblas_dgemm, in the interface whose integers are 32 bits (the plain
// symbol of every library looked for; their 64-bit builds name it
// otherwise, and are not looked for).
typedef void (*dgemm_t)(int order, int transA, int transB, int m, int n, int k, double alpha, const double *a,
                        int lda, const double *b, int ldb, double beta, double *c, int ldc);
enum { ROW_MAJOR = 101, NO_TRANS = 111 };

static const char *const blas_libs[] = {
#if defined(__APPLE__)
    "/System/Library/Frameworks/Accelerate.framework/Accelerate",
    "libopenblas.dylib",
    "/opt/homebrew/opt/openblas/lib/libopenblas.dylib",
    "/usr/local/opt/openblas/lib/libopenblas.dylib",
#elif defined(_WIN32)
    "libopenblas.dll",
    "openblas.dll",
    "mkl_rt.2.dll",
#else
    "libopenblas.so.0",
    "libopenblas.so",
    "libmkl_rt.so.2",
    "libmkl_rt.so",
    "libblis.so.4",
    "libblis.so",
    "libcblas.so.3",
#endif
};

// 0 not looked for yet, 1 found, -1 none. (Two threads looking at once
// both find the same thing.)
static volatile int blas_state;
static dgemm_t blas_dgemm;
static const char *blas_name = "";

static int blas_try(const char *path) {
  void *lib = lib_open(path);
  if (!lib) return 0;
  dgemm_t f = (dgemm_t)lib_sym(lib, "cblas_dgemm");
  if (!f) return 0;
  blas_dgemm = f;
  blas_name = path;
  return 1;
}

static int blas_ready(void) {
  int st = blas_state;
  if (st) return st > 0;
  const char *env = getenv("UNISON_BLAS");
  int found = 0;
  if (env && strcmp(env, "off") == 0) found = 0;
  else if (env && env[0]) found = blas_try(env);
  else
    for (size_t i = 0; i < sizeof blas_libs / sizeof blas_libs[0] && !found; i++) found = blas_try(blas_libs[i]);
  blas_state = found ? 1 : -1;
  return found;
}

// The library in use ("" for none), looking for one if that hasn't been done.
const char *unison_numeric_blas(void) { return blas_ready() ? blas_name : ""; }

// The loop. Rows of b a few at a time (what fits in the cache with a row
// of c), each row of c through them four at a step: an output still gets
// its terms in k's order.
#define MM_LOOP(NAME, ATTR)                                                                                    \
  ATTR static void NAME(double *restrict c, const double *restrict a, const double *restrict b, int64_t m,     \
                        int64_t k, int64_t n) {                                                                \
    for (int64_t i = 0; i < m * n; i++) c[i] = 0.0;                                                            \
    int64_t kb = n > 0 ? 32768 / n : 4;                                                                        \
    kb = kb < 4 ? 4 : kb > 256 ? 256 : kb & ~(int64_t)3;                                                       \
    for (int64_t k0 = 0; k0 < k; k0 += kb) {                                                                   \
      int64_t k1 = k0 + kb < k ? k0 + kb : k;                                                                  \
      for (int64_t i = 0; i < m; i++) {                                                                        \
        double *restrict ci = c + i * n;                                                                       \
        const double *ai = a + i * k;                                                                          \
        int64_t q = k0;                                                                                        \
        for (; q + 4 <= k1; q += 4) {                                                                          \
          double a0 = ai[q], a1 = ai[q + 1], a2 = ai[q + 2], a3 = ai[q + 3];                                   \
          const double *b0 = b + q * n, *b1 = b0 + n, *b2 = b1 + n, *b3 = b2 + n;                              \
          for (int64_t j = 0; j < n; j++)                                                                      \
            ci[j] = fma(a3, b3[j], fma(a2, b2[j], fma(a1, b1[j], fma(a0, b0[j], ci[j]))));                     \
        }                                                                                                      \
        for (; q < k1; q++) {                                                                                  \
          double a0 = ai[q];                                                                                   \
          const double *b0 = b + q * n;                                                                        \
          for (int64_t j = 0; j < n; j++) ci[j] = fma(a0, b0[j], ci[j]);                                       \
        }                                                                                                      \
      }                                                                                                        \
    }                                                                                                          \
  }

MM_LOOP(mm_loop, )
#if defined(__x86_64__) && (defined(__clang__) || defined(__GNUC__)) && !defined(UNISON_NUMERIC_NO_DISPATCH)
// (without FMA instructions fma is a call for every term)
MM_LOOP(mm_loop_fma, __attribute__((target("avx2,fma"))))
#define MM_HAS_FMA (__builtin_cpu_supports("avx2") && __builtin_cpu_supports("fma"))
#else
#define mm_loop_fma mm_loop
#define MM_HAS_FMA 0
#endif

// c (m by n, from coff) = a (m by k, from aoff) . b (k by n, from boff):
// arrays of Floats (the header word, then the elements), c apart from a
// and b, every range inside its array. With lib 0, the loop whatever is
// installed.
void unison_numeric_matmul(uint8_t *c, int64_t coff, const uint8_t *a, int64_t aoff, const uint8_t *b,
                           int64_t boff, int64_t m, int64_t k, int64_t n, int64_t lib) {
  double *cp = (double *)arr_bytes(c) + coff;
  const double *ap = (const double *)arr_bytes(a) + aoff, *bp = (const double *)arr_bytes(b) + boff;
  if (lib && m > 0 && k > 0 && n > 0 && m <= INT32_MAX && k <= INT32_MAX && n <= INT32_MAX && blas_ready()) {
    blas_dgemm(ROW_MAJOR, NO_TRANS, NO_TRANS, (int)m, (int)n, (int)k, 1.0, ap, (int)k, bp, (int)n, 0.0, cp, (int)n);
    return;
  }
  if (MM_HAS_FMA) mm_loop_fma(cp, ap, bp, m, k, n);
  else mm_loop(cp, ap, bp, m, k, n);
}
