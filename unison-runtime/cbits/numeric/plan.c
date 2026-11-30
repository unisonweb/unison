// Runs the plan of a compiled lambda (Unison.Runtime.PrimArray.Lambda)
// over blocks of elements: each step is a kernel call over the block, its
// result in a scratch block, and the last step writes the destination.
// The plan comes from Haskell as words (the layout below), its kernels as
// function pointers, so that a whole operation is one foreign call instead
// of one per step per block.
//
// Every element goes through the same kernels as when Haskell ran the
// blocks, so the bits are the same; a step that refuses (a checked kernel
// returning 0: a division by zero, a shift too far) ends the run at the
// start of its block, and the generic loop does the rest.

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#define BLOCK 1024

// The plan's words:
//   [0] number of steps, [1] the result's operand class, [2] its value,
//   [3] 1 if the result is Bits,
//   then each step, STEP_WORDS words: op, vector kernel, scalar-first
//   kernel, 1 if it gives Bits, number of operands, then (class, value) for
//   each of three operands.
// An operand class: ARG (value: the argument's number), CONST (value: the
// word), STEP (value: the step's number).
#define HDR_WORDS 4
#define STEP_WORDS 11
enum { ARG = 0, CONST = 1, STEP = 2 };
enum { MAP1 = 1, BINF = 2, BINU = 3, BINC = 4, CMPF = 5, CMPU = 6, FMA = 7, NOT = 8 };

typedef void (*map1_t)(uint8_t *, int64_t, const uint8_t *, int64_t, int64_t);
typedef void (*zip_t)(uint8_t *, int64_t, const uint8_t *, int64_t, const uint8_t *, int64_t, int64_t);
typedef int64_t (*zipc_t)(uint8_t *, int64_t, const uint8_t *, int64_t, const uint8_t *, int64_t, int64_t);
typedef void (*kmapf_t)(uint8_t *, int64_t, double, const uint8_t *, int64_t, int64_t);
typedef void (*kmapu_t)(uint8_t *, int64_t, uint64_t, const uint8_t *, int64_t, int64_t);
typedef int64_t (*kmapc_t)(uint8_t *, int64_t, uint64_t, const uint8_t *, int64_t, int64_t);
typedef void (*zip3_t)(uint8_t *, int64_t, const uint8_t *, int64_t, const uint8_t *, int64_t, const uint8_t *, int64_t,
                       int64_t);
typedef void (*kzip3_t)(uint8_t *, int64_t, double, const uint8_t *, int64_t, const uint8_t *, int64_t, int64_t);

static inline double asd(uint64_t w) { double d; memcpy(&d, &w, 8); return d; }

// A value during a block: a slice of an array (arr is the byte array: the
// header word, then the elements), or a number.
typedef struct {
  int vec;
  uint8_t *arr;
  int64_t off;
  uint64_t w;
} val;

// Scratch: a block for each step, and one-element arrays for steps on
// numbers; each array has its header word. A number where a kernel takes
// an array is broadcast into a block of its own, made on first use and
// kept: the numbers of a plan are the same in every block (each step's
// operand i has its own, so bcast[3k + i]; one more for a single step).
typedef struct {
  int nsteps;
  uint8_t *mem;
  uint8_t *bcast[3 * 64 + 3];
  uint64_t bval[3 * 64 + 3];
} scratch;

#define ARR_BYTES ((BLOCK + 1) * 8)
static uint8_t *step_arr(scratch *s, int k) { return s->mem + (size_t)k * ARR_BYTES; }
static uint8_t *one_arr(scratch *s, int i) { return s->mem + (size_t)s->nsteps * ARR_BYTES + (size_t)i * 16; }

void *unison_numeric_plan_scratch(int64_t nsteps) {
  if (nsteps > 64) return NULL;
  scratch *s = malloc(sizeof(scratch));
  if (!s) return NULL;
  s->nsteps = (int)nsteps;
  memset(s->bcast, 0, sizeof s->bcast);
  s->mem = malloc((size_t)nsteps * ARR_BYTES + 4 * 16);
  if (!s->mem) { free(s); return NULL; }
  return s;
}

void unison_numeric_plan_scratch_free(void *p) {
  scratch *s = p;
  if (!s) return;
  for (size_t i = 0; i < sizeof s->bcast / sizeof s->bcast[0]; i++) free(s->bcast[i]);
  free(s->mem);
  free(s);
}

// The number w as a block of BLOCK elements, in broadcast slot b.
static uint8_t *broadcast(scratch *s, int b, uint64_t w) {
  if (!s->bcast[b]) {
    s->bcast[b] = malloc(ARR_BYTES);
    if (!s->bcast[b]) return NULL;
  } else if (s->bval[b] == w) {
    return s->bcast[b];
  }
  uint64_t *o = (uint64_t *)(s->bcast[b] + 8);
  for (int64_t i = 0; i < BLOCK; i++) o[i] = w;
  s->bval[b] = w;
  return s->bcast[b];
}

static void fill_words(uint8_t *arr, int64_t off, uint64_t w, int64_t n) {
  uint64_t *o = (uint64_t *)(arr + 8) + off;
  for (int64_t i = 0; i < n; i++) o[i] = w;
}

static inline void put_bit(uint64_t *words, int64_t pos, int b) {
  uint64_t m = 1ull << (pos & 63);
  if (b) words[pos >> 6] |= m; else words[pos >> 6] &= ~m;
}

static inline int get_bit(const uint64_t *words, int64_t pos) { return (words[pos >> 6] >> (pos & 63)) & 1; }

// One step on vectors: out gets n elements. 0 if a checked kernel refused.
// Operands that are numbers where the kernel takes an array are broadcast.
static int vec_step(scratch *s, int bslot, const int64_t *st, val *ops, uint8_t *out, int64_t oo, int64_t n) {
  int64_t op = st[0];
  void *fv = (void *)(intptr_t)st[1], *fk = (void *)(intptr_t)st[2];
  int nops = (int)st[4];
  // the operand i as a slice
#define SLICE(i, a, ao) \
  do { \
    if (ops[i].vec) { a = ops[i].arr; ao = ops[i].off; } \
    else { a = broadcast(s, bslot + i, ops[i].w); ao = 0; if (!a) return 0; } \
  } while (0)
  uint8_t *a, *b, *c;
  int64_t ao, bo, co;
  switch (op) {
  case MAP1:
  case NOT:
    if (nops != 1) return 0;
    SLICE(0, a, ao);
    ((map1_t)fv)(out, oo, a, ao, n);
    return 1;
  case BINF: case BINU: case BINC: case CMPF: case CMPU:
    if (nops != 2) return 0;
    if (!ops[0].vec) {
      SLICE(1, b, bo);
      uint64_t w = ops[0].w;
      switch (op) {
      case BINF: ((kmapf_t)fk)(out, oo, asd(w), b, bo, n); return 1;
      case BINU: ((kmapu_t)fk)(out, oo, w, b, bo, n); return 1;
      case BINC: return ((kmapc_t)fk)(out, oo, w, b, bo, n) != 0;
      case CMPF: ((kmapf_t)fk)(out, oo, asd(w), b, bo, n); return 1;
      default: ((kmapu_t)fk)(out, oo, w, b, bo, n); return 1;
      }
    }
    SLICE(0, a, ao);
    SLICE(1, b, bo);
    if (op == BINC) return ((zipc_t)fv)(out, oo, a, ao, b, bo, n) != 0;
    ((zip_t)fv)(out, oo, a, ao, b, bo, n);
    return 1;
  case FMA:
    if (nops != 3) return 0;
    SLICE(1, b, bo);
    SLICE(2, c, co);
    if (!ops[0].vec) {
      ((kzip3_t)fk)(out, oo, asd(ops[0].w), b, bo, c, co, n);
      return 1;
    }
    SLICE(0, a, ao);
    ((zip3_t)fv)(out, oo, a, ao, b, bo, c, co, n);
    return 1;
  default:
    return 0;
  }
#undef SLICE
}

// A step on numbers: the same kernel, on one element. 0 if it refused.
static int scalar_step(scratch *s, const int64_t *st, val *ops, uint64_t *res) {
  int nops = (int)st[4];
  val v[3];
  for (int i = 0; i < nops; i++) {
    uint8_t *a = one_arr(s, i);
    ((uint64_t *)(a + 8))[0] = ops[i].w;
    v[i] = (val){1, a, 0, 0};
  }
  uint8_t *out = one_arr(s, 3);
  ((uint64_t *)(out + 8))[0] = 0;
  if (!vec_step(s, 3 * 64, st, v, out, 0, 1)) return 0;
  *res = ((uint64_t *)(out + 8))[0];
  return 1;
}

// Runs the plan over n elements from the arguments' offsets, writing dst
// from doff; the arguments are arrays (bit i of vecmask set: a_i from o_i)
// or numbers (s_i). Returns how many elements were written: n, or the
// start of the block a step refused. With sc null, makes its own scratch.
int64_t unison_numeric_run_plan(const int64_t *plan, void *sc, uint8_t *dst, int64_t doff, uint8_t *a0, int64_t o0,
                                uint8_t *a1, int64_t o1, uint8_t *a2, int64_t o2, uint64_t s0, uint64_t s1,
                                uint64_t s2, int64_t vecmask, int64_t n) {
  int nsteps = (int)plan[0];
  int64_t rcls = plan[1], rval = plan[2];
  int rbits = (int)plan[3];
  scratch *s = sc;
  scratch *own = NULL;
  if (!s) {
    own = s = unison_numeric_plan_scratch(nsteps);
    if (!s) return 0;
  }
  uint8_t *argArr[3] = {a0, a1, a2};
  int64_t argOff[3] = {o0, o1, o2};
  uint64_t argW[3] = {s0, s1, s2};

  // which steps are on numbers only (once, before the blocks), and their
  // values; a step on numbers that refuses refuses the first block
  val stepv[64];
  int scalar[64];
  if (nsteps > 64) { unison_numeric_plan_scratch_free(own); return 0; }
  int64_t done = 0;
  for (int k = 0; k < nsteps; k++) {
    const int64_t *st = plan + HDR_WORDS + k * STEP_WORDS;
    int nops = (int)st[4], all = 1;
    val ops[3];
    for (int i = 0; i < nops; i++) {
      int64_t c = st[5 + 2 * i], v = st[6 + 2 * i];
      if (c == ARG) all &= !((vecmask >> v) & 1), ops[i] = (val){0, NULL, 0, argW[v]};
      else if (c == CONST) ops[i] = (val){0, NULL, 0, (uint64_t)v};
      else all &= scalar[v], ops[i] = stepv[v];
    }
    scalar[k] = all;
    if (all) {
      uint64_t r;
      if (!scalar_step(s, st, ops, &r)) goto out;
      stepv[k] = (val){0, NULL, 0, r};
    }
  }

  for (int64_t i = 0; i < n; i += BLOCK) {
    int64_t m = n - i < BLOCK ? n - i : BLOCK;
    for (int k = 0; k < nsteps; k++) {
      if (scalar[k]) continue;
      const int64_t *st = plan + HDR_WORDS + k * STEP_WORDS;
      int nops = (int)st[4];
      val ops[3];
      for (int j = 0; j < nops; j++) {
        int64_t c = st[5 + 2 * j], v = st[6 + 2 * j];
        if (c == ARG) {
          if ((vecmask >> v) & 1) ops[j] = (val){1, argArr[v], argOff[v] + i, 0};
          else ops[j] = (val){0, NULL, 0, argW[v]};
        } else if (c == CONST) ops[j] = (val){0, NULL, 0, (uint64_t)v};
        else ops[j] = stepv[v];
      }
      uint8_t *out;
      int64_t oo;
      if (k == nsteps - 1 && rcls == STEP && rval == k) { out = dst; oo = doff + i; }
      else { out = step_arr(s, k); oo = 0; }
      if (!vec_step(s, 3 * k, st, ops, out, oo, m)) { done = i; goto out; }
      stepv[k] = (val){1, out, oo, 0};
    }
    // the result, unless the last step wrote it
    val r;
    if (rcls == ARG) {
      if ((vecmask >> rval) & 1) r = (val){1, argArr[rval], argOff[rval] + i, 0};
      else r = (val){0, NULL, 0, argW[rval]};
    } else if (rcls == CONST) r = (val){0, NULL, 0, (uint64_t)rval};
    else r = stepv[rval];
    if (r.vec) {
      if (!(r.arr == dst && r.off == doff + i)) {
        if (rbits) {
          const uint64_t *src = (const uint64_t *)(r.arr + 8);
          uint64_t *o = (uint64_t *)(dst + 8);
          for (int64_t j = 0; j < m; j++) put_bit(o, doff + i + j, get_bit(src, r.off + j));
        } else {
          memmove((uint64_t *)(dst + 8) + doff + i, (uint64_t *)(r.arr + 8) + r.off, (size_t)m * 8);
        }
      }
    } else if (rbits) {
      uint64_t *o = (uint64_t *)(dst + 8);
      for (int64_t j = 0; j < m; j++) put_bit(o, doff + i + j, (int)(r.w & 1));
    } else {
      fill_words(dst, doff + i, r.w, m);
    }
  }
  done = n;
out:
  unison_numeric_plan_scratch_free(own);
  return done;
}
