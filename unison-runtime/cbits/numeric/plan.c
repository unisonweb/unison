// Runs the plan of a compiled lambda (Unison.Runtime.PrimitiveArray.Lambda)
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

#include "Rts.h"
#include <stddef.h>
#include "common.h"
#include "array.h"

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
enum { MAP1 = 1, BINF = 2, BINU = 3, BINC = 4, CMPF = 5, CMPU = 6, FMA = 7, NOT = 8, SELECT = 9 };

typedef void (*map1_t)(uint8_t *, int64_t, const uint8_t *, int64_t, int64_t);
typedef void (*zip_t)(uint8_t *, int64_t, const uint8_t *, int64_t, const uint8_t *, int64_t, int64_t);
typedef int64_t (*zipc_t)(uint8_t *, int64_t, const uint8_t *, int64_t, const uint8_t *, int64_t, int64_t);
typedef void (*kmapf_t)(uint8_t *, int64_t, double, const uint8_t *, int64_t, int64_t);
typedef void (*kmapu_t)(uint8_t *, int64_t, uint64_t, const uint8_t *, int64_t, int64_t);
typedef int64_t (*kmapc_t)(uint8_t *, int64_t, uint64_t, const uint8_t *, int64_t, int64_t);
typedef void (*zip3_t)(uint8_t *, int64_t, const uint8_t *, int64_t, const uint8_t *, int64_t, const uint8_t *, int64_t,
                       int64_t);
typedef void (*kzip3_t)(uint8_t *, int64_t, double, const uint8_t *, int64_t, const uint8_t *, int64_t, int64_t);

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
  uint8_t **bcast;
  uint64_t *bval;
  // each step's operation on single words (scalar_go), once worked out
  // for the plan this scratch is with: 0 not yet, 1 ready, -1 not all known
  int sready;
  uint8_t *sop;
  // and the plan laid out for it: a table of words (the plan's arguments,
  // the numbers in it, each step's result), and for each step where its
  // three operands are in the table (so that a run looks nothing up in
  // the plan); how many arguments, and where the result is
  uint64_t *sv;
  uint16_t (*sat)[3];
  int sarity, sres, sbits;
} scratch;

#define ARR_BYTES ((BLOCK + 1) * 8)
static uint8_t *step_arr(scratch *s, int k) { return s->mem + (size_t)k * ARR_BYTES; }
static uint8_t *one_arr(scratch *s, int i) { return s->mem + (size_t)s->nsteps * ARR_BYTES + (size_t)i * 16; }

// The most steps a plan may have: what bounds a scratch's memory (a block
// for each step) and the tables of a run. The planner stops before it
// (Unison.Runtime.PrimitiveArray.Lambda, maxSteps).
#define MAX_STEPS 1024

// A scratch for plans of so many steps: its tables are that long.
void *unison_numeric_plan_scratch(int64_t nsteps) {
  if (nsteps < 0 || nsteps > MAX_STEPS) return NULL;
  scratch *s = malloc(sizeof(scratch));
  if (!s) return NULL;
  size_t n = (size_t)nsteps, nb = 3 * n + 3;
  s->nsteps = (int)nsteps;
  s->sready = 0;
  s->sv = NULL;
  s->bcast = calloc(nb, sizeof *s->bcast);
  s->bval = calloc(nb, sizeof *s->bval);
  s->sop = calloc(n + 1, sizeof *s->sop);
  s->sat = calloc(n + 1, sizeof *s->sat);
  s->mem = malloc(n * ARR_BYTES + 4 * 16);
  if (!s->bcast || !s->bval || !s->sop || !s->sat || !s->mem) {
    free(s->bcast); free(s->bval); free(s->sop); free(s->sat); free(s->mem); free(s);
    return NULL;
  }
  // (each block's header word: none is a view, array.h)
  for (size_t k = 0; k < n; k++) memset(s->mem + k * ARR_BYTES, 0, 8);
  memset(s->mem + n * ARR_BYTES, 0, 4 * 16);
  return s;
}

// A scratch about to be used with another plan.
void unison_numeric_plan_scratch_reset(void *p) {
  if (p) ((scratch *)p)->sready = 0;
}

void unison_numeric_plan_scratch_free(void *p) {
  scratch *s = p;
  if (!s) return;
  for (size_t i = 0; i < 3 * (size_t)s->nsteps + 3; i++) free(s->bcast[i]);
  free(s->bcast);
  free(s->bval);
  free(s->sop);
  free(s->sat);
  free(s->sv);
  free(s->mem);
  free(s);
}

// The number w as a block of BLOCK elements, in broadcast slot b.
static uint8_t *broadcast(scratch *s, int b, uint64_t w) {
  if (!s->bcast[b]) {
    s->bcast[b] = malloc(ARR_BYTES);
    if (!s->bcast[b]) return NULL;
    memset(s->bcast[b], 0, 8);
  } else if (s->bval[b] == w) {
    return s->bcast[b];
  }
  uint64_t *o = (uint64_t *)(s->bcast[b] + 8);
  for (int64_t i = 0; i < BLOCK; i++) o[i] = w;
  s->bval[b] = w;
  return s->bcast[b];
}

static void fill_words(uint8_t *arr, int64_t off, uint64_t w, int64_t n) {
  uint64_t *o = (uint64_t *)arr_bytes(arr) + off;
  for (int64_t i = 0; i < n; i++) o[i] = w;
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
  case SELECT: {
    // the condition (Bits, a step's) chooses b or c, lane by lane; a
    // condition that is a number chooses one of them for every lane
    if (nops != 3) return 0;
    uint64_t *o = (uint64_t *)arr_bytes(out) + oo;
    if (!ops[0].vec) {
      int which = (int)(ops[0].w & 1);
      val v = ops[which ? 1 : 2];
      if (v.vec) memmove(o, (uint64_t *)arr_bytes(v.arr) + v.off, (size_t)n * 8);
      else for (int64_t i = 0; i < n; i++) o[i] = v.w;
      return 1;
    }
    const uint64_t *cw = (const uint64_t *)arr_bytes(ops[0].arr);
    int64_t co0 = ops[0].off;
    for (int64_t i = 0; i < n; i++) {
      int bit = get_bit(cw, co0 + i);
      val v = ops[bit ? 1 : 2];
      o[i] = v.vec ? ((const uint64_t *)arr_bytes(v.arr))[v.off + i] : v.w;
    }
    return 1;
  }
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
  if (!vec_step(s, 3 * s->nsteps, st, v, out, 0, 1)) return 0;
  *res = ((uint64_t *)(out + 8))[0];
  return 1;
}

// Where an array's bytes start in its heap object (for code that is given
// a list of arrays: Unison.Runtime.PrimitiveArray.ArrList).
int64_t unison_numeric_arr_payload(void) { return (int64_t)offsetof(StgArrBytes, payload); }

// How many arguments a plan reads: one more than the last it names.
static int plan_arity(const int64_t *plan) {
  int nsteps = (int)plan[0], a = 0;
  if (plan[1] == ARG && plan[2] + 1 > a) a = (int)plan[2] + 1;
  for (int k = 0; k < nsteps; k++) {
    const int64_t *st = plan + HDR_WORDS + k * STEP_WORDS;
    for (int i = 0; i < (int)st[4]; i++)
      if (st[5 + 2 * i] == ARG && st[6 + 2 * i] + 1 > a) a = (int)st[6 + 2 * i] + 1;
  }
  return a;
}

// Runs the plan over n elements from the arguments' offsets, writing dst
// from doff; the arguments, as many as the plan reads, are in tables: an
// array (a_i from o_i) or, where there is none (null), a number (s_i).
// Returns how many elements were written: n, or the start of the block a
// step refused. With sc null, makes its own scratch.
static int64_t run_plan_n(const int64_t *plan, void *sc, uint8_t *dst, int64_t doff, uint8_t *const *argArr,
                          const int64_t *argOff, const uint64_t *argW, int64_t n) {
  int nsteps = (int)plan[0];
  int64_t rcls = plan[1], rval = plan[2];
  int rbits = (int)plan[3];
  scratch *s = sc;
  scratch *own = NULL;
  if (!s) {
    own = s = unison_numeric_plan_scratch(nsteps);
    if (!s) return 0;
  }
  // which steps are on numbers only (once, before the blocks), and their
  // values; a step on numbers that refuses refuses the first block
  if (nsteps > s->nsteps) { unison_numeric_plan_scratch_free(own); return 0; }
  val stepv[nsteps > 0 ? nsteps : 1];
  int scalar[nsteps > 0 ? nsteps : 1];
  int64_t done = 0;
  for (int k = 0; k < nsteps; k++) {
    const int64_t *st = plan + HDR_WORDS + k * STEP_WORDS;
    int nops = (int)st[4], all = 1;
    val ops[3];
    for (int i = 0; i < nops; i++) {
      int64_t c = st[5 + 2 * i], v = st[6 + 2 * i];
      if (c == ARG) all &= !argArr[v], ops[i] = (val){0, NULL, 0, argW[v]};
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
          if (argArr[v]) ops[j] = (val){1, argArr[v], argOff[v] + i, 0};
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
      if (argArr[rval]) r = (val){1, argArr[rval], argOff[rval] + i, 0};
      else r = (val){0, NULL, 0, argW[rval]};
    } else if (rcls == CONST) r = (val){0, NULL, 0, (uint64_t)rval};
    else r = stepv[rval];
    if (r.vec) {
      if (!(r.arr == dst && r.off == doff + i)) {
        if (rbits) {
          const uint64_t *src = (const uint64_t *)arr_bytes(r.arr);
          uint64_t *o = (uint64_t *)arr_bytes(dst);
          for (int64_t j = 0; j < m; j++) put_bit(o, doff + i + j, get_bit(src, r.off + j));
        } else {
          memmove((uint64_t *)arr_bytes(dst) + doff + i, (uint64_t *)arr_bytes(r.arr) + r.off, (size_t)m * 8);
        }
      }
    } else if (rbits) {
      uint64_t *o = (uint64_t *)arr_bytes(dst);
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

// The plan on any number of arguments: a list of arrays (heap objects, as
// a foreign call gets an array of them: a number's is unused), and tables
// of their offsets, of the numbers, and of which are arrays.
int64_t unison_numeric_run_plan_list(const int64_t *plan, void *sc, uint8_t *dst, int64_t doff, StgArrBytes **arrs,
                                     const int64_t *offs, const uint64_t *ws, const int64_t *isvec, int64_t nargs,
                                     int64_t n) {
  if (plan_arity(plan) > nargs) return 0;
  uint8_t *argArr[nargs > 0 ? nargs : 1];
  for (int64_t i = 0; i < nargs; i++) argArr[i] = isvec[i] ? (uint8_t *)arrs[i]->payload : NULL;
  return run_plan_n(plan, sc, dst, doff, argArr, offs, ws, n);
}

// ---------------------------------------------------------------------------
// A plan on single words: each step by its operation's expression (ops.h,
// the kernels' own), with no kernel called. What runs a plan once per
// element: the serial folds, and the ends of reductions and scans. (The
// plan is laid out once, scalar_ready: read from its own words for every
// element, a fold of two words over one was 22 ns an element, and is 14.)

const char *unison_numeric_op_of(void *kernel);

#define SOP_E(name, ...) SOP_##name,
enum {
  SOP_none = 0,
  F64_OPS(SOP_E) U64_OPS(SOP_E) CHK_OPS(SOP_E) MAP1_VEC_OPS(SOP_E) MAP1_LIBM_OPS(SOP_E) CMP_OPS(SOP_E)
  SOP_fma, SOP_not, SOP_select
};
#undef SOP_E
#define SOP_N(name, ...) {SOP_##name, #name},
static const struct { int op; const char *name; } sop_names[] = {
    F64_OPS(SOP_N) U64_OPS(SOP_N) CHK_OPS(SOP_N) MAP1_VEC_OPS(SOP_N) MAP1_LIBM_OPS(SOP_N) CMP_OPS(SOP_N)
    {SOP_fma, "fma"}, {SOP_not, "not"},
};
#undef SOP_N

static int sop_of_kernel(void *kernel) {
  const char *name = kernel ? unison_numeric_op_of(kernel) : NULL;
  if (!name) return SOP_none;
  for (size_t i = 0; i < sizeof sop_names / sizeof sop_names[0]; i++)
    if (strcmp(name, sop_names[i].name) == 0) return sop_names[i].op;
  return SOP_none;
}

static int sop_of_step(const int64_t *st) {
  if (st[0] == SELECT) return SOP_select;
  int op = sop_of_kernel((void *)(intptr_t)st[1]);
  return op ? op : sop_of_kernel((void *)(intptr_t)st[2]);
}

// The operation on words (a Boolean the word 0 or 1). 0 if it fails.
static inline __attribute__((always_inline)) int sop_eval(int op, uint64_t a, uint64_t b, uint64_t c, uint64_t *r) {
  switch (op) {
#define SOP_F(name, expr) case SOP_##name: { double x = asd(a), y = asd(b); *r = asw(expr); return 1; }
    F64_OPS(SOP_F)
#undef SOP_F
#define SOP_U(name, expr) case SOP_##name: { uint64_t x = a, y = b; *r = (expr); return 1; }
    U64_OPS(SOP_U)
#undef SOP_U
#define SOP_K(name, bad, expr) case SOP_##name: { uint64_t x = a, y = b; (void)x; if (bad) return 0; *r = (expr); return 1; }
    CHK_OPS(SOP_K)
#undef SOP_K
#define SOP_M(name, expr) case SOP_##name: { uint64_t w = a; *r = (expr); return 1; }
    MAP1_VEC_OPS(SOP_M)
#undef SOP_M
#define SOP_L(name, fn) case SOP_##name: *r = asw(fn(asd(a))); return 1;
    MAP1_LIBM_OPS(SOP_L)
#undef SOP_L
#define SOP_C(name, T, expr) case SOP_##name: { T x, y; memcpy(&x, &a, 8); memcpy(&y, &b, 8); *r = (expr) ? 1 : 0; return 1; }
    CMP_OPS(SOP_C)
#undef SOP_C
  case SOP_fma: *r = asw(fma(asd(a), asd(b), asd(c))); return 1;
  case SOP_not: *r = (a ^ 1) & 1; return 1;
  case SOP_select: *r = (a & 1) ? b : c; return 1;
  default: return 0;
  }
}

// Whether the plan can run on single words with this scratch (which
// keeps each step's operation, and the plan's table).
static int scalar_ready(const int64_t *plan, scratch *s) {
  if (!s) return 0;
  if (s->sready) return s->sready > 0;
  int n = (int)plan[0];
  s->sready = -1;
  if (n > s->nsteps) return 0;
  for (int k = 0; k < n; k++) {
    int op = sop_of_step(plan + HDR_WORDS + k * STEP_WORDS);
    if (!op) return 0;
    s->sop[k] = (uint8_t)op;
  }
  // the table: the arguments, a word that is 0 (an operand a step
  // doesn't have), the numbers, the steps' results
  int ar = plan_arity(plan), nc = 0;
  if (ar + 2 + 4 * n > 65535) return 0;
  free(s->sv);
  s->sv = malloc((size_t)(ar + 2 + 4 * n) * 8);
  if (!s->sv) return 0;
  int zero = ar, consts = ar + 1, steps = ar + 2 + 3 * n;
  s->sv[zero] = 0;
#define SAT(c, x) ((c) == ARG ? (int)(x) : (c) == CONST ? (s->sv[consts + nc] = (uint64_t)(x), consts + nc++) : steps + (int)(x))
  for (int k = 0; k < n; k++) {
    const int64_t *st = plan + HDR_WORDS + k * STEP_WORDS;
    int nops = (int)st[4];
    for (int i = 0; i < 3; i++) s->sat[k][i] = (uint16_t)(i < nops ? SAT(st[5 + 2 * i], st[6 + 2 * i]) : zero);
  }
  s->sres = SAT(plan[1], plan[2]);
#undef SAT
  s->sarity = ar;
  s->sbits = plan[3] != 0;
  s->sready = 1;
  return 1;
}

// The plan on the arguments in its table (s->sv[0 .. s->sarity): the
// captured values, then the rest), after scalar_ready. 0 if a step fails.
static inline int scalar_go(scratch *s, int n, uint64_t *r) {
  uint64_t *v = s->sv, *out = v + s->sarity + 2 + 3 * n;
  for (int k = 0; k < n; k++)
    if (!sop_eval(s->sop[k], v[s->sat[k][0]], v[s->sat[k][1]], v[s->sat[k][2]], &out[k])) return 0;
  uint64_t res = v[s->sres];
  *r = s->sbits ? (res & 1) : res;
  return 1;
}

// The plan on one element of each of nargs words, after the captured
// values: the result in *r. 0 if a step refused, or there are too many.
static int apply_words(const int64_t *plan, void *sc, const uint64_t *caps, int ncaps, const uint64_t *xs, int nargs,
                       uint64_t *r) {
  int all = ncaps + nargs;
  if (scalar_ready(plan, sc)) {
    scratch *s = sc;
    int ar = s->sarity;
    if (ar > all) return 0;
    // (what the plan doesn't read is past its table's arguments)
    for (int i = 0; i < ncaps && i < ar; i++) s->sv[i] = caps[i];
    for (int i = ncaps; i < ar; i++) s->sv[i] = xs[i - ncaps];
    return scalar_go(s, (int)plan[0], r);
  }
  if (plan_arity(plan) > all) return 0;
  uint64_t cell[nargs > 0 ? nargs : 1][2], o[2] = {0, 0}, w[all > 0 ? all : 1];
  uint8_t *arr[all > 0 ? all : 1];
  int64_t off[all > 0 ? all : 1];
  for (int i = 0; i < all; i++) { arr[i] = NULL; off[i] = 0; w[i] = 0; }
  for (int i = 0; i < ncaps; i++) w[i] = caps[i];
  for (int i = 0; i < nargs; i++) {
    cell[i][0] = 0;
    cell[i][1] = xs[i];
    arr[ncaps + i] = (uint8_t *)cell[i];
  }
  if (run_plan_n(plan, sc, (uint8_t *)o, 0, arr, off, w, 1) != 1) return 0;
  *r = o[1];
  return 1;
}

// A scatter by a planned function (Loop.Sink.scatterWith f, for an f
// that is not one of the scatter kernels'): for each of n pairs in order,
// the element of dst at the pair's index becomes f of it and the pair's
// value (nx words, one from each of xs at its offset). Each array is its
// header word and its elements, of whatever width; dst may be of bits.
// With check set it writes nothing and returns whether every index is in
// dst's bounds, which the caller asks first. Otherwise returns 1, or -1 if
// a step of the plan refused (the pairs before it are written: the caller
// gives only plans with no step that can).
int64_t unison_numeric_scatter_plan(const int64_t *plan, void *sc, const uint64_t *caps, int64_t ncaps, uint64_t *dst,
                                    const uint64_t *idx, int64_t ioff, StgArrBytes **xarrs, const int64_t *os,
                                    int64_t nx, int64_t n, int64_t check) {
  if (check) {
    uint64_t size = PARR_SIZE(dst[0]);
    for (int64_t i = 0; i < n; i++)
      if (arr_get(idx, (uint64_t)(ioff + i)) >= size) return 0;
    return 1;
  }
  // (a column for each word of the values, as many as they have)
  const uint64_t *xs[nx > 0 ? nx : 1];
  for (int64_t c = 0; c < nx; c++) xs[c] = (const uint64_t *)xarrs[c]->payload;
  uint64_t args[1 + nx];
  for (int64_t i = 0; i < n; i++) {
    uint64_t j = arr_get(idx, (uint64_t)(ioff + i)), r;
    args[0] = arr_get(dst, j);
    for (int64_t c = 0; c < nx; c++) args[1 + c] = arr_get(xs[c], (uint64_t)(os[c] + i));
    if (!apply_words(plan, sc, caps, (int)ncaps, args, (int)(1 + nx), &r)) return -1;
    arr_put(dst, j, r);
  }
  return 1;
}

// ---------------------------------------------------------------------------
// What the interpreter of the loops' IR (below) uses that is not a plan
// over a batch: reductions and scans in the Loop README's orders for any
// planned function, and the serial folds.

// A lambda's plan, its scratch, and the values it captured: the plan's
// first arguments (at most one, for a function of two arguments), before
// the function's own.
typedef struct {
  const int64_t *plan;
  void *sc;
  const uint64_t *caps;
  int ncaps;
} lam;

// The plan on two arrays, after the captured values.
static int64_t run2(const lam *L, uint8_t *dst, int64_t doff, const uint8_t *a, int64_t ao, const uint8_t *b,
                    int64_t bo, int64_t n) {
  int all = L->ncaps + 2;
  if (plan_arity(L->plan) > all) return 0;
  uint8_t *arr[all];
  int64_t off[all];
  uint64_t w[all];
  int i = 0;
  for (; i < L->ncaps; i++) { arr[i] = NULL; off[i] = 0; w[i] = L->caps[i]; }
  arr[i] = (uint8_t *)a, off[i] = ao, w[i] = 0;
  arr[i + 1] = (uint8_t *)b, off[i + 1] = bo, w[i + 1] = 0;
  return run_plan_n(L->plan, L->sc, dst, doff, arr, off, w, n);
}

static inline int live(const uint8_t *mask, int64_t i) {
  return !mask || get_bit((const uint64_t *)arr_bytes(mask), i);
}

static uint8_t *new_arr(int64_t n) {
  uint8_t *a = malloc((size_t)(n + 1) * 8);
  if (a) memset(a, 0, 8);
  return a;
}

// f x y on one element each, through the plan; 0 if it refused.
static int apply1(const lam *L, uint64_t x, uint64_t y, uint64_t *r) {
  if (scalar_ready(L->plan, L->sc) && ((scratch *)L->sc)->sarity <= L->ncaps + 2) {
    uint64_t xy[2] = {x, y};
    return apply_words(L->plan, L->sc, L->caps, L->ncaps, xy, 2, r);
  }
  uint64_t a[2] = {0, x}, b[2] = {0, y}, o[2] = {0, 0};
  if (run2(L, (uint8_t *)o, 0, (uint8_t *)a, 0, (uint8_t *)b, 0, 1) != 1) return 0;
  *r = o[1];
  return 1;
}

#define TREE_WORDS 8192

// Groups of g consecutive vectors of 8 (g a power of two) from src, each
// combined by the Loop README's tree, tree(2k, i) = tree(k, i) f tree(k, i + 8k):
// out gets nvec / g vectors. Each level pairs neighbouring vectors, so the
// even and odd vectors are copied apart and combined in one plan run.
static int trees(const lam *L, const uint8_t *src, int64_t soff, int64_t nvec, int64_t g,
                 uint8_t *out) {
  if (g == 1) {
    memmove(out + 8, arr_bytes(src) + soff * 8, (size_t)nvec * 64);
    return 1;
  }
  // the first level's halves and result: thread-local for a walk's block,
  // else allocated
  static __thread uint64_t tl[3][TREE_WORDS + 1];
  int big = nvec * 4 > TREE_WORDS;
  uint8_t *l = big ? new_arr(nvec * 4) : (uint8_t *)tl[0], *r = big ? new_arr(nvec * 4) : (uint8_t *)tl[1],
          *w = big ? new_arr(nvec * 4) : (uint8_t *)tl[2];
  int ok = l && r && w;
  const uint8_t *cur = src;
  int64_t coff = soff, v = nvec;
  // each level into w, which has room for the first level's nvec / 2
  while (ok && g > 1) {
    for (int64_t k = 0; k < v; k++) memcpy(((k & 1) ? r : l) + 8 + (k >> 1) * 64, arr_bytes(cur) + (coff + k * 8) * 8, 64);
    v /= 2;
    ok = run2(L, w, 0, l, 0, r, 0, v * 8) == v * 8;
    cur = w;
    coff = 0;
    g /= 2;
  }
  if (ok) memcpy(out + 8, w + 8, (size_t)v * 64);
  if (big) {
    free(l);
    free(r);
    free(w);
  }
  return ok;
}

// Whether the plan is x y -> x + y: 1 for Float.+, 2 for Nat.+ or Int.+,
// else 0. Their rounds have loops of their own, the same order on 8 lanes.
static int sum_plan(const int64_t *plan, int ncaps) {
  if (plan[0] != 1 || plan[1] != STEP || plan[2] != 0) return 0;
  const int64_t *st = plan + HDR_WORDS;
  if (st[4] != 2 || st[5] != ARG || st[6] != ncaps || st[7] != ARG || st[8] != ncaps + 1) return 0;
  const char *op = unison_numeric_op_of((void *)(intptr_t)st[1]);
  if (!op) return 0;
  if (strcmp(op, "add_f64") == 0) return 1;
  if (strcmp(op, "add_u64") == 0) return 2;
  return 0;
}

// 8 lanes, the same expression on each, in the order of the scalar loop
typedef double f64x8 __attribute__((vector_size(64)));
typedef uint64_t u64x8 __attribute__((vector_size(64)));

#define SUM_ROUNDS(name, T, V) \
  static inline V ld_##name(const T *p) { V v; memcpy(&v, p, 64); return v; } \
  static void rounds_##name(T *acc, const T *x, int64_t rounds) { \
    V a = ld_##name(acc); \
    for (int64_t k = 0; k < rounds; k++) { \
      const T *p = x + 128 * k; \
      /* tree(2k, i) = tree(k, i) + tree(k, i + 8k), from pairs of vectors up */ \
      V t2[8], t4[4], t8[2]; \
      for (int j = 0; j < 8; j++) t2[j] = ld_##name(p + 16 * j) + ld_##name(p + 16 * j + 8); \
      for (int j = 0; j < 4; j++) t4[j] = t2[2 * j] + t2[2 * j + 1]; \
      for (int j = 0; j < 2; j++) t8[j] = t4[2 * j] + t4[2 * j + 1]; \
      a = a + (t8[0] + t8[1]); \
    } \
    memcpy(acc, &a, 64); \
  }
SUM_ROUNDS(add_f64, double, f64x8)
SUM_ROUNDS(add_u64, uint64_t, u64x8)

// The end of a sum: the step down, the lanes in their fixed tree, the rest
// in order (as unison_numeric_loop_reduce_finish).
#define SUM_FINISH(name, T, V) \
  static void tree_##name(const T *p, int64_t k, V *out) { \
    if (k == 1) { *out = ld_##name(p); return; } \
    V l, r; \
    tree_##name(p, k / 2, &l); \
    tree_##name(p + 8 * (k / 2), k / 2, &r); \
    *out = l + r; \
  } \
  static T finish_##name(T *acc, const T *x, int64_t n) { \
    V a = ld_##name(acc), t; \
    int64_t i = 0; \
    for (int64_t k = 8; k >= 1; k /= 2) \
      if (i + 8 * k <= n) { tree_##name(x + i, k, &t); a = a + t; i += 8 * k; } \
    T s = ((a[0] + a[4]) + (a[2] + a[6])) + ((a[1] + a[5]) + (a[3] + a[7])); \
    for (; i < n; i++) s = s + x[i]; \
    return s; \
  }
SUM_FINISH(add_f64, double, f64x8)
SUM_FINISH(add_u64, uint64_t, u64x8)

// reduce's rounds over n elements of src (n a multiple of 128), into the
// eight accumulators acc (an array of 8): acc = acc f tree(16) for each
// round. 1, or 0 if a step refused.
int64_t unison_numeric_loop_reduce_rounds(const int64_t *plan, void *sc, const uint64_t *caps, int64_t ncaps, uint8_t *acc, const uint8_t *src,
                                          int64_t soff, int64_t n) {
  lam L0 = {plan, sc, caps, (int)ncaps}, *L = &L0;
  int64_t rounds = n / 128;
  if (rounds == 0) return 1;
  switch (sum_plan(plan, (int)ncaps)) {
  case 1: rounds_add_f64((double *)arr_bytes(acc), (const double *)arr_bytes(src) + soff, rounds); return 1;
  case 2: rounds_add_u64((uint64_t *)arr_bytes(acc), (const uint64_t *)arr_bytes(src) + soff, rounds); return 1;
  default: break;
  }
  uint8_t *t = new_arr(rounds * 8);
  if (!t) return 0;
  int ok = trees(L, src, soff, rounds * 16, 16, t);
  for (int64_t k = 0; ok && k < rounds; k++)
    ok = run2(L, acc, 0, acc, 0, t, k * 8, 8) == 8;
  free(t);
  return ok;
}

// The end of reduce, over the last n elements (fewer than 128): the step
// down, the lanes in their fixed tree, then the rest in order. The result
// in *res; 1, or 0 if a step refused.
int64_t unison_numeric_loop_reduce_finish(const int64_t *plan, void *sc, const uint64_t *caps, int64_t ncaps, uint8_t *acc, const uint8_t *src,
                                          int64_t soff, int64_t n, uint64_t *res) {
  lam L0 = {plan, sc, caps, (int)ncaps}, *L = &L0;
  switch (sum_plan(plan, (int)ncaps)) {
  case 1: {
    double d = finish_add_f64((double *)arr_bytes(acc), (const double *)arr_bytes(src) + soff, n);
    memcpy(res, &d, 8);
    return 1;
  }
  case 2: *res = finish_add_u64((uint64_t *)arr_bytes(acc), (const uint64_t *)arr_bytes(src) + soff, n); return 1;
  default: break;
  }
  int64_t i = 0;
  uint8_t *t = new_arr(8);
  if (!t) return 0;
  int ok = 1;
  for (int64_t k = 8; ok && k >= 1; k /= 2) {
    if (i + 8 * k <= n) {
      ok = trees(L, src, soff + i, k, k, t) &&
           run2(L, acc, 0, acc, 0, t, 0, 8) == 8;
      i += 8 * k;
    }
  }
  free(t);
  if (!ok) return 0;
  const uint64_t *a = (const uint64_t *)arr_bytes(acc);
  uint64_t p04, p26, p15, p37, p0, p1, s;
  if (!(apply1(L, a[0], a[4], &p04) && apply1(L, a[2], a[6], &p26) &&
        apply1(L, a[1], a[5], &p15) && apply1(L, a[3], a[7], &p37) &&
        apply1(L, p04, p26, &p0) && apply1(L, p15, p37, &p1) && apply1(L, p0, p1, &s)))
    return 0;
  const uint64_t *x = (const uint64_t *)arr_bytes(src) + soff;
  for (; i < n; i++)
    if (!apply1(L, s, x[i], &s)) return 0;
  *res = s;
  return 1;
}

// A fold's carried step over a block, the accumulator in a register: from
// *acc, over the live slots among n, with the other operand t (an array
// from toff, or without has_t the number tconst); with outs, each slot's
// accumulator (scanLeft). The step, by form:
//   0, 1: acc = op(acc, t), acc = op(t, acc): any binary operation
//   2 + f: acc = add(mul(acc, cst), t), mul and add both of Floats or both
//     of words; f's bit 0: acc is mul's first operand, bit 1: the product
//     is add's first (the order of operands is the lambda's)
//   6 + f: acc = cmp(..) ? .. : .., a comparison of acc and t choosing one
//     of them (a least or greatest); f's bit 0: acc is cmp's first
//     operand, bit 1: acc is chosen when it holds
// kernel is op's (mul's, cmp's), kernel2 add's. In order, so a Float
// fold rounds as the fold does. 1, 0 if a step fails, -1 for a step it
// has no loop for.
// (the loops; the mask's bits from moff)
static int64_t serial_core(int op, int op2, int64_t form, uint64_t cst, uint64_t *acc, const uint64_t *tp,
                           uint64_t tconst, const uint64_t *mk, int64_t moff, int64_t n, uint64_t *o) {
  uint64_t c = *acc;
#define SERIAL(...) \
  do { \
    for (int64_t i = 0; i < n; i++) { \
      if (mk && !get_bit(mk, moff + i)) continue; \
      uint64_t tv = tp ? tp[i] : tconst; \
      __VA_ARGS__; \
      if (o) o[i] = c; \
    } \
  } while (0)
  // (the accumulator a, of the operation's type, stays in its register;
  // tt is the other operand)
#define SERIAL_T(T, ...) \
  do { \
    T a; \
    memcpy(&a, &c, 8); \
    for (int64_t i = 0; i < n; i++) { \
      if (mk && !get_bit(mk, moff + i)) continue; \
      uint64_t tv = tp ? tp[i] : tconst; \
      T tt; \
      memcpy(&tt, &tv, 8); \
      __VA_ARGS__; \
      if (o) memcpy(&o[i], &a, 8); \
    } \
    memcpy(&c, &a, 8); \
  } while (0)
  if (form == 0 || form == 1) {
    switch (op) {
#define SER_F(name, expr) \
  case SOP_##name: \
    if (form == 0) SERIAL_T(double, { double x = a, y = tt; a = (expr); }); \
    else SERIAL_T(double, { double x = tt, y = a; a = (expr); }); \
    break;
      F64_OPS(SER_F)
#undef SER_F
#define SER_U(name, expr) \
  case SOP_##name: \
    if (form == 0) SERIAL({ uint64_t x = c, y = tv; c = (expr); }); \
    else SERIAL({ uint64_t x = tv, y = c; c = (expr); }); \
    break;
      U64_OPS(SER_U)
#undef SER_U
#define SER_K(name, bad, expr) \
  case SOP_##name: \
    if (form == 0) SERIAL({ uint64_t x = c, y = tv; (void)x; if (bad) return 0; c = (expr); }); \
    else SERIAL({ uint64_t x = tv, y = c; (void)x; if (bad) return 0; c = (expr); }); \
    break;
      CHK_OPS(SER_K)
#undef SER_K
    default: return -1;
    }
  } else if (form >= 2 && form <= 5) {
    int accFirst = (form - 2) & 1, mulFirst = ((form - 2) >> 1) & 1;
    if (op == SOP_mul_u64 && op2 == SOP_add_u64) SERIAL({ c = c * cst + tv; });
    else if (op == SOP_mul_f64 && op2 == SOP_add_f64) {
      double k = asd(cst);
      SERIAL_T(double, {
        double m = accFirst ? a * k : k * a;
        a = mulFirst ? m + tt : tt + m;
      });
    } else return -1;
  } else if (form >= 6 && form <= 9) {
    int accFirst = (form - 6) & 1, accWhen = ((form - 6) >> 1) & 1;
    switch (op) {
#define SER_C(name, T, expr) \
  case SOP_##name: \
    if (accFirst && accWhen) SERIAL_T(T, { T x = a, y = tt; a = (expr) ? a : tt; }); \
    else if (accFirst) SERIAL_T(T, { T x = a, y = tt; a = (expr) ? tt : a; }); \
    else if (accWhen) SERIAL_T(T, { T x = tt, y = a; a = (expr) ? a : tt; }); \
    else SERIAL_T(T, { T x = tt, y = a; a = (expr) ? tt : a; }); \
    break;
      CMP_OPS(SER_C)
#undef SER_C
    default: return -1;
    }
  } else return -1;
#undef SERIAL
#undef SERIAL_T
  *acc = c;
  return 1;
}

// ---------------------------------------------------------------------------
// Nested spaces: the child slots under a block of parents, segment
// after segment. lens holds each parent's segment size (0 for a parent
// gap, which has no segment); the segments are consecutive in the child
// slots, in parent order.

// n words of src (an array of words) as elements of dst, an array of any
// kind and width, from an offset in each: stored as a write of each would
// be (array.h).
void unison_numeric_loop_store_words(uint8_t *dst, int64_t doff, const uint8_t *src, int64_t soff, int64_t n) {
  arr_narrow_run((uint64_t *)dst, (uint64_t)doff, n, (const uint64_t *)arr_bytes(src) + soff);
}

// n words of src (each 0 or 1) as bits into dst from a bit offset, where
// the mask (bit i for word i) is set, or everywhere without one.
void unison_numeric_loop_words_to_bits(uint8_t *dst, int64_t doff, const uint8_t *src, int64_t soff,
                                       const uint8_t *mask, int64_t has_mask, int64_t n) {
  uint64_t *o = (uint64_t *)arr_bytes(dst);
  const uint64_t *w = (const uint64_t *)arr_bytes(src) + soff;
  int64_t i = 0;
  // bit by bit to a word of the destination, then a word of it at a time
  for (; i < n && ((doff + i) & 63); i++)
    if (!has_mask || live(mask, i)) put_bit(o, doff + i, (int)(w[i] & 1));
  for (; i + 64 <= n; i += 64) {
    uint64_t bits = 0, keep = ~0ull;
    for (int j = 0; j < 64; j++) bits |= (w[i + j] & 1) << j;
    if (has_mask) {
      keep = 0;
      for (int j = 0; j < 64; j++) keep |= (uint64_t)live(mask, i + j) << j;
    }
    uint64_t *p = &o[(doff + i) >> 6];
    *p = (*p & ~keep) | (bits & keep);
  }
  for (; i < n; i++)
    if (!has_mask || live(mask, i)) put_bit(o, doff + i, (int)(w[i] & 1));
}

void unison_numeric_scan_add_f64(uint8_t *darr, int64_t doff, const uint8_t *sarr, int64_t soff, int64_t n, double z);
void unison_numeric_scan_add_u64(uint8_t *darr, int64_t doff, const uint8_t *sarr, int64_t soff, int64_t n,
                                 uint64_t z);

// ---------------------------------------------------------------------------
// Folds whose elements are tuples: the element's fields come from up
// to two arrays, after the accumulator, after the captured values.

// scan by a plan, in the Loop README's order: each block of 8 by a three-step
// tree (the odd lanes with the ones before them; lanes 2, 3 with 1 and 6,
// 7 with 5; lanes 4 to 7 with 3), then each lane with the running value;
// the last elements, fewer than 8, the same tree as far as it goes. From *carry, which it leaves as the last
// output. 1, or 0 if a step refused.
int64_t unison_numeric_loop_scan_plan(const int64_t *plan, void *sc, const uint64_t *caps, int64_t ncaps, uint8_t *dst,
                                      int64_t doff, const uint8_t *src, int64_t soff, int64_t n, uint64_t *carry) {
  lam L0 = {plan, sc, caps, (int)ncaps}, *L = &L0;
  const uint64_t *x = (const uint64_t *)arr_bytes(src) + soff;
  uint64_t *o = (uint64_t *)arr_bytes(dst) + doff;
  uint64_t c = *carry;
  // arrays of one block for the plan runner: a word of header, then 8
  uint64_t p[9], a[9], b[9], r[9];
  int64_t i = 0;
  p[0] = a[0] = b[0] = r[0] = 0;
  for (; i + 8 <= n; i += 8) {
    memcpy(p + 1, x + i, 64);
    for (int j = 0; j < 4; j++) { a[1 + j] = p[1 + 2 * j]; b[1 + j] = p[2 + 2 * j]; }
    if (run2(L, (uint8_t *)r, 0, (uint8_t *)a, 0, (uint8_t *)b, 0, 4) != 4) return 0;
    for (int j = 0; j < 4; j++) p[2 + 2 * j] = r[1 + j];
    a[1] = a[2] = p[2]; a[3] = a[4] = p[6];
    b[1] = p[3]; b[2] = p[4]; b[3] = p[7]; b[4] = p[8];
    if (run2(L, (uint8_t *)r, 0, (uint8_t *)a, 0, (uint8_t *)b, 0, 4) != 4) return 0;
    p[3] = r[1]; p[4] = r[2]; p[7] = r[3]; p[8] = r[4];
    for (int j = 0; j < 4; j++) { a[1 + j] = p[4]; b[1 + j] = p[5 + j]; }
    if (run2(L, (uint8_t *)r, 0, (uint8_t *)a, 0, (uint8_t *)b, 0, 4) != 4) return 0;
    for (int j = 0; j < 4; j++) p[5 + j] = r[1 + j];
    for (int j = 0; j < 8; j++) a[1 + j] = c;
    if (run2(L, (uint8_t *)r, 0, (uint8_t *)a, 0, (uint8_t *)p, 0, 8) != 8) return 0;
    memcpy(o + i, r + 1, 64);
    c = r[8];
  }
  // (the last block, as 'scan_one')
  uint64_t prev = 0, p1 = 0, p3 = 0, p5 = 0, v = 0, t = 0, out = c;
  for (int64_t j = 0; i + j < n; j++) {
    uint64_t e = x[i + j];
    switch (j) {
    case 0: v = e; prev = e; break;
    case 1: if (!apply1(L, prev, e, &v)) return 0; p1 = v; break;
    case 2: if (!apply1(L, p1, e, &v)) return 0; prev = e; break;
    case 3: if (!(apply1(L, prev, e, &t) && apply1(L, p1, t, &v))) return 0; p3 = v; break;
    case 4: if (!apply1(L, p3, e, &v)) return 0; prev = e; break;
    case 5: if (!(apply1(L, prev, e, &t) && apply1(L, p3, t, &v))) return 0; p5 = t; break;
    default: if (!(apply1(L, p5, e, &t) && apply1(L, p3, t, &v))) return 0; break;
    }
    if (!apply1(L, c, v, &out)) return 0;
    o[i + j] = out;
  }
  *carry = out;
  return 1;
}

// A left fold whose accumulator is a tuple of k words (acc[0..k)) over
// elements of nx words (each from its own array, from its offset), by k
// plans of (the accumulator's words, the element's words), after the
// captured values: plan f gives the accumulator's next word f. A plan
// that is one of its arguments (pass[f] >= 0) gives that argument. Skips
// gaps; with outs, scanLeft: each slot's accumulator, a word to an array.
// 1, or 0 if a step refused.
int64_t unison_numeric_loop_fold_tuple(const int64_t *const *plans, void *const *scs, const int64_t *pass, int64_t k,
                                       const uint64_t *caps, int64_t ncaps, uint64_t *acc, StgArrBytes **srcs,
                                       const int64_t *offs, int64_t nx, const uint8_t *mask, int64_t n,
                                       int64_t with_outs, StgArrBytes **outs) {
  if (k < 1 || nx < 0) return 0;
  uint64_t args[k + nx], next[k];
  const uint64_t *src[nx > 0 ? nx : 1];
  uint64_t *out[k];
  for (int64_t j = 0; j < nx; j++) src[j] = (const uint64_t *)arr_bytes((uint8_t *)srcs[j]->payload) + offs[j];
  for (int64_t f = 0; f < k; f++) out[f] = with_outs ? (uint64_t *)arr_bytes((uint8_t *)outs[f]->payload) : NULL;
  for (int64_t i = 0; i < n; i++) {
    if (!live(mask, i)) continue;
    for (int64_t f = 0; f < k; f++) args[f] = acc[f];
    for (int64_t j = 0; j < nx; j++) args[k + j] = src[j][i];
    for (int64_t f = 0; f < k; f++) {
      if (pass[f] >= 0) next[f] = args[pass[f]];
      else if (!apply_words(plans[f], scs[f], caps, (int)ncaps, args, (int)(k + nx), &next[f])) return 0;
    }
    for (int64_t f = 0; f < k; f++) {
      acc[f] = next[f];
      if (with_outs) out[f][i] = next[f];
    }
  }
  return 1;
}

// reduce over values that are tuples of k words (each word from its own
// array, from its offset), from z (k words), in the Loop README's order: eight
// lanes, each sixteen vectors combined in a tree and then into the lanes,
// the vectors left over in trees of eight, four, two and one, the lanes in
// their fixed tree, and the last elements in order. The function is k
// plans of (the first value's words, the second's), after the captured
// values; plan g gives the result's word g, or is one of its arguments
// (pass[g] >= 0). The result's words in res. 1, or 0 if a step refused.
typedef struct {
  const int64_t *const *plans;
  void *const *scs;
  const int64_t *pass;
  int k;
  const uint64_t *caps;
  int ncaps;
} tlam;

static int tcombine(const tlam *T, const uint64_t *a, const uint64_t *b, uint64_t *out) {
  uint64_t args[2 * T->k], r[T->k];
  for (int g = 0; g < T->k; g++) { args[g] = a[g]; args[T->k + g] = b[g]; }
  for (int g = 0; g < T->k; g++) {
    if (T->pass[g] >= 0) r[g] = args[T->pass[g]];
    else if (!apply_words(T->plans[g], T->scs[g], T->caps, T->ncaps, args, 2 * T->k, &r[g])) return 0;
  }
  for (int g = 0; g < T->k; g++) out[g] = r[g];
  return 1;
}

int64_t unison_numeric_loop_reduce_tuple(const int64_t *const *plans, void *const *scs, const int64_t *pass, int64_t k,
                                         const uint64_t *caps, int64_t ncaps, const uint64_t *z,
                                         StgArrBytes **srcs, const int64_t *offs, int64_t n, uint64_t *res) {
  if (k < 1) return 0;
  tlam T0 = {plans, scs, pass, (int)k, caps, (int)ncaps}, *T = &T0;
  const uint64_t *x[k];
  for (int g = 0; g < k; g++) x[g] = (const uint64_t *)arr_bytes((uint8_t *)srcs[g]->payload) + offs[g];
  uint64_t acc[8][k], v[8][k], stack[5][8][k];
  for (int l = 0; l < 8; l++)
    for (int g = 0; g < k; g++) acc[l][g] = z[g];
  int64_t nv = n / 8;
  int sp = 0;
  for (int64_t c = 0; c < nv; c++) {
    for (int l = 0; l < 8; l++)
      for (int g = 0; g < k; g++) v[l][g] = x[g][c * 8 + l];
    int64_t cnt = (c & 15) + 1;
    while ((cnt & 1) == 0) {
      sp--;
      for (int l = 0; l < 8; l++)
        if (!tcombine(T, stack[sp][l], v[l], v[l])) return 0;
      cnt >>= 1;
    }
    if ((c & 15) == 15) {
      for (int l = 0; l < 8; l++)
        if (!tcombine(T, acc[l], v[l], acc[l])) return 0;
    } else {
      memcpy(stack[sp++], v, sizeof v);
    }
  }
  for (int d = 0; d < sp; d++)
    for (int l = 0; l < 8; l++)
      if (!tcombine(T, acc[l], stack[d][l], acc[l])) return 0;
  uint64_t p04[k], p26[k], p15[k], p37[k], p0[k], p1[k], sres[k];
  if (!(tcombine(T, acc[0], acc[4], p04) && tcombine(T, acc[2], acc[6], p26) && tcombine(T, acc[1], acc[5], p15) &&
        tcombine(T, acc[3], acc[7], p37) && tcombine(T, p04, p26, p0) && tcombine(T, p15, p37, p1) &&
        tcombine(T, p0, p1, sres)))
    return 0;
  for (int64_t i = nv * 8; i < n; i++) {
    uint64_t e[k];
    for (int g = 0; g < k; g++) e[g] = x[g][i];
    if (!tcombine(T, sres, e, sres)) return 0;
  }
  for (int g = 0; g < k; g++) res[g] = sres[g];
  return 1;
}

// One element of a scan in the Loop README's order: e, the element at place
// pos of its segment, from the running value c before the element's block
// of 8 (which is updated at a block's last element) and what the element's
// block has left so far (keep, 4 values of k words: the last element at an
// even place, and lanes 1, 3 and 5 as the steps leave them). The output is
// written to out. 1, or 0 if a step refused. (The order doesn't depend on
// how many elements follow: a last block of fewer than 8 is the tree as far
// as it goes.)
static int scan_one(const tlam *T, uint64_t *c, uint64_t *keep, int64_t pos, const uint64_t *e, uint64_t *out) {
  int k = T->k;
  uint64_t *prev = keep, *p1 = keep + k, *p3 = keep + 2 * k, *p5 = keep + 3 * k;
  uint64_t v[k], t[k];
  switch (pos & 7) {
  case 0: memcpy(v, e, sizeof v); memcpy(prev, e, sizeof v); break;
  case 1: if (!tcombine(T, prev, e, v)) return 0; memcpy(p1, v, sizeof v); break;
  case 2: if (!tcombine(T, p1, e, v)) return 0; memcpy(prev, e, sizeof v); break;
  case 3: if (!(tcombine(T, prev, e, t) && tcombine(T, p1, t, v))) return 0; memcpy(p3, v, sizeof v); break;
  case 4: if (!tcombine(T, p3, e, v)) return 0; memcpy(prev, e, sizeof v); break;
  case 5: if (!(tcombine(T, prev, e, t) && tcombine(T, p3, t, v))) return 0; memcpy(p5, t, sizeof v); break;
  case 6: if (!(tcombine(T, p5, e, t) && tcombine(T, p3, t, v))) return 0; memcpy(prev, e, sizeof v); break;
  default: if (!(tcombine(T, prev, e, t) && tcombine(T, p5, t, t) && tcombine(T, p3, t, v))) return 0; break;
  }
  if (!tcombine(T, c, v, out)) return 0;
  if ((pos & 7) == 7) memcpy(c, out, (size_t)k * 8);
  return 1;
}

// The last elements of a scan, fewer than 8, from the start of a block: n
// elements of x (k words each) into o, from carry, which is left as the
// last output.
static int scan_tail(const tlam *T, uint64_t *carry, const uint64_t *const *x, uint64_t *const *o, int64_t at,
                     int64_t n) {
  int k = T->k;
  uint64_t keep[4 * k], e[k], out[k];
  for (int64_t j = 0; j < n; j++) {
    for (int g = 0; g < k; g++) e[g] = x[g][at + j];
    if (!scan_one(T, carry, keep, j, e, out)) return 0;
    for (int g = 0; g < k; g++) o[g][at + j] = out[g];
  }
  if (n > 0) memcpy(carry, out, (size_t)k * 8);
  return 1;
}

// scan over values that are tuples of k words, in the Loop README's order (as
// unison_numeric_loop_scan_plan), from *carry (k words), which it leaves
// as the last output: n elements of the sources into the destinations
// (which may be the sources). 1, or 0 if a step refused.
// n elements of x (k words each) scanned from carry into o, in
// the Loop README's order; the carry left as the last output.
static int scan_tuple_run(const tlam *T, uint64_t *carry, const uint64_t *const *x, uint64_t *const *o, int64_t n) {
  int k = T->k;
  uint64_t c[k], p[8][k];
  for (int g = 0; g < k; g++) c[g] = carry[g];
  int64_t i = 0;
  for (; i + 8 <= n; i += 8) {
    for (int l = 0; l < 8; l++)
      for (int g = 0; g < k; g++) p[l][g] = x[g][i + l];
    for (int l = 1; l < 8; l += 2)
      if (!tcombine(T, p[l - 1], p[l], p[l])) return 0;
    if (!(tcombine(T, p[1], p[2], p[2]) && tcombine(T, p[1], p[3], p[3]) && tcombine(T, p[5], p[6], p[6]) &&
          tcombine(T, p[5], p[7], p[7])))
      return 0;
    for (int l = 4; l < 8; l++)
      if (!tcombine(T, p[3], p[l], p[l])) return 0;
    for (int l = 0; l < 8; l++) {
      if (!tcombine(T, c, p[l], p[l])) return 0;
      for (int g = 0; g < k; g++) o[g][i + l] = p[l][g];
    }
    for (int g = 0; g < k; g++) c[g] = p[7][g];
  }
  if (!scan_tail(T, c, x, o, i, n - i)) return 0;
  for (int g = 0; g < k; g++) carry[g] = c[g];
  return 1;
}

int64_t unison_numeric_loop_scan_tuple(const int64_t *const *plans, void *const *scs, const int64_t *pass, int64_t k,
                                       const uint64_t *caps, int64_t ncaps, uint64_t *carry, StgArrBytes **srcs,
                                       const int64_t *soffs, StgArrBytes **dsts, const int64_t *doffs, int64_t n) {
  if (k < 1) return 0;
  tlam T0 = {plans, scs, pass, (int)k, caps, (int)ncaps};
  const uint64_t *x[k];
  uint64_t *o[k];
  for (int g = 0; g < k; g++) {
    x[g] = (const uint64_t *)arr_bytes((uint8_t *)srcs[g]->payload) + soffs[g];
    o[g] = (uint64_t *)arr_bytes((uint8_t *)dsts[g]->payload) + doffs[g];
  }
  return scan_tuple_run(&T0, carry, x, o, n);
}

// ---------------------------------------------------------------------------
// The interpreter of the one IR of loops (Unison.Runtime.Loop.IR). A program comes from Haskell as words
// (Unison.Runtime.Loop.IR.C has the layout). A block runs over a
// batch: up to IRB consecutive slots, the segments of some of the enclosing
// batch's slots (or pieces of them: a segment longer than a batch is split,
// at a multiple of 128 slots, which reduce's and scan's orders can be
// stopped at). Each variable of a block is an array over the batch, or one
// value for all of it.
//
// One rule for each construct, stated for a block and the block inside it,
// so for any depth.

#define IRB 4096
#define IRSEG 4096
// the most slots of a batch that keeps no column (see irblock.stream)
#define IRSTREAM (1 << 20)

enum {
  IR_APPLY = 1, IR_AND, IR_OR, IR_NOT, IR_SELECT, IR_EQ, IR_LT, IR_TOWORD, IR_TRUTHY, IR_INDEX, IR_SIZE, IR_LOAD,
  IR_CHECK, IR_NESTED, IR_SCAN, IR_SCANLEFT, IR_EMIT, IR_FINISH, IR_RESULTS, IR_LOADRUN, IR_ADD, IR_STOREAT,
  IR_KERNEL, IR_NATIVE, IR_LOADSTEP, IR_WITHIN, IR_LEAVE, IR_SEARCH, IR_UNTIL, IR_CARRIED, IR_NEXT, IR_STEPS
};

// how many enclosing loops a total can be carried over, at most (what
// makes a program says so too: Unison.Runtime.Loop.IR.C)
#define IRERAS 16
typedef struct irblock {
  int nslots, nimports, nstates;
  const int64_t *types, *imports, *stmts;
  uint8_t **col;     // a slot's array (its header word, then the batch), made when first written
  uint8_t **view;    // or, for this batch, memory of a run's array that the slot stands for
  // the stores into an array whose value is written there by what works
  // it out (an Apply, a kernel, a running total): the program says which
  const int64_t **direct;
  int ndirect;
  // whether the block keeps no column when its batch is one piece of a
  // segment: every variable is the enclosing block's, a run of an array,
  // or written straight to an array or to the enclosing block (the
  // program says so). Such a batch can be longer than IRB slots
  int stream;
  // whether its batches can be run in any order: it stores nothing and
  // has no loop in it (the program says so)
  int pure;
  // whether one of its totals carries on from a segment to the next (a
  // reach of 1: the program says so): its segments are run in order, and
  // each piece of a batch has the number of the enclosing block's segment
  // it is under (segera), so that such a total starts again when that
  // changes. Every block's pieces have their own segments' numbers
  // (segser): one for each segment, the same for its pieces in later
  // batches
  int carries;
  // how many enclosing loops' segments each piece is told the number of
  // (segeras): as many as the most that a total of the block, or of a
  // block in it, is carried over
  int eras;
  int64_t *segeras[IRERAS];
  // whether it is run a slot at a time: it has variables carried from a
  // slot to the next (the program says so)
  int seq;
  int64_t *segser;
  // set by a cut whose count isn't 0 at the end of a batch that is one
  // piece of a segment: the loop goes on from the next segment
  int stop;
  uint8_t *isk;      // whether the slot is one value for the whole batch
  // for a slot that is the enclosing block's variable and whose column for
  // this batch isn't written yet: one more than its place among the imports
  int *lazy;
  uint64_t *kv;      // that value
  uint64_t **state;  // what a statement keeps between batches
  int *statelen;
  uint64_t **tmp;    // a statement's scratch columns
  uint64_t **kept;   // what a statement keeps between runs
  // the batch: its pieces, each some slots of one segment
  int64_t T;
  int nseg;
  int64_t *segq, *segstart, *segcount, *seglen;
  // the enclosing block, and the Nested statement this block is the body of
  struct irblock *parent;
  const int64_t *nested;
  // a block run a slot at a time whose steps are one compiled function
  // ('IR_STEPS', its first statement): the statement, and the blocks of
  // its loops, in order, each of which is one compiled stage
  const int64_t *steps;
  int nsteploops;
  int *steploops;
} irblock;

typedef struct {
  int width;
  uint64_t **cols;
  uint64_t *flags;
  int64_t count, cap;
  int gaps;  // whether some slot stored isn't present
  // its own memory (cols and flags are these, or the run's arrays: ext is
  // then the first's place among them, the flags' after the columns)
  uint64_t **ocols;
  uint64_t *oflags;
  int64_t ocap;
  int64_t ext;
  int block;  // the block whose statement fills it (-1: more than one)
} irbuf;

typedef struct {
  int64_t *prog;
  int nblocks, nbufs;
  irblock *blocks;
  irbuf *bufs;
  StgArrBytes **arrs;
  uint64_t *results;
  int nresults, capresults;
  const int64_t *pc;
  int started, inloop;
  // whether some block carries a total from a segment to the next: only
  // then are the segments numbered
  int carries;
} irrun;

// A word operand: one value, or a column.
typedef struct { int k; uint64_t w; const uint64_t *p; } irw;
// The words at p as an array for a kernel: a view's two words in buf
// (array.h), so nothing is read before p.
static inline uint8_t *as_arr(uint64_t *buf, const uint64_t *p) {
  buf[0] = 1ull << 63;
  buf[1] = (uint64_t)(uintptr_t)p;
  return (uint8_t *)buf;
}

#define WAT(o, i) ((o).k ? (o).w : (o).p[i])
#define BAT(o, i) ((o).k ? (int)((o).w & 1) : get_bit((o).p, (i)))

static void ir_import(irblock *b, int i);

static uint64_t *ir_data(irblock *b, int s) {
  if (b->view[s]) return (uint64_t *)b->view[s];
  if (!b->col[s]) {
    b->col[s] = malloc((IRB + 2) * 8);
    if (b->col[s]) memset(b->col[s], 0, 8);
  }
  if (b->lazy[s]) {
    int i = b->lazy[s] - 1;
    b->lazy[s] = 0;
    ir_import(b, i);
  }
  return (uint64_t *)(b->col[s] + 8);
}

// The column of an enclosing block's variable for this block's batch:
// each segment's slots have its enclosing slot's value.
static void ir_import(irblock *b, int i) {
  irblock *pb = b->parent;
  int o = (int)b->imports[2 * i], l = (int)b->imports[2 * i + 1];
  int bits = b->types[l] == 1, nseg = b->nseg;
  const uint64_t *src = ir_data(pb, o);
  uint64_t *restrict d = (uint64_t *)(b->col[l] + 8);
  const int64_t *restrict segq = b->segq, *restrict segcount = b->segcount;
  int64_t t = 0;
  if (bits) memset(d, 0, (size_t)((b->T + 63) / 64) * 8);
  for (int s = 0; s < nseg; s++) {
    int64_t at = segq[s], n = segcount[s];
    if (bits) {
      if (get_bit(src, at))
        for (int64_t j = 0; j < n; j++) put_bit(d, t + j, 1);
    } else {
      uint64_t w = src[at];
      for (int64_t j = 0; j < n; j++) d[t + j] = w;
    }
    t += n;
  }
}

// An atom (two words: 0 and a slot, 1 and a word, 2 and a Boolean).
static irw ir_atom(irblock *b, const int64_t *a) {
  if (a[0] == 0) {
    int s = (int)a[1];
    if (b->isk[s]) return (irw){1, b->kv[s], NULL};
    return (irw){0, 0, ir_data(b, s)};
  }
  return (irw){1, (uint64_t)a[1], NULL};
}

static void ir_const(irblock *b, int s, uint64_t w) { b->isk[s] = 1; b->kv[s] = w; }

static uint64_t *ir_tmp(irblock *b, int st, int k) {
  if (!b->tmp[st]) b->tmp[st] = malloc((size_t)(k > 0 ? k : 1) * IRB * 8);
  return b->tmp[st];
}

static uint64_t *ir_state(irblock *b, int st, int words) {
  if (!b->state[st]) {
    b->state[st] = calloc((size_t)words, 8);
    b->statelen[st] = words;
  }
  return b->state[st];
}

// A combining function: [k, then for each of the k plans its words, its
// scratch and the argument it passes through (or -1)]. The numbers it
// captured are atoms after the total's own (a count, then the atoms):
// values of the run, one for the whole batch.
static tlam ir_fn(irrun *R, irblock *b, int64_t f, const int64_t *capAtoms, const int64_t **plans, void **scs,
                  int64_t *pass, uint64_t *caps) {
  const int64_t *fn = R->prog + R->prog[R->prog[3] + f];
  int k = (int)fn[0], ncaps = (int)capAtoms[0];
  const int64_t *ps = fn + 1;
  for (int g = 0; g < k; g++) {
    plans[g] = (const int64_t *)(intptr_t)ps[3 * g];
    scs[g] = (void *)(intptr_t)ps[3 * g + 1];
    pass[g] = ps[3 * g + 2];
  }
  for (int i = 0; i < ncaps; i++) caps[i] = ir_atom(b, capAtoms + 1 + 2 * i).w;
  return (tlam){plans, scs, pass, k, caps, ncaps};
}

// reduce's order (the Loop README) over a piece of a segment, the accumulators
// (8 lanes of k words) kept between pieces: every piece but a segment's
// last is a multiple of 128 slots, which leaves no tree unfinished.
static int ir_red_run(const tlam *T, uint64_t *acc, const uint64_t *const *x, int64_t n) {
  int k = T->k;
  uint64_t v[8][k], stack[5][8][k];
  int64_t nv = n / 8;
  int sp = 0;
  for (int64_t c = 0; c < nv; c++) {
    for (int l = 0; l < 8; l++)
      for (int g = 0; g < k; g++) v[l][g] = x[g][c * 8 + l];
    int64_t cnt = (c & 15) + 1;
    while ((cnt & 1) == 0) {
      sp--;
      for (int l = 0; l < 8; l++)
        if (!tcombine(T, stack[sp][l], v[l], v[l])) return 0;
      cnt >>= 1;
    }
    if ((c & 15) == 15) {
      for (int l = 0; l < 8; l++)
        if (!tcombine(T, acc + l * k, v[l], acc + l * k)) return 0;
    } else {
      memcpy(stack[sp++], v, sizeof v);
    }
  }
  for (int d = 0; d < sp; d++)
    for (int l = 0; l < 8; l++)
      if (!tcombine(T, acc + l * k, stack[d][l], acc + l * k)) return 0;
  return 1;
}

// The lanes in their fixed tree.
static int ir_red_lanes(const tlam *T, const uint64_t *acc, uint64_t *res) {
  int k = T->k;
  uint64_t p04[k], p26[k], p15[k], p37[k], p0[k], p1[k];
  return tcombine(T, acc, acc + 4 * k, p04) && tcombine(T, acc + 2 * k, acc + 6 * k, p26) &&
         tcombine(T, acc + k, acc + 5 * k, p15) && tcombine(T, acc + 3 * k, acc + 7 * k, p37) &&
         tcombine(T, p04, p26, p0) && tcombine(T, p15, p37, p1) && tcombine(T, p0, p1, res);
}

// The lanes' tree of a starting value (what a segment shorter than a
// vector starts from): kept from run to run, for the value and the
// captured numbers it was worked out with.
static int ir_ztree(irblock *b, int sidx, const tlam *T, const uint64_t *z, uint64_t *zt) {
  int k = T->k, nc = T->ncaps;
  uint64_t zs8[8 * k];
  if (nc <= 4) {
    uint64_t *m = b->kept[sidx];
    if (!m) m = b->kept[sidx] = calloc((size_t)(5 + 2 * k), 8);
    if (m[0] && memcmp(m + 1, z, (size_t)k * 8) == 0 && memcmp(m + 1 + k, T->caps, (size_t)nc * 8) == 0) {
      memcpy(zt, m + 5 + k, (size_t)k * 8);
      return 1;
    }
    for (int l = 0; l < 8; l++) memcpy(zs8 + l * k, z, (size_t)k * 8);
    if (!ir_red_lanes(T, zs8, zt)) return 0;
    m[0] = 1;
    memcpy(m + 1, z, (size_t)k * 8);
    memcpy(m + 1 + k, T->caps, (size_t)nc * 8);
    memcpy(m + 5 + k, zt, (size_t)k * 8);
    return 1;
  }
  for (int l = 0; l < 8; l++) memcpy(zs8 + l * k, z, (size_t)k * 8);
  return ir_red_lanes(T, zs8, zt);
}

static int ir_block(irrun *R, irblock *b);
static int ir_nested(irrun *R, irblock *pb, const int64_t *st, int64_t *budget);

// Whether the block can take so many slots of the enclosing slot q's
// segment, from start, as one batch: each of its runs is of words and in
// bounds.
static int ir_stream_ok(irrun *R, irblock *pb, irblock *b, int64_t q, int64_t start, int64_t take) {
  for (const int64_t *st = b->stmts; st[0] != IR_FINISH && st[0] != IR_RESULTS; st += st[1]) {
    if (st[0] != IR_LOADRUN) continue;
    const uint64_t *a = (const uint64_t *)R->arrs[st[3]]->payload;
    uint64_t size = PARR_SIZE(a[0]), base;
    if (!PARR_WORDS(a[0])) return 0;
    if (st[4] == 1) base = (uint64_t)st[5];
    else {
      int o = -1;
      for (int i = 0; i < b->nimports; i++)
        if (b->imports[2 * i + 1] == st[5]) o = (int)b->imports[2 * i];
      if (st[4] != 0 || o < 0) return 0;
      base = pb->isk[o] ? pb->kv[o] : ir_data(pb, o)[q];
    }
    uint64_t from = base + (uint64_t)start;
    if (from > size || (uint64_t)take > size - from) return 0;
  }
  return 1;
}

// The inputs of a total over the batch, k columns: the starting value
// where a slot isn't present (reduce and scan), or as they are.
static void ir_inputs(irblock *b, const int64_t *xs, int k, const int64_t *present, const uint64_t *z, int withz,
                      uint64_t *tmp, const uint64_t **x) {
  irw p = ir_atom(b, present);
  for (int g = 0; g < k; g++) {
    irw o = ir_atom(b, xs + 2 * g);
    if (!o.k && (!withz || (p.k && (p.w & 1)))) { x[g] = o.p; continue; }
    uint64_t *t = tmp + (size_t)g * IRB;
    if (withz)
      for (int64_t i = 0; i < b->T; i++) t[i] = BAT(p, i) ? WAT(o, i) : z[g];
    else
      for (int64_t i = 0; i < b->T; i++) t[i] = o.w;
    x[g] = t;
  }
}

// A left fold of one word by a sum (sum_plan: 1 of Floats, 2 of words)
// over a piece of the batch, skipping slots that aren't present; with
// out, each present slot's running value.
static void ir_fold_sum(int sp, uint64_t *acc, irw x, irw p, int64_t t, int64_t n, uint64_t *out) {
  if (sp == 1) {
    double a;
    memcpy(&a, acc, 8);
    for (int64_t i = t; i < t + n; i++) {
      if (!BAT(p, i)) continue;
      uint64_t w = WAT(x, i);
      double d;
      memcpy(&d, &w, 8);
      a = a + d;
      if (out) memcpy(&out[i], &a, 8);
    }
    memcpy(acc, &a, 8);
  } else {
    uint64_t a = *acc;
    for (int64_t i = t; i < t + n; i++) {
      if (!BAT(p, i)) continue;
      a += WAT(x, i);
      if (out) out[i] = a;
    }
    *acc = a;
  }
}

// A fold's function laid out so that a slot's step keeps everything in
// registers: each operand of each of its (few) steps is one of the
// accumulator's words, of the element's words, of the earlier steps'
// results, or a number. (The plan's own table, 'scalar_go', keeps every
// value in memory, which a serial fold then waits on at every step.)
#define FP_STEPS 6
#define FP_WORDS 4
enum { FP_A = 0, FP_X = FP_WORDS, FP_T = 2 * FP_WORDS, FP_K = 2 * FP_WORDS + FP_STEPS };
typedef struct {
  int n, bits;
  uint8_t op[FP_STEPS], src[FP_STEPS][3], res;
  uint64_t kv[FP_STEPS][3], resk;
} fastplan;

// An operand: where it is from, and its number if it is one. 0 if it
// can't be laid out.
static int fp_operand(int64_t cls, int64_t v, const uint64_t *caps, int ncaps, int k, int nx, uint8_t *src,
                      uint64_t *kv) {
  if (cls == CONST) { *src = FP_K; *kv = (uint64_t)v; return 1; }
  if (cls == STEP) { *src = (uint8_t)(FP_T + v); return v < FP_STEPS; }
  if (v < ncaps) { *src = FP_K; *kv = caps[v]; return 1; }
  v -= ncaps;
  if (v < k) { *src = (uint8_t)(FP_A + v); return 1; }
  v -= k;
  if (v < nx) { *src = (uint8_t)(FP_X + v); return 1; }
  return 0;
}

static int fp_make(fastplan *f, const int64_t *plan, const uint64_t *caps, int ncaps, int k, int nx) {
  int n = (int)plan[0];
  if (n > FP_STEPS || k > FP_WORDS || nx > FP_WORDS) return 0;
  f->n = n;
  f->bits = plan[3] != 0;
  for (int j = 0; j < n; j++) {
    const int64_t *st = plan + HDR_WORDS + j * STEP_WORDS;
    int op = sop_of_step(st), nops = (int)st[4];
    if (!op || nops > 3) return 0;
    f->op[j] = (uint8_t)op;
    for (int i = 0; i < 3; i++) {
      f->src[j][i] = FP_K;
      f->kv[j][i] = 0;
      if (i < nops && !fp_operand(st[5 + 2 * i], st[6 + 2 * i], caps, ncaps, k, nx, &f->src[j][i], &f->kv[j][i]))
        return 0;
      if (f->src[j][i] >= FP_T && f->src[j][i] < FP_K && f->src[j][i] - FP_T >= j) return 0;
    }
  }
  return fp_operand(plan[1], plan[2], caps, ncaps, k, nx, &f->res, &f->resk) && (f->res < FP_T || f->res >= FP_K || f->res - FP_T < n);
}

#define FP_PICK(s, kvv)                                                                                               \
  ({                                                                                                                  \
    uint64_t v_;                                                                                                      \
    switch (s) {                                                                                                      \
    case FP_A: v_ = a0; break;                                                                                        \
    case FP_A + 1: v_ = a1; break;                                                                                    \
    case FP_A + 2: v_ = a2; break;                                                                                    \
    case FP_A + 3: v_ = a3; break;                                                                                    \
    case FP_X: v_ = x0; break;                                                                                        \
    case FP_X + 1: v_ = x1; break;                                                                                    \
    case FP_X + 2: v_ = x2; break;                                                                                    \
    case FP_X + 3: v_ = x3; break;                                                                                    \
    case FP_T: v_ = t0; break;                                                                                        \
    case FP_T + 1: v_ = t1; break;                                                                                    \
    case FP_T + 2: v_ = t2; break;                                                                                    \
    case FP_T + 3: v_ = t3; break;                                                                                    \
    case FP_T + 4: v_ = t4; break;                                                                                    \
    case FP_T + 5: v_ = t5; break;                                                                                    \
    default: v_ = (kvv); break;                                                                                       \
    }                                                                                                                 \
    v_;                                                                                                               \
  })
#define FP_STEP(j, tj)                                                                                                \
  if (f->n > j &&                                                                                                     \
      !sop_eval(f->op[j], FP_PICK(f->src[j][0], f->kv[j][0]), FP_PICK(f->src[j][1], f->kv[j][1]),                     \
                FP_PICK(f->src[j][2], f->kv[j][2]), &tj))                                                             \
    return 0;

static inline __attribute__((always_inline)) int fp_eval(const fastplan *f, uint64_t a0, uint64_t a1, uint64_t a2, uint64_t a3, uint64_t x0,
                          uint64_t x1, uint64_t x2, uint64_t x3, uint64_t *r) {
  uint64_t t0 = 0, t1 = 0, t2 = 0, t3 = 0, t4 = 0, t5 = 0;
  FP_STEP(0, t0)
  FP_STEP(1, t1)
  FP_STEP(2, t2)
  FP_STEP(3, t3)
  FP_STEP(4, t4)
  FP_STEP(5, t5)
  uint64_t res = FP_PICK(f->res, f->resk);
  *r = f->bits ? (res & 1) : res;
  return 1;
}

// A left fold of k words over n slots of the batch from t, skipping slots
// that aren't present, by functions laid out with 'fp_make' (one for each
// word; NULL: the word is the given argument); with outs, each present
// slot's running value. 0 if a step failed.
static int ir_fold_fast(const fastplan *fs, const int64_t *pass, int k, int nx, uint64_t *acc, const irw *x, irw p,
                        int64_t t, int64_t n, uint64_t *const *o) {
  uint64_t a[FP_WORDS] = {0, 0, 0, 0}, xs[FP_WORDS] = {0, 0, 0, 0};
  for (int g = 0; g < k; g++) a[g] = acc[g];
  uint64_t a0 = a[0], a1 = a[1], a2 = a[2], a3 = a[3];
  for (int64_t i = t; i < t + n; i++) {
    if (!BAT(p, i)) continue;
    for (int j = 0; j < nx; j++) xs[j] = WAT(x[j], i);
    uint64_t r[FP_WORDS] = {a0, a1, a2, a3};
    for (int g = 0; g < k; g++) {
      if (pass[g] >= 0) {
        uint64_t as[FP_WORDS] = {a0, a1, a2, a3};
        r[g] = pass[g] < k ? as[pass[g]] : xs[pass[g] - k];
      } else if (!fp_eval(&fs[g], a0, a1, a2, a3, xs[0], xs[1], xs[2], xs[3], &r[g]))
        return 0;
    }
    a0 = r[0]; a1 = r[1]; a2 = r[2]; a3 = r[3];
    if (o) {
      if (k > 0) o[0][i] = a0;
      if (k > 1) o[1][i] = a1;
      if (k > 2) o[2][i] = a2;
      if (k > 3) o[3][i] = a3;
    }
  }
  a[0] = a0; a[1] = a1; a[2] = a2; a[3] = a3;
  for (int g = 0; g < k; g++) acc[g] = a[g];
  return 1;
}

// One word of a fold whose function for it reads no other word of the
// accumulator: that word alone over the piece, by a loop of its own if
// the function is one 'serial_core' has (the accumulator and one other
// value under an operation; the accumulator times a number, plus the
// other; the one of the two that a comparison picks), else step by step.
static int ir_fold_word(const fastplan *f, int g, int nx, uint64_t *acc, const irw *x, irw p, int64_t t, int64_t n,
                        uint64_t *o) {
  if (p.k && !(p.w & 1)) return 1;
#define FP_ISA(s) ((s) == FP_A + g)
#define FP_ISV(s) (((s) >= FP_X && (s) < FP_T) || (s) == FP_K)
  int form = -1, tj = 0, ti = 0, op = f->op[0], op2 = SOP_none;
  uint64_t cst = 0;
  if (f->n == 1 && f->res == FP_T) {
    if (FP_ISA(f->src[0][0]) && FP_ISV(f->src[0][1])) { form = 0; ti = 1; }
    else if (FP_ISV(f->src[0][0]) && FP_ISA(f->src[0][1])) { form = 1; ti = 0; }
  } else if (f->n == 2 && f->res == FP_T + 1 && f->op[1] == SOP_select && f->src[1][0] == FP_T) {
    int accFirst = -1, accWhen = -1;
    if (FP_ISA(f->src[0][0]) && FP_ISV(f->src[0][1])) { accFirst = 1; ti = 1; }
    else if (FP_ISV(f->src[0][0]) && FP_ISA(f->src[0][1])) { accFirst = 0; ti = 0; }
    if (accFirst >= 0) {
      int ts = f->src[0][ti];
      uint64_t tk = f->kv[0][ti];
#define FP_SAME(i) (f->src[1][i] == ts && (ts != FP_K || f->kv[1][i] == tk))
      if (FP_ISA(f->src[1][1]) && FP_SAME(2)) accWhen = 1;
      else if (FP_SAME(1) && FP_ISA(f->src[1][2])) accWhen = 0;
#undef FP_SAME
      if (accWhen >= 0) form = 6 + accFirst + 2 * accWhen;
    }
  } else if (f->n == 2 && f->res == FP_T + 1) {
    int accFirst = -1, mulFirst = -1;
    if (FP_ISA(f->src[0][0]) && f->src[0][1] == FP_K) { accFirst = 1; cst = f->kv[0][1]; }
    else if (f->src[0][0] == FP_K && FP_ISA(f->src[0][1])) { accFirst = 0; cst = f->kv[0][0]; }
    if (f->src[1][0] == FP_T && FP_ISV(f->src[1][1])) { mulFirst = 1; ti = 1; }
    else if (FP_ISV(f->src[1][0]) && f->src[1][1] == FP_T) { mulFirst = 0; ti = 0; }
    if (accFirst >= 0 && mulFirst >= 0) { form = 2 + accFirst + 2 * mulFirst; tj = 1; op2 = f->op[1]; }
  }
#undef FP_ISA
#undef FP_ISV
  if (form >= 0) {
    int ts = f->src[tj][ti];
    const uint64_t *tp = NULL;
    uint64_t tconst = f->kv[tj][ti];
    if (ts != FP_K) {
      irw xv = x[ts - FP_X];
      if (xv.k) tconst = xv.w;
      else tp = xv.p + t;
    }
    int64_t r = serial_core(op, op2, form, cst, &acc[g], tp, tconst, p.k ? NULL : p.p, t, n, o ? o + t : NULL);
    if (r >= 0) return (int)r;
  }
  uint64_t a = acc[g], xs[FP_WORDS] = {0, 0, 0, 0};
  for (int64_t i = t; i < t + n; i++) {
    if (!BAT(p, i)) continue;
    for (int j = 0; j < nx; j++) xs[j] = WAT(x[j], i);
    if (!fp_eval(f, g == 0 ? a : 0, g == 1 ? a : 0, g == 2 ? a : 0, g == 3 ? a : 0, xs[0], xs[1], xs[2], xs[3], &a))
      return 0;
    if (o) o[i] = a;
  }
  acc[g] = a;
  return 1;
}

// A fold over a piece ('ir_fold_fast'): word by word, if no word's
// function reads another word of the accumulator.
static int ir_fold_piece(const fastplan *fs, const int64_t *pass, int k, int nx, uint64_t *acc, const irw *x, irw p,
                         int64_t t, int64_t n, uint64_t *const *o) {
  int apart = 1;
  for (int g = 0; g < k && apart; g++) {
    if (pass[g] >= 0) { apart = 0; break; }
    const fastplan *f = &fs[g];
    for (int j = 0; j < f->n; j++)
      for (int i = 0; i < 3; i++)
        if (f->src[j][i] < FP_X && f->src[j][i] != FP_A + g) apart = 0;
    if (f->res < FP_X && f->res != FP_A + g) apart = 0;
  }
  if (!apart) return ir_fold_fast(fs, pass, k, nx, acc, x, p, t, n, o);
  for (int g = 0; g < k; g++)
    if (!ir_fold_word(&fs[g], g, nx, acc, x, p, t, n, o ? o[g] : NULL)) return 0;
  return 1;
}

// The functions of a fold laid out for 'ir_fold_fast', if every one can be.
static int ir_fold_plans(const tlam *L, int nx, fastplan *fs) {
  if (L->k > FP_WORDS || nx > FP_WORDS) return 0;
  for (int g = 0; g < L->k; g++)
    if (L->pass[g] < 0 && !fp_make(&fs[g], L->plans[g], L->caps, L->ncaps, L->k, nx)) return 0;
  return 1;
}

// The first of n bits from a place that is set: how far it is from the
// place, or n if none is.
static int64_t ir_first_bit(const uint64_t *p, int64_t from, int64_t n) {
  int64_t i = from, end = from + n;
  while (i < end) {
    uint64_t w = p[i >> 6] >> (i & 63);
    if (w) {
      int64_t at = i + __builtin_ctzll(w);
      return at < end ? at - from : n;
    }
    i = (i | 63) + 1;
  }
  return n;
}

// Sets n bits from a place, all to v.
static void ir_fill_bits(uint64_t *d, int64_t from, int64_t n, int v) {
  int64_t i = from, end = from + n;
  while (i < end) {
    int64_t w = i >> 6, lo = i & 63, hi = end - (i - lo) < 64 ? end - (i - lo) : 64;
    uint64_t m = (hi == 64 ? ~(uint64_t)0 : (((uint64_t)1 << hi) - 1)) & ~(((uint64_t)1 << lo) - 1);
    d[w] = v ? (d[w] | m) : (d[w] & ~m);
    i = i - lo + 64;
  }
}

// A statement over the block's batch. 1, or -1 if the run is abandoned.
// The state of a reduction carried from segment to segment: after the
// header and the 8 accumulators, the elements not yet in them (fewer than
// 128), how many, and the number of the enclosing segment it is of.
#define IR_JOIN_BUF 9
#define IR_JOIN_COUNT (IR_JOIN_BUF + 128)
#define IR_JOIN_SEEN (IR_JOIN_COUNT + 1)
// whether that segment's reduction is still to be ended; then the
// reductions ended here, each the number of the enclosing segment it was
// of and its value: those of the enclosing batch's segments before the
// one being run, which the enclosing block's close reads when its batch
// is done
#define IR_JOIN_LIVE (IR_JOIN_SEEN + 1)
#define IR_JOIN_DONE (IR_JOIN_LIVE + 1)
#define IR_JOIN_ENDED (IR_JOIN_DONE + 1)
#define IR_JOIN_WORDS (IR_JOIN_ENDED + 2 * IRSEG)

// Whether a total starts again with a piece of the batch: at the start of
// a segment, and, for one that carries on from a segment to the next
// (reach 1), only if the segment is the first under its segment of the
// enclosing block that the total has seen (seen: a word of its state).
static inline int ir_begins(irblock *b, int s, int64_t reach, const int64_t *an, uint64_t *seen) {
  if (b->segstart[s] != 0) return 0;
  if (!reach) return 1;
  // (told to start again where a Boolean of the enclosing slot is true:
  // [whether, the atom]. The enclosing block is run a slot at a time, so
  // the batch is of one enclosing slot)
  if (an[0]) {
    irw a = ir_atom(b, an + 1);
    if (BAT(a, 0)) { *seen = (uint64_t)b->segeras[reach - 1][s]; return 1; }
  }
  uint64_t era = (uint64_t)b->segeras[reach - 1][s];
  if (era == *seen) return 0;
  *seen = era;
  return 1;
}

// The state of a reduction of values of k words (or by a function that
// passes a word through) carried from segment to segment: the 8
// accumulators; the elements not yet in them (fewer than 128), a column
// for each word; how many; the enclosing segment it is of; whether it is
// still to be ended; how many are ended here (below); whether a round of
// 128 has been done; the lanes' tree of the starting value, and whether
// that is worked out; then the reductions ended here, each the enclosing
// segment's number and the k words.
#define IRJ_BUF(k) (8 * (int64_t)(k))
#define IRJ_COUNT(k) (IRJ_BUF(k) + 128 * (int64_t)(k))
#define IRJ_SEEN(k) (IRJ_COUNT(k) + 1)
#define IRJ_LIVE(k) (IRJ_COUNT(k) + 2)
#define IRJ_DONE(k) (IRJ_COUNT(k) + 3)
#define IRJ_ROUNDS(k) (IRJ_COUNT(k) + 4)
#define IRJ_Z(k) (IRJ_COUNT(k) + 5)
#define IRJ_ZSET(k) (IRJ_Z(k) + (int64_t)(k))
#define IRJ_ENDED(k) (IRJ_ZSET(k) + 1)
#define IRJ_WORDS(k) (IRJ_ENDED(k) + IRSEG * (1 + (int64_t)(k)))
// (compiled code that keeps such a reduction: its end, a function of the
// state and where the result goes, giving 1 if a step failed; then what
// that reads, Unison.Runtime.Loop.IR.Kernel's 'irjFn')
#define IRJ_FN(k) IRJ_WORDS(k)

// The end of such a reduction, from its state: as the end of a segment's
// reduce is (a segment shorter than a vector starts from the lanes' tree
// of the starting value).
static int ir_join_end(const tlam *T, const uint64_t *a, uint64_t *res) {
  int k = T->k;
  int64_t have = (int64_t)a[IRJ_COUNT(k)];
  const uint64_t *bp[k];
  for (int g = 0; g < k; g++) bp[g] = a + IRJ_BUF(k) + (int64_t)g * 128;
  int64_t from = 0;
  if (!a[IRJ_ROUNDS(k)] && have < 8) {
    memcpy(res, a + IRJ_Z(k), (size_t)k * 8);
  } else {
    uint64_t acc[8 * k];
    memcpy(acc, a, sizeof acc);
    if (!ir_red_run(T, acc, bp, have) || !ir_red_lanes(T, acc, res)) return 0;
    from = (have / 8) * 8;
  }
  for (int64_t i = from; i < have; i++) {
    uint64_t e[k];
    for (int g = 0; g < k; g++) e[g] = bp[g][i];
    if (!tcombine(T, res, e, res)) return 0;
  }
  return 1;
}

static int ir_stmt(irrun *R, irblock *b, const int64_t *st) {
  int64_t T = b->T;
  switch (st[0]) {
  case IR_APPLY: {
    int dst = (int)st[2], nargs = (int)st[4];
    const int64_t *pl = R->prog + R->prog[5] + 3 * st[3];
    const int64_t *plan = (const int64_t *)(intptr_t)pl[0];
    int bits = (int)pl[2];
    uint8_t *arr[nargs > 0 ? nargs : 1];
    int64_t off[nargs > 0 ? nargs : 1];
    uint64_t w[nargs > 0 ? nargs : 1];
    uint64_t fake[nargs > 0 ? nargs : 1][2], dfake[2];
    int allk = 1;
    for (int i = 0; i < nargs; i++) {
      irw o = ir_atom(b, st + 5 + 2 * i);
      off[i] = 0;
      w[i] = o.w;
      arr[i] = o.k ? NULL : as_arr(fake[i], o.p);
      allk &= o.k;
    }
    uint64_t *d = ir_data(b, dst);
    int64_t n = allk ? 1 : T;
    if (bits) memset(d, 0, (size_t)((n + 63) / 64) * 8);
    if (n > 0 && run_plan_n(plan, (void *)(intptr_t)pl[1], as_arr(dfake, d), 0, arr, off, w, n) != n) return -1;
    if (allk) ir_const(b, dst, bits ? (d[0] & 1) : d[0]);
    else b->isk[dst] = 0;
    return 1;
  }
  case IR_AND:
  case IR_OR: {
    int dst = (int)st[2];
    irw x = ir_atom(b, st + 3), y = ir_atom(b, st + 5);
    int and = st[0] == IR_AND;
    if (x.k && y.k) { ir_const(b, dst, and ? (x.w & y.w & 1) : ((x.w | y.w) & 1)); return 1; }
    uint64_t *d = ir_data(b, dst);
    int64_t nw = (T + 63) / 64;
    for (int64_t i = 0; i < nw; i++) {
      uint64_t u = x.k ? ((x.w & 1) ? ~0ull : 0) : x.p[i], v = y.k ? ((y.w & 1) ? ~0ull : 0) : y.p[i];
      d[i] = and ? (u & v) : (u | v);
    }
    b->isk[dst] = 0;
    return 1;
  }
  case IR_NOT: {
    int dst = (int)st[2];
    irw x = ir_atom(b, st + 3);
    if (x.k) { ir_const(b, dst, (~x.w) & 1); return 1; }
    uint64_t *d = ir_data(b, dst);
    for (int64_t i = 0; i < (T + 63) / 64; i++) d[i] = ~x.p[i];
    b->isk[dst] = 0;
    return 1;
  }
  case IR_SELECT: {
    int dst = (int)st[2];
    irw c = ir_atom(b, st + 3), x = ir_atom(b, st + 5), y = ir_atom(b, st + 7);
    if (c.k && x.k && y.k) { ir_const(b, dst, (c.w & 1) ? x.w : y.w); return 1; }
    uint64_t *d = ir_data(b, dst);
    for (int64_t i = 0; i < T; i++) d[i] = BAT(c, i) ? WAT(x, i) : WAT(y, i);
    b->isk[dst] = 0;
    return 1;
  }
  case IR_EQ:
  case IR_LT:
  case IR_TRUTHY: {
    int dst = (int)st[2];
    irw x = ir_atom(b, st + 3), y = st[0] == IR_TRUTHY ? (irw){1, 0, NULL} : ir_atom(b, st + 5);
    int op = (int)st[0];
#define IRCMP(u, v) (op == IR_EQ ? (u) == (v) : op == IR_LT ? (u) < (v) : (u) != 0)
    if (x.k && y.k) { ir_const(b, dst, IRCMP(x.w, y.w)); return 1; }
    uint64_t *d = ir_data(b, dst);
    for (int64_t i = 0; i < T; i += 64) {
      uint64_t bitsw = 0;
      int64_t lim = T - i < 64 ? T - i : 64;
      for (int64_t j = 0; j < lim; j++) bitsw |= (uint64_t)IRCMP(WAT(x, i + j), WAT(y, i + j)) << j;
      d[i / 64] = bitsw;
    }
#undef IRCMP
    b->isk[dst] = 0;
    return 1;
  }
  case IR_TOWORD: {
    int dst = (int)st[2];
    irw x = ir_atom(b, st + 3);
    if (x.k) { ir_const(b, dst, x.w & 1); return 1; }
    uint64_t *d = ir_data(b, dst);
    for (int64_t i = 0; i < T; i++) d[i] = (uint64_t)get_bit(x.p, i);
    b->isk[dst] = 0;
    return 1;
  }
  case IR_INDEX: {
    int dst = (int)st[2];
    uint64_t *d = ir_data(b, dst);
    int64_t t = 0;
    for (int s = 0; s < b->nseg; s++) {
      int64_t n = b->segcount[s], from = b->segstart[s];
      uint64_t *restrict ds = d + t;
      for (int64_t i = 0; i < n; i++) ds[i] = (uint64_t)(from + i);
      t += n;
    }
    b->isk[dst] = 0;
    return 1;
  }
  case IR_SIZE: {
    const uint64_t *a = (const uint64_t *)R->arrs[st[3]]->payload;
    ir_const(b, (int)st[2], PARR_SIZE(a[0]));
    return 1;
  }
  case IR_SEARCH: {
    // each word's place in the array, taken as sorted (Loop.searchSorted)
    int dst = (int)st[2];
    const uint64_t *a = (const uint64_t *)R->arrs[st[3]]->payload;
    irw q = ir_atom(b, st + 4);
    if (q.k) {
      ir_const(b, dst, arr_search(a, q.w));
      return 1;
    }
    uint64_t *d = ir_data(b, dst);
    for (int64_t i = 0; i < T; i++) d[i] = arr_search(a, WAT(q, i));
    b->isk[dst] = 0;
    return 1;
  }
  case IR_LOAD: {
    int dst = (int)st[2];
    const uint64_t *a = (const uint64_t *)R->arrs[st[3]]->payload;
    uint64_t size = PARR_SIZE(a[0]);
    // (not words: Bits, or elements stored in fewer bits, each widened)
    int other = !PARR_WORDS(a[0]);
    irw ix = ir_atom(b, st + 4);
    if (ix.k) {
      ir_const(b, dst, ix.w < size ? (other ? arr_get(a, ix.w) : arr_data(a)[ix.w]) : 0);
      return 1;
    }
    uint64_t *d = ir_data(b, dst);
    // (a slot that isn't present can hold any index: out of bounds, 0)
    for (int64_t i = 0; i < T; i++) {
      uint64_t j = WAT(ix, i);
      d[i] = j < size ? (other ? arr_get(a, j) : arr_data(a)[j]) : 0;
    }
    b->isk[dst] = 0;
    return 1;
  }
  case IR_LOADRUN: {
    // consecutive elements, from a base plus each slot's place in its
    // segment (the enclosing block has checked the run)
    int dst = (int)st[2];
    const uint64_t *a = (const uint64_t *)R->arrs[st[3]]->payload;
    uint64_t size = PARR_SIZE(a[0]);
    // (not words: Bits, or elements stored in fewer bits, each widened)
    int other = !PARR_WORDS(a[0]);
    irw base = ir_atom(b, st + 4);
    b->view[dst] = NULL;
    b->isk[dst] = 0;
    // one piece of a segment: the array's own memory stands for the slot
    if (b->nseg == 1 && !other) {
      uint64_t from = WAT(base, 0) + (uint64_t)b->segstart[0];
      if (from <= size && (uint64_t)T <= size - from) {
        b->view[dst] = (uint8_t *)(arr_data(a) + from);
        return 1;
      }
    }
    if (T > IRB) return -1;
    uint64_t *d = ir_data(b, dst);
    int64_t t = 0;
    for (int s = 0; s < b->nseg; s++) {
      int64_t n = b->segcount[s];
      uint64_t from = WAT(base, t) + (uint64_t)b->segstart[s];
      // (in bounds: the elements as words, widened if they are stored in
      // fewer bits)
      if (from <= size && (uint64_t)n <= size - from) arr_widen_run(a, from, n, d + t);
      else
        for (int64_t i = 0; i < n; i++) {
          uint64_t j = from + (uint64_t)i;
          d[t + i] = j < size ? (other ? arr_get(a, j) : arr_data(a)[j]) : 0;
        }
      t += n;
    }
    b->isk[dst] = 0;
    return 1;
  }
  case IR_LOADSTEP: {
    // [op, len, dst, array, base, step]: elements a step apart, from a
    // base plus each slot's place in its segment times the step
    int dst = (int)st[2];
    const uint64_t *a = (const uint64_t *)R->arrs[st[3]]->payload;
    uint64_t size = PARR_SIZE(a[0]);
    // (not words: Bits, or elements stored in fewer bits, each widened)
    int other = !PARR_WORDS(a[0]);
    irw base = ir_atom(b, st + 4), step = ir_atom(b, st + 6);
    if (T > IRB) return -1;
    uint64_t *d = ir_data(b, dst);
    int64_t t = 0;
    for (int s = 0; s < b->nseg; s++) {
      int64_t n = b->segcount[s];
      uint64_t sp = WAT(step, t), j = WAT(base, t) + (uint64_t)b->segstart[s] * sp;
      for (int64_t i = 0; i < n; i++, j += sp)
        d[t + i] = j < size ? (other ? arr_get(a, j) : arr_data(a)[j]) : 0;
      t += n;
    }
    b->isk[dst] = 0;
    return 1;
  }
  case IR_WITHIN: {
    // [op, len, dst, base, step, count, bound]: whether the numbers from
    // the base by the step (an Int), so many of them, are all at least 0
    // and below the bound
    int dst = (int)st[2];
    irw base = ir_atom(b, st + 3), step = ir_atom(b, st + 5), cnt = ir_atom(b, st + 7), bound = ir_atom(b, st + 9);
#define IRWITHIN(i)                                                                                                   \
  ({                                                                                                                  \
    uint64_t n_ = WAT(cnt, i), b_ = WAT(base, i), m_ = WAT(bound, i);                                                 \
    int64_t s_, e_;                                                                                                   \
    !n_ || (b_ < m_ && n_ < (1ull << 62) && !__builtin_mul_overflow((int64_t)(n_ - 1), (int64_t)WAT(step, i), &s_) && \
            !__builtin_add_overflow((int64_t)b_, s_, &e_) && e_ >= 0 && (uint64_t)e_ < m_);                           \
  })
    if (base.k && step.k && cnt.k && bound.k) { ir_const(b, dst, (uint64_t)IRWITHIN(0)); return 1; }
    uint64_t *d = ir_data(b, dst);
    for (int64_t i = 0; i < T; i += 64) {
      uint64_t bitsw = 0;
      int64_t lim = T - i < 64 ? T - i : 64;
      for (int64_t j = 0; j < lim; j++) bitsw |= (uint64_t)IRWITHIN(i + j) << j;
      d[i / 64] = bitsw;
    }
#undef IRWITHIN
    b->isk[dst] = 0;
    return 1;
  }
  case IR_ADD: {
    int dst = (int)st[2];
    irw x = ir_atom(b, st + 3), y = ir_atom(b, st + 5);
    if (x.k && y.k) { ir_const(b, dst, x.w + y.w); return 1; }
    uint64_t *d = ir_data(b, dst);
    for (int64_t i = 0; i < T; i++) d[i] = WAT(x, i) + WAT(y, i);
    b->isk[dst] = 0;
    return 1;
  }
  case IR_KERNEL: {
    // [op, len, the function for a batch that is one piece of a segment,
    // the function for any batch, their numbers, n, then n inputs (a slot,
    // whether it is of Booleans, whether it is the enclosing block's), m,
    // then m outputs (a slot, whether it is of Booleans)]: some Lets as
    // compiled code (Unison.Runtime.Loop.IR.Kernel) over the batch. In one
    // piece of a segment, the enclosing block's variables are one value
    // each, which the first function reads once. Any other input that is
    // one value for every slot is eight copies of it, which a function
    // reads again for each vector.
    int nin = (int)st[5];
    const int64_t *in = st + 6;
    int nout = (int)in[3 * nin];
    const int64_t *out = in + 3 * nin + 1;
    int one = b->nseg == 1;
    const void *ins[nin > 0 ? nin : 1];
    int64_t strides[nin > 0 ? nin : 1];
    uint64_t splat[nin > 0 ? nin : 1][8];
    void *outs[nout > 0 ? nout : 1];
    for (int i = 0; i < nin; i++) {
      int s = (int)in[3 * i];
      if (one && in[3 * i + 2] && b->isk[s]) {
        ins[i] = &b->kv[s];
        strides[i] = 0;
      } else if (one && in[3 * i + 2]) {
        // (not expected: the function for any batch)
        one = 0;
        i = -1;
      } else if (b->isk[s]) {
        uint64_t w = in[3 * i + 1] ? ((b->kv[s] & 1) ? ~0ull : 0) : b->kv[s];
        for (int l = 0; l < 8; l++) splat[i][l] = w;
        ins[i] = splat[i];
        strides[i] = 0;
      } else {
        ins[i] = ir_data(b, s);
        strides[i] = 1;
      }
    }
    for (int o = 0; o < nout; o++) {
      int s = (int)out[2 * o];
      outs[o] = ir_data(b, s);
      b->isk[s] = 0;
    }
    int64_t (*f)(int64_t, const void **, const int64_t *, void **, const uint64_t *) =
        (int64_t (*)(int64_t, const void **, const int64_t *, void **, const uint64_t *))(intptr_t)st[one ? 2 : 3];
    return f(T, ins, strides, outs, (const uint64_t *)(intptr_t)st[4]) ? -1 : 1;
  }
  case IR_NATIVE: {
    // [op, len, the function, its numbers, its state, the state's words,
    // where its results go (0: this block's slots, listed after their
    // number; 1: the enclosing block's, from the given place among the
    // loop's, as many as given), n, then n inputs (a slot, whether it is
    // of Booleans, and 1 if it has to be one value, 2 if it is the enclosing
    // block's: one value for each segment), m, ...]: a total and
    // the Lets only it reads, as compiled code over the batch's pieces
    // (Unison.Runtime.Loop.IR.Kernel, stage)
    int nin = (int)st[8];
    const int64_t *in = st + 9;
    int nout = (int)in[3 * nin];
    const void *ins[nin > 0 ? nin : 1];
    int64_t strides[nin > 0 ? nin : 1];
    uint64_t splat[nin > 0 ? nin : 1][8];
    void *outs[nout > 0 ? nout : 1];
    for (int i = 0; i < nin; i++) {
      int s = (int)in[3 * i];
      strides[i] = 0;
      if (in[3 * i + 2] == 2 && !b->isk[s]) {
        // (the enclosing block's variable: its column there, which the
        // code reads at each segment's slot)
        int o = -1;
        for (int j = 0; j < b->nimports; j++)
          if (b->imports[2 * j + 1] == s) o = (int)b->imports[2 * j];
        if (o < 0) return -1;
        irblock *pb = b->parent;
        if (pb->isk[o]) {
          uint64_t w = in[3 * i + 1] ? ((pb->kv[o] & 1) ? ~0ull : 0) : pb->kv[o];
          for (int l = 0; l < 8; l++) splat[i][l] = w;
          ins[i] = splat[i];
        } else {
          ins[i] = ir_data(pb, o);
          strides[i] = 1;
        }
      } else if (in[3 * i + 2] == 1) {
        if (!b->isk[s]) return -1;
        ins[i] = &b->kv[s];
      } else if (b->isk[s]) {
        uint64_t w = in[3 * i + 1] ? ((b->kv[s] & 1) ? ~0ull : 0) : b->kv[s];
        for (int l = 0; l < 8; l++) splat[i][l] = w;
        ins[i] = splat[i];
      } else {
        ins[i] = ir_data(b, s);
        strides[i] = 1;
      }
    }
    for (int o = 0; o < nout; o++) {
      irblock *ob = st[6] ? b->parent : b;
      int s = (int)(st[6] ? b->nested[9 + st[7] + o] : in[3 * nin + 1 + o]);
      outs[o] = ir_data(ob, s);
      ob->isk[s] = 0;
    }
    // then the arrays it reads itself: their number, and each one's
    const int64_t *ar = in + 3 * nin + 1 + (st[6] ? 0 : nout);
    int narr = (int)ar[0];
    const uint64_t *arrs[narr > 0 ? narr : 1];
    for (int i = 0; i < narr; i++) arrs[i] = (const uint64_t *)R->arrs[ar[1 + i]]->payload;
    // (and the numbers of the enclosing loops' segments, for a total
    // carried over them)
    int64_t seg[6] = {b->nseg, (int64_t)(intptr_t)b->segq, (int64_t)(intptr_t)b->segstart,
                      (int64_t)(intptr_t)b->segcount, (int64_t)(intptr_t)b->seglen, (int64_t)(intptr_t)b->segeras};
    int64_t (*f)(int64_t, const void **, const int64_t *, void **, const uint64_t *, uint64_t *, const int64_t *,
                 const uint64_t **) =
        (int64_t (*)(int64_t, const void **, const int64_t *, void **, const uint64_t *, uint64_t *, const int64_t *,
                     const uint64_t **))(intptr_t)st[2];
    return f(T, ins, strides, outs, (const uint64_t *)(intptr_t)st[3], ir_state(b, (int)st[4], (int)st[5]), seg, arrs)
               ? -1
               : 1;
  }
  case IR_UNTIL: {
    // [op, len, dst, state, a Boolean]: true at the slots of a segment up
    // to and including the first where the Boolean is true. The state:
    // whether a slot of the segment before this batch had it true
    int dst = (int)st[2];
    irw h = ir_atom(b, st + 4);
    uint64_t *passed = ir_state(b, (int)st[3], 1);
    uint64_t *d = ir_data(b, dst);
    int64_t t = 0;
    for (int s = 0; s < b->nseg; s++) {
      int64_t n = b->segcount[s], live = 0;
      if (b->segstart[s] == 0) *passed = 0;
      if (!*passed) {
        int64_t at = h.k ? ((h.w & 1) ? 0 : n) : ir_first_bit(h.p, t, n);
        if (at < n) { live = at + 1; *passed = 1; }
        else live = n;
      }
      ir_fill_bits(d, t, live, 1);
      ir_fill_bits(d, t + live, n - live, 0);
      t += n;
    }
    b->isk[dst] = 0;
    return 1;
  }
  case IR_CARRIED: {
    // [op, len, state, k, how many loops it is carried over, then for
    // each: slot, whether a Boolean, its starting value]: the batch is one
    // slot. The state's last word: the enclosing segment it last started
    // in (carried over enclosing loops, it starts again only under a new
    // one of theirs)
    static const int64_t never[3] = {0, 0, 0};
    uint64_t *S = ir_state(b, (int)st[2], (int)st[3] + 1);
    int begins = ir_begins(b, 0, st[4], never, &S[st[3]]);
    for (int g = 0; g < (int)st[3]; g++) {
      const int64_t *e = st + 5 + 4 * g;
      if (begins) {
        irw a = ir_atom(b, e + 2);
        S[g] = e[1] ? (uint64_t)BAT(a, 0) : WAT(a, 0);
      }
      ir_const(b, (int)e[0], S[g]);
    }
    return 1;
  }
  case IR_STEPS:
    // (what the block's steps are as a function: 'ir_steps')
    return 1;
  case IR_NEXT: {
    // [op, len, n, then for each: the Carried's state, the place there,
    // whether a Boolean, the value]
    for (int g = 0; g < (int)st[2]; g++) {
      const int64_t *e = st + 3 + 5 * g;
      irw a = ir_atom(b, e + 3);
      b->state[e[0]][e[1]] = e[2] ? (uint64_t)BAT(a, 0) : WAT(a, 0);
    }
    return 1;
  }
  case IR_LEAVE: {
    // [op, len, an Until's value, its Boolean, whether the rest of a
    // segment can be left]: nothing after the first slot where the
    // Boolean is true is stored or totalled. The batch that has that slot
    // ends with it, and so does the segment: for what follows in the
    // block, its totals give their values now, and a reduce, whose order
    // is by the segment's length, is of the segment's slots and no others
    if (!st[6] || b->nseg != 1 || T == 0) return 1;
    irw u = ir_atom(b, st + 2), h = ir_atom(b, st + 4);
    if (!BAT(u, T - 1) || BAT(h, T - 1)) {
      // (the value is true at the slots before the end, and false after)
      int64_t lo = 0, hi = T;
      while (lo < hi) {
        int64_t mid = lo + (hi - lo) / 2;
        if (BAT(u, mid)) lo = mid + 1;
        else hi = mid;
      }
      b->T = lo;
      b->segcount[0] = lo;
      // (and as many enclosing loops' segments as the number, less 1)
      b->stop = (int)st[6];
      b->seglen[0] = b->segstart[0] + b->segcount[0];
    }
    return 1;
  }
  case IR_STOREAT: {
    // [op, len, array, offset, value, present]: into the array itself
    uint64_t *a = (uint64_t *)R->arrs[st[2]]->payload;
    irw off = ir_atom(b, st + 3), v = ir_atom(b, st + 5), p = ir_atom(b, st + 7);
    int64_t t = 0;
    if (!PARR_WORDS(a[0])) {
      // elements stored in fewer bits: each word narrowed as a write of
      // it would be, a segment's run in one loop
      for (int s = 0; s < b->nseg; s++) {
        int64_t n = b->segcount[s];
        uint64_t at = WAT(off, t) + (uint64_t)b->segstart[s];
        if (p.k && (p.w & 1) && !v.k) arr_narrow_run(a, at, n, v.p + t);
        else
          for (int64_t i = 0; i < n; i++)
            if (BAT(p, t + i)) arr_put(a, at + (uint64_t)i, WAT(v, t + i));
        t += n;
      }
      return 1;
    }
    for (int s = 0; s < b->nseg; s++) {
      int64_t n = b->segcount[s];
      uint64_t *o = arr_data(a) + WAT(off, t) + (uint64_t)b->segstart[s];
      if (p.k && (p.w & 1) && !v.k) {
        // (already there, if the Apply wrote the array itself)
        if (v.p + t != o) memmove(o, v.p + t, (size_t)n * 8);
      } else
        for (int64_t i = 0; i < n; i++)
          if (BAT(p, t + i)) o[i] = WAT(v, t + i);
      t += n;
    }
    return 1;
  }
  case IR_CHECK: {
    irw p = ir_atom(b, st + 2), ok = ir_atom(b, st + 4);
    if (ok.k && (ok.w & 1)) return 1;
    if (p.k && !(p.w & 1)) return 1;
    // (64 slots at a time: a slot's bit of p and not ok)
    for (int64_t i = 0; i < T; i += 64) {
      uint64_t pw = p.k ? ~0ull : p.p[i / 64], bad = pw & ~(ok.k ? 0 : ok.p[i / 64]);
      if (T - i < 64) bad &= (1ull << (T - i)) - 1;
      if (bad) return -1;
    }
    return 1;
  }
  case IR_NESTED: {
    uint64_t *it = ir_state(b, (int)st[2], 11);
    it[0] = 0;
    it[1] = 0;
    it[2] = 0;
    int64_t budget = INT64_MAX;
    return ir_nested(R, b, st, &budget) < 0 ? -1 : 1;
  }
  case IR_SCAN:
  case IR_SCANLEFT: {
    // [op, len, state, fn, k, outs[k], zs[k atoms], nx, xs[nx atoms], present]
    int k = (int)st[4];
    const int64_t *outs = st + 5, *zs = outs + k, *xs = zs + 2 * k + 1, *present;
    int nx = (int)zs[2 * k];
    present = xs + 2 * nx;
    const int64_t *plans[k];
    void *scs[k];
    int64_t pass[k];
    uint64_t caps[present[2] > 0 ? present[2] : 1];
    tlam L = ir_fn(R, b, st[3], present + 2, plans, scs, pass, caps);
    // (after the numbers it captured: how many loops out it starts again;
    // the state's last word is the enclosing segment it last started in)
    int64_t reach = present[3 + 2 * present[2]];
    uint64_t z[k], *carry = ir_state(b, (int)st[2], 6 * k + 2);
    for (int g = 0; g < k; g++) z[g] = ir_atom(b, zs + 2 * g).w;
    uint64_t *o[k];
    for (int g = 0; g < k; g++) { o[g] = ir_data(b, (int)outs[g]); b->isk[outs[g]] = 0; }
    // (in a block run a slot at a time, a batch is one slot: the segment's
    // length is the loop's)
    if (st[0] == IR_SCAN) {
      // A scan told its segment's length (the loop is shorter than the
      // segment, or one of the loops the segment is made of): the
      // elements a batch has, at their places in the segment. Whole
      // blocks of 8 that a piece holds are done as any scan's; the others
      // an element at a time. The state: the running value, the enclosing
      // segment it last started in, the next element's place, and what
      // its block has left so far ('scan_one').
      uint64_t *S = ir_state(b, (int)st[2], k + 2 + 4 * k), *keep = S + k + 2;
      const uint64_t *x[k];
      ir_inputs(b, xs, k, present, z, 1, ir_tmp(b, (int)st[2], k), x);
      int sp = k == 1 && pass[0] < 0 ? sum_plan(plans[0], L.ncaps) : 0;
      int64_t t = 0;
      for (int s = 0; s < b->nseg; s++) {
        int64_t n = b->segcount[s];
        if (ir_begins(b, s, reach, present + 7 + 2 * present[2], &S[k])) { memcpy(S, z, sizeof z); S[k + 1] = 0; }
        if (n > 0) {
          int64_t pos = (int64_t)S[k + 1], i = 0;
          while (i < n) {
            if ((pos & 7) == 0 && n - i >= 8) {
              int64_t m = (n - i) & ~(int64_t)7;
              if (k == 1 && pass[0] < 0) {
                uint64_t xfake[2], ofake[2];
                uint8_t *xa = as_arr(xfake, x[0]), *oa = as_arr(ofake, o[0]);
                if (sp == 1) {
                  double zc;
                  memcpy(&zc, S, 8);
                  unison_numeric_scan_add_f64(oa, t + i, xa, t + i, m, zc);
                  S[0] = o[0][t + i + m - 1];
                } else if (sp == 2) {
                  unison_numeric_scan_add_u64(oa, t + i, xa, t + i, m, S[0]);
                  S[0] = o[0][t + i + m - 1];
                } else if (!unison_numeric_loop_scan_plan(plans[0], scs[0], L.caps, L.ncaps, oa, t + i, xa, t + i, m, S))
                  return -1;
              } else {
                const uint64_t *xp[k];
                uint64_t *op[k];
                for (int g = 0; g < k; g++) { xp[g] = x[g] + t + i; op[g] = o[g] + t + i; }
                if (!scan_tuple_run(&L, S, xp, op, m)) return -1;
              }
              pos += m;
              i += m;
              continue;
            }
            uint64_t e[k], out[k];
            for (int g = 0; g < k; g++) e[g] = x[g][t + i];
            if (!scan_one(&L, S, keep, pos, e, out)) return -1;
            for (int g = 0; g < k; g++) o[g][t + i] = out[g];
            pos++;
            i++;
          }
          S[k + 1] = (uint64_t)pos;
        }
        t += n;
      }
    } else if (k == 1 && nx == 1 && pass[0] < 0 && sum_plan(plans[0], L.ncaps)) {
      int sp = sum_plan(plans[0], L.ncaps);
      irw p = ir_atom(b, present), x = ir_atom(b, xs);
      int64_t t = 0;
      for (int s = 0; s < b->nseg; s++) {
        if (ir_begins(b, s, reach, present + 7 + 2 * present[2], &carry[k])) carry[0] = z[0];
        ir_fold_sum(sp, carry, x, p, t, b->segcount[s], o[0]);
        t += b->segcount[s];
      }
    } else {
      irw p = ir_atom(b, present);
      irw x[nx > 0 ? nx : 1];
      for (int j = 0; j < nx; j++) x[j] = ir_atom(b, xs + 2 * j);
      uint64_t args[k + nx], next[k];
      int64_t t = 0;
      fastplan fs[FP_WORDS];
      if (ir_fold_plans(&L, nx, fs)) {
        for (int s = 0; s < b->nseg; s++) {
          if (ir_begins(b, s, reach, present + 7 + 2 * present[2], &carry[k])) memcpy(carry, z, sizeof z);
          if (!ir_fold_piece(fs, pass, k, nx, carry, x, p, t, b->segcount[s], o)) return -1;
          t += b->segcount[s];
        }
        return 1;
      }
      for (int s = 0; s < b->nseg; s++) {
        if (ir_begins(b, s, reach, present + 7 + 2 * present[2], &carry[k])) memcpy(carry, z, sizeof z);
        for (int64_t i = 0; i < b->segcount[s]; i++, t++) {
          if (!BAT(p, t)) continue;
          for (int g = 0; g < k; g++) args[g] = carry[g];
          for (int j = 0; j < nx; j++) args[k + j] = WAT(x[j], t);
          for (int g = 0; g < k; g++) {
            if (pass[g] >= 0) next[g] = args[pass[g]];
            else if (!apply_words(plans[g], scs[g], L.caps, L.ncaps, args, k + nx, &next[g])) return -1;
          }
          for (int g = 0; g < k; g++) { carry[g] = next[g]; o[g][t] = next[g]; }
        }
      }
    }
    return 1;
  }
  case IR_EMIT: {
    // [op, len, kind (0 store, 1 append), buffer, nw, atoms, present]
    irbuf *u = &R->bufs[st[3]];
    int nw = (int)st[4], store = st[2] == 0;
    irw p = ir_atom(b, st + 5 + 2 * nw);
    irw ws[nw > 0 ? nw : 1];
    for (int j = 0; j < nw; j++) ws[j] = ir_atom(b, st + 5 + 2 * j);
    if (u->count + T > u->cap) {
      // (the run's arrays are as long as the loop: not expected)
      if (u->ext >= 0) return -1;
      int64_t cap = u->cap * 2 > u->count + T ? u->cap * 2 : u->count + T;
      for (int j = 0; j < u->width; j++) u->cols[j] = u->ocols[j] = realloc(u->ocols[j], (size_t)cap * 8);
      u->flags = u->oflags = realloc(u->oflags, (size_t)cap * 8);
      u->cap = u->ocap = cap;
    }
    if (p.k && (p.w & 1)) {
      // every slot present: whole columns
      for (int j = 0; j < nw; j++) {
        uint64_t *d = u->cols[j] + u->count;
        if (ws[j].k)
          for (int64_t i = 0; i < T; i++) d[i] = ws[j].w;
        else memcpy(d, ws[j].p, (size_t)T * 8);
      }
      // (the slots' presence is written once one isn't)
      if (u->gaps)
        for (int64_t i = 0; i < T; i++) u->flags[u->count + i] = 1;
      u->count += T;
      return 1;
    }
    if (!store) {
      // after the last, where present: each slot's words written where the
      // next would go, and kept by moving on (no branch on the slot)
      int64_t c = u->count;
      if (nw == 1 && !ws[0].k && !p.k) {
        const uint64_t *x = ws[0].p;
        uint64_t *d = u->cols[0];
        for (int64_t i = 0; i < T; i++) {
          d[c] = x[i];
          c += get_bit(p.p, i);
        }
      } else {
        for (int64_t i = 0; i < T; i++) {
          for (int j = 0; j < nw; j++) u->cols[j][c] = WAT(ws[j], i);
          c += BAT(p, i);
        }
      }
      u->count = c;
      return 1;
    }
    for (int64_t i = 0; i < T; i++) {
      int here = BAT(p, i);
      for (int j = 0; j < nw; j++) u->cols[j][u->count] = WAT(ws[j], i);
      if (!here && !u->gaps) {
        u->gaps = 1;
        for (int64_t t = 0; t < u->count; t++) u->flags[t] = 1;
      }
      if (u->gaps) u->flags[u->count] = (uint64_t)here;
      u->count++;
    }
    return 1;
  }
  case IR_FINISH: {
    // [op, len, n, then each close: kind (0 reduce, 1 fold), state, fn, k,
    //  zs[k atoms], nx, xs[nx atoms], present]; its values go to the
    // enclosing block's slots that the Nested statement names, in order
    irblock *pb = b->parent;
    const int64_t *outs = b->nested + 9;
    const int64_t *c = st + 3;
    for (int64_t ci = 0; ci < st[2]; ci++) {
      int fold = (int)c[0], sidx = (int)c[1], k = (int)c[3];
      const int64_t *zs = c + 4, *xs = zs + 2 * k + 1, *present;
      int nx = (int)zs[2 * k];
      present = xs + 2 * nx;
      // (after the numbers it captured: how many loops out a fold starts
      // again)
      int64_t reach = present[3 + 2 * present[2]];
      if (fold == 2) {
        // (done by compiled code: 'IR_NATIVE')
        outs += k;
        c = present + 10 + 2 * present[2];
        continue;
      }
      const int64_t *plans[k];
      void *scs[k];
      int64_t pass[k];
      uint64_t caps[present[2] > 0 ? present[2] : 1];
      tlam L = ir_fn(R, b, c[2], present + 2, plans, scs, pass, caps);
      uint64_t z[k];
      for (int g = 0; g < k; g++) z[g] = ir_atom(b, zs + 2 * g).w;
      uint64_t *o[k];
      for (int g = 0; g < k; g++) { o[g] = ir_data(pb, (int)outs[g]); pb->isk[outs[g]] = 0; }
      if (fold == 4) {
        // (it passes a carried reduction on to an enclosing block's
        // close: nothing of its own)
        for (int s = 0; s < b->nseg; s++)
          if (b->segstart[s] + b->segcount[s] == b->seglen[s])
            for (int g = 0; g < k; g++) ir_data(pb, (int)outs[g])[b->segq[s]] = 0;
        for (int g = 0; g < k; g++) pb->isk[outs[g]] = 0;
        outs += k;
        c = present + 10 + 2 * present[2];
        continue;
      }
      if (fold == 5 || (fold == 3 && !(k == 1 && pass[0] < 0))) {
        // (of values of k words: the state is laid out as 'IRJ_BUF' and
        // the rest say. 5: compiled code keeps it, of any k, and its end
        // is the code's too, after the state: 'IRJ_FN')
        const irblock *inner = &R->blocks[xs[1]];
        uint64_t *in = inner->state ? inner->state[xs[3]] : NULL;
        int64_t ended = 0;
        uint64_t *zt = ir_state(b, sidx, k + 1);
        if (!zt[k]) {
          if (!ir_ztree(b, sidx, &L, z, zt)) return -1;
          zt[k] = 1;
        }
        for (int s = 0; s < b->nseg; s++) {
          if (b->segstart[s] + b->segcount[s] != b->seglen[s]) continue;
          uint64_t res[k], ser = (uint64_t)b->segser[s];
          memcpy(res, zt, sizeof res);
          const uint64_t *e = in ? in + IRJ_ENDED(k) + ended * (1 + (int64_t)k) : NULL;
          if (in && ended < (int64_t)in[IRJ_DONE(k)] && e[0] == ser) {
            memcpy(res, e + 1, sizeof res);
            ended++;
          } else if (in && in[IRJ_LIVE(k)] && in[IRJ_SEEN(k)] == ser) {
            if (fold == 5) {
              int64_t (*end)(uint64_t *, uint64_t *) = (int64_t (*)(uint64_t *, uint64_t *))(intptr_t)in[IRJ_FN(k)];
              if (end(in, res)) return -1;
            } else if (!ir_join_end(&L, in, res)) return -1;
            in[IRJ_LIVE(k)] = 0;
          }
          for (int g = 0; g < k; g++) o[g][b->segq[s]] = res[g];
        }
        if (in) in[IRJ_DONE(k)] = 0;
      } else if (fold == 3) {
        // The end of a reduction that a loop of this block carried from
        // segment to segment (a reduce of a flattened loop: below): the
        // accumulators and the elements not yet in them are that close's
        // state (xs: its block and its state, as numbers); what is left is
        // done as at the end of one segment. A segment under which that
        // close ran nothing is a reduction of no elements.
        const irblock *inner = &R->blocks[xs[1]];
        uint64_t *in = inner->state ? inner->state[xs[3]] : NULL;
        int64_t ended = 0;
        uint64_t *a = ir_state(b, sidx, 11), *zt = a + 9;
        if (!a[10]) {
          if (!ir_ztree(b, sidx, &L, z, zt)) return -1;
          a[10] = 1;
        }
        for (int s = 0; s < b->nseg; s++) {
          if (b->segstart[s] + b->segcount[s] != b->seglen[s]) continue;
          uint64_t res = *zt, ser = (uint64_t)b->segser[s];
          // (the ones ended already are in the order of the segments)
          if (in && ended < (int64_t)in[IR_JOIN_DONE] && in[IR_JOIN_ENDED + 2 * ended] == ser) {
            res = in[IR_JOIN_ENDED + 2 * ended + 1];
            ended++;
          } else if (in && in[IR_JOIN_LIVE] && in[IR_JOIN_SEEN] == ser) {
            uint64_t acc[9], bfake[2];
            memcpy(acc, in, sizeof acc);
            if (!unison_numeric_loop_reduce_finish(plans[0], scs[0], L.caps, L.ncaps, (uint8_t *)acc,
                                                   as_arr(bfake, in + IR_JOIN_BUF), 0, (int64_t)in[IR_JOIN_COUNT], &res))
              return -1;
            in[IR_JOIN_LIVE] = 0;
          }
          o[0][b->segq[s]] = res;
        }
        if (in) in[IR_JOIN_DONE] = 0;
      } else if (!fold && reach > 0) {
        // A reduction carried from segment to segment (a reduce of a
        // flattened loop), one word: reduce's order is by an element's
        // place in the whole, so the accumulators go on from a segment to
        // the next, with the elements that don't yet make a round of 128
        // kept until the next segment's make one. The state: a word of
        // header and the 8 accumulators; those elements and how many; the
        // number of the enclosing segment it is of. This block's slot gets
        // nothing of use: the enclosing block's close above finishes it.
        if (k != 1 || pass[0] >= 0) {
          // values of k words: the same, a round of 128 at a time from
          // the kept elements ('IRJ_BUF' and the rest lay the state out)
          uint64_t *a = ir_state(b, sidx, (int)IRJ_WORDS(k));
          if (!a[IRJ_ZSET(k)]) {
            if (!ir_ztree(b, sidx, &L, z, a + IRJ_Z(k))) return -1;
            a[IRJ_ZSET(k)] = 1;
          }
          const uint64_t *x[k], *bp[k];
          ir_inputs(b, xs, k, present, z, 1, ir_tmp(b, sidx, k), x);
          for (int g = 0; g < k; g++) bp[g] = a + IRJ_BUF(k) + (int64_t)g * 128;
          int64_t t = 0;
          for (int s = 0; s < b->nseg; s++) {
            int64_t n = b->segcount[s], at = t;
            uint64_t was = a[IRJ_SEEN(k)];
            if (ir_begins(b, s, reach, present + 7 + 2 * present[2], &a[IRJ_SEEN(k)])) {
              if (a[IRJ_LIVE(k)] && a[IRJ_DONE(k)] < IRSEG) {
                uint64_t *e = a + IRJ_ENDED(k) + (int64_t)a[IRJ_DONE(k)] * (1 + (int64_t)k);
                if (!ir_join_end(&L, a, e + 1)) return -1;
                e[0] = was;
                a[IRJ_DONE(k)]++;
              }
              for (int l = 0; l < 8; l++) memcpy(a + l * k, z, sizeof z);
              a[IRJ_COUNT(k)] = 0;
              a[IRJ_ROUNDS(k)] = 0;
              a[IRJ_LIVE(k)] = 1;
            }
            int64_t have = (int64_t)a[IRJ_COUNT(k)];
            while (n > 0) {
              int64_t m = 128 - have < n ? 128 - have : n;
              for (int g = 0; g < k; g++) memcpy(a + IRJ_BUF(k) + (int64_t)g * 128 + have, x[g] + at, (size_t)m * 8);
              have += m;
              at += m;
              n -= m;
              if (have == 128) {
                if (!ir_red_run(&L, a, bp, 128)) return -1;
                have = 0;
                a[IRJ_ROUNDS(k)] = 1;
              }
            }
            a[IRJ_COUNT(k)] = (uint64_t)have;
            if (b->segstart[s] + b->segcount[s] == b->seglen[s])
              for (int g = 0; g < k; g++) o[g][b->segq[s]] = 0;
            t += b->segcount[s];
          }
          outs += k;
          c = present + 10 + 2 * present[2];
          continue;
        }
        uint64_t *a = ir_state(b, sidx, IR_JOIN_WORDS), *buf = a + IR_JOIN_BUF;
        const uint64_t *x[1];
        ir_inputs(b, xs, 1, present, z, 1, ir_tmp(b, sidx, 1), x);
        uint64_t xfake[2], bfake[2];
        uint8_t *xa = as_arr(xfake, x[0]), *ba = as_arr(bfake, buf);
        int64_t t = 0;
        for (int s = 0; s < b->nseg; s++) {
          int64_t n = b->segcount[s], at = t;
          uint64_t was = a[IR_JOIN_SEEN];
          if (ir_begins(b, s, reach, present + 7 + 2 * present[2], &a[IR_JOIN_SEEN])) {
            // (the reduction of the enclosing segment before this one,
            // which the enclosing block's close hasn't ended: ended here)
            if (a[IR_JOIN_LIVE] && a[IR_JOIN_DONE] < IRSEG) {
              uint64_t acc[9], res = 0;
              memcpy(acc, a, sizeof acc);
              if (!unison_numeric_loop_reduce_finish(plans[0], scs[0], L.caps, L.ncaps, (uint8_t *)acc, ba, 0,
                                                     (int64_t)a[IR_JOIN_COUNT], &res))
                return -1;
              a[IR_JOIN_ENDED + 2 * a[IR_JOIN_DONE]] = was;
              a[IR_JOIN_ENDED + 2 * a[IR_JOIN_DONE] + 1] = res;
              a[IR_JOIN_DONE]++;
            }
            for (int l = 0; l < 8; l++) a[1 + l] = z[0];
            a[IR_JOIN_COUNT] = 0;
            a[IR_JOIN_LIVE] = 1;
          }
          int64_t have = (int64_t)a[IR_JOIN_COUNT];
          if (have > 0) {
            int64_t m = 128 - have < n ? 128 - have : n;
            memcpy(buf + have, x[0] + at, (size_t)m * 8);
            have += m;
            at += m;
            n -= m;
            if (have == 128) {
              if (!unison_numeric_loop_reduce_rounds(plans[0], scs[0], L.caps, L.ncaps, (uint8_t *)a, ba, 0, 128)) return -1;
              have = 0;
            }
          }
          int64_t full = (n / 128) * 128;
          if (full && !unison_numeric_loop_reduce_rounds(plans[0], scs[0], L.caps, L.ncaps, (uint8_t *)a, xa, at, full))
            return -1;
          if (n > full) {
            memcpy(buf + have, x[0] + at + full, (size_t)(n - full) * 8);
            have += n - full;
          }
          a[IR_JOIN_COUNT] = (uint64_t)have;
          if (b->segstart[s] + b->segcount[s] == b->seglen[s]) o[0][b->segq[s]] = 0;
          t += b->segcount[s];
        }
      } else if (!fold && k == 1 && pass[0] < 0) {
        // one word: the rounds by the plan on whole arrays (a sum's by its
        // own loop). The state: a word of header and the 8 accumulators (an
        // array, as the rounds take it), the lanes' tree of the starting
        // value, whether that is worked out
        uint64_t *a = ir_state(b, sidx, 11), *zt = a + 9;
        if (!a[10]) {
          if (!ir_ztree(b, sidx, &L, z, zt)) return -1;
          a[10] = 1;
        }
        const uint64_t *x[1];
        ir_inputs(b, xs, 1, present, z, 1, ir_tmp(b, sidx, 1), x);
        uint64_t xfake[2];
        uint8_t *xa = as_arr(xfake, x[0]);
        int64_t t = 0;
        for (int s = 0; s < b->nseg; s++) {
          int64_t n = b->segcount[s];
          int first = b->segstart[s] == 0, last = b->segstart[s] + n == b->seglen[s];
          uint64_t res = 0;
          if (first && last && n < 8) {
            res = *zt;
            for (int64_t i = 0; i < n; i++)
              if (!tcombine(&L, &res, &x[0][t + i], &res)) return -1;
          } else {
            if (first)
              for (int l = 0; l < 8; l++) a[1 + l] = z[0];
            int64_t full = (n / 128) * 128;
            if (!unison_numeric_loop_reduce_rounds(plans[0], scs[0], L.caps, L.ncaps, (uint8_t *)a, xa, t, full))
              return -1;
            if (last &&
                !unison_numeric_loop_reduce_finish(plans[0], scs[0], L.caps, L.ncaps, (uint8_t *)a, xa, t + full,
                                                   n - full, &res))
              return -1;
          }
          if (last) o[0][b->segq[s]] = res;
          t += n;
        }
      } else if (!fold) {
        // the accumulators, then the lanes' tree of the starting value
        // (what a segment shorter than a vector starts from), then whether
        // that is worked out
        uint64_t *acc = ir_state(b, sidx, 9 * k + 1), *zt = acc + 8 * k;
        if (!acc[9 * k]) {
          if (!ir_ztree(b, sidx, &L, z, zt)) return -1;
          acc[9 * k] = 1;
        }
        const uint64_t *x[k];
        ir_inputs(b, xs, k, present, z, 1, ir_tmp(b, sidx, k), x);
        int64_t t = 0;
        for (int s = 0; s < b->nseg; s++) {
          int64_t n = b->segcount[s];
          int first = b->segstart[s] == 0, last = b->segstart[s] + n == b->seglen[s];
          uint64_t res[k];
          if (first && last && n < 8) {
            memcpy(res, zt, sizeof res);
            for (int64_t i = 0; i < n; i++) {
              uint64_t e[k];
              for (int g = 0; g < k; g++) e[g] = x[g][t + i];
              if (!tcombine(&L, res, e, res)) return -1;
            }
          } else {
            if (first)
              for (int l = 0; l < 8; l++) memcpy(acc + l * k, z, sizeof z);
            const uint64_t *xp[k];
            for (int g = 0; g < k; g++) xp[g] = x[g] + t;
            if (!ir_red_run(&L, acc, xp, n)) return -1;
            if (last) {
              if (!ir_red_lanes(&L, acc, res)) return -1;
              for (int64_t i = (n / 8) * 8; i < n; i++) {
                uint64_t e[k];
                for (int g = 0; g < k; g++) e[g] = xp[g][i];
                if (!tcombine(&L, res, e, res)) return -1;
              }
            }
          }
          if (last)
            for (int g = 0; g < k; g++) o[g][b->segq[s]] = res[g];
          t += n;
        }
      } else if (k == 1 && nx == 1 && pass[0] < 0 && sum_plan(plans[0], L.ncaps)) {
        int sp = sum_plan(plans[0], L.ncaps);
        uint64_t *acc = ir_state(b, sidx, 2);
        irw p = ir_atom(b, present), x = ir_atom(b, xs);
        int64_t t = 0;
        for (int s = 0; s < b->nseg; s++) {
          if (ir_begins(b, s, reach, present + 7 + 2 * present[2], &acc[1])) acc[0] = z[0];
          ir_fold_sum(sp, acc, x, p, t, b->segcount[s], NULL);
          t += b->segcount[s];
          if (b->segstart[s] + b->segcount[s] == b->seglen[s]) o[0][b->segq[s]] = acc[0];
        }
      } else {
        uint64_t *acc = ir_state(b, sidx, k + 1);
        irw p = ir_atom(b, present);
        irw x[nx > 0 ? nx : 1];
        for (int j = 0; j < nx; j++) x[j] = ir_atom(b, xs + 2 * j);
        uint64_t args[k + nx], next[k];
        int64_t t = 0;
        fastplan fs[FP_WORDS];
        int fast = ir_fold_plans(&L, nx, fs);
        for (int s = 0; fast && s < b->nseg; s++) {
          if (ir_begins(b, s, reach, present + 7 + 2 * present[2], &acc[k])) memcpy(acc, z, sizeof z);
          if (!ir_fold_piece(fs, pass, k, nx, acc, x, p, t, b->segcount[s], NULL)) return -1;
          t += b->segcount[s];
          if (b->segstart[s] + b->segcount[s] == b->seglen[s])
            for (int g = 0; g < k; g++) o[g][b->segq[s]] = acc[g];
        }
        for (int s = 0; !fast && s < b->nseg; s++) {
          if (ir_begins(b, s, reach, present + 7 + 2 * present[2], &acc[k])) memcpy(acc, z, sizeof z);
          for (int64_t i = 0; i < b->segcount[s]; i++, t++) {
            if (!BAT(p, t)) continue;
            for (int g = 0; g < k; g++) args[g] = acc[g];
            for (int j = 0; j < nx; j++) args[k + j] = WAT(x[j], t);
            for (int g = 0; g < k; g++) {
              if (pass[g] >= 0) next[g] = args[pass[g]];
              else if (!apply_words(plans[g], scs[g], L.caps, L.ncaps, args, k + nx, &next[g])) return -1;
            }
            memcpy(acc, next, sizeof next);
          }
          if (b->segstart[s] + b->segcount[s] == b->seglen[s])
            for (int g = 0; g < k; g++) o[g][b->segq[s]] = acc[g];
        }
      }
      outs += k;
      c = present + 10 + 2 * present[2];
    }
    return 1;
  }
  case IR_RESULTS: {
    R->nresults = (int)st[2];
    if (R->nresults > R->capresults || !R->results) {
      R->results = realloc(R->results, (size_t)(R->nresults > 0 ? R->nresults : 1) * 8);
      R->capresults = R->nresults;
    }
    for (int i = 0; i < R->nresults; i++) {
      const int64_t *a = st + 3 + 2 * i;
      irw o = ir_atom(b, a);
      int isbool = a[0] == 2 || (a[0] == 0 && b->types[a[1]] == 1);
      R->results[i] = o.k ? o.w : (isbool ? (uint64_t)get_bit(o.p, 0) : o.p[0]);
    }
    return 1;
  }
  default:
    return -1;
  }
}

// A block's statements over its batch.
static int ir_block(irrun *R, irblock *b) {
  const int64_t *st = b->stmts;
  // a store of every slot of one piece, whose value an Apply computes:
  // the Apply's result is the array's own memory
  for (int i = 0; i < b->ndirect; i++) {
    const int64_t *sa = b->direct[i];
    int vs = (int)sa[6];
    b->view[vs] = NULL;
    irw off = ir_atom(b, sa + 3);
    if (b->nseg == 1 && sa[7] == 2 && sa[8] == 1 && off.k) {
      uint64_t *a = (uint64_t *)R->arrs[sa[2]]->payload;
      b->view[vs] = (uint8_t *)(arr_data(a) + off.w + (uint64_t)b->segstart[0]);
    }
  }
  for (;;) {
    if (ir_stmt(R, b, st) < 0) return -1;
    if (st[0] == IR_FINISH || st[0] == IR_RESULTS) return 1;
    st += st[1];
  }
}

// A Nested statement: [op, len, state, length, open (atoms), block, nouts,
// outs]. The segments of the enclosing batch's slots, a batch of the inner
// block at a time, from where the statement's state says. 1 when every
// segment is done, 0 when the budget (in batches) ran out first, -1 if the
// run is abandoned.
// The period of the enclosing block's values that the block reads: the
// least c (at least 16, at most half the batch) for which one of them is
// the same c slots on, at every slot. 0 if there is none. (A matrix
// product's column, as the loop goes over rows and columns.)
static int64_t ir_period(irblock *pb, irblock *b) {
  int64_t T = pb->T;
  for (int i = 0; i < b->nimports; i++) {
    int o = (int)b->imports[2 * i], l = (int)b->imports[2 * i + 1];
    if (pb->isk[o] || b->types[l] == 1) continue;
    const uint64_t *x = ir_data(pb, o);
    int64_t c = 1;
    while (c <= T / 2 && x[c] != x[0]) c++;
    if (c < 16 || c > T / 2) continue;
    int64_t q = 0;
    while (q + c < T && x[q + c] == x[q]) q++;
    if (q + c == T) return c;
  }
  return 0;
}

// A block's steps as one compiled function ('IR_STEPS': [op, len, the
// function, its numbers, its state, the state's words, where the folds'
// words start there and how many there are, how many variables the block
// imports, then the arrays it reads itself: their number, and each one's;
// the buffers it appends to itself, likewise; and for each of its loops
// whether it runs the loop itself: their number, then 1 or 0 each];
// Unison.Runtime.Loop.IR.Kernel's stepper): for each slot of
// the enclosing batch from where the Nested's state says, the segment's
// slots in order, a call doing as many as it can. As 'ir_nested'.
// What a stepper appends to a buffer through: its columns, how many it
// has, how many it has room for, this function (which makes room for more,
// or gives 1 where it can't: a buffer that is the run's arrays), and the
// buffer. The count is the buffer's again once the stepper returns.
enum { IRSINK_COLS, IRSINK_COUNT, IRSINK_CAP, IRSINK_GROW, IRSINK_BUF, IRSINK_WORDS };

static int64_t ir_sink_grow(uint64_t *d) {
  irbuf *u = (irbuf *)(intptr_t)d[IRSINK_BUF];
  if (u->ext >= 0) return 1;
  int64_t need = (int64_t)d[IRSINK_COUNT] + 1;
  int64_t cap = u->cap * 2 > need ? u->cap * 2 : need;
  if (cap < 64) cap = 64;
  for (int j = 0; j < u->width; j++) u->cols[j] = u->ocols[j] = realloc(u->ocols[j], (size_t)cap * 8);
  u->flags = u->oflags = realloc(u->oflags, (size_t)cap * 8);
  u->cap = u->ocap = cap;
  d[IRSINK_COLS] = (uint64_t)(intptr_t)u->cols;
  d[IRSINK_CAP] = (uint64_t)cap;
  return 0;
}

static int ir_steps(irrun *R, irblock *pb, irblock *b, const int64_t *st, uint64_t *it, irw len, irw open,
                    int64_t *budget) {
  const int64_t *sp = b->steps;
  int64_t (*f)(const void **, const uint64_t *, uint64_t *, void **, int64_t, int64_t, int64_t, int64_t *, int64_t,
               const uint64_t **, uint64_t *) =
      (int64_t (*)(const void **, const uint64_t *, uint64_t *, void **, int64_t, int64_t, int64_t, int64_t *, int64_t,
                   const uint64_t **, uint64_t *))(intptr_t)sp[2];
  // the arrays the steps read themselves, and the buffers they append to
  int nown = (int)sp[9];
  const uint64_t *own[nown > 0 ? nown : 1];
  for (int i = 0; i < nown; i++) own[i] = (const uint64_t *)R->arrs[sp[10 + i]]->payload;
  const int64_t *sb = sp + 10 + nown;
  int nsink = (int)sb[0];
  uint64_t sinks[IRSINK_WORDS * (nsink > 0 ? nsink : 1)];
  for (int i = 0; i < nsink; i++) {
    irbuf *u = &R->bufs[sb[1 + i]];
    uint64_t *d = sinks + IRSINK_WORDS * i;
    d[IRSINK_COLS] = (uint64_t)(intptr_t)u->cols;
    d[IRSINK_CAP] = (uint64_t)u->cap;
    d[IRSINK_GROW] = (uint64_t)(intptr_t)ir_sink_grow;
    d[IRSINK_BUF] = (uint64_t)(intptr_t)u;
  }
  uint64_t *S = ir_state(b, (int)sp[4], (int)sp[5]);
  int accAt = (int)sp[6], nacc = (int)sp[7], nins = (int)sp[8], nout = (int)st[8];
  if (nacc > nout || nins > b->nimports) return -1;
  // the block's Finish: its folds' words are the code's (in its state), and
  // the end of a reduce a loop's stage carries over the segments is done
  // here from that stage's state ('IRJ_FN'), as a close of code 5 is
  const int64_t *fin = b->stmts;
  while (fin[0] != IR_FINISH) fin += fin[1];
  // each loop's stage: its function, numbers, state, and arrays
  int nl = b->nsteploops, narrs = 0;
  for (int j = 0; j < nl; j++) {
    const int64_t *ns = R->blocks[b->steploops[j]].stmts;
    narrs += (int)ns[9 + 3 * ns[8] + 1];
  }
  void *inner[4 * (nl > 0 ? nl : 1)];
  const uint64_t *arrs[narrs > 0 ? narrs : 1];
  for (int j = 0, a = 0; j < nl; j++) {
    irblock *c = &R->blocks[b->steploops[j]];
    const int64_t *ns = c->stmts;
    const int64_t *ar = ns + 9 + 3 * ns[8] + 1;
    inner[4 * j] = (void *)(intptr_t)ns[2];
    inner[4 * j + 1] = (void *)(intptr_t)ns[3];
    inner[4 * j + 2] = ir_state(c, (int)ns[4], (int)ns[5]);
    inner[4 * j + 3] = (void *)&arrs[a];
    for (int i = 0; i < (int)ar[0]; i++) arrs[a++] = (const uint64_t *)R->arrs[ar[1 + i]]->payload;
  }
  const void *ins[nins > 0 ? nins : 1];
  int64_t q = (int64_t)it[0], start = (int64_t)it[1];
  while (q < pb->T) {
    if (!BAT(open, q)) {
      // (no segment: what the loop defines is 0, as 'ir_nested' has it)
      for (int g = 0; g < nout; g++) { ir_data(pb, (int)st[9 + g])[q] = 0; pb->isk[st[9 + g]] = 0; }
      q++; start = 0; continue;
    }
    int64_t L = (int64_t)WAT(len, q);
    // the enclosing slot's values of the variables the block reads
    for (int i = 0; i < b->nimports; i++) {
      int o = (int)b->imports[2 * i], l = (int)b->imports[2 * i + 1];
      b->lazy[l] = 0;
      if (pb->isk[o]) ir_const(b, l, pb->kv[o]);
      else {
        const uint64_t *src = ir_data(pb, o);
        ir_const(b, l, b->types[l] == 1 ? (uint64_t)get_bit(src, q) : src[q]);
      }
    }
    for (int i = 0; i < nins; i++) ins[i] = &b->kv[i];
    int64_t res[2] = {0, 0};
    // (the segment's number, new at its start: what a total carried over
    // the segments starts again at)
    if (start == 0) it[8]++;
    int64_t era = (int64_t)it[8];
    for (int i = 0; i < nsink; i++) sinks[IRSINK_WORDS * i + IRSINK_COUNT] = (uint64_t)R->bufs[sb[1 + i]].count;
    int64_t failed = f(ins, (const uint64_t *)(intptr_t)sp[3], S, inner, start, L, (int64_t)1 << 20, res, era, own, sinks);
    // (what was appended: the buffers' counts, and their slots present
    // where a buffer keeps whether they are)
    for (int i = 0; i < nsink; i++) {
      irbuf *u = &R->bufs[sb[1 + i]];
      int64_t c = (int64_t)sinks[IRSINK_WORDS * i + IRSINK_COUNT];
      if (u->gaps)
        for (int64_t t = u->count; t < c; t++) u->flags[t] = 1;
      u->count = c;
    }
    if (failed) return -1;
    start += res[0];
    if (res[1] || start >= L) {
      const int64_t *c = fin + 3;
      int64_t w = 0, a = 0;
      for (int64_t ci = 0; ci < fin[2]; ci++) {
        int fold = (int)c[0], k = (int)c[3];
        const int64_t *zs = c + 4, *xs = zs + 2 * k + 1;
        const int64_t *present = xs + 2 * zs[2 * k];
        uint64_t r[k];
        if (fold == 5) {
          const irblock *ib = &R->blocks[xs[1]];
          uint64_t *in = ib->state ? ib->state[xs[3]] : NULL;
          if (in && in[IRJ_LIVE(k)] && (int64_t)in[IRJ_SEEN(k)] == era) {
            int64_t (*end)(uint64_t *, uint64_t *) = (int64_t (*)(uint64_t *, uint64_t *))(intptr_t)in[IRJ_FN(k)];
            if (end(in, r)) return -1;
            in[IRJ_LIVE(k)] = 0;
          } else {
            // (no slot in the segment: the starting value's lanes' tree)
            const int64_t *plans[k];
            void *scs[k];
            int64_t pass[k];
            uint64_t caps[present[2] > 0 ? present[2] : 1], z[k];
            tlam Lf = ir_fn(R, b, c[2], present + 2, plans, scs, pass, caps);
            for (int g = 0; g < k; g++) z[g] = ir_atom(b, zs + 2 * g).w;
            if (!ir_ztree(b, (int)c[1], &Lf, z, r)) return -1;
          }
        } else {
          for (int g = 0; g < k; g++) r[g] = S[accAt + a + g];
          a += k;
        }
        for (int g = 0; g < k; g++) { ir_data(pb, (int)st[9 + w + g])[q] = r[g]; pb->isk[st[9 + w + g]] = 0; }
        w += k;
        c = present + 10 + 2 * present[2];
      }
      q++; start = 0;
    }
    it[0] = (uint64_t)q;
    it[1] = (uint64_t)start;
    if (--*budget <= 0 && q < pb->T) return 0;
  }
  it[0] = (uint64_t)q;
  it[1] = (uint64_t)start;
  return 1;
}

static int ir_nested(irrun *R, irblock *pb, const int64_t *st, int64_t *budget) {
  // the state: the enclosing slot and the place in its segment to go on
  // from; then, for a loop taken in strips (below): 2 while it is, the
  // period, the strip, the row, and the rows
  // (then: the last number given to a segment of the block; and, for a
  // block that carries, the piece of the enclosing batch the slot is in
  // with the slots before that piece)
  uint64_t *it = ir_state(pb, (int)st[2], 11);
  irblock *b = &R->blocks[st[7]];
  irw len = ir_atom(pb, st + 3), open = ir_atom(pb, st + 5);
  b->parent = pb;
  b->nested = st;
  if (b->steps) return ir_steps(R, pb, b, st, it, len, open, budget);
  int64_t q = (int64_t)it[0], start = (int64_t)it[1];
  // Segments of one length whose enclosing values repeat with a period
  // (rows of that many slots) are taken in strips: eight columns of every
  // row, then the next eight, so that what the eight read stays in cache
  // from row to row. (Only where the order can't be seen.)
  if (it[2] == 0) {
    it[2] = 1;
    if (q == 0 && start == 0 && b->pure && open.k && (open.w & 1) && len.k && len.w > 0 && 8 * len.w <= IRB) {
      int64_t c = ir_period(pb, b);
      if (c) { it[2] = 2; it[3] = (uint64_t)c; it[4] = 0; it[5] = 0; it[7] = (uint64_t)(pb->T / c); }
    }
  }
  for (;;) {
    b->T = 0;
    b->nseg = 0;
    if (it[2] == 2) {
      int64_t c = (int64_t)it[3], g = (int64_t)it[4], r = (int64_t)it[5], rows = (int64_t)it[7], L = (int64_t)len.w;
      if (8 * g >= c) {
        // (what is left after the whole rows: in order)
        it[2] = 1;
        q = rows * c;
        start = 0;
      } else {
        int64_t width = c - 8 * g < 8 ? c - 8 * g : 8, fit = IRB / (8 * L);
        if (fit < 1) fit = 1;
        for (; r < rows && fit > 0; r++, fit--)
          for (int64_t i = 0; i < width; i++) {
            b->segq[b->nseg] = r * c + 8 * g + i;
            b->segstart[b->nseg] = 0;
            b->segcount[b->nseg] = L;
            b->seglen[b->nseg] = L;
            if (R->carries) b->segser[b->nseg] = (int64_t)++it[8];
            b->nseg++;
            b->T += L;
          }
        if (r == rows) { g++; r = 0; }
        it[4] = (uint64_t)g;
        it[5] = (uint64_t)r;
      }
    }
    // (every slot's segment of one length that a batch holds several of:
    // as many whole ones as fit, at once)
    if (b->nseg == 0 && start == 0 && !b->carries && !b->seq && open.k && (open.w & 1) && len.k && len.w > 0 && len.w <= IRB / 2) {
      int64_t L = (int64_t)len.w, m = IRB / L;
      if (m > pb->T - q) m = pb->T - q;
      if (m > IRSEG) m = IRSEG;
      if (m > 8) m &= ~(int64_t)7;
      int64_t *restrict sq = b->segq, *restrict ss = b->segstart, *restrict sc = b->segcount, *restrict sl = b->seglen;
      for (int64_t i = 0; i < m; i++) { sq[i] = q + i; ss[i] = 0; sc[i] = L; sl[i] = L; }
      if (R->carries) {
        int64_t base = (int64_t)it[8];
        for (int64_t i = 0; i < m; i++) b->segser[i] = base + 1 + i;
        it[8] = (uint64_t)(base + m);
      }
      b->nseg = (int)m;
      b->T = m * L;
      q += m;
    }
    int filled = b->nseg > 0;
    while (!filled && q < pb->T && b->nseg < IRSEG) {
      if (!BAT(open, q)) {
        // (no segment: what the loop defines is of no use there, and is 0,
        // as the evaluator has it, so that the two can be compared)
        for (int g = 0; g < (int)st[8]; g++) { ir_data(pb, (int)st[9 + g])[q] = 0; pb->isk[st[9 + g]] = 0; }
        q++; start = 0; continue;
      }
      int64_t L = (int64_t)WAT(len, q), rem = L - start, cap = IRB - b->T, take;
      if (b->seq) {
        // (a slot at a time)
        if (b->nseg > 0) break;
        take = rem < 1 ? rem : 1;
      } else if (rem <= cap) take = rem;
      else if (b->stream && b->T == 0 && ir_stream_ok(R, pb, b, q, start, rem < IRSTREAM ? rem : IRSTREAM))
        take = rem < IRSTREAM ? rem : IRSTREAM;
      else {
        // (a segment that a batch can hold isn't split: it starts the next)
        if (b->nseg > 0 && L <= IRB && start == 0) break;
        take = cap - cap % 128;
        // (a segment with no last slot, which a cut ends: short batches
        // first, each as long as what is done, so that a short one is
        // cheap and a long one soon has whole batches)
        if (L >= ((int64_t)1 << 62) && take > 128) {
          int64_t grown = start < 128 ? 128 : start - start % 128;
          if (grown < take) take = grown;
        }
        if (take == 0) break;
      }
      b->segq[b->nseg] = q;
      b->segstart[b->nseg] = start;
      b->segcount[b->nseg] = take;
      b->seglen[b->nseg] = L;
      // (a segment's first piece: a new number. A later piece: the last
      // one's, which was this segment's)
      if (R->carries) {
        if (start == 0) it[8]++;
        b->segser[b->nseg] = (int64_t)it[8];
      }
      if (b->eras) {
        // the piece of the enclosing batch that slot q is in, whose
        // segment's number is this piece's
        int64_t p = (int64_t)it[9], off = (int64_t)it[10];
        if (q < off || p >= pb->nseg) { p = 0; off = 0; }
        while (p + 1 < pb->nseg && q >= off + pb->segcount[p]) { off += pb->segcount[p]; p++; }
        it[9] = (uint64_t)p;
        it[10] = (uint64_t)off;
        b->segeras[0][b->nseg] = pb->segser[p];
        // (and the segments that one is in, as far out as is asked)
        for (int e = 1; e < b->eras; e++) b->segeras[e][b->nseg] = pb->segeras[e - 1][p];
      }
      b->nseg++;
      b->T += take;
      if (take == rem) { q++; start = 0; }
      else { start += take; break; }
      if (b->T >= IRB) break;
    }
    // (whole segments by eights, which compiled code takes together: the
    // ones past the last eight start the next batch)
    if (it[2] != 2 && b->nseg > 8 && (b->nseg & 7) && start == 0) {
      int drop = b->nseg & 7, whole = 1;
      for (int s = b->nseg - drop; s < b->nseg; s++)
        if (b->segstart[s] != 0 || b->segcount[s] != b->seglen[s]) whole = 0;
      if (whole) {
        for (int s = b->nseg - drop; s < b->nseg; s++) b->T -= b->segcount[s];
        q = b->segq[b->nseg - drop];
        b->nseg -= drop;
      }
    }
    if (b->nseg == 0) break;
    // the enclosing slots' values of the variables the body reads
    for (int i = 0; i < b->nimports; i++) {
      int o = (int)b->imports[2 * i], l = (int)b->imports[2 * i + 1];
      int bits = b->types[l] == 1;
      b->lazy[l] = 0;
      if (pb->isk[o]) { ir_const(b, l, pb->kv[o]); continue; }
      if (b->nseg == 1) {
        const uint64_t *src = ir_data(pb, o);
        int64_t at = b->segq[0];
        ir_const(b, l, bits ? (uint64_t)get_bit(src, at) : src[at]);
        continue;
      }
      // (its column: when something reads it)
      b->isk[l] = 0;
      b->lazy[l] = i + 1;
    }
    if (ir_block(R, b) < 0) return -1;
    if (b->stop) {
      // (a cut: the segment has nothing more to do)
      int out = b->stop - 1;
      b->stop = 0;
      if (start != 0) { q++; start = 0; }
      // A cut carried from segment to segment: the enclosing segment ends
      // with the slot whose segment was cut (where the enclosing batch is
      // one piece of a segment: else its slots after it each leave at
      // their first slot, until a batch is).
      if (out > 0 && pb->nseg == 1 && pb->parent) {
        pb->T = q;
        pb->segcount[0] = q;
        pb->seglen[0] = pb->segstart[0] + q;
        pb->stop = out;
      }
    }
    it[0] = (uint64_t)q;
    it[1] = (uint64_t)start;
    if (--*budget <= 0 && q < pb->T) return 0;
  }
  it[0] = (uint64_t)q;
  it[1] = (uint64_t)start;
  return 1;
}

// A run of a program. Its words (Unison.Runtime.Loop.IR.C lays them out):
//   [0] the number of blocks, [1] where the blocks' offsets are,
//   [2] the number of buffers, [3] where the functions' offsets are,
//   [4] where the buffers' widths are, [5] where the plans are (three
//   words each: the plan, its scratch, whether it gives a Boolean);
// a block: [slots, imports, states, each slot's type (0 a word, 1 a
// Boolean), each import (the enclosing block's slot, this block's), the
// statements]; a statement: [its kind, its length in words, ...].
void *unison_loop_ir_new(const int64_t *prog, int64_t nwords) {
  irrun *R = calloc(1, sizeof(irrun));
  R->prog = malloc((size_t)nwords * 8);
  memcpy(R->prog, prog, (size_t)nwords * 8);
  R->nblocks = (int)R->prog[0];
  R->nbufs = (int)R->prog[2];
  R->blocks = calloc((size_t)R->nblocks, sizeof(irblock));
  for (int i = 0; i < R->nblocks; i++) {
    irblock *b = &R->blocks[i];
    const int64_t *d = R->prog + R->prog[R->prog[1] + i];
    b->nslots = (int)d[0];
    b->nimports = (int)d[1];
    b->nstates = (int)d[2];
    b->types = d + 4;
    b->imports = b->types + b->nslots;
    b->stmts = b->imports + 2 * b->nimports;
    b->col = calloc((size_t)b->nslots + 1, sizeof(uint8_t *));
    b->view = calloc((size_t)b->nslots + 1, sizeof(uint8_t *));
    // the stores into an array whose value is written there by what
    // works it out (the program says which: their last word)
    int nd = 0;
    for (const int64_t *st = b->stmts; st[0] != IR_FINISH && st[0] != IR_RESULTS; st += st[1])
      if (st[0] == IR_STOREAT && st[st[1] - 1]) nd++;
    b->direct = calloc((size_t)nd + 1, sizeof(int64_t *));
    for (const int64_t *st = b->stmts; st[0] != IR_FINISH && st[0] != IR_RESULTS; st += st[1])
      if (st[0] == IR_STOREAT && st[st[1] - 1]) b->direct[b->ndirect++] = st;
    // (the program's notes of the block)
    b->stream = i > 0 && (d[3] & 1);
    b->seq = (d[3] & 8) != 0;
    b->eras = (int)((d[3] >> 8) & 255);
    if (b->eras > IRERAS) b->eras = IRERAS;
    b->carries = (d[3] & 4) != 0 || b->eras > 0;
    if (b->carries) R->carries = 1;
    b->pure = (d[3] & 2) != 0 && !b->carries;
    b->isk = calloc((size_t)b->nslots + 1, 1);
    b->lazy = calloc((size_t)b->nslots + 1, sizeof(int));
    b->kv = calloc((size_t)b->nslots + 1, 8);
    b->state = calloc((size_t)b->nstates + 1, sizeof(uint64_t *));
    b->statelen = calloc((size_t)b->nstates + 1, sizeof(int));
    b->tmp = calloc((size_t)b->nstates + 1, sizeof(uint64_t *));
    b->kept = calloc((size_t)b->nstates + 1, sizeof(uint64_t *));
    b->segq = calloc((6 + IRERAS) * IRSEG, 8);
    for (int e = 0; e < IRERAS; e++) b->segeras[e] = b->segq + (6 + e) * IRSEG;
    b->segstart = b->segq + IRSEG;
    b->segcount = b->segq + 2 * IRSEG;
    b->seglen = b->segq + 3 * IRSEG;
    b->segser = b->segq + 5 * IRSEG;
  }
  // a block whose steps are one function ('IR_STEPS', its first
  // statement): its loops, each of which has to be one compiled stage of
  // all its closes (else the block runs a slot at a time)
  for (int i = 0; i < R->nblocks; i++) {
    irblock *b = &R->blocks[i];
    if (b->stmts[0] != IR_STEPS) continue;
    int n = 0, ok = 1;
    for (const int64_t *st = b->stmts; st[0] != IR_FINISH && st[0] != IR_RESULTS; st += st[1])
      if (st[0] == IR_NESTED) n++;
    b->steploops = calloc((size_t)n + 1, sizeof(int));
    // (which loops the steps' function runs itself: 'IR_STEPS')
    const int64_t *sp = b->stmts, *sb = sp + 10 + sp[9], *inl = sb + 1 + sb[0];
    if (inl[0] != n) ok = 0;
    int nl = 0;
    n = 0;
    for (const int64_t *st = b->stmts; st[0] != IR_FINISH && st[0] != IR_RESULTS; st += st[1])
      if (st[0] == IR_NESTED) {
        int c = (int)st[7];
        const int64_t *ns = R->blocks[c].stmts;
        if (ok && inl[1 + nl++]) continue;
        if (ns[0] != IR_NATIVE || ns[6] != 1 || (ns + ns[1])[0] != IR_FINISH) ok = 0;
        b->steploops[n++] = c;
      }
    b->nsteploops = n;
    if (ok) b->steps = b->stmts;
  }
  R->bufs = calloc((size_t)R->nbufs + 1, sizeof(irbuf));
  for (int i = 0; i < R->nbufs; i++) {
    irbuf *u = &R->bufs[i];
    u->width = (int)R->prog[R->prog[4] + i];
    u->cols = calloc((size_t)u->width + 1, sizeof(uint64_t *));
    u->ocols = calloc((size_t)u->width + 1, sizeof(uint64_t *));
    u->cap = 0;
    u->ext = -1;
    u->block = -2;
  }
  for (int i = 0; i < R->nblocks; i++)
    for (const int64_t *st = R->blocks[i].stmts; st[0] != IR_FINISH && st[0] != IR_RESULTS; st += st[1])
      if (st[0] == IR_EMIT) {
        irbuf *u = &R->bufs[st[3]];
        u->block = u->block == -2 ? i : -1;
      }
  return R;
}

// A new run of the program, with the run's words: the first slots of the
// program's own block.
void unison_loop_ir_start(void *h, const uint64_t *params, int64_t at, int64_t n) {
  params += at;
  irrun *R = h;
  irblock *top = &R->blocks[0];
  for (int i = 0; i < R->nblocks; i++) {
    irblock *b = &R->blocks[i];
    for (int s = 0; s < b->nstates; s++)
      if (b->state[s]) memset(b->state[s], 0, (size_t)b->statelen[s] * 8);
    memset(b->view, 0, ((size_t)b->nslots + 1) * sizeof(uint8_t *));
  }
  for (int i = 0; i < R->nbufs; i++) {
    irbuf *u = &R->bufs[i];
    u->count = 0;
    u->gaps = 0;
    u->ext = -1;
    for (int j = 0; j < u->width; j++) u->cols[j] = u->ocols[j];
    u->flags = u->oflags;
    u->cap = u->ocap;
  }
  for (int64_t i = 0; i < n; i++) ir_const(top, (int)i, params[i]);
  top->T = 1;
  top->nseg = 1;
  top->segq[0] = 0;
  top->segstart[0] = 0;
  top->segser[0] = 1;
  top->segcount[0] = 1;
  top->seglen[0] = 1;
  R->pc = top->stmts;
  R->inloop = 0;
  R->started = 1;
}

// Runs some of the program: up to so many batches of its outermost loops
// (with a budget of 0: up to its first loop, which is what can abandon a
// run that has done nothing yet). 1 when it has finished (or, with no
// budget, reached a loop), 0 when there is more to do, -1 if it is
// abandoned.
int64_t unison_loop_ir_run(void *h, StgArrBytes **arrs, int64_t budget) {
  irrun *R = h;
  irblock *top = &R->blocks[0];
  int prelude = budget == 0;
  R->arrs = arrs;
  for (int i = 0; i < R->nbufs; i++) {
    irbuf *u = &R->bufs[i];
    if (u->ext < 0) continue;
    for (int j = 0; j < u->width; j++) u->cols[j] = arr_data((uint64_t *)arrs[u->ext + j]->payload);
    u->flags = arr_data((uint64_t *)arrs[u->ext + u->width]->payload);
  }
  for (;;) {
    const int64_t *st = R->pc;
    if (st[0] == IR_NESTED) {
      if (prelude) return 1;
      uint64_t *it = ir_state(top, (int)st[2], 11);
      if (!R->inloop) { it[0] = 0; it[1] = 0; it[2] = 0; R->inloop = 1; }
      int r = ir_nested(R, top, st, &budget);
      if (r <= 0) return r;
      R->inloop = 0;
    } else {
      if (ir_stmt(R, top, st) < 0) return -1;
      if (st[0] == IR_RESULTS) return 1;
    }
    R->pc += st[1];
  }
}

// A run from its start: 'unison_loop_ir_start' and then
// 'unison_loop_ir_run' with the budget.
int64_t unison_loop_ir_exec(void *h, const uint64_t *params, int64_t at, int64_t n, StgArrBytes **arrs,
                            int64_t budget) {
  unison_loop_ir_start(h, params, at, n);
  return unison_loop_ir_run(h, arrs, budget);
}

int64_t unison_loop_ir_nresults(void *h) { return ((irrun *)h)->nresults; }
uint64_t unison_loop_ir_result(void *h, int64_t i) { return ((irrun *)h)->results[i]; }
int64_t unison_loop_ir_buf_count(void *h, int64_t b) { return ((irrun *)h)->bufs[b].count; }
int64_t unison_loop_ir_buf_gaps(void *h, int64_t b) { return ((irrun *)h)->bufs[b].gaps; }

// The most slots a buffer can come to hold, when the run has reached the
// loop that fills it (its statement is in that loop's own block): the
// loop's length. -1 if that isn't known.
int64_t unison_loop_ir_buf_bound(void *h, int64_t b) {
  irrun *R = h;
  const int64_t *st = R->pc;
  if (st[0] != IR_NESTED || R->bufs[b].block != (int)st[7] || R->bufs[b].count != 0) return -1;
  irw len = ir_atom(&R->blocks[0], st + 3);
  return (int64_t)WAT(len, 0);
}

// The run's arrays are the buffer's memory from here on: its columns from
// the given place among them, then its slots' presence; each of so many
// words.
void unison_loop_ir_buf_ext(void *h, int64_t b, int64_t at, int64_t cap) {
  irbuf *u = &((irrun *)h)->bufs[b];
  u->ext = at;
  u->cap = cap;
}

// A buffer's column (or, for -1, its slots' presence) into an array of
// words.
void unison_loop_ir_buf_copy(void *h, int64_t b, int64_t col, uint8_t *dst) {
  irbuf *u = &((irrun *)h)->bufs[b];
  if (u->count > 0) memcpy(arr_bytes(dst), col < 0 ? u->flags : u->cols[col], (size_t)u->count * 8);
}

void unison_loop_ir_free(void *h) {
  irrun *R = h;
  for (int i = 0; i < R->nblocks; i++) {
    irblock *b = &R->blocks[i];
    for (int s = 0; s < b->nslots; s++) free(b->col[s]);
    for (int s = 0; s < b->nstates; s++) { free(b->state[s]); free(b->tmp[s]); free(b->kept[s]); }
    free(b->kept);
    free(b->col); free(b->view); free(b->direct); free(b->isk); free(b->lazy); free(b->kv); free(b->state); free(b->statelen);
    free(b->tmp); free(b->steploops);
    free(b->segq);
  }
  for (int i = 0; i < R->nbufs; i++) {
    for (int j = 0; j < R->bufs[i].width; j++) free(R->bufs[i].ocols[j]);
    free(R->bufs[i].cols);
    free(R->bufs[i].ocols);
    free(R->bufs[i].oflags);
  }
  free(R->blocks); free(R->bufs); free(R->results); free(R->prog);
  free(R);
}

// A stable counting sort, in two parts (Loop.Sink.partition). The count:
// each key's number of the n keys into counts (k words, zeroed here); 1 if
// a key is k or more (counts then mean nothing), else 0.
int64_t unison_numeric_loop_partition_count(uint8_t *counts, const uint8_t *keys, int64_t k, int64_t n) {
  uint64_t *c = (uint64_t *)arr_bytes(counts);
  const uint64_t *ks = (const uint64_t *)arr_bytes(keys);
  memset(c, 0, (size_t)k * 8);
  for (int64_t i = 0; i < n; i++) {
    if (ks[i] >= (uint64_t)k) return 1;
    c[ks[i]]++;
  }
  return 0;
}

// The placement: the n values (words) into dst from index 0, key 0's first,
// each key's in order, as the counts say. Element by element where dst
// isn't of words (array.h's arr_put); 1 if there is no memory, else 0.
int64_t unison_numeric_loop_partition_place(uint8_t *dst, const uint8_t *counts, const uint8_t *keys,
                                            const uint8_t *vals, int64_t k, int64_t n) {
  const uint64_t *c = (const uint64_t *)arr_bytes(counts);
  const uint64_t *ks = (const uint64_t *)arr_bytes(keys);
  const uint64_t *vs = (const uint64_t *)arr_bytes(vals);
  uint64_t *cur = malloc((size_t)(k > 0 ? k : 1) * 8);
  if (!cur) return 1;
  uint64_t at = 0;
  for (int64_t j = 0; j < k; j++) { cur[j] = at; at += c[j]; }
  uint64_t *a = (uint64_t *)dst;
  if (PARR_WORDS(a[0])) {
    uint64_t *d = arr_data(a);
    for (int64_t i = 0; i < n; i++) d[cur[ks[i]]++] = vs[i];
  } else {
    for (int64_t i = 0; i < n; i++) arr_put(a, cur[ks[i]]++, vs[i]);
  }
  free(cur);
  return 0;
}
