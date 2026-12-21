// --- Loops (Unison.Runtime.Loop.Graph) ---
//
// The builtins that make a loop's node (Loop.map, Loop.zipWith, Loop.reduce
// and the rest, Unison.Runtime.JIT.Loops) as generated code calls them, so
// that building a pipeline doesn't go back to the interpreter for each of
// its operations. Running a loop is still a call-out.
//
// A loop is Foreign (WrapLoop node), with the Node (its number and its Op)
// unpacked into the WrapLoop. A node is an Op constructor of the builtin's
// arguments, in order: a value (a function, a scalar) as a Val, a loop as
// its Node, an immutable packed array as the MutableByteArray of the same
// bytes (what Loop.read's unsafeThaw gives). Every info pointer and tag is
// the probe's (Layout.probeLoops), which checks this against Graph.node.

#define LOOP_CONS 32
#define LOOP_ARGS 5

// what a constructor's argument is
enum { LOOP_VALUE = 0, LOOP_LOOP = 1, LOOP_ARRAY = 2 };

typedef struct {
  StgWord info;
  int64_t tag, nargs, kinds[LOOP_ARGS];
} LoopCon;

typedef struct {
  // WrapLoop (its payload: the Op, then the number), Node (the same), Val
  // (the boxed half, then the unboxed), the MutableByteArray box and
  // WrapPrimArray (one pointer each)
  StgWord wrap_info, node_info, val_info, mba_info, parr_info;
  int64_t wrap_tag, node_tag, val_tag, mba_tag, parr_tag;
  int64_t ncons;
  LoopCon cons[LOOP_CONS];
  int ok;
} LoopFacts;
static LoopFacts LK;

// The nodes' numbers. Graph.node takes them from here too, so that a node
// made by generated code and one made by the interpreter never share one.
static uint64_t loop_next_id;
uint64_t unison_loop_next_id(void) { return __atomic_fetch_add(&loop_next_id, 1, __ATOMIC_RELAXED); }

// info: the five closures' info pointers and tags, in the order of
// LoopFacts, then the number of constructors and each one's info pointer,
// tag, number of arguments and their kinds (LOOP_ARGS of them).
int64_t unison_jit_loop_init(int64_t *info) {
  LK.ok = 0;
  int64_t i = 0;
  LK.wrap_info = (StgWord)info[i++], LK.wrap_tag = info[i++];
  LK.node_info = (StgWord)info[i++], LK.node_tag = info[i++];
  LK.val_info = (StgWord)info[i++], LK.val_tag = info[i++];
  LK.mba_info = (StgWord)info[i++], LK.mba_tag = info[i++];
  LK.parr_info = (StgWord)info[i++], LK.parr_tag = info[i++];
  LK.ncons = info[i++];
  if (LK.ncons < 0 || LK.ncons > LOOP_CONS) return 0;
  for (int64_t c = 0; c < LK.ncons; c++) {
    LoopCon *k = &LK.cons[c];
    k->info = (StgWord)info[i++], k->tag = info[i++], k->nargs = info[i++];
    for (int64_t a = 0; a < LOOP_ARGS; a++) k->kinds[a] = info[i++];
    if (k->nargs < 1 || k->nargs > LOOP_ARGS) return 0;
  }
  LK.ok = LF.foreign_info != 0;
  return LK.ok;
}

// The WrapLoop of Foreign (WrapLoop node), or NULL.
static inline StgClosure *loop_wrap_of(void *x) {
  if (LTAG(x) != 7 || (StgWord)LUN(x)->header.info != LF.foreign_info) return NULL;
  StgClosure *w = (StgClosure *)LP(x, 0);
  if (LTAG(w) != LK.wrap_tag || (StgWord)LUN(w)->header.info != LK.wrap_info) return NULL;
  return w;
}

// The ByteArray# of Foreign (WrapPrimArray arr), or 0.
static inline StgWord loop_parray_of(void *x) {
  if (LTAG(x) != 7 || (StgWord)LUN(x)->header.info != LF.foreign_info) return 0;
  StgClosure *w = (StgClosure *)LP(x, 0);
  if (LTAG(w) != LK.parr_tag || (StgWord)LUN(w)->header.info != LK.parr_info) return 0;
  return (StgWord)LP(w, 0);
}

// The loop the constructor con makes of the arguments (each a value's
// boxed and unboxed halves), or NULL for one the interpreter must make: an
// argument that isn't what the constructor takes, or a value whose boxed
// half is an untagged pointer (see requireTagged in Codegen.hs).
void *unison_jit_loop_node(UnisonJitCtx *ctx, int64_t con, void *b0, int64_t u0, void *b1, int64_t u1, void *b2, int64_t u2, void *b3, int64_t u3, void *b4, int64_t u4) {
  if (!LK.ok || con < 0 || con >= LK.ncons) return NULL;
  const LoopCon *c = &LK.cons[con];
  void *bs[LOOP_ARGS] = {b0, b1, b2, b3, b4};
  int64_t us[LOOP_ARGS] = {u0, u1, u2, u3, u4};
  // what each argument is made from: a value's halves, a loop's Op and
  // number, an array's ByteArray#
  StgWord from[LOOP_ARGS][2];
  // the WrapLoop, the Foreign and the Op, then each argument's closure
  int64_t words = 3 + 2 + 1 + c->nargs;
  for (int64_t a = 0; a < c->nargs; a++) {
    switch (c->kinds[a]) {
      case LOOP_VALUE:
        if (LTAG(bs[a]) == 0) return NULL;
        from[a][0] = (StgWord)bs[a], from[a][1] = (StgWord)us[a];
        words += 3;
        break;
      case LOOP_LOOP: {
        StgClosure *w = loop_wrap_of(bs[a]);
        if (w == NULL) return NULL;
        from[a][0] = (StgWord)LP(w, 0), from[a][1] = (StgWord)LP(w, 1);
        words += 3;
        break;
      }
      case LOOP_ARRAY: {
        StgWord arr = loop_parray_of(bs[a]);
        if (arr == 0) return NULL;
        from[a][0] = arr;
        words += 2;
        break;
      }
      default:
        return NULL;
    }
  }
  StgWord *q = list_alloc(ctx, words);
  StgWord field[LOOP_ARGS];
  for (int64_t a = 0; a < c->nargs; a++) {
    switch (c->kinds[a]) {
      case LOOP_VALUE:
        q[0] = LK.val_info, q[1] = from[a][0], q[2] = from[a][1];
        field[a] = (StgWord)q | (StgWord)LK.val_tag;
        q += 3;
        break;
      case LOOP_LOOP:
        q[0] = LK.node_info, q[1] = from[a][0], q[2] = from[a][1];
        field[a] = (StgWord)q | (StgWord)LK.node_tag;
        q += 3;
        break;
      default:
        q[0] = LK.mba_info, q[1] = from[a][0];
        field[a] = (StgWord)q | (StgWord)LK.mba_tag;
        q += 2;
        break;
    }
  }
  StgWord *op = q;
  op[0] = c->info;
  for (int64_t a = 0; a < c->nargs; a++) op[1 + a] = field[a];
  q += 1 + c->nargs;
  StgWord *w = q;
  w[0] = LK.wrap_info, w[1] = (StgWord)op | (StgWord)c->tag, w[2] = (StgWord)unison_loop_next_id();
  q += 3;
  q[0] = LF.foreign_info, q[1] = (StgWord)w | (StgWord)LK.wrap_tag;
  return (void *)((StgWord)q | 7);
}

// The startup check (Layout.probeLoops): the loop con makes of the
// arguments elems[0] to elems[4] (boxed halves) and us (unboxed), into
// elems[5]; 0 if the helper declined.
int64_t unison_jit_loop_test(void **elems, int64_t con, int64_t *us) {
  UnisonJitCtx tmp = {0}, *ctx = &tmp;
  ctx->cap = rts_unsafeGetMyCapability();
  void *b[LOOP_ARGS];
  for (int a = 0; a < LOOP_ARGS; a++) b[a] = unison_jit_settle(elems[a]);
  void *res = unison_jit_loop_node(ctx, con, b[0], us[0], b[1], us[1], b[2], us[2], b[3], us[3], b[4], us[4]);
  if (res == NULL) return 0;
  elems[5] = res;
  unison_jit_mark_bstk(elems, 5, 5);
  return 1;
}
