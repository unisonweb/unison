// The vectorizing kernels (vector.inc) as one translation unit, for the
// JIT: cbits/gen-helpers.sh compiles this file to LLVM IR (jit.ll, its
// target attributes stripped), which Unison.Runtime.JIT compiles for the
// host CPU once LLVM is loaded and installs as the copies the exported
// kernels call (unison_numeric_jit_install in kernels.c). Not compiled into
// the runtime.
//
// Each kernel is defined as name_jit. The IR is generated at -O1, which
// inlines the helpers and leaves the loops scalar: the JIT's own pipeline
// vectorizes them for the host. The rules of common.h hold in the IR as
// they do in C: no operation carries LLVM's `contract` or reassociation
// flags, so the JIT's backend may neither fuse nor reorder, and every copy
// returns the same bits.

#include "common.h"

#define VFN(ret, name, params, args) ret VCAT(name, _jit) params
#define VFNV(name, params, args) void VCAT(name, _jit) params
#define VS(name) name
#define VATTR
#include "vector.inc"
