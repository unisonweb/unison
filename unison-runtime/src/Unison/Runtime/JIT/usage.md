# Using the JIT

The user-facing side of Unison's JIT: how to turn it on, what it needs, what the settings mean, and what to expect. The [design](design.md) says how it works; [development.md](development.md) is for people changing it.

The JIT is experimental. It is off unless asked for, and when it is on and something is missing (no LLVM, a failed startup check) ucm says so and runs everything on the interpreter, exactly as it would with the JIT off. A program's result never depends on whether the JIT is on: anything the JIT can't compile runs interpreted, and the generated code is checked against the interpreter's own implementations at startup.

## Turning it on

```bash
unison --jit on
```

or, equivalently, `UNISON_JIT=on unison`. The flag overrides the variable. The setting applies to everything that `unison` process evaluates: `run`, transcripts, evaluation from the editor, and compiled programs (`run.compiled`, since 2026-10-18; the program is compiled by the process that runs it, not by `compile`, so the setting is the running process's).

`unisonrt`, which runs a compiled program without a codebase, takes the same flag before the file: `unisonrt --jit on prog.uc` ([unisonrt/README.md](../../../../unisonrt/README.md)).

| Mode | What it does |
| --- | --- |
| `off` | The default. Nothing is compiled and LLVM is not loaded. |
| `on` | Compile what gets hot, on a background thread. A definition runs interpreted until it has been called 100 times, is then compiled together with the definitions it calls and is called by, and runs natively from the moment its code is installed. This is the mode meant for use. |
| `eager` | Compile every definition as it is loaded, synchronously, before it runs, and the continuation after a `let` the first time native code exits through it. Deterministic, and it compiles code that never gets hot in a short run, so it is the mode for testing; loading is slower. |

At startup, with `on` or `eager`, ucm loads LLVM and runs its checks, then prints one line, in the margin the rest of its output has:

```
  JIT compilation activated ⚡🚀
```

or, if it can't, the reason, for example `no LLVM 20 or newer found; the JIT is off`, followed by the places it looked. The program runs either way.

## What it needs

**An LLVM shared library, version 20 or newer.** Nothing is linked at build time; `unison` loads `libLLVM` with `dlopen` when the JIT is turned on ([`jit_llvm.c`](../../../../cbits/jit_llvm.c)). The whole of LLVM isn't needed, only the one library (`libLLVM.dylib` on macOS, `libLLVM.so` on Linux, `LLVM-C.dll` on Windows), which the packages below provide. Shipping the library with `unison`, by bundling it or linking it statically, is future work; for now installing it is a step of the user's. Development uses LLVM 23; 20 is the oldest accepted because it is the oldest tested (the CI smoke test installs it).

**A platform the runtime supports.** The CPU must be arm64 or x86-64. The JIT is built and tested on macOS (Apple silicon and Intel), Linux (x86-64 and arm64, Ubuntu 24.04 with gcc and the `llvm-20-dev` package) and Windows (x86-64, with the LLVM release's `LLVM-C.dll`); CI runs the smoke test on all five (2026-10-18). On Windows `UNISON_JIT_DISABLE=irhelpers` is ignored (the C copies of those helpers return their result differently from generated code there), and a tail call between compiled functions can use C stack where the arguments don't fit a sibling call, which the C stack guard bounds, so very deep mutual tail recursion runs partly interpreted there.

### Installing LLVM

| Platform | Install | Where `unison` finds it |
| --- | --- | --- |
| macOS, Homebrew | `brew install llvm` (the current version) or `brew install llvm@20` | `/opt/homebrew/opt/llvm/lib` (Apple silicon) or `/usr/local/opt/llvm/lib` (Intel), then every `llvm@N` keg, newest first |
| macOS, MacPorts | `sudo port install llvm-20` | `/opt/local/libexec/llvm-N/lib`, newest first |
| Debian, Ubuntu | `apt install llvm-20-dev` (or the [apt.llvm.org](https://apt.llvm.org) packages for a newer one; the `-dev` package is what provides the unversioned `libLLVM.so` link the lookup wants) | `/usr/lib/llvm-N/lib/libLLVM.so`, newest first, then the system library directories |
| Other Linux | the distribution's `llvm` or `llvm-libs` package | `/usr/lib64`, `/usr/lib`, `/usr/local/lib` and the multiarch directories, the first `libLLVM*.so` found |
| Windows | the [LLVM release installer](https://github.com/llvm/llvm-project/releases) or `choco install llvm` | `LLVM-C.dll` on the loader's search path, then `C:\Program Files\LLVM\bin\LLVM-C.dll` (the C API is in `LLVM-C.dll` there, not in a `libLLVM`) |
| Anything else | | `UNISON_LLVM_LIB=/path/to/libLLVM.so` |

The lookup order, in full: `UNISON_LLVM_LIB` if set (and only that; a path there that isn't a usable LLVM is an error, not a fallback), then the dynamic loader's own search path (`DYLD_LIBRARY_PATH`, `LD_LIBRARY_PATH`, the system defaults), then the directories in the table. When several versions are installed the newest is taken; set `UNISON_LLVM_LIB` to choose. `UNISON_JIT_LOG=1` prints the version and path that was loaded.

**Any of GHC's collectors.** The JIT generates the non-moving collector's write barrier when the process runs with `+RTS -xn`; compaction (`-c`) doesn't need it.

## Settings

Every setting is an environment variable, read once when `unison` starts ([`Config.hs`](Config.hs#:~:text=data%20Config) documents them all). Two also have command-line flags. The ones a user might want:

| Variable | Meaning |
| --- | --- |
| `UNISON_JIT=off\|on\|eager` | The mode, above. Flag: `--jit MODE`. |
| `UNISON_LLVM_LIB=PATH` | The LLVM library to load, instead of searching. |
| `UNISON_JIT_LOG=1` | Log to stderr: the LLVM loaded, the startup checks, and one line per compiled module (which definitions, how long, how much IR), plus what was left to the interpreter and why. The way to confirm the JIT is doing something. |
| `UNISON_JIT_STATS=1` | After each evaluation, print how often native code handed control back to the interpreter, per site, and the compile totals. `=each` prints the counts whenever the program writes output, which gives per-phase counts for a program that prints a line per phase. Costs up to 7% on exit-heavy code. |
| `UNISON_JIT_THRESHOLD=N` | How many interpreted calls make a definition hot (100). Lower it to compile sooner in a short run; `1` compiles everything on first use. |
| `UNISON_OPTIMIZATIONS=...` | The optimizations the process runs with, as a comma-separated list of names, each on its own to switch it on or after `-` to switch it off, and the words `all` and `none`; later entries override earlier ones, and a name not mentioned keeps its default. The names ([`Optimizations.hs`](../Optimizations.hs#:~:text=data%20Optimization)): `explode_args` (loop state passed as fields to a specialised worker), `explode_returns` (a product result returned as its leaves) and `known_constructor` (the known-constructor and case-of-case rewrites: a constructor built and matched in the same body is matched where it is built, and a match on the value of a match moves into that match's branches), all three on by default; `oversaturated_calls` (a call that passes a known function more arguments than it takes made as two calls, the function's with its own arguments and then what it gave with the rest, which compiled code makes itself where the one call was left to the interpreter; [design.md](design.md#calls-with-more-arguments-than-the-function-takes)), `kernels` (the numeric array operations run a vector kernel when they recognize the function) and `loop_functions` (a function given to a loop is partially evaluated before the loop's planner reads it), on by default; `wide` (small constructors in stack slots between a return and a match) and `replacements` (the Haskell replacements of base definitions), which by default follow the mode. For measuring one optimization against its absence, and for the `Map` caveat below. A misspelled name is an error. |
| `--jit-dump-ir DIR` / `UNISON_JIT_DUMP_IR=DIR` | Write the LLVM IR of every compiled module into `DIR`, one `.ll` file per module before and after optimization, with each function's MCode as a comment; `-` prints to stderr. |

`UNISON_LLVM_LIB` names a library `unison` loads and runs code from, like `LD_LIBRARY_PATH` does; set it only to a library you trust.

The rest are tuning and debugging knobs. They are documented in [`Config.hs`](Config.hs#:~:text=data%20Config) and their use in [development.md](development.md#looking-inside). The ones that change what code is generated or make the runtime weaker (the stress modes, the disabled features, the pass pipeline and LLVM options, the exit form and allocation mode, the dumps and traces) are read only when `UNISON_JIT_DEBUG` is also set, so that a stray variable in a program's environment does nothing (`--jit-dump-ir` sets it); the tuning numbers are read as they are. The names, so that a stray setting can be recognized:

- *Compilation policy:* `UNISON_JIT_BATCH` (definitions per module, 32), `UNISON_JIT_BATCH_GATE` and `UNISON_JIT_SIZE_UNIT` (which neighbours join a batch), `UNISON_JIT_COPY` (inlining compiled callees), `UNISON_JIT_REENTRY_WAIT` (ms), `UNISON_JIT_REENTRY_ADHOC` (re-entry functions a definition may get because of the poll or stack growth rather than its code, 3), `UNISON_JIT_EXIT_COST` and `UNISON_JIT_ENTRY_COST` (the estimate that leaves exit-heavy or tiny functions interpreted; `0` compiles everything).
- *LLVM:* `UNISON_JIT_PASSES` (the optimization pipeline), `UNISON_JIT_CODEGEN_LEVEL` (0 to 3), `UNISON_JIT_INLINE_THRESHOLD`, `UNISON_JIT_SCHED` (keep LLVM's machine schedulers on), `UNISON_JIT_LLVM_OPTS` (any further LLVM options).
- *Alternative mechanisms, for comparison:* `UNISON_JIT_EXITS=call` or `blocks`, `UNISON_JIT_BUMP=0`.
- *Debugging:* `UNISON_JIT_DUMP_MCODE=1`, `UNISON_JIT_TRACE=1`, `UNISON_JIT_TRACE_YIELD=1`, `UNISON_JIT_TRACE_TEST=1`, `UNISON_JIT_STATS_EVERY=N`, `UNISON_JIT_STRESS=...` (force the rare paths, for tests), and `UNISON_JIT_DISABLE=...` (turn features off one at a time, for bisecting).

## What to expect

**What runs natively.** Ordinary code: arithmetic, pattern matching, data construction, calls (known and through function values), tail-recursive loops, and the builtins over lists, text, bytes, arrays, refs, floats, hashing, universal comparison and records. Requests of *affine* handlers (handlers that resume at most once, in tail position: state, exceptions, streams and most others) and their handler code are native too. [builtins.md](builtins.md) lists every builtin and says which are native.

**What stays interpreted.** Delimited continuations (`Capture`, and handlers that resume more than once or out of tail position), `handle` itself, the `IO`, `STM`, `MVar`, `Tls`, `Code`/`Value` and crypto builtins, big integers, text patterns, and any definition the JIT decides isn't worth compiling because it would spend more time crossing back and forth than it saves. Native code hands control to the interpreter for these and takes it back afterwards, so a program that mixes them still gets native code for the rest.

**Speedups.** Loops and straight-line code over numbers, data and the builtins above run several times to tens of times faster than interpreted; code dominated by the interpreted features above runs about as before. The first 100 calls of anything run interpreted in `on` mode, and compilation happens in the background, so a program that runs for well under a second gains little. Compile time is roughly tens of milliseconds per module, and startup with the JIT on costs about a tenth of a second for loading LLVM and running the checks.

**The `Map` caveat.** The interpreter replaces base's `Map`, `Set` and `Multimap` with Haskell implementations. Under the JIT those replacements are switched off, because native Unison code beats the call-out at the sizes programs commonly use, but the Haskell maps win again above a few thousand keys. A program that was fast only because of a huge map can set `UNISON_OPTIMIZATIONS=replacements` to get the replacements back under the JIT. (`-replacements` removes all of them, which is for measuring.) Serialized values and hashes are the same either way.

**Memory.** Native code allocates on the Haskell heap and is subject to GC like everything else; there is no separate heap to size. Compiled code lives for the life of the process.

## When something looks wrong

- **Is the JIT actually on?** Look for the "activated" line at startup, or run with `UNISON_JIT_LOG=1` and look for compile lines. A result that matches the interpreter says nothing about whether native code ran.
- **"the JIT is off" at startup** names the reason: no LLVM found (install one, or set `UNISON_LLVM_LIB`), a version older than 20, or a failed startup check. A failed check means the runtime's picture of GHC's data layout or of a builtin's behaviour differs from the running binary's, which is a bug to report, with the message.
- **A wrong result or a crash with the JIT on** that doesn't happen with `UNISON_JIT=off` is a JIT bug. The most useful report is the smallest program that shows it, with the mode, the `UNISON_JIT_LOG=1` output, and whether `UNISON_JIT=eager` shows it too (eager is deterministic; `on` depends on what got hot when).
- **"Warning: the runtime loaded some code unoptimized"** on stderr means the optimizer rewrote some code in a way it could not describe for writing out a continuation ([Continuations across processes](design.md#continuations-across-processes)), so that code was loaded with the optimizer off for it: it runs correctly, only more slowly. It is a bug in the optimizer; please report it with the lines the warning prints and the smallest program that shows it. `UNISON_STRICT_DEOPT=1` makes it stop the load instead, which the test runners set.
- **Slower with the JIT than without.** `UNISON_JIT_STATS=1` shows which sites hand control back to the interpreter most; a loop whose every iteration exits is the usual cause, and the site it names says what the loop does that isn't native. Large maps are the other known case, above.
