# Prelude of the Loop README

This transcript is run before [`../README.md`](../README.md), in the same codebase. It
puts the builtins in `scratch/main`, and beside them, under `reference.`, the
[reference implementation](../reference.u) of loops: `Loopd` (for "loop denotation"), with
an operation `reference.Loopd.x` for each builtin `Loop.x`.

The reference is written against the base library. It is loaded in a branch of its own,
after the few names of base that it uses ([`reference-base.u`](../reference-base.u)), with
the builtin boxed arrays under base's names for them.

``` ucm :hide
scratch/reference> builtins.mergeio lib.builtins

scratch/reference> alias.type lib.builtins.MutableArray mutable.Array

scratch/reference> alias.type lib.builtins.ImmutableArray data.Array

scratch/reference> alias.term lib.builtins.MutableArray.read mutable.Array.read

scratch/reference> alias.term lib.builtins.MutableArray.write mutable.Array.write

scratch/reference> alias.term lib.builtins.MutableArray.size mutable.Array.size

scratch/reference> alias.term lib.builtins.ImmutableArray.read data.Array.read

scratch/reference> alias.term lib.builtins.ImmutableArray.size data.Array.size

scratch/reference> alias.term lib.builtins.ImmutableArray.fromList data.Array.fromList

scratch/reference> load unison-runtime/src/Unison/Runtime/Loop/reference-base.u

scratch/reference> update

scratch/reference> load unison-runtime/src/Unison/Runtime/Loop/reference.u

scratch/reference> update

scratch/main> builtins.mergeio lib.builtins

scratch/main> fork /reference: reference
```
