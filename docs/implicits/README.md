# Implicit arguments in Unison

[Resolution rules](resolution.md) · [PR map](stack.md) · [Adversarial review and compatibility checks](review.md)

**Proposal under review.** The [original prototype](https://github.com/unisonweb/unison/pull/6238) is superseded by a series of small changes. The [opt-in writer](https://github.com/unisonweb/unison/pull/6437) is a draft. Its codebase setting, `experimental.implicits`, defaults to false. Keep writes gated until the release checks below pass.

## One example from source to storage

A function of type `D => A` takes a value of type `D` implicitly. We call that value a *dictionary*. It can be as simple as a number. A *given* is a binding eligible to supply a dictionary. A *goal* is the type of a dictionary needed at one expression.

```unison
given first : Nat = 42

pick : Nat => Nat
pick = summon

answer : Nat
answer = pick

manual = give pick 7
> (answer, manual)
```

The watch evaluates to **(42, 7)**. Here is why.

1. `summon : a => a` returns its dictionary. Inside `pick`, the expected result determines `a` as `Nat`. The implicit parameter of `pick` supplies that dictionary, ahead of `first`.
2. At `answer`, using `pick` creates a new `Nat` goal. The visible given `first` satisfies it.
3. `give pick` exposes the underlying ordinary function at that site. The caller supplies 7 explicitly.

The runtime sees the equivalent of `pick d = d`, `answer = pick first` and `manual = pick 7`. The stored signature of `pick` still says `Nat => Nat`. The distinction matters to future callers. The stored body of `answer` references the choice already made. Adding another given can make a **new** call ambiguous. It cannot change what the existing definition computes.

An unconstrained `bad = summon` is rejected even when there is only one given. Use a signature, a surrounding expression that determines the type, or an explicit argument. This is the main restriction of the first implementation.

## Classes use the same mechanism

```unison
structural class Box a = { value : a }
given box : Box Nat = Box.Box 37

result : Nat
result = Box.value
```

A class produces a record and getters. The getter here needs a `Box Nat`. Checking the result fixes the element type, search selects `box`, and the getter returns 37. There is no runtime registry. Two aliases for the same stored dictionary identify one candidate. Two different implementations of the same type can be ambiguous.

## What the compiler commits to

| Phase | Responsibility | Invariant to review |
| --- | --- | --- |
| Parse and identify | Give each expression and binder a stable identity. Record `given`, `give` and class provenance. | Reused spans and repeated names cannot redirect an insertion. |
| Infer | Check ordinary types, instantiate qualified references, introduce dictionary parameters and record goals. Finish type-directed name resolution. | Only the successful final pass contributes notes. Candidates cannot solve unknown goal variables. |
| Resolve | Collect completed schemes, visible bindings and namespace marks. Match candidates, check prerequisites recursively, then rank the remaining candidates. | A search produces one explicit tree per argument slot or a diagnostic. See the [rules](resolution.md). |
| Elaborate | Insert lambdas at definitions and applications at uses. Freshen locals to avoid capture. | Each decision is consumed once. Generated expressions are never searched again. |
| Verify | Lower implicit arrows to ordinary arrows for a second whole-file check against the claimed signatures. | Recompute dependency groups after insertion. An invalid body or newly unguarded cycle cannot be stored. |
| Store and render | Keep qualified public signatures, explicit choices in bodies, and namespace metadata for marks. | Editing checked code must preserve its choices. Formatting unverified source must preserve its inference intent. |

The second check catches ill-typed rewrites. It cannot tell whether two well-typed dictionaries were ranked correctly. That distinction motivates the [coherence tests](review.md).

## Where the behavior is visible

- **UCM and the language server** use the same codebase setting. Changing it invalidates stale analysis. In an isolated experimental codebase, set `config.set experimental.implicits true` and run `builtins.merge` to install `summon`. Loading a file alone does not install it.
- **Namespaces** store given membership by parent namespace and term reference. `mark.given` and `unmark.given` affect aliases in that namespace without changing the term hash. `givens` lists non-library marks. Resolution also considers visible library marks.
- **Editing and repair** use explicit `give` applications and lambdas for checked definitions. The result may be more verbose than the source. Canonical printing protects the existing dependency graph when the environment changes. If the mode cannot safely represent a checked definition, fail before overwriting a file.
- **Sync and browsing** must preserve the hash distinction between `=>` and `->`, even when the two bodies look identical. Share must also display the correct mark at the requested name and preserve explicit applications.

## Release order

1. Review the [foundations and inactive integration](stack.md) in stack order. Each PR targets the preceding tree. Use the map to review one concern across several changes.
2. Reconcile [type aliases](https://github.com/unisonweb/unison/pull/6243) with the stack. Check nested aliases in goals, public signatures and disabled-mode editing. The combined test build is separate from the public stack.
3. Protect local databases before writing the new type encoding. Records use tag 8, implicit arrows use tag 9. These are distinct from schema versions. The tested sequence is schema 27 → 28 for aliases → 29 for implicit writers. Verify the actual versions again after rebasing.
4. Review [Share #182](https://github.com/unisonweb/share-api/pull/182) for aliases, [#183](https://github.com/unisonweb/share-api/pull/183) for implicit definitions and [#184](https://github.com/unisonweb/share-api/pull/184) for [older client protection](review.md#protecting-older-clients). Deploy the migration and compatible servers before allowing public uploads.
5. Include the [compiler fixes](stack.md#compiler-follow-ups) before shipping the writer. Repeat the [compatibility checks](review.md) on the actual release revisions and review activation separately. General availability is a further decision.
