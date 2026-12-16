# Adversarial review and compatibility checks

[Design](README.md) · [Proposed rules](resolution.md) · [PR map](stack.md)

**Keep the writer in draft.** The independent core check rejected the bad programs tested here. It cannot catch a well-typed choice of the wrong dictionary. The first two findings affect which value a program computes.

This review distinguishes the [published tip](https://github.com/unisonweb/unison/tree/f8e07fceee6fefa1e64aa9f7d5e59eef6475f77f), a local integration of [aliases](https://github.com/unisonweb/unison/pull/6243) with the stack, and experimental fixes. Local results do not establish that a release build or deployed server is compatible.

## 1. A pure prerequisite chain can disappear

[Candidate decomposition](https://github.com/unisonweb/unison/blob/f8e07fceee6fefa1e64aa9f7d5e59eef6475f77f/parser-typechecker/src/Unison/Typechecker/GivenResolver.hs#L69-L81) peels quantifiers and implicit arrows. It leaves a computation wrapper around the result.

```unison
given flag : Boolean = true
given inner : Boolean => Nat = 2
answer : Nat
answer = summon
> answer
```

Expected 2. The published checker reports no `Nat` given. If a namespace already supplies `given outer : Nat = 1`, the overlooked local choice allows 1 to win silently. The in-file scheme can contain a quantified ability variable in positive position. The stored signature can instead contain `Boolean => {} Nat`. Test both forms.

**Required fix.** Normalize pure generalized abilities before decomposing a qualified candidate. Recognize the empty result row after a dictionary argument. Preserve any required ability. Verify that `Boolean => {IO} Nat` cannot supply a pure `Nat` by dropping `IO`. A local experiment passed the in-file and stored examples and a negative required-ability regression. The same experiment passed all 743 combined parser and typechecker tests. Two prerequisites resolved in order and a polymorphic `a => Box a` produced `Box 42` both in-file and after saving.

## 2. Ambiguity in a prerequisite can silently change the winner

[Scope selection](https://github.com/unisonweb/unison/blob/f8e07fceee6fefa1e64aa9f7d5e59eef6475f77f/parser-typechecker/src/Unison/Typechecker/GivenResolver.hs#L103-L126) propagates resource exhaustion but filters all other failed attempts. An ambiguous child is indistinguishable from a missing child at the parent.

Isolate this from finding 1 by using the resolver directly. Put a `Nat` candidate in ambient scope and a local candidate with conclusion `Nat` and prerequisite `Boolean`. Give the local scope one Boolean, then two distinct Booleans.

| Available Boolean dictionaries | Published resolver | Proposed result |
| --- | --- | --- |
| None | Outer | Outer |
| One | Local | Local |
| Two | Outer | Report the competing Booleans |

Every permutation of the three pools produced the result in the middle column. The local experiment for finding 1 also reproduced the change from 2 to 1 in UCM. A final rule must cover nested prerequisites, equally ranked alternatives, more-specific choices, cycles, and candidate permutations. A change to ambiguity propagation requires revisiting the existing cycle test, which currently expects a missing goal.

## 3. Unguarded dictionary recursion leaks an internal error

```unison
given loop : Nat = summon
```

The dependency appears only after dictionary insertion. The second check correctly rejects the unguarded cycle. [Error conversion](https://github.com/unisonweb/unison/blob/f8e07fceee6fefa1e64aa9f7d5e59eef6475f77f/parser-typechecker/src/Unison/Typechecker/GivenElaboration.hs#L33-L44) wraps it in `OtherBug` and prints internal terms. A two-binding cycle through `Nat` and `Boolean` failed the same way. Preserve the ordinary cycle diagnostic and source range. Keep invalid insertion plans classified as compiler bugs.

## 4. The work limit misses expensive comparisons

The published resolver charges candidate attempts, then compares successful candidates pairwise for specificity. The table measures one root goal on an Apple Silicon development machine. It excludes parsing, persistence and pretty-printing. Each entry is the median CPU time of five runs after a warm-up, using GHC 9.10.3 and the repository's fast build. The driver forces the full ambiguity list.

| Distinct references | One matching `Nat`, rest `Text` | All matching `Nat` |
| ---: | ---: | ---: |
| 100 | 0.15 ms | 9.7 ms |
| 200 | — | 38.0 ms |
| 400 | — | 150.5 ms |
| 800 | — | 603.5 ms |
| 1,000 | 1.79 ms | — |
| 5,000 | 10.84 ms | — |
| 10,000 | 30.94 ms | — |
| 10,001 | Search limit | — |

The approximate fourfold cost when doubling ties is consistent with quadratic comparison. The 10,001-entry case fails even with a unique answer because unrelated heads consume budget. A local shortcut for equally matching rigid heads reduced the 800-way tie to 2.3 ms. This leaves the polymorphic worst case. Index by conclusion shape with a fallback for flexible heads, budget specificity work, and benchmark repeated goals before changing the default limits.

A second test seeded real UCM namespaces with 10, 100, 500 and 1,000 distinct marked Text terms plus one Nat. Each transcript loaded 20 annotated bindings and evaluated a watch. At 1,000 unrelated givens the median of three fresh UCM processes was 1.02 s for literal values and 1.17 s for 20 summons. This includes startup, SQLite and checking in the experimental combined build. Concurrent builds made smaller differences noisy. Use the isolated measurements above to reason about the resolver itself.

## 5. Local schema checks cannot protect an older sync client

A client built from [the alias PR](https://github.com/unisonweb/unison/pull/6243) understands schema 28 and aliases. It correctly refused to open a schema-29 database. But when it cloned the mixed project below into an existing schema-28 codebase, Share sent an alias containing an implicit arrow. Decoding failed in `getTypeAliasEntry` with **unknown tag 9**. UCM displayed an unexpected exception.

The test observed 41 objects, one project, one branch and zero temporary entities before and after the failed clone. An unrelated saved value still evaluated to 533. These checks establish recovery for this case. They do not cover partial transfers or every old client.

### Protecting older clients

[Share #183](https://github.com/unisonweb/share-api/pull/183) reads, indexes and renders the new representation. [Share #184](https://github.com/unisonweb/share-api/pull/184) protects downloads. Both drafts use the same [integration of the two public heads](https://github.com/unisonweb/unison/commit/c34bd8f3e25a9b1065dcf3b472f7864a119d533e). It includes schema 29 and fixes for printing through aliases.

A client able to decode tag 9 includes the token `implicit-arrows` in the `Unison-Sync-Features` request header, even when the parser setting is off. A missing token means the client needs legacy data. Share tracks the serialized bytes that contain the tag when saving components. A reference to another definition does not itself require the tag. Sharing the same bytes across owners preserves the classification.

- **Sync v1** rejects a requested batch containing an incompatible component using the existing unsupported-entity error. Earlier compatible batches may already have arrived.
- **Sync v2** considers the dependencies the client still needs. For a legacy request, any incompatible component sorts first. Share can send an error before the initial success chunk or any entity. Otherwise the stream retains dependency order.

The guarded run used a fresh database with all 104 migrations. The rollback suite included an implicit arrow nested inside a term annotation, a constructor argument and a transitive alias dependency.

| Reader and input | Expected and observed |
| --- | --- |
| Schema-28 client, implicit term or mixed project | UCM said “Try upgrading to the latest version of ucm.” The database counts above stayed unchanged and the saved value still evaluated to 533. |
| Same client, ordinary project | Clone succeeded and the watch evaluated to 919. |
| Same client, just the two aliases below | Upgrade guidance without an exception. The project contains no `summon` or other implicit term that could account for this result. |
| Direct v1 requests for the four entities in the alias project | Only the alias containing the actual arrow was blocked. The same request with the token succeeded. |
| Standalone stack plus the header, syntax disabled | The term-only clone succeeded and the stored application evaluated to 42. |
| Combined client plus the header, syntax disabled | The mixed clone succeeded and the saved results were `(42, 37)`. |

To isolate alias decoding, enable the syntax in a fresh codebase, skip `builtins.merge`, and add only these declarations. Push to an isolated server. Clone into a separate codebase with each reader.

```unison
type alias Choice a = a => a
type alias Outer a = Choice a
```

**Rollout is still a release gate.** Install the classification table and update all Share instances before accepting public writes. If a database already contains experimental uploads, identify and backfill those bytes first. The migration only creates the table. A client header cannot protect a download from an unmodified server.

## Soundness checks that held

- An unannotated `bad = summon` with exactly one visible `Nat` still required an annotation. A rigid signature `bad : a` could not be justified by that `Nat`.
- The [worked example](README.md#one-example-from-source-to-storage) produced `(42, 7)`. The explicit call overrides the ambient dictionary. Independent verification rejected both direct and mutual unguarded cycles.
- The existing [resolver tests](https://github.com/unisonweb/unison/blob/f8e07fceee6fefa1e64aa9f7d5e59eef6475f77f/parser-typechecker/tests/Unison/Test/Typechecker/GivenResolver.hs) exercise permuted pools, rigid variables, alpha-renaming, escaping bound variables, shared substitutions, alias deduplication, path-local cycles and growing goals. These are finite checks. They cannot establish soundness for every program.

## UCM, aliases and Share

The initial round trip used a local schema-29 integration of aliases and implicits with an implicit-aware Share reader built against the same source. The follow-up contribution test used the experimental compiler fixes with that same server. Share listened on loopback with a fresh PostgreSQL 15 database, all 103 migration files and an isolated Redis instance. The fixtures used local development identities. No public service was involved.

```unison
type alias Count = Nat
type alias Choice = Nat => Nat
type alias Outer = Choice
structural class Box a = { value : a }
given box : Box Count = Box.Box 37
given first : Count = 42
pick : Outer
pick = summon
answer : Nat
answer = pick
result : Nat
result = Box.value
> (answer, result)
```

| Check | Observed |
| --- | --- |
| Upgrade and rollback protection | A schema-28 alias survived migration to 29. The new client saved and reopened a dictionary application. The old client refused the newer codebase. |
| Push and fresh clone | UCM uploaded 485 entities via sync v1. A second codebase downloaded via sync v2. Saved and newly checked calls evaluated to `(42, 37, 42, 37)`. |
| Edit, load and update | The displayed causal hash stayed `#gk80v0g1k9` across push, clone and canonical editing. The generated source retained explicit choices. |
| HTTP browse | Eight authenticated definition lookups rendered both alias levels, the class, the given, the dictionary lambda and the selected arguments. |
| Membership-only change | Unmarking `first` uploaded two entities. A fresh clone preserved `answer = 42` while a new use of `pick` failed with a missing `Nat` given. |
| Contribution merge | The completed HTTP diff showed the removed `given` keyword on `first`. A fast-forward merge succeeded and another clone preserved the old answer while rejecting a fresh lookup. |
| Database and sync internals | Rollback-only fixtures checked staging, dependency order, owner isolation, download bytes, hash validation, search, source rendering and both diff paths. |

Repeat with the actual release revisions. Verify the mixed-version rejection path on every deployed replica before allowing public writes. Production replication, load and deployment remain outside these local results.
