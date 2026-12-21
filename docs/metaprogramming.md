# Unison metaprogramming

Unison programs can construct, evaluate, introspect, rewrite, and
store other Unison programs. This document is an overview of the
machinery: the surface syntax for quoted code, the meta types it
denotes, and the `Meta.*` builtins that bridge the two.

## Two layers

There are two layers, related by encode/decode:

- **The runtime layer** — ordinary Unison values. Lambdas, ADT
  constructors, references, `Link.Term`s, the works.
- **The meta layer** — Unison data types in the `meta` namespace
  (`meta.Term`, `meta.TermF`, `meta.TypeF`, `meta.ABT`,
  `meta.Reference`, `meta.Pattern`, …) that mirror the underlying
  AST. A value of type `meta.Term meta.TermF` is an AST node,
  manipulable with ordinary pattern matching.

`Meta.decompile` turns a value into syntax. `Meta.typecheck` returns
its inferred type as syntax. `Meta.run` checks and evaluates syntax
without writing to the codebase. `Meta.store` persists a definition
and returns its link, which `Meta.eval` can evaluate while cached.

## Surface syntax

### Quote — `[| e |]`

Lifts a Unison expression to a `meta.Term meta.TermF` value. The
parser walks the expression and desugars it into the corresponding
`meta.Term` / `meta.ABT` / `meta.TermF` constructors at compile time.

Supported expression forms inside a quote: literals (`Nat`, `Int`,
`Float`, `Boolean`, `Text`, `Char`); lambdas (HOAS — the binder is
in scope inside the quote); application; references and
constructors (codebase definitions resolve to `meta.TermF.Ref` /
`Constructor` / `Request`); `if`/`then`/`else`, `&&`, `||`;
`handle … with …`; `let` and `let rec` blocks; `match … with …`
including the `cases` shorthand and effect patterns (`{ op args ->
k }` / `{ x }`).

A quote first looks for a binder in the enclosing quoted code, even
when the reference appears inside a nested quote in a splice. In
`[| y -> ${power 7 [| y |]} |]` the inner `y` denotes the lambda
argument even if the codebase already contains a definition called `y`.
The parser gives quoted binders template-local names. A helper like
`wrap z = [| x -> ${z} |]` can introduce its own `x` without capturing
the caller's `x` in `[| x -> ${wrap [| x |]} |]`. Compilation restores
readable binder names after composition and rejects open terms.

Binder identities belong to templates. If a generator nests two copies
of the same template around a use of the same binder, the syntax cannot
tell which invocation supplied the variable. Checking, running or storing
that syntax returns `Left`. Use distinct templates for those binders.

Other names must resolve uniquely in the codebase. Use `meta.ABT.Var`
to construct open syntax explicitly. Hand-built syntax uses names for
binding, so its author is responsible for avoiding accidental capture.

The parser rejects unsupported expressions, including type annotations
inside quotes. Ordinary expressions inside splices can use annotations.

### Splice — `${ e }`

Plugs a `meta.Term meta.TermF` value into the surrounding quote at
that position. The spliced expression must evaluate to a meta-term
of the matching shape. At runtime the splice is wrapped in
`Meta.splice` (an identity function) so the printer can recover
the source form when round-tripping.

### Round-trip

`view` of any term whose body is a quote reconstructs the
`[| … |]` source from the desugared form, including splices —
stored macros show up as source the way they were written, not as
raw constructor trees.

## Runtime primitives

All live under `Meta.*` and run in `{IO}`. Each has a Prim1 or
Prim2 opcode and is wired through `CCache` for closures that need
to call back into the runtime.

| Builtin              | Type                                                                                  |
|----------------------|---------------------------------------------------------------------------------------|
| `Meta.decompile`     | `a -> {IO} meta.Term meta.TermF`                                                       |
| `Meta.typecheck`     | `meta.Term meta.TermF -> {IO} Either Text (meta.Term meta.TypeF)`                      |
| `Meta.run`           | `meta.Term meta.TermF -> {IO} Either Text (meta.Term meta.TermF)`                       |
| `Meta.eval`          | `Link.Term -> {IO} Either Text (meta.Term meta.TermF)`                                 |
| `Meta.load`          | `Link.Term -> {IO} Optional (meta.Term meta.TermF)`                                    |
| `Meta.store`         | `meta.Term meta.TermF -> {IO} Either Text Link.Term`                                   |
| `Meta.dataDeclShape` | `meta.Reference -> {IO} Optional [(meta.ConstructorReference, [meta.Term meta.TypeF])]`|
| `Meta.linkRef`       | `Link.Term -> meta.Reference`                                                          |
| `Meta.splice`        | `meta.Term meta.TermF -> meta.Term meta.TermF` (splice marker)                               |
| `Meta.aliasTerm`     | `Link.Term -> Text -> {IO} ()`                                                         |
| `Meta.aliasType`     | `Link.Type -> Text -> {IO} ()`                                                         |
| `Meta.deleteTerm`    | `Text -> {IO} ()`                                                                      |
| `Meta.moveTerm`      | `Text -> Text -> {IO} ()`                                                              |
| `Meta.lookup`        | `Text -> {IO} Optional Link.Term`                                                      |
| `Meta.dependents`    | `Link.Term -> {IO} [Link.Term]`                                                        |

`Meta.store` uses the same typed component hashing as `add`. `Meta.load`
retrieves the stored source. `Meta.typecheck` and `Meta.run` never
expose a runtime-only reference as a `Link.Term`.

To apply a generated function `f` to `2`, use `Meta.run [| ${f} 2 |]`
and match the resulting syntax. See the
[staged power example](../unison-src/transcripts/meta-quote-run.md).
`Meta.eval` returns `Left` for a constructor, a cache miss, or a
decompiler error. Evaluation can still raise runtime exceptions.

`Meta.dataDeclShape` introspects a data type's constructors and
field types — the substrate for type-shape-driven derivers like
`Functor`. `Meta.linkRef` extracts a `meta.Reference` from a
`Link.Term`, useful for embedding hash-addressed references inside
quoted code.

`Meta.lookup` reads a snapshot taken at the start of evaluation.
`Meta.dependents` queries the codebase. Namespace changes are queued
until evaluation succeeds. UCM then checks and applies them in order.
A rejected edit stops the queue and reports an error in UCM. Earlier
successful edits remain in place. A runtime exception discards the
queue. Returning an application-level `Left` counts as a normal return.

Aliases require a stored definition or builtin and an unused destination.
Moves use `move.term` checks. `Meta.deleteTerm` refuses to leave unnamed
dependencies and never opens an interactive repair branch.

For the opposite direction of `dependents` — "what does this
*depend on*" — use the existing `Code.dependencies` builtin on a
cached `Code` value.

## Meta types

The Unison-side types live under the `meta` namespace, defined in
`unison-runtime/ucm/Unison/Runtime/MetaSource.hs` with pinned
hashes:

```
type Term f = Term (Set Name) (ABT f (Term f))
type ABT f a = Var Name | Abs Name a | Cycle a | Tm (f a)
type TermF a
  = App a a | Lam a | Let a a | LetRec [a] a
  | If a a a | Match a [MatchCase a] | Handle a a | Ann a (Term TypeF)
  | Ref Reference | Constructor ConstructorReference | Request ConstructorReference
  | Sequence [a] | Lit Literal
type TypeF a
  = TypeRef Reference | TypeArrow a a | TypeApp a a | TypeForall a
  | TypeEffect a a | TypeEffects [a] | TypeIntroOuter a | TypeTypeVar Name
type Pattern
  = PUnbound | PVar | PBoolean Boolean | PInt Int | PNat Nat | PFloat Float
  | PText Text | PChar Char | PBytes Bytes | PConstructor Reference Nat [Pattern]
  | PAs Pattern | PEffectPure Pattern | PEffectBind Reference Nat [Pattern] Pattern
  | PSequenceLiteral [Pattern] | PSequenceOp Pattern SeqOp Pattern
```

The hashes are pinned at the GUID level (`unique[…]`) — changing
the shape of any of these types changes the hash and invalidates
every codebase reference that uses them. Evolve them in lockstep
with the `MetaSource` source and the matching Haskell wrappers in
`MetaCompile` / `MetaDecompile`.

## Generating a given

The [Show example](../unison-src/transcripts/meta-derive-given.md)
enables `experimental.implicits` before `builtins.mergeio` so UCM
installs `summon`. The macro constructs a `Show Nat` dictionary and
`Meta.store` returns its link. After `alias.term` gives the dictionary
a name, `mark.given` makes it available to the resolver.

The annotation on `chosen : Show Nat` determines what `summon` needs.
Removing the mark makes a fresh request fail even though the term is
still stored. Quoting and evaluating ordinary terms work with the
experimental setting off.

## Transcripts

A reading order, easiest to most demanding:

| Transcript                            | What it covers                                              |
|---------------------------------------|-------------------------------------------------------------|
| `meta-tour.md`                        | Whirlwind tour through the whole API.                       |
| `meta-quote.md`                       | Basic quoting, splicing, free-var handling.                 |
| `meta-quote-run.md`                   | One-shot evaluation, scope and ambiguous binder errors.      |
| `meta-quote-match.md`                 | Pattern matching inside quotes.                             |
| `meta-quote-let.md`                   | `let`, `let rec`, `if`, `handle` inside quotes.             |
| `meta-quote-power.md`                 | Oleg-style staged `power` — cross-stage variable binding.   |
| `meta-typecheck.md` / `meta-load.md` / `meta-store.md` | The IO primitives in isolation.            |
| `meta-rewrite.md`                     | The full load → transform → store workflow.                 |
| `meta-ucm-builtins.md`                | All six UCM-as-builtins in one read-through.                |
| `meta-derive-functor-nested.md`       | Deriving Functor for `Search a = Found a \| Continue (Optional (Search a))` — recursion + nested instances. |
| `meta-futamura.md`                    | The Futamura projections — staged DSL compiler in 30 lines. |

## What's not built

- **Typed `Code a` wrapper.** Everything is `meta.Term meta.TermF`;
  a typed quotation layer (à la Scala 3 / MetaOCaml) is future work
  that could be built on top.
- **Auto-lift / cross-stage persistence.** Splices are explicit.

The pinned meta types predate anonymous records. Quoting an anonymous
record, update, or pattern is unsupported. Named data declarations and
their constructors continue to use the existing declaration API.

## File pointers

- `unison-runtime/ucm/Unison/Runtime/MetaSource.hs` — the embedded
  Unison source for the meta types, with pinned hashes.
- `unison-runtime/ucm/Unison/Runtime/MetaDecompile.hs` — runtime
  value → `meta.Term` value (the `Meta.decompile` substrate).
- `unison-runtime/ucm/Unison/Runtime/MetaCompile.hs` — `meta.Term`
  value → real `Term` AST + typechecker dispatch (the
  `Meta.typecheck` / `Meta.run` / `Meta.store` substrate).
- `unison-runtime/ucm/Unison/Runtime/Interface.hs` — runtime
  installers for the `Meta.*` builtins (search for `metaTC`,
  `metaStoreF`, `metaAliasTermF`, etc.).
- `parser-typechecker/src/Unison/Syntax/TermParser.hs` —
  `desugarQuote` and the helpers it depends on.
- `parser-typechecker/src/Unison/Syntax/TermPrinter.hs` —
  `toQuotedSource` does the printer round-trip for `[| … |]`.
- `parser-typechecker/src/Unison/Builtin.hs` — `Meta.*` builtin
  type signatures and `Meta.splice`.
- `unison-syntax/src/Unison/Syntax/Lexer/Unison.hs` — lexer
  entries for `[|`, `|]`, `${`.
