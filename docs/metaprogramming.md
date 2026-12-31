# Unison metaprogramming

Unison programs can construct, evaluate, introspect, rewrite, and
store other Unison programs. This document is an overview of the
machinery: the surface syntax for quoted code, the meta types it
denotes, and the `Meta.*` builtins that bridge the two.

## Builders and syntax

A `$unison{{...}}` quote (the typed-literal-notation quasiquotation
surface) produces first-order syntax directly: a `meta.Term meta.TermF`
value you can pattern match on, rewrite and store. The older
`[|...|]` surface produces a `meta.Builder`; use
`meta.Builder.toTerm` to obtain the same first-order syntax from it.
Unison's existing `Code` type represents compiled programs.

```unison
gen : (meta.Term meta.TermF -> meta.Term meta.TermF) -> meta.Term meta.TermF
gen k = $unison{{ x -> {{k (meta.Term.Term (Set.Set Map.Tip) (meta.ABT.Var (meta.Name.Name "x")))}} }}

pickFirst  = gen (x -> gen (_ -> x))
pickSecond = gen (_ -> gen (x -> x))
```

Each call to `gen` introduces its own binder in the generated program:
the quoted `x -> ...` becomes a `meta.TermF.Lam` whose body is an
`meta.ABT.Abs`, and occurrences of the bound variable quote as
`meta.ABT.Var` nodes. Applying these functions to `7` and `9` gives
`7` and `9` respectively.

All constructors are public. During reification, `meta.Builder.Bind`
allocates a fresh `Scope.ref` and passes its body a `meta.Builder.Var`
carrying that key. The reifier tracks the enclosing keys and their
printable names. It extends `x` to `x'` when necessary. A variable
must match an enclosing key by reference identity, even if a caller
assembles it directly. A fragment from a different reification has no
matching key. A `meta.Builder.Closed` subtree is checked for free variables
before it can inherit a surrounding scope.

The key type packages a reference with an existentially quantified scope
parameter. This lets a builder carry references from different scopes
while keeping the stored value type fixed at `Unit`. The reified tree
contains only ordinary names. Repeating the construction yields the
same syntax and content hash.

| Operation | Purpose |
|---|---|
| `meta.Builder.lam f` | Bind a variable and give its fragment to `f`. |
| `meta.Builder.app f x` | Construct an application. |
| `meta.Builder.nat n` | Lift a natural number. |
| `meta.Builder.toTerm code` | Return `Either Text (meta.Term meta.TermF)`. |
| `meta.Builder.fromTerm t` | Return `Either Text meta.Builder` for closed syntax. |
| `meta.Builder.typecheck`, `meta.Builder.run`, `meta.Builder.store` | Reify, then call the matching `Meta` primitive. |

Both conversions check closure and binding structure and rebuild cached
free-variable sets from the tree. They leave type inference to
`Meta.typecheck`, `Meta.run` and `Meta.store`. For example, `$unison{{ 1 2 }}`
can be inspected, but fails typechecking. `Meta.decompile`, `Meta.eval`
and `Meta.load` produce first-order syntax. Use `meta.Builder.fromTerm`
before splicing such a result.

## Surface syntax

### Quote — `$unison{{ e }}`

The compiler desugars a `$unison` template body into `meta.*`
construction code. A binder in generated code and a host variable of
the same name are independent. For example,
`wrap x = $unison{{ y -> {{x}} }}` returns a function whose result is
the supplied expression: the antiquoted `x` (a `meta.Term` value) is
spliced under the quoted binder `y`. `$unison{{ x -> x }}` generates
the identity function.

Supported expression forms inside a quote: literals (`Nat`, `Int`,
`Float`, `Boolean`, `Text`, `Char`); lambdas (HOAS — the binder is
in scope inside the quote); application; references and
constructors (codebase definitions resolve to `meta.TermF.Ref` /
`Constructor` / `Request`); `if`/`then`/`else`, `&&`, `||`;
`handle … with …`; `let` and `let rec` blocks; `match … with …`
including the `cases` shorthand and effect patterns (`{ op args ->
k }` / `{ x }`).

Plain identifiers in a template denote template binders or codebase
references, never provider locals; provider values enter a template
only through antiquotations (below). Other names must resolve uniquely
in the codebase. Use `meta.ABT.Var` to construct open syntax
explicitly. Hand-built syntax uses names for binding, so its author
is responsible for avoiding accidental capture.

The desugarer rejects unsupported expressions. Type annotations in a
template are dropped (they have no meaning inside a term value);
ordinary expressions inside antiquotations can use annotations.

### Antiquotation — `{{ e }}`

An antiquotation inserts a computed `meta.Term meta.TermF` value. Its
argument is ordinary Unison code evaluated afresh on each use of the
surrounding template, so it may compute or fail like any provider
expression; a failure is that use's expansion failure. There is no
automatic lifting of literal values into terms. A splice beneath a
binder in provider code runs when the body is built, so it must be
pure with respect to the provider's effect row.

### Anonymous records

Quotes support record literals, projections, setters, update blocks and
record patterns. For example, this generator swaps two fields of a
nested record and keeps all other fields.

```unison
swap = $unison{{ r -> r@p@{ y: @x, x: @y } }}
example = $unison{{ {{swap}} { p: { x: 4, y: 9 }, color: "red" } }}
```

Both `@x` and `@y` read the original `p`. Each update expression binds
that record. A nested block gets its own binder. The resulting `p`
has `x = 9` and `y = 4`.

In first-order syntax, literals and types list fields in ascending name
order. `PRecord` requires this order because it determines how the guard
and body bind pattern variables. `RecordSetBlock` keeps the path and
updates in source order, with one `ABT.Abs` per update. Duplicate fields
are rejected. A projection is a match with a single-field record pattern.
In `TypeF.Record`, `None` means a closed record and `Some row` gives
the remaining fields of an open record.

### Round-trip

`view` recognizes the `meta.Builder.Quote` and `meta.Builder.Splice` markers
and renders stored generators as source. Reified first-order terms
print as data so reading them back preserves their type.

## Runtime primitives

`Meta.normalize` is pure. The other primitives use `{IO}`.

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
| `Meta.normalize`     | `meta.Term meta.TermF -> Either Text (meta.Term meta.TermF)`                            |
| `Meta.aliasTerm`     | `Link.Term -> Text -> {IO} ()`                                                         |
| `Meta.aliasType`     | `Link.Type -> Text -> {IO} ()`                                                         |
| `Meta.deleteTerm`    | `Text -> {IO} ()`                                                                      |
| `Meta.moveTerm`      | `Text -> Text -> {IO} ()`                                                              |
| `Meta.lookup`        | `Text -> {IO} Optional Link.Term`                                                      |
| `Meta.dependents`    | `Link.Term -> {IO} [Link.Term]`                                                        |

`Meta.store` uses the same typed component hashing as `add`. `Meta.load`
retrieves the stored source. `Meta.typecheck` and `Meta.run` never
expose a runtime-only reference as a `Link.Term`.

To apply a generated function `f` to `2`, use `Meta.run $unison{{ {{f}} 2 }}`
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

The `meta` namespace comes from
[MetaSource.hs](../unison-runtime/ucm/Unison/Runtime/MetaSource.hs).
These are the central declarations with their GUIDs omitted.

```
type Builder
  = Node (TermF Builder)
  | Bind Text (Builder ->{} Builder)
  | Cycle Builder
  | Var Builder.Key
  | Closed (Term TermF)
  | Splice Builder
  | Quote Builder
type Builder.Key = Key (forall r. (forall s. Ref {Scope s} () ->{} r) ->{} r)
type Term f = Term (Set Name) (ABT f (Term f))
type ABT f a = Var Name | Abs Name a | Cycle a | Tm (f a)
type TermF a
  = App a a | Lam a | Let a a | LetRec [a] a
  | If a a a | Match a [MatchCase a] | Handle a a | Ann a (Term TypeF)
  | Ref Reference | Constructor ConstructorReference | Request ConstructorReference
  | Record [(Text, a)] | RecordSet Text a a | RecordSetBlock [Text] [(Text, a)] a
  | List [a] | Lit Literal | TermLink Referent | TypeLink Reference
type TypeF a
  = Arrow a a | ImplicitArrow a a | App a a | Effect a a | Effects [a]
  | Record (Optional a) [(Text, a)]
  | Forall a | IntroOuter a | Ref Reference | Ann a Kind
type Pattern
  = PUnbound | PVar | PBoolean Boolean | PInt Int | PNat Nat | PFloat Float
  | PText Text | PChar Char | PBytes Bytes | PConstructor Reference Nat [Pattern]
  | PAs Pattern | PEffectPure Pattern | PEffectBind Reference Nat [Pattern] Pattern
  | PRecord [(Text, Pattern)]
  | PSequenceLiteral [Pattern] | PSequenceOp Pattern SeqOp Pattern
```

Each declaration has a fixed GUID. Its content hash also depends on
its shape and dependencies. Record support changes the hashes of
`Pattern`, `MatchCase`, `TypeF`, `TermF` and `Builder`. The affected
builtins have new versions under their existing names. When moving from
an earlier prototype, refresh the builtins and recheck generators against
the updated types.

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
| `meta-quote-run.md`                   | One-shot evaluation, reentrant generators and scope checks.      |
| `meta-quote-match.md`                 | Pattern matching inside quotes.                             |
| `meta-quote-let.md`                   | `let`, `let rec`, `if`, `handle` inside quotes.             |
| [`meta-quote-records.md`](../unison-src/transcripts/meta-quote-records.md) | Anonymous records, nested updates, patterns and row types. |
| `meta-quote-power.md`                 | Oleg-style staged `power` — cross-stage variable binding.   |
| `meta-typecheck.md` / `meta-load.md` / `meta-store.md` | The IO primitives in isolation.            |
| `meta-rewrite.md`                     | The full load → transform → store workflow.                 |
| `meta-ucm-builtins.md`                | All six UCM-as-builtins in one read-through.                |
| `meta-derive-functor-nested.md`       | Deriving Functor for `Search a = Found a \| Continue (Optional (Search a))` — recursion + nested instances. |
| `meta-futamura.md`                    | A staged DSL compiler using an environment of builders. |

## Limitations

The builder has no result type parameter. Splices are explicit and
the generated program is typechecked after reification. Code that edits
raw `meta.Term` trees directly must preserve binding relationships.

## File pointers

- `unison-runtime/ucm/Unison/Runtime/MetaSource.hs` — the embedded
  Unison source for the pinned meta types and `meta.Builder` implementation.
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
  type signatures, including `Meta.normalize`.
- `unison-syntax/src/Unison/Syntax/Lexer/Unison.hs` — lexer
  entries for `[|`, `|]`, `${`.
