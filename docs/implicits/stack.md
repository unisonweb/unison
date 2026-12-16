# Implicits PR map

[Design](README.md) · [Resolution rules](resolution.md) · [Review findings](review.md)

Read top to bottom for dependency order. Each link opens the individual diff and discussion. The table covers the 90 PRs replacing [#6238](https://github.com/unisonweb/unison/pull/6238). The first 89 prepare the feature. **The opt-in writer is a draft.** Its [compatibility dependencies](#compatibility-follow-ups) and [compiler fixes](#compiler-follow-ups) follow the original series.

For a short review, start with [candidate search](https://github.com/unisonweb/unison/pull/6272), [determined goals](https://github.com/unisonweb/unison/pull/6293), [core verification](https://github.com/unisonweb/unison/pull/6302), [checked printing](https://github.com/unisonweb/unison/pull/6382) and [activation](https://github.com/unisonweb/unison/pull/6437).

- [Resolution and representation](#resolution-and-representation) · 9 PRs
- [Typechecking and scope](#typechecking-and-scope) · 18 PRs
- [Surface language and file checking](#surface-language-and-file-checking) · 12 PRs
- [Classes and namespace marks](#classes-and-namespace-marks) · 12 PRs
- [Printing and source identity](#printing-and-source-identity) · 13 PRs
- [Repair and merge](#repair-and-merge) · 10 PRs
- [UCM and editor integration](#ucm-and-editor-integration) · 9 PRs
- [Activation and compatibility](#activation-and-compatibility) · 7 PRs
- [Compatibility follow-ups](#compatibility-follow-ups) · UCM and Share
- [Compiler follow-ups](#compiler-follow-ups) · 7 PRs

## Resolution and representation

Can search select one dictionary independently of enumeration order? Check rigid variables, shared substitutions, bounds and distinct wire tags.

| PR | Change | Haskell lines | Transcripts |
| --- | --- | ---: | --- |
| [#6269](https://github.com/unisonweb/unison/pull/6269) | Preserve reserved namespace names when parsing text | 53 | full |
| [#6270](https://github.com/unisonweb/unison/pull/6270) | Select lexical dictionaries by binding identity and scope | 56 | full |
| [#6271](https://github.com/unisonweb/unison/pull/6271) | Match polymorphic dictionaries without solving goal variables | 35 | full |
| [#6272](https://github.com/unisonweb/unison/pull/6272) | Resolve dictionary premises with bounded, context-sensitive search | 91 | full |
| [#6273](https://github.com/unisonweb/unison/pull/6273) | Prefer strictly more specific dictionary conclusions | 10 | full |
| [#6274](https://github.com/unisonweb/unison/pull/6274) | Bound the size of generated implicit goals | 15 | full |
| [#6275](https://github.com/unisonweb/unison/pull/6275) | Represent and store implicit function arrows | 93 | full |
| [#6276](https://github.com/unisonweb/unison/pull/6276) | Handle implicit parameters in function-type utilities | 14 | full |
| [#6285](https://github.com/unisonweb/unison/pull/6285) | Decompose qualified signatures into dictionary candidates | 15 | targeted |

## Typechecking and scope

Follow one goal from source identity to the verified binding. Check shadowing, forward references and dependency groups after insertion.

| PR | Change | Haskell lines | Transcripts |
| --- | --- | ---: | --- |
| [#6286](https://github.com/unisonweb/unison/pull/6286) | Verify explicit dictionary bodies before accepting elaboration | 51 | targeted |
| [#6287](https://github.com/unisonweb/unison/pull/6287) | Track given membership in namespace metadata | 53 | full |
| [#6288](https://github.com/unisonweb/unison/pull/6288) | Keep effect rows outside implicit constraint contexts | 16 | full |
| [#6289](https://github.com/unisonweb/unison/pull/6289) | Check implicit arrows without erasing dictionary requirements | 45 | full |
| [#6290](https://github.com/unisonweb/unison/pull/6290) | Track expression identity separately from source location | 79 | full |
| [#6291](https://github.com/unisonweb/unison/pull/6291) | Identify lexical dictionary bindings without changing source diagnostics | 82 | targeted |
| [#6292](https://github.com/unisonweb/unison/pull/6292) | Insert dictionaries at identified expression sites | 65 | targeted |
| [#6293](https://github.com/unisonweb/unison/pull/6293) | Require determined goal types before dictionary search | 27 | targeted |
| [#6294](https://github.com/unisonweb/unison/pull/6294) | Record dictionary goals at precise checker application sites | 105 | full |
| [#6295](https://github.com/unisonweb/unison/pull/6295) | Capture lexical givens by their active binder identities | 45 | targeted |
| [#6296](https://github.com/unisonweb/unison/pull/6296) | Order generated dictionary parameters within source scopes | 28 | targeted |
| [#6297](https://github.com/unisonweb/unison/pull/6297) | Introduce dictionary parameters while checking qualified definitions | 94 | full |
| [#6298](https://github.com/unisonweb/unison/pull/6298) | Build complete dictionary plans independently of note order | 51 | targeted |
| [#6299](https://github.com/unisonweb/unison/pull/6299) | Record completed given schemes for deferred resolution | 18 | targeted |
| [#6300](https://github.com/unisonweb/unison/pull/6300) | Preserve source given scope across dependency grouping | 15 | targeted |
| [#6301](https://github.com/unisonweb/unison/pull/6301) | Resolve source givens from their completed binding schemes | 35 | targeted |
| [#6302](https://github.com/unisonweb/unison/pull/6302) | Accept dictionary elaboration only after core verification | 80 | full |
| [#6303](https://github.com/unisonweb/unison/pull/6303) | Keep elaboration decisions from the final name-resolution pass | 61 | full |

## Surface language and file checking

Compare implicit and explicit calls. Verify that name resolution, effects and diagnostic locations survive elaboration.

| PR | Change | Haskell lines | Transcripts |
| --- | --- | ---: | --- |
| [#6375](https://github.com/unisonweb/unison/pull/6375) | Keep given and explicit-dictionary source marks on individual nodes | 73 | targeted |
| [#6376](https://github.com/unisonweb/unison/pull/6376) | Check explicit dictionary passing at identified source sites | 56 | targeted |
| [#6377](https://github.com/unisonweb/unison/pull/6377) | Parse qualified types behind an internal syntax opt-in | 62 | full |
| [#6378](https://github.com/unisonweb/unison/pull/6378) | Parse given bindings and explicit dictionary expressions by source site | 60 | full |
| [#6379](https://github.com/unisonweb/unison/pull/6379) | Preserve prepared binder plans across name resolution | 29 | targeted |
| [#6380](https://github.com/unisonweb/unison/pull/6380) | Unify name resolution and verified dictionary elaboration | 112 | full |
| [#6381](https://github.com/unisonweb/unison/pull/6381) | Parse ability annotations after implicit arrows | 2 | targeted |
| [#6382](https://github.com/unisonweb/unison/pull/6382) | Print elaborated definitions with explicit dictionary choices | 106 | full |
| [#6383](https://github.com/unisonweb/unison/pull/6383) | Report implicit resolution failures as located type errors | 66 | targeted |
| [#6384](https://github.com/unisonweb/unison/pull/6384) | Construct checked files only from verified implicit elaboration | 105 | targeted |
| [#6385](https://github.com/unisonweb/unison/pull/6385) | Retain every namespace alias when collecting given dictionaries | 33 | targeted |
| [#6386](https://github.com/unisonweb/unison/pull/6386) | Load ambient dictionaries with file checking dependencies | 23 | targeted |

## Classes and namespace marks

Check generated getters, atomic updates, aliases, undo and three-way merge of membership.

| PR | Change | Haskell lines | Transcripts |
| --- | --- | ---: | --- |
| [#6387](https://github.com/unisonweb/unison/pull/6387) | Add opt-in class declaration layout to the lexer | 24 | full |
| [#6388](https://github.com/unisonweb/unison/pull/6388) | Parse class records and generate verified implicit getters | 75 | targeted |
| [#6389](https://github.com/unisonweb/unison/pull/6389) | Preserve class provenance as namespace metadata | 41 | targeted |
| [#6390](https://github.com/unisonweb/unison/pull/6390) | Prepare namespace-aware implicit checking in CLI transactions | 22 | targeted |
| [#6391](https://github.com/unisonweb/unison/pull/6391) | Define summon as a derived identity with a qualified signature | 32 | targeted |
| [#6392](https://github.com/unisonweb/unison/pull/6392) | Add the mark.given namespace command | 68 | targeted |
| [#6393](https://github.com/unisonweb/unison/pull/6393) | Add idempotent unmark.given with namespace undo | 46 | targeted |
| [#6394](https://github.com/unisonweb/unison/pull/6394) | Derive namespace marks from exact checked-file definitions | 38 | targeted |
| [#6395](https://github.com/unisonweb/unison/pull/6395) | Apply declaration marks in the same history step as definitions | 6 | targeted |
| [#6396](https://github.com/unisonweb/unison/pull/6396) | List dictionary marks with aliases and disambiguating hashes | 39 | targeted |
| [#6397](https://github.com/unisonweb/unison/pull/6397) | Merge namespace membership relative to the common ancestor | 35 | targeted |
| [#6398](https://github.com/unisonweb/unison/pull/6398) | Preserve given and class membership during namespace merges | 40 | full |

## Printing and source identity

Compare formatting of parsed source with canonical rendering of checked code. Test name capture and class reconstruction.

| PR | Change | Haskell lines | Transcripts |
| --- | --- | ---: | --- |
| [#6399](https://github.com/unisonweb/unison/pull/6399) | Reconstruct class getter hashes using verified elaboration | 97 | targeted |
| [#6400](https://github.com/unisonweb/unison/pull/6400) | Recover class field names from qualified getter aliases | 45 | targeted |
| [#6401](https://github.com/unisonweb/unison/pull/6401) | Print class records with their qualified field types intact | 28 | targeted |
| [#6402](https://github.com/unisonweb/unison/pull/6402) | Print given declarations with explicit dictionary choices | 21 | targeted |
| [#6403](https://github.com/unisonweb/unison/pull/6403) | Render elaborated files with exact given and class provenance | 84 | targeted |
| [#6404](https://github.com/unisonweb/unison/pull/6404) | Collect class aliases in their exact namespace scopes | 21 | targeted |
| [#6405](https://github.com/unisonweb/unison/pull/6405) | Keep generated dictionaries out of source position queries | 6 | full |
| [#6406](https://github.com/unisonweb/unison/pull/6406) | Track source provenance by exact namespace name and reference | 50 | targeted |
| [#6407](https://github.com/unisonweb/unison/pull/6407) | Preserve dictionary inference intent when rewriting parsed bindings | 51 | targeted |
| [#6408](https://github.com/unisonweb/unison/pull/6408) | Preserve parsed class field names and declaration order | 44 | targeted |
| [#6409](https://github.com/unisonweb/unison/pull/6409) | Preserve dictionary intent when printing parsed source files | 81 | targeted |
| [#6410](https://github.com/unisonweb/unison/pull/6410) | Avoid reference capture in canonical dictionary printing | 52 | full |
| [#6411](https://github.com/unisonweb/unison/pull/6411) | Render complete checked files with pinned dictionaries and watches | 77 | targeted |

## Repair and merge

Follow a stored dictionary through dependent rechecking, upgrade, delete and merge. Ensure failures preserve user files.

| PR | Change | Haskell lines | Transcripts |
| --- | --- | ---: | --- |
| [#6412](https://github.com/unisonweb/unison/pull/6412) | Check implicit source against a complete namespace dictionary pool | 42 | targeted |
| [#6413](https://github.com/unisonweb/unison/pull/6413) | Keep generated class getters intact during source rewrites | 24 | targeted |
| [#6414](https://github.com/unisonweb/unison/pull/6414) | Allow merge rendering to preserve references and report failures | 83 | targeted |
| [#6415](https://github.com/unisonweb/unison/pull/6415) | Preserve each merge input’s dictionary and class membership | 54 | targeted |
| [#6416](https://github.com/unisonweb/unison/pull/6416) | Preserve implicit source intent during structured rewrites | 46 | full |
| [#6417](https://github.com/unisonweb/unison/pull/6417) | Pin dictionary choices while rechecking updated dependents | 61 | full |
| [#6418](https://github.com/unisonweb/unison/pull/6418) | Retain dictionary metadata in temporary refactoring branches | 21 | full |
| [#6419](https://github.com/unisonweb/unison/pull/6419) | Preserve dictionary choices in library upgrade source | 41 | full |
| [#6420](https://github.com/unisonweb/unison/pull/6420) | Preserve explicit dictionaries in delete repair files | 53 | full |
| [#6421](https://github.com/unisonweb/unison/pull/6421) | Preserve dictionary provenance through merge source and rechecking | 199 | full |

## UCM and editor integration

Check load, view, edit, source positions, row handling, formatting and consistent language-server analysis.

| PR | Change | Haskell lines | Transcripts |
| --- | --- | ---: | --- |
| [#6422](https://github.com/unisonweb/unison/pull/6422) | Allow definition printing to fail before writing source | 88 | full |
| [#6423](https://github.com/unisonweb/unison/pull/6423) | Print canonical checked definitions with class and given provenance | 50 | full |
| [#6424](https://github.com/unisonweb/unison/pull/6424) | Preserve checked dictionaries in view and edit commands | 58 | full |
| [#6425](https://github.com/unisonweb/unison/pull/6425) | Check loaded implicit source against the visible namespace | 52 | full |
| [#6426](https://github.com/unisonweb/unison/pull/6426) | Keep implicit record constraints determined during row handling | 12 | full |
| [#6427](https://github.com/unisonweb/unison/pull/6427) | Pin dictionaries when load pulls in affected dependents | 34 | full |
| [#6428](https://github.com/unisonweb/unison/pull/6428) | Use verified dictionary checking and canonical dependents in the LSP | 127 | full |
| [#6429](https://github.com/unisonweb/unison/pull/6429) | Preserve canonical dictionaries in editor edit requests | 21 | full |
| [#6430](https://github.com/unisonweb/unison/pull/6430) | Preserve implicit source declarations during formatting | 38 | full |

## Activation and compatibility

Check disabled-mode safety and opt-in behavior. Keep the final writer separate from the reader changes.

| PR | Change | Haskell lines | Transcripts |
| --- | --- | ---: | --- |
| [#6431](https://github.com/unisonweb/unison/pull/6431) | Propagate transcript failures from the CLI test helper | 0 | targeted |
| [#6432](https://github.com/unisonweb/unison/pull/6432) | Protect dependent repair files when dictionary syntax is disabled | 64 | targeted |
| [#6433](https://github.com/unisonweb/unison/pull/6433) | Protect view, edit and pulled-in source when dictionary syntax is disabled | 43 | targeted |
| [#6434](https://github.com/unisonweb/unison/pull/6434) | Carry the syntax mode across commands and transcript sessions | 49 | targeted |
| [#6435](https://github.com/unisonweb/unison/pull/6435) | Install summon only during an explicit builtin merge | 35 | targeted |
| [#6436](https://github.com/unisonweb/unison/pull/6436) | Detect changes in dictionary passing in namespace diffs | 16 | targeted |
| [#6437](https://github.com/unisonweb/unison/pull/6437) **draft** | Share the codebase opt-in between UCM and the language server | 78 | full |

## Compatibility follow-ups

The original 90 changes above end at the opt-in writer. Review these additional changes before enabling writes. Their deployment order differs from the order in which they were proposed.

| Change | Review focus |
| --- | --- |
| [UCM #6439](https://github.com/unisonweb/unison/pull/6439) | Advertise the ability to decode stored implicit arrows in both sync protocols. This eight-line change follows #6437 in ghstack. |
| [Share #182](https://github.com/unisonweb/share-api/pull/182) | Read and serve persistent type aliases from [#6243](https://github.com/unisonweb/unison/pull/6243). |
| [Share #183](https://github.com/unisonweb/share-api/pull/183) | Render explicit choices through aliases and track given and class markers in contribution diffs. |
| [Share #184](https://github.com/unisonweb/share-api/pull/184) | Classify stored component bytes and reject unsupported downloads before sending incompatible data. |

See the [mixed-version tests](review.md#protecting-older-clients) and [release order](README.md#release-order). The combined dependency is for testing. Repeat with release pins and deploy the server guard before any public writers.

## Compiler follow-ups

These are small dependent changes on top of [UCM #6439](https://github.com/unisonweb/unison/pull/6439). Include all seven before enabling writes. Each row counts additions plus deletions in production Haskell. Tests, transcripts and proof files are excluded.

| Change | Production lines | Review focus |
| --- | ---: | --- |
| [UCM #6440](https://github.com/unisonweb/unison/pull/6440) | 10 | Recognize pure dictionary results without dropping required effects. |
| [UCM #6441](https://github.com/unisonweb/unison/pull/6441) | 8 | Preserve unguarded recursion errors from the independent recheck. |
| [UCM #6442](https://github.com/unisonweb/unison/pull/6442) | 27 | Rank candidates with ambiguous prerequisites before deciding whether to fall back. |
| [UCM #6443](https://github.com/unisonweb/unison/pull/6443) | 18 | Skip unrelated type constructors. Keep variable-headed alternatives. |
| [UCM #6444](https://github.com/unisonweb/unison/pull/6444) | 87 | Bound comparisons, group equivalent heads and separate rigid variables from quantifiers. |
| [UCM #6445](https://github.com/unisonweb/unison/pull/6445) | 66 | Build one namespace index per file. Preserve local visibility at every site. |
| [UCM #6446](https://github.com/unisonweb/unison/pull/6446) | 2 | Print source names for unguarded cycles. |

The first six fixes each passed formatting, unit and CLI integration tests and both given transcripts. The seventh passed formatting, unit tests, 22 CLI integration tests, all 411 main transcripts, and the separate round-trip, native JIT, documentation and compiled-code checks. The [reference comparison and benchmark](checks.md) are reproducible on this stack.

## Reading the evidence

At publication, each of the original 90 prefixes passed formatting, unit and CLI integration checks. Forty ran the full transcript suite and fifty ran selected transcripts. The line column counts production Haskell additions plus deletions, excluding tests and documentation. The median was 46 and the largest change was 199. These results describe the submitted trees based on `6aebdecc3`. A rebase or code change needs fresh verification.
