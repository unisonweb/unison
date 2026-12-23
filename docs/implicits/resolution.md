# Resolution rules for implicit arguments

[Design and examples](README.md) · [PR map](stack.md) · [Implementation findings](review.md)

This is a proposed contract for the first release. **Must** marks a requirement. The [review report](review.md) describes the counterexamples that motivated these rules. The scope of this contract is a single source site in a fixed namespace snapshot. Different scopes can intentionally select different dictionaries.

## 1. Determine the goal

At an ordinary use of `D => T`, the checker records a goal for `D` and continues with `T`. It repeats this for leading implicit arrows in declaration order. At a definition checked against `D => T`, introduce a fresh dictionary parameter for the body. An explicit `give f` exposes the ordinary argument form of `f` at that expression only. Children retain their own modes.

Finish ordinary inference and name resolution first. Substitute solved variables from the final pass. If any inference variable in the goal remains unsolved, **reject the use** and request an annotation or an explicit argument. Generalizing that variable to justify search is forbidden. Universally quantified variables from the enclosing signature are rigid. For example, a `Nat` given cannot satisfy a goal for an arbitrary `a`.

## 2. Construct the candidate pool

- Use completed binding schemes and lexical visibility at the original source site, including forward references in a recursive block. Identify local binders by fresh identity. Ordinary same-spelled variables never acquire a given mark.
- Search from innermost scope outward. A generated implicit parameter is inside the surrounding source scope and outside deeper source bindings. Later parameters are nearer. Namespace candidates come last.
- A file-level given hides the matching namespace name. Keep other visible aliases before deduplicating by term reference. Constructors are ineligible. A missing type for a marked reference is an error. Never conclude uniqueness from a partially loaded pool.

## 3. Match a declaration

Read a candidate as quantified variables, ordered prerequisites and a conclusion. For example, `C a => D a => R a` offers `R a` if both `C a` and `D a` can be supplied.

1. Expand transparent aliases for matching while retaining source signatures. At the result of a dictionary application, an empty ability row denotes a pure result. Never discard a required ability.
2. Freshen quantified variables, including quantifiers between prerequisites. Structurally match the conclusion to the goal. Only candidate variables can be instantiated. Respect binding structure, repeated variables and rigid identities. Bound variables must not escape.
3. Every quantified variable used in a prerequisite must be determined by that match. Apply **one** substitution to every prerequisite. For `R Nat` the example requires both `C Nat` and `D Nat`. Search cannot independently choose `D Text`.
4. Resolve prerequisites in order at the original use site. An identical goal already on this search path rules out that path. Sibling paths are independent. A genuinely missing prerequisite makes that candidate unavailable.

## 4. Select a dictionary

Consider one scope at a time. Within it, compare the original conclusions before specialization to the goal. Candidate A is strictly more specific than B exactly when B can match A and A cannot match B. A concrete `C Nat` therefore wins over `C a` in the same scope. Prerequisite count and name order do not break ties.

| Situation | Required outcome |
| --- | --- |
| No applicable candidate in this scope | Try the next outer scope. Report the missing goal if none remain. |
| One maximal candidate with fully resolved prerequisites | Use its dictionary applied to those prerequisites. |
| Several maximal candidates | Report ambiguity with competing identities. Equivalent and incomparable heads both tie. |
| A prerequisite is ambiguous | Keep the candidate in contention unless another prerequisite is missing. If it is the sole maximal candidate, report its first ambiguous prerequisite. A strictly stronger candidate can still win. |
| Search exceeds a resource limit | Report inconclusive search. Do not select a winner from an incomplete search. |

The ambiguity rule is significant. Suppose an outer `Nat` is 1 and a local `Boolean => Nat` returns 2. With one Boolean given, the local candidate wins. With two Boolean givens, silently falling back would change the answer to 1. Reporting the Boolean conflict lets the caller choose explicitly. A missing Boolean remains an ordinary failed candidate.

The namespace index is shared across a file, while local candidates, ancestor paths and budgets belong to the use site. A goal with a named type constructor searches that bucket and the fallback bucket, which includes variable-headed applications. A goal without a named head only searches the fallback bucket. Compare candidates in stable identity order within each scope.

The limits are 50 recursive edges, 4,096 nodes per generated goal and 10,000 units of search work per root. Each candidate attempt and each comparison of two declared heads costs one unit. A comparison tests both directions of matching. Matching rigid heads are already known to be equivalent. The budget bounds search and ranking, excluding construction of the namespace index. Limits must fail closed.

## 5. Commit only verified choices

Insert arguments in slot order and abstract parameters outermost first. Preserve identities under binder renaming. Recheck all rewritten bindings against their declared or inferred signatures with ordinary arrows, then recompute dependency groups. Reject unguarded cycles and invalid rewrites before hashing. Keep qualified public signatures and the chosen references. A stored definition must retain its behavior across editing, reload, namespace mark changes and sync.
