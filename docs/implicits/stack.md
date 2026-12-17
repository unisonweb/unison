# Implicits PR map · Why does the answer stay 42?

[Design](README.md) · [Resolution rules](resolution.md) · [Review findings](review.md) · [PR index and test coverage](#reading-the-evidence)

Consider a program with one number marked as a `given`.

```unison
given first : Nat = 42

pick : Nat => Nat
pick = summon

answer : Nat
answer = pick

manual = give pick 7
> (answer, manual)
```

In an [opted-in test codebase](README.md#where-the-behavior-is-visible), the watch gives us `(42, 7)`. Imagine saving the definitions, running `unmark.given first` and sharing the result with a colleague. They clone the project into a fresh codebase. The saved `answer` still evaluates to **42**. Yet if they copy its two lines under a new name, the copy fails to typecheck. How does the saved definition remember which number to use?

That question takes us through [all 91 PRs](https://github.com/unisonweb/unison/pull/6439) that replace the [prototype](https://github.com/unisonweb/unison/pull/6238). We'll follow the program through the compiler, edit it, merge two versions of its namespace and finally send it to another machine. The example uses the proposed syntax throughout. The first 89 changes build and test the pieces with the public switch off. The last two are drafts.

1. [Which value should the compiler choose?](#resolution-and-representation)
2. [Where does the argument go?](#typechecking-and-scope)
3. [What gets saved for `answer`?](#surface-language-and-file-checking)
4. [What did we change by unmarking `first`?](#classes-and-namespace-marks)
5. [Why should Format and Edit print different programs?](#printing-and-source-identity)
6. [What happens when two branches disagree?](#repair-and-merge)
7. [Will the editor agree with UCM?](#ucm-and-editor-integration)
8. [Can another machine read the result?](#activation-and-compatibility)

## Resolution and representation

**1. Which value should the compiler choose?**

Before we can give `given` a special meaning, we owe something to anyone who already used that word in a name. [#6269](https://github.com/unisonweb/unison/pull/6269) separates the rules for reading stored namespace names from those for writing identifiers in source. A name that worked yesterday must still be readable after a keyword is added.

Read `Nat => Nat` as “supply a `Nat` and I'll return a `Nat`.” The missing argument is called a *dictionary*, even when it's just a number. Its required type is the *goal*. There are two requests in our program. Inside `pick`, `summon` should use the parameter of `pick`. At `answer`, the caller needs a value to pass as that parameter. Here the visible `given` is `first`. If we picked `first` inside the function too, even our manual call with 7 would return 42.

[#6270](https://github.com/unisonweb/unison/pull/6270) gives us that distinction. Look in the nearest scope first. Two bindings there can compete even if they print alike, while two names for one stored term count once. [#6271](https://github.com/unisonweb/unison/pull/6271) extends the rule to polymorphic candidates. For a type `Box` that holds a single value, a candidate for `Box a` can supply `Box Nat` by taking `a` to be `Nat`. The converse would let a particular number stand in for an arbitrary type promised by the caller.

Now suppose a local dictionary offers a number **if** we can supply a Boolean. Its type is `Boolean => Nat`. [#6272](https://github.com/unisonweb/unison/pull/6272) searches for that prerequisite at the call site. With no Boolean, we can try the outer `first`. Suppose the local dictionary returns 2 given either Boolean. Adding a second Boolean must not silently change the answer from 2 to 42. So the local candidate stays in contention. [#6273](https://github.com/unisonweb/unison/pull/6273) ranks the contenders by the types they originally offered. If the Boolean-dependent candidate wins, we report its unresolved choice to the caller. A more specific candidate in the same scope could still win outright. For example, a declaration offering `Box Nat` beats one offering `Box a` for any `a` when the goal is `Box Nat`.

There are two ways for this search to run away. We can try too many candidates, or a single prerequisite can double in size at every step. The resolver already counts candidate attempts and comparisons. [#6274](https://github.com/unisonweb/unison/pull/6274) bounds the size of a goal itself. Hitting a limit means we don't know the answer. Choosing the first match found so far would make the result depend on search order.

So far we've described the choice in isolation. How does the compiler know a call needs one? [#6275](https://github.com/unisonweb/unison/pull/6275) gives `=>` a distinct representation, hash and storage encoding. [#6276](https://github.com/unisonweb/unison/pull/6276) counts the parameter when working out how many arguments the function takes at runtime, while preserving the distinction from `->` in source. [#6285](https://github.com/unisonweb/unison/pull/6285) turns a stored signature back into the pieces search needs. For example, `Boolean => Nat` offers a `Nat` with a Boolean prerequisite. A result that requires `IO` cannot supply a pure number.

## Typechecking and scope

**2. Where does the argument go?**

Imagine the compiler had already rewritten our program. We'd expect the equivalent of three ordinary definitions.

```unison
pick d = d
answer = pick first
manual = pick 7
```

This gives us a way to catch mistakes in the rewrite before we even design the code that performs it. [#6286](https://github.com/unisonweb/unison/pull/6286) asks the ordinary typechecker to check the rewritten bodies against their signatures, treating dictionary parameters as ordinary arguments for this check. Both 42 and 7 would typecheck, of course. We still need the selection rules from chapter 1 to get the right value.

The checker needs to know both what's available and what's required. [#6287](https://github.com/unisonweb/unison/pull/6287) records eligibility in namespace metadata, so marking a number leaves its definition intact. [#6288](https://github.com/unisonweb/unison/pull/6288) puts inferred abilities after the last dictionary in a chain. [#6289](https://github.com/unisonweb/unison/pull/6289) lets the checker compare two qualified function types while refusing to silently turn a `Nat => Nat` into a `Nat -> Nat`. Changing how the function is called requires an actual change to the term.

**Finding the call.** Two expressions can share a source range. Two local variables can have the same spelling. [#6290](https://github.com/unisonweb/unison/pull/6290) gives an expression an identity independent of its location, and [#6291](https://github.com/unisonweb/unison/pull/6291) does the same for binders, retaining their familiar names for diagnostics. With these identities, [#6292](https://github.com/unisonweb/unison/pull/6292) can put an argument in the middle of an application. If `f` takes an ordinary argument, a dictionary and another ordinary argument, the rewrite of `f x y` must put the dictionary between `x` and `y`.

**Waiting for a type.** Why can't we simply write `bad = summon` and infer `Nat` because there's only one given? Adding a given could then change what type an unrelated expression gets. [#6293](https://github.com/unisonweb/unison/pull/6293) requires ordinary inference to determine the goal before search. [#6294](https://github.com/unisonweb/unison/pull/6294) lets the checker record a request while inference is still in progress. Each request names the expression and the argument slot to fill once the type is known.

**Remembering who was in scope.** [#6295](https://github.com/unisonweb/unison/pull/6295) captures the active given binders at each request. [#6296](https://github.com/unisonweb/unison/pull/6296) makes room for a generated parameter inside its surrounding scope, where a deeper local binding can still shadow it. [#6297](https://github.com/unisonweb/unison/pull/6297) introduces that parameter when checking a qualified definition. This is where the `d` in `pick d = d` comes from. [#6298](https://github.com/unisonweb/unison/pull/6298) puts the requests and parameters in argument order, sharing one index of the namespace across the file. Two calls may consult that index and still have different local answers.

**Handling forward references.** Move `first` below `answer` in the file. The dependency on `first` is invisible in the source text of `answer`, so the checker might encounter the request before it has checked `first`. [#6299](https://github.com/unisonweb/unison/pull/6299) records the final type of each given. [#6300](https://github.com/unisonweb/unison/pull/6300) remembers where the binding was visible before dependency analysis rearranged the work. [#6301](https://github.com/unisonweb/unison/pull/6301) joins those facts so a later definition can supply an earlier call without leaking into a sibling scope.

Now [#6302](https://github.com/unisonweb/unison/pull/6302) runs the independent check we began with. It recomputes which definitions depend on one another, since inserting an argument can even create a cycle. There's one more way the checker can change its mind. Resolving an overloaded name may send it back through a piece of source. [#6303](https://github.com/unisonweb/unison/pull/6303) keeps decisions only from the successful final pass. We have a checked rewrite for a program whose names have settled.

## Surface language and file checking

**3. What gets saved for `answer`?**

Look again at `manual = give pick 7`. We want to supply one argument ourselves. We still want search to work inside any subexpressions. [#6375](https://github.com/unisonweb/unison/pull/6375) attaches the `give` mark to the exact expression and the `given` mark to the exact binder. [#6376](https://github.com/unisonweb/unison/pull/6376) exposes an ordinary function at the marked use of `pick` so we can pass 7. [#6377](https://github.com/unisonweb/unison/pull/6377) parses `=>` behind an internal switch, and [#6378](https://github.com/unisonweb/unison/pull/6378) connects the two source keywords to those marks.

A name like `pick` may only become a particular reference after typechecking. [#6379](https://github.com/unisonweb/unison/pull/6379) lets name resolution replace that leaf while checking that the surrounding binders and expression order still match the plan. [#6380](https://github.com/unisonweb/unison/pull/6380) brings name resolution, argument insertion and independent checking together. A caller of this entry point gets verified definitions or an error.

We can now ask the compiler to show its work. [#6381](https://github.com/unisonweb/unison/pull/6381) allows a signature such as `C => {IO} Nat` to be read back with its ability intact. [#6382](https://github.com/unisonweb/unison/pull/6382) makes the choice visible when we ask UCM to show `answer`. In the simple case the call means `give pick first`. The printer makes every application and reference explicit, as we'll see in chapter 5. The source signature of `pick` keeps its `=>` so future callers still know they can ask for help.

What if the only given were `given loop : Nat = summon`? Choosing itself would turn an innocent-looking request into unguarded recursion. [#6383](https://github.com/unisonweb/unison/pull/6383) reports that cycle at the source, alongside ordinary diagnostics for missing, ambiguous or undetermined arguments. [#6384](https://github.com/unisonweb/unison/pull/6384) constructs the checked file and hashes the dependency groups only after verification succeeds. **When we save `answer`, its body includes a reference to `first`.** That explains how it remembers 42.

There's still a difference between checking everything in one file and loading `answer` tomorrow with `first` already in the codebase. [#6385](https://github.com/unisonweb/unison/pull/6385) keeps every visible name for a marked term until shadowing has been decided. Hiding one alias may leave another in scope. [#6386](https://github.com/unisonweb/unison/pull/6386) loads the marked terms' types with the file's other dependencies. If a type is missing, claiming the remaining candidate is unique would be a guess.

## Classes and namespace marks

**4. What did we change by unmarking `first`?**

A number is a convenient dictionary for an example. In practice we often want several related operations, each with a name. Put them in a record and let the compiler supply that record to each getter. Here's the smallest version.

```unison
structural class Box a = { value : a }
given box : Box Nat = Box.Box 37

result : Nat
result = Box.value
```

The generated getter has type `Box a => a`. The result type fixes `a` to `Nat`. The getter needs a `Box Nat`, so the same search that found `first` now finds `box`. The result is 37. [#6387](https://github.com/unisonweb/unison/pull/6387) teaches the opt-in lexer where a class declaration starts and ends. [#6388](https://github.com/unisonweb/unison/pull/6388) builds the record and checks its generated getters through the machinery we just saw. [#6389](https://github.com/unisonweb/unison/pull/6389) records that the type was declared as a class, which we'll need when someone asks to edit it.

[#6390](https://github.com/unisonweb/unison/pull/6390) gives UCM a way to load the marks and types together in a codebase transaction. [#6391](https://github.com/unisonweb/unison/pull/6391) explains why our first example works. `summon` has the identity function for a body. It's the signature `a => a` that prompts the compiler to pass a dictionary, and that signature gives it a different hash from ordinary identity.

Now we can run the experiment. [#6392](https://github.com/unisonweb/unison/pull/6392) lets us use `mark.given first` on an existing term. [#6393](https://github.com/unisonweb/unison/pull/6393) lets us undo the choice with `unmark.given first`. The mark belongs to the term reference in its parent namespace. Its aliases there share the change. The term, its value and the reference from `answer` survive. A fresh call has lost its only eligible candidate. Repeating the command changes nothing, and a real change can be undone.

The same rule has to hold when we add a file. [#6394](https://github.com/unisonweb/unison/pull/6394) ties each requested mark to the checked name **and** reference, so a skipped definition can't accidentally mark an older one. [#6395](https://github.com/unisonweb/unison/pull/6395) saves the marks and definitions in one history step. [#6396](https://github.com/unisonweb/unison/pull/6396) makes the result inspectable with `givens`, showing aliases and hashes. Library givens participate in search even though the listing focuses on the user's definitions.

Suppose Alice unmarks `first` while Bob renames it in the same namespace. Taking the union of their marks would undo Alice's work. [#6397](https://github.com/unisonweb/unison/pull/6397) compares each side to the common ancestor to see who changed membership. [#6398](https://github.com/unisonweb/unison/pull/6398) restores the resulting given and class marks after the merge rebuilds the namespace. The renamed term can survive with its mark removed.

## Printing and source identity

**5. Why should Format and Edit print different programs?**

| What the user asks for | What UCM writes | What the user is preserving |
| --- | --- | --- |
| Format the original source | `answer = pick` | An instruction to choose a dictionary here |
| Edit the saved definition | `answer = give ((give pick) (give first))` | The particular dependency the compiler already chose |

Read the second line from the inside out. We expose `pick` as an ordinary function and hand it `first`. The printer also marks the argument and the whole application explicitly so a reload preserves the choices at every level.

These forms agree in the original namespace. After Alice removes the mark, only the second one still describes the saved definition. The difference matters even more for a class, where one declaration stands for several stored definitions.

Start with the stored `Box` type. How can we tell which getter corresponds to the field called `value`? [#6399](https://github.com/unisonweb/unison/pull/6399) regenerates the getter through the same verified path and compares its hash. [#6400](https://github.com/unisonweb/unison/pull/6400) checks aliases and namespace segments so `BoxOther.value` can't pass for `Box.value`. [#6401](https://github.com/unisonweb/unison/pull/6401) can then print the class with its field types intact and tell the file printer which getters the declaration will recreate.

[#6402](https://github.com/unisonweb/unison/pull/6402) gives a marked binding the same explicit treatment as `answer`, retaining its `given` keyword. [#6403](https://github.com/unisonweb/unison/pull/6403) assembles a file without printing the generated getters twice. [#6404](https://github.com/unisonweb/unison/pull/6404) supplies the class names from the relevant namespaces. If we can't recover the fields reliably, the printer has to stop. Guessing would leave the user with a different declaration on the next load.

A source position is another way to ask what was written. Hover over `pick` in `answer = pick`. A generated argument used to share that position, so the editor could take you to `first`. [#6405](https://github.com/unisonweb/unison/pull/6405) keeps generated trees out of source queries while preserving error locations. [#6406](https://github.com/unisonweb/unison/pull/6406) also makes the printer check the exact name and reference before attaching a mark. A new definition that reuses the old name inherits no such promise.

Now return to Format. [#6407](https://github.com/unisonweb/unison/pull/6407) preserves the `give` and `given` marks the author actually wrote, including inside local scopes. [#6408](https://github.com/unisonweb/unison/pull/6408) keeps field names and their original order while parsing a class. [#6409](https://github.com/unisonweb/unison/pull/6409) uses those facts to reprint the parsed file, including watches. The formatter leaves our request for inference open.

For Edit, even printing `first` explicitly can go wrong if a local binder acquires the same name. [#6410](https://github.com/unisonweb/unison/pull/6410) chooses safe binder names and protects references from capture. [#6411](https://github.com/unisonweb/unison/pull/6411) completes the checked-file printer, keeping ordinary definitions, tests and watches in their respective roles. We now have two ways to produce source, and the next few changes have to pick the right one for each operation.

## Repair and merge

**6. What happens when two branches disagree?**

Imagine Bob adds a second `Nat` given instead of renaming `first`. A newly written `answer = pick` could now be ambiguous. If an unrelated update forces UCM to recheck the saved `answer`, should the update fail too?

[#6412](https://github.com/unisonweb/unison/pull/6412) gives fresh source the full namespace and reports any missing marked definition by name. But a repair file mixes fresh source with definitions UCM already knows. [#6413](https://github.com/unisonweb/unison/pull/6413) keeps generated getters out of term rewrites, since printing the class recreates them. [#6414](https://github.com/unisonweb/unison/pull/6414) lets the merge printer see exact references and report a failure before producing output. [#6415](https://github.com/unisonweb/unison/pull/6415) distinguishes the view from Alice's branch, the view from Bob's and the combined view. Each input keeps its own marks. Only the combined view uses the three-way result.

Which printer should UCM use for a repair? [#6416](https://github.com/unisonweb/unison/pull/6416) performs structured rewrites on the author's source, preserving the places where they asked for inference. [#6417](https://github.com/unisonweb/unison/pull/6417) takes the other path for checked dependents during an update. It writes out the chosen arguments and rechecks them without ambient search. Bob's new given doesn't get a vote on an old decision.

Sometimes a repair needs its own temporary branch. [#6418](https://github.com/unisonweb/unison/pull/6418) carries the surviving marks into that branch. [#6419](https://github.com/unisonweb/unison/pull/6419) follows the old-to-new library names during an upgrade so an explicit reference tracks the intended replacement. [#6420](https://github.com/unisonweb/unison/pull/6420) keeps the chosen arguments visible when a deletion leaves dependents to repair. In both cases a printing failure must be caught before creating a repair branch or overwriting a file.

[#6421](https://github.com/unisonweb/unison/pull/6421) puts the pieces together for a merge. UCM renders the inputs and the combined source with their respective marks, then checks the explicit applications. If the branches disagree about eligibility, the merge can change what a future call sees without asking the compiler to choose again for every saved call.

## UCM and editor integration

**7. Will the editor agree with UCM?**

Run `edit answer` after the merge. If UCM can't reconstruct a class or find a checked signature, the command should fail while our scratch file is still intact. [#6422](https://github.com/unisonweb/unison/pull/6422) lets the shared view and edit code wait for the entire rendering to succeed. [#6423](https://github.com/unisonweb/unison/pull/6423) supplies printers that recover class fields, preserve unique type identities and spell out the dictionary arguments. [#6424](https://github.com/unisonweb/unison/pull/6424) uses those printers for viewing, editing and extracting source, resolving relative names from the current namespace and absolute names from the project root.

Loading the file takes us in the other direction. [#6425](https://github.com/unisonweb/unison/pull/6425) sends enabled source through the complete namespace lookup and verified checker. [#6426](https://github.com/unisonweb/unison/pull/6426) handles a subtle difference between passing an ordinary record and asking for a record dictionary. Opening a closed dictionary requirement to extra fields would introduce an unknown row. Search would then be asked to finish inference, contrary to chapter 2. The dictionary stays closed, while ordinary function arguments keep their usual row behavior.

A load can also pull in dependents the user never typed. [#6427](https://github.com/unisonweb/unison/pull/6427) prints those with their choices fixed. [#6428](https://github.com/unisonweb/unison/pull/6428) gives the language server the same checking path against one namespace snapshot. If a generated dependent fails, the editor must show the problem instead of quietly checking a smaller file.

Finally, [#6429](https://github.com/unisonweb/unison/pull/6429) uses checked source for the editor's edit-definition request, and [#6430](https://github.com/unisonweb/unison/pull/6430) uses parsed source for formatting. The two rows of the table in chapter 5 are now observable in the editor. We still need UCM and the editor to agree on when any of this is enabled.

## Activation and compatibility

**8. Can another machine read the result?**

Before turning on the new path, we need to trust the tests of the old one. [#6431](https://github.com/unisonweb/unison/pull/6431) fixes a transcript helper that could turn a failed command into empty output. A test that ignored the output could pass even when the command failed.

With the setting off, `answer : Nat` looks harmless. Its body still calls a function with a dictionary parameter. [#6432](https://github.com/unisonweb/unison/pull/6432) checks the types and references inside stored definitions before writing repair files in ordinary syntax. [#6433](https://github.com/unisonweb/unison/pull/6433) extends the protection to view, edit and dependents pulled in by the CLI or editor. If the current mode can't express a choice faithfully, the user gets an explanation before a file changes.

[#6434](https://github.com/unisonweb/unison/pull/6434) carries the syntax setting through commands and transcript sessions. [#6435](https://github.com/unisonweb/unison/pull/6435) makes `builtins.merge` the explicit step that installs `summon` when enabled. [#6436](https://github.com/unisonweb/unison/pull/6436) makes a change from `Nat -> Nat` to `Nat => Nat` visible in a namespace diff even if the implementation is still the identity function. The difference is exactly what a caller needs to know.

**The last two PRs are drafts.** [#6437](https://github.com/unisonweb/unison/pull/6437) gives UCM and the language server a shared codebase setting, `experimental.implicits`, which defaults to false. Changing it invalidates stale results. An opted-in writer can now persist the new arrow encoding. That creates an obligation to every other client that might read those bytes.

[#6439](https://github.com/unisonweb/unison/pull/6439) lets both sync protocols advertise that a client can decode implicit arrows, even with source syntax disabled. The server needs that information before sending data to an older client. Turning off a parser option on the writer's machine can't protect a reader on someone else's.

**Back to 42.** In the [local Share experiment](review.md#ucm-aliases-and-share), we removed the mark, pushed the change and cloned again. The saved `answer` still returned 42. A fresh use of `pick` failed because it couldn't find a `Nat` given. The clone had preserved two independent facts. The body of `answer` says which term it uses. The namespace says which terms the next call can choose.

## Compatibility follow-ups

[UCM #6439](https://github.com/unisonweb/unison/pull/6439) follows the writer for review. Deploy compatible readers and the download guard before allowing writes. The Share PRs below cover three steps.

| Change | Review focus |
| --- | --- |
| [Share #182](https://github.com/unisonweb/share-api/pull/182) | Read and serve persistent type aliases from [#6243](https://github.com/unisonweb/unison/pull/6243). |
| [Share #183](https://github.com/unisonweb/share-api/pull/183) | Render explicit choices through aliases and track given and class markers in contribution diffs. |
| [Share #184](https://github.com/unisonweb/share-api/pull/184) | Classify stored component bytes and reject unsupported downloads before sending incompatible data. |

See the [mixed-version tests](review.md#protecting-older-clients) and [release order](README.md#release-order). The combined build in the experiment includes aliases and a schema guard that the standalone stack still needs. Repeat with release pins and deploy the server guard before any public writers.

## Review fixes

The six compiler fixes are part of the original PRs. The second column links back to the discussions that led to them.

| Review here | Earlier discussion | What to check |
| --- | --- | --- |
| [UCM #6272](https://github.com/unisonweb/unison/pull/6272) | [UCM #6442](https://github.com/unisonweb/unison/pull/6442), [UCM #6443](https://github.com/unisonweb/unison/pull/6443) | An ambiguous prerequisite keeps a candidate in contention. A missing one rules it out. Search the matching head and the fallback bucket. |
| [UCM #6273](https://github.com/unisonweb/unison/pull/6273) | [UCM #6442](https://github.com/unisonweb/unison/pull/6442), [UCM #6444](https://github.com/unisonweb/unison/pull/6444) | Rank viable candidates before reporting ambiguity. Bound comparisons, group ties and distinguish rigid names from quantifiers. |
| [UCM #6285](https://github.com/unisonweb/unison/pull/6285) | [UCM #6440](https://github.com/unisonweb/unison/pull/6440) | Recognize pure dictionary results without dropping required effects. |
| [UCM #6298](https://github.com/unisonweb/unison/pull/6298) | [UCM #6445](https://github.com/unisonweb/unison/pull/6445) | Share one namespace index per file and preserve local visibility at every site. |
| [UCM #6383](https://github.com/unisonweb/unison/pull/6383) | [UCM #6441](https://github.com/unisonweb/unison/pull/6441) | Preserve the ordinary diagnostic for unguarded recursion after dictionary insertion. |
| [UCM #6384](https://github.com/unisonweb/unison/pull/6384) | [UCM #6440](https://github.com/unisonweb/unison/pull/6440), [UCM #6441](https://github.com/unisonweb/unison/pull/6441), [UCM #6442](https://github.com/unisonweb/unison/pull/6442) | Check complete files with pure results, ambiguous fallback and direct or mutual cycles. |

[UCM #6446](https://github.com/unisonweb/unison/pull/6446) targets trunk independently. It prints source names in cycle errors for ordinary programs too. The stack does not depend on it.

## Reading the evidence

Every position built on trunk `6aebdecc3` passed formatting, unit tests, 22 CLI integration tests and a check of the migration proof. We reran the full transcript suite at [UCM #6384](https://github.com/unisonweb/unison/pull/6384), [UCM #6437](https://github.com/unisonweb/unison/pull/6437) and [UCM #6439](https://github.com/unisonweb/unison/pull/6439) and ran selected transcripts at the other 88 positions. The index below reports the committed proofs. The first three unchanged PRs retain their earlier full proofs. Each targeted proof lists the transcripts it covers.

The line column counts production Haskell additions and deletions, excluding tests, benchmarks and documentation. The median is 46 lines and the largest change is 199. See the [reference comparison and benchmark](checks.md) for additional checks. Revalidate after rebasing or changing code.

<details>
<summary>All 91 PRs in order, with production Haskell line counts and transcript coverage</summary>

| PR | Change | Haskell lines | Transcripts |
| --- | --- | ---: | --- |
| [#6269](https://github.com/unisonweb/unison/pull/6269) | Preserve reserved namespace names when parsing text | 53 | full |
| [#6270](https://github.com/unisonweb/unison/pull/6270) | Select lexical dictionaries by binding identity and scope | 56 | full |
| [#6271](https://github.com/unisonweb/unison/pull/6271) | Match polymorphic dictionaries without solving goal variables | 35 | full |
| [#6272](https://github.com/unisonweb/unison/pull/6272) | Resolve dictionary premises with bounded, context-sensitive search | 117 | targeted |
| [#6273](https://github.com/unisonweb/unison/pull/6273) | Prefer strictly more specific dictionary conclusions | 37 | targeted |
| [#6274](https://github.com/unisonweb/unison/pull/6274) | Bound the size of generated implicit goals | 15 | targeted |
| [#6275](https://github.com/unisonweb/unison/pull/6275) | Represent and store implicit function arrows | 93 | targeted |
| [#6276](https://github.com/unisonweb/unison/pull/6276) | Handle implicit parameters in function-type utilities | 14 | targeted |
| [#6285](https://github.com/unisonweb/unison/pull/6285) | Decompose qualified signatures into dictionary candidates | 22 | targeted |
| [#6286](https://github.com/unisonweb/unison/pull/6286) | Verify explicit dictionary bodies before accepting elaboration | 51 | targeted |
| [#6287](https://github.com/unisonweb/unison/pull/6287) | Track given membership in namespace metadata | 53 | targeted |
| [#6288](https://github.com/unisonweb/unison/pull/6288) | Keep effect rows outside implicit constraint contexts | 16 | targeted |
| [#6289](https://github.com/unisonweb/unison/pull/6289) | Check implicit arrows without erasing dictionary requirements | 45 | targeted |
| [#6290](https://github.com/unisonweb/unison/pull/6290) | Track expression identity separately from source location | 79 | targeted |
| [#6291](https://github.com/unisonweb/unison/pull/6291) | Identify lexical dictionary bindings without changing source diagnostics | 82 | targeted |
| [#6292](https://github.com/unisonweb/unison/pull/6292) | Insert dictionaries at identified expression sites | 65 | targeted |
| [#6293](https://github.com/unisonweb/unison/pull/6293) | Require determined goal types before dictionary search | 27 | targeted |
| [#6294](https://github.com/unisonweb/unison/pull/6294) | Record dictionary goals at precise checker application sites | 105 | targeted |
| [#6295](https://github.com/unisonweb/unison/pull/6295) | Capture lexical givens by their active binder identities | 45 | targeted |
| [#6296](https://github.com/unisonweb/unison/pull/6296) | Order generated dictionary parameters within source scopes | 28 | targeted |
| [#6297](https://github.com/unisonweb/unison/pull/6297) | Introduce dictionary parameters while checking qualified definitions | 92 | targeted |
| [#6298](https://github.com/unisonweb/unison/pull/6298) | Build complete dictionary plans independently of note order | 115 | targeted |
| [#6299](https://github.com/unisonweb/unison/pull/6299) | Record completed given schemes for deferred resolution | 18 | targeted |
| [#6300](https://github.com/unisonweb/unison/pull/6300) | Preserve source given scope across dependency grouping | 15 | targeted |
| [#6301](https://github.com/unisonweb/unison/pull/6301) | Resolve source givens from their completed binding schemes | 35 | targeted |
| [#6302](https://github.com/unisonweb/unison/pull/6302) | Accept dictionary elaboration only after core verification | 80 | targeted |
| [#6303](https://github.com/unisonweb/unison/pull/6303) | Keep elaboration decisions from the final name-resolution pass | 61 | targeted |
| [#6375](https://github.com/unisonweb/unison/pull/6375) | Keep given and explicit-dictionary source marks on individual nodes | 73 | targeted |
| [#6376](https://github.com/unisonweb/unison/pull/6376) | Check explicit dictionary passing at identified source sites | 56 | targeted |
| [#6377](https://github.com/unisonweb/unison/pull/6377) | Parse qualified types behind an internal syntax opt-in | 62 | targeted |
| [#6378](https://github.com/unisonweb/unison/pull/6378) | Parse given bindings and explicit dictionary expressions by source site | 60 | targeted |
| [#6379](https://github.com/unisonweb/unison/pull/6379) | Preserve prepared binder plans across name resolution | 29 | targeted |
| [#6380](https://github.com/unisonweb/unison/pull/6380) | Unify name resolution and verified dictionary elaboration | 112 | targeted |
| [#6381](https://github.com/unisonweb/unison/pull/6381) | Parse ability annotations after implicit arrows | 2 | targeted |
| [#6382](https://github.com/unisonweb/unison/pull/6382) | Print elaborated definitions with explicit dictionary choices | 106 | targeted |
| [#6383](https://github.com/unisonweb/unison/pull/6383) | Report implicit resolution failures as located type errors | 72 | targeted |
| [#6384](https://github.com/unisonweb/unison/pull/6384) | Construct checked files only from verified implicit elaboration | 105 | full |
| [#6385](https://github.com/unisonweb/unison/pull/6385) | Retain every namespace alias when collecting given dictionaries | 33 | targeted |
| [#6386](https://github.com/unisonweb/unison/pull/6386) | Load ambient dictionaries with file checking dependencies | 23 | targeted |
| [#6387](https://github.com/unisonweb/unison/pull/6387) | Add opt-in class declaration layout to the lexer | 24 | targeted |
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
| [#6398](https://github.com/unisonweb/unison/pull/6398) | Preserve given and class membership during namespace merges | 40 | targeted |
| [#6399](https://github.com/unisonweb/unison/pull/6399) | Reconstruct class getter hashes using verified elaboration | 97 | targeted |
| [#6400](https://github.com/unisonweb/unison/pull/6400) | Recover class field names from qualified getter aliases | 45 | targeted |
| [#6401](https://github.com/unisonweb/unison/pull/6401) | Print class records with their qualified field types intact | 28 | targeted |
| [#6402](https://github.com/unisonweb/unison/pull/6402) | Print given declarations with explicit dictionary choices | 21 | targeted |
| [#6403](https://github.com/unisonweb/unison/pull/6403) | Render elaborated files with exact given and class provenance | 84 | targeted |
| [#6404](https://github.com/unisonweb/unison/pull/6404) | Collect class aliases in their exact namespace scopes | 21 | targeted |
| [#6405](https://github.com/unisonweb/unison/pull/6405) | Keep generated dictionaries out of source position queries | 6 | targeted |
| [#6406](https://github.com/unisonweb/unison/pull/6406) | Track source provenance by exact namespace name and reference | 50 | targeted |
| [#6407](https://github.com/unisonweb/unison/pull/6407) | Preserve dictionary inference intent when rewriting parsed bindings | 51 | targeted |
| [#6408](https://github.com/unisonweb/unison/pull/6408) | Preserve parsed class field names and declaration order | 44 | targeted |
| [#6409](https://github.com/unisonweb/unison/pull/6409) | Preserve dictionary intent when printing parsed source files | 81 | targeted |
| [#6410](https://github.com/unisonweb/unison/pull/6410) | Avoid reference capture in canonical dictionary printing | 52 | targeted |
| [#6411](https://github.com/unisonweb/unison/pull/6411) | Render complete checked files with pinned dictionaries and watches | 77 | targeted |
| [#6412](https://github.com/unisonweb/unison/pull/6412) | Check implicit source against a complete namespace dictionary pool | 42 | targeted |
| [#6413](https://github.com/unisonweb/unison/pull/6413) | Keep generated class getters intact during source rewrites | 24 | targeted |
| [#6414](https://github.com/unisonweb/unison/pull/6414) | Allow merge rendering to preserve references and report failures | 83 | targeted |
| [#6415](https://github.com/unisonweb/unison/pull/6415) | Preserve each merge input’s dictionary and class membership | 54 | targeted |
| [#6416](https://github.com/unisonweb/unison/pull/6416) | Preserve implicit source intent during structured rewrites | 46 | targeted |
| [#6417](https://github.com/unisonweb/unison/pull/6417) | Pin dictionary choices while rechecking updated dependents | 61 | targeted |
| [#6418](https://github.com/unisonweb/unison/pull/6418) | Retain dictionary metadata in temporary refactoring branches | 21 | targeted |
| [#6419](https://github.com/unisonweb/unison/pull/6419) | Preserve dictionary choices in library upgrade source | 41 | targeted |
| [#6420](https://github.com/unisonweb/unison/pull/6420) | Preserve explicit dictionaries in delete repair files | 53 | targeted |
| [#6421](https://github.com/unisonweb/unison/pull/6421) | Preserve dictionary provenance through merge source and rechecking | 199 | targeted |
| [#6422](https://github.com/unisonweb/unison/pull/6422) | Allow definition printing to fail before writing source | 88 | targeted |
| [#6423](https://github.com/unisonweb/unison/pull/6423) | Print canonical checked definitions with class and given provenance | 50 | targeted |
| [#6424](https://github.com/unisonweb/unison/pull/6424) | Preserve checked dictionaries in view and edit commands | 58 | targeted |
| [#6425](https://github.com/unisonweb/unison/pull/6425) | Check loaded implicit source against the visible namespace | 52 | targeted |
| [#6426](https://github.com/unisonweb/unison/pull/6426) | Keep implicit record constraints determined during row handling | 12 | targeted |
| [#6427](https://github.com/unisonweb/unison/pull/6427) | Pin dictionaries when load pulls in affected dependents | 34 | targeted |
| [#6428](https://github.com/unisonweb/unison/pull/6428) | Use verified dictionary checking and canonical dependents in the LSP | 127 | targeted |
| [#6429](https://github.com/unisonweb/unison/pull/6429) | Preserve canonical dictionaries in editor edit requests | 21 | targeted |
| [#6430](https://github.com/unisonweb/unison/pull/6430) | Preserve implicit source declarations during formatting | 38 | targeted |
| [#6431](https://github.com/unisonweb/unison/pull/6431) | Propagate transcript failures from the CLI test helper | 0 | targeted |
| [#6432](https://github.com/unisonweb/unison/pull/6432) | Protect dependent repair files when dictionary syntax is disabled | 64 | targeted |
| [#6433](https://github.com/unisonweb/unison/pull/6433) | Protect view, edit and pulled-in source when dictionary syntax is disabled | 43 | targeted |
| [#6434](https://github.com/unisonweb/unison/pull/6434) | Carry the syntax mode across commands and transcript sessions | 49 | targeted |
| [#6435](https://github.com/unisonweb/unison/pull/6435) | Install summon only during an explicit builtin merge | 35 | targeted |
| [#6436](https://github.com/unisonweb/unison/pull/6436) | Detect changes in dictionary passing in namespace diffs | 16 | targeted |
| [#6437](https://github.com/unisonweb/unison/pull/6437) **draft** | Share the codebase opt-in between UCM and the language server | 75 | full |
| [#6439](https://github.com/unisonweb/unison/pull/6439) **draft** | Advertise implicit-arrow decoding support in both sync protocols | 8 | full |

</details>
