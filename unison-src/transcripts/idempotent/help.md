# Shows `help` output

``` ucm
> help

  add.run
  `add.run name` adds to the codebase the result of the most recent `run` command as `name`.

  alias.many (or copy)
  `alias.many <relative1> [relative2...] <namespace>` creates
  aliases `relative1`, `relative2`, ... in the namespace
  `namespace`.
  `alias.many foo.foo bar.bar .quux` creates aliases
  `.quux.foo.foo` and `.quux.bar.bar`.

  alias.term
  `alias.term foo bar` introduces `bar` with the same definition as `foo`.

  alias.type
  `alias.type Foo Bar` introduces `Bar` with the same definition as `Foo`.

  api
  `api` provides details about the API.

  auth.login
  Obtain an authentication session with Unison Share.
  `auth.login`authenticates ucm with Unison Share.

  back (or popd)
  `back`  undoes the last `switch` command.

  branch (or branch.create, create.branch)
  `branch foo`       forks the current project branch to a new
                     branch `foo`
  `branch /bar foo`  forks the branch `bar` of the current
                     project to a new branch `foo`

  branch.empty (or branch.create-empty, create.empty-branch)
  Create a new empty branch.

  branch.rename (or rename.branch)
  `branch.rename foo`  renames the current branch to `foo`

  branch.squash (or squash.branch)
  `branch.squash /foo /bar`  creates (or updates) the branch
                             `/bar` with a snapshot of the code
                             at branch `/foo` without any
                             history.

  branches (or list.branch, ls.branch, branch.list)
  `branches`      lists all branches in the current project
  `branches foo`  lists all branches in the project `foo`

  bundle
  `bundle main file`  Writes a self-contained executable,
                      `file`, that runs `!main`. It is the
                      program `compile` writes, with a copy of
                      unisonrt, the runtime that runs compiled
                      programs without a codebase, and needs
                      nothing else to run. The arguments it is
                      given are the program's.

  cancel
  `cancel`  cancels the in-progress merge, update, or upgrade.

  clear
  `clear`  Clears the screen.

  clone
  `clone @unison/json/topic json/my-topic`  creates
                                            `json/my-topic` from
                                            the remote branch
                                            `@unison/json/topic`
  `clone @unison/base base/`                creates `base/main`
                                            from the remote
                                            branch
                                            `@unison/base/main`
  `clone @unison/base /main2`               creates the branch
                                            `main2` in the
                                            current project from
                                            the remote branch
                                            `@unison/base/main`
  `clone /main /main2`                      creates the branch
                                            `main2` in the
                                            current project from
                                            the remote branch
                                            `main` of the
                                            current project's
                                            associated remote
                                            (see
                                            `help-topics remotes`)
  `clone /main my-fork/`                    creates
                                            `my-fork/main` from
                                            the branch `main` of
                                            the current
                                            project's associated
                                            remote (see
                                            `help-topics remotes`)

  compile (or compile.output)
  `compile main file`  Outputs a stand alone file that can be
                       directly loaded and executed by unison.
                       Said execution will have the effect of
                       running `!main`.

  config.get
  Gets the value of the provided configuration key. E.g.

  `config.get author.name`

  Configuration options include: author.name

  config.set
  The `config.set` command sets the configuration key to the
  provided value. E.g.

  `config.set author.name "Author Name"`

  Configuration options include: author.name

  create.author
  `create.author alicecoder "Alice McGee"` creates `alicecoder`
  values in `metadata.authors` and `metadata.copyrightHolders.`

  debug.clear-cache
  Clear the watch expression cache

  debug.doc-to-markdown
  `debug.doc-to-markdown term.doc`  Render a doc to markdown.

  debug.doctor
  Analyze your codebase for errors and inconsistencies.

  debug.dump-namespace
  Dump the namespace to a text file

  debug.dump-namespace-simple
  Dump the namespace to a text file

  debug.file
  View details about the most recent successfully typechecked file.

  debug.find.global
  `find`                           lists all definitions in the
                                   current namespace.
  `find foo`                       lists all definitions with a
                                   name similar to 'foo' in the
                                   current namespace (excluding
                                   those under 'lib').
  `find foo bar`                   lists all definitions with a
                                   name similar to 'foo' or
                                   'bar' in the current
                                   namespace (excluding those
                                   under 'lib').
  `find-in namespace`              lists all definitions in the
                                   specified subnamespace.
  `find-in namespace foo bar`      lists all definitions with a
                                   name similar to 'foo' or
                                   'bar' in the specified
                                   subnamespace.
  find.all foo                     lists all definitions with a
                                   name similar to 'foo' in the
                                   current namespace (including
                                   one level of 'lib').
  `find-in.all namespace`          lists all definitions in the
                                   specified subnamespace
                                   (including one level of its
                                   'lib').
  `find-in.all namespace foo bar`  lists all definitions with a
                                   name similar to 'foo' or
                                   'bar' in the specified
                                   subnamespace (including one
                                   level of its 'lib').
  debug.find.global foo            Iteratively searches all
                                   projects and branches and
                                   lists all definitions with a
                                   name similar to 'foo'. Note
                                   that this is a very slow
                                   operation.
  `find :given`                    lists every term in the
                                   current namespace tagged as a
                                   given (see also `givens`).

  debug.names.global
  Iteratively search names or hashes across all projects and branches.
  `debug.names.global foo` List all known names for `foo`.
  `debug.names.global foo #bar` List all known names for the
  name `foo` and for the hash `#bar`.
  `debug.names.global` without arguments invokes a search to
  select names/hashes to list, which requires that `fzf` can be
  found within your PATH.

  debug.numberedArgs
  Dump the contents of the numbered args state.

  delete (or rm)
  `delete foo` removes the term or type name `foo` from the namespace.                
  `delete foo bar` removes the term or type name `foo` and `bar` from the namespace.  

  delete.branch (or branch.delete, rm.branch)
  `delete.branch foo/bar`  deletes the branch `bar` in the
                           project `foo`
  `delete.branch /bar`     deletes the branch `bar` in the
                           current project

  delete.force (or rm.force)
  `delete.force foo` removes the term or type name `foo` from the namespace.                
  `delete.force foo bar` removes the term or type name `foo` and `bar` from the namespace.  

  delete.namespace (or rm.namespace)
  `delete.namespace <foo>` deletes the namespace `foo`

  delete.namespace.force (or rm.namespace.force)
  `delete.namespace.force <foo>` deletes the namespace `foo`,deletion will proceed even if other code depends on definitions in foo.

  delete.project (or project.delete, rm.project)
  `delete.project foo`  deletes the local project `foo`

  delete.term (or rm.term)
  `delete.term foo` removes the term name `foo` from the namespace.                
  `delete.term foo bar` removes the term name `foo` and `bar` from the namespace.  

  delete.term.force (or rm.term.force)
  `delete.term.force foo` removes the term name `foo` from the namespace.                
  `delete.term.force foo bar` removes the term name `foo` and `bar` from the namespace.  

  delete.type (or rm.type)
  `delete.type foo` removes the type name `foo` from the namespace.                
  `delete.type foo bar` removes the type name `foo` and `bar` from the namespace.  

  delete.type.force (or rm.type.force)
  `delete.type.force foo` removes the type name `foo` from the namespace.                
  `delete.type.force foo bar` removes the type name `foo` and `bar` from the namespace.  

  dependencies
  List the dependencies of the specified definition.

  dependents
  List the named dependents of the specified definition: the definitions that use it directly, not the ones that use those.

  deprecated.cd (or deprecated.namespace)
  Moves your perspective to a different namespace. Deprecated for now because too many important things depend on your perspective selection.

  `deprecated.cd foo.bar`   descends into foo.bar from the
                            current namespace.
  `deprecated.cd .cat.dog`  sets the current namespace to the
                            absolute namespace .cat.dog.
  `deprecated.cd ..`        moves to the parent of the current
                            namespace. E.g. moves from
                            '.cat.dog' to '.cat'
  `deprecated.cd`           invokes a search to select which
                            namespace to move to, which requires
                            that `fzf` can be found within your
                            PATH.

  deprecated.root-reflog
  `deprecated.root-reflog` lists the changes that have affected the root namespace. This has been deprecated in favor of `reflog` which shows the reflog for the current project.

  diff.branch (or branch.diff)
  `diff.branch one two` shows a diff between branches `one` and
                        `two`

  diff.namespace
  `diff.namespace before after` shows how the namespace `after`
                                differs from the namespace
                                `before`
  `diff.namespace before`       shows how the current namespace
                                differs from the namespace
                                `before`

  diff.update (or update.diff)
  Shows a preview of what changes would be made if `update` were
  run. This is a read-only operation that doesn't modify the
  codebase.

  display (or render)
  `display foo` prints a rendered version of the term `foo`.
  `display` without arguments invokes a search to select a definition to display, which requires that `fzf` can be found within your PATH.

  display.to
  `display.to <filename> foo` prints a rendered version of the
  term `foo` to the given file.

  docs
  `docs foo` shows the type signature of the term `foo` (or the heading of the type `foo`), then its documentation.
  `docs` without arguments invokes a search to select which definition to view documentation for, which requires that `fzf` can be found within your PATH.

  docs.to-html
  `docs.to-html .path.to.ns doc-dir`                   Render
                                                       all docs
                                                       contained
                                                       within
                                                       the
                                                       namespace
                                                       `.path.to.ns`,
                                                       no matter
                                                       how deep,
                                                       to html
                                                       files in
                                                       `doc-dir`
                                                       in the
                                                       directory
                                                       UCM was
                                                       run from.
  `docs.to-html project0/branch0:a.path /tmp/doc-dir`  Renders
                                                       all docs
                                                       anywhere
                                                       in the
                                                       namespace
                                                       `a.path`
                                                       from
                                                       `branch0`
                                                       of
                                                       `project0`
                                                       to html
                                                       in
                                                       `/tmp/doc-dir`.

  edit
  `edit foo` prepends the definition of `foo` to the top of the most recently saved file.
  `edit` without arguments invokes a search to select a definition for editing, which requires that `fzf` can be found within your PATH.

  See also `edit.to` to send the definitions to a file of your
  choice.

  edit.dependents
  Like `edit`, but also includes all transitive dependents in the current project.

  edit.dependents.to
  Like `edit.dependents`, but sends the definitions to the given file, creating it if it doesn't exist.

  edit.namespace
  `edit.namespace` loads all terms and types contained within the namespace you select into your scratch file. This includes definitions in namespaces, but excludes libraries (requires fzf).
  `edit.namespace .` loads all terms and types contained within the current namespace into your scratch file. This includes definitions in namespaces, but excludes libraries.
  `edit.namespace ns1 ns2 ...` loads the terms and types contained within the provided namespaces.

  edit.namespace.to
  Like `edit.namespace`, but sends the definitions to the given file, creating it if it doesn't exist.

  edit.new
  Like `edit`, but adds a new fold line below the definitions.

  edit.new.to
  Like `edit.new`, but sends the definitions to the given file, creating it if it doesn't exist.

  edit.to
  `edit.to <filename> foo` is like `edit foo` but prepends the
  definition of `foo` to the given file, creating it if it
  doesn't exist.

  find
  `find`                           lists all definitions in the
                                   current namespace.
  `find foo`                       lists all definitions with a
                                   name similar to 'foo' in the
                                   current namespace (excluding
                                   those under 'lib').
  `find foo bar`                   lists all definitions with a
                                   name similar to 'foo' or
                                   'bar' in the current
                                   namespace (excluding those
                                   under 'lib').
  `find-in namespace`              lists all definitions in the
                                   specified subnamespace.
  `find-in namespace foo bar`      lists all definitions with a
                                   name similar to 'foo' or
                                   'bar' in the specified
                                   subnamespace.
  find.all foo                     lists all definitions with a
                                   name similar to 'foo' in the
                                   current namespace (including
                                   one level of 'lib').
  `find-in.all namespace`          lists all definitions in the
                                   specified subnamespace
                                   (including one level of its
                                   'lib').
  `find-in.all namespace foo bar`  lists all definitions with a
                                   name similar to 'foo' or
                                   'bar' in the specified
                                   subnamespace (including one
                                   level of its 'lib').
  debug.find.global foo            Iteratively searches all
                                   projects and branches and
                                   lists all definitions with a
                                   name similar to 'foo'. Note
                                   that this is a very slow
                                   operation.
  `find :given`                    lists every term in the
                                   current namespace tagged as a
                                   given (see also `givens`).

  find-in
  `find`                           lists all definitions in the
                                   current namespace.
  `find foo`                       lists all definitions with a
                                   name similar to 'foo' in the
                                   current namespace (excluding
                                   those under 'lib').
  `find foo bar`                   lists all definitions with a
                                   name similar to 'foo' or
                                   'bar' in the current
                                   namespace (excluding those
                                   under 'lib').
  `find-in namespace`              lists all definitions in the
                                   specified subnamespace.
  `find-in namespace foo bar`      lists all definitions with a
                                   name similar to 'foo' or
                                   'bar' in the specified
                                   subnamespace.
  find.all foo                     lists all definitions with a
                                   name similar to 'foo' in the
                                   current namespace (including
                                   one level of 'lib').
  `find-in.all namespace`          lists all definitions in the
                                   specified subnamespace
                                   (including one level of its
                                   'lib').
  `find-in.all namespace foo bar`  lists all definitions with a
                                   name similar to 'foo' or
                                   'bar' in the specified
                                   subnamespace (including one
                                   level of its 'lib').
  debug.find.global foo            Iteratively searches all
                                   projects and branches and
                                   lists all definitions with a
                                   name similar to 'foo'. Note
                                   that this is a very slow
                                   operation.
  `find :given`                    lists every term in the
                                   current namespace tagged as a
                                   given (see also `givens`).

  find-in.all
  `find`                           lists all definitions in the
                                   current namespace.
  `find foo`                       lists all definitions with a
                                   name similar to 'foo' in the
                                   current namespace (excluding
                                   those under 'lib').
  `find foo bar`                   lists all definitions with a
                                   name similar to 'foo' or
                                   'bar' in the current
                                   namespace (excluding those
                                   under 'lib').
  `find-in namespace`              lists all definitions in the
                                   specified subnamespace.
  `find-in namespace foo bar`      lists all definitions with a
                                   name similar to 'foo' or
                                   'bar' in the specified
                                   subnamespace.
  find.all foo                     lists all definitions with a
                                   name similar to 'foo' in the
                                   current namespace (including
                                   one level of 'lib').
  `find-in.all namespace`          lists all definitions in the
                                   specified subnamespace
                                   (including one level of its
                                   'lib').
  `find-in.all namespace foo bar`  lists all definitions with a
                                   name similar to 'foo' or
                                   'bar' in the specified
                                   subnamespace (including one
                                   level of its 'lib').
  debug.find.global foo            Iteratively searches all
                                   projects and branches and
                                   lists all definitions with a
                                   name similar to 'foo'. Note
                                   that this is a very slow
                                   operation.
  `find :given`                    lists every term in the
                                   current namespace tagged as a
                                   given (see also `givens`).

  find.all
  `find`                           lists all definitions in the
                                   current namespace.
  `find foo`                       lists all definitions with a
                                   name similar to 'foo' in the
                                   current namespace (excluding
                                   those under 'lib').
  `find foo bar`                   lists all definitions with a
                                   name similar to 'foo' or
                                   'bar' in the current
                                   namespace (excluding those
                                   under 'lib').
  `find-in namespace`              lists all definitions in the
                                   specified subnamespace.
  `find-in namespace foo bar`      lists all definitions with a
                                   name similar to 'foo' or
                                   'bar' in the specified
                                   subnamespace.
  find.all foo                     lists all definitions with a
                                   name similar to 'foo' in the
                                   current namespace (including
                                   one level of 'lib').
  `find-in.all namespace`          lists all definitions in the
                                   specified subnamespace
                                   (including one level of its
                                   'lib').
  `find-in.all namespace foo bar`  lists all definitions with a
                                   name similar to 'foo' or
                                   'bar' in the specified
                                   subnamespace (including one
                                   level of its 'lib').
  debug.find.global foo            Iteratively searches all
                                   projects and branches and
                                   lists all definitions with a
                                   name similar to 'foo'. Note
                                   that this is a very slow
                                   operation.
  `find :given`                    lists every term in the
                                   current namespace tagged as a
                                   given (see also `givens`).

  find.all.verbose
  `find.all.verbose` searches for definitions like `find.all`, but includes hashes and aliases in the results.

  find.verbose
  `find.verbose` searches for definitions like `find`, but includes hashes and aliases in the results.

  fork (or copy.namespace)
  `fork src dest`                                      creates
                                                       the
                                                       namespace
                                                       `dest` as
                                                       a copy of
                                                       `src`.
  `fork project0/branch0:a.path project1/branch1:foo`  creates
                                                       the
                                                       namespace
                                                       `foo` in
                                                       `branch1`
                                                       of
                                                       `project1`
                                                       as a copy
                                                       of
                                                       `a.path`
                                                       in
                                                       `project0/branch0`.
  `fork srcproject/srcbranch dest`                     creates
                                                       the
                                                       namespace
                                                       `dest` as
                                                       a copy of
                                                       the
                                                       branch
                                                       `srcbranch`
                                                       of
                                                       `srcproject`.

  givens
  `givens` lists every definition in the current namespace that
  has been marked as a given.

  help (or ?)
  `help` shows general help and `help <cmd>` shows help for one command.

  help-topics (or help-topic)
  `help-topics` lists all topics and `help-topics <topic>` shows an explanation of that topic.

  history
  `history`                     Shows the history of the current
                                path.
  `history .foo`                Shows history of the path .foo.
  `history #9dndk3kbsk13nbpeu`  Shows the history of the
                                namespace with the given hash.
                                The full hash must be provided.

  history.comment (or comment, comment.history)
  `history.comment`                           Creates a comment
                                              after the head of
                                              the current
                                              branch.
  `history.comment /main:`                    Creates a comment
                                              after the head of
                                              the `main` branch.
  `history.comment #abcdefg`                  Creates a comment
                                              in the history
                                              after #abcdefg
  `history.comment /main: "Comment message"`  Creates a comment
                                              with the content
                                              'Comment message'
                                              after the head of
                                              the `main` branch.

  io.test (or test.io)
  `io.test mytest`  Runs `!mytest`, where `mytest` is a delayed
                    test that can use the `IO` and `Exception`
                    abilities.

  io.test.all (or test.io.all)
  `io.test.all`  runs unit tests for the current branch that use
                 IO

  ir
  `ir foo` shows the intermediate code (ANF) the runtime makes
  of `foo`, before optimization: a definition for each term of
  `foo`'s cycle and for each lambda lifted out of them.
  `ir.optimized foo` shows it after optimization.

  ir.optimized
  `ir.optimized foo` shows the intermediate code (ANF) the
  runtime makes of `foo`, after optimization: a definition for
  each term of `foo`'s cycle and for each lambda lifted out of
  them. `ir foo` shows it before optimization.

  lib.install (or install.lib, install)
  The `lib.install` command installs a dependency into the `lib`
  namespace.

  `lib.install @unison/base/releases/latest`  installs the
                                              latest release of
                                              `@unison/base`
  `lib.install @unison/base/releases/3.0.0`   installs version
                                              3.0.0 of
                                              `@unison/base`
  `lib.install @unison/base/topic`            installs the
                                              `topic` branch of
                                              `@unison/base`

  lib.install.local (or install.lib.local)
  The `lib.install.local` command installs a local project
  branch into the `lib` namespace of the current branch.

  `lib.install.local myproject`                            installs
                                                           the
                                                           `main`
                                                           branch
                                                           of
                                                           `myproject`
                                                           in
                                                           your
                                                           codebase
                                                           into
                                                           the
                                                           current
                                                           branch's
                                                           lib
                                                           directory
                                                           at
                                                           `lib.myproject`
  `lib.install.local myproject/feature`                    installs
                                                           the
                                                           `feature`
                                                           branch
                                                           of
                                                           `myproject`
                                                           in
                                                           your
                                                           codebase
                                                           into
                                                           the
                                                           current
                                                           branch's
                                                           lib
                                                           directory
                                                           at
                                                           `lib.myproject`
  `lib.install.local myproject/development myproject_dev`  installs
                                                           the
                                                           `development`
                                                           branch
                                                           of
                                                           `myproject`
                                                           in
                                                           your
                                                           codebase
                                                           into
                                                           the
                                                           current
                                                           branch's
                                                           lib
                                                           directory
                                                           at
                                                           `lib.myproject_dev`

  lib.upgrade (or upgrade.lib, upgrade)
  `upgrade old new [old2 new2...]` upgrades library dependency
  `lib.old` to `lib.new` (and `lib.old2` to `lib.new2`...).

  list (or ls, dir)
  `list`       lists definitions and namespaces in the current
               namespace.
  `list foo`   lists the 'foo' namespace.
  `list .foo`  lists the '.foo' namespace.

  list-fuzzy (or lsf)
  `list-fuzzy`  lists definitions and namespaces in a namespace
                you select (requires fzf).
  If you pass arguments to `list-fuzzy` it will behave the same
  as as `list`

  load
  `load`                 parses, typechecks, and evaluates the
                         most recent scratch file.
  `load <scratch file>`  parses, typechecks, and evaluates the
                         given scratch file.

  mark.given
  `mark.given foo` marks `foo` as a given so it participates in
  implicit resolution. The term hash of `foo` is unchanged; only
  the namespace hash changes.

  merge
  `merge /branch` merges `branch` into the current branch

  move (or mv)
  `move foo bar` renames the term, type, and namespace foo to bar.

  move.namespace (or rename.namespace, mv.namespace)
  `move.namespace foo bar` renames the path `foo` to `bar`.

  move.term (or rename.term, mv.term)
  `move.term foo bar` renames `foo` to `bar`.

  move.type (or rename.type, mv.type)
  `move.type foo bar` renames `foo` to `bar`.

  moveTo
  `moveTo foo.bar dest` moves `foo.bar` into the namespace
  `dest`, producing `dest.bar`.

  `moveTo foo bar baz dest` moves `foo`, `bar`, and `baz` into
  the namespace `dest`.

  If multiple sources have the same final name segment,
  non-conflicting items are moved and a message explains the
  conflict.

  The final segment of each source is preserved in the
  destination.

  names
  Search names or hashes in the current branch.
  `names foo` List all known names for `foo`.
  `names foo #bar` List all known names for the name `foo` and
  for the hash `#bar`.
  `names` without arguments invokes a search to select
  names/hashes to list, which requires that `fzf` can be found
  within your PATH.

  project.create (or create.project)
  `project.create`      creates a project with a random name
  `project.create foo`  creates a project named `foo`

  project.reflog (or reflog.project)
  `project.reflog` lists all the changes that have affected any branches in the current project.
  `project.reflog myproject` lists all the changes that have affected any branches in myproject.

  project.rename (or rename.project)
  `project.rename foo`  renames the current project to `foo`

  projects (or list.project, ls.project, project.list)
  List projects.

  pull
  The `pull` command merges a remote namespace into a local
  branch

  `pull @unison/base/main`                merges the branch
                                          `main` of the Unison
                                          Share hosted project
                                          `@unison/base` into
                                          the current branch
  `pull @unison/base/main my-base/topic`  merges the branch
                                          `main` of the Unison
                                          Share hosted project
                                          `@unison/base` into
                                          the branch `topic` of
                                          the local `my-base`
                                          project

  where `remote` is a project or project branch, such as:
    Project (defaults to the /main branch) `@unison/base`
    Project Branch                         `@unison/base/feature`
    Contributor Branch                     `@unison/base/@johnsmith/feature`
    Project Release                        `@unison/base/releases/1.0.0`

  pull.without-history
  The `pull.without-history` command merges a remote namespace
  into a local branch without including the remote's history.
  This usually results in smaller codebase sizes.

  `pull.without-history @unison/base/main`                merges
                                                          the
                                                          branch
                                                          `main`
                                                          of the
                                                          Unison
                                                          Share
                                                          hosted
                                                          project
                                                          `@unison/base`
                                                          into
                                                          the
                                                          current
                                                          branch
  `pull.without-history @unison/base/main my-base/topic`  merges
                                                          the
                                                          branch
                                                          `main`
                                                          of the
                                                          Unison
                                                          Share
                                                          hosted
                                                          project
                                                          `@unison/base`
                                                          into
                                                          the
                                                          branch
                                                          `topic`
                                                          of the
                                                          local
                                                          `my-base`
                                                          project

  where `remote` is a project or project branch, such as:
    Project (defaults to the /main branch) `@unison/base`
    Project Branch                         `@unison/base/feature`
    Contributor Branch                     `@unison/base/@johnsmith/feature`
    Project Release                        `@unison/base/releases/1.0.0`

  push
  The `push` command merges a local project or namespace into a
  remote project or namespace.

  `push <remote> <local>`  publishes the contents of a local
                           namespace or branch into a remote
                           namespace or branch.
  `push <remote>`          publishes the current namespace or
                           branch into a remote namespace or
                           branch
  `push`                   publishes the current namespace or
                           branch. Remote mappings for
                           namespaces are configured in your
                           `.unisonConfig` at the key
                           `RemoteMappings.<namespace>` where
                           `<namespace>` is the current
                           namespace. Remote mappings for
                           branches default to the branch that
                           you cloned from or pushed to
                           initially. Otherwise, it is pushed to
                           @<user handle>/<local project name>

  where `remote` is a project or project branch, such as:
    Project (defaults to the /main branch) `@unison/base`
    Project Branch                         `@unison/base/feature`
    Contributor Branch                     `@unison/base/@johnsmith/feature`

  push.create
  The `push.create` command pushes a local namespace to an empty
  remote namespace.

  `push.create remote local`  pushes the contents of the local
                              namespace `local` into the empty
                              remote namespace `remote`.
  `push.create remote`        publishes the current namespace
                              into the empty remote namespace
                              `remote`
  `push.create`               publishes the current namespace
                              into the remote namespace
                              configured in your `.unisonConfig`
                              at the key
                              `RemoteMappings.<namespace>` where
                              `<namespace>` is the current
                              namespace, then publishes the
                              current namespace to that
                              location.

  where `remote` is a project or project branch, such as:
    Project (defaults to the /main branch) `@unison/base`
    Project Branch                         `@unison/base/feature`
    Contributor Branch                     `@unison/base/@johnsmith/feature`

  quit (or exit, :q)
  Exits the Unison command line interface.

  redo
  `redo` restores what `undo` reverted, until the next change to the branch.

  reflog (or reflog.branch, branch.reflog)
  `reflog` lists all the changes that have affected the current branch.
  `reflog /mybranch` lists all the changes that have affected /mybranch.

  reflog.global
  `reflog.global` lists all recent changes across all projects and branches.

  release.draft (or draft.release)
  Draft a release.

  rename
  `rename foo.bar.baz Qux` changes the name `baz` to `Qux`,
  producing `foo.bar.Qux`.

  This only changes the final segment of the name. To move a
  definition to a different namespace, use `moveTo`.

  Works on terms, types, and namespaces.

  reset
  `reset #pvfd222s8n`         reset the current namespace to the
                              hash `#pvfd222s8n`
  `reset foo`                 reset the current namespace to the
                              state of the `foo` namespace.
  `reset #pvfd222s8n /topic`  reset the branch `topic` of the
                              current project to the causal
                              `#pvfd222s8n`.

  If you make a mistake using reset, consult the `reflog`
  command and use another `reset` command to return to a
  previous state.

  rewrite (or sfind.replace)
  `rewrite <rewrites> [<target>]` applies the rewrites to the
  definitions in the target that match them: a file is rewritten
  in place, and for the branch the rewritten definitions go to a
  new file for you to review.

  The `<rewrites>` argument says which `@rewrite` blocks (or
  functions that immediately return one) to use. It is one of:

    foo.u:r1,r2 the rewrites `r1` and `r2` in the file `foo.u`.
    foo.u       the rewrite in `foo.u`, which must be its only definition.
    :r1,r2      the rewrites `r1` and `r2` in the latest typechecked file, or else in the branch.

  The target says what to rewrite:

    (none)           the current branch (excluding `lib`).
    foo.u            the definitions in the file `foo.u`.
    path.to.mymodule the definitions in that namespace of the current branch.

  For a file target, the file itself is rewritten, and the
  version before is saved as
  `rewrites/<yyyy-mm-dd-hh-mm>-<file>-<short-guid>.u` in a
  `rewrites` directory next to it (unless the file is already in
  one, and then beside it). For the branch or a namespace, the
  rewritten definitions go to a new file,
  `rewrites/<yyyy-mm-dd-hh-mm>-<short-guid>.u`. Nothing is
  changed in the branch until you `update`. Review the file,
  typecheck it with `load` and run `update` when you are done.

  An example of a rewrite:

      rule1 x = @rewrite term x + 1 ==> Nat.increment x

  Here, `x` will stand in for any expression wherever this
  rewrite is applied, so this rule will match `(42+10+11) + 1`
  and replace it with `Nat.increment (42+10+11)`.

  See https://unison-lang.org/learn/structured-find to learn more.

  Also see the related command `rewrite.find`

  rewrite.find (or sfind)
  `rewrite.find <rewrites>` lists the definitions in the current
  branch (excluding `lib`) that match the left side of any of
  the rewrites. Use `edit 1-<n>` to bring them into your scratch
  file.

  The `<rewrites>` argument says which `@rewrite` blocks (or
  functions that immediately return one) to use. It is one of:

    foo.u:r1,r2 the rewrites `r1` and `r2` in the file `foo.u`.
    foo.u       the rewrite in `foo.u`, which must be its only definition.
    :r1,r2      the rewrites `r1` and `r2` in the latest typechecked file, or else in the branch.

  The right side of a rewrite is ignored by this command. An
  example:

      -- right of ==> is ignored by this command
      rule1 x = @rewrite term x + 1 ==> ()

  Here, `x` will stand in for any expression, so this rule will
  match `(42+10+11) + 1`.

  See https://unison-lang.org/learn/structured-find to learn more.

  Also see the related command `rewrite`

  run
  `run mymain args...`  Runs `!mymain`, where `mymain` is
                        searched for in the most recent
                        typechecked file, or in the codebase.
                        Any provided arguments will be passed as
                        program arguments as though they were
                        provided at the command line when
                        running mymain as an executable.

  run.profiled
  `run.profiled mymain args ...`  
    
    Runs `!mymain`, where `mymain` is searched for in the most
    recent typechecked file, or in the codebase.
    
    After running, some profiling information will be displayed
    in addition to the result value. The tree is filtered to the
    25 most expensive functions to try to provide a reasonable
    amount of output. For full profiling information, use
    `run.profiled.full`.
    
    Any provided arguments will be passed as program arguments
    as though they were provided at the command line when
    running `mymain` as an executable.

  run.profiled.full
  `run.profiled.full mymain outfile args ...`  
    
    Runs `!mymain`, where `mymain` is searched for in the most
    recent typechecked file, or in the codebase.
    
    After running, profiling information will be written to the
    specified file. If the file name given ends in `.ticks` or
    `.folded`, a tick count file will be produced, suitable for
    use with flamegraph.pl at
    
        https://github.com/brendangregg/FlameGraph
    
    Otherwise, the file will contain a list of the 25 most
    costly functions together with the full recorded call tree
    for the program with percentage costs.
    
    Any provided arguments will be passed as program arguments
    as though they were provided at the command line when
    running `mymain` as an executable.

  share.docs
  `share.docs @user/project:name`  prints the type signature of
                                   a definition on Share, then
                                   its rendered documentation,
                                   like `docs` does for your own
                                   code.
  `share.docs 2`                   does the same for the second
                                   result of the last
                                   `share.search` .

  By default these look at the latest release of the project, or
  its default branch if it has none. Use
  `@user/project/releases/1.2.3:name` for a specific release, or
  `@user/project/branch:name` for a branch.

  share.project-search
  `share.project-search <query>`  searches Unison Share for
                                  projects and libraries
                                  matching the query.

  share.releases
  `share.releases @user/project`  lists the releases of a
                                  project on Share, newest first
                                  (up to 100), with their dates.

  The list is numbered: `share.releases.detail 2` shows the
  release notes of the second one.

  share.releases.detail
  `share.releases.detail @user/project/releases/2.3.1`  prints
                                                        the
                                                        release
                                                        notes of
                                                        that
                                                        release
                                                        of a
                                                        project
                                                        on
                                                        Share.
  `share.releases.detail 2`                             does the
                                                        same for
                                                        the
                                                        second
                                                        release
                                                        in the
                                                        list
                                                        that
                                                        `share.releases`
                                                        printed.
  `share.releases.detail @user/project`                 prints
                                                        the
                                                        release
                                                        notes of
                                                        the
                                                        latest
                                                        release.

  share.render
  `share.render @user/project`       prints the README of a
                                     project on Share.
  `share.render @user/project:name`  prints the rendered
                                     documentation of a
                                     definition, or of a doc if
                                     it names one.

  By default these look at the latest release of the project, or
  its default branch if it has none. Use
  `@user/project/releases/1.2.3:name` for a specific release, or
  `@user/project/branch:name` for a branch.

  share.search
  `share.search <name>`                    searches Unison Share
                                           for terms and types
                                           with that name, like
                                           `List.map` or `map`.
  `share.search <type>`                    searches for terms by
                                           type, like `[a] ->
                                           Nat`.
  `share.search @<name>`                   searches for users,
                                           organizations and
                                           projects, like
                                           `@unison`.
  `share.search <query> in @user/project`  searches only that
                                           project, and `in
                                           @user` only that
                                           user's projects.

  Each match is printed with a reference you can give to
  `share.source` or `share.render`.

  share.source
  `share.source @user/project:name`  prints the source of a
                                     definition on Share.

  By default these look at the latest release of the project, or
  its default branch if it has none. Use
  `@user/project/releases/1.2.3:name` for a specific release, or
  `@user/project/branch:name` for a branch.

  signature (or sig)
  `signature foo` displays the type signature of `foo`.

  switch
  `switch`          opens an interactive selector to pick a
                    project and branch
  `switch foo/bar`  switches to the branch `bar` in the project
                    `foo`
  `switch foo/`     switches to the last branch you visited in
                    the project `foo`
  `switch /bar`     switches to the branch `bar` in the current
                    project

  sync.from-codebase
  `sync.from-codebase ./codebase srcProject/main destProject/main`  Imports
                                                                    the
                                                                    srcProject/main
                                                                    branch
                                                                    from
                                                                    the
                                                                    specified
                                                                    codebase,
                                                                    then
                                                                    sets
                                                                    destProject/main
                                                                    to
                                                                    that
                                                                    branch,
                                                                    creating
                                                                    it
                                                                    if
                                                                    it
                                                                    doesn't
                                                                    already
                                                                    exist.

  sync.from-file
  `sync.from-file ./feature.usync /feature`  Set or create the
                                             /feature branch to
                                             the branch stored
                                             in the sync file at
                                             `feature.usync`.

  sync.to-file
  `sync.to-file ./branch.usync`      saves the current branch to
                                     the file `branch.usync`.
  `sync.to-file ./main.usync /main`  saves the main branch to
                                     the file `main.usync`.

  test
  `test`      runs unit tests for the current branch
  `test foo`  runs unit tests for the current branch defined in
              namespace `foo`

  test.all
  `test.all` runs unit tests for the current branch (including the `lib` namespace).

  text.find (or grep)
  `text.find token1 "99" token2` finds terms with literals (text
  or numeric) containing `token1`, `99`, and `token2`.

  Numeric literals must be quoted (ex: "42") but single words
  need not be quoted.

  Use `text.find.all` to include search of `lib`.

  text.find.all (or grep.all)
  `text.find.all token1 "99" token2` finds terms with literals
  (text or numeric) containing `token1`, `99`, and `token2`.

  Numeric literals must be quoted (ex: "42") but single words
  need not be quoted.

  Use `text.find` to exclude `lib` from search.

  todo
  `todo` lists the current namespace's outstanding issues,
  including conflicted names, dependencies with missing names,
  and merge precondition violations.

  ui
  `ui` opens the Local UI in the default browser.

  undo
  `undo` reverts the most recent change to the current branch. It goes back as far as the last `reset`.

  unmark.given
  `unmark.given foo` removes the given tag from `foo`.

  unsafe.force-push (or push.unsafe-force)
  Like `push`, but forcibly overwrites the remote namespace.

  unwatch
  `unwatch <files or directories...>`  Stop watching one or more
                                       external files or
                                       directories for changes.
  `unwatch`                            With no arguments, list
                                       currently watched paths.

  update (or add)
  `update` adds everything in the most recently typechecked file
  to the namespace, replacing existing definitions having the
  same name, and attempts to update all the existing dependents
  accordingly. If the process can't be completed automatically,
  the dependents will be added back to the scratch file for your
  review.

  `update foo.u` typechecks the file first, as `load foo.u`
  would, and then does the same.

  version
  Print the version of unison you're running

  view (or source)
  `view foo` shows definitions named `foo` within your current
  namespace.
  `view` without arguments invokes a search to select
  definitions to view, which requires that `fzf` can be found
  within your PATH.
   
  Supports glob syntax, where ? acts a wildcard, so
  `view List.?` will show `List.map`, `List.filter`, etc, but
  not `List.map.doc` (since ? only matches 1 name segment).

  view.global
  `view.global foo` prints definitions of `foo` within your codebase.
  `view.global` without arguments invokes a search to select definitions to view, which requires that `fzf` can be found within your PATH.

  watch
  `watch <file or directory>`  Watch an external file or
                               directory for changes. Changes to
                               `.u` files in watched locations
                               will be automatically loaded.

  watches
  List all external paths currently being watched for changes.

> help-topics

  🌻

  Here's a list of topics I can tell you more about: 

    filestatus
    messages.disallowedAbsolute
    namespaces
    projects
    remotes
    testcache

  Example: use `help-topics filestatus` to learn more about that topic.

> help-topic filestatus

  📓

  Here's a list of possible status messages you might see for
  definitions in a .u file.

  needs update         A definition with the same name as an
                       existing definition. Rename or delete the
                       existing definition and then try again.
                       
  term/ctor collision  A definition with the same name as an
                       existing constructor for some data type.
                       Rename your definition or the data type
                       before trying again to `update`.
                       
  ctor/term collision  A type defined in the file has a
                       constructor that's named the same as an
                       existing term. Rename that term or your
                       constructor before trying again to
                       `update`.
                       
  blocked              This definition was blocked because it
                       dependended on a definition with a failed
                       status.
                       
  extra dependency     This definition was added because it was
                       a dependency of a definition explicitly
                       selected.

> help-topic messages.disallowedAbsolute

  🤖

  Although I can understand absolute (ex: .foo.bar) or relative
  (ex: util.math.sqrt) references to existing definitions
  (help namespaces to learn more), I can't yet handle giving new
  definitions with absolute names in a .u file.

  As a workaround, you can give definitions with a relative name
  temporarily (like `exports.blah.foo`) and then use `move.*`.

> help-topic namespaces

  🧐

  There are two kinds of namespaces, absolute, such as (.foo.bar
  or .base.math.+) and relative, such as (math.sqrt or
  util.List.++).

  Relative names are converted to absolute names by prepending
  the current namespace. For example, if your Unison prompt
  reads:

    .foo.bar>

  and your .u file looks like:

    x = 41

  then doing an add will create the definition with the absolute
  name .foo.bar.x = 41

  and you can refer to x by its absolute name .foo.bar.x
  elsewhere in your code. For instance:

    answerToLifeTheUniverseAndEverything = .foo.bar.x + 1

> help-topic projects

  A project is a versioned collection of code that can be
  edited, published, and depended on other projects. Unison
  projects are analogous to Git repositories.

  project.create create a new project
  projects       list all your projects
  branch         create a new workstream
  branches       list all your branches
  merge          merge one branch into another
  switch         switch to a project or branch
  push           upload your changes to Unison Share
  pull           download code(/changes/updates) from Unison Share
  clone          download a Unison Share project or branch for contribution

  Tip: Use `help project.create` to learn more.

  For full documentation, see
  https://unison-lang.org/learn/projects

> help-topic remotes

  🤖

  Local projects may be associated with at most one remote
  project on Unison Share. When this relationship is
  established, it becomes the default argument for a number of
  share commands. For example, running `push` or `pull` in a
  project with no arguments will push to or pull from the
  associated remote, if it exists.

  This association is created automatically on when a project is
  created by `clone`. If the project was created locally then
  the relationship will be established on the first `push`.

> help-topic testcache

  🎈

  Unison caches the results of test> watch expressions. Since
  these expressions are pure and always yield the same result
  when evaluated, there's no need to run them more than once!

  A test is rerun only if it has changed, or if one of the
  definitions it depends on has changed.
```

We should add a command to show help for hidden commands also.
