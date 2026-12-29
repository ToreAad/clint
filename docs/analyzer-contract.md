# Analyzer Contract

This document locks the first-release analyzer contract for the `clint` repository so downstream implementation tasks do not need to rediscover core product decisions.

## Locked Decisions

- Target dialect: stock Common Lisp on SBCL for the first release.
- Parser strategy: `eclector` plus `eclector-concrete-syntax-tree` for reader and source-span preservation work.
- CLI name: keep the shipped tool and executable name as `clint`.
- JSON output: emit one stable JSON array per invocation.
- Text output formats: keep flat `text`, add opt-in `grouped-text`, and keep JSON output flat.
- Built-in lint profiles: ship `advisory`, `default`, and `strict`; the shipped baseline is `default`, profile selection lives in CLI/config, and `clint/analyzer:analyze-file` defaults match the `default` profile thresholds.
- Analysis-failure policy: emit per-file `parse-error`, `reader-error`, or `analyzer-runtime-error` diagnostics, keep them in the main JSON diagnostic array, and expose an optional `failure_type` field with `parse`, `reader`, or `analyzer-runtime` for tooling.
- Definition attribution: diagnostics may expose optional `definition_name` when they can be attributed to an enclosing supported top-level definition; the field is absent otherwise.
- Parse-failure policy: parse- and reader-stage failures stop analysis for that file at the first failure, while later files in the same invocation still continue. Amended 2026-12-30 (backlog 027) for reader errors the reader can read past; see "Reading".
- Ambiguous forms: treat macros and reader-conditionals conservatively. Only known built-in structural forms are analyzed structurally; ambiguous forms are skipped rather than guessed.
- Function-like definitions in v1: top-level `defun`, `defmacro`, and `defmethod`. Since 2026-11-21 (backlog 020), top-level test definitions count too; see "Test Definitions" below.
- `dense-branch` looks at the branches of `if`, `when`, `unless`, `cond`, `case` and, since 2026-12-30 (backlog 035), `ecase`, `ccase`, `typecase`, `etypecase`, `ctypecase` and `handler-case`.
- `inline-call-chain` measures a chain, not a tree: it follows an argument only when it is the call's one nested call. `(f (g (h (i x))) y)` has depth 4; `(f (g (h (i x))) (j y))` has depth 1, because `f` combines two results. Depth of nesting as such is `nesting-depth`'s business. This was measured and kept on 2026-12-30 (backlog 035).
- Initial MVP rules: `nesting-depth`, `definition-length`, `dense-branch`, and `inline-call-chain`. Added since: `duplicate-definition` (cross-file, see below).
- Deferred rules: `binding-overload` and `multi-responsibility` stay out of the first release unless later work proves they are cheap and low-noise.

## Public Entry Points

- `clint:main` remains the user-facing CLI entrypoint.
- `clint:start-dev` remains the development entrypoint.
- `clint/analyzer:analyze-file` is the dedicated single-file analyzer scaffold entrypoint added by this task.

## Scaffolding Boundaries

This task establishes package layout, documentation, and fixture paths only. It does not yet implement:

- real parser integration
- source span capture
- concrete diagnostic objects
- CLI flags or configuration loading
- text or JSON reporting
- exit-code policy beyond the existing scaffold behavior

Those behaviors belong to later implementation tasks once the contract above is fixed.

## Nesting Depth (revised 2026-11-20, 2026-11-21)

This deliberately changes how `nesting-depth` measures depth; see backlog items 016, 018 and 019. Depth now reflects logic, not the forms idiomatic Lisp wraps around a body.

- A form adds one level when it is a conditional, loop, `lambda`, a local function definition in `flet`/`labels`/`macrolet`, or any other symbol-headed form, including ordinary function calls and unknown macros.
- Wrapper and binding forms add no level: `let`, `let*`, `flet`, `labels`, `macrolet`, `symbol-macrolet`, `destructuring-bind`, `multiple-value-bind`, `handler-case`, `handler-bind`, `restart-case`, `restart-bind`, `ignore-errors`, `unwind-protect`, `progn`, `prog1`, `prog2`, `multiple-value-prog1`, `locally`, `block`, `catch`, `tagbody`, `eval-when`, `the`, and every macro whose name starts with `with-`. The forms inside them are walked as usual.
- Markup adds no level: a form headed by a keyword (`(:div ...)`, `(:button.link ...)`, as in Spinneret or CL-WHO) counts zero. Lisp forms inside markup (`dolist`, `when`, calls) still count.
- Test definitions are roots, like `defun`: `test` and `def-test` (FiveAM), `define-test` (Parachute, lisp-unit) and `deftest` (rove, prove) add no level, and their body starts at depth 0. The test name (a symbol, a list headed by one such as FiveAM's `(name :suite suite)`, or, for `define-test` and `deftest` only, a string), `def-test`'s option list and leading `:key value` options (Parachute's `:parent suite`) are not walked. A form with one of these names whose second element is not a name, such as `(test "x" ...)`, is an ordinary call.
- Since 2026-12-29 (backlog 028) the other defining forms are roots too: `defvar`, `defparameter`, `defconstant`, `define-symbol-macro`, `defgeneric`, `defclass`, `define-condition`, `defstruct`, `deftype`, `defsetf`, `define-compiler-macro`, `define-setf-expander`, `define-modify-macro` and `defpackage` add no level. Only the code in them is walked: a variable's value form, a slot's `:initform` or `defstruct` default, the body of a `defgeneric` `:method` option, a `deftype` body. Names, lambda lists and slot specifications are not calls. These forms are not definitions for attribution or `definition-length`; their findings still have an empty `definition_name`.
- Assertion and grouping forms add no level: `is`, `is-true`, `is-false`, `is-every`, `signals`, `finishes` (FiveAM), `isnt`, `is-values`, `isnt-values`, `true`, `false`, `of-type`, `finish`, `fail` (Parachute), `ok`, `ng`, `outputs`, `expands`, `testing` (rove). `(is (equal a (f b)))` is two levels, as `(equal a (f b))` is in a `defun`. The forms inside are walked as usual, so deep logic in a test is still flagged.
- Test and assertion forms are recognized by symbol name in any package, like `with-*` macros, so they apply wherever they appear, not only in test files. The lists are built in, not configurable: a misread name costs at most one level, and test files that need more room use the `tests` profile through path-scoped config. Measurements are in `backlog/019-test-framework-forms.org`.
- Positions that are not forms are not walked as forms: lambda lists, binding pairs (only their init forms are walked), `cond`/`case`/`typecase`/`handler-case`/`restart-case` clause keys, `dolist`/`dotimes` variables, `do` variables, the spec list of a `with-*` macro (its forms are walked), and `loop` destructuring patterns after `for`, `as`, `with`, `using` and `into`.
- Quoted and quasiquoted data and `declare` forms are not walked.
- Since 2026-12-29 (backlog 026) `dense-branch` and `inline-call-chain` walk exactly these forms too. Before, they walked every element of every list except the first: a `case` clause key or a binding name counted as a call, and the first binding of a `let` and the body of `#'(lambda ...)` were never looked at.
- Default thresholds are unchanged (warning above 5, error above 7). Measured on clint, spectacl and green-stuff, the rework alone removes most nesting findings while keeping deep logic flagged; the numbers are in `backlog/016-discount-wrapper-forms.org`.
- Reporting (backlog 013): `nesting-depth` reports at most one warning and one error per top-level form, at the first form (in source order) whose depth crosses that threshold. The diagnostic's `measured` carries `depth` (at that form), `deepest` (the deepest level in the definition) and `locations` (how many forms cross that threshold). Its `explanation` lists the lines of all crossing forms and the deepest path (for example `when > dolist > case > when > if > render`), and its `suggestion` names a refactoring chosen from that path: name an inner lambda, flatten nested conditionals, extract a loop body, or extract the innermost logic. Collapsing is always on; no information is dropped because every crossing line is listed.

## Test Definitions (added 2026-11-21)

See backlog item 020. A top-level test definition is a definition for attribution and length, as it already was a nesting root (see "Nesting Depth").

- Test definitions are top-level forms headed by `test` or `def-test` (FiveAM), `define-test` (Parachute, lisp-unit) or `deftest` (rove, prove), recognized by symbol name in any package, whose second element is a name: a non-keyword symbol, or a list headed by one. `define-test` and `deftest` also take a string name (`(define-test "parses input" ...)`); `test` and `def-test` do not, so `(test "x" ...)` stays an ordinary call.
- Findings inside one carry `definition_name`: the test's name, downcased. FiveAM's `(test (name :suite suite) ...)` is named `name`. They count in the `by_definition` summary ranking and group under the test in grouped output.
- `definition-length` measures test definitions with the same thresholds as `defun`. The `tests` profile (50 lines warning, 80 error) is the one meant for test files.
- Test definitions are not definition records: `duplicate-definition` does not compare them.
- Baselines: a finding's identity includes `definition_name` (backlog 015), and baselines written before this change recorded findings inside tests with an empty name. When applying a baseline, findings are matched to entries with their exact identity first. A finding inside a test definition that is still unmatched then uses an entry with an empty `definition_name` for the same path, rule and severity, if one has count left. Other findings never use the fallback: a `defun`'s findings always carried its name, so an empty-name entry left over from a top-level form cannot hide a new finding in a `defun`. A baseline therefore never accounts for more findings per path, rule and severity than it records, and old baselines keep working without being rewritten. `--write-baseline` writes the new names.

## Definition Records and duplicate-definition (added 2026-11-20)

- `clint/analyzer:analyze-file` also returns the file's definition records (`analysis-result-definitions`): namespace, key, label and span of each top-level definition, found by walking top-level forms and the bodies of top-level `progn`, `eval-when` and `locally`, and tracking `in-package`. It takes `:definers` for project-specific defining macros.
- The `duplicate-definition` rule is the one rule computed across files, by the CLI after all files are analyzed. Its diagnostics are `error` severity, carry `definition_name` (the key, e.g. `shop::order-total`), `measured.definitions` and a `locations` array with every definition's `path`, `line` and `column`. `locations` is a new optional JSON field, present only on this rule.
- Placeholders for package-qualified symbols (see "Reading") keep their written qualifier, so `foo:bar` and `baz:bar` stay distinct. A package and its nickname are two qualifiers: `alexandria:foo` and `a:foo` are not compared.

## Coalton (added 2026-12-29)

See backlog items 021 and 022. This deliberately widens the first decision above: the target is still what the Lisp reader reads, and Coalton is read by the same reader, so it is analyzed as a second dialect of the same forms.

- Where Coalton is: every top-level form of a `.coal` file; in a Lisp file, the forms inside `coalton-toplevel` and `coalton`. Inside Coalton, the body of `lisp` and `lisp-toplevel` is Lisp. Everywhere else the Lisp rules apply unchanged. Forms are recognized by symbol name in any package (`coalton:define` and `define` are the same form), as test forms are.
- Units: each form inside a top-level `coalton-toplevel` is analyzed like a top-level form of its own, and so is each method of a `define-instance` and each form of a `lisp-toplevel`. Per-definition behavior (one `nesting-depth` warning and error per definition, `definition_name`) therefore applies per `define`, not per block.
- Definitions: `(define name value)` and `(define (name parameter...) body...)` are definitions for attribution and `definition-length`, named by `name`, downcased. A method in a `define-instance` is named by its own name.
- `nesting-depth`: every symbol-headed form adds a level (`match`, `if`, `when`, `unless`, `cond`, `fn`, `while`, `while-let`, `for`, `loop`, `rec`, calls, constructor applications) except `define`, `define-instance`, `let`, `let*`, `do`, `progn`, `the`, `unwind-protect`, `lisp` and `lisp-toplevel`. Thresholds are the profile's, as for Lisp. The suggestion for an inner `fn` names `fn` and `define`.
- Positions that are not expressions are not walked by any rule: `match`, `catch` and `resumable` patterns, `fn` parameters, the name and parameters of a `define`, `let` binding names and `(declare name type)` entries, the pattern of a `(pattern <- value)` bind and of a `(let pattern = value)`, `rec` names, `for` and `while-let` patterns, the type and variable list of `lisp`, and the whole of `declare`, `define-type`, `define-struct`, `define-class`, `define-type-alias`, `define-exception`, `define-resumption`, `package` and the attribute forms (`derive`, `repr`, `inline`, `noinline`, `monomorphize`, `specialize`). The Lisp walk follows the same principle (see "Nesting Depth").
- `dense-branch`: the branches of `if`, the bodies of `when` and `unless`, and the clauses of `cond`, `match`, `catch` and `resumable`.
- `inline-call-chain`: Coalton syntax (the forms above, plus `and`, `or`, `return`, `throw`, `resume-to`) is not a call; everything else symbol-headed is, constructors included.
- Definition records: `define` is in namespace `coalton value`; `define-type`, `define-struct`, `define-type-alias`, `define-exception` and `define-resumption` in `coalton type`; `define-class` in `coalton class`, named by the class after `=>` when it has superclasses. The package is the latest `in-package`, or the `(package name ...)` form of a `.coal` file. These namespaces are separate from the Lisp ones, so a `defun` and a `define` of one name are not reported. `define-instance` and its methods are not records. Project `definers` apply inside Coalton too.
- Not modeled: Coalton forms built by Lisp macros (a backquoted `coalton-toplevel` template is quoted data and is not walked), and macros used inside Coalton, which count as calls.

### Formatter

`clint/formatter:format-source` and the `clint format` command are separate from the analyzer: they scan the text themselves (lists, atoms, strings, comments) and do not use Eclector, so the formatter never interns a symbol or evaluates `#.`, and it sees comments and `#+`/`#-` forms the reader drops.

- Scope (since 2026-12-30, backlog 036): all of a file. Common Lisp is indented as Lisp and the places above as Coalton, except that a quoted or backquoted Coalton form is not searched: its lines only move with the line it starts on.
- Guarantee: only the spaces and tabs at the start and end of a line change. Line breaks, line endings (LF, CRLF), every token and the lines inside a multi-line string, `#| |#` comment or `|symbol|` are kept. A file without a final newline gets one. A space after a backslash at the end of a line is kept: it may be the character `#\ `. The result is a fixed point: formatting it again changes nothing.
- Coalton rules: body forms (`define`, `declare`, `fn`, `match`, `let`, `let*`, `when`, `unless`, `while`, `catch`, `resumable`, `unwind-protect`, `dotimes`, `dolist`, `package`, `lisp-toplevel`, and any `define-*` or `with-*`: one argument; `lisp`, `rec`: two; `for`, `while-let`: three; `coalton-toplevel`, `progn`, `loop`, `import`, `export`: none) indent their body by 2 and the arguments before it by 4. `cond` clauses are indented by 2 when the first starts a line and line up with the first otherwise. Any other symbol-headed list is a call: lines align with the first argument when it follows the operator on its line, else with the operator. A list that does not start with a symbol (binding list, clause, pattern) aligns with its first element. Top-level forms of a `.coal` file start in column 0.
- Operators without a rule: a line indented by exactly 2 relative to its list is kept as a body line; this is how the body of a project macro, and both common layouts of `do`, survive.
- Lisp rules: the specs of Emacs's cl-indent as shipped with SLY, in `src/formatter-lisp-specs.lisp`. An operator is looked up in the config's `indentation`, in the standard's operators, among the `defmacro`s with `&body`, `defun`s and `defgeneric`s of the same file, in the built-in table, and then guessed from a `def`, `with-`, `without-` or `do-` prefix. Under a guessed or unknown operator a line indented by exactly 2 is kept. `#+feature` does not count as an argument.
- Deliberate differences from Emacs: an operator's name in a binding, slot or clause position does not make that list a form; a list that starts with a string or a list lines up with its first element; and where two layouts are common (README, "Formatting") the one found is kept.
- Not reindented: `;;;` comments and multi-line `#|` comments. The body of a `lisp` or `lisp-toplevel` form is indented as Lisp.
- Errors: unbalanced parentheses, or an unterminated string or `#|` comment, signal `format-error` with a line and column; the CLI reports it for that file, leaves the file alone and exits 1.
- Calibration is recorded in `backlog/022-coalton-formatting.org` and `backlog/036-lisp-formatting.org`.

## Reading (added 2026-12-29)

See backlog items 023 and 025. A linted file is data: reading it must not run its code, and what is reported must not depend on what the analyzer image has loaded.

- `#.(form)` is never evaluated. It reads as an uninterned placeholder symbol, and analysis continues with the rest of the file.
- `#+` and `#-` are decided against the analyzer image's `*features*`; the form not chosen is not read.
- Since 2026-12-30 (backlog 027) a reader error does not end the file when the reader can read past it (an unknown dispatch macro such as cl-interpol's `#?"..."` or a `#!` line, a stray `)`, a malformed symbol). The file is analyzed as usual, definition records included, and gets a `reader-error` diagnostic besides: severity `error`, `failure_type` `reader`, message `unable to read a form due to reader error; the rest of the file was analyzed`. Errors with the same text are reported once per file, at the first, with `N more like it in this file.` appended to the explanation. In the library API such a result has `parse-failed-p` and `failure-type` false; only the diagnostic carries `:reader`.
- A file that ends inside a form (unbalanced parentheses, an unterminated string) is still one `parse-error` and is not analyzed. If a reader error was read past before that, the file is one `reader-error` at that first error instead, with the old message `unable to analyze file due to reader error`: what follows may be its consequence. The same happens past 1000 reader errors in one file.
- Since 2026-12-30 (backlog 032) a file is read in a package of the analyzer's own, `clint/analyzer/source`, which uses `common-lisp` and nothing else. The caller's `*package*` has no effect. Before, an unqualified symbol that the ambient package inherited from elsewhere was taken for that package's symbol: in the built executable, `report` (exported by `sb-profile`) defined in two different packages was reported as a duplicate `sb-profile::report`.
- A package-qualified symbol is looked up only in `common-lisp` and `keyword`. Every other qualified symbol reads as an uninterned placeholder that remembers its qualifier as written, whether or not the analyzer image has a package of that name. `sb-int:anything` and `my-nickname:anything` therefore read the same in every build of clint.
