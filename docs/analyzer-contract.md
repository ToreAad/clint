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
- Parse-failure policy: parse- and reader-stage failures stop analysis for that file at the first failure, while later files in the same invocation still continue.
- Ambiguous forms: treat macros and reader-conditionals conservatively. Only known built-in structural forms are analyzed structurally; ambiguous forms are skipped rather than guessed.
- Function-like definitions in v1: top-level `defun`, `defmacro`, and `defmethod`. Since 2026-11-21 (backlog 020), top-level test definitions count too; see "Test Definitions" below.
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
- Assertion and grouping forms add no level: `is`, `is-true`, `is-false`, `is-every`, `signals`, `finishes` (FiveAM), `isnt`, `is-values`, `isnt-values`, `true`, `false`, `of-type`, `finish`, `fail` (Parachute), `ok`, `ng`, `outputs`, `expands`, `testing` (rove). `(is (equal a (f b)))` is two levels, as `(equal a (f b))` is in a `defun`. The forms inside are walked as usual, so deep logic in a test is still flagged.
- Test and assertion forms are recognized by symbol name in any package, like `with-*` macros, so they apply wherever they appear, not only in test files. The lists are built in, not configurable: a misread name costs at most one level, and test files that need more room use the `tests` profile through path-scoped config. Measurements are in `backlog/019-test-framework-forms.org`.
- Positions that are not forms are not walked as forms: lambda lists, binding pairs (only their init forms are walked), `cond`/`case`/`typecase`/`handler-case`/`restart-case` clause keys, `dolist`/`dotimes` variables, `do` variables, the spec list of a `with-*` macro (its forms are walked), and `loop` destructuring patterns after `for`, `as`, `with`, `using` and `into`.
- Quoted and quasiquoted data and `declare` forms are not walked.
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
- Placeholders for symbols in packages the analyzer image does not have keep their written qualifier, so `foo:bar` and `baz:bar` stay distinct.
