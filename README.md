# clint

`clint` is a readability-oriented Common Lisp analyzer for SBCL/Common Lisp source files. It reports spans that are likely worth simplifying and emits stable raw text or JSON diagnostics, plus opt-in summary views for terminal, editor, and agent workflows.

It also formats Common Lisp (see [Formatting](#formatting)), and lints and formats [Coalton](https://coalton-lang.github.io/): `.coal` files and the `coalton-toplevel` blocks of Lisp files. See [Coalton](#coalton).

The locked first-release analyzer contract lives in `docs/analyzer-contract.md`.

## What `clint` checks

`clint` ships five rule IDs:

- `definition-length`
- `nesting-depth`
- `dense-branch`
- `inline-call-chain`
- `duplicate-definition`

Built-in profiles:

- `default`:
  - `definition-length`: warning at 30 lines, error at 50 lines
  - `nesting-depth`: warning at depth 5, error at 7
  - `dense-branch`: warning when a branch exceeds 12 lines or 8 forms
  - `inline-call-chain`: warning when inline call depth exceeds 3
- `advisory`: same as `default`, except `nesting-depth` warns at 6 and errors at 8
- `strict`: same as `default`, except `nesting-depth` warns at 4 and errors at 6
- `tests`: for test files, where assertions and fixtures nest by nature: `definition-length` warns at 50 lines and errors at 80, `nesting-depth` warns at 7 and errors at 9, `inline-call-chain` allows depth 4

The shipped product default is the `default` profile.

`nesting-depth` counts levels of logic: conditionals, loops, lambdas and calls. Forms that only bind or wrap a body (`let`, `handler-case`, `unwind-protect`, `with-*` macros, ...), keyword-headed markup forms (`(:div ...)` in Spinneret or CL-WHO), and test-framework definitions and assertions (FiveAM `test` and `is`, Parachute `define-test`, rove `deftest` and `ok`, ...) add no level, and binding pairs, lambda lists and clause keys are never counted as calls. The exact rules are in `docs/analyzer-contract.md`, "Nesting Depth".

Each top-level definition gets at most one `nesting-depth` warning and one error, at the first form that crosses the threshold. The text output adds a `detail:` line with the other crossing lines and the deepest path, and a `suggestion:` line with a concrete refactoring:

```text
src/routes.lisp:35:37: warning [nesting-depth] form is nested too deeply; consider extracting a helper or introducing intermediate bindings
  detail: 5 forms in this definition cross the threshold, at lines 35, 36, 37, 38, 39. Deepest path (7 levels): if > maphash > lambda > when > and > > > length.
  suggestion: give the inner LAMBDA or local function a name: make it a top-level function and pass it by name
  hint: measured depth=6 deepest=7 locations=5; threshold warning=5 error=7
```

`clint` never runs code from the files it reads: a `#.(form)` is read as a placeholder, not evaluated.

Parse, reader, and analyzer-runtime failures are reported as `parse-error`, `reader-error`, or `analyzer-runtime-error` diagnostics for the affected file. A file that ends inside a form (unbalanced parentheses) is one `parse-error` and is not analyzed further. A form the reader cannot read but can read past, such as a `#?"..."` string that needs a reader macro `clint` does not have, is a `reader-error`, and the rest of the file is analyzed as usual; errors of one kind are reported once per file. Multi-file runs continue with the other input files either way.

### Duplicate definitions

`duplicate-definition` (error) compares everything one run analyzes, across files and within a file, and reports a definition that reuses the namespace and name of another one, because only the one loaded last takes effect. It checks functions (`defun`, `defmacro`, `defgeneric`), variables (`defvar`, `defparameter`, `defconstant`, `define-symbol-macro`), types (`defclass`, `defstruct`, `define-condition`, `deftype`) and packages (`defpackage`). `defmethod` is not checked, and forms dropped by `#+`/`#-` are never read. Top-level `progn`, `eval-when` and `locally` bodies are included.

Names include their package: an explicit qualifier (`shop::total`) or else the file's latest `in-package`, so `print-order` in two packages is not a duplicate. Each duplicate after the first (in path and line order) is reported at its own location; the message and the JSON `locations` array (`path`, `line`, `column`) name every definition.

Projects can add their own defining macros under `rules.duplicate-definition.definers`, keyed by the macro's name (package ignored). `namespace` is any label; `key` (default `[1]`) lists what identifies a definition: a number N is the Nth argument, and `{"arg": N, "keyword": "method", "default": "get"}` is the value of `:method` in the list that is the Nth argument, or the default. With the example config above, `(define-route "/login" (:public t) ...)` and `(define-route "/login" () ...)` clash as route `get "/login"`, while a `:method :post` route with the same path does not.

## Coalton

`clint` reads Coalton as Coalton in three places: all of a `.coal` file, the forms inside `(coalton-toplevel ...)` and `(coalton ...)` in a Lisp file, and nowhere else. Inside Coalton, the body of a `(lisp Type (vars) ...)` form is Lisp again. Directories recurse into `*.coal` files as they do into `*.lisp` and `*.asd`.

### Linting

The five rules and their thresholds are the same; what a form means is Coalton's:

- Each `define` is a definition, including each method of a `define-instance`: its findings carry its name, `definition-length` measures it, and it is ranked in `--summary-by definition`. `nesting-depth` reports per `define`, not once per `coalton-toplevel` block.
- `nesting-depth` counts `match`, `if`, `when`, `unless`, `cond`, `fn`, the loops (`while`, `while-let`, `for`, `loop`, `rec`) and calls. `let`, `do`, `progn`, `the`, `lisp` and `unwind-protect` add no level.
- Patterns, parameter lists, binding names, `(x <- value)` binds and types are not expressions: `((Some x) ...)` is not a call to `Some`, and `(declare f (List (Optional Integer) -> Integer))` is not a call chain.
- `dense-branch` measures the branches of `if`, `when`, `unless`, `cond` and the clauses of `match`.
- `duplicate-definition` compares Coalton definitions across blocks and files, in namespaces of their own: `coalton value` (`define`), `coalton type` (`define-type`, `define-struct`, `define-type-alias`, `define-exception`, `define-resumption`) and `coalton class` (`define-class`). The package is the file's `in-package`, or the `(package ...)` form of a `.coal` file. Instance methods are not compared.

```text
src/shapes.coal:14:21: warning [nesting-depth] form is nested too deeply; consider extracting a helper or introducing intermediate bindings
  detail: 2 forms in this definition cross the threshold, at lines 14, 15. Deepest path (9 levels): match > if > with-scaled > fn > match > describe > scale > shift > clamp.
  suggestion: give the inner FN a name: DEFINE it at top level and pass it by name
  hint: measured depth=6 deepest=9 locations=2; threshold warning=5 error=7
```

## Formatting

```shell
clint format src            # reindent Common Lisp and Coalton in place
clint format --check src    # change nothing; exit 1 if a file would change
```

`clint format` takes the same paths, `--include`, `--exclude` and `--git-tracked` as linting, and `--config`. It prints the files it changed (or would change) and exits `1` when `--check` finds one, or when a file has unbalanced parentheses or is not UTF-8 and cannot be formatted.

The formatter changes only the whitespace at the start and end of a line. It never moves a line break, so it cannot change what the code means:

- Lines are reindented with spaces (tabs are replaced), trailing whitespace is removed, and the file ends with a newline.
- The lines of a multi-line string or `#| ... |#` comment, `;;;` comments, and line endings (LF or CRLF) are kept. A comment that continues one after code on the line above moves with it.
- A quoted or backquoted Coalton template such as `` `(coalton-toplevel ...) `` in a macro is kept.

### Common Lisp

The indentation is that of Emacs with SLIME or SLY: `let`, `flet`, `cond`, `case`, `handler-case`, `defclass`, `loop` clauses, keyword arguments and so on. clint does not load your code, so this is how it treats an operator that is not in the standard:

- A macro defined in the same file with `&body` gets a body there; a function defined in the same file is indented as a call.
- `def...`, `with-...`, `without-...` and `do-...` are taken for macros with a body. The test definers of FiveAM, Parachute and rove, and a few macros of FSet, misc-extensions and nclasses, are built in.
- For any other operator, a line already indented by 2 is taken for a body line and kept; other lines are aligned as arguments.

Where two layouts are common, clint keeps the one it finds: clause bodies under the first form of the clause or by 1, the forms after a `do` that ends its line under the `do` or by 2, keyword arguments under the first keyword or the first argument.

Tell clint about your own macros under `indentation` in a config file:

```json
{
  "indentation": {
    "with-frames": 1,
    "define-route": "defun",
    "my-bind": "((&whole 6 &rest 1) 4 &body)"
  }
}
```

The value is the number of arguments before the body, the name of an operator to indent like, or a list spec as in Emacs's `common-lisp-indent-function` (numbers, `nil`, `&lambda`, `&body`, `&rest` and `&whole`). Names are matched without their package. `clint format` uses the `.clint.json` of the current directory or of the nearest directory above it, so an editor can run it from the directory of the file.

### Coalton

The indentation is the one Emacs and SLIME give the Coalton standard library:

```lisp
(define (classify value limit)        ; define, fn, match, let, when, unless,
  (match value                        ; define-*, with-*: body indented by 2
    ((None) "none")                   ; a clause lines up with the clause above
    ((Some x)
     (if (> x limit)                  ; a call: arguments line up
         (describe x
                   limit)
         "ok"))))
```

For an operator without a rule of its own, such as one of your macros, a line already indented by 2 is taken for a body line and kept; any other line is aligned as an argument.

The body of a `(lisp Type (vars) ...)` form is indented as Lisp.

## Prerequisites

This repository expects:

- `sbcl`
- Quicklisp
- Qlot
- `go-task`
- PowerShell

The helper script looks for Quicklisp at:

```powershell
$HOME\quicklisp\setup.lisp
```

## Nix

On Linux and macOS, Nix replaces Quicklisp, Qlot and the PowerShell helpers:
dependencies come from nixpkgs.

```shell
nix build                    # ./result/bin/clint
nix build .#clint-debug      # debug policy, lazy Slynk
nix run . -- src             # analyze without installing
nix develop                  # sbcl with eclector, fiveam and slynk, plus go-task
nix flake check              # builds both executables, runs the tests, lints src/
```

Inside `nix develop`, the Lisp entry points work without Qlot:
`sbcl --load test.lisp`, `sbcl --load dev.lisp`, `sbcl --load run.lisp -- <paths>`.

Other flakes can use `packages.<system>.default` or `overlays.default`.

## Install Dependencies

Load the helper into the current PowerShell session:

```powershell
. .\tools\qlot.ps1
```

Install project-local dependencies:

```powershell
qlot install
```

## Run The Analyzer

Analyze one file:

```powershell
clint.exe path\to\file.lisp
```

Analyze multiple files or directories (directories recurse into `*.lisp`, `*.asd` and `*.coal` files):

```powershell
clint.exe src tests
```

Emit JSON instead of text:

```powershell
clint.exe --format json path\to\file.lisp
```

Show aggregate counts for larger runs:

```powershell
clint.exe --summary src tests
clint.exe --summary --format json src tests
```

Group text diagnostics by enclosing definition:

```powershell
clint.exe --format grouped-text path\to\file.lisp
```

`--summary` works with `text` and `json` output. It is not supported with `--format grouped-text`.

A summary also ranks top-level definitions, worst first (highest severity, then most findings, then path and line), so you can see what to refactor first. `--summary-by definition|file|rule` shows only that ranking (default `all`), and `--top N` keeps the first N entries of each ranking:

```powershell
clint.exe --summary --summary-by definition --top 10 src
```

Findings outside any top-level `defun`, `defmacro`, `defmethod`, test definition (FiveAM `test`, Parachute `define-test`, rove `deftest`, ...) or Coalton `define` count in the file and rule rankings but not in the definition ranking.

Select tracked files from the current Git worktree:

```powershell
clint.exe --git-tracked
```

Limit repo-scale runs with include and exclude globs:

```powershell
clint.exe --git-tracked --include src/** --include *.asd
clint.exe src tests --exclude tests/fixtures/**
```

Broad selection skips `.git`, `.qlot`, `.ergo`, `.serena`, `vendor`, and `node_modules` by default.

Example text output:

```text
C:/path/to/example.lisp:3:5: warning [dense-branch] branch body is dense; consider moving branch logic into a named helper
  hint: measured lines=9 forms=9; threshold lines=12 forms=8
```

Example grouped text output:

```text
C:/path/to/example.lisp
  definition: example-demo
    3:5: warning [dense-branch] branch body is dense; consider moving branch logic into a named helper
      hint: measured lines=9 forms=9; threshold lines=12 forms=8
```

Example JSON output:

```json
[
  {
    "path": "C:/path/to/example.lisp",
    "line": 3,
    "column": 5,
    "severity": "warning",
    "rule_id": "dense-branch",
    "message": "branch body is dense; consider moving branch logic into a named helper",
    "end_line": 11,
    "end_column": 23,
    "measured": { "lines": 9, "forms": 9 },
    "threshold": { "lines": 12, "forms": 8 }
  }
]
```

Example text summary output:

```text
Summary
  diagnostics: 3
  affected files: 2
  definitions with findings: 2
  errors present: yes

By severity
  error: 1
  warning: 2
  note: 0

By rule
  parse-error: count=1 highest_severity=error
  dense-branch: count=1 highest_severity=warning
  inline-call-chain: count=1 highest_severity=warning

By file
  ...

By definition
  /path/to/overlapping-rules.lisp:1 overlapping-demo: count=2 highest_severity=warning rules=dense-branch,inline-call-chain
  ...
```

`path` is the resolved absolute file path that `clint` analyzed.

Diagnostics are sorted stably by file path, line, column, severity, and rule ID.

## CLI Flags

Supported CLI controls:

- `--format text|grouped-text|json`
- `--summary`
- `--summary-by all|definition|file|rule`
- `--top N`
- `--write-baseline FILE`
- `--baseline FILE`
- `--include GLOB`
- `--exclude GLOB`
- `--git-tracked`
- `--fail-on note|warning|error|none`
- `--profile advisory|default|strict|tests`
- `--max-function-lines N`
- `--max-nesting-depth N`
- `--max-branch-lines N`
- `--max-branch-forms N`
- `--max-inline-call-depth N`
- `--config PATH`
- `--enable RULE_ID`
- `--disable RULE_ID`

The `format` command (see [Formatting](#formatting)) takes paths, `--check`, `--include`, `--exclude`, `--git-tracked` and `--config`:

- `clint format <path>...`
- `clint format --check <path>...`

`format` is a command only as the first word; write `./format` to lint a path of that name.

Examples:

```powershell
clint.exe --fail-on error tests\fixtures\findings\dense-branch.lisp
clint.exe --profile strict tests\fixtures\findings\overlapping-rules.lisp
clint.exe --disable dense-branch tests\fixtures\findings\overlapping-rules.lisp
clint.exe --max-function-lines 25 tests\fixtures\findings\definition-length-warning.lisp
clint.exe --summary tests\fixtures\findings tests\fixtures\parse-errors
clint.exe --summary --format json tests\fixtures\findings\overlapping-rules.lisp
clint.exe src --exclude tests/fixtures/**
clint.exe --git-tracked --include src/**
```

## Exit Codes

`clint` returns:

- `0` when no diagnostics are found at or above the selected `--fail-on` level
- `1` when diagnostics are found at or above the selected `--fail-on` level
- `2` for usage errors or internal tool failures

The default failure level is `warning`. Parse diagnostics are `error` severity, so they fail the default threshold.

`clint format` returns `0` when every file is formatted (or was, without `--check`), `1` when `--check` finds a file that would change or a file cannot be formatted, and `2` for usage errors.

## JSON Contract

JSON mode emits one array per invocation.

`clint.exe --format json --summary ...` emits one summary object instead of the raw diagnostic array.

Required fields on each diagnostic object:

- `path`
- `line`
- `column`
- `severity`
- `rule_id`
- `message`

Optional fields when they apply:

- `end_line`
- `end_column`
- `definition_name`
- `failure_type`
- `explanation`
- `suggestion`
- `measured`
- `threshold`

Failure diagnostics use `rule_id` values `parse-error`, `reader-error`, or `analyzer-runtime-error`.

`definition_name` is present when `clint` can attribute the diagnostic to an enclosing supported top-level definition (`defun`, `defmacro`, `defmethod`, or a test definition such as FiveAM's `test`, named after the test). It is absent for findings outside those definitions and for analysis-failure diagnostics.

`failure_type` is present on failure diagnostics with one of: `parse`, `reader`, or `analyzer-runtime`.

Failure diagnostics include an `explanation` field and usually omit `measured` and `threshold`.

Summary JSON objects include:

- `diagnostic_count`
- `affected_file_count`
- `has_errors`
- `by_severity`
- `definition_count`
- `by_rule`
- `by_file`
- `by_definition`: objects with `path`, `line`, `definition_name`, `count`, `highest_severity` and `rules`, worst first

With `--summary-by`, only the chosen `by_*` array is present. `--top N` truncates each array; the counts above it stay totals.

## Gradual adoption with a baseline

To adopt `clint` in a codebase that already has findings, record them once and fail only on new ones:

```sh
clint --write-baseline clint-baseline.json src   # records current findings, exits 0
git add clint-baseline.json
clint --baseline clint-baseline.json src         # in CI and locally
```

- A finding is identified by its file (relative to the baseline file's directory), rule, severity and enclosing definition, with a count, not by line: code that moves keeps its findings known. A definition with three known warnings of one rule stays quiet; a fourth is new.
- Baselines written before clint named findings inside test definitions recorded them with an empty definition name. They still apply: a named finding with no entry of its own uses an empty-name entry for the same file, rule and severity, up to that entry's count.
- A finding that gets worse is new: severity is part of the identity, so a definition whose nesting goes from warning to error fails the run.
- With `--baseline`, output (text, JSON, grouped text, summary) and the exit code cover only the findings beyond the baseline; JSON keeps the plain array shape. The number of known findings is printed to stderr.
- Refresh the baseline with `--write-baseline` after cleanups so fixed findings can't come back unnoticed. `--write-baseline` and `--baseline` can't be combined; a malformed baseline file is a usage error (exit 2).

## Configuration

`clint` loads configuration in this order, lowest to highest precedence:

1. built-in defaults
2. user config: `%APPDATA%\clint\config.json` on Windows, otherwise `$XDG_CONFIG_HOME/clint/config.json` (`~/.config/clint/config.json` when that variable is unset)
3. project config at `.clint.json`
4. explicit `--config PATH`
5. path-scoped `overrides` from those files, for matching files
6. direct CLI flags

Config files use JSON. Example:

```json
{
  "profile": "default",
  "format": "json",
  "fail_on": "warning",
  "rules": {
    "definition-length": {
      "enabled": true,
      "warning_threshold": 30,
      "error_threshold": 50
    },
    "nesting-depth": {
      "enabled": true,
      "warning_threshold": 4,
      "error_threshold": 6
    },
    "dense-branch": {
      "enabled": true,
      "max_lines": 12,
      "max_forms": 8
    },
    "inline-call-chain": {
      "enabled": true,
      "max_depth": 3
    },
    "duplicate-definition": {
      "enabled": true,
      "definers": {
        "define-tab": { "namespace": "tab" },
        "define-route": {
          "namespace": "route",
          "key": [{ "arg": 2, "keyword": "method", "default": "get" }, 1]
        }
      }
    }
  }
}
```

Within one config file, `profile` applies before any explicit `rules` overrides in that same file.

### Path-scoped overrides

A config file can give parts of the tree their own settings with `overrides`, an array of blocks that each have `paths` (globs) and at least one of `profile`, `fail_on` and `rules`:

```json
{
  "profile": "default",
  "overrides": [
    { "paths": ["tests/**"], "profile": "tests" },
    { "paths": ["legacy/**"], "fail_on": "none" },
    { "paths": ["src/generated/*.lisp"], "rules": { "definition-length": { "enabled": false } } }
  ]
}
```

- Globs (`*`, `**`, `?`, as for `--include`) are matched against the file's path relative to the directory of the config file that declares the override. Start a pattern with `**/` to match anywhere, for example in the user config.
- Precedence for one file: built-in defaults, then the global settings of each config layer (user, project, explicit), then every matching override in layer order and array order, then CLI flags. CLI flags such as `--profile` and `--max-nesting-depth` are the final layer and apply to every file.
- Within an override, as in a whole file, `profile` applies first and replaces all thresholds; its `rules` then adjust them.
- `fail_on` in an override sets the exit-code threshold for diagnostics in matching files: `"fail_on": "none"` reports findings there without failing the run.
- `format`, `indentation` and the duplicate-definition `definers` apply to the whole run and are rejected inside an override, as are unknown keys, empty `paths` and blocks without settings.

Without a config file, `clint --profile tests tests/` gives test code the relaxed profile directly.

On the CLI, `--profile` applies before later `--enable`, `--disable`, and `--max-*` overrides.

Representative override flow:

```powershell
clint.exe --config tests\fixtures\config\explicit\profile-strict.json tests\fixtures\findings\overlapping-rules.lisp
clint.exe --config tests\fixtures\config\explicit\profile-strict.json --profile advisory tests\fixtures\findings\nesting-depth-profile-default.lisp
clint.exe --profile advisory --max-nesting-depth 4 tests\fixtures\findings\nesting-depth.lisp
```

In that sequence, the explicit config selects the `strict` profile, the later CLI profile overrides it with `advisory`, and the final invocation shows that `--max-nesting-depth` still overrides the selected profile's warning threshold.

## Editor And Agent Workflows

For editor integration:

- run `clint` on save or on demand
- prefer `--format json`
- map `path`, `line`, `column`, `end_line`, and `end_column` to editor ranges
- surface `rule_id`, `message`, and `explanation` in problems or hover UI

For agent or scripted workflows:

- run `clint` after generating or editing Lisp files
- use `--format json` for machine parsing
- gate on the exit code or on parsed diagnostics above your chosen failure level
- feed `rule_id`, `message`, `measured`, and `threshold` back into the revision loop

## Repo Verification Commands

Commands used regularly in this repository:

```powershell
task test
clint.exe tests\fixtures\clean\minimal.lisp
clint.exe tests\fixtures\findings\overlapping-rules.lisp
clint.exe --profile strict tests\fixtures\findings\overlapping-rules.lisp
clint.exe --format json tests\fixtures\parse-errors\partial-then-broken.lisp tests\fixtures\findings\dense-branch.lisp
clint.exe --git-tracked --include src/**
task debug -- tests\fixtures\clean\minimal.lisp
```

`task debug` runs the analyzer with debug-friendly compiler policy and lazy Slynk startup. If an unhandled condition reaches the debugger, Slynk starts on `localhost:4005` so you can attach from Emacs with `M-x sly-connect`.

## Other Entry Points

- `task dev`: start the always-on development entrypoint
- `task build`: build `clint.exe`
- `task build:debug`: build `clint-debug.exe`
- `asdf:test-system "clint"`: run the FiveAM suite directly

## Licence

MIT; see `LICENSE`.
