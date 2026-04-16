# clint

`clint` is a readability-oriented Common Lisp analyzer for SBCL/Common Lisp source files. It reports spans that are likely worth simplifying and emits stable text or JSON diagnostics for terminal, editor, and agent workflows.

The locked first-release analyzer contract lives in `docs/analyzer-contract.md`.

## What `clint` checks

`clint` ships four rule IDs in the first release:

- `definition-length`
- `nesting-depth`
- `dense-branch`
- `inline-call-chain`

Default thresholds:

- `definition-length`: warning at 30 lines, error at 50 lines
- `nesting-depth`: warning at depth 4, error at depth 6
- `dense-branch`: warning when a branch exceeds 12 lines or 8 forms
- `inline-call-chain`: warning when inline call depth exceeds 3

Parse failures are reported as `parse-error` diagnostics for the affected file. Analysis stops for that file at the first parse failure and continues for later input files.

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
task run -- path\to\file.lisp
```

Analyze multiple files:

```powershell
task run -- path\to\first.lisp path\to\second.lisp
```

Emit JSON instead of text:

```powershell
task run -- --format json path\to\file.lisp
```

Example text output:

```text
C:/path/to/example.lisp:3:5: warning [dense-branch] branch body is dense; consider moving branch logic into a named helper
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

`path` is the resolved absolute file path that `clint` analyzed.

Diagnostics are sorted stably by file path, line, column, severity, and rule ID.

## CLI Flags

Supported CLI controls:

- `--format text|json`
- `--fail-on note|warning|error|none`
- `--max-function-lines N`
- `--max-nesting-depth N`
- `--max-branch-lines N`
- `--max-branch-forms N`
- `--max-inline-call-depth N`
- `--config PATH`
- `--enable RULE_ID`
- `--disable RULE_ID`

Examples:

```powershell
task run -- --fail-on error tests\fixtures\findings\dense-branch.lisp
task run -- --disable dense-branch tests\fixtures\findings\overlapping-rules.lisp
task run -- --max-function-lines 25 tests\fixtures\findings\definition-length-warning.lisp
```

## Exit Codes

`clint` returns:

- `0` when no diagnostics are found at or above the selected `--fail-on` level
- `1` when diagnostics are found at or above the selected `--fail-on` level
- `2` for usage errors or internal tool failures

The default failure level is `warning`. Parse diagnostics are `error` severity, so they fail the default threshold.

## JSON Contract

JSON mode emits one array per invocation.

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
- `explanation`
- `suggestion`
- `measured`
- `threshold`

`parse-error` diagnostics include an `explanation` field and usually omit `measured` and `threshold`.

## Configuration

`clint` loads configuration in this order, lowest to highest precedence:

1. built-in defaults
2. user config at `%APPDATA%\clint\config.json`
3. project config at `.clint.json`
4. explicit `--config PATH`
5. direct CLI flags

Config files use JSON. Example:

```json
{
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
    }
  }
}
```

Representative override flow:

```powershell
task run -- --config tests\fixtures\config\explicit\definition-length-30.json tests\fixtures\findings\definition-length-warning.lisp
task run -- --config tests\fixtures\config\explicit\definition-length-30.json --max-function-lines 25 tests\fixtures\findings\definition-length-warning.lisp
```

In that sequence, the explicit config sets the warning threshold to `30`, and the later CLI flag overrides it to `25`.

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
task run -- tests\fixtures\clean\minimal.lisp
task run -- tests\fixtures\findings\overlapping-rules.lisp
task run -- --format json tests\fixtures\parse-errors\partial-then-broken.lisp tests\fixtures\findings\dense-branch.lisp
task debug -- tests\fixtures\clean\minimal.lisp
```

`task debug` runs the analyzer with debug-friendly compiler policy and lazy Slynk startup. If an unhandled condition reaches the debugger, Slynk starts on `localhost:4005` so you can attach from Emacs with `M-x sly-connect`.

## Other Entry Points

- `task dev`: start the always-on development entrypoint
- `task build`: build `clint.exe`
- `task build:debug`: build `clint-debug.exe`
- `asdf:test-system "clint"`: run the FiveAM suite directly
