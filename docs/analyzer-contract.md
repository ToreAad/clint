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
- Function-like definitions in v1: top-level `defun`, `defmacro`, and `defmethod`.
- Initial MVP rules: `nesting-depth`, `definition-length`, `dense-branch`, and `inline-call-chain`.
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
