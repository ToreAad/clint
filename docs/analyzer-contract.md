# Analyzer Contract

This document locks the first-release analyzer contract for the `clint` repository so downstream implementation tasks do not need to rediscover core product decisions.

## Locked Decisions

- Target dialect: stock Common Lisp on SBCL for the first release.
- Parser strategy: `eclector` plus `eclector-concrete-syntax-tree` for reader and source-span preservation work.
- CLI name: keep the shipped tool and executable name as `clint`.
- JSON output: emit one stable JSON array per invocation.
- Parse-failure policy: emit a parse diagnostic for the affected file, stop analysis for that file at the first parse failure, and continue other files in later multi-file flows.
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
