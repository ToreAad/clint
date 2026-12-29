# Repository Guidelines

## Project Structure & Module Organization
`src/` contains the Common Lisp systems and entrypoints: `package.lisp` and `main.lisp` for the CLI, `analyzer*.lisp` for analyzer scaffolding (`analyzer-coalton.lisp` holds the Coalton dialect), `formatter*.lisp` for the Lisp and Coalton formatter behind `clint format`, and `debug*.lisp` for the debug profile. `tests/` holds the FiveAM suite plus fixture files under `tests/fixtures/{clean,findings,parse-errors,coalton,format}`. `docs/analyzer-contract.md` is the locked analyzer contract; treat changes there as deliberate API changes. Root scripts such as `run.lisp`, `dev.lisp`, `test.lisp`, `build.lisp`, and `build-debug.lisp` are the main execution entrypoints. Planned and finished work is tracked as one org file per item in `backlog/`, indexed by epic in `backlog/README.org`.

## Build, Test, and Development Commands
This repository is Windows-first and uses PowerShell, Qlot, SBCL, and `go-task`.

- `. .\tools\qlot.ps1` loads the local Qlot helper into the current shell.
- `qlot install` installs project-local dependencies from `qlfile`.
- `task run -- path\to\file.lisp` runs the CLI entrypoint through `run.lisp`.
- `task debug -- path\to\file.lisp` runs with debug compiler policy and lazy Slynk startup.
- `task dev` starts the development entrypoint and an always-on Slynk server.
- `task test` runs `asdf:test-system "clint"` through `test.lisp`.
- `task build` or `task build:debug` builds `clint.exe` or `clint-debug.exe`.

## Coding Style & Naming Conventions
Follow the existing Common Lisp style manually; no formatter or linter is configured. Use two-space indentation, keep keyword/value pairs aligned when practical, and prefer small explicit files. Name functions and tests in lowercase kebab-case. Use `*earmuffs*` for special variables. Export public entrypoints from package files and keep package definitions separate from implementation files.

## Testing Guidelines
Tests use FiveAM via the `clint/tests` ASDF system. Add or update tests in `tests/main.lisp` and keep reusable inputs in `tests/fixtures/`. Cover both clean inputs and failure paths when analyzer behavior changes. Run `task test` before submitting changes; if entrypoint behavior changes, also exercise `task run` or `task debug`.

## Commit & Pull Request Guidelines
The visible history is sparse (`initial commit`, `.`), so there is no strong established convention yet. Use short imperative commit subjects, ideally scoped to one change, for example: `Add analyzer fixture for nested forms`. Pull requests should describe user-visible behavior, list verification steps, and link the relevant issue or backlog item (`backlog/NNN-*.org`). Include console output or screenshots only when changing CLI/debug workflows.
