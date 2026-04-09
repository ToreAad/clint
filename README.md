# clint

`clint` is a Common Lisp analyzer scaffold built with SBCL, ASDF, Qlot, and Task.

The first shipped CLI/binary name remains `clint`. The locked first-release analyzer contract lives in `docs/analyzer-contract.md`.

## Layout

- `src/package.lisp`: package definition and exported entrypoints
- `src/main.lisp`: CLI scaffold entrypoint
- `src/analyzer-package.lisp` and `src/analyzer.lisp`: analyzer package and single-file scaffold entrypoint
- `src/debug-package.lisp` and `src/debug.lisp`: debug-profile Slynk support
- `docs/analyzer-contract.md`: locked analyzer contract for downstream tasks
- `clint.asd`: ASDF system definition
- `tests/`: FiveAM test package and test cases
- `run.lisp`: non-building runtime entrypoint
- `debug.lisp`: debug-profile runtime entrypoint with lazy Slynk startup on debugger entry
- `dev.lisp`: development entrypoint
- `test.lisp`: test runner entrypoint
- `build.lisp`: release build script for a standalone executable
- `build-debug.lisp`: debug build script for a standalone executable
- `Taskfile.yml`: `task run`, `task debug`, `task dev`, `task test`, `task build`, and `task build:debug`
- `tools/qlot.ps1`: PowerShell helper for `qlot init`, `qlot install`, and `qlot exec`
- `qlfile`: project dependencies managed by Qlot

## Prerequisites

This project expects:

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

Load the helper in your current PowerShell session:

```powershell
. .\tools\qlot.ps1
```

Install project-local dependencies with:

```powershell
qlot install
```

## Run

Run the main application entrypoint without building an executable:

```powershell
task run
```

That runs `qlot exec sbcl --load run.lisp -- ...`, which loads the system, calls `clint:main`, and exits with the integer code returned by `main`.

The current task only scaffolds the analyzer. Running without arguments prints the scaffold status message and exits cleanly.

Pass a single source file path through to the analyzer entrypoint with:

```powershell
task run -- path\to\file.lisp
```

For now, `clint/analyzer:analyze-file` only resolves the file path and anchors the package/layout needed for later parser and diagnostic work.

## Run In Debug Profile

Run the application with debug-friendly compiler policy and lazy Slynk startup:

```powershell
task debug -- hello world
```

That runs `qlot exec sbcl --load debug.lisp -- ...`, which loads the `clint/debug` system, installs Slynk's global debugger hook, and runs `main` as a normal standalone program. It does not start a Slynk server at process startup.

If the process enters the debugger on an unhandled condition, it starts Slynk on `localhost:4005` on demand and leaves the failing thread stopped so you can attach from Emacs with `M-x sly-connect`.

Do not launch debug runs with `--disable-debugger`; lazy post-failure attachment depends on SBCL stopping in the debugger.

## Run In Development

Start the development entrypoint with:

```powershell
task dev
```

That runs `qlot exec sbcl --load dev.lisp`. `dev.lisp` loads the debug system, runs `clint:start-dev`, starts a Slynk server on `localhost:4005`, and keeps the process alive. This is the only always-on Slynk mode.

## Test

Run the unit test suite with:

```powershell
task test
```

That runs `qlot exec sbcl --load test.lisp`, which invokes `asdf:test-system "clint"` and exits non-zero if any FiveAM tests fail.

## Build Release

Build the release executable with:

```powershell
task build
```

That runs `qlot exec sbcl --load build.lisp` and produces:

```text
clint.exe
```

The release build compiles with a speed-oriented policy, disables the interactive debugger at runtime, and exits non-zero after printing a concise unhandled error message.

## Build Debug

Build the debug executable with:

```powershell
task build:debug
```

That runs `qlot exec sbcl --load build-debug.lisp` and produces:

```text
clint-debug.exe
```

The debug build preserves stack/debug information, loads Slynk support without starting a server at startup, and lazily starts Slynk on debugger entry so you can attach with `M-x sly-connect` while the failing thread is still stopped.

## Entry Points

- `clint:main`: main application entrypoint, optionally receiving CLI arguments and returning an exit code
- `clint:start-dev`: development startup entrypoint
- `clint/debug:install-debug-runtime`: install lazy debugger-triggered Slynk support
- `asdf:test-system "clint"`: unit test entrypoint

## Direct Qlot Usage

Task does not replace `qlot`. For direct commands, load the helper and use:

```powershell
qlot exec sbcl --load dev.lisp
```
