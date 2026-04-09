# clint project overview
- Purpose: small Common Lisp application scaffold built around SBCL, ASDF, Qlot, FiveAM, Slynk, and go-task on Windows.
- Structure: `src/` holds package and application code, `tests/` holds FiveAM suites, `tools/qlot.ps1` provides PowerShell helpers, and root scripts (`run.lisp`, `dev.lisp`, `test.lisp`, `build.lisp`) are entrypoints.
- Entry points: `clint:main` for runtime, `clint:start-dev` for development, `asdf:test-system "clint"` for tests.
- Build output: `clint.exe` from `build.lisp`.