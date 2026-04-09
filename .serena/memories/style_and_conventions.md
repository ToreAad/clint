# Style and conventions
- Language: Common Lisp.
- File layout is small and explicit: package declarations in `package.lisp`, behavior in `main.lisp`.
- Naming uses lowercase kebab-case for functions/tests and `*earmuffs*` for special variables.
- Indentation is two spaces in forms and keyword/value pairs are vertically aligned when practical.
- Export public entrypoints from the package; tests may call internal helpers with `clint::...` when needed.
- No formatter or linter configuration is present in the repo; preserve existing style manually.