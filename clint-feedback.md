# Clint Usability Feedback

This feedback is based on using `clint` repeatedly against a real Common Lisp repo while doing an actual cleanup pass, including text mode, JSON mode, single-file runs, grouped runs, and repo-wide attempts.

## Overall Assessment

`clint` is already useful. The rule set is understandable, JSON mode is usable, and the findings were good enough to drive a meaningful refactor pass.

The main usability issue is not "is this helpful at all?" It is "can I trust it and reuse it smoothly without extra shell glue or manual triage?" Right now the answer is "yes, but with friction."

## What Worked Well

- The core rule set makes sense. `definition-length`, `dense-branch`, and `inline-call-chain` were especially actionable.
- The JSON schema is straightforward enough for tooling.
- `--fail-on none` is the right feature for advisory workflows.
- The text messages are readable and point in the right direction.
- Single-file runs worked well and were the fastest way to isolate issues.

## Biggest Frictions

### 1. Repo-wide invocation failed badly when file discovery was naive

The first broad run I tried used recursive filesystem discovery. That pulled in ignored/vendor Lisp under the repo and `clint` blew up inside SBCL/package loading before returning normal diagnostics. The result was a wall of low-level implementation warnings and a package-lock failure, not a clean `clint` result.

What I wanted instead:

- A clear message that the failure came from a specific input file or path set.
- An indication of which file triggered the analyzer failure.
- A way to restrict to repo-tracked files or honor ignores by default.

Actionable improvements:

- Add built-in ignore behavior for common dependency/vendor directories.
- Add `--exclude` / `--include` glob support if it does not exist yet.
- Consider a `--git-tracked` or `--tracked` mode.
- If analysis crashes, report the file being analyzed when it happened.

### 2. Analyzer failures are too raw

When `clint` cannot analyze a file cleanly, the UX falls back to implementation noise. That makes it harder to tell whether the problem is:

- a parse problem in the target file,
- an unsupported reader/package pattern,
- or an analyzer bug/runtime-environment issue.

The tool should feel like a linter, not like I just crashed into the underlying Lisp runtime.

Actionable improvements:

- Wrap analyzer/runtime failures into a structured `clint` diagnostic.
- Distinguish `parse-error`, `reader-error`, and `analyzer-runtime-error`.
- Always include the current file path when an analysis failure happens.
- In JSON mode, emit a stable machine-readable error object instead of raw runtime chatter.

### 3. Default thresholds are too noisy for idiomatic Common Lisp

After a substantial cleanup pass, the remaining output in source/tooling scope was still dominated by warnings:

- `122` `nesting-depth`
- `16` `inline-call-chain`
- `7` `definition-length`

The main issue is not that the remaining warnings are wrong. It is that `nesting-depth` in particular dominates the output enough that the signal starts to flatten.

That makes `clint` good as a one-off suggestion source, but not yet a great recurring tool with default settings.

Actionable improvements:

- Consider less aggressive defaults for `nesting-depth` in Common Lisp.
- Consider named profiles such as `advisory`, `default`, and `strict`.
- Consider separate defaults or presets for `tests/` files.
- Consider making `definition-length` and `dense-branch` relatively more prominent than repeated depth warnings.

### 4. JSON output is good, but there is no built-in summary view

To evaluate the lint output, I had to post-process JSON myself to answer basic questions:

- Which rules dominate?
- Which files are worst?
- Are there any errors left?

That should be first-class.

Actionable improvements:

- Add a summary mode, for example:
  - counts by rule
  - counts by file
  - counts by severity
- Alternatively add a grouped JSON format with both raw findings and aggregate counts.

### 5. Findings are too flat; grouping by definition would help a lot

Many warnings appear as multiple nearby locations inside the same function. That is technically correct, but not the most useful review unit.

In practice I wanted to know:

- "which top-level definition should I refactor?"

more than:

- "which exact subform hit depth 5?"

Actionable improvements:

- Optionally group diagnostics by enclosing top-level definition.
- Include the enclosing definition name in diagnostics when available.
- Add a grouped text output mode that collapses repeated locations under a single function heading.

### 6. Parse-error reporting could be more helpful

When I introduced a parenthesis bug during refactoring, `clint` did report a parse error, which was good. But the feedback was still thinner than ideal for fast repair.

What would help:

- the nearest enclosing top-level form,
- a short source snippet,
- or at least a stronger indication that the error is likely "unbalanced form before EOF".

### 7. Help output should stay product-generic

The `--help` output included:

`Use task run -- --help to pass --help through Task to clint.`

That reads like repo-local wrapper guidance, not tool help. If that came from `clint` itself, I would remove or generalize it. The help output should stay tool-centric and portable.

## What I Would Prioritize First

If I were improving `clint` from this experience, I would prioritize in this order:

1. Better handling and reporting of analyzer/runtime failures.
2. Built-in summary output.
3. Better defaults or profiles for `nesting-depth`.
4. Optional grouping by top-level definition.
5. Better file-selection ergonomics for real repos.

## Bottom Line

`clint` is already useful enough to drive refactors.

What holds it back is mostly usability around scale:

- broad runs,
- noisy defaults,
- failure attribution,
- and lack of summarized/grouped output.

Those are fixable, and improving them would make `clint` feel much more like a tool I would keep in a normal development loop instead of a tool I reach for only when I am prepared to babysit the output.
