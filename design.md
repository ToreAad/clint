# Lisp Simplification Linter — Initial Design

## 1. Purpose

Define an initial implementation for a command-line tool that analyzes Lisp source files and reports locations where code should be simplified for readability.

The tool is intended for personal use and for use in automated code-generation workflows. It should be easy to integrate into editors, IDEs, and CI-like validation steps.

This document focuses on requirements, behavior, outputs, and interfaces rather than implementation language or internal parser choices.

---

## 2. Problem Statement

Dense Lisp code can be difficult to read, especially when it contains:

- deeply nested forms
- large function bodies
- long inline expressions
- branches with too much work inside them
- stacked transformations instead of named intermediate steps
- long local helper definitions embedded inside other functions
- large blocks that combine validation, transformation, side effects, and control flow

The tool should identify code that is likely harder to read than necessary and point to the exact line and character span that should be reviewed.

The output is advisory rather than a correctness judgment. It is not a compiler and not a formatter. It is a readability-oriented static analyzer.

---

## 3. Goals

### 3.1 Primary goals

- Analyze a Lisp source file and detect constructs that should be simplified.
- Report exact source locations using line and character information.
- Produce machine-readable output suitable for editor integration.
- Produce human-readable CLI output suitable for direct use in a terminal.
- Be deterministic and stable enough to use in code-generation pipelines.
- Keep the initial rule set small, understandable, and configurable.

### 3.2 Secondary goals

- Support multiple diagnostics per file.
- Assign stable rule identifiers.
- Allow severity levels such as note, warning, and error.
- Allow rules to be enabled, disabled, or configured.
- Make it straightforward to add autofix suggestions later, without requiring them in the first version.

### 3.3 Non-goals for initial implementation

- Rewriting code automatically.
- Enforcing formatting style in general.
- Understanding macro expansion in a complete or semantic way.
- Proving whether code is objectively good or bad.
- Performing whole-program dataflow analysis.
- Supporting every Lisp dialect equally well from day one.

---

## 4. Product Overview

The tool is a CLI linter that accepts one or more source files as input and emits diagnostics where readability-oriented simplification is recommended.

Each diagnostic should include:

- file path
- line number
- character or column number
- optional end line and end character
- severity
- rule identifier
- short message
- optional longer explanation
- optional suggestion or hint

The tool should be usable in three main modes:

- terminal use by a human
- machine-readable use by an IDE or LSP bridge
- scripted use inside agent or CI workflows

---

## 5. User Stories

### 5.1 Direct CLI use

As a user, I want to point the tool at a Lisp file and immediately see what parts are too dense or complex, so I know where to simplify the code.

### 5.2 Agent workflow

As a user, I want code-generating agents to run the tool and treat simplification findings as actionable feedback before presenting code to me.

### 5.3 IDE integration

As a user, I want my IDE to highlight the exact source span of readability issues and show messages inline.

### 5.4 Scriptability

As a user, I want a stable output format that can be parsed by scripts and editor plugins.

### 5.5 Configuration

As a user, I want to adjust thresholds such as maximum nesting depth or maximum function length to match my preferences.

---

## 6. Scope of Analysis

The initial implementation should analyze source structure, not runtime behavior.

It should operate primarily on parsed source forms with preserved source locations.

It should detect readability problems based on metrics and structural heuristics such as:

- maximum nesting depth
- function body length
- branch body size
- expression length and density
- number of local helpers inside a function
- long chains of nested calls
- large binding forms
- complexity concentration within a single span

The tool should remain conservative. It should prefer a small set of useful findings over a large amount of noisy output.

---

## 7. Initial Rule Set

The first release should include a limited rule set. Each rule must have a stable identifier and configurable threshold where applicable.

### 7.1 Excessive nesting

Detect forms whose nesting depth exceeds a configured threshold.

Typical examples:

- nested `if` / `when` / `unless` chains
- deeply nested `let`, `cond`, and function call forms
- large expressions where the reader must track many open forms at once

Default threshold recommendation:

- warn when nesting depth exceeds 4
- error when nesting depth exceeds 6

Suggested location behavior:

- highlight the smallest enclosing form that pushes the code over the threshold

Suggested message:

- `form is nested too deeply; consider extracting a helper or introducing intermediate bindings`

### 7.2 Oversized function or top-level definition

Detect function-like top-level forms whose body length exceeds a configured threshold.

Default threshold recommendation:

- warn at 30 lines
- error at 50 lines

Suggested location behavior:

- highlight the entire definition header or whole definition span
- message should include measured line count

Suggested message:

- `definition is 47 lines long; consider splitting responsibilities into helpers`

### 7.3 Dense branch body

Detect a branch in `if`, `cond`, `case`, `when`, `unless`, or similar forms that contains too much work.

Examples:

- multiple side-effecting forms plus value computation
- long `progn` sequences inside a branch
- branches much larger than sibling branches

Default threshold recommendation:

- warn when a branch body exceeds 8 logical forms or 12 lines

Suggested location behavior:

- highlight the branch body span only

Suggested message:

- `branch body is dense; consider moving branch logic into a named helper`

### 7.4 Long inline call chain

Detect nested call expressions where several transformations are stacked directly instead of being named.

Examples:

- function call nested inside function call nested inside function call
- long data transformation pipelines embedded inline

Default threshold recommendation:

- warn when call nesting exceeds 3

Suggested location behavior:

- highlight the outermost call in the chain

Suggested message:

- `expression chains multiple transformations inline; consider naming intermediate results`

### 7.5 Overloaded binding form

Detect `let`, `let*`, `labels`, `flet`, or similar forms that define too many bindings or local helpers at once.

Examples:

- binding lists with many entries
- large local helper sections embedded inside one function

Default threshold recommendation:

- warn when binding count exceeds 6
- warn when local helper count exceeds 3

Suggested location behavior:

- highlight the binding form header and binding list

Suggested message:

- `binding form introduces many local names; consider extracting a helper or smaller phase`

### 7.6 Multi-responsibility definition heuristic

Detect definitions that appear to combine too many types of work in one place.

This rule is heuristic and should be conservative.

Possible signals:

- both control-heavy and side-effect-heavy
- validation plus transformation plus persistence plus logging inside one body
- repeated context switching between unrelated operations

This rule may begin as disabled by default if it produces too much noise.

Suggested message:

- `definition appears to combine multiple responsibilities; consider separating orchestration from work`

---

## 8. Diagnostic Model

Every diagnostic must contain the following fields.

### 8.1 Required fields

- `path`: file path
- `line`: 1-based line number
- `column`: 1-based character or column offset
- `severity`: one of `note`, `warning`, `error`
- `rule_id`: stable rule name such as `nesting-depth`
- `message`: short human-readable summary

### 8.2 Recommended fields

- `end_line`
- `end_column`
- `explanation`
- `suggestion`
- `measured`
- `threshold`

### 8.3 Example internal diagnostic shape

```json
{
  "path": "src/report.lisp",
  "line": 42,
  "column": 7,
  "end_line": 58,
  "end_column": 22,
  "severity": "warning",
  "rule_id": "dense-branch",
  "message": "branch body is dense; consider extracting a helper",
  "measured": {
    "lines": 15,
    "forms": 10
  },
  "threshold": {
    "lines": 12,
    "forms": 8
  }
}
```

---

## 9. CLI Requirements

### 9.1 Basic invocation

The simplest supported invocation should accept one file path.

Example behavior:

```text
clint path/to/file.lisp
```

The tool analyzes the file and emits diagnostics.

### 9.2 Multiple inputs

The tool should accept:

- multiple file paths
- optionally directories in a later phase
- optionally standard input in a later phase

For initial implementation, file path input is sufficient.

### 9.3 Exit codes

Exit codes must be stable and script-friendly.

Recommended behavior:

- `0`: no diagnostics at or above the selected failure level
- `1`: diagnostics found at or above the selected failure level
- `2`: usage error, parse failure policy breach, or internal tool error

The failure level should be configurable.

### 9.4 Output modes

The CLI should support at least two output modes.

#### Human-readable text

Optimized for terminal use.

Example:

```text
src/example.lisp:42:7: warning [dense-branch] branch body is dense; consider extracting a helper
  hint: branch spans 15 lines and 10 forms; threshold is 12 lines or 8 forms
```

#### Machine-readable JSON

Optimized for editor and scripting integration.

Example:

```text
clint --format json src/example.lisp
```

The output should be a JSON array or newline-delimited JSON. Either is acceptable, but the choice must be documented and stable.

### 9.5 Filtering and controls

Initial implementation should support:

- `--format text|json`
- `--fail-on note|warning|error|none`
- `--max-function-lines N`
- `--max-nesting-depth N`
- `--max-branch-lines N`
- `--max-inline-call-depth N`
- `--config PATH`
- `--disable RULE_ID`
- `--enable RULE_ID`

Optional but desirable:

- `--quiet`
- `--summary`
- `--stdin`

---

## 10. Configuration Requirements

The tool should support external configuration so the CLI remains stable while preferences evolve.

### 10.1 Configuration file

The tool should read an optional project or user config file.

The file format can be chosen later, but it should be:

- easy to read and edit
- deterministic
- suitable for source control

Expected configuration content:

- enabled rules
- disabled rules
- thresholds per rule
- severity overrides
- output defaults
- fail-on defaults

### 10.2 Override precedence

Recommended precedence, highest first:

1. explicit CLI flags
2. local project config
3. user config
4. built-in defaults

### 10.3 Config example shape

Illustrative only:

```json
{
  "rules": {
    "nesting-depth": {
      "enabled": true,
      "warning_threshold": 4,
      "error_threshold": 6
    },
    "definition-length": {
      "enabled": true,
      "warning_threshold": 30,
      "error_threshold": 50
    },
    "dense-branch": {
      "enabled": true,
      "max_lines": 12,
      "max_forms": 8
    }
  },
  "fail_on": "warning",
  "format": "text"
}
```

---

## 11. Source Location Requirements

Accurate source locations are a core requirement.

### 11.1 Minimum requirement

Each diagnostic must identify at least:

- source file
- starting line
- starting column

### 11.2 Preferred requirement

Each diagnostic should also include:

- end line
- end column

This allows IDEs to underline the full relevant span rather than only placing a marker on one line.

### 11.3 Location semantics

Location choice should be consistent per rule.

Examples:

- for oversized definition: highlight the definition form or header
- for excessive nesting: highlight the subform that crosses the threshold
- for dense branch: highlight the branch body
- for long call chain: highlight the outer call expression

### 11.4 Character indexing

The design must explicitly choose one convention and use it consistently.

Recommendation:

- lines are 1-based
- columns are 1-based

If machine-readable consumers prefer 0-based fields later, the tool may expose both, but the initial version should keep one stable convention.

---

## 12. Parsing and Failure Behavior

### 12.1 Parsing expectations

The tool should parse source sufficiently to understand structural forms and preserve source spans.

It does not need full semantic understanding.

### 12.2 Parse errors

The tool must define what happens if the file cannot be parsed.

Recommended behavior:

- emit a parse diagnostic with precise location when possible
- return failure exit code according to `--fail-on` or tool error policy

Example message:

- `unable to analyze file due to parse error near line 19, column 4`

### 12.3 Partial analysis

If a file contains parseable top-level forms before a failure point, it is acceptable either to:

- stop at the first parse failure, or
- emit diagnostics for successfully parsed forms and also report the parse failure

The chosen behavior must be documented and deterministic.

Recommendation for initial version:

- stop on parse failure for the file
- continue analyzing other input files

---

## 13. Noise Control Requirements

The analyzer must be useful enough to trust. Excessive noise will make it unusable.

### 13.1 General principle

Prefer fewer, more actionable diagnostics.

### 13.2 De-duplication

When multiple rules flag nearly the same source span, the tool should avoid overwhelming the user.

Initial implementation options:

- allow overlapping diagnostics but sort them cleanly, or
- suppress lower-value secondary findings when a stronger parent finding already explains the issue

Recommendation:

- keep overlapping diagnostics for the first version, but sort and group them predictably

### 13.3 Stable ordering

Diagnostics must be sorted consistently.

Recommended sort order:

1. file path
2. line
3. column
4. severity
5. rule id

### 13.4 Message quality

Messages should:

- explain what is dense or complex
- include measured values where useful
- suggest a likely simplification action

Messages should not:

- insult the code
- overclaim certainty
- prescribe one single refactoring when multiple valid options exist

---

## 14. IDE and Editor Integration Requirements

The tool should be easy to integrate into an IDE without requiring the IDE to understand Lisp semantics.

### 14.1 Minimum viable integration

An editor should be able to:

- run the tool on save or on demand
- parse JSON diagnostics
- map diagnostics to file spans
- render highlights and inline messages

### 14.2 Integration-friendly behavior

To support editor use, the tool should be:

- fast enough on single files for interactive use
- deterministic
- quiet on standard output when JSON mode is selected
- willing to write non-diagnostic logs to standard error if needed

### 14.3 Machine-readable stability

JSON field names and meanings must remain stable across patch releases.

### 14.4 Future-compatible shape

The diagnostics format should be easy to map into:

- LSP diagnostics
- editor problem matchers
- CI annotations

That means fields should correspond naturally to standard concepts such as severity, range, code, and message.

---

## 15. Performance Requirements

The initial implementation does not need to be highly optimized, but it should feel responsive for normal single-file use.

### 15.1 Expected file sizes

The first version should comfortably handle typical source files in the low hundreds or low thousands of lines.

### 15.2 Responsiveness target

For ordinary single-file analysis, the tool should aim to feel near-instant in interactive use.

No hard latency number is required for the initial version, but noticeable pauses on modest files should be avoided.

### 15.3 Incremental analysis

Not required for the initial implementation.

---

## 16. Rule Behavior Details

### 16.1 Threshold semantics

Thresholds must be clearly defined.

Examples:

- nesting depth counts structural form depth, not parenthesis count alone
- definition length counts source lines occupied by the definition body or full definition span
- branch density may count both source lines and logical forms

### 16.2 Measurement visibility

Whenever practical, diagnostics should include the measured value and the threshold.

This improves trust and makes tuning easier.

### 16.3 Rule IDs

Rule IDs should be stable, lowercase, and hyphenated.

Suggested initial IDs:

- `nesting-depth`
- `definition-length`
- `dense-branch`
- `inline-call-chain`
- `binding-overload`
- `multi-responsibility`

### 16.4 Severity defaults

Recommended defaults:

- structural readability findings default to `warning`
- extreme thresholds may produce `error`
- softer advisory heuristics default to `note` or remain disabled

---

## 17. Example Outputs

### 17.1 Human-readable example

```text
src/orders.lisp:18:3: warning [definition-length] definition is 44 lines long; consider splitting responsibilities into helpers
  hint: measured lines=44, warning threshold=30, error threshold=50

src/orders.lisp:31:9: warning [nesting-depth] form is nested too deeply; consider extracting a helper or introducing intermediate bindings
  hint: measured depth=5, warning threshold=4

src/orders.lisp:37:11: warning [dense-branch] branch body is dense; consider moving branch logic into a named helper
  hint: measured lines=14, forms=9; thresholds are lines=12, forms=8
```

### 17.2 JSON example

```json
[
  {
    "path": "src/orders.lisp",
    "line": 18,
    "column": 3,
    "end_line": 61,
    "end_column": 2,
    "severity": "warning",
    "rule_id": "definition-length",
    "message": "definition is 44 lines long; consider splitting responsibilities into helpers",
    "measured": { "lines": 44 },
    "threshold": { "warning": 30, "error": 50 }
  },
  {
    "path": "src/orders.lisp",
    "line": 37,
    "column": 11,
    "end_line": 50,
    "end_column": 20,
    "severity": "warning",
    "rule_id": "dense-branch",
    "message": "branch body is dense; consider moving branch logic into a named helper",
    "measured": { "lines": 14, "forms": 9 },
    "threshold": { "lines": 12, "forms": 8 }
  }
]
```

---

## 18. Suggested Workflow Integration

### 18.1 Manual usage

- run the tool on the current file
- inspect reported spans
- simplify code until findings are resolved or consciously accepted

### 18.2 Agent usage

- generate code
- run simplification linter
- revise code until no diagnostics remain above configured threshold
- present final code

### 18.3 Editor usage

- run on save or on explicit lint command
- parse JSON output
- highlight spans inline
- show diagnostic messages on hover or in a problems panel

---

## 19. Future Extensions

The design should leave room for later additions without destabilizing the first release.

Possible later features:

- autofix suggestions for simple transformations
- SARIF output
- directory walking and ignore patterns
- baseline files for gradual adoption
- per-form suppression comments
- severity remapping by rule
- dialect profiles
- macro-aware exemptions
- LSP server mode
- structural complexity scoring per definition

These are not required for the initial implementation.

---

## 20. Resolved First-Release Decisions

The initial implementation locks the following decisions before deeper analyzer work proceeds.

1. The initial target is stock Common Lisp on SBCL, without promising equal support for other dialects or custom reader extensions.
2. Parser and source-span work will use `eclector` plus `eclector-concrete-syntax-tree`.
3. Machine-readable output will be a stable JSON array per invocation.
4. Parse failures are diagnostics for the affected file, stop analysis for that file at the first failure, and do not prevent later multi-file work from continuing on other inputs.
5. Noise-heavy heuristics outside the recommended MVP stay out of the first release instead of shipping as disabled-by-default rules.
6. Macros and reader-conditionals are analyzed conservatively: only known built-in structural forms are interpreted structurally, and ambiguous forms are skipped.
7. Function-like definitions in the first release are top-level `defun`, `defmacro`, and `defmethod`.
8. The shipped CLI and executable name remains `clint`.

---

## 21. Acceptance Criteria for Initial Implementation

The first version is acceptable if all of the following are true.

- Given a valid Lisp file, the tool emits deterministic diagnostics with line and column information.
- The tool supports at least text and JSON output.
- The tool returns stable exit codes suitable for scripting.
- The tool implements at least four useful readability rules from the initial rule set.
- Thresholds for major rules are configurable.
- Output is straightforward to consume from an editor integration.
- Diagnostics are actionable and not dominated by noise on normal code.
- The tool can be run in a code-generation workflow as a simplification gate.

---

## 22. Recommended Initial Cut

To keep the first implementation small and useful, the recommended minimum release includes:

- parser with source locations
- text output
- JSON output
- exit code handling
- config file support or CLI flags for thresholds
- these rules:
  - `nesting-depth`
  - `definition-length`
  - `dense-branch`
  - `inline-call-chain`

This provides immediate value without committing to broader stylistic analysis too early.
