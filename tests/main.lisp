(in-package #:clint/tests)

(def-suite clint-suite
  :description "Unit tests for clint.")

(in-suite clint-suite)

(defun fixture-path (relative-path)
  (asdf:system-relative-pathname "clint/tests"
                                 (format nil "tests/fixtures/~A" relative-path)))

(defun fixture-namestring (relative-path)
  (namestring (truename (fixture-path relative-path))))

(defun fixture-directory (relative-path)
  (uiop:ensure-directory-pathname (fixture-path relative-path)))

(defun repo-path (relative-path)
  (asdf:system-relative-pathname "clint" relative-path))

(defun repo-namestring (relative-path)
  (namestring (truename (repo-path relative-path))))

(defun find-diagnostic (rule-id diagnostics)
  (find rule-id diagnostics
        :test #'equal
        :key #'clint/analyzer:analysis-diagnostic-rule-id))

(defun diagnostics-for-rule (rule-id diagnostics)
  (remove rule-id diagnostics
          :test-not #'equal
          :key #'clint/analyzer:analysis-diagnostic-rule-id))

(defun run-main-captured (argv &key current-directory user-appdata)
  (let ((stdout (make-string-output-stream))
        (stderr (make-string-output-stream)))
    (let ((*standard-output* stdout)
          (*error-output* stderr)
          (clint::*config-current-directory-override*
            (and current-directory
                 (uiop:ensure-directory-pathname current-directory)))
          ;; Without USER-APPDATA the run gets a directory with no config in
          ;; it, never the real user config of whoever runs the tests.
          (clint::*user-config-appdata-override*
            (namestring
             (uiop:ensure-directory-pathname
              (or user-appdata
                  (merge-pathnames "clint-tests-no-user-config/"
                                   (uiop:temporary-directory)))))))
      (values (clint:main argv)
              (get-output-stream-string stdout)
              (get-output-stream-string stderr)))))

(defun parse-json-output (output)
  (clint::parse-json-string output))

(defun json-object-field (object key)
  (nth-value 0 (clint::json-object-value object key)))

(defun json-output-items (output)
  (clint::json-array-items (parse-json-output output)))

(defun json-output-paths (output)
  (mapcar (lambda (item)
            (json-object-field item "path"))
          (json-output-items output)))

(defun json-array-find-by-field (array key expected-value)
  (find expected-value
        (clint::json-array-items array)
        :test #'equal
        :key (lambda (item)
               (json-object-field item key))))

(defun count-substring-occurrences (needle haystack)
  (loop with start = 0
        for position = (search needle haystack :start2 start)
        while position
        do (setf start (+ position (length needle)))
        count 1))

(defun call-with-simulated-analyzer-runtime-failure (target-relative-path thunk)
  (let* ((function-name 'clint/analyzer::analyze-parsed-forms)
         (original (symbol-function function-name))
         (target-path (fixture-namestring target-relative-path)))
    (unwind-protect
        (progn
          (setf (symbol-function function-name)
                (lambda (path source-index forms &rest args)
                  (if (equal path target-path)
                      (error "simulated analyzer runtime failure")
                      (apply original path source-index forms args))))
          (funcall thunk))
      (setf (symbol-function function-name) original))))

(test main-rejects-missing-inputs
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured '())
    (is (= 2 exit-code))
    (is (string= "" stdout))
    (is (search "expected at least one input path or --git-tracked" stderr))))

(test main-emits-cli-help
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured '("--help"))
    (is (= 0 exit-code))
    (is (search "Usage: clint [options] <path> [<path> ...]" stdout))
    (is (search "--format text|grouped-text|json" stdout))
    (is (search "--summary" stdout))
    (is (search "--include GLOB" stdout))
    (is (search "--exclude GLOB" stdout))
    (is (search "--git-tracked" stdout))
    (is (search "--profile advisory|default|strict" stdout))
    (is (not (search "task run -- --help" stdout)))
    (is (string= "" stderr))))

(test main-emits-cli-help-for-short-flag
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured '("-h"))
    (is (= 0 exit-code))
    (is (search "Usage: clint [options] <path> [<path> ...]" stdout))
    (is (string= "" stderr))))

(test main-emits-cli-quickstart
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured '("quickstart"))
    (is (= 0 exit-code))
    (is (search "clint quickstart" stdout))
    (is (search "1. ANALYZE A FILE OR DIRECTORY" stdout))
    (is (search "--format grouped-text" stdout))
    (is (search "--summary --format json" stdout))
    (is (search "--git-tracked" stdout))
    (is (search "SELECT REPO FILES SAFELY" stdout))
    (is (search "2. USE JSON FOR TOOLS" stdout))
    (is (search "Profiles: advisory, default, strict" stdout))
    (is (search "Rule IDs: definition-length, nesting-depth, dense-branch, inline-call-chain, duplicate-definition"
                stdout))
    (is (not (search "task run --" stdout)))
    (is (string= "" stderr))))

(test main-rejects-quickstart-with-input-paths
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured '("quickstart" "dev.lisp"))
    (is (= 2 exit-code))
    (is (string= "" stdout))
    (is (search "quickstart does not accept input paths" stderr))))

(test main-accepts-single-source-file
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured (list (fixture-path "clean/minimal.lisp")))
    (is (= 0 exit-code))
    (is (string= "" stdout))
    (is (string= "" stderr))))

(test main-accepts-source-files-with-unloaded-package-qualified-symbols
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured (list (repo-path "dev.lisp")))
    (is (= 0 exit-code))
    (is (string= "" stdout))
    (is (string= "" stderr))))

(test main-recurses-into-directory-inputs
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format"
             "json"
             (fixture-path "input-selection/discovered")))
    (let ((paths (sort (copy-list (json-output-paths stdout)) #'string<)))
      (is (= 1 exit-code))
      (is (string= "" stderr))
      (is (= 3 (length paths)))
      (is (equal (sort (list (fixture-namestring "input-selection/discovered/root-dense.lisp")
                             (fixture-namestring "input-selection/discovered/nested/inline.lisp")
                             (fixture-namestring "input-selection/discovered/selection-system.asd"))
                       #'string<)
                 paths))
      (is (not (member (fixture-namestring
                        "input-selection/discovered/vendor/ignored-dense.lisp")
                       paths
                       :test #'equal))))))

(test main-include-globs-narrow-directory-discovery
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format"
             "json"
             "--include"
             "tests/fixtures/input-selection/discovered/nested/**"
             (fixture-path "input-selection/discovered")))
    (let ((paths (json-output-paths stdout)))
      (is (= 1 exit-code))
      (is (string= "" stderr))
      (is (= 1 (length paths)))
      (is (equal (fixture-namestring "input-selection/discovered/nested/inline.lisp")
                 (first paths))))))

(test main-exclude-globs-filter-directory-discovery
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format"
             "json"
             "--exclude"
             "tests/fixtures/input-selection/discovered/nested/**"
             (fixture-path "input-selection/discovered")))
    (let ((paths (sort (copy-list (json-output-paths stdout)) #'string<)))
      (is (= 1 exit-code))
      (is (string= "" stderr))
      (is (= 2 (length paths)))
      (is (not (member (fixture-namestring "input-selection/discovered/nested/inline.lisp")
                       paths
                       :test #'equal))))))

(test main-exclude-globs-win-over-include-globs
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format"
             "json"
             "--include"
             "tests/fixtures/input-selection/discovered/nested/**"
             "--exclude"
             "tests/fixtures/input-selection/discovered/nested/**"
             (fixture-path "input-selection/discovered")))
    (is (= 0 exit-code))
    (is (string= "[]" stdout))
    (is (string= "" stderr))))

(test main-git-tracked-selects-and-deduplicates-source-files
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format"
             "json"
             "--git-tracked"
             "--include"
             "tests/fixtures/findings/overlapping-rules.lisp"
             "--include"
             "tests/fixtures/findings/inline-call-chain.lisp"
             (fixture-path "findings/overlapping-rules.lisp")))
    (let ((paths (sort (remove-duplicates (json-output-paths stdout)
                                          :test #'equal)
                       #'string<)))
      (is (= 1 exit-code))
      (is (string= "" stderr))
      (is (= 3 (length (json-output-items stdout))))
      (is (= 2 (length paths)))
      (is (equal (sort (list (fixture-namestring "findings/inline-call-chain.lisp")
                             (fixture-namestring "findings/overlapping-rules.lisp"))
                       #'string<)
                 paths)))))

(test main-git-tracked-requires-worktree
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--git-tracked")
       :current-directory (uiop:default-temporary-directory))
    (is (= 2 exit-code))
    (is (string= "" stdout))
    (is (search "tracked-file selection requires Git and a Git worktree"
                stderr))))

(test main-rejects-summary-with-grouped-text-format
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--summary"
             "--format"
             "grouped-text"
             (fixture-path "findings/dense-branch.lisp")))
    (is (= 2 exit-code))
    (is (string= "" stdout))
    (is (search "summary mode does not support grouped-text output" stderr))))

(test command-line-arguments
  (is (equal '("hello" "world")
             (clint::command-line-arguments
              '("sbcl" "--load" "run.lisp" "--" "hello" "world"))))
  (is (equal '()
             (clint::command-line-arguments
              '("sbcl" "--load" "run.lisp")))))

(test executable-arguments
  (is (equal '("hello" "world")
             (clint::executable-arguments
              '("smoke-app.exe" "hello" "world"))))
  (is (equal '()
             (clint::executable-arguments
              '("smoke-app.exe")))))

(test main-emits-text-diagnostics
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured (list (fixture-path "findings/dense-branch.lisp")))
    (is (= 1 exit-code))
    (is (string= "" stderr))
    (is (search
         (format nil "~A:3:5: warning [dense-branch] branch body is dense; consider moving branch logic into a named helper"
                 (fixture-namestring "findings/dense-branch.lisp"))
         stdout))
    (is (search "hint: measured lines=9 forms=9; threshold lines=12 forms=8"
                stdout))))

(test main-emits-grouped-text-diagnostics
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format"
             "grouped-text"
             (fixture-path "findings/grouped-text-mixed-context.lisp")))
    (is (= 1 exit-code))
    (is (string= "" stderr))
    (is (search (fixture-namestring "findings/grouped-text-mixed-context.lisp")
                stdout))
    (is (search "  outside top-level definition" stdout))
    (is (search "  definition: grouped-context-demo" stdout))
    (is (= 2 (count-substring-occurrences "[dense-branch]" stdout)))
    (is (= 1 (count-substring-occurrences "[inline-call-chain]" stdout)))))

(test main-grouped-text-keeps-same-named-defmethods-separate
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format"
             "grouped-text"
             (fixture-path "findings/duplicate-defmethod-inline-call.lisp")))
    (is (= 1 exit-code))
    (is (string= "" stderr))
    (is (= 2 (count-substring-occurrences "  definition: render-item" stdout)))
    (is (= 2 (count-substring-occurrences "[inline-call-chain]" stdout)))))

(test main-emits-text-summary-for-mixed-findings-and-errors
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--summary"
             (fixture-path "parse-errors/partial-then-broken.lisp")
             (fixture-path "findings/dense-branch.lisp")))
    (is (= 1 exit-code))
    (is (string= "" stderr))
    (is (search "Summary" stdout))
    (is (search "  diagnostics: 2" stdout))
    (is (search "  affected files: 2" stdout))
    (is (search "  errors present: yes" stdout))
    (is (search "By severity" stdout))
    (is (search "  error: 1" stdout))
    (is (search "  warning: 1" stdout))
    (is (search "  note: 0" stdout))
    (is (search "parse-error: count=1 highest_severity=error" stdout))
    (is (search "dense-branch: count=1 highest_severity=warning" stdout))
    (is (search (fixture-namestring "parse-errors/partial-then-broken.lisp")
                stdout))
    (is (search (fixture-namestring "findings/dense-branch.lisp")
                stdout))))

(defun summary-definition-names (stdout)
  (mapcar (lambda (bucket) (json-object-field bucket "definition_name"))
          (clint::json-array-items
           (json-object-field (parse-json-output stdout) "by_definition"))))

(test main-summary-ranks-definitions-worst-first
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--summary" "--format" "json" "--fail-on" "none"
             (fixture-path "summary/ranking.lisp")))
    (let* ((summary (parse-json-output stdout))
           (buckets (clint::json-array-items
                     (json-object-field summary "by_definition")))
           (worst (first buckets)))
      (is (= 0 exit-code))
      (is (string= "" stderr))
      ;; The error outranks definitions with more warnings.
      (is (equal '("deep-error" "many-warnings" "one-warning")
                 (summary-definition-names stdout)))
      (is (= 3 (json-object-field summary "definition_count")))
      (is (equal "error" (json-object-field worst "highest_severity")))
      (is (equal '("nesting-depth")
                 (clint::json-array-items (json-object-field worst "rules"))))
      (is (equal 2 (json-object-field (second buckets) "count")))
      (is (equal '("dense-branch" "inline-call-chain")
                 (clint::json-array-items
                  (json-object-field (second buckets) "rules")))))))

(test main-summary-by-definition-with-top
  (multiple-value-bind (exit-code stdout)
      (run-main-captured
       (list "--summary" "--summary-by" "definition" "--top" "1"
             "--fail-on" "none"
             (fixture-path "summary/ranking.lisp")))
    (is (= 0 exit-code))
    (is (search "  definitions with findings: 3" stdout))
    (is (search "By definition" stdout))
    (is (search (format nil "~A:1 deep-error: count=2 highest_severity=error rules=nesting-depth"
                        (fixture-namestring "summary/ranking.lisp"))
                stdout))
    (is (not (search "many-warnings" stdout)))
    (is (not (search "By rule" stdout)))
    (is (not (search "By file" stdout))))
  (multiple-value-bind (exit-code stdout)
      (run-main-captured
       (list "--summary" "--summary-by" "rule" "--format" "json"
             "--fail-on" "none"
             (fixture-path "summary/ranking.lisp")))
    (let ((summary (parse-json-output stdout)))
      (is (= 0 exit-code))
      (is (json-object-field summary "by_rule"))
      (is (not (nth-value 1 (clint::json-object-value summary "by_file"))))
      (is (not (nth-value 1 (clint::json-object-value summary "by_definition")))))))

(test main-rejects-summary-options-without-summary
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--top" "3" (fixture-path "summary/ranking.lisp")))
    (is (= 2 exit-code))
    (is (string= "" stdout))
    (is (search "--summary-by and --top only apply with --summary" stderr)))
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--summary" "--summary-by" "author"
             (fixture-path "summary/ranking.lisp")))
    (is (= 2 exit-code))
    (is (string= "" stdout))
    (is (search "invalid summary view" stderr))))

(test main-emits-zero-count-text-summary-for-clean-input
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--summary"
             (fixture-path "clean/minimal.lisp")))
    (is (= 0 exit-code))
    (is (string= "" stderr))
    (is (search "  diagnostics: 0" stdout))
    (is (search "  affected files: 0" stdout))
    (is (search "  errors present: no" stdout))
    (is (= 3 (count-substring-occurrences "  (none)" stdout)))))

(test main-summary-preserves-fail-on-exit-threshold
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--summary"
             "--fail-on"
             "none"
             (fixture-path "findings/dense-branch.lisp")))
    (is (= 0 exit-code))
    (is (string= "" stderr))
    (is (search "dense-branch: count=1 highest_severity=warning" stdout))))

(test main-default-profile-reduces-nesting-noise
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured (list (fixture-path "findings/overlapping-rules.lisp")))
    (let ((dense-pos
            (search
             (format nil "~A:3:5: warning [dense-branch] branch body is dense; consider moving branch logic into a named helper"
                     (fixture-namestring "findings/overlapping-rules.lisp"))
             stdout))
          (inline-pos
            (search
             (format nil "~A:9:5: warning [inline-call-chain] expression chains multiple transformations inline; consider naming intermediate results"
                     (fixture-namestring "findings/overlapping-rules.lisp"))
             stdout))
          (nesting-pos
            (search
             (format nil "~A:9:34: warning [nesting-depth] form is nested too deeply; consider extracting a helper or introducing intermediate bindings"
                     (fixture-namestring "findings/overlapping-rules.lisp"))
             stdout)))
      (is (= 1 exit-code))
      (is (string= "" stderr))
      (is (and dense-pos
               inline-pos
               (< dense-pos inline-pos)))
      (is (null nesting-pos))
      (is (search "hint: measured lines=10 forms=10; threshold lines=12 forms=8"
                  stdout))
      (is (search "hint: measured depth=4; threshold depth=3"
                  stdout))
      (is (not (search "[nesting-depth]" stdout))))))

(test main-profile-strict-restores-nesting-diagnostic
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--profile"
             "strict"
             (fixture-path "findings/overlapping-rules.lisp")))
    (let ((dense-pos
            (search
             (format nil "~A:3:5: warning [dense-branch] branch body is dense; consider moving branch logic into a named helper"
                     (fixture-namestring "findings/overlapping-rules.lisp"))
             stdout))
          (inline-pos
            (search
             (format nil "~A:9:5: warning [inline-call-chain] expression chains multiple transformations inline; consider naming intermediate results"
                     (fixture-namestring "findings/overlapping-rules.lisp"))
             stdout))
          (nesting-pos
            (search
             (format nil "~A:9:34: warning [nesting-depth] form is nested too deeply; consider extracting a helper or introducing intermediate bindings"
                     (fixture-namestring "findings/overlapping-rules.lisp"))
             stdout)))
      (is (= 1 exit-code))
      (is (string= "" stderr))
      (is (and dense-pos
               inline-pos
               nesting-pos
               (< dense-pos inline-pos nesting-pos)))
      (is (search "hint: measured depth=5 deepest=5 locations=1; threshold warning=4 error=6"
                  stdout)))))

(test main-emits-empty-json-array-for-clean-input
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format"
             "json"
             (fixture-path "clean/minimal.lisp")))
    (is (= 0 exit-code))
    (is (string= "[]" stdout))
    (is (string= "" stderr))))

(test main-emits-json-diagnostics-for-multiple-files
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format"
             "json"
             (fixture-path "findings/definition-length-warning.lisp")
             (fixture-path "findings/dense-branch.lisp")))
    (let* ((json-array (parse-json-output stdout))
           (items (clint::json-array-items json-array))
           (first-item (first items))
           (second-item (second items)))
      (is (= 1 exit-code))
      (is (string= "" stderr))
      (is (= 2 (length items)))
      (is (equal "definition-length"
                 (json-object-field first-item "rule_id")))
      (is (equal "dense-branch"
                 (json-object-field second-item "rule_id")))
      (is (equal "definition-length-warning-demo"
                 (json-object-field first-item "definition_name")))
      (is (equal "dense-branch-demo"
                 (json-object-field second-item "definition_name")))
      (is (equal 1 (json-object-field first-item "line")))
      (is (equal 3 (json-object-field second-item "line"))))))

(test main-json-emits-definition-name-when-known
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format"
             "json"
             (fixture-path "findings/overlapping-rules.lisp")))
    (let* ((json-array (parse-json-output stdout))
           (items (clint::json-array-items json-array)))
      (is (= 1 exit-code))
      (is (string= "" stderr))
      (is (= 2 (length items)))
      (is (every (lambda (item)
                   (equal "overlapping-demo"
                          (json-object-field item "definition_name")))
                 items)))))

(test main-json-omits-definition-name-outside-top-level-definition
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format"
             "json"
             (fixture-path "findings/grouped-text-mixed-context.lisp")))
    (let* ((json-array (parse-json-output stdout))
           (items (clint::json-array-items json-array))
           (outside-item (first items))
           (inner-item (second items)))
      (is (= 1 exit-code))
      (is (string= "" stderr))
      (is (= 3 (length items)))
      (is (not (nth-value 1 (clint::json-object-value outside-item
                                                      "definition_name"))))
      (is (equal "grouped-context-demo"
                 (json-object-field inner-item "definition_name"))))))

(test main-emits-json-summary-object
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--summary"
             "--format"
             "json"
             (fixture-path "findings/overlapping-rules.lisp")
             (fixture-path "parse-errors/partial-then-broken.lisp")))
    (let* ((summary (parse-json-output stdout))
           (by-severity (json-object-field summary "by_severity"))
           (by-rule (json-object-field summary "by_rule"))
           (by-file (json-object-field summary "by_file"))
           (first-rule (first (clint::json-array-items by-rule)))
           (dense-rule (json-array-find-by-field by-rule "rule_id" "dense-branch"))
           (inline-rule (json-array-find-by-field by-rule
                                                  "rule_id"
                                                  "inline-call-chain"))
           (overlap-file (json-array-find-by-field by-file
                                                   "path"
                                                   (fixture-namestring
                                                    "findings/overlapping-rules.lisp"))))
      (is (= 1 exit-code))
      (is (string= "" stderr))
      (is (equal 3 (json-object-field summary "diagnostic_count")))
      (is (equal 2 (json-object-field summary "affected_file_count")))
      (is (eq t (json-object-field summary "has_errors")))
      (is (equal 1 (json-object-field by-severity "error")))
      (is (equal 2 (json-object-field by-severity "warning")))
      (is (equal 0 (json-object-field by-severity "note")))
      (is (equal "parse-error" (json-object-field first-rule "rule_id")))
      (is (equal 1 (json-object-field first-rule "count")))
      (is (equal "error" (json-object-field first-rule "highest_severity")))
      (is (equal 1 (json-object-field dense-rule "count")))
      (is (equal "warning" (json-object-field dense-rule "highest_severity")))
      (is (equal 1 (json-object-field inline-rule "count")))
      (is (equal 2 (json-object-field overlap-file "count")))
      (is (equal "warning"
                 (json-object-field overlap-file "highest_severity"))))))

(test main-continues-after-parse-failure
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format"
             "json"
             (fixture-path "parse-errors/partial-then-broken.lisp")
             (fixture-path "findings/dense-branch.lisp")))
    (let* ((json-array (parse-json-output stdout))
           (items (clint::json-array-items json-array))
           (rule-ids (mapcar (lambda (item)
                               (json-object-field item "rule_id"))
                             items)))
      (is (= 1 exit-code))
      (is (string= "" stderr))
      (is (= 2 (length items)))
      (is (member "parse-error" rule-ids :test #'equal))
      (is (member "dense-branch" rule-ids :test #'equal)))))

(test main-emits-parse-error-json-shape
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format"
             "json"
             (fixture-path "parse-errors/partial-then-broken.lisp")))
    (let* ((json-array (parse-json-output stdout))
           (items (clint::json-array-items json-array))
           (item (first items)))
      (is (= 1 exit-code))
      (is (string= "" stderr))
      (is (= 1 (length items)))
      (is (equal (fixture-namestring "parse-errors/partial-then-broken.lisp")
                 (json-object-field item "path")))
      (is (equal 7 (json-object-field item "line")))
      (is (equal 1 (json-object-field item "column")))
      (is (equal "error" (json-object-field item "severity")))
      (is (equal "parse-error" (json-object-field item "rule_id")))
      (is (equal "parse" (json-object-field item "failure_type")))
      (is (equal "unable to analyze file due to parse error"
                 (json-object-field item "message")))
      (is (equal 7 (json-object-field item "end_line")))
      (is (equal 1 (json-object-field item "end_column")))
      (is (stringp (json-object-field item "explanation")))
      (is (not (nth-value 1 (clint::json-object-value item "measured"))))
      (is (not (nth-value 1 (clint::json-object-value item "threshold")))))))

(test main-continues-after-reader-failure
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format"
             "json"
             (fixture-path "reader-errors/package-marker-without-symbol.lisp")
             (fixture-path "findings/dense-branch.lisp")))
    (let* ((json-array (parse-json-output stdout))
           (items (clint::json-array-items json-array))
           (rule-ids (mapcar (lambda (item)
                               (json-object-field item "rule_id"))
                             items)))
      (is (= 1 exit-code))
      (is (string= "" stderr))
      (is (= 2 (length items)))
      (is (member "reader-error" rule-ids :test #'equal))
      (is (member "dense-branch" rule-ids :test #'equal)))))

(test main-emits-reader-error-json-shape
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format"
             "json"
             (fixture-path "reader-errors/package-marker-without-symbol.lisp")))
    (let* ((json-array (parse-json-output stdout))
           (items (clint::json-array-items json-array))
           (item (first items)))
      (is (= 1 exit-code))
      (is (string= "" stderr))
      (is (= 1 (length items)))
      (is (equal (fixture-namestring
                  "reader-errors/package-marker-without-symbol.lisp")
                 (json-object-field item "path")))
      (is (typep (json-object-field item "line") 'integer))
      (is (typep (json-object-field item "column") 'integer))
      (is (equal "error" (json-object-field item "severity")))
      (is (equal "reader-error" (json-object-field item "rule_id")))
      (is (equal "reader" (json-object-field item "failure_type")))
      (is (equal "unable to read a form due to reader error; the rest of the file was analyzed"
                 (json-object-field item "message")))
      (is (stringp (json-object-field item "explanation"))))))

(test main-wraps-analyzer-runtime-failure-into-text-diagnostic
  (call-with-simulated-analyzer-runtime-failure
   "clean/minimal.lisp"
   (lambda ()
     (multiple-value-bind (exit-code stdout stderr)
         (run-main-captured
          (list (fixture-path "clean/minimal.lisp")))
       (is (= 1 exit-code))
       (is (string= "" stderr))
       (is (search
            (format nil "~A:1:1: error [analyzer-runtime-error] unable to analyze file due to analyzer runtime error"
                    (fixture-namestring "clean/minimal.lisp"))
            stdout))
       (is (search "detail: simulated analyzer runtime failure" stdout))))))

(test main-wraps-analyzer-runtime-failure-into-json-diagnostic
  (call-with-simulated-analyzer-runtime-failure
   "clean/minimal.lisp"
   (lambda ()
     (multiple-value-bind (exit-code stdout stderr)
         (run-main-captured
          (list "--format"
                "json"
                (fixture-path "clean/minimal.lisp")))
       (let* ((json-array (parse-json-output stdout))
              (items (clint::json-array-items json-array))
              (item (first items)))
         (is (= 1 exit-code))
         (is (string= "" stderr))
         (is (= 1 (length items)))
         (is (equal (fixture-namestring "clean/minimal.lisp")
                    (json-object-field item "path")))
         (is (equal 1 (json-object-field item "line")))
         (is (equal 1 (json-object-field item "column")))
         (is (equal "analyzer-runtime-error"
                    (json-object-field item "rule_id")))
         (is (equal "analyzer-runtime"
                    (json-object-field item "failure_type")))
         (is (equal "unable to analyze file due to analyzer runtime error"
                    (json-object-field item "message")))
         (is (equal "simulated analyzer runtime failure"
                    (json-object-field item "explanation"))))))))

(test main-counts-analyzer-runtime-failure-in-json-summary
  (call-with-simulated-analyzer-runtime-failure
   "clean/minimal.lisp"
   (lambda ()
     (multiple-value-bind (exit-code stdout stderr)
         (run-main-captured
          (list "--summary"
                "--format"
                "json"
                (fixture-path "clean/minimal.lisp")))
       (let* ((summary (parse-json-output stdout))
              (by-rule (json-object-field summary "by_rule"))
              (runtime-rule (json-array-find-by-field by-rule
                                                      "rule_id"
                                                      "analyzer-runtime-error")))
         (is (= 1 exit-code))
         (is (string= "" stderr))
         (is (equal 1 (json-object-field summary "diagnostic_count")))
         (is (eq t (json-object-field summary "has_errors")))
         (is (equal 1 (json-object-field runtime-rule "count")))
         (is (equal "error"
                    (json-object-field runtime-rule "highest_severity"))))))))

(test main-continues-after-analyzer-runtime-failure
  (call-with-simulated-analyzer-runtime-failure
   "clean/minimal.lisp"
   (lambda ()
     (multiple-value-bind (exit-code stdout stderr)
         (run-main-captured
          (list "--format"
                "json"
                (fixture-path "clean/minimal.lisp")
                (fixture-path "findings/dense-branch.lisp")))
       (let* ((json-array (parse-json-output stdout))
              (items (clint::json-array-items json-array))
              (rule-ids (mapcar (lambda (item)
                                  (json-object-field item "rule_id"))
                                items)))
         (is (= 1 exit-code))
         (is (string= "" stderr))
         (is (= 2 (length items)))
         (is (member "analyzer-runtime-error" rule-ids :test #'equal))
         (is (member "dense-branch" rule-ids :test #'equal)))))))

(test main-respects-fail-on-levels
  (multiple-value-bind (warning-exit warning-stdout warning-stderr)
      (run-main-captured
       (list (fixture-path "findings/dense-branch.lisp")))
    (declare (ignore warning-stdout))
    (is (= 1 warning-exit))
    (is (string= "" warning-stderr)))
  (multiple-value-bind (error-exit error-stdout error-stderr)
      (run-main-captured
       (list "--fail-on"
             "error"
             (fixture-path "findings/dense-branch.lisp")))
    (declare (ignore error-stdout))
    (is (= 0 error-exit))
    (is (string= "" error-stderr)))
  (multiple-value-bind (none-exit none-stdout none-stderr)
      (run-main-captured
       (list "--fail-on"
             "none"
             (fixture-path "parse-errors/partial-then-broken.lisp")))
    (is (= 0 none-exit))
    (is (search "parse-error" none-stdout))
    (is (string= "" none-stderr))))

(test main-applies-enable-disable-order-after-config
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--disable"
             "dense-branch"
             "--disable"
             "inline-call-chain"
             "--enable"
             "dense-branch"
             (fixture-path "findings/overlapping-rules.lisp"))
       :current-directory (fixture-directory "config/project-config"))
    (is (= 1 exit-code))
    (is (string= "" stderr))
    (is (search "[dense-branch]" stdout))
    (is (not (search "[inline-call-chain]" stdout)))))

(test main-rejects-unknown-rule-id
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--disable"
             "unknown-rule"
             (fixture-path "findings/dense-branch.lisp")))
    (is (= 2 exit-code))
    (is (string= "" stdout))
    (is (search "unknown or unsupported rule id" stderr))))

(test main-rejects-unknown-profile
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--profile"
             "loud"
             (fixture-path "findings/dense-branch.lisp")))
    (is (= 2 exit-code))
    (is (string= "" stdout))
    (is (search "invalid profile" stderr))))

(test main-applies-config-precedence
  (multiple-value-bind (config-exit config-stdout config-stderr)
      (run-main-captured
       (list "--config"
             (fixture-path "config/explicit/definition-length-30.json")
             (fixture-path "findings/definition-length-warning.lisp"))
       :current-directory (fixture-directory "config/project-config")
       :user-appdata (fixture-directory "config/user-appdata"))
    (is (= 0 config-exit))
    (is (string= "" config-stderr))
    (is (search "threshold warning=30 error=50" config-stdout))
    (is (not (search "[dense-branch]" config-stdout))))
  (multiple-value-bind (cli-exit cli-stdout cli-stderr)
      (run-main-captured
       (list "--config"
             (fixture-path "config/explicit/definition-length-30.json")
             "--max-function-lines"
             "25"
             (fixture-path "findings/definition-length-warning.lisp"))
       :current-directory (fixture-directory "config/project-config")
       :user-appdata (fixture-directory "config/user-appdata"))
    (is (= 0 cli-exit))
    (is (string= "" cli-stderr))
    (is (search "threshold warning=25 error=50" cli-stdout))))

(test main-applies-profile-from-config
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--config"
             (fixture-path "config/explicit/profile-strict.json")
             (fixture-path "findings/overlapping-rules.lisp")))
    (is (= 1 exit-code))
    (is (string= "" stderr))
    (is (search "[nesting-depth]" stdout))
    (is (search "threshold warning=4 error=6" stdout))))

(test main-config-rule-override-wins-after-profile
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--config"
             (fixture-path "config/explicit/profile-strict-nesting-override.json")
             (fixture-path "findings/overlapping-rules.lisp")))
    (is (= 1 exit-code))
    (is (string= "" stderr))
    (is (search "[dense-branch]" stdout))
    (is (search "[inline-call-chain]" stdout))
    (is (not (search "[nesting-depth]" stdout)))))

(test main-cli-profile-overrides-config-profile
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--config"
             (fixture-path "config/explicit/profile-strict.json")
             "--profile"
             "advisory"
             (fixture-path "findings/nesting-depth-profile-default.lisp")))
    (is (= 0 exit-code))
    (is (string= "" stdout))
    (is (string= "" stderr))))

(test main-cli-threshold-override-wins-after-profile
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--profile"
             "advisory"
             "--max-nesting-depth"
             "4"
             (fixture-path "findings/nesting-depth.lisp")))
    (is (= 1 exit-code))
    (is (string= "" stderr))
    (is (search "[nesting-depth]" stdout))
    (is (search "threshold warning=4 error=8" stdout))))

(test main-rejects-invalid-configs
  (flet ((assert-invalid-config (config-relative-path expected-fragment)
           (multiple-value-bind (exit-code stdout stderr)
               (run-main-captured
                (list "--config"
                      (fixture-path config-relative-path)
                      (fixture-path "findings/dense-branch.lisp")))
             (is (= 2 exit-code))
             (is (string= "" stdout))
             (is (search expected-fragment stderr)))))
    (assert-invalid-config "config/invalid/malformed.json" "malformed JSON")
    (assert-invalid-config "config/invalid/unknown-key.json" "unknown key")
    (assert-invalid-config "config/invalid/bad-value.json" "must be a non-negative integer")
    (assert-invalid-config "config/invalid/bad-profile.json" "invalid explicit config.profile")
    (assert-invalid-config "config/invalid/overrides-not-array.json"
                           "explicit config.overrides must be an array")
    (assert-invalid-config "config/invalid/overrides-empty-paths.json"
                           "explicit config.overrides[0].paths must be a non-empty array of glob strings")
    (assert-invalid-config "config/invalid/overrides-no-settings.json"
                           "explicit config.overrides[0] has no settings")
    (assert-invalid-config "config/invalid/overrides-unknown-key.json"
                           "unknown key \"format\" in explicit config.overrides[0]")
    (assert-invalid-config "config/invalid/overrides-bad-profile.json"
                           "invalid explicit config.overrides[0].profile")
    (assert-invalid-config "config/invalid/overrides-definers.json"
                           "definers apply to the whole run")
    (assert-invalid-config "config/invalid/bad-definer.json"
                           "rules.duplicate-definition.definers.define-route.key[0] must be a positive argument number")))

(defun duplicate-items (output)
  (remove "duplicate-definition" (json-output-items output)
          :test-not #'equal
          :key (lambda (item) (json-object-field item "rule_id"))))

(defun duplicate-messages (output)
  (mapcar (lambda (item) (json-object-field item "message"))
          (duplicate-items output)))

(test main-reports-duplicate-definitions-across-files
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format" "json" (fixture-path "duplicates/across")))
    (let ((items (duplicate-items stdout)))
      (is (= 1 exit-code))
      (is (string= "" stderr))
      (is (= 3 (length items)))
      (is (every (lambda (item)
                   (and (equal "error" (json-object-field item "severity"))
                        (search "reports.lisp" (json-object-field item "path"))
                        (= 2 (length (clint::json-array-items
                                      (json-object-field item "locations"))))))
                 items))
      (is (equal '("function shop::order-total" "variable shop::*tax-rate*"
                   "function shop::print-order")
                 (mapcar (lambda (message) (subseq message 0 (search " is defined" message)))
                         (duplicate-messages stdout))))
      (is (search "is defined 2 times: " (first (duplicate-messages stdout))))
      (is (equal (fixture-namestring "duplicates/across/orders.lisp")
                 (json-object-field
                  (first (clint::json-array-items
                          (json-object-field (first items) "locations")))
                  "path"))))))

(test main-reports-duplicate-definitions-within-one-file
  (multiple-value-bind (exit-code stdout)
      (run-main-captured
       (list "--format" "json" (fixture-path "duplicates/within.lisp")))
    (is (= 1 exit-code))
    ;; defstruct and defclass POINT clash, and HELPER is defined in an
    ;; EVAL-WHEN and in a PROGN; the two DEFMETHODs and the #+ alternative
    ;; are not duplicates.
    (is (equal '("type within-demo::point" "function within-demo::helper")
               (mapcar (lambda (message) (subseq message 0 (search " is defined" message)))
                       (duplicate-messages stdout))))))

(test main-reports-duplicates-of-configured-definers
  (multiple-value-bind (exit-code stdout)
      (run-main-captured
       (list "--format" "json"
             "--config" (fixture-path "duplicates/custom/clint.json")
             (fixture-path "duplicates/custom/routes.lisp")))
    (is (= 1 exit-code))
    (is (equal '("route get \"/login\"" "tab web::kanban")
               (mapcar (lambda (message) (subseq message 0 (search " is defined" message)))
                       (duplicate-messages stdout)))))
  (multiple-value-bind (exit-code stdout)
      (run-main-captured
       (list "--format" "json" (fixture-path "duplicates/custom/routes.lisp")))
    (is (= 0 exit-code))
    (is (null (duplicate-items stdout)))))

(test main-can-disable-duplicate-definition
  (multiple-value-bind (exit-code stdout)
      (run-main-captured
       (list "--format" "json" "--fail-on" "error"
             "--disable" "duplicate-definition"
             (fixture-path "duplicates/within.lisp")))
    (is (= 0 exit-code))
    (is (null (duplicate-items stdout)))))

(test main-finds-no-duplicate-definitions-in-clint-source
  (multiple-value-bind (exit-code stdout)
      (run-main-captured
       (list "--format" "json" "--fail-on" "none" (repo-path "src/")))
    (is (= 0 exit-code))
    (is (null (duplicate-items stdout)))))

(defun scoped-nesting-paths (stdout)
  (mapcar (lambda (item) (file-namestring (json-object-field item "path")))
          (remove "nesting-depth" (json-output-items stdout)
                  :test-not #'equal
                  :key (lambda (item) (json-object-field item "rule_id")))))

(test main-applies-path-scoped-profile
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format" "json"
             "--config" (fixture-path "scoped/clint.json")
             (fixture-path "scoped/src/orders.lisp")
             (fixture-path "scoped/tests/orders-test.lisp")))
    (is (= 1 exit-code))
    (is (string= "" stderr))
    ;; The same depth-6 code warns under src/ but not under the tests profile.
    (is (equal '("orders.lisp") (scoped-nesting-paths stdout)))))

(test main-keeps-global-behavior-without-overrides
  (multiple-value-bind (exit-code stdout)
      (run-main-captured
       (list "--format" "json"
             (fixture-path "scoped/src/orders.lisp")
             (fixture-path "scoped/tests/orders-test.lisp")))
    (is (= 1 exit-code))
    (is (equal '("orders.lisp" "orders-test.lisp") (scoped-nesting-paths stdout)))))

(test main-cli-flags-win-over-path-scoped-overrides
  (multiple-value-bind (exit-code stdout)
      (run-main-captured
       (list "--format" "json"
             "--config" (fixture-path "scoped/clint.json")
             "--max-nesting-depth" "5"
             (fixture-path "scoped/tests/orders-test.lisp")))
    (is (= 1 exit-code))
    (is (equal '("orders-test.lisp") (scoped-nesting-paths stdout)))))

(test main-applies-path-scoped-fail-on
  (multiple-value-bind (exit-code stdout)
      (run-main-captured
       (list "--format" "json"
             "--config" (fixture-path "scoped/clint.json")
             (fixture-path "scoped/legacy/old-orders.lisp")))
    ;; Reported, but legacy/ never fails the run.
    (is (= 0 exit-code))
    (is (equal '("old-orders.lisp") (scoped-nesting-paths stdout))))
  (multiple-value-bind (exit-code)
      (run-main-captured
       (list "--config" (fixture-path "scoped/clint.json")
             (fixture-path "scoped/legacy/old-orders.lisp")
             (fixture-path "scoped/src/orders.lisp")))
    (is (= 1 exit-code))))

(test main-accepts-tests-profile
  (multiple-value-bind (exit-code stdout)
      (run-main-captured
       (list "--profile" "tests" (fixture-path "scoped/src/orders.lisp")))
    (is (= 0 exit-code))
    (is (string= "" stdout))))

;;; Baselines

(defun call-with-baseline-sandbox (thunk)
  "Call THUNK with a fresh directory holding a copy of summary/ranking.lisp."
  (let ((directory (uiop:ensure-directory-pathname
                    (merge-pathnames (format nil "clint-baseline-~36R/" (random (expt 36 8)))
                                     (uiop:temporary-directory)))))
    (ensure-directories-exist directory)
    (unwind-protect
         (progn
           (uiop:copy-file (fixture-path "summary/ranking.lisp")
                           (merge-pathnames "ranking.lisp" directory))
           (funcall thunk directory))
      (uiop:delete-directory-tree directory :validate t))))

(defun sandbox-file (directory name)
  (namestring (merge-pathnames name directory)))

(defun edit-sandbox-source (directory function)
  "Replace ranking.lisp in DIRECTORY with FUNCTION applied to its text."
  (let* ((path (sandbox-file directory "ranking.lisp"))
         (text (uiop:read-file-string path)))
    (with-open-file (stream path :direction :output :if-exists :supersede)
      (write-string (funcall function text) stream))))

(defun run-with-baseline (directory &rest extra)
  (run-main-captured (append (list "--baseline" (sandbox-file directory "baseline.json"))
                             extra
                             (list (sandbox-file directory "ranking.lisp")))))

(test main-writes-and-applies-a-baseline
  (call-with-baseline-sandbox
   (lambda (directory)
     (multiple-value-bind (exit-code stdout stderr)
         (run-main-captured (list "--write-baseline" (sandbox-file directory "baseline.json")
                                  (sandbox-file directory "ranking.lisp")))
       (is (= 0 exit-code))
       (is (string= "" stdout))
       (is (search "wrote a baseline of 5 findings" stderr)))
     (let* ((baseline (parse-json-output
                       (uiop:read-file-string (sandbox-file directory "baseline.json"))))
            (first-entry (first (clint::json-array-items
                                 (json-object-field baseline "findings")))))
       (is (equal 1 (json-object-field baseline "version")))
       (is (equal "ranking.lisp" (json-object-field first-entry "path"))))
     (multiple-value-bind (exit-code stdout stderr) (run-with-baseline directory)
       (is (= 0 exit-code))
       (is (string= "" stdout))
       (is (search "5 known findings in baseline" stderr))))))

(test main-baseline-ignores-moved-code
  (call-with-baseline-sandbox
   (lambda (directory)
     (run-main-captured (list "--write-baseline" (sandbox-file directory "baseline.json")
                              (sandbox-file directory "ranking.lisp")))
     (edit-sandbox-source directory
                          (lambda (text)
                            (format nil ";;; Moved down by a header.~%~%~%~A" text)))
     (is (= 0 (run-with-baseline directory))))))

(test main-baseline-reports-new-findings
  (call-with-baseline-sandbox
   (lambda (directory)
     (run-main-captured (list "--write-baseline" (sandbox-file directory "baseline.json")
                              (sandbox-file directory "ranking.lisp")))
     (edit-sandbox-source directory
                          (lambda (text)
                            (format nil "~A~%(defun another-warning (value)~%  (render (finalize (normalize (trim value)))))~%"
                                    text)))
     (multiple-value-bind (exit-code stdout stderr)
         (run-with-baseline directory "--format" "json")
       (let ((items (json-output-items stdout)))
         (is (= 1 exit-code))
         (is (= 1 (length items)))
         (is (equal "another-warning" (json-object-field (first items) "definition_name")))
         (is (search "5 known findings" stderr)))))))

(test main-baseline-reports-worse-severity
  (call-with-baseline-sandbox
   (lambda (directory)
     (run-main-captured (list "--write-baseline" (sandbox-file directory "baseline.json")
                              (sandbox-file directory "ranking.lisp")))
     ;; one-warning's call chain grows: still one finding, but now
     ;; nesting-depth errors too.
     (edit-sandbox-source directory
                          (lambda (text)
                            (let ((old "(render (finalize (normalize (trim value)))))")
                                  (position (search "(defun one-warning" text)))
                              (concatenate 'string
                                           (subseq text 0 position)
                                           (substitute-string-once
                                            (subseq text position) old
                                            "(a (b (c (d (e (f (g (h value)))))))))")))))
     (multiple-value-bind (exit-code stdout) (run-with-baseline directory "--format" "json")
       (is (= 1 exit-code))
       (is (find "error" (json-output-items stdout)
                 :test #'equal
                 :key (lambda (item) (json-object-field item "severity"))))))))

(test main-baseline-accepts-unnamed-entries-for-named-findings
  ;; Baselines written before backlog 020 recorded findings inside a test
  ;; with an empty definition name. They still count, but only as many as
  ;; were recorded for that file, rule and severity.
  (call-with-baseline-sandbox
   (lambda (directory)
     (let ((test-source (uiop:read-file-string
                         (fixture-path "findings/test-framework-deep-logic.lisp")))
           (baseline (sandbox-file directory "baseline.json")))
       (edit-sandbox-source directory (constantly test-source))
       (run-main-captured (list "--write-baseline" baseline
                                (sandbox-file directory "ranking.lisp")))
       (let ((text (uiop:read-file-string baseline)))
         (with-open-file (stream baseline :direction :output :if-exists :supersede)
           (write-string (substitute-all text "\"every-order-has-a-priced-line\""
                                         "\"\"")
                         stream)))
       (multiple-value-bind (exit-code stdout stderr) (run-with-baseline directory)
         (is (= 0 exit-code))
         (is (string= "" stdout))
         (is (search "3 known findings in baseline" stderr)))
       ;; A second, renamed copy of the test brings three more findings: the
       ;; unnamed entries are used up, so they are new.
       (edit-sandbox-source
        directory
        (lambda (text)
          (format nil "~A~%~A" text
                  (substitute-all text "every-order-has-a-priced-line"
                                  "every-order-has-a-line"))))
       (multiple-value-bind (exit-code stdout) (run-with-baseline directory
                                                                  "--format" "json")
         (let ((items (json-output-items stdout)))
           (is (= 1 exit-code))
           (is (= 3 (length items)))
           (is (every (lambda (item)
                        (equal "every-order-has-a-line"
                               (json-object-field item "definition_name")))
                      items))))))))

(test main-baseline-keeps-unnamed-entries-from-defun-findings
  ;; Only findings inside a test may use an empty-name entry. Entries left
  ;; by a top-level form outside any definition do not hide a defun's.
  (call-with-baseline-sandbox
   (lambda (directory)
     (let ((test-source (uiop:read-file-string
                         (fixture-path "findings/test-framework-deep-logic.lisp")))
           (baseline (sandbox-file directory "baseline.json")))
       (edit-sandbox-source
        directory
        (constantly (substitute-all test-source
                                    "(test every-order-has-a-priced-line"
                                    "(progn")))
       (run-main-captured (list "--write-baseline" baseline
                                (sandbox-file directory "ranking.lisp")))
       (let ((entries (clint::json-array-items
                       (json-object-field
                        (parse-json-output (uiop:read-file-string baseline))
                        "findings"))))
         (is (plusp (length entries)))
         (is (every (lambda (entry)
                      (equal "" (json-object-field entry "definition_name")))
                    entries)))
       (edit-sandbox-source
        directory
        (constantly (substitute-all test-source
                                    "(test every-order-has-a-priced-line"
                                    "(defun every-order-has-a-priced-line ()")))
       (multiple-value-bind (exit-code stdout stderr)
           (run-with-baseline directory "--format" "json")
         (let ((items (json-output-items stdout)))
           (is (= 1 exit-code))
           (is (plusp (length items)))
           (is (every (lambda (item)
                        (equal "every-order-has-a-priced-line"
                               (json-object-field item "definition_name")))
                      items))
           (is (null (search "known finding" stderr)))))))))

(defun substitute-all (text old new)
  (loop with start = 0
        for position = (search old text :start2 start)
        while position
        do (setf text (concatenate 'string (subseq text 0 position) new
                                   (subseq text (+ position (length old))))
                 start (+ position (length new)))
        finally (return text)))

(defun substitute-string-once (text old new)
  (let ((position (search old text)))
    (concatenate 'string (subseq text 0 position) new
                 (subseq text (+ position (length old))))))

(test main-rejects-bad-baseline-usage
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured (list "--baseline" (fixture-path "config/invalid/bad-baseline.json")
                               (fixture-path "summary/ranking.lisp")))
    (is (= 2 exit-code))
    (is (string= "" stdout))
    (is (search "count must be a positive integer" stderr)))
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured (list "--baseline" "a.json" "--write-baseline" "b.json"
                               (fixture-path "summary/ranking.lisp")))
    (is (= 2 exit-code))
    (is (string= "" stdout))
    (is (search "use either --baseline or --write-baseline" stderr))))

(test main-rejects-missing-explicit-config
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--config"
             "tests/fixtures/config/missing.json"
             (fixture-path "findings/dense-branch.lisp")))
    (is (= 2 exit-code))
    (is (string= "" stdout))
    (is (search "unable to load explicit config" stderr))))

(test main-rejects-summary-when-config-selects-grouped-text
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--summary"
             "--config"
             (fixture-path "config/explicit/grouped-text.json")
             (fixture-path "findings/dense-branch.lisp")))
    (is (= 2 exit-code))
    (is (string= "" stdout))
    (is (search "summary mode does not support grouped-text output" stderr))))

(test main-rejects-missing-input-paths
  (multiple-value-bind (missing-exit missing-stdout missing-stderr)
      (run-main-captured (list "tests/fixtures/missing-file.lisp"))
    (is (= 2 missing-exit))
    (is (string= "" missing-stdout))
    (is (search "input path not found" missing-stderr))))

(test analyzer-entrypoint-resolves-clean-fixture
  (let* ((result (clint/analyzer:analyze-file (fixture-path "clean/minimal.lisp")))
         (forms (clint/analyzer:analysis-result-forms result))
         (first-form (first forms))
         (span (clint/analyzer:parsed-form-span first-form)))
    (is (clint/analyzer:analysis-result-p result))
    (is (equal (fixture-namestring "clean/minimal.lisp")
               (clint/analyzer:analysis-result-path result)))
    (is (not (clint/analyzer:analysis-result-parse-failed-p result)))
    (is (null (clint/analyzer:analysis-result-diagnostics result)))
    (is (= 1 (length forms)))
    (is (typep (clint/analyzer:parsed-form-cst first-form) 'cst:cst))
    (is (= 1 (clint/analyzer:source-span-start-line span)))
    (is (= 1 (clint/analyzer:source-span-start-column span)))
    (is (integerp (clint/analyzer:source-span-end-line span)))
    (is (integerp (clint/analyzer:source-span-end-column span)))))

(test analyzer-entrypoint-parses-multiple-top-level-forms
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "clean/multiple-forms.lisp")))
         (forms (clint/analyzer:analysis-result-forms result))
         (first-span (clint/analyzer:parsed-form-span (first forms)))
         (second-span (clint/analyzer:parsed-form-span (second forms))))
    (is (not (clint/analyzer:analysis-result-parse-failed-p result)))
    (is (null (clint/analyzer:analysis-result-diagnostics result)))
    (is (= 2 (length forms)))
    (is (= 1 (clint/analyzer:source-span-start-line first-span)))
    (is (= 1 (clint/analyzer:source-span-start-column first-span)))
    (is (= 4 (clint/analyzer:source-span-start-line second-span)))
    (is (= 1 (clint/analyzer:source-span-start-column second-span)))))

(test analyzer-entrypoint-tolerates-unloaded-package-qualified-symbols
  (let* ((result (clint/analyzer:analyze-file (repo-path "dev.lisp")))
         (forms (clint/analyzer:analysis-result-forms result)))
    (is (equal (repo-namestring "dev.lisp")
               (clint/analyzer:analysis-result-path result)))
    (is (not (clint/analyzer:analysis-result-parse-failed-p result)))
    (is (null (clint/analyzer:analysis-result-diagnostics result)))
    (is (= 6 (length forms)))))

(test analyzer-entrypoint-emits-dense-branch-diagnostic
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/dense-branch.lisp")))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result))
         (diagnostic (find-diagnostic "dense-branch" diagnostics))
         (span (clint/analyzer:analysis-diagnostic-span diagnostic)))
    (is (not (clint/analyzer:analysis-result-parse-failed-p result)))
    (is (= 1 (length diagnostics)))
    (is (not (null diagnostic)))
    (is (eq :warning (clint/analyzer:analysis-diagnostic-severity diagnostic)))
    (is (= 3 (clint/analyzer:source-span-start-line span)))
    (is (= 5 (clint/analyzer:source-span-start-column span)))
    (is (equal "dense-branch-demo"
               (clint/analyzer:analysis-diagnostic-definition-name diagnostic)))
    (is (equal '(:lines 9 :forms 9)
               (clint/analyzer:analysis-diagnostic-measured diagnostic)))
    (is (equal '(:lines 12 :forms 8)
               (clint/analyzer:analysis-diagnostic-threshold diagnostic)))))

(test analyzer-entrypoint-emits-inline-call-chain-diagnostic
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/inline-call-chain.lisp")))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result))
         (diagnostic (find-diagnostic "inline-call-chain" diagnostics))
         (span (clint/analyzer:analysis-diagnostic-span diagnostic)))
    (is (not (clint/analyzer:analysis-result-parse-failed-p result)))
    (is (= 1 (length diagnostics)))
    (is (not (null diagnostic)))
    (is (eq :warning (clint/analyzer:analysis-diagnostic-severity diagnostic)))
    (is (= 2 (clint/analyzer:source-span-start-line span)))
    (is (= 3 (clint/analyzer:source-span-start-column span)))
    (is (equal "inline-call-chain-demo"
               (clint/analyzer:analysis-diagnostic-definition-name diagnostic)))
    (is (equal '(:depth 4)
               (clint/analyzer:analysis-diagnostic-measured diagnostic)))
    (is (equal '(:depth 3)
               (clint/analyzer:analysis-diagnostic-threshold diagnostic)))))

(test analyzer-entrypoint-emits-definition-length-diagnostic
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/definition-length-warning.lisp")))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result))
         (diagnostic (find-diagnostic "definition-length" diagnostics))
         (span (clint/analyzer:analysis-diagnostic-span diagnostic)))
    (is (not (clint/analyzer:analysis-result-parse-failed-p result)))
    (is (= 1 (length diagnostics)))
    (is (not (null diagnostic)))
    (is (eq :warning (clint/analyzer:analysis-diagnostic-severity diagnostic)))
    (is (= 1 (clint/analyzer:source-span-start-line span)))
    (is (= 1 (clint/analyzer:source-span-start-column span)))
    (is (= 31 (clint/analyzer:source-span-end-line span)))
    (is (equal "definition-length-warning-demo"
               (clint/analyzer:analysis-diagnostic-definition-name diagnostic)))
    (is (equal '(:lines 31)
               (clint/analyzer:analysis-diagnostic-measured diagnostic)))
    (is (equal '(:warning 30 :error 50)
               (clint/analyzer:analysis-diagnostic-threshold diagnostic)))))

(test analyzer-entrypoint-counts-defmacro-as-function-like-definition
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/definition-length-defmacro.lisp")
                  :definition-length-warning-threshold 4
                  :definition-length-error-threshold 10))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result))
         (diagnostic (find-diagnostic "definition-length" diagnostics)))
    (is (= 1 (length diagnostics)))
    (is (not (null diagnostic)))
    (is (eq :warning (clint/analyzer:analysis-diagnostic-severity diagnostic)))
    (is (equal '(:lines 5)
               (clint/analyzer:analysis-diagnostic-measured diagnostic)))))

(test analyzer-entrypoint-escalates-definition-length-to-error
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/definition-length-warning.lisp")
                  :definition-length-warning-threshold 10
                  :definition-length-error-threshold 20))
         (diagnostic (find-diagnostic
                      "definition-length"
                      (clint/analyzer:analysis-result-diagnostics result))))
    (is (eq :error (clint/analyzer:analysis-diagnostic-severity diagnostic)))
    (is (equal '(:warning 10 :error 20)
               (clint/analyzer:analysis-diagnostic-threshold diagnostic)))))

(test analyzer-entrypoint-attaches-definition-name-to-enclosed-diagnostics
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/overlapping-rules.lisp")))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result)))
    (is (= 2 (length diagnostics)))
    (is (every (lambda (diagnostic)
                 (equal "overlapping-demo"
                        (clint/analyzer:analysis-diagnostic-definition-name
                         diagnostic)))
               diagnostics))))

(test analyzer-entrypoint-leaves-definition-name-nil-outside-top-level-definition
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/grouped-text-mixed-context.lisp")))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result))
         (outside-diagnostic (find-diagnostic "dense-branch" diagnostics))
         (inner-diagnostic (find-diagnostic "inline-call-chain" diagnostics)))
    (is (= 3 (length diagnostics)))
    (is (null (clint/analyzer:analysis-diagnostic-definition-name
               outside-diagnostic)))
    (is (equal "grouped-context-demo"
               (clint/analyzer:analysis-diagnostic-definition-name
                inner-diagnostic)))))

(test analyzer-entrypoint-distinguishes-same-named-defmethods-by-definition-span
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/duplicate-defmethod-inline-call.lisp")))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result))
         (first-definition-span
           (clint/analyzer::analysis-diagnostic-definition-span
            (first diagnostics)))
         (second-definition-span
           (clint/analyzer::analysis-diagnostic-definition-span
            (second diagnostics))))
    (is (= 2 (length diagnostics)))
    (is (equal '("render-item" "render-item")
               (mapcar #'clint/analyzer:analysis-diagnostic-definition-name
                       diagnostics)))
    (is (/= (clint/analyzer:source-span-start-line first-definition-span)
            (clint/analyzer:source-span-start-line second-definition-span)))))

(test analyzer-entrypoint-default-profile-suppresses-shallower-nesting
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/overlapping-rules.lisp")))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result)))
    (is (null (find-diagnostic "nesting-depth" diagnostics)))))

(test analyzer-entrypoint-default-profile-emits-nesting-depth-diagnostic
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/nesting-depth.lisp")))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result))
         (diagnostic (find-diagnostic "nesting-depth" diagnostics))
         (span (clint/analyzer:analysis-diagnostic-span diagnostic)))
    (is (= 1 (length diagnostics)))
    (is (not (null diagnostic)))
    (is (eq :warning (clint/analyzer:analysis-diagnostic-severity diagnostic)))
    (is (= 8 (clint/analyzer:source-span-start-line span)))
    (is (= 17 (clint/analyzer:source-span-start-column span)))
    (is (equal '(:depth 6 :deepest 6 :locations 1)
               (clint/analyzer:analysis-diagnostic-measured diagnostic)))
    (is (equal '(:warning 5 :error 7)
               (clint/analyzer:analysis-diagnostic-threshold diagnostic)))))

(test analyzer-entrypoint-emits-nesting-depth-diagnostic-with-strict-thresholds
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/nesting-depth.lisp")
                  :nesting-depth-warning-threshold 4
                  :nesting-depth-error-threshold 6))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result))
         (diagnostic (find-diagnostic "nesting-depth" diagnostics))
         (span (clint/analyzer:analysis-diagnostic-span diagnostic)))
    (is (= 1 (length diagnostics)))
    (is (not (null diagnostic)))
    (is (eq :warning (clint/analyzer:analysis-diagnostic-severity diagnostic)))
    (is (= 7 (clint/analyzer:source-span-start-line span)))
    (is (= 15 (clint/analyzer:source-span-start-column span)))
    (is (equal '(:depth 5 :deepest 6 :locations 1)
               (clint/analyzer:analysis-diagnostic-measured diagnostic)))
    (is (equal '(:warning 4 :error 6)
               (clint/analyzer:analysis-diagnostic-threshold diagnostic)))))

(defun strict-nesting-diagnostics (relative-path)
  (diagnostics-for-rule
   "nesting-depth"
   (clint/analyzer:analysis-result-diagnostics
    (clint/analyzer:analyze-file (fixture-path relative-path)
                                 :nesting-depth-warning-threshold 4
                                 :nesting-depth-error-threshold 6))))

(test analyzer-entrypoint-discounts-wrapper-and-binding-forms
  ;; Eleven wrapper and binding forms deep, but only two levels of logic.
  (is (null (strict-nesting-diagnostics "clean/wrapper-forms.lisp"))))

(test analyzer-entrypoint-does-not-count-markup-as-nesting
  (is (null (strict-nesting-diagnostics "clean/markup-nesting.lisp"))))

(test analyzer-entrypoint-counts-logic-inside-markup
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/markup-logic-nesting.lisp")))
         (diagnostics (diagnostics-for-rule
                       "nesting-depth"
                       (clint/analyzer:analysis-result-diagnostics result))))
    (is (not (null diagnostics)))
    (is (equal "markup-logic-page"
               (clint/analyzer:analysis-diagnostic-definition-name
                (first diagnostics))))))

(test analyzer-entrypoint-treats-test-definitions-and-assertions-as-roots
  ;; FiveAM, Parachute and rove definitions, assertions and TESTING groups:
  ;; at most four levels of logic, so clean under strict.
  (is (null (strict-nesting-diagnostics "clean/test-framework-forms.lisp"))))

(test analyzer-entrypoint-counts-logic-inside-test-definitions
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/test-framework-deep-logic.lisp")))
         (diagnostics (diagnostics-for-rule
                       "nesting-depth"
                       (clint/analyzer:analysis-result-diagnostics result)))
         (error-diagnostic (find :error diagnostics
                                 :key #'clint/analyzer:analysis-diagnostic-severity)))
    (is (= 2 (length diagnostics)))
    (is (not (null error-diagnostic)))
    (is (= 9 (getf (clint/analyzer:analysis-diagnostic-measured error-diagnostic)
                   :deepest)))
    (is (search "(9 levels): every > lambda > when > some > lambda > and"
                (clint/analyzer:analysis-diagnostic-explanation
                 error-diagnostic)))
    ;; Findings inside a test name that test (backlog 020).
    (is (equal "every-order-has-a-priced-line"
               (clint/analyzer:analysis-diagnostic-definition-name
                error-diagnostic)))))

(test analyzer-entrypoint-names-findings-inside-test-definitions
  ;; Every test definition shape names its findings; FiveAM's
  ;; (name :suite suite) is named by its head.
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "clean/test-framework-forms.lisp")
                  :definition-length-warning-threshold 1
                  :definition-length-error-threshold 50))
         (lengths (diagnostics-for-rule
                   "definition-length"
                   (clint/analyzer:analysis-result-diagnostics result))))
    (is (equal '("parses-a-single-header" "rejects-empty-input"
                 "counts-every-item" "parachute-checks" "rove-checks")
               (mapcar #'clint/analyzer:analysis-diagnostic-definition-name
                       lengths)))
    (is (equal '(:lines 4)
               (clint/analyzer:analysis-diagnostic-measured (first lengths))))))

(defun nesting-diagnostics-for-string (source warning-threshold error-threshold)
  (let ((index (clint/analyzer::build-source-index source)))
    (clint/analyzer::nesting-depth-diagnostics-for-forms
     "inline"
     index
     (clint/analyzer::parse-top-level-forms "inline" index source)
     warning-threshold
     error-threshold)))

(test analyzer-entrypoint-walks-every-binding-and-local-function
  ;; The local function body sits one level down, so g's body reaches depth 5.
  ;; Before the nesting rework the first binding of LABELS/LET was skipped.
  (let ((diagnostics (nesting-diagnostics-for-string
                      "(defun f () (labels ((g () (a (b (c (d 1)))))) (g)))"
                      4 6)))
    (is (= 1 (length diagnostics)))
    (is (equal '(:depth 5 :deepest 5 :locations 1)
               (clint/analyzer:analysis-diagnostic-measured
                (first diagnostics))))))

(test analyzer-entrypoint-measures-test-bodies-like-defun-bodies
  ;; The same four levels of logic pass in a DEFUN and in a TEST with IS.
  (is (null (nesting-diagnostics-for-string
             "(defun f () (a (b (c (d 1)))))" 4 6)))
  (is (null (nesting-diagnostics-for-string
             "(test f (is (a (b (c (d 1))))))" 4 6)))
  (is (null (nesting-diagnostics-for-string
             "(def-test f (:suite s) (is (a (b (c (d 1))))))" 4 6)))
  (is (null (nesting-diagnostics-for-string
             "(define-test f :parent s (true (a (b (c (d 1))))))" 4 6)))
  ;; Parachute and prove also accept string names.
  (is (null (nesting-diagnostics-for-string
             "(define-test \"f\" :parent s (true (a (b (c (d 1))))))" 4 6)))
  ;; A form named TEST without a definition name is an ordinary call.
  (let ((diagnostics (nesting-diagnostics-for-string
                      "(defun f () (test \"x\" (a (b (c (d 1))))))" 4 6)))
    (is (= 1 (length diagnostics)))
    (is (equal '(:depth 5 :deepest 5 :locations 1)
               (clint/analyzer:analysis-diagnostic-measured
                (first diagnostics))))))

(test analyzer-entrypoint-collapses-nesting-findings-per-definition
  ;; Four sibling branches each cross the warning threshold, and one of them
  ;; goes on to cross the error threshold: one warning and one error remain.
  (let* ((diagnostics (diagnostics-for-rule
                       "nesting-depth"
                       (clint/analyzer:analysis-result-diagnostics
                        (clint/analyzer:analyze-file
                         (fixture-path "findings/nesting-collapse.lisp")))))
         (warning (find :warning diagnostics
                        :key #'clint/analyzer:analysis-diagnostic-severity))
         (error-diagnostic (find :error diagnostics
                                 :key #'clint/analyzer:analysis-diagnostic-severity)))
    (is (= 2 (length diagnostics)))
    (is (equal '(:depth 6 :deepest 8 :locations 4)
               (clint/analyzer:analysis-diagnostic-measured warning)))
    (is (search "4 forms in this definition cross the threshold, at lines 6, 7, 8, 9."
                (clint/analyzer:analysis-diagnostic-explanation warning)))
    (is (search "Deepest path (8 levels): when > dolist > case > when > if > render > format > string-upcase."
                (clint/analyzer:analysis-diagnostic-explanation warning)))
    (is (equal '(:depth 8 :deepest 8 :locations 1)
               (clint/analyzer:analysis-diagnostic-measured error-diagnostic)))
    (is (search "flatten the nested conditionals"
                (clint/analyzer:analysis-diagnostic-suggestion warning)))))

(test analyzer-entrypoint-suggests-naming-an-inner-lambda
  (let ((diagnostic (first (nesting-diagnostics-for-string
                            "(defun f (xs) (when xs (mapcar (lambda (x) (a (b (c x)))) xs)))"
                            4 6))))
    (is (search "give the inner LAMBDA"
                (clint/analyzer:analysis-diagnostic-suggestion diagnostic)))))

(test analyzer-entrypoint-escalates-nesting-depth-to-error
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/nesting-depth.lisp")
                  :nesting-depth-warning-threshold 4
                  :nesting-depth-error-threshold 4))
         (diagnostic (find-diagnostic
                      "nesting-depth"
                      (clint/analyzer:analysis-result-diagnostics result))))
    (is (eq :error (clint/analyzer:analysis-diagnostic-severity diagnostic)))
    (is (equal '(:warning 4 :error 4)
               (clint/analyzer:analysis-diagnostic-threshold diagnostic)))))

(test analyzer-entrypoint-keeps-overlapping-diagnostics-sorted
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/overlapping-rules.lisp")
                  :nesting-depth-warning-threshold 8
                  :nesting-depth-error-threshold 10))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result))
         (first-diagnostic (first diagnostics))
         (second-diagnostic (second diagnostics))
         (first-span (clint/analyzer:analysis-diagnostic-span first-diagnostic))
         (second-span (clint/analyzer:analysis-diagnostic-span second-diagnostic)))
    (is (= 2 (length diagnostics)))
    (is (equal "dense-branch"
               (clint/analyzer:analysis-diagnostic-rule-id first-diagnostic)))
    (is (equal "inline-call-chain"
               (clint/analyzer:analysis-diagnostic-rule-id second-diagnostic)))
    (is (= 3 (clint/analyzer:source-span-start-line first-span)))
    (is (= 5 (clint/analyzer:source-span-start-column first-span)))
    (is (= 9 (clint/analyzer:source-span-start-line second-span)))
    (is (= 5 (clint/analyzer:source-span-start-column second-span)))))

(test analyzer-entrypoint-sorts-overlapping-definition-and-nesting-diagnostics
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/definition-and-nesting-overlap.lisp")))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result)))
    (is (= 2 (length diagnostics)))
    (is (equal '("definition-length" "nesting-depth")
               (mapcar #'clint/analyzer:analysis-diagnostic-rule-id
                       diagnostics)))))

(test analyzer-entrypoint-accepts-rule-threshold-keywords
  (let ((result (clint/analyzer:analyze-file
                 (fixture-path "findings/overlapping-rules.lisp")
                 :max-branch-forms 10
                 :max-inline-call-depth 4
                 :nesting-depth-warning-threshold 8
                 :nesting-depth-error-threshold 10)))
    (is (null (clint/analyzer:analysis-result-diagnostics result)))))

(test analyzer-entrypoint-accepts-definition-and-nesting-threshold-keywords
  (let ((result (clint/analyzer:analyze-file
                 (fixture-path "findings/definition-and-nesting-overlap.lisp")
                 :definition-length-warning-threshold 40
                 :definition-length-error-threshold 60
                 :nesting-depth-warning-threshold 6
                 :nesting-depth-error-threshold 8)))
    (is (null (clint/analyzer:analysis-result-diagnostics result)))))

(test analyzer-entrypoint-skips-ambiguous-macro-heavy-forms
  (let ((result (clint/analyzer:analyze-file
                 (fixture-path "clean/macro-heavy-skip.lisp"))))
    (is (null (clint/analyzer:analysis-result-diagnostics result)))))

(test analyzer-entrypoint-skips-quoted-nesting-forms
  (let ((result (clint/analyzer:analyze-file
                 (fixture-path "clean/quoted-nesting-skip.lisp"))))
    (is (null (diagnostics-for-rule
               "nesting-depth"
               (clint/analyzer:analysis-result-diagnostics result))))))

(test analyzer-entrypoint-returns-deterministic-parse-diagnostic
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "parse-errors/partial-then-broken.lisp")))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result))
         (diagnostic (first diagnostics))
         (span (clint/analyzer:analysis-diagnostic-span diagnostic)))
    (is (clint/analyzer:analysis-result-parse-failed-p result))
    (is (eq :parse (clint/analyzer:analysis-result-failure-type result)))
    (is (null (clint/analyzer:analysis-result-forms result)))
    (is (= 1 (length diagnostics)))
    (is (equal (fixture-namestring "parse-errors/partial-then-broken.lisp")
               (clint/analyzer:analysis-diagnostic-path diagnostic)))
    (is (eq :error (clint/analyzer:analysis-diagnostic-severity diagnostic)))
    (is (eq :parse
            (clint/analyzer:analysis-diagnostic-failure-type diagnostic)))
    (is (equal "parse-error"
               (clint/analyzer:analysis-diagnostic-rule-id diagnostic)))
    (is (equal "unable to analyze file due to parse error"
               (clint/analyzer:analysis-diagnostic-message diagnostic)))
    (is (stringp (clint/analyzer:analysis-diagnostic-explanation diagnostic)))
    (is (= 7 (clint/analyzer:source-span-start-line span)))
    (is (= 1 (clint/analyzer:source-span-start-column span)))))

(test analyzer-entrypoint-returns-deterministic-reader-diagnostic
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path
                   "reader-errors/package-marker-without-symbol.lisp")))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result))
         (diagnostic (first diagnostics))
         (span (clint/analyzer:analysis-diagnostic-span diagnostic)))
    ;; Backlog 027: the reader reads past the error, so the file is not a
    ;; failed parse; the diagnostic is still a reader failure.
    (is (not (clint/analyzer:analysis-result-parse-failed-p result)))
    (is (null (clint/analyzer:analysis-result-failure-type result)))
    (is (= 1 (length (clint/analyzer:analysis-result-forms result))))
    (is (= 1 (length diagnostics)))
    (is (equal (fixture-namestring
                "reader-errors/package-marker-without-symbol.lisp")
               (clint/analyzer:analysis-diagnostic-path diagnostic)))
    (is (eq :error (clint/analyzer:analysis-diagnostic-severity diagnostic)))
    (is (eq :reader
            (clint/analyzer:analysis-diagnostic-failure-type diagnostic)))
    (is (equal "reader-error"
               (clint/analyzer:analysis-diagnostic-rule-id diagnostic)))
    (is (equal "unable to read a form due to reader error; the rest of the file was analyzed"
               (clint/analyzer:analysis-diagnostic-message diagnostic)))
    (is (stringp (clint/analyzer:analysis-diagnostic-explanation diagnostic)))
    (is (not (null span)))
    (is (typep (clint/analyzer:source-span-start-line span) 'integer))
    (is (typep (clint/analyzer:source-span-start-column span) 'integer))))

(test analyzer-keeps-analyzing-after-an-unreadable-form
  ;; Backlog 027: #?"..." needs a reader macro the analyzer does not have.
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path
                   "reader-errors/unknown-dispatch-then-nesting.lisp")))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result)))
    (is (equal '("reader-error" "nesting-depth")
               (mapcar #'clint/analyzer:analysis-diagnostic-rule-id
                       diagnostics)))
    (is (= 2 (clint/analyzer:source-span-start-line
              (clint/analyzer:analysis-diagnostic-span (first diagnostics)))))
    ;; The second #? is the same error: reported with the first.
    (is (search "dispatch macro character #. 1 more like it in this file."
                (clint/analyzer:analysis-diagnostic-explanation
                 (first diagnostics))))
    (is (equal "after-the-unreadable-form"
               (clint/analyzer:analysis-diagnostic-definition-name
                (second diagnostics))))
    ;; The definitions are still there for duplicate-definition.
    (is (equal '("greeting" "farewell" "after-the-unreadable-form")
               (mapcar #'clint/analyzer:definition-record-key
                       (clint/analyzer:analysis-result-definitions result))))))

(test analyzer-reports-each-kind-of-reader-error-once
  (is (equal '("reader-error" "reader-error")
             (rule-ids-for-source "lisp" "(list #?\"a\" #?\"b\" #?\"c\" clint:)"))))

(test analyzer-gives-up-when-the-file-ends-inside-a-form
  ;; An unbalanced file is one failure, and after an earlier reader error it
  ;; is that error which is reported: the rest may follow from it.
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path
                   "reader-errors/unknown-dispatch-then-unbalanced.lisp")))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result))
         (diagnostic (first diagnostics)))
    (is (clint/analyzer:analysis-result-parse-failed-p result))
    (is (eq :reader (clint/analyzer:analysis-result-failure-type result)))
    (is (null (clint/analyzer:analysis-result-forms result)))
    (is (= 1 (length diagnostics)))
    (is (equal "reader-error"
               (clint/analyzer:analysis-diagnostic-rule-id diagnostic)))
    (is (equal "unable to analyze file due to reader error"
               (clint/analyzer:analysis-diagnostic-message diagnostic)))
    (is (= 2 (clint/analyzer:source-span-start-line
              (clint/analyzer:analysis-diagnostic-span diagnostic))))))

(test analyzer-entrypoint-wraps-runtime-failure-into-diagnostic
  (call-with-simulated-analyzer-runtime-failure
   "clean/minimal.lisp"
   (lambda ()
     (let* ((result (clint/analyzer:analyze-file
                     (fixture-path "clean/minimal.lisp")))
            (diagnostics (clint/analyzer:analysis-result-diagnostics result))
            (diagnostic (first diagnostics)))
       (is (not (clint/analyzer:analysis-result-parse-failed-p result)))
       (is (eq :analyzer-runtime
               (clint/analyzer:analysis-result-failure-type result)))
       (is (= 1 (length diagnostics)))
       (is (equal (fixture-namestring "clean/minimal.lisp")
                  (clint/analyzer:analysis-diagnostic-path diagnostic)))
       (is (eq :error (clint/analyzer:analysis-diagnostic-severity diagnostic)))
       (is (eq :analyzer-runtime
               (clint/analyzer:analysis-diagnostic-failure-type diagnostic)))
       (is (equal "analyzer-runtime-error"
                  (clint/analyzer:analysis-diagnostic-rule-id diagnostic)))
       (is (equal "unable to analyze file due to analyzer runtime error"
                  (clint/analyzer:analysis-diagnostic-message diagnostic)))
       (is (equal "simulated analyzer runtime failure"
                  (clint/analyzer:analysis-diagnostic-explanation diagnostic)))
       (is (null (clint/analyzer:analysis-diagnostic-span diagnostic)))))))

(test analyzer-entrypoint-signals-on-missing-file
  (signals error
    (clint/analyzer:analyze-file "tests/fixtures/missing-file.lisp")))

(defun json-number-or-error (token)
  (handler-case (clint::parse-json-string token)
    (error () :error)))

(test json-parser-accepts-only-json-numbers
  ;; Backlog 034: the Lisp reader reads more numbers than JSON has.
  (is (eql 12 (json-number-or-error "12")))
  (is (eql -3 (json-number-or-error "-3")))
  (is (eql 0 (json-number-or-error "0")))
  (is (= 1.5 (json-number-or-error "1.5")))
  (is (= 1200 (json-number-or-error "1.2e3")))
  (is (= 0.5 (json-number-or-error "5E-1")))
  (dolist (token '("1/2" "1d0" "#x10" "1." ".5" "+1" "01" "1e" "1e+" "-"
                   "1.5.2" "1e999999"))
    (is (eq :error (json-number-or-error token))
        "~S was read as a JSON number" token)))

(test user-config-directory-is-appdata-or-the-xdg-config-directory
  ;; Backlog 034: there was no user config outside Windows.
  (let ((clint::*user-config-appdata-override* "/somewhere/appdata/"))
    (is (equal #p"/somewhere/appdata/clint/config.json"
               (clint::user-config-path))))
  (let ((clint::*user-config-appdata-override* nil))
    (unless (uiop:getenvp "APPDATA")
      (is (equal (merge-pathnames #p"clint/config.json"
                                  (uiop:xdg-config-home))
                 (clint::user-config-path))))))

;;; Coalton (backlog 021, 022)

(defun analyze-fixture (relative-path)
  (clint/analyzer:analysis-result-diagnostics
   (clint/analyzer:analyze-file (fixture-path relative-path))))

(defun diagnostic-rule-ids (diagnostics)
  (mapcar #'clint/analyzer:analysis-diagnostic-rule-id diagnostics))

(defun diagnostic-definition-names (rule-id diagnostics)
  (mapcar #'clint/analyzer:analysis-diagnostic-definition-name
          (diagnostics-for-rule rule-id diagnostics)))

(test analyzer-reads-read-time-evaluation-as-data
  ;; Backlog 023: #.(form) is not run, and the file is analyzed past it.
  (let ((diagnostics (analyze-fixture "findings/read-time-evaluation.lisp")))
    (is (equal '("inline-call-chain") (diagnostic-rule-ids diagnostics)))
    (is (equal '("after-read-time-forms")
               (diagnostic-definition-names "inline-call-chain"
                                            diagnostics)))))

(test analyzer-reports-dense-branch-lines-and-forms-apart
  ;; Backlog 024: nine forms on three lines.
  (let ((diagnostic (find-diagnostic
                     "dense-branch"
                     (analyze-fixture "findings/dense-branch-few-lines.lisp"))))
    (is (equal '(:lines 3 :forms 9)
               (clint/analyzer:analysis-diagnostic-measured diagnostic)))
    (is (equal '(:lines 12 :forms 8)
               (clint/analyzer:analysis-diagnostic-threshold diagnostic)))))

(test analyzer-reads-qualified-symbols-without-the-image-packages
  ;; Backlog 025: SB-INT and UIOP are in the image; the symbols are not.
  (is (null (analyze-fixture
             "clean/qualified-symbols-in-image-packages.lisp")))
  ;; A qualifier is kept as written, CL-USER included.
  (uiop:with-temporary-file (:pathname path :type "lisp" :stream stream)
    (format stream "(defun cl-user::twice () 1)~%(defun twice () 2)~%(defun uiop:twice () 3)~%")
    (finish-output stream)
    :close-stream
    (is (equal '("cl-user::twice" "twice" "uiop::twice")
               (mapcar #'clint/analyzer:definition-record-key
                       (clint/analyzer:analysis-result-definitions
                        (clint/analyzer:analyze-file path)))))))

(test analyzer-reports-dense-typecase-and-handler-case-clauses
  ;; Backlog 035: only IF, WHEN, UNLESS, COND and CASE were looked at.
  (let ((diagnostics (analyze-fixture
                      "findings/dense-typecase-and-handler-case.lisp")))
    (is (equal '("dense-branch" "dense-branch")
               (diagnostic-rule-ids diagnostics)))
    (is (equal '("describe-value" "guarded")
               (diagnostic-definition-names "dense-branch" diagnostics)))
    ;; The handler clause is measured from its first body form, past the
    ;; (condition) variable list.
    (is (equal '(:lines 3 :forms 9)
               (clint/analyzer:analysis-diagnostic-measured
                (second diagnostics))))))

(test analyzer-reads-files-in-a-package-of-its-own
  ;; Backlog 032. The findings do not depend on the caller's *PACKAGE*: read
  ;; in KEYWORD, IF was :IF and no branch was found.
  (is (equal (diagnostic-rule-ids (analyze-fixture "findings/dense-branch.lisp"))
             (let ((*package* (find-package '#:keyword)))
               (diagnostic-rule-ids
                (analyze-fixture "findings/dense-branch.lisp")))))
  (is (not (null (analyze-fixture "findings/dense-branch.lisp"))))
  ;; REPORT is exported by SB-PROFILE, which CL-USER uses: it was keyed as
  ;; sb-profile::report in every package, a duplicate across packages.
  (uiop:with-temporary-file (:pathname path :type "lisp" :stream stream)
    (format stream "(in-package #:app/server)~%(defun report (x) x)~%(defun gc () 1)~%")
    (finish-output stream)
    :close-stream
    (let ((*package* (find-package '#:cl-user)))
      (is (equal '("app/server::report" "app/server::gc")
                 (mapcar #'clint/analyzer:definition-record-key
                         (clint/analyzer:analysis-result-definitions
                          (clint/analyzer:analyze-file path))))))))

(test analyzer-reads-coal-files-as-coalton
  (let* ((diagnostics (analyze-fixture "coalton/lint/findings.coal"))
         (nesting (diagnostics-for-rule "nesting-depth" diagnostics)))
    (is (equal '("nesting-depth" "inline-call-chain" "nesting-depth")
               (diagnostic-rule-ids diagnostics)))
    (is (equal '(:warning :error)
               (mapcar #'clint/analyzer:analysis-diagnostic-severity nesting)))
    (is (every (lambda (diagnostic)
                 (equal "classify"
                        (clint/analyzer:analysis-diagnostic-definition-name
                         diagnostic)))
               diagnostics))
    ;; Patterns such as (Some x) and (GT) are not levels of the path.
    (is (search "match > if > with-scaled > fn > match > describe > scale > shift > clamp"
                (clint/analyzer:analysis-diagnostic-explanation (first nesting))))
    (is (search "give the inner FN a name"
                (clint/analyzer:analysis-diagnostic-suggestion (first nesting))))
    (is (equal '(:depth 4)
               (clint/analyzer:analysis-diagnostic-measured
                (find-diagnostic "inline-call-chain" diagnostics))))))

(test analyzer-does-not-take-coalton-types-patterns-or-binds-for-calls
  (is (null (analyze-fixture "coalton/lint/clean.coal")))
  (is (null (analyze-fixture "coalton/lint/clean-block.lisp"))))

(defun rule-ids-for-source (type text)
  "The rule ids reported for a temporary file of TYPE holding TEXT."
  (uiop:with-temporary-file (:pathname path :type type :stream stream)
    (write-line text stream)
    (finish-output stream)
    :close-stream
    (diagnostic-rule-ids
     (clint/analyzer:analysis-result-diagnostics
      (clint/analyzer:analyze-file path)))))

(test analyzer-reads-coalton-patterns-as-lisp-calls-outside-coalton
  ;; The same form is a pattern in Coalton and a call chain in Lisp: what
  ;; keeps lint/clean-block.lisp clean is the COALTON-TOPLEVEL block.
  (let ((form "(match x ((Some (Wrap (Box (Cell y)))) y))"))
    (is (equal '("inline-call-chain")
               (rule-ids-for-source "lisp" (format nil "(defun f (x) ~A)" form))))
    (is (null (rule-ids-for-source "coal" (format nil "(define (f x) ~A)" form))))
    (is (null (rule-ids-for-source
               "lisp" (format nil "(coalton-toplevel (define (f x) ~A))" form))))))

(test analyzer-walks-the-same-forms-for-every-rule
  ;; Backlog 026. A clause key and a binding name are not calls...
  (is (null (rule-ids-for-source
             "lisp" "(defun f (y) (case y (key (a (b (c y))))))")))
  (is (null (rule-ids-for-source
             "lisp" "(defun f (y) (let ((u 1) (v (a (b (c y))))) (list u v)))")))
  ;; ...a chain of four still is, in a clause and in the first binding...
  (is (equal '("inline-call-chain")
             (rule-ids-for-source
              "lisp" "(defun f (y) (case y (key (a (b (c (d y)))))))")))
  (is (equal '("inline-call-chain")
             (rule-ids-for-source
              "lisp" "(defun f (y) (let ((v (a (b (c (d y)))))) v))")))
  ;; ...and so is one inside #'(lambda ...), which only nesting-depth saw.
  (is (equal '("inline-call-chain" "nesting-depth")
             (rule-ids-for-source
              "lisp" "(defun f (ys) (mapcar #'(lambda (y) (a (b (c (d y))))) ys))"))))

(test analyzer-treats-every-defining-form-as-a-root
  ;; Backlog 028. Five nested calls are five levels in a DEFVAR as in a
  ;; DEFUN: the chain is reported, the depth is not.
  (is (equal '("inline-call-chain")
             (rule-ids-for-source
              "lisp" "(defvar *table* (a (b (c (d (e 1))))))")))
  (is (equal '("inline-call-chain")
             (rule-ids-for-source
              "lisp" "(defun table () (a (b (c (d (e 1))))))")))
  ;; A slot specification is not a call; its initform is code.
  (is (null (rule-ids-for-source
             "lisp" "(defclass c () ((slot :initform (a (b (c 1))) :accessor slot)))")))
  (is (equal '("inline-call-chain")
             (rule-ids-for-source
              "lisp" "(defclass c () ((slot :initform (a (b (c (d 1)))))))")))
  (is (equal '("inline-call-chain")
             (rule-ids-for-source
              "lisp" "(defstruct point (x (a (b (c (d 1))))) y)")))
  ;; A DEFGENERIC :method body is walked from depth 0, past its lambda list.
  (uiop:with-temporary-file (:pathname path :type "lisp" :stream stream)
    (write-line "(defgeneric g (x) (:documentation \"d\") (:method :around ((x integer)) (if x (when x (unless x (if x (when x (print x))))))))"
                stream)
    (finish-output stream)
    :close-stream
    (let ((diagnostics (clint/analyzer:analysis-result-diagnostics
                        (clint/analyzer:analyze-file path))))
      (is (equal '("nesting-depth") (diagnostic-rule-ids diagnostics)))
      (is (search "Deepest path (6 levels): if > when > unless > if > when > print."
                  (clint/analyzer:analysis-diagnostic-explanation
                   (first diagnostics)))))))

(test analyzer-switches-dialect-between-lisp-and-coalton
  (let ((diagnostics (analyze-fixture "coalton/lint/mixed.lisp")))
    (is (equal '("inline-call-chain" "nesting-depth" "dense-branch")
               (diagnostic-rule-ids diagnostics)))
    ;; A COALTON form in a DEFUN, the LISP body of a DEFINE, and a method of
    ;; a DEFINE-INSTANCE each name their own definition.
    (is (equal '("lisp-side")
               (diagnostic-definition-names "inline-call-chain" diagnostics)))
    (is (equal '("to-lisp")
               (diagnostic-definition-names "nesting-depth" diagnostics)))
    (is (equal '("==")
               (diagnostic-definition-names "dense-branch" diagnostics)))
    ;; Inside (lisp ...) the Lisp rules count: DOLIST's (item (list n)) is a
    ;; binding, not a level.
    (is (search "if > dolist > when > unless > print > list > abs"
                (clint/analyzer:analysis-diagnostic-explanation
                 (find-diagnostic "nesting-depth" diagnostics))))))

(test analyzer-measures-coalton-definition-length
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "coalton/lint/mixed.lisp")
                  :definition-length-warning-threshold 5
                  :definition-length-error-threshold 12))
         (lengths (diagnostics-for-rule
                   "definition-length"
                   (clint/analyzer:analysis-result-diagnostics result))))
    (is (equal '("to-lisp" "==")
               (mapcar #'clint/analyzer:analysis-diagnostic-definition-name
                       lengths)))
    (is (equal '(:warning :error)
               (mapcar #'clint/analyzer:analysis-diagnostic-severity lengths)))))

(test main-reports-duplicate-coalton-definitions
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format" "json" (fixture-path "coalton/duplicates")))
    (declare (ignore stderr))
    (is (= 1 exit-code))
    ;; Instance methods, a Lisp DEFUN of the same name and a .coal file with
    ;; another package are not duplicates.
    (is (equal '("coalton type clint-fixtures/coalton-duplicates::shape"
                 "coalton value clint-fixtures/coalton-duplicates::area"
                 "coalton class clint-fixtures/coalton-duplicates::sized"
                 "coalton value clint-fixtures/coalton-shared::answer")
               (mapcar (lambda (message)
                         (subseq message 0 (search " is defined" message)))
                       (duplicate-messages stdout))))))

(test main-discovers-coal-files-in-directories
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--format" "json" (fixture-path "coalton/lint")))
    (declare (ignore exit-code stderr))
    (is (member (fixture-namestring "coalton/lint/findings.coal")
                (json-output-paths stdout)
                :test #'string=))))

(defun fixture-text (relative-path)
  (uiop:read-file-string (fixture-path relative-path)))

(defun format-fixture (relative-path)
  (clint/formatter:format-source
   (fixture-text relative-path)
   :coalton-file-p (clint/formatter:coalton-source-path-p relative-path)))

(test formatter-reindents-coalton-in-lisp-files
  (multiple-value-bind (formatted changedp)
      (format-fixture "coalton/format/unformatted.lisp")
    (is-true changedp)
    (is (string= (fixture-text "coalton/format/formatted.lisp") formatted))
    ;; Lisp outside the blocks is formatted as Lisp; spaces inside a line stay.
    (is (search (format nil ";; Lisp is formatted as Lisp,~%(defun   reindented (a)~%  (list a~%        a))~%")
                formatted))
    ;; A backquoted Coalton template is not touched.
    (is (search (format nil "`(coalton-toplevel~%(define ,name 1)))") formatted))))

(defun format-lisp-lines (&rest lines)
  "The lines of the Lisp source LINES, formatted."
  (uiop:split-string
   (string-right-trim '(#\Newline)
                      (clint/formatter:format-source
                       (format nil "~{~A~%~}" lines)))
   :separator '(#\Newline)))

(defun lisp-lines-kept-p (&rest lines)
  (equal lines (apply #'format-lisp-lines lines)))

(test formatter-reindents-lisp
  (multiple-value-bind (formatted changedp)
      (format-fixture "format/unformatted.lisp")
    (is-true changedp)
    (is (string= (fixture-text "format/formatted.lisp") formatted))))

(test formatter-learns-macros-from-the-file
  ;; &BODY says where the body starts; a function is always a call.
  (is (equal '("(defmacro twice (n &body body) (list n body))"
               "(twice 1"
               "  (foo))")
             (format-lisp-lines
              "(defmacro twice (n &body body) (list n body))"
              "(twice 1"
              "       (foo))")))
  (is (equal '("(defun twice (n body) (list n body))"
               "(twice 1"
               "       (foo))")
             (format-lisp-lines
              "(defun twice (n body) (list n body))"
              "(twice 1"
              "  (foo))"))))

(test formatter-keeps-body-lines-of-unknown-operators
  (is (lisp-lines-kept-p "(my-macro (a)" "  (foo))"))
  (is (lisp-lines-kept-p "(with-foo" "  (let ((a 1))" "    (print a)))"))
  (is (equal '("(my-function a" "             b)")
             (format-lisp-lines "(my-function a" "    b)")))
  ;; LIST is known to be a function.
  (is (equal '("(list a" "      b)")
             (format-lisp-lines "(list a" "  b)"))))

(test formatter-keeps-either-of-two-common-layouts
  (is (lisp-lines-kept-p "(cond (a (foo)" "         (bar)))"))
  (is (lisp-lines-kept-p "(case x" "  (a (foo)" "   (bar)))"))
  (is (lisp-lines-kept-p "(case x" "  (a (foo)" "     (bar)))"))
  (is (lisp-lines-kept-p "(loop while x do" "  (foo)" "  (bar))"))
  (is (lisp-lines-kept-p "(loop while x do" "        (foo)" "        (bar))"))
  (is (lisp-lines-kept-p "(make-foo a :b 1" "          :c 2)"))
  (is (lisp-lines-kept-p "(make-foo a :b 1" "            :c 2)"))
  (is (lisp-lines-kept-p "(:div :class 1" " (:p 2))")))

(test formatter-indents-by-configured-specs
  (flet ((formatted (value &rest lines)
           (clint/formatter:format-source
            (format nil "~{~A~%~}" lines)
            :operator-specs
            (list (list "my-form"
                        (clint/formatter:parse-operator-spec value))))))
    (is (string= (format nil "(my-form a~%    b~%  c)~%")
                 (formatted 2 "(my-form a" "b" "c)")))
    (is (string= (format nil "(my-form a~%    b~%  c)~%")
                 (formatted "(4 4 &body)" "(my-form a" "b" "c)")))
    (is (string= (format nil "(my-form a (b)~%  c)~%")
                 (formatted "defun" "(my-form a (b)" "c)"))))
  (dolist (value (list "" "(4 &body 2)" "(4 (2 2))" "(4 x)" "(4" "()"
                       "no-such-operator" -1 t))
    (signals clint/formatter:spec-error
      (clint/formatter:parse-operator-spec value))))

(test formatter-keeps-escaped-spaces-at-line-ends
  ;; #\ followed by a space is a character; without the space it would be a
  ;; newline.
  (is (lisp-lines-kept-p "(list #\\ " "      1)"))
  (is (equal '("(list #\\ " "      1)")
             (format-lisp-lines "(list #\\    " "      1)"))))

(test formatter-moves-continued-comments-together
  (is (equal '("(foo a ; one" "       ; two" "     b)")
             (format-lisp-lines "(foo a ; one" "       ; two" "b)")))
  (is (equal '("(progn" "  (foo) ; one" "        ; two" "  (bar))")
             (format-lisp-lines "(progn" "(foo) ; one" "      ; two" "(bar))"))))

(test formatter-handles-features-and-quoted-data
  (is (equal '("(defun foo (x)" "  #+sbcl" "  (bar x)" "  #-sbcl (baz x))")
             (format-lisp-lines
              "(defun foo (x)" "#+sbcl" "(bar x)" "#-sbcl (baz x))")))
  (is (equal '("'(when a" "  b)" "'(a" "  b)")
             (format-lisp-lines "'(when a" "b)" "'(a" "   b)"))))

(test main-format-reads-indentation-from-config
  ;; The config of a directory above the current one counts too.
  (let ((clint::*config-current-directory-override*
          (fixture-path "format/project/src/")))
    (multiple-value-bind (exit-code stdout)
        (run-main-captured
         (list "format" "--check"
               (fixture-path "format/project/src/deflike.lisp")))
      (is (= 0 exit-code))
      (is (string= "" stdout))))
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "format" "--check"
             "--config" (fixture-path "config/invalid/indentation.json")
             (fixture-path "format/formatted.lisp")))
    (declare (ignore stdout))
    (is (= 2 exit-code))
    (is (search "indentation.my-form" stderr))))

(test main-format-reports-files-that-are-not-utf-8
  (uiop:with-temporary-file (:pathname path :type "lisp")
    (with-open-file (stream path :direction :output :if-exists :supersede
                                 :element-type '(unsigned-byte 8))
      (write-sequence #(40 97 32 34 229 34 41 10) stream))
    (multiple-value-bind (exit-code stdout stderr)
        (run-main-captured (list "format" path))
      (declare (ignore stdout))
      (is (= 1 exit-code))
      (is (search "the file is not UTF-8" stderr)))))

(test formatter-reindents-coal-files
  (multiple-value-bind (formatted changedp)
      (format-fixture "coalton/format/unformatted.coal")
    (is-true changedp)
    (is (string= (fixture-text "coalton/format/formatted.coal") formatted))))

(test formatter-is-idempotent
  (dolist (fixture '("format/formatted.lisp"
                     "coalton/format/formatted.lisp"
                     "coalton/format/formatted.coal"
                     "coalton/lint/clean.coal"
                     "coalton/lint/mixed.lisp"))
    (multiple-value-bind (formatted changedp) (format-fixture fixture)
      (is-false changedp)
      (is (string= (fixture-text fixture) formatted)))))

(test formatter-keeps-strings-comments-and-line-endings
  (flet ((crlf (text)
           (with-output-to-string (stream)
             (loop for character across text
                   do (when (char= character #\Newline)
                        (write-char #\Return stream))
                      (write-char character stream)))))
    (is (string= (crlf (fixture-text "coalton/format/formatted.coal"))
                 (clint/formatter:format-source
                  (crlf (fixture-text "coalton/format/unformatted.coal"))
                  :coalton-file-p t))))
  ;; Lines inside a string or a #| comment are data, even when they look
  ;; like code or end in spaces.
  (let ((text (format nil "(define text~%\"first  ~%   (second~%\")~%#|~%   (a~%|#~%")))
    (is (string= (format nil "(define text~%  \"first  ~%   (second~%\")~%#|~%   (a~%|#~%")
                 (clint/formatter:format-source text :coalton-file-p t))))
  ;; A file without a final newline gets one.
  (is (string= (format nil "(define x 1)~%")
               (clint/formatter:format-source "(define x 1)" :coalton-file-p t))))

(test formatter-reads-characters-and-escaped-symbols-as-atoms
  (is (string= (format nil "(define (f x)~%  (g #\\( |a (b| \"(\" ; (~%     x))~%")
               (clint/formatter:format-source
                (format nil "(define (f x)~%(g #\\( |a (b| \"(\" ; (~%x))~%")
                :coalton-file-p t))))

(test formatter-rejects-unbalanced-source
  (signals clint/formatter:format-error
    (format-fixture "coalton/format/unbalanced.coal"))
  (handler-case (format-fixture "coalton/format/unbalanced.coal")
    (clint/formatter:format-error (condition)
      (is (= 2 (clint/formatter:format-error-line condition)))
      (is (= 3 (clint/formatter:format-error-column condition)))))
  (signals clint/formatter:format-error
    (clint/formatter:format-source "(define x 1))" :coalton-file-p t)))

(defun call-with-fixture-copy (relative-path function)
  "Call FUNCTION with the path of a temporary copy of a fixture."
  (uiop:with-temporary-file (:pathname path
                             :type (pathname-type relative-path)
                             :stream stream)
    (write-string (fixture-text relative-path) stream)
    (finish-output stream)
    :close-stream
    (funcall function path)))

(test main-format-check-reports-without-writing
  (call-with-fixture-copy
   "coalton/format/unformatted.coal"
   (lambda (path)
     (multiple-value-bind (exit-code stdout stderr)
         (run-main-captured (list "format" "--check" path))
       (is (= 1 exit-code))
       (is (search "would reformat " stdout))
       (is (search "1 file would be reformatted, 0 unchanged" stderr))
       (is (string= (fixture-text "coalton/format/unformatted.coal")
                    (uiop:read-file-string path)))))))

(test main-format-rewrites-files-in-place
  (call-with-fixture-copy
   "coalton/format/unformatted.lisp"
   (lambda (path)
     (multiple-value-bind (exit-code stdout stderr)
         (run-main-captured (list "format" path))
       (is (= 0 exit-code))
       (is (search "reformatted " stdout))
       (is (search "1 file reformatted, 0 unchanged" stderr)))
     (is (string= (fixture-text "coalton/format/formatted.lisp")
                  (uiop:read-file-string path)))
     (multiple-value-bind (exit-code stdout stderr)
         (run-main-captured (list "format" "--check" path))
       (is (= 0 exit-code))
       (is (string= "" stdout))
       (is (search "0 files would be reformatted, 1 unchanged" stderr))))))

(test main-format-reports-files-it-cannot-format
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "format" "--check"
             (fixture-path "coalton/format/unbalanced.coal")
             (fixture-path "coalton/format/formatted.coal")))
    (is (= 1 exit-code))
    (is (string= "" stdout))
    (is (search "unbalanced.coal:2:3: error: cannot format: this ( is never closed"
                stderr))
    (is (search "0 files would be reformatted, 1 unchanged, 1 could not be formatted"
                stderr))))

(test main-formats-files-in-argument-order
  ;; Backlog 034: positional paths were collected in reverse.
  (call-with-fixture-copy
   "coalton/format/unformatted.coal"
   (lambda (first-path)
     (call-with-fixture-copy
      "coalton/format/unformatted.lisp"
      (lambda (second-path)
        (multiple-value-bind (exit-code stdout)
            (run-main-captured (list "format" "--check"
                                     (namestring first-path)
                                     (namestring second-path)))
          (is (= 1 exit-code))
          (is (< (search (namestring first-path) stdout)
                 (search (namestring second-path) stdout)))))))))

(test main-format-rejects-lint-options
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "format" "--summary" (fixture-path "coalton/format")))
    (declare (ignore stdout))
    (is (= 2 exit-code))
    (is (search "format takes paths" stderr)))
  (multiple-value-bind (exit-code stdout stderr)
      (run-main-captured
       (list "--check" (fixture-path "coalton/format/formatted.coal")))
    (declare (ignore stdout))
    (is (= 2 exit-code))
    (is (search "--check only applies to the format command" stderr))))

(test fixture-layout
  (is (probe-file (fixture-path "clean/minimal.lisp")))
  (is (probe-file (fixture-path "config/explicit/definition-length-30.json")))
  (is (probe-file (fixture-path "config/explicit/grouped-text.json")))
  (is (probe-file (fixture-path "config/explicit/profile-strict.json")))
  (is (probe-file
       (fixture-path "config/explicit/profile-strict-nesting-override.json")))
  (is (probe-file (fixture-path "config/invalid/bad-value.json")))
  (is (probe-file (fixture-path "config/invalid/bad-profile.json")))
  (is (probe-file (fixture-path "config/invalid/malformed.json")))
  (is (probe-file (fixture-path "config/invalid/unknown-key.json")))
  (is (probe-file (fixture-path "config/project-config/.clint.json")))
  (is (probe-file (fixture-path "config/user-appdata/clint/config.json")))
  (is (probe-file (fixture-path "clean/macro-heavy-skip.lisp")))
  (is (probe-file (fixture-path "clean/multiple-forms.lisp")))
  (is (probe-file (fixture-path "clean/quoted-nesting-skip.lisp")))
  (is (probe-file (fixture-path "clean/test-framework-forms.lisp")))
  (is (probe-file (fixture-path "findings/test-framework-deep-logic.lisp")))
  (is (probe-file (fixture-path "input-selection/discovered/root-dense.lisp")))
  (is (probe-file (fixture-path "input-selection/discovered/nested/inline.lisp")))
  (is (probe-file (fixture-path "input-selection/discovered/selection-system.asd")))
  (is (probe-file (fixture-path "input-selection/discovered/vendor/ignored-dense.lisp")))
  (is (probe-file (fixture-path "findings/dense-branch.lisp")))
  (is (probe-file (fixture-path "findings/duplicate-defmethod-inline-call.lisp")))
  (is (probe-file
       (fixture-path "reader-errors/package-marker-without-symbol.lisp")))
  (is (probe-file (fixture-path "findings/definition-and-nesting-overlap.lisp")))
  (is (probe-file (fixture-path "findings/definition-length-defmacro.lisp")))
  (is (probe-file (fixture-path "findings/definition-length-warning.lisp")))
  (is (probe-file (fixture-path "findings/grouped-text-mixed-context.lisp")))
  (is (probe-file (fixture-path "findings/inline-call-chain.lisp")))
  (is (probe-file (fixture-path "findings/nesting-depth.lisp")))
  (is (probe-file (fixture-path "findings/nesting-depth-profile-default.lisp")))
  (is (probe-file (fixture-path "findings/nested-example.lisp")))
  (is (probe-file (fixture-path "findings/overlapping-rules.lisp")))
  (is (probe-file (fixture-path "parse-errors/unbalanced.lisp")))
  (is (probe-file (fixture-path "parse-errors/partial-then-broken.lisp")))
  (is (probe-file (fixture-path "coalton/lint/clean.coal")))
  (is (probe-file (fixture-path "coalton/lint/findings.coal")))
  (is (probe-file (fixture-path "coalton/lint/mixed.lisp")))
  (is (probe-file (fixture-path "coalton/duplicates/blocks.lisp")))
  (is (probe-file (fixture-path "coalton/format/unformatted.lisp")))
  (is (probe-file (fixture-path "coalton/format/formatted.lisp")))
  (is (probe-file (fixture-path "coalton/format/unformatted.coal")))
  (is (probe-file (fixture-path "coalton/format/formatted.coal")))
  (is (probe-file (fixture-path "coalton/format/unbalanced.coal"))))

(defun run-tests ()
  (let ((results (run 'clint-suite)))
    (explain! results)
    (unless (results-status results)
      (error "Some tests failed."))
    t))
