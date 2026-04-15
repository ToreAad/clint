(in-package #:clint/tests)

(def-suite clint-suite
  :description "Unit tests for clint.")

(in-suite clint-suite)

(defun fixture-path (relative-path)
  (asdf:system-relative-pathname "clint/tests"
                                 (format nil "tests/fixtures/~A" relative-path)))

(defun fixture-namestring (relative-path)
  (namestring (truename (fixture-path relative-path))))

(defun find-diagnostic (rule-id diagnostics)
  (find rule-id diagnostics
        :test #'equal
        :key #'clint/analyzer:analysis-diagnostic-rule-id))

(defun diagnostics-for-rule (rule-id diagnostics)
  (remove rule-id diagnostics
          :test-not #'equal
          :key #'clint/analyzer:analysis-diagnostic-rule-id))

(test main-returns-exit-code
  (is (= 0
         (clint:main '()))))

(test main-accepts-single-source-file
  (is (= 0
         (clint:main (list (fixture-path "clean/minimal.lisp"))))))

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

(test analyzer-entrypoint-emits-nesting-depth-diagnostic
  (let* ((result (clint/analyzer:analyze-file
                  (fixture-path "findings/nesting-depth.lisp")))
         (diagnostics (clint/analyzer:analysis-result-diagnostics result))
         (diagnostic (find-diagnostic "nesting-depth" diagnostics))
         (span (clint/analyzer:analysis-diagnostic-span diagnostic)))
    (is (= 1 (length diagnostics)))
    (is (not (null diagnostic)))
    (is (eq :warning (clint/analyzer:analysis-diagnostic-severity diagnostic)))
    (is (= 6 (clint/analyzer:source-span-start-line span)))
    (is (= 13 (clint/analyzer:source-span-start-column span)))
    (is (equal '(:depth 5)
               (clint/analyzer:analysis-diagnostic-measured diagnostic)))
    (is (equal '(:warning 4 :error 6)
               (clint/analyzer:analysis-diagnostic-threshold diagnostic)))))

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
    (is (null (clint/analyzer:analysis-result-forms result)))
    (is (= 1 (length diagnostics)))
    (is (equal (fixture-namestring "parse-errors/partial-then-broken.lisp")
               (clint/analyzer:analysis-diagnostic-path diagnostic)))
    (is (eq :error (clint/analyzer:analysis-diagnostic-severity diagnostic)))
    (is (equal "parse-error"
               (clint/analyzer:analysis-diagnostic-rule-id diagnostic)))
    (is (equal "unable to analyze file due to parse error"
               (clint/analyzer:analysis-diagnostic-message diagnostic)))
    (is (stringp (clint/analyzer:analysis-diagnostic-explanation diagnostic)))
    (is (= 7 (clint/analyzer:source-span-start-line span)))
    (is (= 1 (clint/analyzer:source-span-start-column span)))))

(test analyzer-entrypoint-signals-on-missing-file
  (signals error
    (clint/analyzer:analyze-file "tests/fixtures/missing-file.lisp")))

(test fixture-layout
  (is (probe-file (fixture-path "clean/minimal.lisp")))
  (is (probe-file (fixture-path "clean/macro-heavy-skip.lisp")))
  (is (probe-file (fixture-path "clean/multiple-forms.lisp")))
  (is (probe-file (fixture-path "clean/quoted-nesting-skip.lisp")))
  (is (probe-file (fixture-path "findings/dense-branch.lisp")))
  (is (probe-file (fixture-path "findings/definition-and-nesting-overlap.lisp")))
  (is (probe-file (fixture-path "findings/definition-length-defmacro.lisp")))
  (is (probe-file (fixture-path "findings/definition-length-warning.lisp")))
  (is (probe-file (fixture-path "findings/inline-call-chain.lisp")))
  (is (probe-file (fixture-path "findings/nesting-depth.lisp")))
  (is (probe-file (fixture-path "findings/nested-example.lisp")))
  (is (probe-file (fixture-path "findings/overlapping-rules.lisp")))
  (is (probe-file (fixture-path "parse-errors/unbalanced.lisp")))
  (is (probe-file (fixture-path "parse-errors/partial-then-broken.lisp"))))

(defun run-tests ()
  (let ((results (run 'clint-suite)))
    (explain! results)
    (unless (results-status results)
      (error "Some tests failed."))
    t))
