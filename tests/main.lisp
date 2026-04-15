(in-package #:clint/tests)

(def-suite clint-suite
  :description "Unit tests for clint.")

(in-suite clint-suite)

(defun fixture-path (relative-path)
  (asdf:system-relative-pathname "clint/tests"
                                 (format nil "tests/fixtures/~A" relative-path)))

(defun fixture-namestring (relative-path)
  (namestring (truename (fixture-path relative-path))))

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
  (is (probe-file (fixture-path "clean/multiple-forms.lisp")))
  (is (probe-file (fixture-path "findings/nested-example.lisp")))
  (is (probe-file (fixture-path "parse-errors/unbalanced.lisp")))
  (is (probe-file (fixture-path "parse-errors/partial-then-broken.lisp"))))

(defun run-tests ()
  (let ((results (run 'clint-suite)))
    (explain! results)
    (unless (results-status results)
      (error "Some tests failed."))
    t))
