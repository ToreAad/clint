(in-package #:clint/tests)

(def-suite clint-suite
  :description "Unit tests for clint.")

(in-suite clint-suite)

(defun fixture-path (relative-path)
  (asdf:system-relative-pathname "clint/tests"
                                 (format nil "tests/fixtures/~A" relative-path)))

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
  (is (pathnamep
       (clint/analyzer:analyze-file (fixture-path "clean/minimal.lisp")))))

(test analyzer-entrypoint-signals-on-missing-file
  (signals error
    (clint/analyzer:analyze-file "tests/fixtures/missing-file.lisp")))

(test fixture-layout
  (is (probe-file (fixture-path "clean/minimal.lisp")))
  (is (probe-file (fixture-path "findings/nested-example.lisp")))
  (is (probe-file (fixture-path "parse-errors/unbalanced.lisp"))))

(defun run-tests ()
  (let ((results (run 'clint-suite)))
    (explain! results)
    (unless (results-status results)
      (error "Some tests failed."))
    t))
