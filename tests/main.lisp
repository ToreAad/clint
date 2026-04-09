(in-package #:clint/tests)

(def-suite clint-suite
  :description "Unit tests for clint.")

(in-suite clint-suite)

(test greeting-message
  (is (string= "Hello from clint!"
               (clint::greeting-message))))

(test main-returns-exit-code
  (is (= 0
         (clint:main '("alpha" "beta")))))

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

(defun run-tests ()
  (let ((results (run 'clint-suite)))
    (explain! results)
    (unless (results-status results)
      (error "Some tests failed."))
    t))
