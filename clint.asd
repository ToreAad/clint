(asdf:defsystem "clint"
  :version "0.1.0"
  :serial t
  :depends-on ()
  :in-order-to ((asdf:test-op (asdf:test-op "clint/tests")))
  :components ((:file "src/package")
               (:file "src/main")))

(asdf:defsystem "clint/debug"
  :depends-on ("clint" "slynk")
  :serial t
  :components ((:file "src/debug-package")
               (:file "src/debug")))

(asdf:defsystem "clint/tests"
  :depends-on ("clint" "fiveam")
  :serial t
  :components ((:file "tests/package")
               (:file "tests/main"))
  :perform (asdf:test-op (op c)
             (uiop:symbol-call :clint/tests :run-tests)))
