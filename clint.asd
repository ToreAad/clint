(asdf:defsystem "clint/analyzer"
  :version "0.1.0"
  :serial t
  :depends-on ("eclector" "eclector-concrete-syntax-tree")
  :components ((:file "src/analyzer-package")
               (:file "src/analyzer-model")
               (:file "src/analyzer-parse")
               (:file "src/analyzer-rules")
               (:file "src/analyzer-nesting")
               (:file "src/analyzer-coalton")
               (:file "src/analyzer-definitions")
               (:file "src/analyzer")))

(asdf:defsystem "clint/formatter"
  :version "0.1.0"
  :serial t
  :components ((:file "src/formatter-package")
               (:file "src/formatter-scan")
               (:file "src/formatter-indent")
               (:file "src/formatter-lisp-specs")
               (:file "src/formatter-lisp")
               (:file "src/formatter-walk")
               (:file "src/formatter")))

(asdf:defsystem "clint"
  :version "0.1.0"
  :serial t
  :depends-on ("clint/analyzer" "clint/formatter")
  :in-order-to ((asdf:test-op (asdf:test-op "clint/tests")))
  :components ((:file "src/package")
               (:file "src/cli-json")
               (:file "src/cli-config")
               (:file "src/cli-duplicates")
               (:file "src/cli-scopes")
               (:file "src/cli-report")
               (:file "src/cli-baseline")
               (:file "src/cli-format")
               (:file "src/cli")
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
