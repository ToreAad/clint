(in-package #:clint/analyzer)

(defun analyzer-runtime-failure-diagnostic (path condition)
  (make-analysis-failure-diagnostic path
                                    :analyzer-runtime
                                    (princ-to-string condition)))

(defun resolve-source-path-or-lose (path)
  (or (probe-file path)
      (error "Analyzer scaffold could not locate source file: ~A" path)))

(defun analyze-file-diagnostics (source-path source-index forms
                                 definition-length-warning-threshold
                                 definition-length-error-threshold
                                 nesting-depth-warning-threshold
                                 nesting-depth-error-threshold
                                 max-branch-lines
                                 max-branch-forms
                                 max-inline-call-depth
                                 reader-diagnostics)
  "The diagnostics for FORMS and a failure type. READER-DIAGNOSTICS, the
reader errors the parser read past, are kept whatever the rules report."
  (multiple-value-bind (diagnostics failure-type)
      (analyze-forms-or-failure source-path
                                source-index
                                forms
                                definition-length-warning-threshold
                                definition-length-error-threshold
                                nesting-depth-warning-threshold
                                nesting-depth-error-threshold
                                max-branch-lines
                                max-branch-forms
                                max-inline-call-depth)
    (values (if reader-diagnostics
                (sort-diagnostics (append reader-diagnostics diagnostics))
                diagnostics)
            failure-type)))

(defun analyze-forms-or-failure (source-path source-index forms
                                 definition-length-warning-threshold
                                 definition-length-error-threshold
                                 nesting-depth-warning-threshold
                                 nesting-depth-error-threshold
                                 max-branch-lines
                                 max-branch-forms
                                 max-inline-call-depth)
  (handler-case
      (analyze-parsed-forms
       source-path
       source-index
       forms
       :definition-length-warning-threshold
       definition-length-warning-threshold
       :definition-length-error-threshold
       definition-length-error-threshold
       :nesting-depth-warning-threshold
       nesting-depth-warning-threshold
       :nesting-depth-error-threshold
       nesting-depth-error-threshold
       :max-branch-lines
       max-branch-lines
       :max-branch-forms
       max-branch-forms
       :max-inline-call-depth
       max-inline-call-depth)
    (serious-condition (condition)
      (values (list (analyzer-runtime-failure-diagnostic source-path condition))
              :analyzer-runtime))))

(defun build-analysis-result (source-path forms diagnostics parse-failed-p failure-type
                              &optional definitions)
  (make-analysis-result :path source-path
                        :forms forms
                        :diagnostics diagnostics
                        :parse-failed-p parse-failed-p
                        :failure-type (or failure-type
                                          (and parse-failed-p :parse))
                        :definitions definitions))

(defun file-definitions-or-failure (source-path source-index forms definers)
  "The file's definition records, or NIL and a runtime-failure diagnostic."
  (handler-case
      (collect-file-definitions source-path source-index forms definers)
    (serious-condition (condition)
      (values nil (analyzer-runtime-failure-diagnostic source-path condition)))))

(defun read-source-file-context (path)
  (let* ((resolved-path (resolve-source-path-or-lose path))
         (source-path (namestring resolved-path))
         (content (uiop:read-file-string resolved-path)))
    (values source-path
            content
            (build-source-index content))))

(defun analyze-file (path
                     &key
                       (definition-length-warning-threshold
                        +default-definition-length-warning-threshold+)
                       (definition-length-error-threshold
                        +default-definition-length-error-threshold+)
                       (nesting-depth-warning-threshold
                        +default-nesting-depth-warning-threshold+)
                       (nesting-depth-error-threshold
                        +default-nesting-depth-error-threshold+)
                       (max-branch-lines +default-max-branch-lines+)
                       (max-branch-forms +default-max-branch-forms+)
                       (max-inline-call-depth +default-max-inline-call-depth+)
                       (definers '()))
  "Analyze PATH and return parser output plus stable diagnostics.
DEFINERS are extra defining forms (DEFINER objects) for the definition
records the duplicate-definition rule compares across files."
  (multiple-value-bind (source-path content source-index)
      (read-source-file-context path)
    ;; A .coal file is Coalton throughout (src/analyzer-coalton.lisp).
    (let ((*dialect* (if (coalton-source-path-p source-path) :coalton :lisp)))
      (multiple-value-bind (forms diagnostics parse-failed-p failure-type)
          (parse-top-level-forms source-path source-index content)
        (unless parse-failed-p
          (multiple-value-setq (diagnostics failure-type)
            (analyze-file-diagnostics source-path
                                      source-index
                                      forms
                                      definition-length-warning-threshold
                                      definition-length-error-threshold
                                      nesting-depth-warning-threshold
                                      nesting-depth-error-threshold
                                      max-branch-lines
                                      max-branch-forms
                                      max-inline-call-depth
                                      diagnostics)))
        (multiple-value-bind (definitions definitions-failure)
            (unless (or parse-failed-p failure-type)
              (file-definitions-or-failure source-path source-index forms
                                           definers))
          (when definitions-failure
            (setf diagnostics (append diagnostics (list definitions-failure))
                  failure-type :analyzer-runtime))
          (build-analysis-result source-path
                                 forms
                                 diagnostics
                                 parse-failed-p
                                 failure-type
                                 definitions))))))
