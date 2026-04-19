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

(defun build-analysis-result (source-path forms diagnostics parse-failed-p failure-type)
  (make-analysis-result :path source-path
                        :forms forms
                        :diagnostics diagnostics
                        :parse-failed-p parse-failed-p
                        :failure-type (or failure-type
                                          (and parse-failed-p :parse))))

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
                       (max-inline-call-depth +default-max-inline-call-depth+))
  "Analyze PATH and return parser output plus stable diagnostics."
  (multiple-value-bind (source-path content source-index)
      (read-source-file-context path)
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
                                    max-inline-call-depth)))
      (build-analysis-result source-path
                             forms
                             diagnostics
                             parse-failed-p
                             failure-type))))
