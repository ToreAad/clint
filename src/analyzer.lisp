(in-package #:clint/analyzer)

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
  (let ((resolved-path (probe-file path)))
    (unless resolved-path
      (error "Analyzer scaffold could not locate source file: ~A" path))
    (let* ((source-path (namestring resolved-path))
           (content (uiop:read-file-string resolved-path))
           (source-index (build-source-index content)))
      (multiple-value-bind (forms diagnostics parse-failed-p)
          (parse-top-level-forms source-path source-index content)
        (make-analysis-result :path source-path
                              :forms forms
                              :diagnostics (if parse-failed-p
                                               diagnostics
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
                                                max-inline-call-depth))
                              :parse-failed-p parse-failed-p)))))
