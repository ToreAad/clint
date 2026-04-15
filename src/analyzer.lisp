(in-package #:clint/analyzer)

(defun analyze-file (path)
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
                              :diagnostics diagnostics
                              :parse-failed-p parse-failed-p)))))
