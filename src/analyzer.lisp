(in-package #:clint/analyzer)

(defun analyze-file (path)
  "Resolve PATH for the v1 single-file analyzer scaffold.

The concrete parser, source spans, diagnostics, and reporting model are
intentionally deferred to downstream tasks. This entrypoint anchors the package
layout and single-file contract without committing to a diagnostic wire shape."
  (let ((resolved-path (probe-file path)))
    (unless resolved-path
      (error "Analyzer scaffold could not locate source file: ~A" path))
    resolved-path))
