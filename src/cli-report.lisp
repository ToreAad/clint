(in-package #:clint)

(defun severity-string (severity)
  (string-downcase (symbol-name severity)))

(defun fail-on-rank (level)
  (cond ((string= level "none")
         nil)
        ((string= level "note")
         0)
        ((string= level "warning")
         1)
        ((string= level "error")
         2)
        (t
         (usage-error "invalid fail-on level ~S" level))))

(defun diagnostic-severity-rank (diagnostic)
  (clint/analyzer::severity-rank
   (clint/analyzer:analysis-diagnostic-severity diagnostic)))

(defun diagnostic-fails-threshold-p (diagnostic fail-on)
  (let ((required-rank (fail-on-rank fail-on)))
    (and required-rank
         (>= (diagnostic-severity-rank diagnostic)
             required-rank))))

(defun filter-enabled-diagnostics (diagnostics settings)
  (remove-if-not (lambda (diagnostic)
                   (cli-settings-rule-enabled-p
                    settings
                    (clint/analyzer:analysis-diagnostic-rule-id diagnostic)))
                 diagnostics))

(defun write-plist-pairs (stream plist)
  (loop for (key value) on plist by #'cddr
        for first = t then nil
        do (unless first
             (write-char #\Space stream))
           (format stream "~A=~A"
                   (string-downcase (symbol-name key))
                   value)))

(defun write-diagnostic-hint (stream diagnostic)
  (let ((measured (clint/analyzer:analysis-diagnostic-measured diagnostic))
        (threshold (clint/analyzer:analysis-diagnostic-threshold diagnostic)))
    (when (or measured threshold)
      (write-string "  hint:" stream)
      (when measured
        (write-string " measured " stream)
        (write-plist-pairs stream measured))
      (when threshold
        (if measured
            (write-string "; threshold " stream)
            (write-string " threshold " stream))
        (write-plist-pairs stream threshold))
      (terpri stream))))

(defun render-text-diagnostics (diagnostics &optional (stream *standard-output*))
  (dolist (diagnostic diagnostics)
    (let ((span (clint/analyzer:analysis-diagnostic-span diagnostic)))
      (format stream "~A:~D:~D: ~A [~A] ~A~%"
              (clint/analyzer:analysis-diagnostic-path diagnostic)
              (or (and span (clint/analyzer:source-span-start-line span)) 1)
              (or (and span (clint/analyzer:source-span-start-column span)) 1)
              (severity-string
               (clint/analyzer:analysis-diagnostic-severity diagnostic))
              (clint/analyzer:analysis-diagnostic-rule-id diagnostic)
              (clint/analyzer:analysis-diagnostic-message diagnostic)))
    (write-diagnostic-hint stream diagnostic))
  (finish-output stream))

(defun diagnostic-json-object (diagnostic)
  (let* ((span (clint/analyzer:analysis-diagnostic-span diagnostic))
         (entries (list
                   (cons "path"
                         (clint/analyzer:analysis-diagnostic-path diagnostic))
                   (cons "line"
                         (or (and span
                                  (clint/analyzer:source-span-start-line span))
                             1))
                   (cons "column"
                         (or (and span
                                  (clint/analyzer:source-span-start-column span))
                             1))
                   (cons "severity"
                         (severity-string
                          (clint/analyzer:analysis-diagnostic-severity diagnostic)))
                   (cons "rule_id"
                         (clint/analyzer:analysis-diagnostic-rule-id diagnostic))
                   (cons "message"
                         (clint/analyzer:analysis-diagnostic-message diagnostic)))))
    (when (and span (clint/analyzer:source-span-end-line span))
      (setf entries
            (append entries
                    (list (cons "end_line"
                                (clint/analyzer:source-span-end-line span))))))
    (when (and span (clint/analyzer:source-span-end-column span))
      (setf entries
            (append entries
                    (list (cons "end_column"
                                (clint/analyzer:source-span-end-column span))))))
    (when (clint/analyzer:analysis-diagnostic-explanation diagnostic)
      (setf entries
            (append entries
                    (list (cons "explanation"
                                (clint/analyzer:analysis-diagnostic-explanation
                                 diagnostic))))))
    (when (clint/analyzer:analysis-diagnostic-suggestion diagnostic)
      (setf entries
            (append entries
                    (list (cons "suggestion"
                                (clint/analyzer:analysis-diagnostic-suggestion
                                 diagnostic))))))
    (when (clint/analyzer:analysis-diagnostic-measured diagnostic)
      (setf entries
            (append entries
                    (list (cons "measured"
                                (plist-json-object
                                 (clint/analyzer:analysis-diagnostic-measured
                                  diagnostic)))))))
    (when (clint/analyzer:analysis-diagnostic-threshold diagnostic)
      (setf entries
            (append entries
                    (list (cons "threshold"
                                (plist-json-object
                                 (clint/analyzer:analysis-diagnostic-threshold
                                  diagnostic)))))))
    (make-json-object :entries entries)))

(defun render-json-diagnostics (diagnostics &optional (stream *standard-output*))
  (write-json-value
   (make-json-array
    :items (mapcar #'diagnostic-json-object diagnostics))
   stream)
  (finish-output stream))
