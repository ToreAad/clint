(in-package #:clint)

(defparameter +outside-top-level-definition-label+
  "outside top-level definition")

(defstruct grouped-diagnostic-bucket
  key
  label
  diagnostics)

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

(defun write-diagnostic-hint (stream diagnostic &key (indent "  "))
  (let ((measured (clint/analyzer:analysis-diagnostic-measured diagnostic))
        (threshold (clint/analyzer:analysis-diagnostic-threshold diagnostic)))
    (when (or measured threshold)
      (write-string indent stream)
      (write-string "hint:" stream)
      (when measured
        (write-string " measured " stream)
        (write-plist-pairs stream measured))
      (when threshold
        (if measured
            (write-string "; threshold " stream)
            (write-string " threshold " stream))
        (write-plist-pairs stream threshold))
      (terpri stream))))

(defun collapse-whitespace (string)
  (string-trim
   '(#\Space #\Tab #\Newline #\Return #\Page)
   (with-output-to-string (stream)
     (loop with saw-whitespace = nil
           for character across string
           do (if (find character '(#\Space #\Tab #\Newline #\Return #\Page)
                        :test #'char=)
                  (unless saw-whitespace
                    (write-char #\Space stream)
                    (setf saw-whitespace t))
                  (progn
                    (write-char character stream)
                    (setf saw-whitespace nil)))))))

(defun write-diagnostic-detail (stream diagnostic &key (indent "  "))
  (let ((explanation (clint/analyzer:analysis-diagnostic-explanation diagnostic)))
    (when explanation
      (format stream "~Adetail: ~A~%"
              indent
              (collapse-whitespace explanation)))))

(defun diagnostic-start-line (diagnostic)
  (let ((span (clint/analyzer:analysis-diagnostic-span diagnostic)))
    (or (and span (clint/analyzer:source-span-start-line span))
        1)))

(defun diagnostic-start-column (diagnostic)
  (let ((span (clint/analyzer:analysis-diagnostic-span diagnostic)))
    (or (and span (clint/analyzer:source-span-start-column span))
        1)))

(defun write-diagnostic-entry (stream diagnostic
                               &key
                                 (summary-indent "")
                                 (detail-indent "  ")
                                 (include-path-p t))
  (if include-path-p
      (format stream "~A~A:~D:~D: ~A [~A] ~A~%"
              summary-indent
              (clint/analyzer:analysis-diagnostic-path diagnostic)
              (diagnostic-start-line diagnostic)
              (diagnostic-start-column diagnostic)
              (severity-string
               (clint/analyzer:analysis-diagnostic-severity diagnostic))
              (clint/analyzer:analysis-diagnostic-rule-id diagnostic)
              (clint/analyzer:analysis-diagnostic-message diagnostic))
      (format stream "~A~D:~D: ~A [~A] ~A~%"
              summary-indent
              (diagnostic-start-line diagnostic)
              (diagnostic-start-column diagnostic)
              (severity-string
               (clint/analyzer:analysis-diagnostic-severity diagnostic))
              (clint/analyzer:analysis-diagnostic-rule-id diagnostic)
              (clint/analyzer:analysis-diagnostic-message diagnostic)))
  (write-diagnostic-detail stream diagnostic :indent detail-indent)
  (write-diagnostic-hint stream diagnostic :indent detail-indent))

(defun failure-type-string (failure-type)
  (when failure-type
    (ecase failure-type
      (:parse "parse")
      (:reader "reader")
      (:analyzer-runtime "analyzer-runtime"))))

(defun render-text-diagnostics (diagnostics &optional (stream *standard-output*))
  (dolist (diagnostic diagnostics)
    (write-diagnostic-entry stream diagnostic))
  (finish-output stream))

(defun diagnostic-group-key (diagnostic)
  (let ((definition-span
          (clint/analyzer::analysis-diagnostic-definition-span diagnostic)))
    (if definition-span
        (list (clint/analyzer:source-span-start-line definition-span)
              (clint/analyzer:source-span-start-column definition-span)
              (clint/analyzer:source-span-end-line definition-span)
              (clint/analyzer:source-span-end-column definition-span))
        :outside-top-level-definition)))

(defun diagnostic-group-label (diagnostic)
  (or (clint/analyzer:analysis-diagnostic-definition-name diagnostic)
      +outside-top-level-definition-label+))

(defun collect-grouped-diagnostic-buckets (diagnostics)
  (let ((buckets '()))
    (dolist (diagnostic diagnostics)
      (let* ((key (diagnostic-group-key diagnostic))
             (bucket (find key buckets
                           :test #'equal
                           :key #'grouped-diagnostic-bucket-key)))
        (if bucket
            (push diagnostic (grouped-diagnostic-bucket-diagnostics bucket))
            (setf buckets
                  (append buckets
                          (list
                           (make-grouped-diagnostic-bucket
                            :key key
                            :label (diagnostic-group-label diagnostic)
                            :diagnostics (list diagnostic))))))))
    (dolist (bucket buckets)
      (setf (grouped-diagnostic-bucket-diagnostics bucket)
            (nreverse (grouped-diagnostic-bucket-diagnostics bucket))))
    buckets))

(defun render-grouped-file-diagnostics (path diagnostics stream)
  (format stream "~A~%" path)
  (dolist (bucket (collect-grouped-diagnostic-buckets diagnostics))
    (if (equal :outside-top-level-definition
               (grouped-diagnostic-bucket-key bucket))
        (format stream "  ~A~%"
                +outside-top-level-definition-label+)
        (format stream "  definition: ~A~%"
                (grouped-diagnostic-bucket-label bucket)))
    (dolist (diagnostic (grouped-diagnostic-bucket-diagnostics bucket))
      (write-diagnostic-entry stream
                              diagnostic
                              :summary-indent "    "
                              :detail-indent "      "
                              :include-path-p nil))))

(defun render-grouped-text-diagnostics (diagnostics
                                        &optional (stream *standard-output*))
  (let ((current-path nil)
        (current-diagnostics '())
        (first-file-p t))
    (labels ((flush-current-file ()
               (when current-path
                 (unless first-file-p
                   (terpri stream))
                 (render-grouped-file-diagnostics current-path
                                                 (nreverse current-diagnostics)
                                                 stream)
                 (setf first-file-p nil))))
      (dolist (diagnostic diagnostics)
        (let ((path (clint/analyzer:analysis-diagnostic-path diagnostic)))
          (cond ((null current-path)
                 (setf current-path path))
                ((not (string= current-path path))
                 (flush-current-file)
                 (setf current-path path
                       current-diagnostics '())))
          (push diagnostic current-diagnostics)))
      (flush-current-file)))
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
                   (cons "definition_name"
                         (clint/analyzer:analysis-diagnostic-definition-name
                          diagnostic))
                   (cons "failure_type"
                         (failure-type-string
                          (clint/analyzer:analysis-diagnostic-failure-type
                           diagnostic)))
                   (cons "message"
                         (clint/analyzer:analysis-diagnostic-message diagnostic)))))
    (setf entries
          (remove nil entries :key #'cdr))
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
