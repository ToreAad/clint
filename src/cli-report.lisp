(in-package #:clint)

(defparameter +outside-top-level-definition-label+
  "outside top-level definition")

(defparameter +summary-severity-order+
  '(:error :warning :note))

(defstruct grouped-diagnostic-bucket
  key
  label
  diagnostics)

(defstruct summary-bucket
  key
  count
  highest-severity)

(defstruct diagnostic-summary
  diagnostic-count
  affected-file-count
  has-errors
  by-severity
  by-rule
  by-file
  by-definition)

(defstruct definition-bucket
  path
  name
  line
  (count 0)
  highest-severity
  (rules '()))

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
  (labels ((write-collapsed-character (character saw-whitespace stream)
             (if (json-whitespace-char-p character)
                 (progn
                   (unless saw-whitespace
                     (write-char #\Space stream))
                   t)
                 (progn
                   (write-char character stream)
                   nil))))
  (string-trim
   '(#\Space #\Tab #\Newline #\Return #\Page)
   (with-output-to-string (stream)
     (loop with saw-whitespace = nil
           for character across string
           do (setf saw-whitespace
                    (write-collapsed-character character
                                               saw-whitespace
                                               stream)))))))

(defun write-diagnostic-detail (stream diagnostic &key (indent "  "))
  (let ((explanation (clint/analyzer:analysis-diagnostic-explanation diagnostic))
        (suggestion (clint/analyzer:analysis-diagnostic-suggestion diagnostic)))
    (when explanation
      (format stream "~Adetail: ~A~%"
              indent
              (collapse-whitespace explanation)))
    (when suggestion
      (format stream "~Asuggestion: ~A~%" indent suggestion))))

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

(defun severity-count-pairs ()
  (mapcar (lambda (severity)
            (cons severity 0))
          +summary-severity-order+))

(defun severity-count (counts severity)
  (cdr (assoc severity counts)))

(defun increment-severity-count (counts severity)
  (let ((entry (assoc severity counts)))
    (when entry
      (incf (cdr entry))))
  counts)

(defun summary-severity-rank (severity)
  (if severity
      (clint/analyzer::severity-rank severity)
      -1))

(defun update-summary-table (table key severity)
  (let ((entry (gethash key table)))
    (if entry
        (progn
          (incf (car entry))
          (when (> (summary-severity-rank severity)
                   (summary-severity-rank (cdr entry)))
            (setf (cdr entry) severity)))
        (setf (gethash key table)
              (cons 1 severity)))))

(defun summary-bucket< (left right)
  (cond ((/= (summary-bucket-count left)
             (summary-bucket-count right))
         (> (summary-bucket-count left)
            (summary-bucket-count right)))
        ((/= (summary-severity-rank
              (summary-bucket-highest-severity left))
             (summary-severity-rank
              (summary-bucket-highest-severity right)))
         (> (summary-severity-rank
             (summary-bucket-highest-severity left))
            (summary-severity-rank
             (summary-bucket-highest-severity right))))
        (t
         (string< (summary-bucket-key left)
                  (summary-bucket-key right)))))

(defun summary-table-buckets (table)
  (stable-sort
   (loop for key being the hash-keys of table
           using (hash-value value)
         collect (make-summary-bucket :key key
                                      :count (car value)
                                      :highest-severity (cdr value)))
   #'summary-bucket<))

(defun build-diagnostic-summary (diagnostics)
  (let ((severity-counts (severity-count-pairs))
        (rule-table (make-hash-table :test #'equal))
        (file-table (make-hash-table :test #'equal)))
    (dolist (diagnostic diagnostics)
      (let ((severity (clint/analyzer:analysis-diagnostic-severity diagnostic))
            (rule-id (clint/analyzer:analysis-diagnostic-rule-id diagnostic))
            (path (clint/analyzer:analysis-diagnostic-path diagnostic)))
        (increment-severity-count severity-counts severity)
        (update-summary-table rule-table rule-id severity)
        (update-summary-table file-table path severity)))
    (make-diagnostic-summary
     :diagnostic-count (length diagnostics)
     :affected-file-count (hash-table-count file-table)
     :has-errors (> (severity-count severity-counts :error) 0)
     :by-severity severity-counts
     :by-rule (summary-table-buckets rule-table)
     :by-file (summary-table-buckets file-table)
     :by-definition (definition-buckets diagnostics))))

;;; Definition buckets: which top-level definitions to refactor first.

(defun diagnostic-definition-line (diagnostic)
  (let ((span (or (clint/analyzer::analysis-diagnostic-definition-span diagnostic)
                  (clint/analyzer:analysis-diagnostic-span diagnostic))))
    (or (and span (clint/analyzer:source-span-start-line span)) 1)))

(defun definition-bucket-key (diagnostic)
  (let ((name (clint/analyzer:analysis-diagnostic-definition-name diagnostic)))
    (when name
      (list (clint/analyzer:analysis-diagnostic-path diagnostic)
            (diagnostic-definition-line diagnostic)
            name))))

(defun add-to-definition-bucket (bucket diagnostic)
  (let ((severity (clint/analyzer:analysis-diagnostic-severity diagnostic))
        (rule-id (clint/analyzer:analysis-diagnostic-rule-id diagnostic)))
    (incf (definition-bucket-count bucket))
    (when (> (summary-severity-rank severity)
             (summary-severity-rank (definition-bucket-highest-severity bucket)))
      (setf (definition-bucket-highest-severity bucket) severity))
    (pushnew rule-id (definition-bucket-rules bucket) :test #'string=)
    bucket))

(defun definition-bucket< (left right)
  "Worst first: highest severity, then most findings, then path and line."
  (let ((left-rank (summary-severity-rank (definition-bucket-highest-severity left)))
        (right-rank (summary-severity-rank (definition-bucket-highest-severity right))))
    (cond ((/= left-rank right-rank) (> left-rank right-rank))
          ((/= (definition-bucket-count left) (definition-bucket-count right))
           (> (definition-bucket-count left) (definition-bucket-count right)))
          ((string/= (definition-bucket-path left) (definition-bucket-path right))
           (string< (definition-bucket-path left) (definition-bucket-path right)))
          (t (< (definition-bucket-line left) (definition-bucket-line right))))))

(defun definition-buckets (diagnostics)
  "One bucket per top-level definition with findings. Diagnostics outside
any definition are counted under by_file only."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (diagnostic diagnostics)
      (let ((key (definition-bucket-key diagnostic)))
        (when key
          (add-to-definition-bucket
           (or (gethash key table)
               (setf (gethash key table)
                     (make-definition-bucket :path (first key)
                                             :line (second key)
                                             :name (third key))))
           diagnostic))))
    (let ((buckets (loop for bucket being the hash-values of table
                         do (setf (definition-bucket-rules bucket)
                                  (sort (definition-bucket-rules bucket) #'string<))
                         collect bucket)))
      (stable-sort buckets #'definition-bucket<))))

(defun limit-buckets (buckets top)
  (if (and top (< top (length buckets)))
      (subseq buckets 0 top)
      buckets))

(defun summary-view-shown-p (view section)
  (or (string= view "all") (string= view section)))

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

(defun make-grouped-diagnostic-bucket-for (diagnostic)
  (make-grouped-diagnostic-bucket
   :key (diagnostic-group-key diagnostic)
   :label (diagnostic-group-label diagnostic)
   :diagnostics (list diagnostic)))

(defun find-grouped-diagnostic-bucket (diagnostic buckets)
  (find (diagnostic-group-key diagnostic)
        buckets
        :test #'equal
        :key #'grouped-diagnostic-bucket-key))

(defun add-diagnostic-to-bucket (diagnostic bucket)
  (push diagnostic (grouped-diagnostic-bucket-diagnostics bucket))
  bucket)

(defun extend-grouped-diagnostic-buckets (diagnostic buckets)
  (let ((bucket (find-grouped-diagnostic-bucket diagnostic buckets)))
    (if bucket
        (progn
          (add-diagnostic-to-bucket diagnostic bucket)
          buckets)
        (append buckets
                (list (make-grouped-diagnostic-bucket-for diagnostic))))))

(defun collect-grouped-diagnostic-buckets (diagnostics)
  (let ((buckets '()))
    (dolist (diagnostic diagnostics)
      (setf buckets
            (extend-grouped-diagnostic-buckets diagnostic buckets)))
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

(defun flush-grouped-file-diagnostics (stream current-path current-diagnostics first-file-p)
  (when current-path
    (unless first-file-p
      (terpri stream))
    (render-grouped-file-diagnostics current-path
                                    (nreverse current-diagnostics)
                                    stream)))

(defun render-grouped-text-diagnostics (diagnostics
                                        &optional (stream *standard-output*))
  (let ((current-path nil)
        (current-diagnostics '())
        (first-file-p t))
    (dolist (diagnostic diagnostics)
      (let ((path (clint/analyzer:analysis-diagnostic-path diagnostic)))
        (cond ((null current-path)
               (setf current-path path))
              ((not (string= current-path path))
               (flush-grouped-file-diagnostics stream
                                              current-path
                                              current-diagnostics
                                              first-file-p)
               (setf current-path path
                     current-diagnostics '()
                     first-file-p nil)))
        (push diagnostic current-diagnostics)))
    (flush-grouped-file-diagnostics stream
                                    current-path
                                    current-diagnostics
                                    first-file-p))
  (finish-output stream))

(defun render-summary-bucket-section (stream title buckets)
  (format stream "~A~%" title)
  (if buckets
      (dolist (bucket buckets)
        (format stream "  ~A: count=~D highest_severity=~A~%"
                (summary-bucket-key bucket)
                (summary-bucket-count bucket)
                (severity-string
                 (summary-bucket-highest-severity bucket))))
      (format stream "  (none)~%")))

(defun render-definition-bucket-section (stream buckets)
  (format stream "By definition~%")
  (if buckets
      (dolist (bucket buckets)
        (format stream "  ~A:~D ~A: count=~D highest_severity=~A rules=~{~A~^,~}~%"
                (definition-bucket-path bucket)
                (definition-bucket-line bucket)
                (definition-bucket-name bucket)
                (definition-bucket-count bucket)
                (severity-string (definition-bucket-highest-severity bucket))
                (definition-bucket-rules bucket)))
      (format stream "  (none)~%")))

(defun render-text-summary-totals (stream summary)
  (format stream "Summary~%")
  (format stream "  diagnostics: ~D~%"
          (diagnostic-summary-diagnostic-count summary))
  (format stream "  affected files: ~D~%"
          (diagnostic-summary-affected-file-count summary))
  (format stream "  definitions with findings: ~D~%"
          (length (diagnostic-summary-by-definition summary)))
  (format stream "  errors present: ~A~%"
          (if (diagnostic-summary-has-errors summary) "yes" "no"))
  (terpri stream)
  (format stream "By severity~%")
  (dolist (severity +summary-severity-order+)
    (format stream "  ~A: ~D~%"
            (severity-string severity)
            (severity-count (diagnostic-summary-by-severity summary)
                            severity))))

(defun render-text-summary (diagnostics &key (stream *standard-output*)
                                              (view "all") top)
  "Text summary. VIEW (all, definition, file, rule) picks the bucket lists to
show, TOP limits each list to its first N buckets."
  (let ((summary (build-diagnostic-summary diagnostics)))
    (render-text-summary-totals stream summary)
    (when (summary-view-shown-p view "rule")
      (terpri stream)
      (render-summary-bucket-section stream "By rule"
                                     (limit-buckets (diagnostic-summary-by-rule summary) top)))
    (when (summary-view-shown-p view "file")
      (terpri stream)
      (render-summary-bucket-section stream "By file"
                                     (limit-buckets (diagnostic-summary-by-file summary) top)))
    (when (summary-view-shown-p view "definition")
      (terpri stream)
      (render-definition-bucket-section
       stream (limit-buckets (diagnostic-summary-by-definition summary) top))))
  (finish-output stream))

(defun summary-bucket-json-object (bucket key-name)
  (make-json-object
   :entries (list
             (cons key-name
                   (summary-bucket-key bucket))
             (cons "count"
                   (summary-bucket-count bucket))
             (cons "highest_severity"
                   (severity-string
                    (summary-bucket-highest-severity bucket))))))

(defun severity-count-json-entries (summary)
  (mapcar (lambda (severity)
            (cons (severity-string severity)
                  (severity-count
                   (diagnostic-summary-by-severity summary)
                   severity)))
          +summary-severity-order+))

(defun summary-bucket-array (buckets key-name)
  (make-json-array
   :items (mapcar (lambda (bucket)
                    (summary-bucket-json-object bucket key-name))
                  buckets)))

(defun definition-bucket-json-object (bucket)
  (make-json-object
   :entries (list (cons "path" (definition-bucket-path bucket))
                  (cons "line" (definition-bucket-line bucket))
                  (cons "definition_name" (definition-bucket-name bucket))
                  (cons "count" (definition-bucket-count bucket))
                  (cons "highest_severity"
                        (severity-string (definition-bucket-highest-severity bucket)))
                  (cons "rules" (make-json-array
                                 :items (definition-bucket-rules bucket))))))

(defun definition-bucket-array (buckets)
  (make-json-array :items (mapcar #'definition-bucket-json-object buckets)))

(defun summary-section-json-entries (summary view top)
  "The by_* entries VIEW asks for, each limited to TOP buckets."
  (loop for (section key buckets encode)
          in (list (list "rule" "by_rule" (diagnostic-summary-by-rule summary)
                         (lambda (list) (summary-bucket-array list "rule_id")))
                   (list "file" "by_file" (diagnostic-summary-by-file summary)
                         (lambda (list) (summary-bucket-array list "path")))
                   (list "definition" "by_definition"
                         (diagnostic-summary-by-definition summary)
                         #'definition-bucket-array))
        when (summary-view-shown-p view section)
          collect (cons key (funcall encode (limit-buckets buckets top)))))

(defun diagnostic-summary-json-object (summary &key (view "all") top)
  (make-json-object
   :entries
   (append
    (list
     (cons "diagnostic_count"
           (diagnostic-summary-diagnostic-count summary))
     (cons "affected_file_count"
           (diagnostic-summary-affected-file-count summary))
     (cons "definition_count"
           (length (diagnostic-summary-by-definition summary)))
     (cons "has_errors"
           (diagnostic-summary-has-errors summary))
     (cons "by_severity"
           (make-json-object
            :entries (severity-count-json-entries summary))))
    (summary-section-json-entries summary view top))))

(defun render-json-summary (diagnostics &key (stream *standard-output*)
                                              (view "all") top)
  (write-json-value
   (diagnostic-summary-json-object
    (build-diagnostic-summary diagnostics)
    :view view
    :top top)
   stream)
  (finish-output stream))

(defun push-diagnostic-json-entry (entries key value)
  (if value
      (append entries (list (cons key value)))
      entries))

(defun diagnostic-core-json-entries (diagnostic span)
  (flet ((span-start (reader)
           (or (and span (funcall reader span))
               1)))
  (remove nil
          (list
           (cons "path"
                 (clint/analyzer:analysis-diagnostic-path diagnostic))
           (cons "line"
                 (span-start #'clint/analyzer:source-span-start-line))
           (cons "column"
                 (span-start #'clint/analyzer:source-span-start-column))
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
                 (clint/analyzer:analysis-diagnostic-message diagnostic)))
          :key #'cdr)))

(defun diagnostic-span-json-entries (span)
  (let ((entries '()))
    (when span
      (setf entries
            (push-diagnostic-json-entry
             entries
             "end_line"
             (clint/analyzer:source-span-end-line span)))
      (setf entries
            (push-diagnostic-json-entry
             entries
             "end_column"
             (clint/analyzer:source-span-end-column span))))
    entries))

(defun diagnostic-optional-json-entries (diagnostic)
  (let ((entries '()))
    (setf entries
          (push-diagnostic-json-entry
           entries
           "explanation"
           (clint/analyzer:analysis-diagnostic-explanation diagnostic)))
    (setf entries
          (push-diagnostic-json-entry
           entries
           "suggestion"
           (clint/analyzer:analysis-diagnostic-suggestion diagnostic)))
    (setf entries
          (push-diagnostic-json-entry
           entries
           "measured"
           (and (clint/analyzer:analysis-diagnostic-measured diagnostic)
                (plist-json-object
                 (clint/analyzer:analysis-diagnostic-measured diagnostic)))))
    (setf entries
          (push-diagnostic-json-entry
           entries
           "threshold"
           (and (clint/analyzer:analysis-diagnostic-threshold diagnostic)
                (plist-json-object
                 (clint/analyzer:analysis-diagnostic-threshold diagnostic)))))
    (setf entries
          (push-diagnostic-json-entry
           entries
           "locations"
           (locations-json-array
            (clint/analyzer:analysis-diagnostic-locations diagnostic))))
    entries))

(defun locations-json-array (locations)
  (when locations
    (make-json-array :items (mapcar #'plist-json-object locations))))

(defun diagnostic-json-object (diagnostic)
  (let* ((span (clint/analyzer:analysis-diagnostic-span diagnostic))
         (entries (diagnostic-core-json-entries diagnostic span)))
    (setf entries
          (append entries
                  (diagnostic-span-json-entries span)
                  (diagnostic-optional-json-entries diagnostic)))
    (make-json-object :entries entries)))

(defun render-json-diagnostics (diagnostics &optional (stream *standard-output*))
  (write-json-value
   (make-json-array
    :items (mapcar #'diagnostic-json-object diagnostics))
   stream)
  (finish-output stream))
