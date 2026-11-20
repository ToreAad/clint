(in-package #:clint)

;;; Baselines, for adopting clint in a codebase with existing findings.
;;; --write-baseline FILE records the current findings; --baseline FILE then
;;; reports only findings beyond it. A finding is identified by its file
;;; (relative to the baseline file's directory), rule, severity and
;;; definition name, not its line, so edits that move code don't make old
;;; findings look new. Each identity has a count: three known warnings in a
;;; definition stay quiet, a fourth is new. A warning that becomes an error
;;; is new, because severity is part of the identity.

(defparameter +baseline-version+ 1)

(defun baseline-directory (baseline-path)
  (uiop:pathname-directory-pathname (merge-pathnames baseline-path)))

(defun baseline-relative-path (path directory)
  (normalized-path-string (enough-namestring (pathname path) directory)))

(defun diagnostic-baseline-key (diagnostic directory)
  (list (baseline-relative-path (clint/analyzer:analysis-diagnostic-path diagnostic)
                                directory)
        (clint/analyzer:analysis-diagnostic-rule-id diagnostic)
        (severity-string (clint/analyzer:analysis-diagnostic-severity diagnostic))
        (or (clint/analyzer:analysis-diagnostic-definition-name diagnostic) "")))

(defun count-baseline-keys (diagnostics directory)
  "Alist of (key . count) in first-seen order."
  (let ((counts '()))
    (dolist (diagnostic diagnostics)
      (let* ((key (diagnostic-baseline-key diagnostic directory))
             (entry (assoc key counts :test #'equal)))
        (if entry
            (incf (cdr entry))
            (push (cons key 1) counts))))
    (nreverse counts)))

;;; Writing

(defun baseline-entry-json (entry)
  (destructuring-bind ((path rule-id severity definition-name) . count) entry
    (make-json-object
     :entries (list (cons "path" path)
                    (cons "rule_id" rule-id)
                    (cons "severity" severity)
                    (cons "definition_name" definition-name)
                    (cons "count" count)))))

(defun baseline-json (diagnostics directory)
  (make-json-object
   :entries (list (cons "version" +baseline-version+)
                  (cons "findings"
                        (make-json-array
                         :items (mapcar #'baseline-entry-json
                                        (count-baseline-keys diagnostics
                                                             directory)))))))

(defun write-baseline-file (diagnostics path)
  (with-open-file (stream path :direction :output
                               :if-exists :supersede
                               :if-does-not-exist :create)
    (write-json-value (baseline-json diagnostics (baseline-directory path))
                      stream)
    (terpri stream))
  (format *error-output* "clint: wrote a baseline of ~D finding~:P to ~A~%"
          (length diagnostics) path)
  (finish-output *error-output*))

;;; Reading

(defun baseline-entry-field (object key description)
  (let ((value (json-object-value object key)))
    (unless (stringp value)
      (usage-error "~A.~A must be a string" description key))
    value))

(defun parse-baseline-entry (object description)
  (ensure-json-object-with-keys
   object '("path" "rule_id" "severity" "definition_name" "count") description)
  (let ((count (json-object-value object "count")))
    (unless (and (integerp count) (plusp count))
      (usage-error "~A.count must be a positive integer" description))
    (cons (mapcar (lambda (key) (baseline-entry-field object key description))
                  '("path" "rule_id" "severity" "definition_name"))
          count)))

(defun parse-baseline (value path)
  (let ((description (format nil "baseline ~A" path)))
    (ensure-json-object-with-keys value '("version" "findings") description)
    (unless (eql (json-object-value value "version") +baseline-version+)
      (usage-error "~A has unsupported version ~S; expected ~D"
                   description (json-object-value value "version")
                   +baseline-version+))
    (let ((findings (json-object-value value "findings")))
      (unless (json-array-p findings)
        (usage-error "~A.findings must be an array" description))
      (loop for item in (json-array-items findings)
            for index from 0
            collect (parse-baseline-entry
                     item (format nil "~A.findings[~D]" description index))))))

(defun load-baseline (path)
  (parse-baseline (load-json-config-file path :description "baseline") path))

;;; Filtering

(defun diagnostics-beyond-baseline (diagnostics baseline-path)
  "The DIAGNOSTICS the baseline does not account for, and how many it did.
For each identity the first COUNT diagnostics (in sorted order) are known."
  (let ((remaining (make-hash-table :test #'equal))
        (directory (baseline-directory baseline-path))
        (known 0))
    (loop for (key . count) in (load-baseline baseline-path)
          do (incf (gethash key remaining 0) count))
    (values (loop for diagnostic in diagnostics
                  for key = (diagnostic-baseline-key diagnostic directory)
                  if (plusp (gethash key remaining 0))
                    do (decf (gethash key remaining))
                       (incf known)
                  else
                    collect diagnostic)
            known)))

(defun report-baseline-matches (known baseline-path)
  (when (plusp known)
    (format *error-output* "clint: ~D known finding~:P in baseline ~A not shown~%"
            known baseline-path)
    (finish-output *error-output*)))
