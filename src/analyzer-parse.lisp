(in-package #:clint/analyzer)

(defclass analyzer-cst-client (eclector.concrete-syntax-tree:cst-client)
  ())

(defmethod eclector.reader:interpret-symbol
    ((client analyzer-cst-client)
     (input-stream t)
     (package-indicator string)
     (symbol-name t)
     (internp t))
  (declare (ignore input-stream internp))
  ;; Keep reading when source refers to packages that are not loaded in the
  ;; analyzer image yet. The analyzer only needs a stable symbol placeholder to
  ;; keep walking the CST; package identity for these unresolved symbols is not
  ;; required for the current rule set.
  (if (find-package package-indicator)
      (call-next-method)
      (make-symbol symbol-name)))

(defun make-parser-client ()
  (make-instance 'analyzer-cst-client))

(defun parse-diagnostic-span (source-index condition)
  (let ((stream-position (eclector.base:stream-position condition)))
    (when (integerp stream-position)
      (let* ((start-offset (+ stream-position
                              (eclector.base:position-offset condition)))
             (end-offset (+ start-offset
                            (eclector.base:range-length condition))))
        (make-source-span-from-offsets source-index start-offset end-offset)))))

(defun parse-failure-diagnostic (path source-index condition)
  (make-analysis-diagnostic
   :path path
   :span (parse-diagnostic-span source-index condition)
   :severity :error
   :rule-id "parse-error"
   :message "unable to analyze file due to parse error"
   :explanation (princ-to-string condition)
   :suggestion nil
   :measured nil
   :threshold nil))

(defun parse-top-level-forms (path source-index content)
  (let ((client (make-parser-client))
        (end-of-input (gensym "EOF"))
        (forms '()))
    (labels ((finish-success ()
               (values (nreverse forms) '() nil))
             (finish-parse-failure (condition)
               (values '()
                       (list (parse-failure-diagnostic path
                                                      source-index
                                                      condition))
                       t)))
      (handler-case
          (with-input-from-string (stream content)
            (loop
              (multiple-value-bind (result orphan-results)
                  (eclector.parse-result:read client stream nil end-of-input)
                (declare (ignore orphan-results))
                (when (eq result end-of-input)
                  (return (finish-success)))
                (push (make-parsed-form :cst result
                                        :span (source-range-span
                                               source-index
                                               (cst:source result)))
                      forms))))
        (eclector.base:end-of-file (condition)
          (finish-parse-failure condition))
        (eclector.base:stream-position-reader-error (condition)
          (finish-parse-failure condition))))))
