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
      (let ((placeholder (make-symbol symbol-name)))
        ;; Remember the qualifier so duplicate-definition can tell
        ;; foo:bar from baz:bar.
        (setf (get placeholder 'package-indicator) package-indicator)
        placeholder)))

(defmethod eclector.reader:evaluate-expression
    ((client analyzer-cst-client) (expression t))
  ;; #.(form) must not run while a file is linted (backlog 023): the file is
  ;; data, and its code may need an image the analyzer does not have. The
  ;; value is unknown, so it reads as a placeholder symbol.
  (make-symbol "READ-TIME-VALUE"))

(defun make-parser-client ()
  (make-instance 'analyzer-cst-client))

(defun parse-diagnostic-offsets (condition)
  (let ((stream-position (eclector.base:stream-position condition)))
    (when (integerp stream-position)
      (values (+ stream-position
                 (eclector.base:position-offset condition))
              (+ stream-position
                 (eclector.base:position-offset condition)
                 (eclector.base:range-length condition))))))

(defun parse-diagnostic-span (source-index condition)
  (multiple-value-bind (start-offset end-offset)
      (parse-diagnostic-offsets condition)
    (when start-offset
      (make-source-span-from-offsets source-index start-offset end-offset))))

(defun parse-failure-diagnostic (path source-index failure-type condition)
  (make-analysis-failure-diagnostic
   path
   failure-type
   (princ-to-string condition)
   :span (parse-diagnostic-span source-index condition)))

(defun finish-parse-success (forms)
  (values (nreverse forms) '() nil nil))

(defun finish-parse-failure (path source-index failure-type condition)
  (values '()
          (list (parse-failure-diagnostic path
                                         source-index
                                         failure-type
                                         condition))
          t
          failure-type))

(defun read-next-top-level-form (client stream end-of-input)
  (multiple-value-bind (result orphan-results)
      (eclector.parse-result:read client stream nil end-of-input)
    (declare (ignore orphan-results))
    result))

(defun make-top-level-parsed-form (source-index result)
  (make-parsed-form :cst result
                    :span (source-range-span
                           source-index
                           (cst:source result))))

(defun collect-top-level-forms (client source-index content end-of-input)
  (with-input-from-string (stream content)
    (loop with forms = '()
          for result = (read-next-top-level-form client stream end-of-input)
          until (eq result end-of-input)
          do (push (make-top-level-parsed-form source-index result) forms)
          finally (return forms))))

(defun parse-top-level-forms (path source-index content)
  (let ((client (make-parser-client))
        (end-of-input (gensym "EOF")))
    (handler-case
        (finish-parse-success
         (collect-top-level-forms client source-index content end-of-input))
      (eclector.base:end-of-file (condition)
        (finish-parse-failure path source-index :parse condition))
      (eclector.base:stream-position-reader-error (condition)
        (finish-parse-failure path source-index :reader condition)))))
