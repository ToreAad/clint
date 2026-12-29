(in-package #:clint/analyzer)

(defclass analyzer-cst-client (eclector.concrete-syntax-tree:cst-client)
  ())

(defun standard-package-indicator-p (package-indicator)
  "True if PACKAGE-INDICATOR names COMMON-LISP or KEYWORD, the two packages
every image has with the same symbols."
  (let ((package (find-package package-indicator)))
    (and package
         (or (eq package (find-package "COMMON-LISP"))
             (eq package (find-package "KEYWORD"))))))

(defmethod eclector.reader:interpret-symbol
    ((client analyzer-cst-client)
     (input-stream t)
     (package-indicator string)
     (symbol-name t)
     (internp t))
  (declare (ignore input-stream internp))
  ;; A qualified symbol is looked up for real only in COMMON-LISP and
  ;; KEYWORD. Any other package may be missing from the analyzer image, or
  ;; present in another version, or be a different package under the same
  ;; nickname; looking the symbol up there would make the result depend on
  ;; the image (backlog 025). The rules only need a stable placeholder.
  (if (standard-package-indicator-p package-indicator)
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

(defparameter +max-recovered-reader-errors+ 1000
  "Past this many reader errors the file is given up on, as it was at the
first one before backlog 027. A bound on the work, not a judgement: errors of
one kind are reported once however many there are.")

(defun parse-failure-diagnostic (path source-index failure-type condition
                                 &key recovered-p (repeats 0))
  "REPEATS: how many later errors in the file have the same report."
  (make-analysis-failure-diagnostic
   path
   failure-type
   (format nil "~A~[~:;~:* ~D more like it in this file.~]"
           (princ-to-string condition) repeats)
   :span (parse-diagnostic-span source-index condition)
   :recovered-p recovered-p))

(defun reader-error-groups (conditions)
  "CONDITIONS grouped by report text, as (text first-condition repeats) in
order of first occurrence. A file full of one unknown reader macro, such as
cl-interpol's #?, has one group."
  (let ((groups '()))
    (dolist (condition conditions (nreverse groups))
      (let* ((text (princ-to-string condition))
             (group (assoc text groups :test #'string=)))
        (if group
            (incf (third group))
            (push (list text condition 0) groups))))))

(defun recovered-reader-diagnostics (path source-index conditions)
  (loop for (nil condition repeats) in (reader-error-groups conditions)
        collect (parse-failure-diagnostic path source-index :reader condition
                                          :recovered-p t
                                          :repeats repeats)))

(defun finish-parse-success (path source-index forms recovered-conditions)
  "RECOVERED-CONDITIONS are the reader errors that were read past, in order."
  (values (nreverse forms)
          (recovered-reader-diagnostics path source-index recovered-conditions)
          nil
          nil))

(defun finish-parse-failure (path source-index failure-type condition)
  (values '()
          (list (parse-failure-diagnostic path
                                         source-index
                                         failure-type
                                         condition))
          t
          failure-type))

(defun reader-error-recover-restart (condition)
  "Eclector's RECOVER restart for CONDITION, unless the input ended inside a
form: an unbalanced file stays one parse error."
  (and (not (typep condition 'eclector.base:end-of-file))
       (find-restart 'eclector.reader:recover condition)))

(defun call-reading-past-reader-errors (function record)
  "Call FUNCTION. A reader error Eclector can recover from is passed to
RECORD and then read past, unless RECORD returns false."
  (handler-bind
      ((eclector.base:stream-position-reader-error
         (lambda (condition)
           (let ((restart (reader-error-recover-restart condition)))
             (when (and restart (funcall record condition))
               (invoke-restart restart))))))
    (funcall function)))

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

(defun source-package ()
  (find-package '#:clint/analyzer/source))

(defun collect-top-level-forms (client source-index content end-of-input)
  (with-input-from-string (stream content)
    (loop with *package* = (source-package)
          with forms = '()
          for result = (read-next-top-level-form client stream end-of-input)
          until (eq result end-of-input)
          do (push (make-top-level-parsed-form source-index result) forms)
          finally (return forms))))

(defun parse-top-level-forms (path source-index content)
  "Returns the forms, the diagnostics of the reader errors that were read
past (backlog 027), and for a file that could not be read at all a true
third value and the failure type."
  (let ((client (make-parser-client))
        (end-of-input (gensym "EOF"))
        (recovered '()))
    (flet ((read-forms ()
             (collect-top-level-forms client source-index content end-of-input))
           (record (condition)
             (when (< (length recovered) +max-recovered-reader-errors+)
               (push condition recovered)))
           (fail (failure-type condition)
             ;; After a recovery a later failure may be its consequence:
             ;; report the first error, as before.
             (if recovered
                 (finish-parse-failure path source-index :reader
                                       (car (last recovered)))
                 (finish-parse-failure path source-index failure-type
                                       condition))))
      (handler-case
          (finish-parse-success
           path
           source-index
           (call-reading-past-reader-errors #'read-forms #'record)
           (reverse recovered))
        (eclector.base:end-of-file (condition)
          (fail :parse condition))
        (eclector.base:stream-position-reader-error (condition)
          (fail :reader condition))))))
