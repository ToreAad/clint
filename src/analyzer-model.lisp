(in-package #:clint/analyzer)

(defstruct source-span
  start-line
  start-column
  end-line
  end-column)

(defstruct parsed-form
  cst
  span)

(defstruct analysis-diagnostic
  path
  span
  severity
  rule-id
  message
  definition-name
  definition-span
  in-test-definition-p
  explanation
  suggestion
  measured
  threshold
  failure-type
  locations)

(defstruct analysis-result
  path
  forms
  diagnostics
  parse-failed-p
  failure-type
  definitions)

(defvar *dialect* :lisp
  "The language of the form being analyzed: :LISP or :COALTON. ANALYZE-FILE
binds it for the file (a .coal file is Coalton throughout), each analysis
unit binds it for its form, and the walks rebind it where one language is
written inside the other. See src/analyzer-coalton.lisp.")

(defstruct analysis-unit
  "One form the rules treat as a unit, with its dialect: a top-level Lisp
form, or one of the forms inside a COALTON-TOPLEVEL block."
  cst
  dialect)

(defmacro with-analysis-unit ((cst unit) &body body)
  "Run BODY with CST bound to UNIT's form, in UNIT's dialect."
  (let ((unit-var (gensym "UNIT")))
    `(let* ((,unit-var ,unit)
            (,cst (analysis-unit-cst ,unit-var))
            (*dialect* (analysis-unit-dialect ,unit-var)))
       ,@body)))

(defstruct (source-index
            (:constructor %make-source-index (content line-starts)))
  content
  line-starts)

(defun build-source-index (content)
  (let ((line-starts (make-array 1
                                 :element-type 'fixnum
                                 :adjustable t
                                 :fill-pointer 1
                                 :initial-element 0)))
    (loop for index from 0 below (length content)
          when (char= (char content index) #\Newline)
            do (vector-push-extend (1+ index) line-starts))
    (%make-source-index content line-starts)))

(defun offset-location (source-index offset)
  (when (integerp offset)
    (let* ((line-starts (source-index-line-starts source-index))
           (high (1- (length line-starts)))
           (best 0))
      (loop with low = 0
            while (<= low high)
            do (let* ((middle (truncate (+ low high) 2))
                      (line-start (aref line-starts middle)))
                 (if (<= line-start offset)
                     (setf best middle
                           low (1+ middle))
                     (setf high (1- middle)))))
      (let ((line-start (aref line-starts best)))
        (values (1+ best)
                (1+ (- offset line-start)))))))

(defun make-source-span-from-offsets (source-index start-offset
                                      &optional end-offset)
  (multiple-value-bind (start-line start-column)
      (offset-location source-index start-offset)
    (when (and start-line start-column)
      (multiple-value-bind (end-line end-column)
          (offset-location source-index end-offset)
        (make-source-span :start-line start-line
                          :start-column start-column
                          :end-line end-line
                          :end-column end-column)))))

(defun source-range-span (source-index source-range)
  (when (consp source-range)
    (make-source-span-from-offsets source-index
                                   (car source-range)
                                   (cdr source-range))))

(defun analysis-failure-rule-id (failure-type)
  (ecase failure-type
    (:parse "parse-error")
    (:reader "reader-error")
    (:analyzer-runtime "analyzer-runtime-error")))

(defun analysis-failure-message (failure-type)
  (ecase failure-type
    (:parse "unable to analyze file due to parse error")
    (:reader "unable to analyze file due to reader error")
    (:analyzer-runtime
     "unable to analyze file due to analyzer runtime error")))

(defun analysis-failure-parse-stage-p (failure-type)
  (member failure-type '(:parse :reader) :test #'eq))

(defparameter +recovered-reader-error-message+
  "unable to read a form due to reader error; the rest of the file was analyzed")

(defun make-analysis-failure-diagnostic (path failure-type explanation
                                         &key span recovered-p)
  "RECOVERED-P: the reader read past the error and the file was analyzed
(backlog 027), so the message must not say that it was not."
  (make-analysis-diagnostic
   :path path
   :span span
   :severity :error
   :rule-id (analysis-failure-rule-id failure-type)
   :message (if recovered-p
                +recovered-reader-error-message+
                (analysis-failure-message failure-type))
   :explanation explanation
   :suggestion nil
   :measured nil
   :threshold nil
   :failure-type failure-type))
