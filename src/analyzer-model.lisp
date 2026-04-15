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
  explanation
  suggestion
  measured
  threshold)

(defstruct analysis-result
  path
  forms
  diagnostics
  parse-failed-p)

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
