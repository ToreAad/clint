(in-package #:clint)

(define-condition json-parse-error (error)
  ((message :initarg :message :reader json-parse-error-message)))

(defmethod print-object ((condition json-parse-error) stream)
  (print-unreadable-object (condition stream :type t :identity nil)
    (write-string (json-parse-error-message condition) stream)))

(defstruct json-object
  entries)

(defstruct json-array
  items)

(defparameter +json-null+ (list :json-null))

(defun json-null-p (value)
  (eq value +json-null+))

(defun json-error (format-control &rest format-arguments)
  (error 'json-parse-error
         :message (apply #'format nil format-control format-arguments)))

(defun json-whitespace-char-p (character)
  (or (char= character #\Space)
      (char= character #\Tab)
      (char= character #\Return)
      (char= character #\Newline)))

(defun json-delimiter-char-p (character)
  (or (json-whitespace-char-p character)
      (char= character #\,)
      (char= character #\])
      (char= character #\})))

(defun skip-json-whitespace (content index)
  (loop while (and (< index (length content))
                   (json-whitespace-char-p (char content index)))
        do (incf index)
        finally (return index)))

(defun ensure-json-string-start (content index)
  (unless (and (< index (length content))
               (char= (char content index) #\"))
    (json-error "expected JSON string at index ~D" index)))

(defun decode-json-unicode-escape (content escape-index cursor buffer)
  (let ((unicode-end (+ escape-index 5)))
    (when (> unicode-end (length content))
      (json-error "unterminated JSON unicode escape at index ~D" cursor))
    (let* ((hex-digits (subseq content (1+ escape-index)
                               unicode-end))
           (code-point (parse-integer hex-digits :radix 16))
           (decoded-character (code-char code-point)))
      (unless decoded-character
        (json-error "unsupported JSON unicode escape \\u~A"
                    hex-digits))
      (write-char decoded-character buffer))
    (1- unicode-end)))

(defun write-json-escaped-character (content cursor buffer)
  (let ((escape-index (1+ cursor)))
    (when (>= escape-index (length content))
      (json-error "unterminated JSON escape at index ~D" cursor))
    (let ((escape-character (char content escape-index)))
      (case escape-character
        (#\" (write-char #\" buffer))
        (#\\ (write-char #\\ buffer))
        (#\/ (write-char #\/ buffer))
        (#\b (write-char #\Backspace buffer))
        (#\f (write-char #\Page buffer))
        (#\n (write-char #\Newline buffer))
        (#\r (write-char #\Return buffer))
        (#\t (write-char #\Tab buffer))
        (#\u
         (return-from write-json-escaped-character
           (decode-json-unicode-escape content escape-index cursor buffer)))
        (t
         (json-error "invalid JSON escape ~C at index ~D"
                     escape-character
                     escape-index))))
    escape-index))

(defun parse-json-string-literal (content index)
  (ensure-json-string-start content index)
  (let ((buffer (make-string-output-stream)))
    (loop with cursor = (1+ index)
          while (< cursor (length content))
          do (let ((character (char content cursor)))
               (cond
                 ((char= character #\")
                 (return (values (get-output-stream-string buffer)
                                  (1+ cursor))))
                 ((char= character #\\)
                  (setf cursor
                        (write-json-escaped-character content cursor buffer)))
                 ((char< character #\Space)
                  (json-error "unescaped control character in JSON string at index ~D"
                              cursor))
                 (t
                  (write-char character buffer)))
               (incf cursor))
          finally (json-error "unterminated JSON string starting at index ~D" index))))

(defun json-number-token-end (content index)
  (loop with end = index
        while (and (< end (length content))
                   (not (json-delimiter-char-p (char content end))))
        do (incf end)
        finally (return end)))

(defun read-json-number-token (token index)
  (let ((*read-eval* nil))
    (multiple-value-bind (value consumed)
        (read-from-string token nil nil)
      (unless (and value
                   (= consumed (length token))
                   (numberp value))
        (json-error "invalid JSON number ~S at index ~D" token index))
      value)))

(defun parse-json-number-literal (content index)
  (let* ((end (json-number-token-end content index))
         (token (subseq content index end)))
    (values (read-json-number-token token index) end)))

(defun parse-json-literal (content index)
  (cond ((and (<= (+ index 4) (length content))
              (string= "true" content :start2 index :end2 (+ index 4)))
         (values t (+ index 4)))
        ((and (<= (+ index 5) (length content))
              (string= "false" content :start2 index :end2 (+ index 5)))
         (values nil (+ index 5)))
        ((and (<= (+ index 4) (length content))
              (string= "null" content :start2 index :end2 (+ index 4)))
         (values +json-null+ (+ index 4)))
        (t
         (json-error "unexpected JSON token at index ~D" index))))

(defun finish-empty-json-array (content cursor)
  (when (and (< cursor (length content))
             (char= (char content cursor) #\]))
    (return-from finish-empty-json-array
      (values (make-json-array :items '())
              (1+ cursor)))))

(defun finish-empty-json-object (content cursor)
  (when (and (< cursor (length content))
             (char= (char content cursor) #\}))
    (return-from finish-empty-json-object
      (values (make-json-object :entries '())
              (1+ cursor)))))

(defun parse-json-array-item (content cursor items)
  (multiple-value-bind (item next-cursor)
      (parse-json-value content cursor)
    (push item items)
    (values items
            (skip-json-whitespace content next-cursor))))

(defun parse-json-array (content index)
  (let ((items '())
        (cursor (skip-json-whitespace content (1+ index))))
    (multiple-value-bind (empty-array next-cursor)
        (finish-empty-json-array content cursor)
      (when empty-array
        (return-from parse-json-array
          (values empty-array next-cursor))))
    (loop
      (multiple-value-setq (items cursor)
        (parse-json-array-item content cursor items))
      (when (>= cursor (length content))
        (json-error "unterminated JSON array starting at index ~D" index))
      (case (char content cursor)
        (#\,
         (setf cursor (skip-json-whitespace content (1+ cursor))))
        (#\]
         (return (values (make-json-array :items (nreverse items))
                         (1+ cursor))))
        (t
         (json-error "expected ',' or ']' at index ~D" cursor))))))

(defun parse-json-object-entry (content cursor entries)
  (multiple-value-bind (key next-cursor)
      (parse-json-string-literal content cursor)
    (setf cursor (skip-json-whitespace content next-cursor))
    (unless (and (< cursor (length content))
                 (char= (char content cursor) #\:))
      (json-error "expected ':' after JSON object key at index ~D"
                  cursor))
    (setf cursor (skip-json-whitespace content (1+ cursor)))
    (multiple-value-bind (value value-cursor)
        (parse-json-value content cursor)
      (push (cons key value) entries)
      (values entries
              (skip-json-whitespace content value-cursor)))))

(defun parse-json-object (content index)
  (let ((entries '())
        (cursor (skip-json-whitespace content (1+ index))))
    (multiple-value-bind (empty-object next-cursor)
        (finish-empty-json-object content cursor)
      (when empty-object
        (return-from parse-json-object
          (values empty-object next-cursor))))
    (loop
      (multiple-value-setq (entries cursor)
        (parse-json-object-entry content cursor entries))
      (when (>= cursor (length content))
        (json-error "unterminated JSON object starting at index ~D" index))
      (case (char content cursor)
        (#\,
         (setf cursor (skip-json-whitespace content (1+ cursor))))
        (#\}
         (return (values (make-json-object :entries (nreverse entries))
                         (1+ cursor))))
        (t
         (json-error "expected ',' or '}' at index ~D" cursor))))))

(defun parse-json-value (content index)
  (let ((cursor (skip-json-whitespace content index)))
    (when (>= cursor (length content))
      (json-error "unexpected end of JSON input"))
    (case (char content cursor)
      (#\" (parse-json-string-literal content cursor))
      (#\{ (parse-json-object content cursor))
      (#\[ (parse-json-array content cursor))
      ((#\- #\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9)
       (parse-json-number-literal content cursor))
      (t
       (parse-json-literal content cursor)))))

(defun write-json-object (value stream)
  (write-char #\{ stream)
  (loop for (key . object-value) in (json-object-entries value)
        for first = t then nil
        do (unless first
             (write-char #\, stream))
           (write-json-string-escaped key stream)
           (write-char #\: stream)
           (write-json-value object-value stream))
  (write-char #\} stream))

(defun write-json-array (value stream)
  (write-char #\[ stream)
  (loop for item in (json-array-items value)
        for first = t then nil
        do (unless first
             (write-char #\, stream))
           (write-json-value item stream))
  (write-char #\] stream))

(defun parse-json-string (content)
  (multiple-value-bind (value index)
      (parse-json-value content 0)
    (let ((cursor (skip-json-whitespace content index)))
      (unless (= cursor (length content))
        (json-error "unexpected trailing JSON content at index ~D" cursor))
      value)))

(defun json-object-value (object key)
  (unless (json-object-p object)
    (error "Expected JSON object, got ~S" object))
  (let ((entry (assoc key (json-object-entries object) :test #'string=)))
    (values (cdr entry)
            (not (null entry)))))

(defun plist-json-object (plist)
  (make-json-object
   :entries (loop for (key value) on plist by #'cddr
                  collect (cons (string-downcase (symbol-name key)) value))))

(defun write-json-string-escaped (string stream)
  (write-char #\" stream)
  (loop for character across string
        do (cond
             ((char= character #\")
              (write-string "\\\"" stream))
             ((char= character #\\)
              (write-string "\\\\" stream))
             ((char= character #\Backspace)
              (write-string "\\b" stream))
             ((char= character #\Page)
              (write-string "\\f" stream))
             ((char= character #\Newline)
              (write-string "\\n" stream))
             ((char= character #\Return)
              (write-string "\\r" stream))
             ((char= character #\Tab)
              (write-string "\\t" stream))
             ((char< character #\Space)
              (format stream "\\u~4,'0X" (char-code character)))
             (t
              (write-char character stream))))
  (write-char #\" stream))

(defun write-json-value (value stream)
  (cond ((json-object-p value)
         (write-json-object value stream))
        ((json-array-p value)
         (write-json-array value stream))
        ((stringp value)
         (write-json-string-escaped value stream))
        ((numberp value)
         (princ value stream))
        ((eq value t)
         (write-string "true" stream))
        ((null value)
         (write-string "false" stream))
        ((json-null-p value)
         (write-string "null" stream))
        (t
         (error "Cannot encode unsupported JSON value ~S" value))))

(defun json-to-string (value)
  (with-output-to-string (stream)
    (write-json-value value stream)))
