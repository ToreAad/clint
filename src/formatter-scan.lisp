(in-package #:clint/formatter)

;;; A scanner for the formatter. It finds lists, atoms, strings and comments
;;; by their text alone, the way an editor does: it never interns a symbol,
;;; runs a reader macro or evaluates #. forms, and it keeps what the reader
;;; throws away (comments, forms behind #+ and #-). The analyzer's Eclector
;;; parse is the wrong tool here: a formatter has to see the file as written.

(define-condition format-error (error)
  ((message :initarg :message :reader format-error-message)
   (line :initarg :line :reader format-error-line)
   (column :initarg :column :reader format-error-column))
  (:report (lambda (condition stream)
             (write-string (format-error-message condition) stream))))

(defstruct node
  "A list or an atom. START is the first character, reader prefixes such as
' and #' included; OPEN is the open parenthesis of a list, or the first
character of an atom after its prefixes; END is just past the last character."
  kind
  start
  open
  end
  (children '()))

(defun node-text (text node)
  "NODE as written, without the reader prefixes before it."
  (subseq text (node-open node) (node-end node)))

(defstruct scan
  text
  (position 0)
  ;; (start . end) of every string, block comment and atom that spans lines:
  ;; the lines inside them are not the formatter's to change.
  (protected '())
  ;; Where each ; comment starts.
  (comments '()))

(defun whitespace-char-p (character)
  (member character '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun terminating-char-p (character)
  (or (whitespace-char-p character)
      (find character "()\";'`,")))

(defun scan-char (scan &optional (offset 0))
  (let ((index (+ (scan-position scan) offset))
        (text (scan-text scan)))
    (and (< index (length text)) (char text index))))

(defun offset-line-and-column (text offset)
  "1-based line and column of OFFSET in TEXT."
  (let ((line-start (let ((newline (position #\Newline text
                                             :end offset :from-end t)))
                      (if newline (1+ newline) 0))))
    (values (1+ (count #\Newline text :end offset))
            (1+ (- offset line-start)))))

(defun scan-error (scan offset format-control &rest format-arguments)
  (multiple-value-bind (line column)
      (offset-line-and-column (scan-text scan) offset)
    (error 'format-error
           :message (apply #'format nil format-control format-arguments)
           :line line
           :column column)))

(defun note-protected-range (scan start)
  "Remember START..position if it spans more than one line."
  (let ((end (scan-position scan)))
    (when (find #\Newline (scan-text scan) :start start :end end)
      (push (cons start end) (scan-protected scan)))))

(defun skip-line-comment (scan)
  (push (scan-position scan) (scan-comments scan))
  (let ((newline (position #\Newline (scan-text scan)
                           :start (scan-position scan))))
    (setf (scan-position scan)
          (or newline (length (scan-text scan))))))

(defun skip-block-comment (scan)
  "Skip a #| ... |# comment, which may nest."
  (let ((start (scan-position scan))
        (depth 0))
    (loop
      (cond ((null (scan-char scan))
             (scan-error scan start "unterminated #| comment"))
            ((and (eql (scan-char scan) #\#) (eql (scan-char scan 1) #\|))
             (incf depth)
             (incf (scan-position scan) 2))
            ((and (eql (scan-char scan) #\|) (eql (scan-char scan 1) #\#))
             (decf depth)
             (incf (scan-position scan) 2)
             (when (zerop depth)
               (return)))
            (t
             (incf (scan-position scan)))))
    (note-protected-range scan start)))

(defun skip-delimited (scan delimiter description)
  "Skip from the DELIMITER at the position to the matching one; a backslash
escapes the next character."
  (let ((start (scan-position scan)))
    (incf (scan-position scan))
    (loop
      (let ((character (scan-char scan)))
        (cond ((null character)
               (scan-error scan start "unterminated ~A" description))
              ((char= character #\\)
               (incf (scan-position scan) 2))
              ((char= character delimiter)
               (incf (scan-position scan))
               (return))
              (t
               (incf (scan-position scan))))))))

(defun skip-token (scan)
  "Skip a symbol, number or # token. #\\( and |a b| are single tokens."
  (when (and (eql (scan-char scan) #\#) (eql (scan-char scan 1) #\\))
    ;; The character after #\ belongs to the token whatever it is.
    (incf (scan-position scan) (if (scan-char scan 2) 3 2)))
  (loop for character = (scan-char scan)
        while (and character (not (terminating-char-p character)))
        do (cond ((char= character #\\)
                  (incf (scan-position scan) (if (scan-char scan 1) 2 1)))
                 ((char= character #\|)
                  (skip-delimited scan #\| "|symbol|"))
                 (t
                  (incf (scan-position scan))))))

(defun skip-reader-prefixes (scan)
  "Skip quote, backquote, unquote and #' before an element."
  (loop
    (let ((character (scan-char scan)))
      (cond ((member character '(#\' #\`))
             (incf (scan-position scan)))
            ((eql character #\,)
             (incf (scan-position scan)
                   (if (member (scan-char scan 1) '(#\@ #\.)) 2 1)))
            ((and (eql character #\#) (eql (scan-char scan 1) #\'))
             (incf (scan-position scan) 2))
            (t
             (return))))))

(defun scan-list (scan start)
  (let ((open (scan-position scan)))
    (incf (scan-position scan))
    (let ((children (scan-elements scan open)))
      (make-node :kind :list
                 :start start
                 :open open
                 :end (scan-position scan)
                 :children children))))

(defun scan-atom (scan start)
  (let ((open (scan-position scan)))
    (if (eql (scan-char scan) #\")
        (skip-delimited scan #\" "string")
        (skip-token scan))
    (cond ((and (eql (scan-char scan) #\()
                (< open (scan-position scan))
                (char= (char (scan-text scan) open) #\#))
           ;; #( #S( #2A( #.( and friends: a list with a longer prefix.
           (scan-list scan start))
          (t
           (note-protected-range scan open)
           (make-node :kind :atom
                      :start start
                      :open open
                      :end (scan-position scan))))))

(defun scan-element (scan)
  (let ((start (scan-position scan)))
    (skip-reader-prefixes scan)
    (if (eql (scan-char scan) #\()
        (scan-list scan start)
        (scan-atom scan start))))

(defun skip-whitespace-and-comments (scan)
  (loop
    (let ((character (scan-char scan)))
      (cond ((null character)
             (return))
            ((whitespace-char-p character)
             (incf (scan-position scan)))
            ((char= character #\;)
             (skip-line-comment scan))
            ((and (char= character #\#) (eql (scan-char scan 1) #\|))
             (skip-block-comment scan))
            (t
             (return))))))

(defun scan-elements (scan &optional open)
  "The elements up to the parenthesis that closes the list opened at OPEN, or
up to the end of the text at top level."
  (let ((elements '()))
    (loop
      (skip-whitespace-and-comments scan)
      (let ((character (scan-char scan)))
        (cond ((null character)
               (when open
                 (scan-error scan open "this ( is never closed"))
               (return))
              ((char= character #\))
               (unless open
                 (scan-error scan (scan-position scan)
                             "this ) closes nothing"))
               (incf (scan-position scan))
               (return))
              (t
               (push (scan-element scan) elements)))))
    (nreverse elements)))

(defun scan-source (text)
  "The top-level nodes of TEXT, its protected ranges in source order, and where
its ; comments start."
  (let* ((scan (make-scan :text text))
         (nodes (scan-elements scan)))
    (values nodes
            (sort (scan-protected scan) #'< :key #'car)
            (scan-comments scan))))
