(in-package #:clint/formatter)

;;; Lines and columns, and Coalton indentation. The rules are the ones Emacs
;;; applies to the Coalton standard library:
;;;
;;;   (function argument      (function            (define (f x)
;;;             argument)      argument)             body)
;;;
;;; A list that does not start with a symbol (a binding list, a MATCH clause)
;;; lines up with its first element.

(defparameter +body-form-specs+
  '(("coalton-toplevel" . 0) ("progn" . 0) ("loop" . 0)
    ("import" . 0) ("export" . 0)
    ("package" . 1)
    ("define" . 1) ("declare" . 1) ("fn" . 1) ("match" . 1)
    ("let" . 1) ("let*" . 1) ("when" . 1) ("unless" . 1) ("while" . 1)
    ("catch" . 1) ("resumable" . 1) ("unwind-protect" . 1)
    ("dotimes" . 1) ("dolist" . 1)
    ("lisp-toplevel" . 1)
    ("lisp" . 2) ("rec" . 2)
    ("for" . 3) ("while-let" . 3)
    ("cond" . :clauses))
  "Forms with a body: the number of arguments before it. Body lines are
indented by 2, the arguments before the body by 4. :CLAUSES is for COND:
clauses are indented by 2 when the first one starts a line, and line up with
the first one otherwise.")

(defparameter +body-form-prefixes+ '("define-" "with-")
  "A form whose name starts like this takes one argument and then a body.")

(defparameter +tab-width+ 8)

;;; Names

(defun number-token-p (token)
  "True if TOKEN reads as a number: 12, -3, 1.5d0, 2/3. 1+ is a symbol."
  (let ((index 0)
        (length (length token))
        (digits 0))
    (flet ((skip-while (predicate)
             (loop while (and (< index length)
                              (funcall predicate (char token index)))
                   do (incf index))))
      (when (and (< index length) (find (char token index) "+-"))
        (incf index))
      (skip-while (lambda (character)
                    (when (digit-char-p character) (incf digits))
                    (or (digit-char-p character) (find character "./"))))
      (when (and (plusp digits) (< index length)
                 (find (char token index) "esfdlESFDL"))
        (incf index)
        (when (and (< index length) (find (char token index) "+-"))
          (incf index))
        (skip-while #'digit-char-p))
      (and (plusp digits) (= index length)))))

(defun symbol-node-p (text node)
  "True if NODE is a bare symbol: no reader prefix, not a string, a number or
a # token."
  (and (eq (node-kind node) :atom)
       (= (node-start node) (node-open node))
       (< (node-open node) (node-end node))
       (not (find (char text (node-open node)) "\"#"))
       (not (number-token-p (subseq text (node-open node) (node-end node))))))

(defun unqualified-name (token)
  "TOKEN in lower case without its package: coalton:coalton-toplevel is
coalton-toplevel. A keyword keeps its colon."
  (let ((colon (position #\: token :from-end t)))
    (string-downcase (if (and colon (plusp colon) (< (1+ colon) (length token)))
                         (subseq token (1+ colon))
                         token))))

(defun list-head-name (text node)
  "The name of the symbol that starts list NODE, or NIL."
  (let ((head (first (node-children node))))
    (when (and head (symbol-node-p text head))
      (unqualified-name (subseq text (node-open head) (node-end head))))))

(defun body-form-spec (name)
  "How many arguments come before the body of the form called NAME, or NIL
if it is an ordinary call."
  (let ((entry (assoc name +body-form-specs+ :test #'string=)))
    (cond (entry
           (cdr entry))
          ((some (lambda (prefix)
                   (and (> (length name) (length prefix))
                        (string= prefix name :end2 (length prefix))))
                 +body-form-prefixes+)
           1))))

;;; Lines and columns

(defstruct layout
  text
  line-starts
  ;; For each line, how far the formatter moved it to the right.
  deltas
  ;; For each line, where its ; comment starts, or NIL.
  comments
  ;; For each line, true if it only continues the comment of the line before.
  continuations)

(defun make-layout-for (text comments)
  (let ((line-starts (list 0)))
    (loop for index from 0 below (length text)
          when (char= (char text index) #\Newline)
            do (push (1+ index) line-starts))
    (let* ((starts (coerce (nreverse line-starts) 'vector))
           (count (length starts))
           (layout (make-layout
                    :text text
                    :line-starts starts
                    :deltas (make-array count :initial-element 0)
                    :comments (make-array count :initial-element nil)
                    :continuations (make-array count :initial-element nil))))
      (dolist (comment comments layout)
        (setf (aref (layout-comments layout) (offset-line layout comment))
              comment)))))

(defun offset-line (layout offset)
  "The 0-based line that OFFSET is on."
  (let ((line-starts (layout-line-starts layout))
        (low 0)
        (high (1- (length (layout-line-starts layout)))))
    (loop while (< low high)
          do (let ((middle (ceiling (+ low high) 2)))
               (if (<= (aref line-starts middle) offset)
                   (setf low middle)
                   (setf high (1- middle)))))
    low))

(defun original-column (layout offset)
  "The 0-based column OFFSET is displayed at, tabs expanded."
  (let ((column 0)
        (text (layout-text layout)))
    (loop for index from (aref (layout-line-starts layout)
                               (offset-line layout offset))
            below offset
          do (if (char= (char text index) #\Tab)
                 (setf column (* +tab-width+ (1+ (floor column +tab-width+))))
                 (incf column)))
    column))

(defun new-column (layout offset)
  "The column OFFSET is at once the lines before it have been indented."
  (+ (original-column layout offset)
     (aref (layout-deltas layout) (offset-line layout offset))))

;;; The indentation of one line

(defun normal-indentation (layout preceding data-p)
  "Line up with the elements before: with the first one on the line the last
of PRECEDING starts on. On the list's first line that is the first argument
of a call, or the first element of a data list."
  (let* ((head (first preceding))
         (last-line (offset-line layout (node-start (car (last preceding)))))
         (anchor (if (= last-line (offset-line layout (node-start head)))
                     (if data-p head (or (second preceding) head))
                     (find last-line preceding
                           :key (lambda (child)
                                  (offset-line layout (node-start child)))))))
    (new-column layout (node-start anchor))))

(defun first-argument-on-head-line-p (layout preceding)
  (let ((head (first preceding))
        (first-argument (second preceding)))
    (and first-argument
         (= (offset-line layout (node-start head))
            (offset-line layout (node-start first-argument))))))

(defun body-form-indentation (layout preceding open-column spec)
  "A form with a body after SPEC arguments: those arguments are indented by
4 and the body by 2."
  (cond ((eq spec :clauses)
         (if (first-argument-on-head-line-p layout preceding)
             (normal-indentation layout preceding nil)
             (+ open-column 2)))
        ((<= (length preceding) spec)
         (+ open-column 4))
        (t
         (+ open-column 2))))

(defun body-style-line-p (layout node offset)
  "True if the line at OFFSET is written as a body line of NODE: indented by
exactly 2."
  (= 2 (- (original-column layout offset)
          (original-column layout (node-open node)))))

(defun coalton-indentation (layout node offset)
  "The column for a line that starts at OFFSET, directly inside list NODE.
The formatter cannot know which of a program's own macros take a body, so
under an operator it has no rule for, a line already indented as a body line
stays one."
  (let* ((text (layout-text layout))
         (open-column (new-column layout (node-open node)))
         (preceding (remove-if-not (lambda (child) (< (node-start child) offset))
                                   (node-children node)))
         (name (and preceding (list-head-name text node)))
         (spec (and name (body-form-spec name))))
    (cond ((null preceding)
           (1+ open-column))
          ((null name)
           (normal-indentation layout preceding t))
          (spec
           (body-form-indentation layout preceding open-column spec))
          ((body-style-line-p layout node offset)
           (+ open-column 2))
          (t
           (normal-indentation layout preceding nil)))))
