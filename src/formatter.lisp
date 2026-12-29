(in-package #:clint/formatter)

;;; The formatter's entry point. FORMAT-SOURCE reindents a source text: Common
;;; Lisp, with Coalton inside COALTON-TOPLEVEL and COALTON forms, or all
;;; Coalton for a .coal file. Everything else is returned as it was, character
;;; for character: the lines of a multi-line string or #| comment, and line
;;; endings.

(defun coalton-source-path-p (path)
  "True if PATH names a file of native Coalton syntax (.coal)."
  (let ((type (pathname-type (pathname path))))
    (and type (string-equal type "coal"))))

(defun protected-range-around (protected offset)
  "The multi-line string, comment or atom that OFFSET is inside, if any."
  (find-if (lambda (range) (< (car range) offset (cdr range)))
           protected))

(defun line-content-end (text start line-end)
  "LINE-END without a carriage return before the newline."
  (if (and (> line-end start)
           (char= (char text (1- line-end)) #\Return))
      (1- line-end)
      line-end))

(defun first-non-blank (text start end)
  (position-if-not (lambda (character) (member character '(#\Space #\Tab)))
                   text :start start :end end))

(defun trimmed-end (text start end)
  "END without the spaces and tabs before it. One after a backslash is kept: it
may be the character #\\ or an escaped space in a symbol."
  (let ((last (position-if-not (lambda (character)
                                 (member character '(#\Space #\Tab)))
                               text :start start :end end :from-end t)))
    (cond ((null last) start)
          ((char= (char text last) #\\) (min end (+ last 2)))
          (t (1+ last)))))

(defun write-blank-line (layout place start end output)
  "A line of only whitespace: emptied, except in a quoted Coalton template."
  (when (eq (place-language place) :rigid)
    (write-string (layout-text layout) output :start start :end end)))

(defun write-code-line (layout place protected line start end output)
  "Write the line START..END with its new indentation, and record how far it
moved. A line that ends inside a multi-line string keeps its trailing spaces."
  (let* ((text (layout-text layout))
         (first (first-non-blank text start end))
         (column (line-indentation layout protected place line first))
         (content-end (if (or (eq (place-language place) :rigid)
                              (protected-range-around protected end))
                          end
                          (trimmed-end text first end))))
    (cond ((null column)
           (write-string text output :start start :end content-end))
          (t
           (setf (aref (layout-deltas layout) line)
                 (- column (original-column layout first)))
           (loop repeat column do (write-char #\Space output))
           (write-string text output :start first :end content-end)))))

(defun write-formatted-line (layout nodes language operators protected line
                             output)
  (let* ((text (layout-text layout))
         (line-starts (layout-line-starts layout))
         (start (aref line-starts line))
         (next (if (< (1+ line) (length line-starts))
                   (aref line-starts (1+ line))
                   (length text)))
         (line-end (if (and (> next start)
                            (char= (char text (1- next)) #\Newline))
                       (1- next)
                       next))
         (end (line-content-end text start line-end))
         (first (first-non-blank text start end)))
    (if (protected-range-around protected start)
        (write-string text output
                      :start start
                      :end (protected-line-end text protected start end))
        (let ((place (line-place text nodes (or first start) language
                                 operators)))
          (if first
              (write-code-line layout place protected line start end output)
              (write-blank-line layout place start end output))))
    ;; The line ending as it was: LF, CRLF, or none on the last line.
    (write-string text output :start end :end next)))

(defun protected-line-end (text protected start end)
  "Where to end a line that starts inside a multi-line string or comment: its
trailing spaces can go if the string ends on this line."
  (if (protected-range-around protected end)
      end
      (max (cdr (protected-range-around protected start))
           (trimmed-end text start end))))

(defun format-source (text &key coalton-file-p operator-specs)
  "TEXT reindented, and whether that changed anything. COALTON-FILE-P says the
whole text is Coalton, as in a .coal file; otherwise it is Common Lisp, and
only COALTON-TOPLEVEL and COALTON forms are Coalton. OPERATOR-SPECS lists
(name spec) for operators to indent in their own way; see
PARSE-OPERATOR-SPEC. Signals FORMAT-ERROR if the parentheses, strings or
comments of TEXT are unbalanced."
  (multiple-value-bind (nodes protected comments) (scan-source text)
    (let* ((layout (make-layout-for text comments))
           (language (if coalton-file-p :coalton :lisp))
           (operators (make-operators
                       :configured operator-specs
                       :defined (and (not coalton-file-p)
                                     (definition-specs text nodes))))
           (formatted
             (with-output-to-string (output)
               (dotimes (line (length (layout-line-starts layout)))
                 (write-formatted-line layout nodes language operators
                                       protected line output))
               (when (and (plusp (length text))
                          (char/= (char text (1- (length text))) #\Newline))
                 (terpri output)))))
      (values formatted (string/= formatted text)))))
