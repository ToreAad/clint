(in-package #:clint/formatter)

;;; The formatter's entry point. FORMAT-SOURCE reindents the Coalton in a
;;; source text: all of a .coal file, and in a Lisp file the lines inside
;;; COALTON-TOPLEVEL and COALTON forms. Everything else is returned as it was,
;;; character for character: Lisp code, the lines of a multi-line string or
;;; #| comment, and line endings.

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
  "END without the spaces and tabs before it."
  (let ((last (position-if-not (lambda (character)
                                 (member character '(#\Space #\Tab)))
                               text :start start :end end :from-end t)))
    (if last (1+ last) start)))

(defun write-blank-line (layout nodes context start end output)
  "A line of only whitespace: emptied inside Coalton, kept elsewhere."
  (let ((rules (nth-value 1 (innermost-list (layout-text layout) nodes
                                            start context))))
    (when (eq rules :keep)
      (write-string (layout-text layout) output :start start :end end))))

(defun write-code-line (layout nodes context protected line start end output)
  "Write the line START..END with its new indentation, and record how far it
moved. A line that ends inside a multi-line string keeps its trailing spaces."
  (let* ((text (layout-text layout))
         (first (first-non-blank text start end))
         (column (line-indentation layout nodes first context)))
    (cond ((null column)
           (write-string text output :start start :end end))
          (t
           (setf (aref (layout-deltas layout) line)
                 (- column (original-column layout first)))
           (loop repeat column do (write-char #\Space output))
           (write-string text output
                         :start first
                         :end (if (protected-range-around protected end)
                                  end
                                  (trimmed-end text first end)))))))

(defun write-formatted-line (layout nodes context protected line output)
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
         (end (line-content-end text start line-end)))
    (cond ((protected-range-around protected start)
           (write-string text output :start start :end end))
          ((null (first-non-blank text start end))
           (write-blank-line layout nodes context start end output))
          (t
           (write-code-line layout nodes context protected line start end
                            output)))
    ;; The line ending as it was: LF, CRLF, or none on the last line.
    (write-string text output :start end :end next)))

(defun format-source (text &key coalton-file-p)
  "TEXT with its Coalton code reindented, and whether that changed anything.
COALTON-FILE-P says the whole text is Coalton, as in a .coal file; otherwise
only COALTON-TOPLEVEL and COALTON forms are. Signals FORMAT-ERROR if the
parentheses, strings or comments of TEXT are unbalanced."
  (multiple-value-bind (nodes protected) (scan-source text)
    (let* ((layout (make-layout-for text))
           (context (if coalton-file-p :coalton :lisp))
           (formatted
             (with-output-to-string (output)
               (dotimes (line (length (layout-line-starts layout)))
                 (write-formatted-line layout nodes context protected line
                                       output))
               (when (and coalton-file-p
                          (plusp (length text))
                          (char/= (char text (1- (length text))) #\Newline))
                 (terpri output)))))
      (values formatted (string/= formatted text)))))
