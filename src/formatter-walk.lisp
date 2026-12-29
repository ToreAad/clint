;;; What governs a line: the innermost list around it, and whether that list
;;; is Lisp or Coalton. The formatter changes only the whitespace at the start
;;; and end of a line, never where a line breaks, so it cannot change what the
;;; code means.

(in-package #:clint/formatter)

(defparameter +coalton-root-names+ '("coalton-toplevel" "coalton")
  "Lisp forms whose contents are Coalton.")

(defparameter +lisp-escape-names+ '("lisp" "lisp-toplevel")
  "Coalton forms whose contents are Lisp.")

(defstruct place
  "The innermost list around a line, or the top level if NODE is NIL.
LANGUAGE is :LISP, :COALTON, or :RIGID for a list whose lines only move with
the line it starts on. The rest is for Lisp: see src/formatter-lisp.lisp."
  node
  language
  (role :form)
  spec
  certain-p
  clause-specs
  ;; True inside a backquote.
  template-p)

(defun enclosing-list (nodes offset)
  "The node among NODES that is a list with OFFSET inside its parentheses."
  (find-if (lambda (node)
             (and (eq (node-kind node) :list)
                  (< (node-open node) offset (node-end node))))
           nodes))

(defun backquoted-node-p (text node)
  (find #\` text :start (node-start node) :end (node-open node)))

(defun coalton-root-p (text node role)
  (and (member role '(:form :data))
       (member (list-head-name text node) +coalton-root-names+
               :test #'equal)))

(defun lisp-place-inside (text place node operators)
  "The place of lines directly inside NODE, a list in PLACE, which is Lisp.
A quoted or backquoted Coalton form is not searched for Coalton: a macro
template is not the formatter's to judge."
  (let* ((outer (place-node place))
         (template-p (or (place-template-p place)
                         (backquoted-node-p text node)))
         (role (cond ((data-prefix-p text node) :data)
                     ((and outer (eq (place-language place) :lisp))
                      (inner-role text outer (place-role place)
                                  (place-spec place) (place-certain-p place)
                                  node operators))
                     (t :form))))
    (if (coalton-root-p text node role)
        (make-place :node node
                    :language (if (or template-p (eq role :data))
                                  :rigid
                                  :coalton))
        (multiple-value-bind (spec certain-p clause-specs)
            (list-operator text node role operators (place-clause-specs place))
          (make-place :node node
                      :language :lisp
                      :role role
                      :spec spec
                      :certain-p certain-p
                      :clause-specs clause-specs
                      :template-p template-p)))))

(defun place-inside (text place node operators)
  "The place of lines directly inside NODE, a list in PLACE."
  (ecase (place-language place)
    (:rigid (make-place :node node :language :rigid))
    (:lisp (lisp-place-inside text place node operators))
    (:coalton
     (if (and (place-node place)
              (member (list-head-name text (place-node place))
                      +lisp-escape-names+ :test #'equal))
         (lisp-place-inside text place node operators)
         (make-place :node node :language :coalton)))))

(defun line-place (text nodes offset language operators)
  "The place of a line whose first character is at OFFSET, in a file of
LANGUAGE."
  (let ((place (make-place :language language)))
    (loop for node = (enclosing-list nodes offset)
          while node
          do (setf place (place-inside text place node operators)
                   nodes (node-children node)))
    place))

;;; Comments

(defun section-comment-p (text offset)
  "True if a ;;; comment starts at OFFSET. Like Emacs, the formatter leaves
those where they are: they head a section, often from the left margin."
  (let ((end (+ offset 3)))
    (and (<= end (length text))
         (string= ";;;" text :start2 offset :end2 end))))

(defun continued-comment (layout line offset)
  "Where the comment starts that the comment at OFFSET continues: one after
code on the line before, in the same column. NIL if there is none.

  (foo bar ; like
           ; this)"
  (when (and (plusp line)
             (eql offset (aref (layout-comments layout) line)))
    (let ((above (aref (layout-comments layout) (1- line))))
      (and above
           (or (aref (layout-continuations layout) (1- line))
               (/= above (first-non-blank
                          (layout-text layout)
                          (aref (layout-line-starts layout) (1- line))
                          (length (layout-text layout)))))
           (= (original-column layout above) (original-column layout offset))
           above))))

(defun multi-line-comment-p (text protected offset)
  "True if a #| comment of more than one line starts at OFFSET. Its first line
stays where it is, as its other lines do."
  (and (char= (char text offset) #\#)
       (< (1+ offset) (length text))
       (char= (char text (1+ offset)) #\|)
       (find offset protected :key #'car)))

;;; The indentation of one line

(defun place-indentation (layout place offset)
  (let ((node (place-node place)))
    (cond ((eq (place-language place) :rigid)
           (max 0 (+ (original-column layout offset)
                     (aref (layout-deltas layout)
                           (offset-line layout (node-open node))))))
          ((null node) 0)
          ((eq (place-language place) :coalton)
           (coalton-indentation layout node offset))
          (t
           (lisp-indentation layout node offset (place-role place)
                             (place-spec place) (place-certain-p place))))))

(defun line-indentation (layout protected place line offset)
  "The column for LINE, whose first character is at OFFSET, or NIL to leave
the line alone."
  (let* ((text (layout-text layout))
         (continued (continued-comment layout line offset)))
    (cond ((or (section-comment-p text offset)
               (multi-line-comment-p text protected offset))
           nil)
          (continued
           (setf (aref (layout-continuations layout) line) t)
           (new-column layout continued))
          (t
           (place-indentation layout place offset)))))
