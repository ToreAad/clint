(in-package #:clint/formatter)

;;; Common Lisp indentation. The lists around a line are walked from the
;;; outside in, and each gives the lists inside it a role: what they are, and
;;; so how their own lines are laid out. A role is one of:
;;;
;;;   :FORM     code; the first symbol decides (formatter-lisp-specs.lisp)
;;;   :CALL     a list laid out as a call whatever its first symbol
;;;   :DATA     quoted data: elements line up
;;;   :LAMBDA   a lambda list
;;;   (ELT...)  a list described by the spec elements of the form around it,
;;;             such as a LET binding or a CASE clause

(defparameter +loop-body-keywords+ '("do" "doing" "finally" "initially"))
(defparameter +loop-prefix-keywords+ '("and" "else"))
(defparameter +loop-conditional-keywords+ '("when" "unless" "if"))
(defparameter +loop-clause-keywords+
  '("for" "as" "with" "repeat" "while" "until" "always" "never" "thereis"
    "collect" "collecting" "append" "appending" "nconc" "nconcing"
    "sum" "summing" "count" "counting" "maximize" "maximizing"
    "minimize" "minimizing" "return" "named" "end"))
(defparameter +loop-subclause-keywords+
  '("upfrom" "downfrom" "upto" "downto" "below" "above" "into" "in" "on" "by"
    "from" "to" "across" "being" "each" "the" "then" "hash-key" "hash-keys"
    "hash-value" "hash-values" "present-symbol" "present-symbols"
    "external-symbol" "external-symbols" "using" "symbol" "symbols" "float"
    "fixnum" "t" "nil" "of-type" "of" "="))

;;; What a line starts with

(defun line-start-kind (text children offset)
  "What the line whose first character is at OFFSET starts with: :LIST, :ATOM
or :STRING if an element starts there, :CLOSE, or :COMMENT."
  (let ((node (find offset children :key #'node-start)))
    (cond ((null node)
           (if (char= (char text offset) #\)) :close :comment))
          ((eq (node-kind node) :list) :list)
          ((char= (char text (node-open node)) #\") :string)
          (t :atom))))

(defun feature-node-p (text node)
  "True for #+ or #- with a feature that is one token: #+sbcl."
  (let ((start (node-start node)))
    (and (< (1+ start) (length text))
         (char= (char text start) #\#)
         (find (char text (1+ start)) "+-"))))

(defun join-feature-nodes (text nodes)
  "NODES with each #+feature joined to the form it guards, so that it does
not count as an argument."
  (let ((joined '())
        (start nil))
    (dolist (node nodes (nreverse joined))
      (cond ((feature-node-p text node)
             (unless start (setf start (node-start node))))
            (start
             (let ((copy (copy-node node)))
               (setf (node-start copy) start
                     start nil)
               (push copy joined)))
            (t
             (push node joined))))))

(defun guarding-feature-node (text nodes offset)
  "The first of the #+feature nodes right before the element or comment at
OFFSET, if there are any."
  (let ((guard nil))
    (dolist (node nodes guard)
      (cond ((>= (node-start node) offset) (return guard))
            ((feature-node-p text node) (unless guard (setf guard node)))
            (t (setf guard nil))))))

;;; Roles

(defun spec-element (elements index)
  "The element of the list spec ELEMENTS for argument INDEX, and whether it
comes from an &REST that already applied to the argument before."
  (loop for tail on elements
        for position from 0
        for element = (first tail)
        do (cond ((and (null (rest tail)) (< position index)
                       (not (eq element '&body)))
                  (return (values element t)))
                 ((eq element '&rest)
                  (return (values (second tail) (> index position))))
                 ((eq element '&body)
                  (return (values '&body (> index position))))
                 ((= position index)
                  (return (values element nil))))))

(defun element-role (element)
  "The role of a list in a place that ELEMENT describes."
  (cond ((consp element)
         (if (eq (first element) '&whole)
             (or (cddr element) :call)
             element))
        ((eq element :call) :call)
        ((eq element '&lambda) :lambda)
        (t :form)))

(defun symbol-children-count (text children)
  (or (position-if-not (lambda (child) (symbol-node-p text child)) children)
      (length children)))

(defun defmethod-spec (text children)
  "Name, any qualifiers, lambda list, body. CHILDREN start with DEFMETHOD or,
inside DEFGENERIC, with :METHOD, which has no name."
  (let* ((named-p (string/= ":method"
                            (string-downcase
                             (node-text text (first children)))))
         (arguments (if named-p (cddr children) (rest children)))
         (qualifiers (symbol-children-count text arguments)))
    (append (and named-p '(4))
            (make-list qualifiers :initial-element 4)
            '(&lambda &body))))

(defun defsetf-spec (text children)
  "The long form has a lambda list and store variables; the short does not."
  (let ((third (fourth children)))
    (if (and third
             (or (eq (node-kind third) :list)
                 (string-equal "nil" (node-text text third))))
        '(4 &lambda 4 &body)
        '(4 4 2))))

(defun operator-layout (text children spec)
  "SPEC as a list of elements, a number or :LOOP; layouts that depend on the
form itself are worked out from its CHILDREN."
  (case spec
    (:defmethod (defmethod-spec text children))
    (:defsetf (defsetf-spec text children))
    (:do '((&whole nil &rest :call) (&whole nil &rest 1) &rest :do-tag))
    (:prog '((&whole 4 &rest (&whole 1 1 2)) &rest :tag))
    (:tagbody '(&rest :tag))
    (t spec)))

(defun list-operator (text node role operators clause-specs)
  "The spec for list NODE in ROLE, whether it is certain, and the option specs
for the forms inside it. No spec: nothing is known, or NODE is not a form."
  (let ((name (and (eq role :form) (list-head-name text node))))
    (if (null name)
        (values nil nil nil)
        (let ((clause-spec (find name clause-specs
                                 :key #'second :test #'string=))
              (inner (remove name +clause-operator-specs+
                             :key #'first :test-not #'string=)))
          (if clause-spec
              (values (third clause-spec) t nil)
              (multiple-value-bind (spec certain-p)
                  (operator-spec name operators)
                (values spec certain-p inner)))))))

(defun lambda-list-child-role (text preceding)
  "A list in a lambda list is a parameter with a default value after &KEY and
the like, and otherwise a lambda list itself, or a specializer."
  (let ((keyword (find-if (lambda (node)
                            (char= (char text (node-start node)) #\&))
                          preceding :from-end t)))
    (if (and keyword
             (member (node-text text keyword) '("&optional" "&key" "&aux")
                     :test #'string-equal))
        :call
        :lambda)))

(defun starts-line-p (text offset)
  "True if only spaces and tabs come before OFFSET on its line."
  (let ((before (position-if-not (lambda (character)
                                   (member character '(#\Space #\Tab)))
                                 text :end offset :from-end t)))
    (or (null before) (char= (char text before) #\Newline))))

(defun code-in-data-p (text child operators)
  "True if CHILD, a list inside quoted data, looks like code: it starts with an
operator that has a layout of its own."
  (let ((name (list-head-name text child)))
    (and name
         (multiple-value-bind (spec certain-p) (operator-spec name operators)
           (and certain-p (not (eq spec +call-spec+)))))))

(defun inner-role (text node role spec certain-p child operators)
  "The role of the list CHILD, which is directly inside NODE."
  (let* ((children (join-feature-nodes text (node-children node)))
         (index (or (position (node-open child) children :key #'node-open) 0)))
    (cond ((eq role :data)
           (if (code-in-data-p text child operators) :form :data))
          ;; (with-foo <newline> (let ...)): a body, not arguments.
          ((and spec (not certain-p) (starts-line-p text (node-start child)))
           :form)
          ((eq role :lambda)
           (lambda-list-child-role text (subseq children 0 index)))
          ((consp role) (element-role (spec-element role index)))
          ((or (zerop index) (null spec)) :form)
          (t
           (let ((layout (operator-layout text children spec)))
             (if (consp layout)
                 (element-role (spec-element layout (1- index)))
                 :form))))))

(defun data-prefix-p (text node)
  "True if NODE is '(...) or #(...): data."
  (let* ((prefix (subseq text (node-start node) (node-open node)))
         (function-quote (search "#'" prefix)))
    (or (and (find #\' prefix)
             (not function-quote))
        ;; #( and #2A(, but not #.( or #+(.
        (and (plusp (length prefix))
             (char= (char prefix 0) #\#)
             (every (lambda (character)
                      (or (digit-char-p character) (find character "#aA")))
                    prefix)))))

;;; LOOP

(defun loop-keyword-p (text node keywords)
  "True if NODE is one of KEYWORDS, written DO, :DO or #:DO."
  (and (eq (node-kind node) :atom)
       (= (node-start node) (node-open node))
       (member (string-left-trim "#:" (node-text text node)) keywords
               :test #'string-equal)))

(defun any-loop-keyword-p (text node)
  (some (lambda (keywords) (loop-keyword-p text node keywords))
        (list +loop-body-keywords+ +loop-prefix-keywords+
              +loop-conditional-keywords+ +loop-clause-keywords+
              +loop-subclause-keywords+)))

(defun next-on-line (layout nodes node)
  "The element of NODES after NODE, if it starts on the line NODE starts on."
  (let ((next (second (member node nodes))))
    (and next
         (= (offset-line layout (node-start next))
            (offset-line layout (node-start node)))
         next)))

(defun first-on-line (layout nodes node)
  "The first element of NODES that starts on the line NODE starts on."
  (find (offset-line layout (node-start node)) nodes
        :key (lambda (other) (offset-line layout (node-start other)))))

(defun skip-loop-prefixes (layout nodes node)
  "From NODE past any AND or ELSE that something follows on its line."
  (let ((text (layout-text layout)))
    (loop for next = (and (loop-keyword-p text node +loop-prefix-keywords+)
                          (next-on-line layout nodes node))
          while next
          do (setf node next))
    node))

(defun loop-body-column-after-keyword (layout clauses keyword)
  "The column of a body that starts on the line after KEYWORD, a DO."
  (let ((column (new-column layout (node-start keyword)))
        (first (first-on-line layout clauses keyword)))
    (if (eq first keyword)
        (+ column 3)
        (+ (new-column layout (node-start first)) 2))))

(defun complete-conditional-p (text clauses start)
  "True if START, a WHEN, UNLESS or IF, has its clause on its line already:
when (foo) collect bar."
  (some (lambda (node)
          (loop-keyword-p text node (append +loop-clause-keywords+
                                            +loop-body-keywords+)))
        (cddr (member start clauses))))

(defun loop-context (layout clauses base)
  "How the line after CLAUSES may continue: the column of a new clause, of a
continuation of the last one, and of a form; and whether that form is in a
body."
  (let* ((text (layout-text layout))
         (last (car (last clauses)))
         (start (skip-loop-prefixes layout clauses
                                    (first-on-line layout clauses last)))
         (column (new-column layout (node-start start))))
    (cond ((loop-keyword-p text last +loop-body-keywords+)
           (values base (+ base 2)
                   (loop-body-column-after-keyword layout clauses last) t))
          ((loop-keyword-p text start +loop-body-keywords+)
           (values base (+ base 2)
                   (new-column layout
                               (node-start (or (next-on-line layout clauses start)
                                               start)))
                   t))
          ((not (any-loop-keyword-p text start))
           (values base (+ base 2) column t))
          ((loop-keyword-p text start (append +loop-conditional-keywords+
                                              +loop-prefix-keywords+))
           (if (complete-conditional-p text clauses start)
               (values base (+ column 2)
                       (new-column layout (node-start last)) nil)
               (values (+ column 2) (+ column 2) (+ column 2) nil)))
          (t
           (values base (+ column 2)
                   (if (any-loop-keyword-p text last)
                       (+ column 2)
                       (new-column layout (node-start last)))
                   nil)))))

(defun line-starting-clauses (layout clauses)
  "The CLAUSES that are the first on their line, the last one first."
  (let ((starts '())
        (last-line nil))
    (dolist (clause clauses starts)
      (let ((line (offset-line layout (node-start clause))))
        (unless (eql line last-line)
          (push clause starts))
        (setf last-line line)))))

(defun joinable-clause-p (layout clause body-column)
  (and (any-loop-keyword-p (layout-text layout) clause)
       (< (new-column layout (node-start clause)) body-column)))

(defun loop-conjunction-column (layout clauses body-column default)
  "The column for a line that starts with AND: that of the clause it joins."
  (let ((clause (find-if (lambda (clause)
                           (joinable-clause-p layout clause body-column))
                         (line-starting-clauses layout clauses))))
    (cond ((null clause) default)
          ((loop-keyword-p (layout-text layout) clause '("else"))
           (new-column layout
                       (node-start (skip-loop-prefixes layout clauses clause))))
          (t (new-column layout (node-start clause))))))

(defun extended-loop-indentation (layout children clauses kind base)
  (multiple-value-bind (clause-column continuation-column form-column body-p)
      (loop-context layout clauses base)
    (let* ((text (layout-text layout))
           (node (nth (1+ (length clauses)) children))
           (keyword-p (and (eq kind :atom) (any-loop-keyword-p text node))))
      (cond ((member kind '(:comment :close))
             (if body-p form-column clause-column))
            ((not keyword-p) form-column)
            ((loop-keyword-p text node +loop-subclause-keywords+)
             continuation-column)
            ((loop-keyword-p text node '("and"))
             (loop-conjunction-column layout clauses form-column clause-column))
            (t clause-column)))))

(defun loop-indentation (layout node offset children preceding open-column
                         kind)
  "Clauses line up with the first one, forms with the first form after DO.
A LOOP without keywords is LOOP and a body. A form after a DO that ends its
line may also be indented by 2, as a body of the whole LOOP."
  (let* ((clauses (rest preceding))
         (first (second children))
         (head-line (offset-line layout (node-start (first children))))
         (same-line-p (and first
                           (= head-line
                              (offset-line layout (node-start first))))))
    (cond ((null clauses)
           (+ open-column 2))
          ((not (symbol-node-p (layout-text layout) first))
           (if same-line-p
               (new-column layout (node-start first))
               (+ open-column 2)))
          ((and (loop-keyword-p (layout-text layout) (car (last clauses))
                                +loop-body-keywords+)
                (body-style-line-p layout node offset))
           (+ open-column 2))
          (t
           (extended-loop-indentation layout children clauses kind
                                      (new-column layout (node-start first)))))))

;;; Keyword arguments and lambda lists

(defun keyword-node-p (text node)
  (and (eq (node-kind node) :atom)
       (char= (char text (node-open node)) #\:)))

(defun keyword-argument-column (layout children preceding offset)
  "The column of the first of the keyword arguments that end in the one at
OFFSET, or NIL if there is none before it."
  (let* ((text (layout-text layout))
         (node (find offset children :key #'node-start))
         (column nil))
    (when (and node (keyword-node-p text node))
      (loop for (nil key) on (reverse preceding) by #'cddr
            while (and key (keyword-node-p text key))
            do (setf column (new-column layout (node-start key)))))
    column))

(defun kept-column (layout node offset)
  "The column of NODE if the line at OFFSET was written lined up with it. This
is how a choice between two common layouts is left to the author."
  (and node
       (= (original-column layout offset)
          (original-column layout (node-start node)))
       (new-column layout (node-start node))))

(defun kept-second-column (layout preceding offset)
  "KEPT-COLUMN for the second element of a list, if it is on the first line:

  (t (foo)        and    (t (foo)
     (bar))                (bar))"
  (and (first-argument-on-head-line-p layout preceding)
       (kept-column layout (second preceding) offset)))

(defun lambda-list-indentation (layout preceding offset open-column)
  "A lambda list keyword lines up with the first parameter. A parameter lines
up with the one that starts the line before, or after a line with a keyword is
indented by 2 from that, or lined up with the keyword's first parameter."
  (let* ((text (layout-text layout))
         (keyword (find-if (lambda (node)
                             (char= (char text (node-start node)) #\&))
                           preceding :from-end t))
         (last (car (last preceding))))
    (cond ((char= (char text offset) #\&)
           (1+ open-column))
          ((and keyword
                (= (offset-line layout (node-start keyword))
                   (offset-line layout (node-start last))))
           (or (kept-column layout (next-on-line layout preceding keyword)
                            offset)
               (+ (new-column layout (node-start keyword)) 2)))
          (t
           (normal-indentation layout preceding t)))))

;;; One line

(defun list-spec-indentation (layout elements index preceding open-column kind
                              data-p)
  "The column of argument INDEX of a list described by the spec ELEMENTS."
  (multiple-value-bind (element repeated-p) (spec-element elements index)
    (flet ((normal () (normal-indentation layout preceding data-p)))
      (cond ((eq element '&body) (+ open-column 2))
            ((eq element '&lambda)
             (+ open-column (if (member kind '(:list :comment)) 4 2)))
            ((integerp element) (+ open-column element))
            ((eq element :tag) (+ open-column (if (eq kind :atom) 1 3)))
            ((eq element :do-tag) (+ open-column (if (eq kind :atom) 1 2)))
            ((and (consp element) (integerp (second element)))
             (if (and repeated-p (not (eq kind :atom)))
                 (normal)
                 (+ open-column (second element))))
            (t (normal))))))

(defun counted-spec-indentation (layout count index preceding open-column
                                 body-style-p)
  "COUNT arguments indented by 4, and a body. When the body starts on the
operator's line the rest lines up with it, unless it is written as a body."
  (cond ((< index count) (+ open-column 4))
        ((or (= index count) body-style-p) (+ open-column 2))
        (t (normal-indentation layout preceding nil))))

(defun form-indentation (layout node offset children preceding spec certain-p
                         kind)
  "The column for a line inside NODE, a form whose operator has SPEC."
  (let* ((open-column (new-column layout (node-open node)))
         (index (1- (length preceding)))
         (elements (operator-layout (layout-text layout) children spec)))
    (cond ((and (not certain-p) (body-style-line-p layout node offset))
           (+ open-column 2))
          ((eq elements :loop)
           (loop-indentation layout node offset children preceding open-column
                             kind))
          ((and (or (null elements) (eq elements +call-spec+))
                (or (kept-second-column layout preceding offset)
                    (keyword-argument-column layout children preceding
                                             offset))))
          ((null elements)
           (normal-indentation layout preceding nil))
          ((integerp elements)
           (counted-spec-indentation layout elements index preceding
                                     open-column
                                     (body-style-line-p layout node offset)))
          (t
           (list-spec-indentation layout elements index preceding open-column
                                  kind nil)))))

(defun head-data-p (text preceding)
  "True if a list that starts with PRECEDING cannot be a call: it starts with
a list, a string or a number."
  (let ((head (first preceding)))
    (not (symbol-node-p text head))))

(defun kept-comment-column (layout node offset)
  "The column of a comment right after the first element of NODE, if the line
at OFFSET was written lined up with it:

  (t ;; Why.
     (foo))"
  (let ((comment (aref (layout-comments layout)
                       (offset-line layout (node-open node)))))
    (and comment
         (= (original-column layout offset) (original-column layout comment))
         (new-column layout comment))))

(defun markup-child-line-p (layout node offset preceding)
  "True if the line at OFFSET is written as a child of a markup element:
(:div :class \"a\" <newline> (:p ...)), indented by 1."
  (and (keyword-node-p (layout-text layout) (first preceding))
       (= 1 (- (original-column layout offset)
               (original-column layout (node-open node))))))

(defun quoted-body-line-p (layout node offset preceding kind)
  "True if a line in quoted data is written as the body of a form that a macro
or a test is going to use: '(define-thing name <newline> (option))."
  (and (eq kind :list)
       (symbol-node-p (layout-text layout) (first preceding))
       (first-argument-on-head-line-p layout preceding)
       (body-style-line-p layout node offset)))

(defun lisp-indentation (layout node offset role spec certain-p)
  "The column for the line that starts at OFFSET, directly inside list NODE."
  (let* ((text (layout-text layout))
         (open-column (new-column layout (node-open node)))
         (children (join-feature-nodes text (node-children node)))
         (preceding (remove-if-not (lambda (child) (< (node-start child) offset))
                                   children))
         (guard (guarding-feature-node text (node-children node) offset))
         (kind (line-start-kind text children offset)))
    (cond (guard
           (new-column layout (node-start guard)))
          ((null preceding)
           (1+ open-column))
          ((and (null (rest preceding))
                (kept-comment-column layout node offset)))
          ((and (eq role :data)
                (quoted-body-line-p layout node offset preceding kind))
           (+ open-column 2))
          ((markup-child-line-p layout node offset preceding)
           (1+ open-column))
          ((and (or (not (eq role :form)) (head-data-p text preceding))
                (not (eq role :lambda))
                (kept-second-column layout preceding offset)))
          ((eq role :data)
           (or (keyword-argument-column layout children preceding offset)
               (normal-indentation layout preceding t)))
          ((eq role :lambda)
           (lambda-list-indentation layout preceding offset open-column))
          ((consp role)
           (or (keyword-argument-column layout children preceding offset)
               (list-spec-indentation layout role (length preceding) preceding
                                      open-column kind
                                      (head-data-p text preceding))))
          ((head-data-p text preceding)
           (normal-indentation layout preceding t))
          (t
           (form-indentation layout node offset children preceding spec
                             certain-p kind)))))
