(in-package #:clint/formatter)

;;; How the arguments of Common Lisp operators are indented. The specs are
;;; those of Emacs (cl-indent, as shipped with SLIME and SLY), so that clint
;;; and the editor agree. A spec is one of:
;;;
;;;   N         N distinguished arguments, indented by 4, and then a body
;;;   (ELT...)  one element per argument, the last one for all that remain
;;;   :NAME     a layout of its own; see OPERATOR-LAYOUT
;;;
;;; The elements of a list:
;;;
;;;   NIL            line up with the arguments before
;;;   an integer     that many columns in from the open parenthesis
;;;   &LAMBDA        a lambda list, indented by 4
;;;   &BODY          this and all later arguments are a body, indented by 2
;;;   &REST ELT      ELT describes this and all later arguments
;;;   :CALL          like NIL, but a list here is laid out as a call whatever
;;;                  its first symbol: a slot named LIST or a variable named
;;;                  BLOCK is not a form
;;;   (&WHOLE N ELT...)
;;;                  indented by N, and if it is a list, its own elements are
;;;                  described by ELT...

(defparameter +slot-specs+ '(&whole 2 &rest (&whole 1 &rest :call)))

(defparameter +lisp-operator-specs+
  `(("block" 1)
    ("case" (4 &rest (&whole 2 &rest 1)))
    ("ccase" "case") ("ecase" "case")
    ("typecase" "case") ("etypecase" "case") ("ctypecase" "case")
    ("catch" 1)
    ("cond" (&rest (&whole 2 &rest nil)))
    ("defvar" (4 2 2)) ("defparameter" "defvar") ("defconstant" "defvar")
    ("defglobal" "defvar")
    ("defclass" (6 (&whole 4 &rest 1) ,+slot-specs+ &rest (&whole 2 &rest 1)))
    ("define-condition" "defclass")
    ("defun" (4 &lambda &body))
    ("defmacro" "defun") ("deftype" "defun") ("defgeneric" "defun")
    ("define-compiler-macro" "defun") ("define-setf-expander" "defun")
    ("define-modify-macro" "defun") ("define-method-combination" "defun")
    ("define-symbol-macro" "defvar")
    ("defsetf" :defsetf)
    ("defmethod" :defmethod)
    ("defpackage" (4 2)) ("define-package" (4 2)) ("defsystem" (4 &body))
    ("defstruct" ((&whole 4 &rest (&whole 2 &rest 1))
                  &rest (&whole 2 &rest 1)))
    ("destructuring-bind" (&lambda 4 &body))
    ("do" :do) ("do*" :do)
    ("dolist" ((&whole 4 2 1) &body)) ("dotimes" "dolist")
    ("do-symbols" "dolist") ("do-external-symbols" "dolist")
    ("do-all-symbols" "dolist")
    ("eval-when" 1)
    ("flet" ((&whole 4 &rest (&whole 1 4 &lambda &body)) &body))
    ("labels" "flet") ("macrolet" "flet")
    ("handler-case" (4 &rest (&whole 2 &lambda &body)))
    ("restart-case" "handler-case")
    ("if" (&rest nil))
    ("lambda" (&lambda &body)) ("named-lambda" (4 &lambda &body))
    ("let" ((&whole 4 &rest (&whole 1 1 2)) &body))
    ("let*" "let") ("symbol-macrolet" "let") ("compiler-let" "let")
    ("handler-bind" "let") ("restart-bind" "let")
    ("ignore-errors" 0)
    ("locally" 1)
    ("loop" :loop)
    ("multiple-value-bind" ((&whole 6 &rest 1) 4 &body))
    ("with-slots" "multiple-value-bind")
    ("with-accessors" "multiple-value-bind")
    ("with-condition-restarts" "multiple-value-bind")
    ("multiple-value-call" (4 &body))
    ("multiple-value-prog1" 1)
    ("multiple-value-setq" (4 2))
    ("pprint-logical-block" (4 2))
    ("print-unreadable-object" ((&whole 4 1 &rest 1) &body))
    ("prog" :prog) ("prog*" :prog) ("tagbody" :tagbody)
    ("prog1" 1) ("prog2" 2) ("progn" 0) ("progv" (4 4 &body))
    ("return" 0) ("return-from" (nil &body))
    ("throw" 1) ("unless" 1) ("when" 1)
    ("unwind-protect" (5 &body))
    ("with-compilation-unit" ((&whole 4 &rest 1) &body))
    ("with-output-to-string" "with-compilation-unit")
    ("with-input-from-string" "with-compilation-unit")
    ("with-open-file" "with-compilation-unit")
    ("with-open-stream" "with-compilation-unit")
    ("with-hash-table-iterator" "with-compilation-unit")
    ("with-package-iterator" "with-compilation-unit")
    ("with-simple-restart" "with-compilation-unit")
    ("with-standard-io-syntax" (&body))
    ;; Test frameworks: FiveAM, Parachute, rove, lisp-unit.
    ("test" (4 &body)) ("def-test" "defun") ("define-test" (4 &body))
    ("deftest" (4 &body))
    ;; FSet, misc-extensions and nclasses.
    ("with-default" (&rest nil)) ("without-default" (&rest nil))
    ("deflex" (4 4 2)) ("deflex-reinit" "deflex")
    ("rlabels" (4 &rest (&whole 2 (&whole 4 &rest 1) &body)))
    ("define-class"
     (6 (&whole 4 &rest 1)
        &rest (&whole 2 &rest (&whole 1 &rest 2)))))
  "Operator name to its spec, or to the name of an operator like it.")

(defparameter +clause-operator-specs+
  '(("defgeneric" ":method" :defmethod)
    ("defstruct" ":constructor" (4 &lambda)))
  "Specs for the options of some operators: operator, option, spec.")

(defparameter +guessed-definition-spec+ '(4 &lambda &body)
  "For an operator called DEF... that nothing else is known about.")

(defparameter +guessed-wrapper-spec+ '((&whole 4 &rest 1) &body)
  "The same for WITH-..., WITHOUT-... and DO-....")

(defparameter +call-spec+ '(&rest nil)
  "An ordinary function call.")

;;; Specs from a config file

(define-condition spec-error (error)
  ((message :initarg :message :reader spec-error-message))
  (:report (lambda (condition stream)
             (write-string (spec-error-message condition) stream))))

(defun spec-error (format-control &rest format-arguments)
  (error 'spec-error
         :message (apply #'format nil format-control format-arguments)))

(defun parse-spec-atom (token)
  (let ((name (string-downcase token)))
    (cond ((string= name "nil") nil)
          ((string= name "&lambda") '&lambda)
          ((string= name "&body") '&body)
          ((string= name "&rest") '&rest)
          ((string= name "&whole") '&whole)
          ((every #'digit-char-p name) (parse-integer name))
          (t (spec-error "unknown element ~A" token)))))

(defun parse-spec-node (text node)
  (if (eq (node-kind node) :list)
      (mapcar (lambda (child) (parse-spec-node text child))
              (node-children node))
      (parse-spec-atom (subseq text (node-start node) (node-end node)))))

(defun check-spec-list (elements)
  "Signal SPEC-ERROR unless ELEMENTS is a well-formed list spec."
  (loop for (element . more) on elements
        do (case element
             (&body (when more
                      (spec-error "&body must come last")))
             (&rest (unless (= (length more) 1)
                      (spec-error "&rest must be followed by one element")))
             (&whole (spec-error "&whole must start a list inside the spec")))
           (when (consp element)
             (unless (and (eq (first element) '&whole)
                          (rest element)
                          (typep (second element) '(or null integer)))
               (spec-error "a list inside the spec must start with &whole and a number or nil"))
             (check-spec-list (cddr element)))))

(defun parse-operator-spec (value)
  "The spec that VALUE from a config file stands for: a number, a string with
an Emacs list spec such as \"(4 &lambda &body)\", or the name of an operator to
indent like. Signals SPEC-ERROR."
  (cond ((and (integerp value) (>= value 0))
         value)
        ((not (and (stringp value) (plusp (length value))))
         (spec-error "expected a number, a spec such as \"(4 &body)\" or the name of an operator"))
        ((char= (char value 0) #\()
         (let ((nodes (handler-case (scan-source value)
                        (format-error (condition)
                          (spec-error "~A" (format-error-message condition))))))
           (unless (and (= (length nodes) 1) (node-children (first nodes)))
             (spec-error "expected one list with at least one element"))
           (let ((spec (parse-spec-node value (first nodes))))
             (check-spec-list spec)
             spec)))
        ((find-operator-spec (string-downcase value) +lisp-operator-specs+))
        (t
         (spec-error "~A is not an operator clint knows" value))))

(defun find-operator-spec (name table)
  "The spec of NAME in TABLE, following names of other operators; and whether
there is one."
  (let ((entry (assoc name table :test #'string=)))
    (cond ((null entry) (values nil nil))
          ((stringp (second entry))
           (find-operator-spec (second entry) +lisp-operator-specs+))
          (t (values (second entry) t)))))

;;; Operators the file itself defines

(defun lambda-list-body-position (text lambda-list)
  "How many arguments of a macro come before its &BODY, or NIL without one."
  (let ((count 0)
        (skip-next-p nil))
    (dolist (parameter (node-children lambda-list) nil)
      (let ((name (string-downcase
                   (subseq text (node-start parameter) (node-end parameter)))))
        (cond (skip-next-p (setf skip-next-p nil))
              ((string= name "&body") (return count))
              ((member name '("&whole" "&environment") :test #'string=)
               (setf skip-next-p t))
              ((string= name "&optional"))
              ((char= (char name 0) #\&) (return nil))
              (t (incf count)))))))

(defun definition-spec (text node)
  "The spec that the definition NODE gives its operator: a function is called
like a function, and a macro has a body if its lambda list says &BODY.
Returns (name spec), or NIL if NODE says nothing."
  (destructuring-bind (&optional head name lambda-list &rest body)
      (node-children node)
    (declare (ignore body))
    (when (and lambda-list
               (symbol-node-p text name)
               (eq (node-kind lambda-list) :list))
      (let ((definer (list-head-name text node))
            (name (unqualified-name (node-text text name))))
        (cond ((null head) nil)
              ((member definer '("defun" "defgeneric") :test #'equal)
               (list name +call-spec+))
              ((equal definer "defmacro")
               (let ((position (lambda-list-body-position text lambda-list)))
                 (and position (list name position)))))))))

(defun definition-specs (text nodes)
  "Specs for the operators defined by the top-level forms among NODES."
  (loop for node in nodes
        for name = (and (eq (node-kind node) :list)
                        (list-head-name text node))
        if (member name '("progn" "eval-when" "locally") :test #'equal)
          append (definition-specs text (rest (node-children node)))
        else if name
               append (let ((entry (definition-spec text node)))
                        (and entry (list entry)))))

;;; Everything known about one operator

(defstruct operators
  "Specs from the config file and from the file being formatted."
  (configured '())
  (defined '()))

(defun common-lisp-function-name-p (name)
  "True for LIST and FORMAT, false for WHEN and for anything not in CL."
  (let ((symbol (find-symbol (string-upcase name) '#:common-lisp)))
    (and symbol
         (fboundp symbol)
         (not (macro-function symbol))
         (not (special-operator-p symbol)))))

(defun common-lisp-operator-name-p (name)
  (let ((symbol (find-symbol (string-upcase name) '#:common-lisp)))
    (and symbol (fboundp symbol))))

(defun name-starts-with-p (name prefixes)
  (some (lambda (prefix)
          (and (> (length name) (length prefix))
               (string= prefix name :end2 (length prefix))))
        prefixes))

(defun guessed-spec (name)
  (cond ((name-starts-with-p name '("with-" "without-" "do-"))
         +guessed-wrapper-spec+)
        ((and (name-starts-with-p name '("def"))
              (not (name-starts-with-p name '("default" "definition" "definer")))
              (string/= name "default") (string/= name "definition"))
         +guessed-definition-spec+)))

(defun operator-spec (name operators)
  "The spec for a form that starts with the symbol NAME, and whether it is
certain. An operator nothing is known about has the spec NIL."
  (flet ((lookup (table)
           (multiple-value-bind (spec foundp) (find-operator-spec name table)
             (when foundp
               (return-from operator-spec (values spec t))))))
    (lookup (operators-configured operators))
    (when (common-lisp-operator-name-p name)
      (lookup +lisp-operator-specs+)
      (return-from operator-spec (values +call-spec+ t)))
    (lookup (operators-defined operators))
    (lookup +lisp-operator-specs+)
    (values (guessed-spec name) nil)))
