(in-package #:clint/analyzer)

;;; Nesting depth measures logical structure: conditionals, loops, lambdas
;;; and calls each add a level. Forms that only bind or wrap a body add no
;;; level (LET, HANDLER-CASE, WITH-* macros, ...), test definitions are roots
;;; like DEFUN and assertions add no level (backlog 019), and positions that
;;; are not forms at all (lambda lists, binding pairs, clause keys, LOOP
;;; destructuring patterns) are never counted as calls. See
;;; docs/analyzer-contract.md, "Nesting depth".

(defparameter +wrapper-form-names+
  '("LET" "LET*" "FLET" "LABELS" "MACROLET" "SYMBOL-MACROLET"
    "DESTRUCTURING-BIND" "MULTIPLE-VALUE-BIND"
    "HANDLER-CASE" "HANDLER-BIND" "RESTART-CASE" "RESTART-BIND"
    "IGNORE-ERRORS" "UNWIND-PROTECT"
    "PROGN" "PROG1" "PROG2" "MULTIPLE-VALUE-PROG1" "LOCALLY"
    "BLOCK" "CATCH" "TAGBODY" "EVAL-WHEN" "THE")
  "Forms that bind or wrap a body without adding a level of logic.")

(defparameter +assertion-form-names+
  '("IS" "IS-TRUE" "IS-FALSE" "IS-EVERY" "SIGNALS" "FINISHES" ; FiveAM
    "ISNT" "IS-VALUES" "ISNT-VALUES" "TRUE" "FALSE" "OF-TYPE"  ; Parachute
    "FINISH" "FAIL"
    "OK" "NG" "OUTPUTS" "EXPANDS" "TESTING")                  ; rove
  "Test-framework assertion and grouping forms: one check, no level of logic.")

(defparameter +definition-form-names+
  '("DEFVAR" "DEFPARAMETER" "DEFCONSTANT" "DEFINE-SYMBOL-MACRO"
    "DEFGENERIC" "DEFCLASS" "DEFINE-CONDITION" "DEFSTRUCT"
    "DEFTYPE" "DEFSETF" "DEFINE-COMPILER-MACRO" "DEFINE-SETF-EXPANDER"
    "DEFINE-MODIFY-MACRO" "DEFPACKAGE")
  "Defining forms other than DEFUN, DEFMACRO and DEFMETHOD. Like those they
are roots: they add no level, and only the code in them is walked, not their
names, slot specifications or options (backlog 028).")

(defparameter +never-walked-form-names+
  '("QUOTE" "QUASIQUOTE" "DECLARE")
  "Forms whose contents are data or declarations, not logic.")

(defparameter +loop-pattern-keywords+
  '("FOR" "AS" "WITH" "USING" "INTO")
  "LOOP keywords followed by a variable or destructuring pattern.")

(defun with-macro-name-p (name)
  (and (> (length name) 5)
       (string= "WITH-" name :end2 5)))

(defun markup-cst-p (cst)
  (let ((head (cst-head-symbol cst)))
    (and head (keywordp head))))

(defun assertion-cst-p (cst)
  (name-in-list-p cst +assertion-form-names+))

(defun wrapper-cst-p (cst)
  (let ((name (cst-head-name cst)))
    (and name
         (or (member name +wrapper-form-names+ :test #'string=)
             (with-macro-name-p name)))))

(defun definition-form-cst-p (cst)
  (name-in-list-p cst +definition-form-names+))

(defun lisp-nesting-weight (cst)
  (if (and (cst-head-symbol cst)
           (not (function-like-definition-cst-p cst))
           (not (definition-form-cst-p cst))
           (not (test-definition-cst-p cst))
           (not (assertion-cst-p cst))
           (not (wrapper-cst-p cst))
           (not (markup-cst-p cst))
           (not (coalton-block-cst-p cst)))
      1
      0))

(defun nesting-weight (cst)
  "1 if CST adds a level of nesting, else 0."
  (if (coalton-dialect-p)
      (coalton-nesting-weight cst)
      (lisp-nesting-weight cst)))

;;; Children: the forms directly inside a form, each paired with the extra
;;; depth it sits at (1 for the body of a local function, else 0).

(defun plain-children (csts)
  (loop for cst in csts
        when (cst-list-p cst)
          collect (cons cst 0)))

(defun nested-children (csts)
  (loop for cst in csts
        when (cst-list-p cst)
          collect (cons cst 1)))

(defun binding-value-forms (bindings-cst)
  "The init (and step) forms of a LET- or DO-style binding list."
  (loop for binding in (cst-elements bindings-cst)
        append (rest (cst-elements binding))))

(defun single-binding-p (bindings-cst)
  (let ((first-element (first (cst-elements bindings-cst))))
    (and first-element
         (cst:atom first-element))))

(defun let-like-children (elements)
  (plain-children (append (binding-value-forms (second elements))
                          (cddr elements))))

(defun when-let-children (elements)
  (let ((bindings (second elements)))
    (plain-children (append (if (single-binding-p bindings)
                                (rest (cst-elements bindings))
                                (binding-value-forms bindings))
                            (cddr elements)))))

(defun local-function-children (elements)
  (append (loop for definition in (cst-elements (second elements))
                append (nested-children (cddr (cst-elements definition))))
          (plain-children (cddr elements))))

(defun clause-children (elements keys-to-skip)
  "The forms of each clause in ELEMENTS, skipping KEYS-TO-SKIP leading parts."
  (plain-children (loop for clause in elements
                        append (nthcdr keys-to-skip (cst-elements clause)))))

(defun dolist-children (elements)
  (plain-children (append (rest (cst-elements (second elements)))
                          (cddr elements))))

(defun do-children (elements)
  (plain-children (append (binding-value-forms (second elements))
                          (cst-elements (third elements))
                          (cdddr elements))))

(defun loop-children (elements)
  (loop for (previous element) on (cons nil (rest elements))
        while element
        unless (and previous
                    (symbolp (cst:raw previous))
                    (member (symbol-name (cst:raw previous))
                            +loop-pattern-keywords+
                            :test #'string=))
          when (cst-list-p element)
            collect (cons element 0)))

(defun with-macro-children (elements)
  "A WITH-* macro's first argument is usually a spec such as (stream path):
walk the forms inside it without counting the spec itself."
  (let ((spec (second elements)))
    (plain-children (append (if (and (cst-list-p spec)
                                     (not (markup-cst-p spec)))
                                (rest (cst-elements spec))
                                (list spec))
                            (cddr elements)))))

(defun skip-keyword-options (csts)
  "Drop leading :KEY VALUE pairs, as in Parachute's (define-test name
:parent suite body...)."
  (loop while (and (rest csts)
                   (keywordp (cst:raw (first csts))))
        do (setf csts (cddr csts)))
  csts)

(defun test-definition-children (cst)
  "The body of a test definition: after its name, DEF-TEST's option list and
any leading keyword options. A docstring is an atom and is never walked."
  (let ((elements (cst-elements cst)))
    (plain-children
     (skip-keyword-options
      (if (string= (cst-head-name cst) "DEF-TEST")
          (cdddr elements)
          (cddr elements))))))

(defun function-form-children (elements)
  (let ((target (second elements)))
    (when (string= (cst-head-name target) "LAMBDA")
      (plain-children (list target)))))

;;; Defining forms: the code in them, without what only names or describes.

(defun slot-initform-forms (slot-cst)
  "The :INITFORM of a DEFCLASS slot specification (name option value ...)."
  (loop for (key value) on (rest (cst-elements slot-cst)) by #'cddr
        when (and value (cst-symbol-named-p key "INITFORM"))
          collect value))

(defun class-definition-children (elements)
  "(defclass name supers (slot...) option...): slot initforms, and the
options, which are keyword-headed and add no level themselves."
  (plain-children
   (append (loop for slot in (cst-elements (fourth elements))
                 append (slot-initform-forms slot))
           (nthcdr 4 elements))))

(defun struct-definition-children (elements)
  "(defstruct name-and-options slot...): the default of each (name default
...) slot."
  (plain-children
   (loop for slot in (cddr elements)
         when (cst-list-p slot)
           collect (second (cst-elements slot)))))

(defun method-option-body (option-cst)
  "The body of a DEFGENERIC option (:method qualifier* lambda-list form...)."
  (rest (member-if (lambda (element)
                     (and (typep element 'cst:cst)
                          (cst:proper-list-p element)))
                   (rest (cst-elements option-cst)))))

(defun generic-definition-children (elements)
  "(defgeneric name lambda-list option...): only :METHOD options hold code."
  (plain-children
   (loop for option in (cdddr elements)
         when (cst-symbol-named-p (first (cst-elements option)) "METHOD")
           append (method-option-body option))))

(defun definition-form-children (name elements)
  (cond ((member name '("DEFVAR" "DEFPARAMETER" "DEFCONSTANT"
                        "DEFINE-SYMBOL-MACRO")
                 :test #'string=)
         (plain-children (cddr elements)))
        ((member name '("DEFCLASS" "DEFINE-CONDITION") :test #'string=)
         (class-definition-children elements))
        ((string= name "DEFSTRUCT")
         (struct-definition-children elements))
        ((string= name "DEFGENERIC")
         (generic-definition-children elements))
        ((member name '("DEFTYPE" "DEFINE-COMPILER-MACRO"
                        "DEFINE-SETF-EXPANDER")
                 :test #'string=)
         ;; (deftype name lambda-list form...)
         (plain-children (cdddr elements)))
        ((string= name "DEFSETF")
         ;; (defsetf name lambda-list (store-variable...) form...)
         (plain-children (nthcdr 4 elements)))
        (t
         '())))

(defun special-form-children (name elements)
  (cond ((member name '("LET" "LET*" "SYMBOL-MACROLET") :test #'string=)
         (let-like-children elements))
        ((member name '("WHEN-LET" "WHEN-LET*" "IF-LET" "IF-LET*")
                 :test #'string=)
         (when-let-children elements))
        ((member name '("FLET" "LABELS" "MACROLET") :test #'string=)
         (local-function-children elements))
        ((member name '("HANDLER-BIND" "RESTART-BIND") :test #'string=)
         (let-like-children elements))
        (t
         (clause-form-children name elements))))

(defun clause-form-children (name elements)
  (cond ((string= name "COND")
         (clause-children (rest elements) 0))
        ((member name '("CASE" "ECASE" "CCASE" "TYPECASE" "ETYPECASE"
                        "CTYPECASE")
                 :test #'string=)
         (append (plain-children (list (second elements)))
                 (clause-children (cddr elements) 1)))
        ((member name '("HANDLER-CASE" "RESTART-CASE") :test #'string=)
         (append (plain-children (list (second elements)))
                 (clause-children (cddr elements) 2)))
        (t
         (binding-form-children name elements))))

(defun binding-form-children (name elements)
  (cond ((member name '("MULTIPLE-VALUE-BIND" "DESTRUCTURING-BIND" "LAMBDA"
                        "THE" "BLOCK" "RETURN-FROM" "EVAL-WHEN")
                 :test #'string=)
         (plain-children (cddr elements)))
        ((member name '("DOLIST" "DOTIMES") :test #'string=)
         (dolist-children elements))
        ((member name '("DO" "DO*") :test #'string=)
         (do-children elements))
        ((string= name "LOOP")
         (loop-children elements))
        ((string= name "FUNCTION")
         (function-form-children elements))
        ((with-macro-name-p name)
         (with-macro-children elements))
        (t
         (plain-children (rest elements)))))

(defun nesting-children (cst)
  "The forms inside CST, as (child . extra-depth) pairs."
  (let ((elements (cst-elements cst))
        (name (cst-head-name cst)))
    (cond ((null elements)
           '())
          ((coalton-dialect-p)
           (coalton-nesting-children cst))
          ((function-like-definition-cst-p cst)
           (plain-children (definition-body-csts cst)))
          ((test-definition-cst-p cst)
           (test-definition-children cst))
          ((null name)
           (plain-children elements))
          ((member name +never-walked-form-names+ :test #'string=)
           '())
          ((definition-form-cst-p cst)
           (definition-form-children name elements))
          (t
           (special-form-children name elements)))))

;;; The walk. Each top-level form is walked once, noting every form where
;;; the depth crosses into warning or error territory and the deepest path.
;;; One diagnostic is reported per top-level form and severity, at the first
;;; crossing; the others are listed in its explanation (backlog 013).

(defstruct nesting-crossing
  cst
  severity
  depth)

(defstruct nesting-walk
  warning-threshold
  error-threshold
  (crossings '())
  (max-depth 0)
  (deepest-path '()))

(defun note-nesting-node (walk cst parent-depth node-depth node-path)
  (let ((parent-severity (severity-for-thresholds
                          parent-depth
                          (nesting-walk-warning-threshold walk)
                          (nesting-walk-error-threshold walk)))
        (node-severity (severity-for-thresholds
                        node-depth
                        (nesting-walk-warning-threshold walk)
                        (nesting-walk-error-threshold walk))))
    (when (> node-depth (nesting-walk-max-depth walk))
      (setf (nesting-walk-max-depth walk) node-depth
            (nesting-walk-deepest-path walk) (reverse node-path)))
    (when (and node-severity
               (not (eq node-severity parent-severity)))
      (push (make-nesting-crossing :cst cst
                                   :severity node-severity
                                   :depth node-depth)
            (nesting-walk-crossings walk)))))

(defun nesting-path-label (cst extra)
  (cond ((plusp extra) "local function")
        ((= 1 (nesting-weight cst)) (string-downcase (cst-head-name cst)))))

(defun walk-nesting (walk cst parent-depth node-path)
  (let* ((node-depth (+ parent-depth (nesting-weight cst)))
         (label (nesting-path-label cst 0))
         (path (if label (cons label node-path) node-path)))
    (note-nesting-node walk cst parent-depth node-depth path)
    ;; The children are found in CST's dialect and walked in theirs.
    (let ((children (nesting-children cst))
          (*dialect* (dialect-inside cst)))
      (loop for (child . extra) in children
            do (walk-nesting walk child (+ node-depth extra)
                             (if (plusp extra)
                                 (cons (nesting-path-label child extra) path)
                                 path))))))

;;; Guidance

(defparameter +conditional-names+
  '("if" "when" "unless" "cond" "case" "ecase" "ccase" "typecase"
    "etypecase" "ctypecase" "when-let" "when-let*" "if-let" "if-let*"
    "match"))

(defparameter +iteration-names+
  '("loop" "dolist" "dotimes" "do" "do*" "mapcar" "mapc" "mapcan" "maphash"
    "map" "reduce" "remove-if" "remove-if-not" "find-if" "some" "every"))

(defparameter +coalton-iteration-names+
  '("loop" "while" "while-let" "for" "rec" "map" "fold" "foldr" "filter"
    "dotimes" "dolist"))

(defun iteration-names ()
  (if (coalton-dialect-p) +coalton-iteration-names+ +iteration-names+))

(defun count-path-members (path names)
  (count-if (lambda (label) (member label names :test #'string=)) path))

(defun iteration-before-end-p (path)
  (let ((position (position-if (lambda (label)
                                 (member label (iteration-names)
                                         :test #'string=))
                               path)))
    (and position
         (>= (- (length path) position) 3))))

(defun inner-lambda-p (path)
  "True when a LAMBDA or local function sits below other logic in PATH."
  (let ((position (or (position (if (coalton-dialect-p) "fn" "lambda") path
                                :test #'string=)
                      (position "local function" path :test #'string=))))
    (and position (plusp position))))

(defun nesting-suggestion (path)
  "A concrete refactoring hint for the deepest PATH through a definition."
  (cond ((and (inner-lambda-p path) (coalton-dialect-p))
         "give the inner FN a name: DEFINE it at top level and pass it by name")
        ((inner-lambda-p path)
         "give the inner LAMBDA or local function a name: make it a top-level function and pass it by name")
        ((>= (count-path-members path +conditional-names+) 3)
         "flatten the nested conditionals: combine tests with AND or a single COND, or move the inner branch into a helper that returns early")
        ((iteration-before-end-p path)
         "extract the loop body into a helper that handles one element")
        (t
         "extract the innermost logic into a named helper, or bind intermediate results with LET instead of nesting calls")))

(defun format-nesting-path (path)
  (format nil "~{~A~^ > ~}" path))

(defun crossing-line (crossing source-index)
  (let ((span (cst-span source-index (nesting-crossing-cst crossing))))
    (and span (source-span-start-line span))))

(defun nesting-explanation (crossings walk source-index)
  (let ((lines (remove-duplicates
                (remove nil (mapcar (lambda (crossing)
                                      (crossing-line crossing source-index))
                                    crossings))
                :from-end t))
        (deepest (format nil "Deepest path (~D levels): ~A."
                         (nesting-walk-max-depth walk)
                         (format-nesting-path
                          (nesting-walk-deepest-path walk)))))
    (if (rest crossings)
        (format nil "~D forms in this definition cross the threshold, at lines ~{~D~^, ~}. ~A"
                (length crossings) lines deepest)
        deepest)))

(defun collapsed-nesting-diagnostic (path source-index walk crossings
                                     definition-context)
  (let* ((first-crossing (first crossings))
         (diagnostic (make-nesting-depth-diagnostic
                      path
                      (cst-span source-index (nesting-crossing-cst first-crossing))
                      (nesting-crossing-depth first-crossing)
                      (nesting-walk-warning-threshold walk)
                      (nesting-walk-error-threshold walk)
                      (nesting-crossing-severity first-crossing)
                      :definition-context definition-context)))
    (setf (analysis-diagnostic-measured diagnostic)
          (list :depth (nesting-crossing-depth first-crossing)
                :deepest (nesting-walk-max-depth walk)
                :locations (length crossings))
          (analysis-diagnostic-explanation diagnostic)
          (nesting-explanation crossings walk source-index)
          (analysis-diagnostic-suggestion diagnostic)
          (nesting-suggestion (nesting-walk-deepest-path walk)))
    diagnostic))

(defun nesting-diagnostics-for-cst (path source-index cst
                                    warning-threshold error-threshold)
  (let ((walk (make-nesting-walk :warning-threshold warning-threshold
                                 :error-threshold error-threshold))
        (definition-context (definition-context-for-cst source-index cst)))
    (walk-nesting walk cst 0 '())
    (let ((crossings (reverse (nesting-walk-crossings walk))))
      (loop for severity in '(:warning :error)
            for matching = (remove severity crossings
                                   :test-not #'eq
                                   :key #'nesting-crossing-severity)
            when matching
              collect (collapsed-nesting-diagnostic path source-index walk
                                                    matching
                                                    definition-context)))))

(defun nesting-depth-diagnostics-for-forms (path source-index forms
                                            warning-threshold error-threshold)
  (loop for unit in (analysis-units forms)
        append (with-analysis-unit (cst unit)
                 (when (cst-list-p cst)
                   (nesting-diagnostics-for-cst path source-index cst
                                                warning-threshold
                                                error-threshold)))))
