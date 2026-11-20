(in-package #:clint/analyzer)

;;; Nesting depth measures logical structure: conditionals, loops, lambdas
;;; and calls each add a level. Forms that only bind or wrap a body add no
;;; level (LET, HANDLER-CASE, WITH-* macros, ...), and positions that are
;;; not forms at all (lambda lists, binding pairs, clause keys, LOOP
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

(defparameter +never-walked-form-names+
  '("QUOTE" "QUASIQUOTE" "DECLARE")
  "Forms whose contents are data or declarations, not logic.")

(defparameter +loop-pattern-keywords+
  '("FOR" "AS" "WITH" "USING" "INTO")
  "LOOP keywords followed by a variable or destructuring pattern.")

(defun cst-head-name (cst)
  (let ((head (cst-head-symbol cst)))
    (and head (symbol-name head))))

(defun cst-list-p (cst)
  (and (typep cst 'cst:cst)
       (cst:consp cst)))

(defun with-macro-name-p (name)
  (and (> (length name) 5)
       (string= "WITH-" name :end2 5)))

(defun markup-cst-p (cst)
  (let ((head (cst-head-symbol cst)))
    (and head (keywordp head))))

(defun wrapper-cst-p (cst)
  (let ((name (cst-head-name cst)))
    (and name
         (or (member name +wrapper-form-names+ :test #'string=)
             (with-macro-name-p name)))))

(defun nesting-weight (cst)
  "1 if CST adds a level of nesting, else 0."
  (if (and (cst-head-symbol cst)
           (not (function-like-definition-cst-p cst))
           (not (wrapper-cst-p cst))
           (not (markup-cst-p cst)))
      1
      0))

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

(defun function-form-children (elements)
  (let ((target (second elements)))
    (when (string= (cst-head-name target) "LAMBDA")
      (plain-children (list target)))))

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
          ((function-like-definition-cst-p cst)
           (plain-children (definition-body-csts cst)))
          ((null name)
           (plain-children elements))
          ((member name +never-walked-form-names+ :test #'string=)
           '())
          (t
           (special-form-children name elements)))))

;;; The walk

(defun maybe-nesting-depth-diagnostic (path source-index cst node-depth
                                       current-depth
                                       warning-threshold error-threshold
                                       definition-context)
  (let ((parent-severity (severity-for-thresholds current-depth
                                                  warning-threshold
                                                  error-threshold))
        (node-severity (severity-for-thresholds node-depth
                                                warning-threshold
                                                error-threshold)))
    (when (and node-severity
               (not (eq node-severity parent-severity)))
      (make-nesting-depth-diagnostic path
                                     (cst-span source-index cst)
                                     node-depth
                                     warning-threshold
                                     error-threshold
                                     node-severity
                                     :definition-context
                                     definition-context))))

(defun analyze-nesting-node (path source-index cst current-depth
                             warning-threshold error-threshold
                             definition-context)
  (let* ((node-depth (+ current-depth (nesting-weight cst)))
         (diagnostic (maybe-nesting-depth-diagnostic path source-index cst
                                                     node-depth current-depth
                                                     warning-threshold
                                                     error-threshold
                                                     definition-context)))
    (nconc (and diagnostic (list diagnostic))
           (loop for (child . extra) in (nesting-children cst)
                 append (analyze-nesting-node path source-index child
                                              (+ node-depth extra)
                                              warning-threshold
                                              error-threshold
                                              definition-context)))))

(defun nesting-depth-diagnostics-for-forms (path source-index forms
                                            warning-threshold error-threshold)
  (loop for form in forms
        for cst = (parsed-form-cst form)
        when (cst-list-p cst)
          append (analyze-nesting-node path source-index cst 0
                                       warning-threshold error-threshold
                                       (definition-context-for-cst
                                        source-index cst))))
