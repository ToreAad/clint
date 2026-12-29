(in-package #:clint/analyzer)

;;; Coalton (backlog 021). Coalton is read by the same reader as Lisp, so the
;;; rules stay the same and only what a form means changes: which forms are
;;; definitions, which add a level of logic, and which positions hold a
;;; pattern or a type rather than an expression. *DIALECT* says which
;;; language the form at hand is in:
;;;
;;;   - a .coal file is Coalton throughout;
;;;   - in a Lisp file, the forms inside COALTON-TOPLEVEL and COALTON are;
;;;   - inside Coalton, the body of LISP and LISP-TOPLEVEL is Lisp again.
;;;
;;; Names are compared by symbol name, so COALTON:DEFINE and DEFINE are the
;;; same form. See docs/analyzer-contract.md, "Coalton".

(defparameter +coalton-block-form-names+ '("COALTON-TOPLEVEL" "COALTON")
  "Lisp forms whose contents are Coalton.")

(defparameter +coalton-lisp-form-names+ '("LISP" "LISP-TOPLEVEL")
  "Coalton forms whose body is Lisp.")

(defparameter +coalton-declaration-form-names+
  '("DECLARE" "PACKAGE"
    "DEFINE-TYPE" "DEFINE-STRUCT" "DEFINE-CLASS" "DEFINE-TYPE-ALIAS"
    "DEFINE-EXCEPTION" "DEFINE-RESUMPTION"
    "DERIVE" "REPR" "INLINE" "NOINLINE" "MONOMORPHIZE" "SPECIALIZE"
    "BREAK" "CONTINUE")
  "Coalton forms that hold types, names or nothing: no expression to walk.")

(defparameter +coalton-wrapper-form-names+
  '("DEFINE" "DEFINE-INSTANCE" "COALTON-TOPLEVEL"
    "LET" "LET*" "DO" "PROGN" "THE" "UNWIND-PROTECT"
    "LISP" "LISP-TOPLEVEL")
  "Coalton forms that define, bind or wrap without adding a level of logic.")

(defparameter +coalton-structural-form-names+
  (append +coalton-wrapper-form-names+
          +coalton-declaration-form-names+
          '("FN" "MATCH" "IF" "WHEN" "UNLESS" "COND" "AND" "OR"
            "WHILE" "WHILE-LET" "FOR" "LOOP" "REC" "RETURN"
            "CATCH" "RESUMABLE" "THROW" "RESUME-TO"))
  "Coalton syntax: forms that are not a call for inline-call-chain.")

(defun coalton-source-path-p (path)
  "True if PATH names a file of native Coalton syntax (.coal)."
  (let ((type (pathname-type (pathname path))))
    (and type (string-equal type "coal"))))

(defun coalton-dialect-p ()
  (eq *dialect* :coalton))

(defun coalton-block-cst-p (cst)
  (name-in-list-p cst +coalton-block-form-names+))

(defun dialect-inside (cst)
  "The dialect of the forms inside CST, which is itself in *DIALECT*."
  (cond ((and (not (coalton-dialect-p)) (coalton-block-cst-p cst))
         :coalton)
        ((and (coalton-dialect-p)
              (name-in-list-p cst +coalton-lisp-form-names+))
         :lisp)
        (t
         *dialect*)))

;;; Units: each form inside a COALTON-TOPLEVEL block is analyzed as a
;;; top-level form of its own, and so is each method of a DEFINE-INSTANCE.

(defun list-csts (csts)
  (remove-if-not #'cst-list-p csts))

(defun nested-unit-csts (cst dialect)
  "The forms CST only groups, and their dialect; NIL if CST is a unit."
  (let ((name (cst-head-name cst))
        (elements (cst-elements cst)))
    (cond ((null name)
           nil)
          ((and (eq dialect :lisp) (string= name "COALTON-TOPLEVEL"))
           (values (list-csts (rest elements)) :coalton))
          ((and (eq dialect :coalton) (string= name "DEFINE-INSTANCE"))
           (values (list-csts (cddr elements)) :coalton))
          ((and (eq dialect :coalton) (string= name "LISP-TOPLEVEL"))
           (values (list-csts (cddr elements)) :lisp))
          ((and (eq dialect :coalton) (string= name "PROGN"))
           (values (list-csts (rest elements)) :coalton)))))

(defun units-for-cst (cst dialect)
  (multiple-value-bind (nested nested-dialect) (nested-unit-csts cst dialect)
    (if nested-dialect
        (loop for inner in nested
              append (units-for-cst inner nested-dialect))
        (list (make-analysis-unit :cst cst :dialect dialect)))))

(defun analysis-units (forms)
  "The units of a file's top-level FORMS, the file being in *DIALECT*."
  (loop for form in forms
        append (units-for-cst (parsed-form-cst form) *dialect*)))

;;; Definitions

(defun coalton-define-cst-p (cst)
  "(define name value) or (define (name parameter...) body...)."
  (and (name-in-list-p cst '("DEFINE"))
       (second (cst-elements cst))
       t))

(defun coalton-definition-name-raw (cst)
  (let ((raw (definition-name-raw cst)))
    (if (consp raw) (first raw) raw)))

;;; Expressions. A Coalton form's children are its expressions only: the
;;; walks never see a pattern, a parameter list, a binding name or a type.

(defun cst-symbol-named-p (cst name)
  (and (typep cst 'cst:cst)
       (cst:atom cst)
       (let ((raw (cst:raw cst)))
         (and raw (symbolp raw) (string= (symbol-name raw) name)))))

(defun coalton-short-let-p (elements)
  "(let pattern = value), the LET statement of a DO block or a body."
  (cst-symbol-named-p (third elements) "="))

(defun coalton-binding-value-forms (bindings-cst)
  "The values of a LET binding list. (declare name type) entries have none."
  (loop for binding in (cst-elements bindings-cst)
        unless (name-in-list-p binding '("DECLARE"))
          append (rest (cst-elements binding))))

(defun coalton-let-children (elements)
  (plain-children
   (if (coalton-short-let-p elements)
       (cdddr elements)
       (append (coalton-binding-value-forms (second elements))
               (cddr elements)))))

(defun coalton-bind-statement-p (cst)
  "(pattern <- value) in a DO block."
  (cst-symbol-named-p (second (cst-elements cst)) "<-"))

(defun coalton-do-children (elements)
  (plain-children
   (loop for element in (rest elements)
         append (if (coalton-bind-statement-p element)
                    (cddr (cst-elements element))
                    (list element)))))

(defun coalton-match-children (elements)
  "The matched expression and the body of every clause, patterns skipped."
  (append (plain-children (list (second elements)))
          (clause-children (cddr elements) 1)))

(defun coalton-loop-children (name elements)
  (cond ((string= name "REC")
         ;; (rec name ((variable value)...) body...)
         (plain-children (append (binding-value-forms (third elements))
                                 (cdddr elements))))
        (t
         ;; (for pattern in value body...), (while-let pattern = value body...)
         (plain-children (nthcdr 3 elements)))))

(defun coalton-body-form-children (name elements)
  "Forms that are a head, some syntax, and then expressions."
  (cond ((member name '("DEFINE" "DEFINE-INSTANCE" "FN" "THE" "LISP-TOPLEVEL")
                 :test #'string=)
         (plain-children (cddr elements)))
        ((string= name "LISP")
         ;; (lisp type (variable...) lisp-body...)
         (plain-children (cdddr elements)))
        ((member name '("REC" "FOR" "WHILE-LET") :test #'string=)
         (coalton-loop-children name elements))
        (t
         (plain-children (rest elements)))))

(defun coalton-special-form-children (name elements)
  (cond ((member name '("LET" "LET*") :test #'string=)
         (coalton-let-children elements))
        ((string= name "DO")
         (coalton-do-children elements))
        ((member name '("MATCH" "CATCH" "RESUMABLE") :test #'string=)
         (coalton-match-children elements))
        ((string= name "COND")
         (clause-children (rest elements) 0))
        (t
         (coalton-body-form-children name elements))))

(defun coalton-nesting-children (cst)
  "The expressions inside Coalton form CST, as (child . extra-depth) pairs."
  (let ((elements (cst-elements cst))
        (name (cst-head-name cst)))
    (cond ((null elements)
           '())
          ((null name)
           (plain-children elements))
          ((member name +coalton-declaration-form-names+ :test #'string=)
           '())
          (t
           (coalton-special-form-children name elements)))))

(defun coalton-nesting-weight (cst)
  "1 if Coalton form CST adds a level of nesting, else 0."
  (let ((name (cst-head-name cst)))
    (if (and name
             (not (member name +coalton-wrapper-form-names+ :test #'string=)))
        1
        0)))

(defun coalton-ordinary-call-cst-p (cst)
  (let ((head (cst-head-symbol cst)))
    (and head
         (not (keywordp head))
         (not (member (symbol-name head) +coalton-structural-form-names+
                      :test #'string=)))))

;;; dense-branch: the branches of IF, WHEN, UNLESS, COND and MATCH.

(defun coalton-dense-branch-diagnostics (path source-index cst
                                         max-branch-lines max-branch-forms
                                         definition-context)
  (let ((name (cst-head-name cst))
        (elements (cst-elements cst)))
    (flet ((branches (function elements)
             (funcall function path source-index elements
                      max-branch-lines max-branch-forms definition-context)))
      (cond ((null name)
             '())
            ((string= name "IF")
             (branches #'if-branch-diagnostics-for-elements elements))
            ((member name '("WHEN" "UNLESS") :test #'string=)
             (branches #'body-branch-diagnostics-for-elements elements))
            ((string= name "COND")
             (branches #'clause-branch-diagnostics-for-elements elements))
            ((member name '("MATCH" "CATCH" "RESUMABLE") :test #'string=)
             ;; The clauses follow the matched expression.
             (branches #'clause-branch-diagnostics-for-elements
                       (rest elements)))
            (t
             '())))))
