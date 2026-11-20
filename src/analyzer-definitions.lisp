(in-package #:clint/analyzer)

;;; What each file defines, for the duplicate-definition rule. A definition
;;; is keyed by namespace and name; the name of a symbol includes its package,
;;; taken from an explicit qualifier or else from the file's IN-PACKAGE. The
;;; CLI compares the records of all analyzed files (src/cli-duplicates.lisp).

(defstruct definition-record
  path
  namespace
  key
  label
  span)

(defstruct definer
  "A defining form: NAME is the operator's name, KEY-PARTS says how to build
the key from the form's arguments: a positive integer N is the Nth argument,
and (N KEYWORD DEFAULT) is the value of KEYWORD in the list that is the Nth
argument, or DEFAULT."
  name
  namespace
  (key-parts '(1)))

(defparameter +built-in-definers+
  (append
   (mapcar (lambda (name) (make-definer :name name :namespace "function"))
           '("DEFUN" "DEFMACRO" "DEFGENERIC"))
   (mapcar (lambda (name) (make-definer :name name :namespace "variable"))
           '("DEFVAR" "DEFPARAMETER" "DEFCONSTANT" "DEFINE-SYMBOL-MACRO"))
   (mapcar (lambda (name) (make-definer :name name :namespace "type"))
           '("DEFCLASS" "DEFSTRUCT" "DEFINE-CONDITION" "DEFTYPE"))
   (list (make-definer :name "DEFPACKAGE" :namespace "package")))
  "Definitions checked by default. DEFMETHOD is left out on purpose: methods
on one generic function legitimately share its name.")

(defun find-definer (name definers)
  (or (find name definers :key #'definer-name :test #'string-equal)
      (find name +built-in-definers+ :key #'definer-name :test #'string-equal)))

(defun designator-package-name (raw)
  (typecase raw
    (string raw)
    (symbol (symbol-name raw))))

(defun symbol-home-package-name (symbol current-package)
  "The package SYMBOL was written in: its explicit qualifier, or
CURRENT-PACKAGE for an unqualified symbol."
  (let ((indicator (get symbol 'package-indicator))
        (home (symbol-package symbol)))
    (cond (indicator (string-upcase indicator))
          ((or (null home)
               (eq home *package*)
               (eq home (find-package "COMMON-LISP")))
           current-package)
          (t (package-name home)))))

(defun render-key-value (raw current-package)
  (cond ((keywordp raw)
         (string-downcase (symbol-name raw)))
        ((symbolp raw)
         (let ((package (symbol-home-package-name raw current-package)))
           (format nil "~@[~A::~]~A"
                   (and package (string-downcase package))
                   (string-downcase (symbol-name raw)))))
        ((stringp raw)
         (prin1-to-string raw))
        ((consp raw)
         (format nil "(~{~A~^ ~})"
                 (mapcar (lambda (part) (render-key-value part current-package))
                         raw)))
        (t
         (princ-to-string raw))))

(defun keyword-argument-value (list-raw keyword-name default)
  (if (listp list-raw)
      (loop for (key value) on list-raw by #'cddr
            when (and (symbolp key)
                      (string-equal (symbol-name key) keyword-name))
              return value
            finally (return default))
      default))

(defun definition-name-from-argument (raw namespace)
  "DEFSTRUCT and friends may write (NAME OPTIONS...); packages are string
designators."
  (cond ((and (string= namespace "type") (consp raw))
         (first raw))
        ((string= namespace "package")
         (designator-package-name raw))
        (t raw)))

(defun keyword-part-text (part arguments current-package)
  "The value of keyword part (INDEX KEYWORD-NAME DEFAULT), as key text. The
default is written as the value would print: get for :get."
  (destructuring-bind (index keyword-name default) part
    (let ((value (keyword-argument-value (nth (1- index) arguments)
                                         keyword-name
                                         part)))
      (if (eq value part)
          (string-downcase (or default ""))
          (render-key-value value current-package)))))

(defun key-part-text (part arguments namespace current-package)
  (if (integerp part)
      (render-key-value (definition-name-from-argument (nth (1- part) arguments)
                                                       namespace)
                        current-package)
      (keyword-part-text part arguments current-package)))

(defun definition-key (definer arguments current-package)
  (format nil "~{~A~^ ~}"
          (mapcar (lambda (part)
                    (key-part-text part arguments (definer-namespace definer)
                                   current-package))
                  (definer-key-parts definer))))

(defun definition-record-for-cst (source-index cst definer current-package)
  (let ((arguments (rest (cst:raw cst))))
    (when arguments
      (let ((key (definition-key definer arguments current-package)))
        (make-definition-record :namespace (definer-namespace definer)
                                :key key
                                :label (format nil "~A ~A"
                                               (definer-namespace definer)
                                               key)
                                :span (cst-span source-index cst))))))

(defun in-package-name (cst)
  (let ((elements (cst-elements cst)))
    (when (and (string= (cst-head-name cst) "IN-PACKAGE")
               (second elements))
      (designator-package-name (cst:raw (second elements))))))

(defun top-level-body (cst)
  (let ((name (cst-head-name cst)))
    (cond ((member name '("PROGN" "LOCALLY") :test #'string=)
           (rest (cst-elements cst)))
          ((string= name "EVAL-WHEN")
           (cddr (cst-elements cst))))))

(defun collect-definitions-in-csts (source-index csts definers current-package)
  "Definition records for top-level CSTS, and the package in effect after."
  (let ((records '()))
    (dolist (cst csts)
      (let ((package (in-package-name cst))
            (definer (and (cst-head-name cst)
                          (find-definer (cst-head-name cst) definers))))
        (cond (package
               (setf current-package (string-upcase package)))
              (definer
               (let ((record (definition-record-for-cst source-index cst definer
                                                        current-package)))
                 (when record (push record records))))
              ((top-level-body cst)
               (multiple-value-bind (inner package-after)
                   (collect-definitions-in-csts source-index (top-level-body cst)
                                                definers current-package)
                 (setf records (revappend inner records)
                       current-package package-after))))))
    (values (nreverse records) current-package)))

(defun collect-file-definitions (path source-index forms definers)
  "Definition records for the top-level FORMS of the file at PATH."
  (let ((records (collect-definitions-in-csts source-index
                                              (mapcar #'parsed-form-cst forms)
                                              definers
                                              nil)))
    (dolist (record records records)
      (setf (definition-record-path record) path))))
