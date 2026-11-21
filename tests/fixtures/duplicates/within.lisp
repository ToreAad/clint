(defpackage #:within-demo
  (:use #:cl))

(in-package #:within-demo)

(defstruct (point (:constructor make-point (x y)))
  x
  y)

(defclass point ()
  ())

(defgeneric area (shape))

(defmethod area ((shape point))
  0)

(defmethod area ((shape symbol))
  0)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun helper (x)
    x))

(progn
  (defun helper (x)
    (list x)))

#+clint-never-defined
(defun area (shape)
  shape)
