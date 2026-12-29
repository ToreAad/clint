(in-package #:clint-fixtures/coalton-duplicates)

(coalton-toplevel
  (define-type Shape Circle)
  (define (area shape) 1)
  (define-class (Eq :a => Sized :a)
    (size (:a -> Integer))))

(coalton-toplevel
  (define-type (Shape :a) (Box :a))
  (define area 2)
  (define-class (Sized :a)
    (size (:a -> Integer)))
  (define-instance (Sized Integer)
    (define (size x) x))
  (define-instance (Sized String)
    (define (size x) 0)))

;; A Lisp function is in another namespace than a Coalton value.
(defun area (shape) shape)
