(in-package #:clint-fixtures/coalton-format)

;; Lisp is left exactly as written,   
(defun   untouched (a)
      (list a
  a))

(defun expression ()
  (coalton
   (combine 1
            2)))

(defmacro template (name)
  `(coalton-toplevel
(define ,name 1)))

(coalton-toplevel
  (declare describe (Optional Integer -> String))
  (define (describe value)
    "A docstring
   whose second line stays put."
    (match value
      ((Some x) (let ((doubled (* 2 x))
                      (label "some"))
                  (combine label
                           doubled)))
      ((None)
       (cond
         ((quiet?) "")
         (True "none")))))

  (declare native-add (Integer -> Integer -> Integer))
  (define (native-add a b)
    (lisp Integer (a b)
      (cl:let ((sum (cl:+ a b)))
        (cl:values sum))))

;;; A section comment stays at the margin.
  ;; An ordinary comment is indented as code.
  (define-instance (Eq Shape)
    (define (== a b)
      (my-macro (a b)
        (same? a b)))))
