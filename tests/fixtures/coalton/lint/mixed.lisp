(in-package #:clint-fixtures/coalton-mixed)

;; Coalton inside Lisp, and Lisp inside Coalton.

(defun lisp-side (x)
  (coalton (finish (stage-three (stage-two (stage-one x))))))

(coalton-toplevel
  (declare to-lisp (Integer -> Integer))
  (define (to-lisp n)
    (lisp Integer (n)
      (cl:if (cl:plusp n)
             (cl:dolist (item (cl:list n))
               (cl:when item
                 (cl:unless (cl:zerop item)
                   (cl:print (cl:list (cl:abs item))))))
             0)))

  (define-instance (Eq Shape)
    (define (== left right)
      (match (Tuple left right)
        ((Tuple (Circle a) (Circle b))
         (trace "comparing circles")
         (trace "step 2")
         (trace "step 3")
         (trace "step 4")
         (trace "step 5")
         (trace "step 6")
         (trace "step 7")
         (trace "step 8")
         (== a b))
        (_ False)))))
