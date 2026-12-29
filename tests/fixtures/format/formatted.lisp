(in-package #:clint-fixtures/format)

(defun foo (a b &optional c
            &key (d 1)
              e)
  "Doc
   string"
  (let* ((x 1)
         (y (list a
                  b)))
    ;; comment
    (cond ((= x 1)
           (print x))
          (t (print y)
             (print x)))
    (loop for i from 0 below 10
          for j = (* i 2)
          when (evenp i)
            collect i
            and collect j
          do (print i)
             (print j)
          finally (return x))
    (handler-case (foo)
      (error (e)
        (print e))))
  (flet ((bar (x)
           (* x 2)))
    (bar 2)
    #+sbcl
    (sb-ext:gc))
  (case x
    (1
     :one)
    ((2 3) :two)
    (otherwise
     nil))
  (make-instance 'foo :a 1
                      :b 2)
  (if a
      b
      c)
  (tagbody
   a
     (go a)))
(defclass foo (bar)
  ((a :initarg :a
      :reader a)
   (b
    :initform nil))
  (:documentation "x"))
(defmethod foo :around ((x integer)
                        y)
  (call-next-method))
(defmacro with-thing ((name &key x) &body body)
  `(let ((,name ,x))
     ,@body))
(with-thing (a :x 1)
  (print a))
(defstruct (p (:constructor mk (a
                                b)))
  a
  (b nil
   :type t))
(foo a ; one
       ; two
     b)
(do ((i 0 (1+ i)))
    ((= i 3)
     nil)
  (print i))
(multiple-value-bind (a b)
    (foo)
  (list a b))
