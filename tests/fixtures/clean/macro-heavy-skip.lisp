(defmacro my-when (test &body body)
  `(when ,test
     ,@body))

(defun macro-heavy-demo (value ready)
  (my-when ready
    (step-1 value)
    (step-2 value)
    (step-3 value)
    (step-4 value)
    (step-5 value)
    (step-6 value)
    (step-7 value)
    (step-8 value)
    (step-9 value)))
