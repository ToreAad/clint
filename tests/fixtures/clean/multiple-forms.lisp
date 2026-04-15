(defun normalize-name (name)
  (string-downcase name))

(defmacro with-greeting (name)
  `(list :hello ,name))
