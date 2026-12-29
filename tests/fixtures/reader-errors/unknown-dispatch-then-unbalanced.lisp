(defun broken (name)
  (format nil #?"hello ${name}")

(defun never-closed (x)
  (list x
