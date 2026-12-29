(defun greeting (name)
  (format nil #?"hello ${name}"))

(defun farewell (name)
  (format nil #?"goodbye ${name}"))

(defun after-the-unreadable-form (items)
  (dolist (item items)
    (when (plusp item)
      (unless (oddp item)
        (let ((half (/ item 2)))
          (when (> half 10)
            (print (list item half))))))))
