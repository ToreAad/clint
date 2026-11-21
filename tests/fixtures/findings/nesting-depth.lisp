(defun nesting-depth-demo (orders ready)
  (when ready
    (dolist (order orders)
      (let ((items (getf order :items)))
        (if items
            (when ready
              (dolist (item items)
                (render item)))
            nil)))))
