(defun nesting-collapse-demo (orders ready)
  (when ready
    (dolist (order orders)
      (case (order-kind order)
        (:retail
         (when ready (if order (render (order-id order)) nil)))
        (:wholesale (when ready (if order (render (order-sku order)) nil)))
        (:internal (when ready (if order (render (order-tag order)) nil)))
        (:sample (when ready (if order (render (format nil "~A" (string-upcase order))) nil)))))))
