(defun markup-logic-page (orders)
  (with-html-string
    (:ul
     (dolist (order orders)
       (when (order-visible-p order)
         (dolist (item (order-items order))
           (if (item-available-p item)
               (:li (when (item-discount item)
                      (format nil "~A" (item-label item))))
               (:li "sold out"))))))))
