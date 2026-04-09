(defun summarize-order (order)
  (when order
    (let ((customer (getf order :customer)))
      (if customer
          (let ((address (getf customer :address)))
            (when address
              (format nil "~A, ~A"
                      (getf address :city)
                      (getf address :country))))
          "missing customer"))))
