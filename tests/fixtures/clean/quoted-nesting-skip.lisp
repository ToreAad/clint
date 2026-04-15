(defun quoted-nesting-skip-demo ()
  '(when ready
     (let ((customer (normalize value)))
       (if customer
           (let ((address (trim customer)))
             (when address
               (render address)))
           nil))))
