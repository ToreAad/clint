(defun nesting-depth-profile-default-demo (value ready)
  (when ready
    (let ((customer value))
      (if customer
          (let ((address customer))
            (when address
              (progn
                address)))
          nil))))
