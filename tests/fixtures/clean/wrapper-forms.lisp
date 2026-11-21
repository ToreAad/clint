(defun wrapper-forms-demo (path)
  (handler-case
      (with-open-file (stream path)
        (let ((header (read-line stream nil)))
          (let* ((size (file-length stream)))
            (multiple-value-bind (name type) (parse-header header)
              (destructuring-bind (&key width height) (parse-dimensions header)
                (unwind-protect
                     (progn
                       (handler-bind ((warning #'muffle-warning))
                         (flet ((report (label value)
                                  (format t "~A: ~A~%" label value)))
                           (report name size)
                           (report type (list width height)))))
                  (close stream)))))))
    (error (condition)
      (format nil "failed: ~A" condition))))
