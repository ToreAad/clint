(in-package #:shop)

(defun order-total (order)
  (reduce #'+ (order-prices order)))

(defvar *tax-rate* 25)

(defun print-order (order)
  (format t "~A~%" (order-total order)))
