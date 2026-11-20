(in-package #:shop)

;; Replaces the definition in orders.lisp when this file loads later.
(defun order-total (order)
  (length (order-prices order)))

(defvar *tax-rate* 25)

(defun report-row (order)
  (list (order-total order)))

(in-package #:shop-admin)

;; Another package: not a duplicate of shop::print-order.
(defun print-order (order)
  (print order))

(defun shop::print-order (order)
  (print (list :order order)))
