;;; Deep logic inside a test is still flagged: the test definition and IS
;;; add nothing, but the lambda, the conditionals and the calls below do.

(test every-order-has-a-priced-line
  (is (every (lambda (order)
               (when (order-open-p order)
                 (some (lambda (line)
                         (and (line-priced-p line)
                              (> (line-total (line-price line)) 0)))
                       (order-lines order))))
             (fetch-orders))))
