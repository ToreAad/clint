(in-package #:clint-fixtures/coalton-clean-block)

;; The forms of lint/clean.coal inside a COALTON-TOPLEVEL block.

(coalton-toplevel
  (define-type Shape
    (Circle Double-Float)
    (Rectangle Double-Float Double-Float))

  (declare area (Shape -> Double-Float))
  (define (area shape)
    (match shape
      ((Circle radius) (* 3.14159d0 (* radius radius)))
      ((Rectangle width height) (* width height))))

  (declare total-area (List (Optional (Tuple Integer (List Shape))) -> Double-Float))
  (define (total-area entries)
    (let ((shapes (collect-shapes (keep-present entries)))
          (declare areas (List Double-Float))
          (areas (map area shapes)))
      (sum areas)))

  (declare parse-all (String -> Optional (List Integer)))
  (define (parse-all text)
    (do
     (fields <- (split-fields (trim-blanks text)))
     ((Tuple numbers rest) <- (parse-numbers (drop-header fields)))
     (let checked = (check-all (drop-empty numbers)))
     (pure (append checked rest)))))
