;; SB-INT and UIOP exist in the analyzer image, these symbols do not.
(defun uses-image-packages (x)
  (sb-int:no-such-symbol-in-this-image (uiop:nor-this-one x)))
