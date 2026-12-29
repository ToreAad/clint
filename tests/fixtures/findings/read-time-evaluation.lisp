(defparameter *settings* '#.(error "clint must not evaluate this"))

(declaim #.*optimize-settings-of-a-system-that-is-not-loaded*)

(defun after-read-time-forms (x)
  (finish (stage-three (stage-two (stage-one x)))))
