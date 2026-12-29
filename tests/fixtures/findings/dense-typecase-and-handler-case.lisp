(defun describe-value (value)
  (etypecase value
    (integer
     (note-kind :integer) (note-sign value) (note-size value)
     (note-parity value) (note-bits value) (note-range value)
     (note-origin value) (note-use value) (finish value))
    (string
     value)))

(defun guarded (thunk)
  (handler-case (funcall thunk)
    (file-error (condition)
      (note-kind :file) (note-path condition) (note-size condition)
      (note-parity condition) (note-bits condition) (note-range condition)
      (note-origin condition) (note-use condition) (finish condition))
    (error ()
      nil)))
