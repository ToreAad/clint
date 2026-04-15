(defun healthy-example ()
  :ok)

(defun broken-example ()
  (when t
    (list :missing :closing
