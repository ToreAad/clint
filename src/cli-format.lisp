(in-package #:clint)

;;; clint format: reindent the selected files in place (src/formatter.lisp says
;;; what that covers). With --check nothing is
;;; written and the exit code says whether anything would be. Exit codes:
;;; 0 nothing to do or all done, 1 a file would change (--check) or could
;;; not be formatted.

(defun write-source-text (path text)
  (with-open-file (stream path :direction :output
                               :if-exists :supersede
                               :external-format :utf-8)
    (write-string text stream)))

(defun report-unreadable-file (path)
  (format *error-output* "~A: error: cannot format: the file is not UTF-8~%"
          (namestring path))
  (finish-output *error-output*))

(defun report-format-failure (path condition)
  (format *error-output* "~A:~D:~D: error: cannot format: ~A~%"
          (namestring path)
          (clint/formatter:format-error-line condition)
          (clint/formatter:format-error-column condition)
          (clint/formatter:format-error-message condition))
  (finish-output *error-output*))

(defun format-source-file (path check-p operator-specs)
  "Format the file at PATH, unless CHECK-P. Returns :UNCHANGED, :CHANGED (it
was rewritten, or would be) or :FAILED."
  (handler-case
      (multiple-value-bind (formatted changedp)
          (clint/formatter:format-source
           (uiop:read-file-string path :external-format :utf-8)
           :coalton-file-p (clint/formatter:coalton-source-path-p path)
           :operator-specs operator-specs)
        (cond ((not changedp)
               :unchanged)
              (t
               (unless check-p
                 (write-source-text path formatted))
               :changed)))
    (clint/formatter:format-error (condition)
      (report-format-failure path condition)
      :failed)
    (sb-int:character-decoding-error ()
      (report-unreadable-file path)
      :failed)))

(defun report-format-summary (check-p changed unchanged failed)
  (format *error-output*
          "clint: ~D file~:P ~:[reformatted~;would be reformatted~], ~D unchanged~@[, ~D could not be formatted~]~%"
          changed check-p unchanged (and (plusp failed) failed))
  (finish-output *error-output*))

(defun run-format-command (paths cli-arguments
                           &optional (stream *standard-output*))
  "Format PATHS, list the files that changed on STREAM, return the exit code."
  (let ((check-p (cli-arguments-format-check-p cli-arguments))
        (operator-specs (cli-settings-operator-specs
                         (resolve-config-settings
                          cli-arguments
                          :project-config (nearest-project-config-path))))
        (counts (list :changed 0 :unchanged 0 :failed 0)))
    (dolist (path paths)
      (let ((outcome (format-source-file path check-p operator-specs)))
        (incf (getf counts outcome))
        (when (eq outcome :changed)
          (format stream "~:[reformatted~;would reformat~] ~A~%"
                  check-p (namestring path)))))
    (finish-output stream)
    (report-format-summary check-p
                           (getf counts :changed)
                           (getf counts :unchanged)
                           (getf counts :failed))
    (if (or (plusp (getf counts :failed))
            (and check-p (plusp (getf counts :changed))))
        1
        0)))
