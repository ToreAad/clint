(in-package #:clint)

(defparameter *default-slynk-port* 4005)
(defparameter *analyzer-scaffold-message*
  "clint analyzer scaffold loaded. See docs/analyzer-contract.md for the locked v1 contract.")

(defun command-line-arguments (&optional (argv sb-ext:*posix-argv*))
  (let ((separator-position (position "--" argv :test #'string=)))
    (if separator-position
        (nthcdr (1+ separator-position) argv)
        '())))

(defun executable-arguments (&optional (argv sb-ext:*posix-argv*))
  (rest argv))

(defun announce-analyzer-scaffold (&optional (stream *standard-output*))
  (format stream "~A~%" *analyzer-scaffold-message*)
  (finish-output stream)
  0)

(defun main (&optional (argv (command-line-arguments)))
  (when (= (length argv) 1)
    (clint/analyzer:analyze-file (first argv)))
  (announce-analyzer-scaffold))

(defun start-dev (&key (port *default-slynk-port*))
  (format t "Development environment loaded.~%")
  (finish-output)
  port)
