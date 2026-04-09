(in-package #:clint)

(defparameter *default-greeting* "Hello from clint!")
(defparameter *default-slynk-port* 4005)

(defun command-line-arguments (&optional (argv sb-ext:*posix-argv*))
  (let ((separator-position (position "--" argv :test #'string=)))
    (if separator-position
        (nthcdr (1+ separator-position) argv)
        '())))

(defun executable-arguments (&optional (argv sb-ext:*posix-argv*))
  (rest argv))

(defun greeting-message (&optional (greeting *default-greeting*))
  greeting)

(defun main (&optional (argv (command-line-arguments)))
  (declare (ignore argv))
  (format t "~A~%" (greeting-message))
  (finish-output)
  0)

(defun start-dev (&key (port *default-slynk-port*))
  (format t "Development environment loaded.~%")
  (finish-output)
  port)
