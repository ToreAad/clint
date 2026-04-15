(in-package #:clint)

(defun main (&optional (argv (command-line-arguments)))
  (%main argv :handle-internal-errors-p t))
