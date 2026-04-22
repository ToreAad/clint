(declaim (optimize (speed 1) (debug 3) (safety 3) (space 1)))

(require :asdf)
(load "clint.asd")
(asdf:load-system "clint/debug" :force t)

(defun clint-debug-entry ()
  (clint/debug:install-debug-runtime)
  (sb-ext:exit :code (clint::%main (clint::executable-arguments)
                                   :handle-internal-errors-p nil)))

(defparameter *debug-executable-name*
  #+win32 "clint-debug.exe"
  #-win32 "clint-debug")

(sb-ext:save-lisp-and-die
 *debug-executable-name*
 :toplevel #'clint-debug-entry
 :save-runtime-options t
 :executable t)
