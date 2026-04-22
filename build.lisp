(declaim (optimize (speed 3) (debug 1) (safety 1) (space 1)))

(require :asdf)
(load "clint.asd")
(asdf:load-system "clint" :force t)

(defun report-unhandled-condition (condition)
  (format *error-output* "~&Unhandled error: ~A~%" condition)
  (finish-output *error-output*))

(defun clint-release-entry ()
  (sb-ext:disable-debugger)
  (handler-case
      (sb-ext:exit :code (clint:main (clint::executable-arguments)))
    (serious-condition (condition)
      (report-unhandled-condition condition)
      (sb-ext:exit :code 2))))

(defparameter *release-executable-name*
  #+win32 "clint.exe"
  #-win32 "clint")

(sb-ext:save-lisp-and-die
 *release-executable-name*
 :toplevel #'clint-release-entry
 :save-runtime-options t
 :executable t)
