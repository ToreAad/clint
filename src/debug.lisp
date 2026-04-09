(in-package #:clint/debug)

(defparameter *default-slynk-port* 4005)
(defparameter *default-slynk-interface* "localhost")
(defvar *slynk-server-port* nil)

(defun announce-slynk-server (interface port)
  (format *error-output*
          "~&Slynk listening on ~A:~A~%Attach with M-x sly-connect while the failing thread remains stopped in the debugger.~%"
          interface
          port)
  (finish-output *error-output*)
  port)

(defun ensure-slynk-server (&key (port *default-slynk-port*)
                                 (interface *default-slynk-interface*))
  (or *slynk-server-port*
      (setf *slynk-server-port*
            (slynk:create-server
             :port port
             :interface interface
             :dont-close t)))
  (announce-slynk-server interface *slynk-server-port*))

(defun maybe-start-slynk-for-debugger (&key (port *default-slynk-port*)
                                            (interface *default-slynk-interface*))
  (handler-case
      (ensure-slynk-server :port port :interface interface)
    (error (condition)
      (format *error-output* "~&Failed to start Slynk automatically: ~A~%" condition)
      (finish-output *error-output*)
      nil)))

(defun install-debug-runtime (&key (port *default-slynk-port*)
                                   (interface *default-slynk-interface*))
  (sb-ext:enable-debugger)
  (setf slynk:*global-debugger* t)
  (slynk-backend:install-debugger-globally #'slynk:slynk-debugger-hook)
  (setf sb-ext:*invoke-debugger-hook*
        (lambda (condition previous-hook)
          (declare (ignore condition previous-hook))
          (maybe-start-slynk-for-debugger :port port :interface interface)
          nil))
  port)

(defun start-dev-server (&key (port *default-slynk-port*)
                              (interface *default-slynk-interface*))
  (install-debug-runtime :port port :interface interface)
  (ensure-slynk-server :port port :interface interface))
