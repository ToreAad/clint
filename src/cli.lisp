(in-package #:clint)

(defparameter *default-slynk-port* 4005)

(defun command-line-arguments (&optional (argv sb-ext:*posix-argv*))
  (let ((separator-position (position "--" argv :test #'string=)))
    (cond (separator-position
           (nthcdr (1+ separator-position) argv))
          ((eq argv sb-ext:*posix-argv*)
           (uiop:command-line-arguments))
          (t
           '()))))

(defun executable-arguments (&optional (argv sb-ext:*posix-argv*))
  (rest argv))

(defun analyze-input-file (path settings)
  (clint/analyzer:analyze-file
   path
   :definition-length-warning-threshold
   (cli-settings-definition-length-warning-threshold settings)
   :definition-length-error-threshold
   (cli-settings-definition-length-error-threshold settings)
   :nesting-depth-warning-threshold
   (cli-settings-nesting-depth-warning-threshold settings)
   :nesting-depth-error-threshold
   (cli-settings-nesting-depth-error-threshold settings)
   :max-branch-lines
   (cli-settings-max-branch-lines settings)
   :max-branch-forms
   (cli-settings-max-branch-forms settings)
   :max-inline-call-depth
   (cli-settings-max-inline-call-depth settings)))

(defun collect-diagnostics-for-paths (paths settings)
  (let ((diagnostics '()))
    (dolist (path paths)
      (let* ((result (analyze-input-file path settings))
             (filtered-diagnostics
               (filter-enabled-diagnostics
                (clint/analyzer:analysis-result-diagnostics result)
                settings)))
        (setf diagnostics
              (nconc diagnostics filtered-diagnostics))))
    (clint/analyzer::sort-diagnostics diagnostics)))

(defun emit-diagnostics (diagnostics settings)
  (cond ((string= (cli-settings-output-format settings) "json")
         (render-json-diagnostics diagnostics))
        ((string= (cli-settings-output-format settings) "text")
         (when diagnostics
           (render-text-diagnostics diagnostics)))
        (t
         (usage-error "invalid format ~S"
                      (cli-settings-output-format settings)))))

(defun diagnostics-exit-code (diagnostics settings)
  (if (some (lambda (diagnostic)
              (diagnostic-fails-threshold-p diagnostic
                                           (cli-settings-fail-on settings)))
            diagnostics)
      1
      0))

(defun report-usage-error (condition &optional (stream *error-output*))
  (format stream "~A~%" (cli-usage-error-message condition))
  (finish-output stream)
  2)

(defun report-internal-error (condition &optional (stream *error-output*))
  (format stream "Unhandled error: ~A~%" condition)
  (finish-output stream)
  2)

(defun %main (argv &key (handle-internal-errors-p t))
  (flet ((run-cli ()
           (let* ((cli-arguments (parse-cli-arguments argv))
                  (settings (resolve-cli-settings cli-arguments))
                  (paths (validated-input-paths cli-arguments))
                  (diagnostics (collect-diagnostics-for-paths paths settings)))
             (emit-diagnostics diagnostics settings)
             (diagnostics-exit-code diagnostics settings))))
    (handler-case
        (run-cli)
      (cli-usage-error (condition)
        (report-usage-error condition))
      (serious-condition (condition)
        (if handle-internal-errors-p
            (report-internal-error condition)
            (error condition))))))

(defun start-dev (&key (port *default-slynk-port*))
  (format t "Development environment loaded.~%")
  (finish-output)
  port)
