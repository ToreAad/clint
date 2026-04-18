(in-package #:clint)

(define-condition cli-usage-error (error)
  ((message :initarg :message :reader cli-usage-error-message)))

(defmethod print-object ((condition cli-usage-error) stream)
  (print-unreadable-object (condition stream :type t :identity nil)
    (write-string (cli-usage-error-message condition) stream)))

(defstruct cli-settings
  (profile "default")
  (output-format "text")
  (fail-on "warning")
  (definition-length-enabled t)
  (definition-length-warning-threshold
   clint/analyzer::+default-definition-length-warning-threshold+)
  (definition-length-error-threshold
   clint/analyzer::+default-definition-length-error-threshold+)
  (nesting-depth-enabled t)
  (nesting-depth-warning-threshold
   clint/analyzer::+default-nesting-depth-warning-threshold+)
  (nesting-depth-error-threshold
   clint/analyzer::+default-nesting-depth-error-threshold+)
  (dense-branch-enabled t)
  (max-branch-lines clint/analyzer::+default-max-branch-lines+)
  (max-branch-forms clint/analyzer::+default-max-branch-forms+)
  (inline-call-chain-enabled t)
  (max-inline-call-depth clint/analyzer::+default-max-inline-call-depth+))

(defstruct cli-arguments
  help-requested-p
  quickstart-requested-p
  input-paths
  explicit-config-path
  enable-disable-operations
  profile
  output-format
  fail-on
  definition-length-warning-threshold
  nesting-depth-warning-threshold
  max-branch-lines
  max-branch-forms
  max-inline-call-depth)

(defparameter +known-rule-ids+
  '("definition-length"
    "nesting-depth"
    "dense-branch"
    "inline-call-chain"))

(defparameter +help-flags+ '("--help" "-h"))
(defparameter +quickstart-command+ "quickstart")
(defparameter +known-output-formats+ '("text" "grouped-text" "json"))
(defparameter +known-fail-on-levels+ '("note" "warning" "error" "none"))
(defparameter +known-profile-names+ clint/analyzer::+known-profile-names+)
(defparameter *project-config-file-name* ".clint.json")
(defparameter *user-config-appdata-override* nil)
(defparameter *config-current-directory-override* nil)

(defun usage-error (format-control &rest format-arguments)
  (error 'cli-usage-error
         :message (apply #'format nil format-control format-arguments)))

(defun stringify-argument (argument)
  (etypecase argument
    (string argument)
    (pathname (namestring argument))))

(defun normalize-rule-id (rule-id)
  (string-downcase (stringify-argument rule-id)))

(defun ensure-known-rule-id (rule-id &key (toggle-context-p nil))
  (let ((normalized-rule-id (normalize-rule-id rule-id)))
    (unless (member normalized-rule-id +known-rule-ids+ :test #'string=)
      (usage-error (if toggle-context-p
                       "unknown or unsupported rule id for CLI toggle: ~A"
                       "unknown rule id: ~A")
                   rule-id))
    normalized-rule-id))

(defun ensure-member-value (value allowed-values description)
  (unless (member value allowed-values :test #'string=)
    (usage-error "invalid ~A ~S; expected one of ~{~A~^, ~}"
                 description
                 value
                 allowed-values))
  value)

(defun ensure-known-profile-name (profile-name &key (description "profile"))
  (ensure-member-value (string-downcase (stringify-argument profile-name))
                       +known-profile-names+
                       description))

(defun parse-non-negative-integer (token description)
  (let* ((text (stringify-argument token))
         (value (handler-case
                    (parse-integer text :junk-allowed nil)
                  (error ()
                    (usage-error "invalid integer for ~A: ~A"
                                 description
                                 text)))))
    (when (< value 0)
      (usage-error "invalid integer for ~A: ~A" description text))
    value))

(defun current-config-directory ()
  (uiop:ensure-directory-pathname
   (or *config-current-directory-override*
       *default-pathname-defaults*)))

(defun project-config-path ()
  (merge-pathnames *project-config-file-name*
                   (current-config-directory)))

(defun user-config-path ()
  (let ((appdata (or *user-config-appdata-override*
                     (uiop:getenv "APPDATA"))))
    (when (and appdata
               (> (length appdata) 0))
      (merge-pathnames #p"clint/config.json"
                       (uiop:ensure-directory-pathname appdata)))))

(defun apply-cli-settings-profile (settings profile-name)
  (let* ((normalized-profile
           (ensure-known-profile-name profile-name))
         (profile-settings
           (clint/analyzer::profile-settings-plist normalized-profile)))
    (setf (cli-settings-profile settings) normalized-profile
          (cli-settings-definition-length-enabled settings)
          (getf profile-settings :definition-length-enabled)
          (cli-settings-definition-length-warning-threshold settings)
          (getf profile-settings :definition-length-warning-threshold)
          (cli-settings-definition-length-error-threshold settings)
          (getf profile-settings :definition-length-error-threshold)
          (cli-settings-nesting-depth-enabled settings)
          (getf profile-settings :nesting-depth-enabled)
          (cli-settings-nesting-depth-warning-threshold settings)
          (getf profile-settings :nesting-depth-warning-threshold)
          (cli-settings-nesting-depth-error-threshold settings)
          (getf profile-settings :nesting-depth-error-threshold)
          (cli-settings-dense-branch-enabled settings)
          (getf profile-settings :dense-branch-enabled)
          (cli-settings-max-branch-lines settings)
          (getf profile-settings :max-branch-lines)
          (cli-settings-max-branch-forms settings)
          (getf profile-settings :max-branch-forms)
          (cli-settings-inline-call-chain-enabled settings)
          (getf profile-settings :inline-call-chain-enabled)
          (cli-settings-max-inline-call-depth settings)
          (getf profile-settings :max-inline-call-depth)))
  settings)

(defun cli-settings-rule-enabled-p (settings rule-id)
  (cond ((string= rule-id clint/analyzer::+definition-length-rule-id+)
         (cli-settings-definition-length-enabled settings))
        ((string= rule-id clint/analyzer::+nesting-depth-rule-id+)
         (cli-settings-nesting-depth-enabled settings))
        ((string= rule-id clint/analyzer::+dense-branch-rule-id+)
         (cli-settings-dense-branch-enabled settings))
        ((string= rule-id clint/analyzer::+inline-call-chain-rule-id+)
         (cli-settings-inline-call-chain-enabled settings))
        ((string= rule-id "parse-error")
         t)
        ((string= rule-id "reader-error")
         t)
        ((string= rule-id "analyzer-runtime-error")
         t)
        (t
         nil)))

(defun set-cli-settings-rule-enabled (settings rule-id enabledp)
  (cond ((string= rule-id clint/analyzer::+definition-length-rule-id+)
         (setf (cli-settings-definition-length-enabled settings) enabledp))
        ((string= rule-id clint/analyzer::+nesting-depth-rule-id+)
         (setf (cli-settings-nesting-depth-enabled settings) enabledp))
        ((string= rule-id clint/analyzer::+dense-branch-rule-id+)
         (setf (cli-settings-dense-branch-enabled settings) enabledp))
        ((string= rule-id clint/analyzer::+inline-call-chain-rule-id+)
         (setf (cli-settings-inline-call-chain-enabled settings) enabledp))
        (t
         (usage-error "unknown rule id: ~A" rule-id)))
  settings)

(defun parse-cli-arguments (argv)
  (let ((arguments (mapcar #'stringify-argument argv))
        (result (make-cli-arguments :help-requested-p nil
                                    :quickstart-requested-p nil
                                    :input-paths '()
                                    :enable-disable-operations '()))
        (parsing-options-p t))
    (labels ((require-argument (index option)
               (when (>= index (length arguments))
                 (usage-error "missing value for ~A" option))
               (nth index arguments)))
      (loop for index from 0 below (length arguments)
            do (let ((argument (nth index arguments)))
                 (cond
                   ((and parsing-options-p
                         (member argument +help-flags+ :test #'string=))
                    (setf (cli-arguments-help-requested-p result) t))
                   ((and parsing-options-p
                         (null (cli-arguments-input-paths result))
                         (null (cli-arguments-enable-disable-operations result))
                         (null (cli-arguments-profile result))
                         (null (cli-arguments-output-format result))
                         (null (cli-arguments-fail-on result))
                         (null (cli-arguments-explicit-config-path result))
                         (null (cli-arguments-definition-length-warning-threshold result))
                         (null (cli-arguments-nesting-depth-warning-threshold result))
                         (null (cli-arguments-max-branch-lines result))
                         (null (cli-arguments-max-branch-forms result))
                         (null (cli-arguments-max-inline-call-depth result))
                         (string= argument +quickstart-command+))
                    (setf (cli-arguments-quickstart-requested-p result) t
                          parsing-options-p nil))
                   ((and parsing-options-p (string= argument "--"))
                    (setf parsing-options-p nil))
                   ((and parsing-options-p
                         (>= (length argument) 2)
                         (string= "--" argument :end1 2 :end2 2))
                    (cond
                      ((string= argument "--format")
                       (setf (cli-arguments-output-format result)
                             (ensure-member-value
                              (string-downcase (require-argument (incf index)
                                                                 argument))
                              +known-output-formats+
                              "format")))
                      ((string= argument "--fail-on")
                       (setf (cli-arguments-fail-on result)
                             (ensure-member-value
                              (string-downcase (require-argument (incf index)
                                                                 argument))
                              +known-fail-on-levels+
                              "fail-on level")))
                      ((string= argument "--profile")
                       (setf (cli-arguments-profile result)
                             (ensure-known-profile-name
                              (require-argument (incf index) argument)
                              :description "profile")))
                      ((string= argument "--config")
                       (setf (cli-arguments-explicit-config-path result)
                             (require-argument (incf index) argument)))
                      ((string= argument "--enable")
                       (push (cons :enable
                                   (ensure-known-rule-id
                                    (require-argument (incf index) argument)
                                    :toggle-context-p t))
                             (cli-arguments-enable-disable-operations result)))
                      ((string= argument "--disable")
                       (push (cons :disable
                                   (ensure-known-rule-id
                                    (require-argument (incf index) argument)
                                    :toggle-context-p t))
                             (cli-arguments-enable-disable-operations result)))
                      ((string= argument "--max-function-lines")
                       (setf (cli-arguments-definition-length-warning-threshold result)
                             (parse-non-negative-integer
                              (require-argument (incf index) argument)
                              argument)))
                      ((string= argument "--max-nesting-depth")
                       (setf (cli-arguments-nesting-depth-warning-threshold result)
                             (parse-non-negative-integer
                              (require-argument (incf index) argument)
                              argument)))
                      ((string= argument "--max-branch-lines")
                       (setf (cli-arguments-max-branch-lines result)
                             (parse-non-negative-integer
                              (require-argument (incf index) argument)
                              argument)))
                      ((string= argument "--max-branch-forms")
                       (setf (cli-arguments-max-branch-forms result)
                             (parse-non-negative-integer
                              (require-argument (incf index) argument)
                              argument)))
                      ((string= argument "--max-inline-call-depth")
                       (setf (cli-arguments-max-inline-call-depth result)
                             (parse-non-negative-integer
                              (require-argument (incf index) argument)
                              argument)))
                      (t
                       (usage-error "unknown option: ~A" argument))))
                   (t
                    (push argument (cli-arguments-input-paths result)))))))
    (setf (cli-arguments-input-paths result)
          (nreverse (cli-arguments-input-paths result))
          (cli-arguments-enable-disable-operations result)
          (nreverse (cli-arguments-enable-disable-operations result)))
    (when (and (cli-arguments-quickstart-requested-p result)
               (cli-arguments-input-paths result))
      (usage-error "quickstart does not accept input file paths"))
    (when (and (not (cli-arguments-help-requested-p result))
               (not (cli-arguments-quickstart-requested-p result))
               (null (cli-arguments-input-paths result)))
      (usage-error "expected at least one input file path"))
    result))

(defun ensure-json-object-with-keys (value allowed-keys description)
  (unless (json-object-p value)
    (usage-error "~A must be a JSON object" description))
  (dolist (entry (json-object-entries value))
    (unless (member (car entry) allowed-keys :test #'string=)
      (usage-error "unknown key ~S in ~A" (car entry) description)))
  value)

(defun json-boolean-value (value description)
  (unless (or (eq value t) (null value))
    (usage-error "~A must be true or false" description))
  value)

(defun json-string-value (value allowed-values description)
  (unless (stringp value)
    (usage-error "~A must be a string" description))
  (ensure-member-value (string-downcase value) allowed-values description))

(defun json-integer-value (value description)
  (unless (and (integerp value)
               (>= value 0))
    (usage-error "~A must be a non-negative integer" description))
  value)

(defun merge-rule-config (settings rule-id value)
  (let ((object (ensure-json-object-with-keys
                 value
                 '("enabled"
                   "warning_threshold"
                   "error_threshold"
                   "max_lines"
                   "max_forms"
                   "max_depth")
                 (format nil "rules.~A" rule-id))))
    (multiple-value-bind (enabled enabledp)
        (json-object-value object "enabled")
      (when enabledp
        (set-cli-settings-rule-enabled settings rule-id
                                       (json-boolean-value
                                        enabled
                                        (format nil "rules.~A.enabled" rule-id)))))
    (cond
      ((string= rule-id clint/analyzer::+definition-length-rule-id+)
       (multiple-value-bind (warning-threshold presentp)
           (json-object-value object "warning_threshold")
         (when presentp
           (setf (cli-settings-definition-length-warning-threshold settings)
                 (json-integer-value
                  warning-threshold
                  "rules.definition-length.warning_threshold"))))
       (multiple-value-bind (error-threshold presentp)
           (json-object-value object "error_threshold")
         (when presentp
           (setf (cli-settings-definition-length-error-threshold settings)
                 (json-integer-value
                  error-threshold
                  "rules.definition-length.error_threshold")))))
      ((string= rule-id clint/analyzer::+nesting-depth-rule-id+)
       (multiple-value-bind (warning-threshold presentp)
           (json-object-value object "warning_threshold")
         (when presentp
           (setf (cli-settings-nesting-depth-warning-threshold settings)
                 (json-integer-value
                  warning-threshold
                  "rules.nesting-depth.warning_threshold"))))
       (multiple-value-bind (error-threshold presentp)
           (json-object-value object "error_threshold")
         (when presentp
           (setf (cli-settings-nesting-depth-error-threshold settings)
                 (json-integer-value
                  error-threshold
                  "rules.nesting-depth.error_threshold")))))
      ((string= rule-id clint/analyzer::+dense-branch-rule-id+)
       (multiple-value-bind (max-lines presentp)
           (json-object-value object "max_lines")
         (when presentp
           (setf (cli-settings-max-branch-lines settings)
                 (json-integer-value max-lines
                                     "rules.dense-branch.max_lines"))))
       (multiple-value-bind (max-forms presentp)
           (json-object-value object "max_forms")
         (when presentp
           (setf (cli-settings-max-branch-forms settings)
                 (json-integer-value max-forms
                                     "rules.dense-branch.max_forms")))))
      ((string= rule-id clint/analyzer::+inline-call-chain-rule-id+)
       (multiple-value-bind (max-depth presentp)
           (json-object-value object "max_depth")
         (when presentp
           (setf (cli-settings-max-inline-call-depth settings)
                 (json-integer-value max-depth
                                     "rules.inline-call-chain.max_depth")))))))
  settings)

(defun merge-config-object-into-settings (settings value description)
  (let ((object (ensure-json-object-with-keys value
                                              '("format" "fail_on" "profile" "rules")
                                              description)))
    (multiple-value-bind (output-format presentp)
        (json-object-value object "format")
      (when presentp
        (setf (cli-settings-output-format settings)
              (json-string-value output-format
                                 +known-output-formats+
                                 (format nil "~A.format" description)))))
    (multiple-value-bind (fail-on presentp)
        (json-object-value object "fail_on")
      (when presentp
        (setf (cli-settings-fail-on settings)
              (json-string-value fail-on
                                 +known-fail-on-levels+
                                 (format nil "~A.fail_on" description)))))
    (multiple-value-bind (profile presentp)
        (json-object-value object "profile")
      (when presentp
        (apply-cli-settings-profile settings
                                    (json-string-value
                                     profile
                                     +known-profile-names+
                                     (format nil "~A.profile" description)))))
    (multiple-value-bind (rules presentp)
        (json-object-value object "rules")
      (when presentp
        (let ((rules-object (ensure-json-object-with-keys
                             rules
                             +known-rule-ids+
                             (format nil "~A.rules" description))))
          (dolist (entry (json-object-entries rules-object))
            (merge-rule-config settings (car entry) (cdr entry))))))
    settings))

(defun load-json-config-file (path &key (missing-ok-p nil) (description "config file"))
  (let ((resolved-path (probe-file path)))
    (cond
      ((null resolved-path)
       (unless missing-ok-p
         (usage-error "unable to load ~A: file not found: ~A" description path))
       nil)
      ((uiop:directory-pathname-p resolved-path)
       (usage-error "~A must be a file, not a directory: ~A" description path))
      (t
       (let ((content (uiop:read-file-string resolved-path)))
         (handler-case
             (parse-json-string content)
           (json-parse-error (condition)
             (usage-error "malformed JSON in ~A: ~A"
                          (namestring resolved-path)
                          (json-parse-error-message condition)))))))))

(defun load-config-layer (settings path description missing-ok-p)
  (let ((json-value (load-json-config-file path
                                           :missing-ok-p missing-ok-p
                                           :description description)))
    (when json-value
      (merge-config-object-into-settings settings json-value description)))
  settings)

(defun apply-cli-overrides (settings cli-arguments)
  (when (cli-arguments-profile cli-arguments)
    (apply-cli-settings-profile settings
                                (cli-arguments-profile cli-arguments)))
  (when (cli-arguments-output-format cli-arguments)
    (setf (cli-settings-output-format settings)
          (cli-arguments-output-format cli-arguments)))
  (when (cli-arguments-fail-on cli-arguments)
    (setf (cli-settings-fail-on settings)
          (cli-arguments-fail-on cli-arguments)))
  (when (cli-arguments-definition-length-warning-threshold cli-arguments)
    (setf (cli-settings-definition-length-warning-threshold settings)
          (cli-arguments-definition-length-warning-threshold cli-arguments)))
  (when (cli-arguments-nesting-depth-warning-threshold cli-arguments)
    (setf (cli-settings-nesting-depth-warning-threshold settings)
          (cli-arguments-nesting-depth-warning-threshold cli-arguments)))
  (when (cli-arguments-max-branch-lines cli-arguments)
    (setf (cli-settings-max-branch-lines settings)
          (cli-arguments-max-branch-lines cli-arguments)))
  (when (cli-arguments-max-branch-forms cli-arguments)
    (setf (cli-settings-max-branch-forms settings)
          (cli-arguments-max-branch-forms cli-arguments)))
  (when (cli-arguments-max-inline-call-depth cli-arguments)
    (setf (cli-settings-max-inline-call-depth settings)
          (cli-arguments-max-inline-call-depth cli-arguments)))
  (dolist (operation (cli-arguments-enable-disable-operations cli-arguments))
    (set-cli-settings-rule-enabled settings
                                   (cdr operation)
                                   (eq (car operation) :enable)))
  settings)

(defun resolve-cli-settings (cli-arguments)
  (let ((settings (make-cli-settings)))
    (apply-cli-settings-profile settings "default")
    (let ((user-config (user-config-path))
          (project-config (project-config-path))
          (explicit-config (cli-arguments-explicit-config-path cli-arguments)))
      (when user-config
        (load-config-layer settings user-config "user config" t))
      (load-config-layer settings project-config "project config" t)
      (when explicit-config
        (load-config-layer settings explicit-config "explicit config" nil)))
    (apply-cli-overrides settings cli-arguments)))

(defun validate-input-path (path)
  (let* ((raw-path (stringify-argument path))
         (resolved-path (probe-file raw-path)))
    (cond
      ((null resolved-path)
       (usage-error "input file not found: ~A" raw-path))
      ((uiop:directory-pathname-p resolved-path)
       (usage-error "input path must be a file, not a directory: ~A" raw-path))
      (t
       (namestring resolved-path)))))

(defun validated-input-paths (cli-arguments)
  (mapcar #'validate-input-path
          (cli-arguments-input-paths cli-arguments)))
