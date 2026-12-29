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
   clint/analyzer:+default-definition-length-warning-threshold+)
  (definition-length-error-threshold
   clint/analyzer:+default-definition-length-error-threshold+)
  (nesting-depth-enabled t)
  (nesting-depth-warning-threshold
   clint/analyzer:+default-nesting-depth-warning-threshold+)
  (nesting-depth-error-threshold
   clint/analyzer:+default-nesting-depth-error-threshold+)
  (dense-branch-enabled t)
  (max-branch-lines clint/analyzer:+default-max-branch-lines+)
  (max-branch-forms clint/analyzer:+default-max-branch-forms+)
  (inline-call-chain-enabled t)
  (max-inline-call-depth clint/analyzer:+default-max-inline-call-depth+)
  (duplicate-definition-enabled t)
  (definers '())
  ;; (name spec) for the operators under "indentation"; see
  ;; clint/formatter:parse-operator-spec.
  (operator-specs '())
  (overrides '()))

(defstruct cli-arguments
  help-requested-p
  quickstart-requested-p
  format-requested-p
  format-check-p
  input-paths
  include-globs
  exclude-globs
  git-tracked-p
  summary-requested-p
  (summary-view "all")
  summary-top
  baseline-path
  write-baseline-path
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
    "inline-call-chain"
    "duplicate-definition"))

(defparameter +help-flags+ '("--help" "-h"))
(defparameter +summary-views+ '("all" "definition" "file" "rule")
  "Values of --summary-by: which bucket lists a summary shows.")
(defparameter +quickstart-command+ "quickstart")
(defparameter +format-command+ "format")
(defparameter +known-output-formats+ '("text" "grouped-text" "json"))
(defparameter +known-fail-on-levels+ '("note" "warning" "error" "none"))
(defparameter +known-profile-names+ clint/analyzer:+known-profile-names+)
(defparameter +discoverable-source-types+ '("lisp" "asd" "coal"))
(defparameter +built-in-ignored-directory-names+
  '(".git" ".qlot" ".ergo" ".serena" "vendor" "node_modules"))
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

(defun nearest-project-config-path ()
  "The project config of the current directory or of the nearest directory
above it, or NIL. An editor runs the formatter in the directory of the file."
  (loop for directory = (uiop:ensure-absolute-pathname
                         (current-config-directory) #'uiop:getcwd)
          then parent
        for parent = (uiop:pathname-parent-directory-pathname directory)
        for path = (merge-pathnames *project-config-file-name* directory)
        when (probe-file path)
          return path
        until (equal directory parent)))

(defun user-config-directory ()
  "Where the user's clint/config.json lives: %APPDATA% where it is set
(Windows), otherwise the XDG config directory ($XDG_CONFIG_HOME, or
~/.config)."
  (let ((appdata (or *user-config-appdata-override*
                     (uiop:getenv "APPDATA"))))
    (if (and appdata
             (> (length appdata) 0))
        (uiop:ensure-directory-pathname appdata)
        (uiop:xdg-config-home))))

(defun user-config-path ()
  (let ((directory (user-config-directory)))
    (when directory
      (merge-pathnames #p"clint/config.json" directory))))

(defun apply-cli-settings-profile (settings profile-name)
  (let* ((normalized-profile
           (ensure-known-profile-name profile-name))
         (profile-settings
           (clint/analyzer:profile-settings-plist normalized-profile)))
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
  (cond ((string= rule-id clint/analyzer:+definition-length-rule-id+)
         (cli-settings-definition-length-enabled settings))
        ((string= rule-id clint/analyzer:+nesting-depth-rule-id+)
         (cli-settings-nesting-depth-enabled settings))
        ((string= rule-id clint/analyzer:+dense-branch-rule-id+)
         (cli-settings-dense-branch-enabled settings))
        ((string= rule-id clint/analyzer:+inline-call-chain-rule-id+)
         (cli-settings-inline-call-chain-enabled settings))
        ((string= rule-id "duplicate-definition")
         (cli-settings-duplicate-definition-enabled settings))
        ((string= rule-id "parse-error")
         t)
        ((string= rule-id "reader-error")
         t)
        ((string= rule-id "analyzer-runtime-error")
         t)
        (t
         nil)))

(defun set-cli-settings-rule-enabled (settings rule-id enabledp)
  (cond ((string= rule-id clint/analyzer:+definition-length-rule-id+)
         (setf (cli-settings-definition-length-enabled settings) enabledp))
        ((string= rule-id clint/analyzer:+nesting-depth-rule-id+)
         (setf (cli-settings-nesting-depth-enabled settings) enabledp))
        ((string= rule-id clint/analyzer:+dense-branch-rule-id+)
         (setf (cli-settings-dense-branch-enabled settings) enabledp))
        ((string= rule-id clint/analyzer:+inline-call-chain-rule-id+)
         (setf (cli-settings-inline-call-chain-enabled settings) enabledp))
        ((string= rule-id "duplicate-definition")
         (setf (cli-settings-duplicate-definition-enabled settings) enabledp))
        (t
         (usage-error "unknown rule id: ~A" rule-id)))
  settings)

(defun make-empty-cli-arguments ()
  (make-cli-arguments :help-requested-p nil
                      :quickstart-requested-p nil
                      :input-paths '()
                      :include-globs '()
                      :exclude-globs '()
                      :git-tracked-p nil
                      :summary-requested-p nil
                      :enable-disable-operations '()))

(defun cli-arguments-quickstart-compatible-p (result)
  (and (null (cli-arguments-input-paths result))
       (not (cli-arguments-format-requested-p result))
       (not (cli-arguments-format-check-p result))
       (null (cli-arguments-enable-disable-operations result))
       (null (cli-arguments-profile result))
       (null (cli-arguments-output-format result))
       (null (cli-arguments-fail-on result))
       (null (cli-arguments-explicit-config-path result))
       (null (cli-arguments-include-globs result))
       (null (cli-arguments-exclude-globs result))
       (not (cli-arguments-git-tracked-p result))
       (not (cli-arguments-summary-requested-p result))
       (null (cli-arguments-summary-top result))
       (null (cli-arguments-baseline-path result))
       (null (cli-arguments-write-baseline-path result))
       (string= (cli-arguments-summary-view result) "all")
       (null (cli-arguments-definition-length-warning-threshold result))
       (null (cli-arguments-nesting-depth-warning-threshold result))
       (null (cli-arguments-max-branch-lines result))
       (null (cli-arguments-max-branch-forms result))
       (null (cli-arguments-max-inline-call-depth result))))

(defun require-cli-option-argument (arguments index option)
  (when (>= index (length arguments))
    (usage-error "missing value for ~A" option))
  (nth index arguments))

(defun parse-cli-valued-scalar-option (result arguments value-index option)
  (cond
    ((string= option "--format")
     (setf (cli-arguments-output-format result)
           (ensure-member-value
            (string-downcase
             (require-cli-option-argument arguments value-index option))
            +known-output-formats+
            "format"))
     value-index)
    ((string= option "--fail-on")
     (setf (cli-arguments-fail-on result)
           (ensure-member-value
            (string-downcase
             (require-cli-option-argument arguments value-index option))
            +known-fail-on-levels+
            "fail-on level"))
     value-index)
    ((string= option "--profile")
     (setf (cli-arguments-profile result)
           (ensure-known-profile-name
            (require-cli-option-argument arguments value-index option)
            :description "profile"))
     value-index)
    ((string= option "--config")
     (setf (cli-arguments-explicit-config-path result)
           (require-cli-option-argument arguments value-index option))
     value-index)
    ((string= option "--include")
     (push (require-cli-option-argument arguments value-index option)
           (cli-arguments-include-globs result))
     value-index)
    ((string= option "--exclude")
     (push (require-cli-option-argument arguments value-index option)
           (cli-arguments-exclude-globs result))
     value-index)
    (t
     nil)))

(defun parse-cli-run-option (result arguments value-index option)
  "Options that shape the run's output: summary views and baselines."
  (cond
    ((string= option "--summary-by")
     (setf (cli-arguments-summary-view result)
           (ensure-member-value
            (string-downcase
             (require-cli-option-argument arguments value-index option))
            +summary-views+
            "summary view"))
     value-index)
    ((string= option "--baseline")
     (setf (cli-arguments-baseline-path result)
           (require-cli-option-argument arguments value-index option))
     value-index)
    ((string= option "--write-baseline")
     (setf (cli-arguments-write-baseline-path result)
           (require-cli-option-argument arguments value-index option))
     value-index)
    ((string= option "--top")
     (setf (cli-arguments-summary-top result)
           (parse-non-negative-integer
            (require-cli-option-argument arguments value-index option)
            option))
     value-index)
    (t
     nil)))

(defun parse-cli-flag-option (result index option)
  (cond
    ((string= option "--git-tracked")
     (setf (cli-arguments-git-tracked-p result) t)
     index)
    ((string= option "--summary")
     (setf (cli-arguments-summary-requested-p result) t)
     index)
    ((string= option "--check")
     (setf (cli-arguments-format-check-p result) t)
     index)
    (t
     nil)))

(defun parse-cli-scalar-option (result arguments index option)
  (let ((value-index (1+ index)))
    (or (parse-cli-valued-scalar-option result arguments value-index option)
        (parse-cli-run-option result arguments value-index option)
        (parse-cli-flag-option result index option))))

(defun parse-cli-toggle-option (result arguments index option)
  (let ((value-index (1+ index)))
    (flet ((push-toggle (state)
             (push (cons state
                         (ensure-known-rule-id
                          (require-cli-option-argument arguments value-index option)
                          :toggle-context-p t))
                   (cli-arguments-enable-disable-operations result))
             value-index))
      (cond
        ((string= option "--enable")
         (push-toggle :enable))
        ((string= option "--disable")
         (push-toggle :disable))
        (t
         nil)))))

(defun parse-cli-threshold-option (result arguments index option)
  (let ((value-index (1+ index))
        (value (parse-non-negative-integer
                (require-cli-option-argument arguments (1+ index) option)
                option)))
    (cond
      ((string= option "--max-function-lines")
       (setf (cli-arguments-definition-length-warning-threshold result) value)
       value-index)
      ((string= option "--max-nesting-depth")
       (setf (cli-arguments-nesting-depth-warning-threshold result) value)
       value-index)
      ((string= option "--max-branch-lines")
       (setf (cli-arguments-max-branch-lines result) value)
       value-index)
      ((string= option "--max-branch-forms")
       (setf (cli-arguments-max-branch-forms result) value)
       value-index)
      ((string= option "--max-inline-call-depth")
       (setf (cli-arguments-max-inline-call-depth result) value)
       value-index)
      (t
       nil))))

(defun parse-cli-long-option (result arguments index option)
  (or (parse-cli-scalar-option result arguments index option)
      (parse-cli-toggle-option result arguments index option)
      (parse-cli-threshold-option result arguments index option)
      (usage-error "unknown option: ~A" option)))

(defun finalize-cli-arguments (result)
  (setf (cli-arguments-input-paths result)
        (nreverse (cli-arguments-input-paths result))
        (cli-arguments-include-globs result)
        (nreverse (cli-arguments-include-globs result))
        (cli-arguments-exclude-globs result)
        (nreverse (cli-arguments-exclude-globs result))
        (cli-arguments-enable-disable-operations result)
        (nreverse (cli-arguments-enable-disable-operations result)))
  result)

(defun parse-next-cli-argument (result arguments index parsing-options-p)
  (let ((argument (nth index arguments)))
    (cond
      ((and parsing-options-p
            (member argument +help-flags+ :test #'string=))
       (setf (cli-arguments-help-requested-p result) t)
       (values index parsing-options-p))
      ((and parsing-options-p
            (cli-arguments-quickstart-compatible-p result)
            (string= argument +quickstart-command+))
       (setf (cli-arguments-quickstart-requested-p result) t)
       (values index nil))
      ((and parsing-options-p
            (not (cli-arguments-format-requested-p result))
            (null (cli-arguments-input-paths result))
            (string= argument +format-command+))
       ;; A command only as the first word: ./format is always a path.
       (setf (cli-arguments-format-requested-p result) t)
       (values index parsing-options-p))
      ((and parsing-options-p (string= argument "--"))
       (values index nil))
      ((and parsing-options-p
            (>= (length argument) 2)
            (string= "--" argument :end1 2 :end2 2))
       (values (parse-cli-long-option result arguments index argument)
               parsing-options-p))
      (t
       (push argument (cli-arguments-input-paths result))
       (values index parsing-options-p)))))

(defun cli-arguments-lint-only-options-p (result)
  "True if RESULT has an option that shapes lint findings or their report."
  (or (cli-arguments-summary-requested-p result)
      (cli-arguments-summary-top result)
      (string/= (cli-arguments-summary-view result) "all")
      (cli-arguments-baseline-path result)
      (cli-arguments-write-baseline-path result)
      (cli-arguments-output-format result)
      (cli-arguments-fail-on result)
      (cli-arguments-profile result)
      (cli-arguments-enable-disable-operations result)
      (cli-arguments-definition-length-warning-threshold result)
      (cli-arguments-nesting-depth-warning-threshold result)
      (cli-arguments-max-branch-lines result)
      (cli-arguments-max-branch-forms result)
      (cli-arguments-max-inline-call-depth result)))

(defun validate-format-arguments (result)
  (when (and (cli-arguments-format-check-p result)
             (not (cli-arguments-format-requested-p result)))
    (usage-error "--check only applies to the format command"))
  (when (and (cli-arguments-format-requested-p result)
             (cli-arguments-lint-only-options-p result))
    (usage-error "format takes paths, --check, --include, --exclude, --git-tracked and --config only")))

(defun validate-cli-arguments (result)
  (validate-format-arguments result)
  (when (and (or (cli-arguments-summary-top result)
                 (string/= (cli-arguments-summary-view result) "all"))
             (not (cli-arguments-summary-requested-p result)))
    (usage-error "--summary-by and --top only apply with --summary"))
  (when (and (cli-arguments-baseline-path result)
             (cli-arguments-write-baseline-path result))
    (usage-error "use either --baseline or --write-baseline, not both"))
  (when (and (cli-arguments-quickstart-requested-p result)
             (cli-arguments-input-paths result))
    (usage-error "quickstart does not accept input paths"))
  (when (and (not (cli-arguments-help-requested-p result))
             (not (cli-arguments-quickstart-requested-p result))
             (null (cli-arguments-input-paths result))
             (not (cli-arguments-git-tracked-p result)))
    (usage-error "expected at least one input path or --git-tracked"))
  result)

(defun parse-cli-arguments (argv)
  (let ((arguments (mapcar #'stringify-argument argv))
        (result (make-empty-cli-arguments))
        (parsing-options-p t))
    (loop for index from 0 below (length arguments)
          do (multiple-value-setq (index parsing-options-p)
               (parse-next-cli-argument result
                                        arguments
                                        index
                                        parsing-options-p)))
    (finalize-cli-arguments result)
    (validate-cli-arguments result)))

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

(defun maybe-merge-rule-enabled-flag (settings rule-id object)
  (multiple-value-bind (enabled enabledp)
      (json-object-value object "enabled")
    (when enabledp
      (set-cli-settings-rule-enabled settings rule-id
                                     (json-boolean-value
                                      enabled
                                      (format nil "rules.~A.enabled" rule-id))))))

(defun merge-definition-length-rule-config (settings object)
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

(defun merge-nesting-depth-rule-config (settings object)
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

(defun merge-dense-branch-rule-config (settings object)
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

(defun merge-inline-call-chain-rule-config (settings object)
  (multiple-value-bind (max-depth presentp)
      (json-object-value object "max_depth")
    (when presentp
      (setf (cli-settings-max-inline-call-depth settings)
            (json-integer-value max-depth
                                "rules.inline-call-chain.max_depth")))))

(defun merge-rule-config (settings rule-id value)
  (let ((object (ensure-json-object-with-keys
                 value
                 '("enabled"
                   "warning_threshold"
                   "error_threshold"
                   "max_lines"
                   "max_forms"
                   "max_depth"
                   "definers")
                 (format nil "rules.~A" rule-id))))
    (maybe-merge-rule-enabled-flag settings rule-id object)
    (cond
      ((string= rule-id clint/analyzer:+definition-length-rule-id+)
       (merge-definition-length-rule-config settings object))
      ((string= rule-id clint/analyzer:+nesting-depth-rule-id+)
       (merge-nesting-depth-rule-config settings object))
      ((string= rule-id clint/analyzer:+dense-branch-rule-id+)
       (merge-dense-branch-rule-config settings object))
      ((string= rule-id clint/analyzer:+inline-call-chain-rule-id+)
       (merge-inline-call-chain-rule-config settings object))
      ((string= rule-id "duplicate-definition")
       (merge-duplicate-definition-rule-config settings object))))
  settings)

(defun merge-duplicate-definition-rule-config (settings object)
  (multiple-value-bind (definers presentp)
      (json-object-value object "definers")
    (when presentp
      (setf (cli-settings-definers settings)
            (parse-definers-config
             definers
             "rules.duplicate-definition.definers")))))

(defun maybe-merge-config-format (settings object description)
  (multiple-value-bind (output-format presentp)
      (json-object-value object "format")
    (when presentp
      (setf (cli-settings-output-format settings)
            (json-string-value output-format
                               +known-output-formats+
                               (format nil "~A.format" description))))))

(defun maybe-merge-config-fail-on (settings object description)
  (multiple-value-bind (fail-on presentp)
      (json-object-value object "fail_on")
    (when presentp
      (setf (cli-settings-fail-on settings)
            (json-string-value fail-on
                               +known-fail-on-levels+
                               (format nil "~A.fail_on" description))))))

(defun maybe-merge-config-profile (settings object description)
  (multiple-value-bind (profile presentp)
      (json-object-value object "profile")
    (when presentp
      (apply-cli-settings-profile settings
                                  (json-string-value
                                   profile
                                   +known-profile-names+
                                   (format nil "~A.profile" description))))))

(defun maybe-merge-config-rules (settings object description)
  (multiple-value-bind (rules presentp)
      (json-object-value object "rules")
    (when presentp
      (let ((rules-object (ensure-json-object-with-keys
                           rules
                           +known-rule-ids+
                           (format nil "~A.rules" description))))
        (mapc (lambda (entry)
                (merge-rule-config settings (car entry) (cdr entry)))
              (json-object-entries rules-object))))))

(defun parse-indentation-entry (entry description)
  "(name spec) for ENTRY, an operator name and its value under
\"indentation\"."
  (handler-case
      (list (string-downcase (car entry))
            (clint/formatter:parse-operator-spec (cdr entry)))
    (clint/formatter:spec-error (condition)
      (usage-error "~A.indentation.~A: ~A" description (car entry)
                   (clint/formatter:spec-error-message condition)))))

(defun maybe-merge-config-indentation (settings object description)
  "\"indentation\": {\"my-macro\": 1, \"my-defun\": \"defun\"}. Entries of a later
config file come first, so they win."
  (multiple-value-bind (indentation presentp)
      (json-object-value object "indentation")
    (when presentp
      (unless (json-object-p indentation)
        (usage-error "~A.indentation must be a JSON object" description))
      (setf (cli-settings-operator-specs settings)
            (append (mapcar (lambda (entry)
                              (parse-indentation-entry entry description))
                            (json-object-entries indentation))
                    (cli-settings-operator-specs settings))))))

(defun merge-config-object-into-settings (settings value description
                                          &optional base-directory)
  "Merge config file VALUE into SETTINGS. Path-scoped \"overrides\" are kept
in SETTINGS, with BASE-DIRECTORY (the config file's directory) for their
globs; see src/cli-scopes.lisp."
  (let ((object (ensure-json-object-with-keys value
                                              '("format" "fail_on" "profile"
                                                "rules" "overrides"
                                                "indentation")
                                              description)))
    (maybe-merge-config-format settings object description)
    (maybe-merge-config-fail-on settings object description)
    (maybe-merge-config-profile settings object description)
    (maybe-merge-config-rules settings object description)
    (maybe-merge-config-indentation settings object description)
    (maybe-merge-config-overrides settings object description base-directory)
    settings))

(defun parse-json-config-content (content resolved-path description)
  (declare (ignore description))
  (handler-case
      (parse-json-string content)
    (json-parse-error (condition)
      (usage-error "malformed JSON in ~A: ~A"
                   (namestring resolved-path)
                   (json-parse-error-message condition)))))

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
       (parse-json-config-content (uiop:read-file-string resolved-path)
                                  resolved-path
                                  description)))))

(defun load-config-layer (settings path description missing-ok-p)
  (let ((json-value (load-json-config-file path
                                           :missing-ok-p missing-ok-p
                                           :description description)))
    (when json-value
      (merge-config-object-into-settings
       settings json-value description
       (uiop:pathname-directory-pathname (truename path)))))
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
  "The settings for the run as a whole: every config layer, then CLI flags.
Files matched by path-scoped overrides get their own settings from
SETTINGS-FOR-PATH."
  (apply-cli-overrides (copy-cli-settings (resolve-config-settings cli-arguments))
                       cli-arguments))

(defun resolve-config-settings (cli-arguments
                                &key (project-config (project-config-path)))
  "Built-in defaults merged with the user, project and explicit config files,
before CLI flags. PROJECT-CONFIG may be NIL."
  (let ((settings (make-cli-settings)))
    (apply-cli-settings-profile settings "default")
    (let ((user-config (user-config-path))
          (explicit-config (cli-arguments-explicit-config-path cli-arguments)))
      (when user-config
        (load-config-layer settings user-config "user config" t))
      (when project-config
        (load-config-layer settings project-config "project config" t))
      (when explicit-config
        (load-config-layer settings explicit-config "explicit config" nil)))
    settings))

(defun ensure-cli-arguments-compatible-with-settings (cli-arguments settings)
  (when (and (cli-arguments-summary-requested-p cli-arguments)
             (string= (cli-settings-output-format settings) "grouped-text"))
    (usage-error "summary mode does not support grouped-text output; use --format text or --format json"))
  settings)

(defun current-working-directory ()
  (current-config-directory))

(defun normalized-path-string (path-designator)
  (let ((string (string-downcase (stringify-argument path-designator))))
    (substitute #\/ #\\ string)))

(defun discoverable-source-path-p (path)
  (let ((pathname (pathname path)))
    (let ((type (pathname-type pathname)))
      (and type
           (member (string-downcase type)
                   +discoverable-source-types+
                   :test #'string=)))))

(defun directory-basename (path)
  (let* ((text (normalized-path-string path))
         (trimmed (string-right-trim "/" text))
         (position (position #\/ trimmed :from-end t)))
    (if position
        (subseq trimmed (1+ position))
        trimmed)))

(defun built-in-ignored-directory-p (path)
  (member (directory-basename path)
          +built-in-ignored-directory-names+
          :test #'string=))

(defun path-in-ignored-directory-p (path)
  (let ((segments (remove "" (uiop:split-string (normalized-path-string path)
                                                :separator
                                                (string #\/))
                         :test #'string=)))
    (some (lambda (segment)
            (member segment +built-in-ignored-directory-names+ :test #'string=))
          (butlast segments))))

(defun sort-paths (paths)
  (stable-sort (copy-list paths)
               #'string<
               :key #'namestring))

(defun directory-source-files (resolved-directory)
  (remove-if-not #'discoverable-source-path-p
                 (uiop:directory-files resolved-directory)))

(defun directory-source-children (resolved-directory)
  (mapcan #'recursive-discover-source-files
          (sort-paths (uiop:subdirectories resolved-directory))))

(defun recursive-discover-source-files (directory)
  (let ((resolved-directory (uiop:ensure-directory-pathname directory)))
    (unless (built-in-ignored-directory-p resolved-directory)
      (let ((files (directory-source-files resolved-directory))
            (children (directory-source-children resolved-directory)))
        (append (sort-paths files)
                children)))))

(defun run-program-output-string (command directory)
  (string-trim '(#\Space #\Tab #\Newline #\Return)
               (uiop:run-program command
                                 :directory directory
                                 :output :string
                                 :error-output :string)))

(defun maybe-git-worktree-root (directory)
  (handler-case
      (let ((output (run-program-output-string
                     '("git" "rev-parse" "--show-toplevel")
                     directory)))
        (when (> (length output) 0)
          (uiop:ensure-directory-pathname output)))
    (error ()
      nil)))

(defun git-worktree-root-or-lose (directory)
  (or (maybe-git-worktree-root directory)
      (usage-error "tracked-file selection requires Git and a Git worktree: --git-tracked")))

(defun split-git-tracked-output (output)
  (remove "" (uiop:split-string output
                                :separator
                                (string #\Newline))
          :test #'string=))

(defun git-tracked-namestring (relative-path root)
  (namestring (merge-pathnames relative-path root)))

(defun git-tracked-source-files (directory)
  (let* ((root (git-worktree-root-or-lose directory))
         (output (run-program-output-string '("git" "ls-files") root)))
    (remove-if-not #'discoverable-source-path-p
                   (mapcar (lambda (relative-path)
                             (git-tracked-namestring relative-path root))
                           (remove-if #'path-in-ignored-directory-p
                                      (split-git-tracked-output output))))))

(defun explicit-input-path-or-lose (path)
  (let* ((raw-path (stringify-argument path))
         (resolved-path (probe-file raw-path)))
    (unless resolved-path
      (usage-error "input path not found: ~A" raw-path))
    resolved-path))

(defstruct (glob-matcher (:constructor make-glob-matcher (pattern path)))
  pattern
  path
  (memo (make-hash-table :test #'equal)))

(defun glob-char (matcher index)
  (let ((pattern (glob-matcher-pattern matcher)))
    (and (< index (length pattern)) (char pattern index))))

(defun path-char (matcher index)
  (let ((path (glob-matcher-path matcher)))
    (and (< index (length path)) (char path index))))

(defun path-segment-char-p (matcher index)
  "True if the path has a character at INDEX that is not a separator."
  (let ((character (path-char matcher index)))
    (and character (char/= character #\/))))

(defun match-glob-step (matcher pattern-index path-index)
  (let ((pattern-char (glob-char matcher pattern-index)))
    (cond ((null pattern-char)
           (null (path-char matcher path-index)))
          ((and (char= pattern-char #\*)
                (eql (glob-char matcher (1+ pattern-index)) #\*))
           ;; ** matches across separators.
           (or (match-glob-at matcher (+ pattern-index 2) path-index)
               (and (path-char matcher path-index)
                    (match-glob-at matcher pattern-index (1+ path-index)))))
          ((char= pattern-char #\*)
           (or (match-glob-at matcher (1+ pattern-index) path-index)
               (and (path-segment-char-p matcher path-index)
                    (match-glob-at matcher pattern-index (1+ path-index)))))
          ((char= pattern-char #\?)
           (and (path-segment-char-p matcher path-index)
                (match-glob-at matcher (1+ pattern-index) (1+ path-index))))
          (t
           (and (eql pattern-char (path-char matcher path-index))
                (match-glob-at matcher (1+ pattern-index) (1+ path-index)))))))

(defun match-glob-at (matcher pattern-index path-index)
  (let ((key (cons pattern-index path-index))
        (memo (glob-matcher-memo matcher)))
    (multiple-value-bind (result presentp) (gethash key memo)
      (if presentp
          result
          (setf (gethash key memo)
                (match-glob-step matcher pattern-index path-index))))))

(defun glob-match-p (pattern path)
  (match-glob-at (make-glob-matcher (normalized-path-string pattern)
                                    (normalized-path-string path))
                 0 0))

(defun relative-selection-path (path base-directory)
  (normalized-path-string
   (enough-namestring (pathname path)
                      (uiop:ensure-directory-pathname base-directory))))

(defun path-matches-any-glob-p (relative-path globs)
  (some (lambda (glob)
          (glob-match-p glob relative-path))
        globs))

(defun candidate-path-selected-p (path base-directory include-globs exclude-globs)
  (let ((relative-path (relative-selection-path path base-directory)))
    (and (or (null include-globs)
             (path-matches-any-glob-p relative-path include-globs))
         (not (path-matches-any-glob-p relative-path exclude-globs)))))

(defun dedupe-paths-preserving-order (paths)
  (let ((seen (make-hash-table :test #'equal))
        (result '()))
    (dolist (path paths)
      (let ((normalized (normalized-path-string path)))
        (unless (gethash normalized seen)
          (setf (gethash normalized seen) t)
          (push path result))))
    (nreverse result)))

(defun selected-input-path-allowed-p (path selection-base cli-arguments)
  (candidate-path-selected-p path
                             selection-base
                             (cli-arguments-include-globs cli-arguments)
                             (cli-arguments-exclude-globs cli-arguments)))

(defun collect-input-path-candidate (path)
  (let ((resolved-path (explicit-input-path-or-lose path)))
    (if (uiop:directory-pathname-p resolved-path)
        (recursive-discover-source-files resolved-path)
        (list resolved-path))))

(defun collect-positional-input-paths (input-paths)
  "The files INPUT-PATHS select, in argument order."
  (loop for path in input-paths
        append (collect-input-path-candidate path)))

(defun selected-input-path-candidates (cli-arguments working-directory)
  (let ((candidates (collect-positional-input-paths
                     (cli-arguments-input-paths cli-arguments))))
    (when (cli-arguments-git-tracked-p cli-arguments)
      (setf candidates
            (nconc candidates
                   (git-tracked-source-files working-directory))))
    candidates))

(defun selected-input-paths (cli-arguments)
  (let* ((working-directory (current-working-directory))
         (selection-base (or (maybe-git-worktree-root working-directory)
                             working-directory))
         (candidates (selected-input-path-candidates cli-arguments
                                                     working-directory)))
    (dedupe-paths-preserving-order
     (remove-if-not (lambda (path)
                      (selected-input-path-allowed-p path
                                                     selection-base
                                                     cli-arguments))
                    candidates))))
