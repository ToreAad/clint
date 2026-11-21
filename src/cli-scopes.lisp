(in-package #:clint)

;;; Path-scoped overrides. A config file may hold
;;;   "overrides": [{"paths": ["tests/**"], "profile": "tests",
;;;                  "fail_on": "error", "rules": {...}}]
;;; Globs are matched against a file's path relative to the directory of the
;;; config file that declares them. For one file the settings are: built-in
;;; defaults, then the global part of each config layer (user, project,
;;; explicit), then every matching override in layer and array order, then
;;; CLI flags.

(defparameter +override-keys+ '("paths" "profile" "fail_on" "rules"))

(defstruct scoped-override
  globs
  object
  description
  base-directory)

(defun override-globs (object description)
  (multiple-value-bind (paths presentp) (json-object-value object "paths")
    (unless (and presentp
                 (json-array-p paths)
                 (json-array-items paths)
                 (every #'stringp (json-array-items paths)))
      (usage-error "~A.paths must be a non-empty array of glob strings"
                   description))
    (json-array-items paths)))

(defun ensure-override-has-settings (object description)
  (unless (some (lambda (key) (nth-value 1 (json-object-value object key)))
                '("profile" "fail_on" "rules"))
    (usage-error "~A has no settings; give a profile, fail_on or rules"
                 description)))

(defun ensure-no-scoped-definers (object description)
  (let ((rules (json-object-value object "rules")))
    (when (and (json-object-p rules)
               (json-object-p (json-object-value rules "duplicate-definition"))
               (nth-value 1 (json-object-value
                             (json-object-value rules "duplicate-definition")
                             "definers")))
      (usage-error "~A: duplicate-definition definers apply to the whole run; set them outside overrides"
                   description))))

(defun merge-override-object (settings object description)
  (maybe-merge-config-profile settings object description)
  (maybe-merge-config-fail-on settings object description)
  (maybe-merge-config-rules settings object description)
  settings)

(defun parse-scoped-override (value description base-directory)
  (let ((object (ensure-json-object-with-keys value +override-keys+ description)))
    (let ((globs (override-globs object description)))
      (ensure-override-has-settings object description)
      (ensure-no-scoped-definers object description)
      ;; Validate the values now, so a bad override fails every run.
      (merge-override-object (make-cli-settings) object description)
      (make-scoped-override :globs globs
                            :object object
                            :description description
                            :base-directory base-directory))))

(defun maybe-merge-config-overrides (settings object description base-directory)
  (multiple-value-bind (overrides presentp) (json-object-value object "overrides")
    (when presentp
      (unless (json-array-p overrides)
        (usage-error "~A.overrides must be an array" description))
      (setf (cli-settings-overrides settings)
            (append (cli-settings-overrides settings)
                    (loop for value in (json-array-items overrides)
                          for index from 0
                          collect (parse-scoped-override
                                   value
                                   (format nil "~A.overrides[~D]" description index)
                                   (or base-directory
                                       (current-config-directory)))))))))

(defun override-matches-path-p (override path)
  (path-matches-any-glob-p
   (relative-selection-path path (scoped-override-base-directory override))
   (scoped-override-globs override)))

;;; Per-file settings

(defstruct (settings-scope (:constructor %make-settings-scope))
  base
  global
  cli-arguments
  (cache (make-hash-table :test #'equal)))

(defun make-settings-scope (cli-arguments)
  (let ((base (resolve-config-settings cli-arguments)))
    (%make-settings-scope
     :base base
     :global (apply-cli-overrides (copy-cli-settings base) cli-arguments)
     :cli-arguments cli-arguments)))

(defun matching-overrides (scope path)
  (remove-if-not (lambda (override) (override-matches-path-p override path))
                 (cli-settings-overrides (settings-scope-base scope))))

(defun compute-scoped-settings (scope overrides)
  (let ((settings (copy-cli-settings (settings-scope-base scope))))
    (dolist (override overrides)
      (merge-override-object settings
                             (scoped-override-object override)
                             (scoped-override-description override)))
    (apply-cli-overrides settings (settings-scope-cli-arguments scope))))

(defun settings-for-path (scope path)
  "The settings for the file at PATH: the run's settings, or those with the
matching overrides applied."
  (let ((overrides (matching-overrides scope path)))
    (if (null overrides)
        (settings-scope-global scope)
        (let ((key (mapcar #'scoped-override-description overrides)))
          (or (gethash key (settings-scope-cache scope))
              (setf (gethash key (settings-scope-cache scope))
                    (compute-scoped-settings scope overrides)))))))
