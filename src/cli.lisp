(in-package #:clint)

(defparameter *default-slynk-port* 4005)

(defun render-cli-help (&optional (stream *standard-output*))
  (format stream "Usage: clint [options] <path> [<path> ...]~%")
  (format stream "       clint format [--check] <path> [<path> ...]~%~%")
  (format stream "Commands:~%")
  (format stream "  quickstart                  Show a usage quickstart guide.~%")
  (format stream "  format                      Reindent the selected Lisp and Coalton files.~%")
  (format stream "                              With --check, change nothing and exit 1 if a~%")
  (format stream "                              file would change.~%~%")
  (format stream "Options:~%")
  (format stream "  -h, --help                  Show this help and exit.~%")
  (format stream "  --format text|grouped-text|json~%")
  (format stream "                              Choose output format.~%")
  (format stream "  --summary                  Show aggregate counts instead of raw diagnostics.~%")
  (format stream "  --summary-by all|definition|file|rule~%")
  (format stream "                              Show only one ranking in the summary (default all).~%")
  (format stream "  --top N                     Keep the first N entries of each summary ranking.~%")
  (format stream "  --write-baseline FILE       Record current findings in FILE and exit 0.~%")
  (format stream "  --baseline FILE             Report and fail only on findings beyond FILE.~%")
  (format stream "  --include GLOB             Keep only files matching a glob.~%")
  (format stream "  --exclude GLOB             Skip files matching a glob.~%")
  (format stream "  --git-tracked              Add tracked Lisp and Coalton files from the current Git worktree.~%")
  (format stream "  --fail-on note|warning|error|none~%")
  (format stream "                              Set the exit-code threshold.~%")
  (format stream "  --profile advisory|default|strict|tests~%")
  (format stream "                              Select built-in rule thresholds.~%")
  (format stream "  --config PATH               Load an explicit JSON config file.~%")
  (format stream "  --enable RULE_ID            Enable a rule after config loading.~%")
  (format stream "  --disable RULE_ID           Disable a rule after config loading.~%")
  (format stream "  --max-function-lines N      Set definition-length warning threshold.~%")
  (format stream "  --max-nesting-depth N       Set nesting-depth warning threshold.~%")
  (format stream "  --max-branch-lines N        Set dense-branch line threshold.~%")
  (format stream "  --max-branch-forms N        Set dense-branch form threshold.~%")
  (format stream "  --max-inline-call-depth N   Set inline-call-chain threshold.~%~%")
  (format stream "Positional paths may be files or directories. Directories recurse into *.lisp, *.asd and *.coal files.~%")
  (format stream "Coalton is analyzed as Coalton: all of a *.coal file, and coalton-toplevel and coalton forms in Lisp files.~%")
  (format stream "Broad selection skips .git, .qlot, .ergo, .serena, vendor, and node_modules by default.~%")
  (format stream "Rule IDs: definition-length, nesting-depth, dense-branch, inline-call-chain, duplicate-definition~%")
  (format stream "Config precedence: defaults < user config < project config < --config < path-scoped overrides < CLI flags~%")
  (finish-output stream))

(defun render-cli-quickstart (&optional (stream *standard-output*))
  (format stream "clint quickstart~%")
  (format stream "Readability-oriented Lisp diagnostics for humans, editors, and agents.~%~%")
  (format stream "1. ANALYZE A FILE OR DIRECTORY~%~%")
  (format stream "  $ clint.exe path\\to\\file.lisp~%")
  (format stream "  $ clint.exe src~%")
  (format stream "Prints text diagnostics and returns exit code 1 when warnings/errors meet the fail threshold.~%~%")
  (format stream "  $ clint.exe --format grouped-text path\\to\\file.lisp~%")
  (format stream "Groups text diagnostics by enclosing top-level definition when available.~%~%")
  (format stream "  $ clint.exe --summary src~%")
  (format stream "  $ clint.exe --summary --format json src~%")
  (format stream "Shows aggregate counts by severity, rule, file, and definition for larger runs.~%~%")
  (format stream "  $ clint.exe --summary --summary-by definition --top 10 src~%")
  (format stream "Lists the ten definitions to refactor first: errors, then most findings.~%~%")
  (format stream "2. USE JSON FOR TOOLS~%~%")
  (format stream "  $ clint.exe --format json path\\to\\file.lisp~%")
  (format stream "Outputs one JSON array per invocation. Add --summary for a JSON summary object.~%~%")
  (format stream "3. SELECT REPO FILES SAFELY~%~%")
  (format stream "  $ clint.exe --git-tracked~%")
  (format stream "  $ clint.exe src tests --exclude tests/fixtures/**~%")
  (format stream "  $ clint.exe --git-tracked --include src/** --include *.asd~%~%")
  (format stream "4. CONTROL FAILURES~%~%")
  (format stream "  $ clint.exe --fail-on error path\\to\\file.lisp~%")
  (format stream "Default fail level is warning. Use none to always exit 0 for diagnostics.~%~%")
  (format stream "5. TUNE RULES~%~%")
  (format stream "  $ clint.exe --profile strict path\\to\\file.lisp~%")
  (format stream "  $ clint.exe --max-function-lines 25 path\\to\\file.lisp~%")
  (format stream "  $ clint.exe --disable dense-branch path\\to\\file.lisp~%~%")
  (format stream "Profiles: advisory, default, strict, tests~%")
  (format stream "Rule IDs: definition-length, nesting-depth, dense-branch, inline-call-chain, duplicate-definition~%~%")
  (format stream "6. ADOPT GRADUALLY~%~%")
  (format stream "  $ clint.exe --write-baseline clint-baseline.json src~%")
  (format stream "  $ clint.exe --baseline clint-baseline.json src~%")
  (format stream "Commit the baseline; later runs report and fail only on new or worse findings.~%~%")
  (format stream "7. USE CONFIG FILES~%~%")
  (format stream "  $ clint.exe --config .clint.json path\\to\\file.lisp~%")
  (format stream "Precedence: defaults < user config < project config < --config < CLI flags~%~%")
  (format stream "8. FORMAT, AND COALTON~%~%")
  (format stream "  $ clint.exe src~%")
  (format stream "Lints *.coal files and the coalton-toplevel blocks of Lisp files with the same rules.~%~%")
  (format stream "  $ clint.exe format src~%")
  (format stream "  $ clint.exe format --check src~%")
  (format stream "Reindents Lisp and Coalton code in place; --check only reports and exits 1 if a file would change.~%~%")
  (format stream "9. NEXT STEPS~%~%")
  (format stream "  - Run `clint.exe --help` for the full CLI reference.~%")
  (format stream "  - Use JSON mode for editor or agent integrations.~%")
  (finish-output stream))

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
   (cli-settings-max-inline-call-depth settings)
   :definers
   (cli-settings-definers settings)))

(defun duplicate-diagnostics-for-run (definitions scope)
  "duplicate-definition findings across all files, kept where the rule is
enabled for the file the finding is in."
  (when (cli-settings-duplicate-definition-enabled (settings-scope-global scope))
    (remove-if-not (lambda (diagnostic)
                     (cli-settings-duplicate-definition-enabled
                      (settings-for-path
                       scope
                       (clint/analyzer:analysis-diagnostic-path diagnostic))))
                   (duplicate-definition-diagnostics definitions))))

(defun collect-diagnostics-for-paths (paths scope)
  "Diagnostics for PATHS, each file analyzed with its own settings from SCOPE."
  (let ((diagnostics '())
        (definitions '()))
    (dolist (path paths)
      (let* ((settings (settings-for-path scope path))
             (result (analyze-input-file path settings)))
        (setf diagnostics
              (nconc diagnostics
                     (filter-enabled-diagnostics
                      (clint/analyzer:analysis-result-diagnostics result)
                      settings))
              definitions
              (append definitions
                      (clint/analyzer:analysis-result-definitions result)))))
    (clint/analyzer:sort-diagnostics
     (nconc diagnostics (duplicate-diagnostics-for-run definitions scope)))))

(defun emit-diagnostics (diagnostics settings cli-arguments)
  (cond ((cli-arguments-summary-requested-p cli-arguments)
         (if (string= (cli-settings-output-format settings) "json")
             (render-json-summary diagnostics
                                  :view (cli-arguments-summary-view cli-arguments)
                                  :top (cli-arguments-summary-top cli-arguments))
             (render-text-summary diagnostics
                                  :view (cli-arguments-summary-view cli-arguments)
                                  :top (cli-arguments-summary-top cli-arguments))))
        ((string= (cli-settings-output-format settings) "json")
         (render-json-diagnostics diagnostics))
        ((string= (cli-settings-output-format settings) "grouped-text")
         (when diagnostics
           (render-grouped-text-diagnostics diagnostics)))
        ((string= (cli-settings-output-format settings) "text")
         (when diagnostics
           (render-text-diagnostics diagnostics)))
        (t
         (usage-error "invalid format ~S"
                      (cli-settings-output-format settings)))))

(defun diagnostics-exit-code (diagnostics scope)
  "1 if any diagnostic meets the fail-on level of its own file, else 0."
  (if (some (lambda (diagnostic)
              (diagnostic-fails-threshold-p
               diagnostic
               (cli-settings-fail-on
                (settings-for-path scope
                                   (clint/analyzer:analysis-diagnostic-path
                                    diagnostic)))))
            diagnostics)
      1
      0))

(defun finish-run (diagnostics scope settings cli-arguments)
  "Write a baseline, or report the DIAGNOSTICS (those beyond the baseline,
with --baseline); return the exit code."
  (let ((write-path (cli-arguments-write-baseline-path cli-arguments))
        (baseline-path (cli-arguments-baseline-path cli-arguments)))
    (if write-path
        (progn (write-baseline-file diagnostics write-path)
               0)
        (multiple-value-bind (reported known)
            (if baseline-path
                (diagnostics-beyond-baseline diagnostics baseline-path)
                (values diagnostics 0))
          (emit-diagnostics reported settings cli-arguments)
          (report-baseline-matches known baseline-path)
          (diagnostics-exit-code reported scope)))))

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
           (let ((cli-arguments (parse-cli-arguments argv)))
             (cond
               ((cli-arguments-help-requested-p cli-arguments)
                (render-cli-help)
                0)
               ((cli-arguments-quickstart-requested-p cli-arguments)
               (render-cli-quickstart)
                0)
               ((cli-arguments-format-requested-p cli-arguments)
                (run-format-command (selected-input-paths cli-arguments)
                                    cli-arguments))
               (t
                (let* ((scope (make-settings-scope cli-arguments))
                       (validated-settings
                         (ensure-cli-arguments-compatible-with-settings
                          cli-arguments
                          (settings-scope-global scope)))
                       (paths (selected-input-paths cli-arguments))
                       (diagnostics (collect-diagnostics-for-paths
                                     paths
                                     scope)))
                  (finish-run diagnostics scope validated-settings
                              cli-arguments)))))))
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
