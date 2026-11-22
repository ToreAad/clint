(defpackage #:clint/analyzer
  (:use #:cl)
  (:export
   #:analyze-file

   #:analysis-result
   #:analysis-result-p
   #:make-analysis-result
   #:analysis-result-path
   #:analysis-result-forms
   #:analysis-result-diagnostics
   #:analysis-result-parse-failed-p
   #:analysis-result-failure-type
   #:analysis-result-definitions

   #:definition-record
   #:definition-record-path
   #:definition-record-namespace
   #:definition-record-key
   #:definition-record-label
   #:definition-record-span
   #:definer
   #:make-definer

   #:parsed-form
   #:parsed-form-p
   #:make-parsed-form
   #:parsed-form-cst
   #:parsed-form-span

   #:source-span
   #:source-span-p
   #:make-source-span
   #:source-span-start-line
   #:source-span-start-column
   #:source-span-end-line
   #:source-span-end-column

   #:analysis-diagnostic
   #:analysis-diagnostic-p
   #:make-analysis-diagnostic
   #:analysis-diagnostic-path
   #:analysis-diagnostic-span
   #:analysis-diagnostic-severity
   #:analysis-diagnostic-rule-id
   #:analysis-diagnostic-message
   #:analysis-diagnostic-definition-name
   #:analysis-diagnostic-in-test-definition-p
   #:analysis-diagnostic-explanation
   #:analysis-diagnostic-suggestion
   #:analysis-diagnostic-measured
   #:analysis-diagnostic-threshold
   #:analysis-diagnostic-failure-type
   #:analysis-diagnostic-locations))
