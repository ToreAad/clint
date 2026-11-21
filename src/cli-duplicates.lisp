(in-package #:clint)

;;; duplicate-definition: compare the definition records of every analyzed
;;; file and report each definition after the first that reuses a namespace
;;; and name. Custom definers come from config:
;;;   "rules": {"duplicate-definition": {"definers": {
;;;     "define-tab": {"namespace": "tab"},
;;;     "define-route": {"namespace": "route",
;;;                      "key": [1, {"arg": 2, "keyword": "method", "default": "get"}]}}}}

(defparameter +duplicate-definition-rule-id+ "duplicate-definition")

;;; Config

(defun definer-key-part (value description)
  (cond ((and (integerp value) (plusp value))
         value)
        ((json-object-p value)
         (ensure-json-object-with-keys value '("arg" "keyword" "default")
                                       description)
         (let ((arg (json-object-value value "arg"))
               (keyword (json-object-value value "keyword"))
               (default (json-object-value value "default")))
           (unless (and (integerp arg) (plusp arg) (stringp keyword)
                        (or (null default) (stringp default)))
             (usage-error "~A needs a positive \"arg\", a \"keyword\" string and an optional \"default\" string"
                          description))
           (list arg (string-left-trim ":" keyword) default)))
        (t
         (usage-error "~A must be a positive argument number or an {\"arg\", \"keyword\"} object"
                      description))))

(defun definer-key-parts (object description)
  (multiple-value-bind (key presentp) (json-object-value object "key")
    (cond ((not presentp)
           '(1))
          ((and (json-array-p key) (json-array-items key))
           (loop for part in (json-array-items key)
                 for index from 0
                 collect (definer-key-part part (format nil "~A.key[~D]"
                                                        description index))))
          (t
           (usage-error "~A.key must be a non-empty array" description)))))

(defun parse-definer-config (name value description)
  (let ((object (ensure-json-object-with-keys value '("namespace" "key")
                                              description)))
    (let ((namespace (json-object-value object "namespace")))
      (unless (and (stringp namespace) (plusp (length namespace)))
        (usage-error "~A.namespace must be a non-empty string" description))
      (clint/analyzer:make-definer :name name
                                   :namespace namespace
                                   :key-parts (definer-key-parts object
                                                                 description)))))

(defun parse-definers-config (value description)
  (unless (json-object-p value)
    (usage-error "~A must be a JSON object" description))
  (loop for (name . definer) in (json-object-entries value)
        collect (parse-definer-config name definer
                                      (format nil "~A.~A" description name))))

;;; Comparison

(defun display-path (path)
  (normalized-path-string
   (enough-namestring (pathname path) (current-config-directory))))

(defun record-location (record)
  (let ((span (clint/analyzer:definition-record-span record)))
    (list :path (clint/analyzer:definition-record-path record)
          :line (or (and span (clint/analyzer:source-span-start-line span)) 1)
          :column (or (and span (clint/analyzer:source-span-start-column span)) 1))))

(defun location-label (location)
  (format nil "~A:~D" (display-path (getf location :path)) (getf location :line)))

(defun duplicate-diagnostic (record locations)
  (clint/analyzer:make-analysis-diagnostic
   :path (clint/analyzer:definition-record-path record)
   :span (clint/analyzer:definition-record-span record)
   :severity :error
   :rule-id +duplicate-definition-rule-id+
   :message (format nil "~A is defined ~D times: ~{~A~^, ~}; only the one loaded last takes effect"
                    (clint/analyzer:definition-record-label record)
                    (length locations)
                    (mapcar #'location-label locations))
   :definition-name (clint/analyzer:definition-record-key record)
   :measured (list :definitions (length locations))
   :locations locations))

(defun record< (left right)
  (let ((left-path (clint/analyzer:definition-record-path left))
        (right-path (clint/analyzer:definition-record-path right)))
    (if (string= left-path right-path)
        (< (getf (record-location left) :line)
           (getf (record-location right) :line))
        (string< left-path right-path))))

(defun group-definition-records (records)
  "Records grouped by namespace and key, in path and line order whatever the
order the files were analyzed in."
  (let ((groups (make-hash-table :test #'equal))
        (order '()))
    (dolist (record (stable-sort (copy-list records) #'record<))
      (let ((key (cons (clint/analyzer:definition-record-namespace record)
                       (clint/analyzer:definition-record-key record))))
        (unless (gethash key groups)
          (push key order))
        (push record (gethash key groups))))
    (mapcar (lambda (key) (reverse (gethash key groups)))
            (nreverse order))))

(defun duplicate-definition-diagnostics (records)
  "One error for every definition after the first with the same namespace and
key, each listing all locations."
  (loop for group in (group-definition-records records)
        when (rest group)
          append (let ((locations (mapcar #'record-location group)))
                   (mapcar (lambda (record)
                             (duplicate-diagnostic record locations))
                           (rest group)))))
