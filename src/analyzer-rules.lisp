(in-package #:clint/analyzer)

(defparameter +known-profile-names+ '("advisory" "default" "strict"))

(defparameter +strict-definition-length-warning-threshold+ 30)
(defparameter +strict-definition-length-error-threshold+ 50)
(defparameter +strict-nesting-depth-warning-threshold+ 4)
(defparameter +strict-nesting-depth-error-threshold+ 6)
(defparameter +strict-max-branch-lines+ 12)
(defparameter +strict-max-branch-forms+ 8)
(defparameter +strict-max-inline-call-depth+ 3)

(defparameter +default-definition-length-warning-threshold+
  +strict-definition-length-warning-threshold+)
(defparameter +default-definition-length-error-threshold+
  +strict-definition-length-error-threshold+)
(defparameter +default-nesting-depth-warning-threshold+ 5)
(defparameter +default-nesting-depth-error-threshold+ 7)
(defparameter +default-max-branch-lines+ +strict-max-branch-lines+)
(defparameter +default-max-branch-forms+ +strict-max-branch-forms+)
(defparameter +default-max-inline-call-depth+ +strict-max-inline-call-depth+)

(defparameter +advisory-definition-length-warning-threshold+
  +strict-definition-length-warning-threshold+)
(defparameter +advisory-definition-length-error-threshold+
  +strict-definition-length-error-threshold+)
(defparameter +advisory-nesting-depth-warning-threshold+ 6)
(defparameter +advisory-nesting-depth-error-threshold+ 8)
(defparameter +advisory-max-branch-lines+ +strict-max-branch-lines+)
(defparameter +advisory-max-branch-forms+ +strict-max-branch-forms+)
(defparameter +advisory-max-inline-call-depth+ +strict-max-inline-call-depth+)

(defun make-profile-settings-plist (definition-length-warning-threshold
                                    definition-length-error-threshold
                                    nesting-depth-warning-threshold
                                    nesting-depth-error-threshold
                                    max-branch-lines
                                    max-branch-forms
                                    max-inline-call-depth)
  (list :definition-length-enabled t
        :definition-length-warning-threshold
        definition-length-warning-threshold
        :definition-length-error-threshold
        definition-length-error-threshold
        :nesting-depth-enabled t
        :nesting-depth-warning-threshold
        nesting-depth-warning-threshold
        :nesting-depth-error-threshold
        nesting-depth-error-threshold
        :dense-branch-enabled t
        :max-branch-lines max-branch-lines
        :max-branch-forms max-branch-forms
        :inline-call-chain-enabled t
        :max-inline-call-depth max-inline-call-depth))

(defun profile-settings-plist (profile-name)
  (cond ((string= profile-name "advisory")
         (make-profile-settings-plist
          +advisory-definition-length-warning-threshold+
          +advisory-definition-length-error-threshold+
          +advisory-nesting-depth-warning-threshold+
          +advisory-nesting-depth-error-threshold+
          +advisory-max-branch-lines+
          +advisory-max-branch-forms+
          +advisory-max-inline-call-depth+))
        ((string= profile-name "default")
         (make-profile-settings-plist
          +default-definition-length-warning-threshold+
          +default-definition-length-error-threshold+
          +default-nesting-depth-warning-threshold+
          +default-nesting-depth-error-threshold+
          +default-max-branch-lines+
          +default-max-branch-forms+
          +default-max-inline-call-depth+))
        ((string= profile-name "strict")
         (make-profile-settings-plist
          +strict-definition-length-warning-threshold+
          +strict-definition-length-error-threshold+
          +strict-nesting-depth-warning-threshold+
          +strict-nesting-depth-error-threshold+
          +strict-max-branch-lines+
          +strict-max-branch-forms+
          +strict-max-inline-call-depth+))
        (t
         (error "unknown clint profile: ~A" profile-name))))

(defparameter +definition-length-rule-id+ "definition-length")
(defparameter +nesting-depth-rule-id+ "nesting-depth")
(defparameter +dense-branch-rule-id+ "dense-branch")
(defparameter +inline-call-chain-rule-id+ "inline-call-chain")

(defparameter +function-like-definition-head-symbols+
  (list 'defun
        'defmacro
        'defmethod))

(defparameter +quoted-head-symbols+
  (list 'quote
        'function
        'eclector.reader:quasiquote))

(defstruct definition-context
  name
  span)

(defparameter +ordinary-structural-head-symbols+
  (list 'block
        'case
        'catch
        'cond
        'declare
        'defmacro
        'defmethod
        'defun
        'eval-when
        'flet
        'function
        'go
        'if
        'labels
        'lambda
        'let
        'let*
        'load-time-value
        'locally
        'macrolet
        'multiple-value-bind
        'multiple-value-call
        'multiple-value-prog1
        'progn
        'progv
        'quote
        'return-from
        'setq
        'symbol-macrolet
        'tagbody
        'the
        'throw
        'unwind-protect
        'unless
        'when
        'and
        'or
        'eclector.reader:quasiquote
        'eclector.reader:unquote
        'eclector.reader:unquote-splicing))

(defun severity-for-thresholds (measured warning-threshold error-threshold)
  (cond ((> measured error-threshold)
         :error)
        ((> measured warning-threshold)
         :warning)
        (t
         nil)))

(defun span-line-count (span)
  (when span
    (let ((start-line (source-span-start-line span))
          (end-line (source-span-end-line span))
          (end-column (source-span-end-column span)))
      (cond ((or (null start-line) (null end-line))
             1)
            ((= start-line end-line)
             1)
            ((= end-column 1)
             (- end-line start-line))
            (t
             (1+ (- end-line start-line)))))))

(defun source-range-combined-span (source-index start-range end-range)
  (when (and (consp start-range)
             (consp end-range))
    (make-source-span-from-offsets source-index
                                   (car start-range)
                                   (cdr end-range))))

(defun cst-span (source-index cst)
  (when (typep cst 'cst:cst)
    (source-range-span source-index (cst:source cst))))

(defun cst-elements (cst)
  (when (and (typep cst 'cst:cst)
             (cst:proper-list-p cst))
    (cst:listify cst)))

(defun cst-head-symbol (cst)
  (let ((elements (cst-elements cst)))
    (when elements
      (let ((head (cst:raw (first elements))))
        (when (symbolp head)
          head)))))

(defun function-like-definition-cst-p (cst)
  (let ((head (cst-head-symbol cst)))
    (and head
         (member head +function-like-definition-head-symbols+ :test #'eq))))

(defun definition-name-raw (definition-cst)
  (let ((elements (cst-elements definition-cst)))
    (when (and elements
               (>= (length elements) 2))
      (cst:raw (second elements)))))

(defun definition-name-string (raw-name)
  (when raw-name
    (string-downcase (princ-to-string raw-name))))

(defun definition-context-for-cst (source-index cst)
  (when (function-like-definition-cst-p cst)
    (make-definition-context :name (definition-name-string
                                    (definition-name-raw cst))
                             :span (cst-span source-index cst))))

(defun definition-lambda-list-index (definition-cst)
  (let* ((elements (cst-elements definition-cst))
         (head (and elements (cst:raw (first elements)))))
    (cond ((member head '(defun defmacro) :test #'eq)
           2)
          ((eq head 'defmethod)
           (loop for element in (cddr elements)
                 for index from 2
                 when (and (typep element 'cst:cst)
                           (cst:proper-list-p element))
                   return index))
          (t
           nil))))

(defun definition-body-csts (definition-cst)
  (let ((lambda-list-index (definition-lambda-list-index definition-cst)))
    (when lambda-list-index
      (multiple-value-bind (_declarations _documentation remaining-body)
          (cst:separate-function-body
           (cst:nthrest (1+ lambda-list-index) definition-cst))
        (declare (ignore _declarations _documentation))
        (when (and (typep remaining-body 'cst:cst)
                   (cst:proper-list-p remaining-body))
          (cst:listify remaining-body))))))

(defun cst-children-for-walk (cst)
  (let ((elements (cst-elements cst)))
    (when elements
      (let ((head (cst-head-symbol cst)))
        (if (member head +quoted-head-symbols+ :test #'eq)
            '()
            (rest elements))))))

(defun severity-rank (severity)
  (ecase severity
    (:note 0)
    (:warning 1)
    (:error 2)))

(defun diagnostic-sort-key (diagnostic)
  (let ((span (analysis-diagnostic-span diagnostic)))
    (list (analysis-diagnostic-path diagnostic)
          (or (and span (source-span-start-line span)) most-positive-fixnum)
          (or (and span (source-span-start-column span)) most-positive-fixnum)
          (severity-rank (analysis-diagnostic-severity diagnostic))
          (analysis-diagnostic-rule-id diagnostic))))

(defun diagnostic< (left right)
  (loop for left-part in (diagnostic-sort-key left)
        for right-part in (diagnostic-sort-key right)
        do (cond ((stringp left-part)
                  (cond ((string< left-part right-part)
                         (return t))
                        ((string< right-part left-part)
                         (return nil))))
                 ((< left-part right-part)
                  (return t))
                 ((> left-part right-part)
                  (return nil)))
        finally (return nil)))

(defun sort-diagnostics (diagnostics)
  (stable-sort (copy-list diagnostics) #'diagnostic<))

(defun ordinary-call-cst-p (cst)
  (let ((head (cst-head-symbol cst)))
    (and head
         (not (member head +ordinary-structural-head-symbols+ :test #'eq)))))

(defun make-definition-length-diagnostic (path span measured-lines
                                          warning-threshold error-threshold
                                          severity
                                          &key definition-context)
  (make-analysis-diagnostic
   :path path
   :span span
   :severity severity
   :rule-id +definition-length-rule-id+
   :message (format nil
                    "definition is ~D lines long; consider splitting responsibilities into helpers"
                    measured-lines)
   :definition-name (and definition-context
                         (definition-context-name definition-context))
   :definition-span (and definition-context
                         (definition-context-span definition-context))
   :explanation nil
   :suggestion nil
   :measured (list :lines measured-lines)
   :threshold (list :warning warning-threshold :error error-threshold)))

(defun make-nesting-depth-diagnostic (path span measured-depth
                                      warning-threshold error-threshold
                                      severity
                                      &key definition-context)
  (make-analysis-diagnostic
   :path path
   :span span
   :severity severity
   :rule-id +nesting-depth-rule-id+
   :message "form is nested too deeply; consider extracting a helper or introducing intermediate bindings"
   :definition-name (and definition-context
                         (definition-context-name definition-context))
   :definition-span (and definition-context
                         (definition-context-span definition-context))
   :explanation nil
   :suggestion nil
   :measured (list :depth measured-depth)
   :threshold (list :warning warning-threshold :error error-threshold)))

(defun direct-nested-ordinary-call (cst)
  (let* ((elements (cst-elements cst))
         (arguments (rest elements))
         (nested-calls (remove-if-not #'ordinary-call-cst-p arguments)))
    (when (= (length nested-calls) 1)
      (first nested-calls))))

(defun make-dense-branch-diagnostic (path span measured-lines measured-forms
                                     max-branch-lines max-branch-forms
                                     &key definition-context)
  (make-analysis-diagnostic
   :path path
   :span span
   :severity :warning
   :rule-id +dense-branch-rule-id+
   :message "branch body is dense; consider moving branch logic into a named helper"
   :definition-name (and definition-context
                         (definition-context-name definition-context))
   :definition-span (and definition-context
                         (definition-context-span definition-context))
   :explanation nil
   :suggestion nil
   :measured (list :lines measured-lines :forms measured-forms)
   :threshold (list :lines max-branch-lines :forms max-branch-forms)))

(defun make-inline-call-chain-diagnostic (path span measured-depth
                                          max-inline-call-depth
                                          &key definition-context)
  (make-analysis-diagnostic
   :path path
   :span span
   :severity :warning
   :rule-id +inline-call-chain-rule-id+
   :message "expression chains multiple transformations inline; consider naming intermediate results"
   :definition-name (and definition-context
                         (definition-context-name definition-context))
   :definition-span (and definition-context
                         (definition-context-span definition-context))
   :explanation nil
   :suggestion nil
   :measured (list :depth measured-depth)
   :threshold (list :depth max-inline-call-depth)))

(defun maybe-dense-branch-diagnostic (path span forms-count lines-count
                                      max-branch-lines max-branch-forms
                                      definition-context)
  (when (and span
             (or (> forms-count max-branch-forms)
                 (> lines-count max-branch-lines)))
    (make-dense-branch-diagnostic path span forms-count lines-count
                                  max-branch-lines max-branch-forms
                                  :definition-context definition-context)))

(defun definition-length-diagnostic-for-cst (path source-index cst
                                             warning-threshold error-threshold)
  (when (function-like-definition-cst-p cst)
    (let* ((definition-context (definition-context-for-cst source-index cst))
           (span (cst-span source-index cst))
           (measured-lines (and span (span-line-count span)))
           (severity (and measured-lines
                          (severity-for-thresholds measured-lines
                                                   warning-threshold
                                                   error-threshold))))
      (when severity
        (make-definition-length-diagnostic path span measured-lines
                                           warning-threshold
                                           error-threshold
                                           severity
                                           :definition-context
                                           definition-context)))))

(defun definition-length-diagnostics-for-forms (path source-index forms
                                                warning-threshold error-threshold)
  (remove nil
          (mapcar (lambda (form)
                    (definition-length-diagnostic-for-cst path
                                                          source-index
                                                          (parsed-form-cst form)
                                                          warning-threshold
                                                          error-threshold))
                  forms)))

(defun nesting-children (cst)
  (cond ((function-like-definition-cst-p cst)
         (definition-body-csts cst))
        (t
         (cst-children-for-walk cst))))

(defun nesting-node-counts-as-depth-p (cst)
  (and (not (function-like-definition-cst-p cst))
       (or (member (cst-head-symbol cst)
                   +ordinary-structural-head-symbols+
                   :test #'eq)
           (ordinary-call-cst-p cst))))

(defun nesting-node-depth (cst current-depth)
  (if (nesting-node-counts-as-depth-p cst)
      (1+ current-depth)
      current-depth))

(defun maybe-nesting-depth-diagnostic (path source-index cst node-depth
                                       current-depth
                                       warning-threshold error-threshold
                                       definition-context)
  (let ((parent-severity (severity-for-thresholds current-depth
                                                  warning-threshold
                                                  error-threshold))
        (node-severity (severity-for-thresholds node-depth
                                                warning-threshold
                                                error-threshold)))
    (when (and node-severity
               (not (eq node-severity parent-severity)))
      (make-nesting-depth-diagnostic path
                                     (cst-span source-index cst)
                                     node-depth
                                     warning-threshold
                                     error-threshold
                                     node-severity
                                     :definition-context
                                     definition-context))))

(defun analyze-nesting-node (path source-index cst current-depth
                             warning-threshold error-threshold
                             definition-context)
  (when (typep cst 'cst:cst)
    (let* ((node-depth (nesting-node-depth cst current-depth))
           (diagnostics '()))
      (let ((diagnostic (maybe-nesting-depth-diagnostic path
                                                        source-index
                                                        cst
                                                        node-depth
                                                        current-depth
                                                        warning-threshold
                                                        error-threshold
                                                        definition-context)))
        (when diagnostic
          (push diagnostic diagnostics)))
      (dolist (child (nesting-children cst))
        (setf diagnostics
              (nconc diagnostics
                     (analyze-nesting-node path source-index child node-depth
                                           warning-threshold
                                           error-threshold
                                           definition-context))))
      diagnostics)))

(defun nesting-depth-diagnostics-for-forms (path source-index forms
                                            warning-threshold error-threshold)
  (let ((diagnostics '()))
    (dolist (form forms)
      (let* ((cst (parsed-form-cst form))
             (definition-context (definition-context-for-cst source-index cst)))
        (setf diagnostics
              (nconc diagnostics
                     (analyze-nesting-node path source-index
                                           cst
                                           0
                                           warning-threshold
                                           error-threshold
                                           definition-context)))))
    diagnostics))

(defun if-branch-form-count (branch-cst)
  (if (and (typep branch-cst 'cst:cst)
           (let ((elements (cst-elements branch-cst)))
             (and elements
                  (eq 'progn (cst:raw (first elements))))))
      (length (rest (cst-elements branch-cst)))
      1))

(defun analyze-if-branch (path source-index branch-cst
                          max-branch-lines max-branch-forms
                          definition-context)
  (let* ((span (cst-span source-index branch-cst))
         (forms-count (if-branch-form-count branch-cst))
         (lines-count (span-line-count span)))
    (when lines-count
      (maybe-dense-branch-diagnostic path span forms-count lines-count
                                     max-branch-lines max-branch-forms
                                     definition-context))))

(defun body-span (source-index body-csts)
  (when body-csts
    (source-range-combined-span source-index
                                (cst:source (first body-csts))
                                (cst:source (car (last body-csts))))))

(defun analyze-body-branch (path source-index body-csts
                            max-branch-lines max-branch-forms
                            definition-context)
  (when body-csts
    (let* ((span (body-span source-index body-csts))
           (forms-count (length body-csts))
           (lines-count (span-line-count span)))
      (when lines-count
        (maybe-dense-branch-diagnostic path span forms-count lines-count
                                       max-branch-lines max-branch-forms
                                       definition-context)))))

(defun clause-body (clause-cst)
  (let ((elements (cst-elements clause-cst)))
    (when elements
      (rest elements))))

(defun if-branch-diagnostics-for-elements (path source-index elements
                                           max-branch-lines max-branch-forms
                                           definition-context)
  (list (when (>= (length elements) 3)
          (analyze-if-branch path source-index (third elements)
                             max-branch-lines max-branch-forms
                             definition-context))
        (when (>= (length elements) 4)
          (analyze-if-branch path source-index (fourth elements)
                             max-branch-lines max-branch-forms
                             definition-context))))

(defun body-branch-diagnostics-for-elements (path source-index elements
                                             max-branch-lines max-branch-forms
                                             definition-context)
  (list (analyze-body-branch path source-index (cddr elements)
                             max-branch-lines max-branch-forms
                             definition-context)))

(defun clause-branch-diagnostics-for-elements (path source-index elements
                                               max-branch-lines max-branch-forms
                                               definition-context)
  (loop for clause in (rest elements)
        for body = (and (typep clause 'cst:cst)
                        (clause-body clause))
        when body
          collect (analyze-body-branch path source-index body
                                       max-branch-lines
                                       max-branch-forms
                                       definition-context)))

(defun dense-branch-diagnostics-for-cst (path source-index cst
                                         max-branch-lines max-branch-forms
                                         definition-context)
  (let* ((elements (cst-elements cst))
         (head (and elements (cst:raw (first elements)))))
    (remove nil
            (cond ((null elements)
                   '())
                  ((eq head 'if)
                   (if-branch-diagnostics-for-elements path
                                                       source-index
                                                       elements
                                                       max-branch-lines
                                                       max-branch-forms
                                                       definition-context))
                  ((member head '(when unless) :test #'eq)
                   (body-branch-diagnostics-for-elements path
                                                         source-index
                                                         elements
                                                         max-branch-lines
                                                         max-branch-forms
                                                         definition-context))
                  ((member head '(cond case) :test #'eq)
                   (clause-branch-diagnostics-for-elements path
                                                           source-index
                                                           elements
                                                           max-branch-lines
                                                           max-branch-forms
                                                           definition-context))
                  (t
                   '())))))

(defun analyze-inline-call-chain (path source-index cst max-inline-call-depth
                                  depth-cache definition-context)
  (labels ((chain-depth (node)
             (or (gethash node depth-cache)
                 (setf (gethash node depth-cache)
                       (if (ordinary-call-cst-p node)
                           (let ((nested (direct-nested-ordinary-call node)))
                             (if nested
                                 (1+ (chain-depth nested))
                                 1))
                           0)))))
    (when (ordinary-call-cst-p cst)
      (let* ((nested (direct-nested-ordinary-call cst))
             (depth (chain-depth cst))
             (nested-depth (if nested
                               (chain-depth nested)
                               0)))
        (when (and (> depth max-inline-call-depth)
                   (<= nested-depth max-inline-call-depth))
          (make-inline-call-chain-diagnostic path
                                             (cst-span source-index cst)
                                             depth
                                             max-inline-call-depth
                                             :definition-context
                                             definition-context))))))

(defun append-form-diagnostics (diagnostics path source-index forms
                                definition-length-warning-threshold
                                definition-length-error-threshold
                                nesting-depth-warning-threshold
                                nesting-depth-error-threshold)
  (nconc diagnostics
         (definition-length-diagnostics-for-forms
          path
          source-index
          forms
          definition-length-warning-threshold
          definition-length-error-threshold)
         (nesting-depth-diagnostics-for-forms
          path
          source-index
          forms
          nesting-depth-warning-threshold
          nesting-depth-error-threshold)))

(defun maybe-push-inline-call-diagnostic (diagnostics path source-index node
                                          max-inline-call-depth depth-cache
                                          definition-context)
  (let ((inline-diagnostic
          (analyze-inline-call-chain path source-index node
                                     max-inline-call-depth
                                     depth-cache
                                     definition-context)))
    (when inline-diagnostic
      (push inline-diagnostic diagnostics)))
  diagnostics)

(defun walk-form-diagnostics (diagnostics path source-index node
                              max-branch-lines max-branch-forms
                              max-inline-call-depth depth-cache
                              definition-context)
  (when (typep node 'cst:cst)
    (setf diagnostics
          (nconc (dense-branch-diagnostics-for-cst path source-index
                                                   node
                                                   max-branch-lines
                                                   max-branch-forms
                                                   definition-context)
                 diagnostics))
    (setf diagnostics
          (maybe-push-inline-call-diagnostic diagnostics
                                             path
                                             source-index
                                             node
                                             max-inline-call-depth
                                             depth-cache
                                             definition-context))
    (dolist (child (cst-children-for-walk node))
      (setf diagnostics
            (walk-form-diagnostics diagnostics
                                   path
                                   source-index
                                   child
                                   max-branch-lines
                                   max-branch-forms
                                   max-inline-call-depth
                                   depth-cache
                                   definition-context))))
  diagnostics)

(defun analyze-parsed-forms (path source-index forms
                             &key
                               (definition-length-warning-threshold
                                +default-definition-length-warning-threshold+)
                               (definition-length-error-threshold
                                +default-definition-length-error-threshold+)
                               (nesting-depth-warning-threshold
                                +default-nesting-depth-warning-threshold+)
                               (nesting-depth-error-threshold
                                +default-nesting-depth-error-threshold+)
                               (max-branch-lines +default-max-branch-lines+)
                               (max-branch-forms +default-max-branch-forms+)
                               (max-inline-call-depth
                                +default-max-inline-call-depth+))
  (let ((diagnostics '())
        (depth-cache (make-hash-table :test #'eq)))
    (setf diagnostics
          (append-form-diagnostics diagnostics
                                   path
                                   source-index
                                   forms
                                   definition-length-warning-threshold
                                   definition-length-error-threshold
                                   nesting-depth-warning-threshold
                                   nesting-depth-error-threshold))
    (dolist (form forms)
      (let* ((cst (parsed-form-cst form))
             (definition-context (definition-context-for-cst source-index cst)))
        (setf diagnostics
              (walk-form-diagnostics diagnostics
                                     path
                                     source-index
                                     cst
                                     max-branch-lines
                                     max-branch-forms
                                     max-inline-call-depth
                                     depth-cache
                                     definition-context))))
    (sort-diagnostics diagnostics)))
