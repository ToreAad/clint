(in-package #:clint/analyzer)

(defparameter +default-max-branch-lines+ 12)
(defparameter +default-max-branch-forms+ 8)
(defparameter +default-max-inline-call-depth+ 3)

(defparameter +dense-branch-rule-id+ "dense-branch")
(defparameter +inline-call-chain-rule-id+ "inline-call-chain")

(defparameter +quoted-head-symbols+
  (list 'quote
        'function
        'eclector.reader:quasiquote))

(defparameter +ordinary-structural-head-symbols+
  (list 'block
        'case
        'catch
        'cond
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
        'eclector.reader:quasiquote
        'eclector.reader:unquote
        'eclector.reader:unquote-splicing))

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

(defun direct-nested-ordinary-call (cst)
  (let* ((elements (cst-elements cst))
         (arguments (rest elements))
         (nested-calls (remove-if-not #'ordinary-call-cst-p arguments)))
    (when (= (length nested-calls) 1)
      (first nested-calls))))

(defun make-dense-branch-diagnostic (path span measured-lines measured-forms
                                     max-branch-lines max-branch-forms)
  (make-analysis-diagnostic
   :path path
   :span span
   :severity :warning
   :rule-id +dense-branch-rule-id+
   :message "branch body is dense; consider moving branch logic into a named helper"
   :explanation nil
   :suggestion nil
   :measured (list :lines measured-lines :forms measured-forms)
   :threshold (list :lines max-branch-lines :forms max-branch-forms)))

(defun make-inline-call-chain-diagnostic (path span measured-depth
                                          max-inline-call-depth)
  (make-analysis-diagnostic
   :path path
   :span span
   :severity :warning
   :rule-id +inline-call-chain-rule-id+
   :message "expression chains multiple transformations inline; consider naming intermediate results"
   :explanation nil
   :suggestion nil
   :measured (list :depth measured-depth)
   :threshold (list :depth max-inline-call-depth)))

(defun maybe-dense-branch-diagnostic (path span forms-count lines-count
                                      max-branch-lines max-branch-forms)
  (when (and span
             (or (> forms-count max-branch-forms)
                 (> lines-count max-branch-lines)))
    (make-dense-branch-diagnostic path span forms-count lines-count
                                  max-branch-lines max-branch-forms)))

(defun if-branch-form-count (branch-cst)
  (if (and (typep branch-cst 'cst:cst)
           (let ((elements (cst-elements branch-cst)))
             (and elements
                  (eq 'progn (cst:raw (first elements))))))
      (length (rest (cst-elements branch-cst)))
      1))

(defun analyze-if-branch (path source-index branch-cst
                          max-branch-lines max-branch-forms)
  (let* ((span (cst-span source-index branch-cst))
         (forms-count (if-branch-form-count branch-cst))
         (lines-count (span-line-count span)))
    (when lines-count
      (maybe-dense-branch-diagnostic path span forms-count lines-count
                                     max-branch-lines max-branch-forms))))

(defun body-span (source-index body-csts)
  (when body-csts
    (source-range-combined-span source-index
                                (cst:source (first body-csts))
                                (cst:source (car (last body-csts))))))

(defun analyze-body-branch (path source-index body-csts
                            max-branch-lines max-branch-forms)
  (when body-csts
    (let* ((span (body-span source-index body-csts))
           (forms-count (length body-csts))
           (lines-count (span-line-count span)))
      (when lines-count
        (maybe-dense-branch-diagnostic path span forms-count lines-count
                                       max-branch-lines max-branch-forms)))))

(defun clause-body (clause-cst)
  (let ((elements (cst-elements clause-cst)))
    (when elements
      (rest elements))))

(defun dense-branch-diagnostics-for-cst (path source-index cst
                                         max-branch-lines max-branch-forms)
  (let* ((elements (cst-elements cst))
         (head (and elements (cst:raw (first elements)))))
    (remove nil
            (cond ((null elements)
                   '())
                  ((eq head 'if)
                   (list (when (>= (length elements) 3)
                           (analyze-if-branch path source-index (third elements)
                                              max-branch-lines max-branch-forms))
                         (when (>= (length elements) 4)
                           (analyze-if-branch path source-index (fourth elements)
                                              max-branch-lines max-branch-forms))))
                  ((member head '(when unless) :test #'eq)
                   (list (analyze-body-branch path source-index (cddr elements)
                                              max-branch-lines max-branch-forms)))
                  ((member head '(cond case) :test #'eq)
                   (loop for clause in (rest elements)
                         for body = (and (typep clause 'cst:cst)
                                         (clause-body clause))
                         when body
                           collect (analyze-body-branch path source-index body
                                                        max-branch-lines
                                                        max-branch-forms)))
                  (t
                   '())))))

(defun analyze-inline-call-chain (path source-index cst max-inline-call-depth
                                  depth-cache)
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
                                             max-inline-call-depth))))))

(defun analyze-parsed-forms (path source-index forms
                             &key
                               (max-branch-lines +default-max-branch-lines+)
                               (max-branch-forms +default-max-branch-forms+)
                               (max-inline-call-depth
                                +default-max-inline-call-depth+))
  (let ((diagnostics '())
        (depth-cache (make-hash-table :test #'eq)))
    (labels ((walk (node)
               (when (typep node 'cst:cst)
                 (setf diagnostics
                       (nconc (dense-branch-diagnostics-for-cst path source-index
                                                               node
                                                               max-branch-lines
                                                               max-branch-forms)
                              diagnostics))
                 (let ((inline-diagnostic
                         (analyze-inline-call-chain path source-index node
                                                    max-inline-call-depth
                                                    depth-cache)))
                   (when inline-diagnostic
                     (push inline-diagnostic diagnostics)))
                 (dolist (child (cst-children-for-walk node))
                   (walk child)))))
      (dolist (form forms)
        (walk (parsed-form-cst form))))
    (sort-diagnostics diagnostics)))
