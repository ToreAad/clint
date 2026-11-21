;;; Test definitions are roots and assertions add no level (backlog 019):
;;; every path below is at most four levels of logic, so this file is clean
;;; even under the strict profile.

(test parses-a-single-header
  "Docstrings are skipped."
  (is (equal '("Host" "example.org")
             (split-header (normalize-line (read-raw-line "Host: example.org"))))))

(test (rejects-empty-input :suite parser-suite)
  (signals parse-error (parse-request (make-string-input-stream "")))
  (is-true (null (find-header "Host" (parse-headers (list ""))))))

(def-test counts-every-item (:suite parser-suite :depends-on (parses-a-single-header))
  (is-every equal
    (4 (length (items (make-order :items (list 1 2 3 4)))))))

(define-test parachute-checks
  :parent parser-suite
  (is = 3 (length (remove nil (list 1 nil 2 3))))
  (true (every #'plusp (list 1 2)))
  (false (find 0 (mapcar #'abs (list 1 2)))))

(deftest rove-checks
  (testing "nested testing groups add no level"
    (ok (string= "a" (string-downcase (symbol-name (intern "A")))))
    (ng (search "b" (string-downcase (princ-to-string 'abc)) :start2 2))))
