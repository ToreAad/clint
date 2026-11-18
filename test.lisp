(require :asdf)
(load "clint.asd")
(asdf:load-system "fiveam") ; found via Qlot or Nix alike

(handler-case
    (progn
      (asdf:test-system "clint")
      (sb-ext:exit :code 0))
  (error (condition)
    (format *error-output* "~&Test run failed: ~A~%" condition)
    (finish-output *error-output*)
    (sb-ext:exit :code 1)))
