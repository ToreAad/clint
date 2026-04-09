(require :asdf)
(load "clint.asd")
(asdf:load-system "clint")

(sb-ext:exit :code (clint:main))
