(declaim (optimize (speed 1) (debug 3) (safety 3) (space 1)))

(require :asdf)
(load "clint.asd")
(asdf:load-system "clint/debug" :force t)

(clint/debug:install-debug-runtime)

(sb-ext:exit :code (clint:main))
