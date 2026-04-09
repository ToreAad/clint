(declaim (optimize (speed 1) (debug 3) (safety 3) (space 1)))

(require :asdf)
(load "clint.asd")
(asdf:load-system "clint/debug" :force t)

(let ((port (clint:start-dev)))
  (clint/debug:start-dev-server :port port))

(loop (sleep 3600))
