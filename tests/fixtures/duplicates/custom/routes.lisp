(in-package #:web)

(define-route "/login" ()
  "login page")

(define-route "/login" (:method :post :public t)
  "log in")

(define-route "/login" (:public t)
  "replaces the GET route above")

(define-tab kanban (:title "Kanban")
  "board")

(define-tab kanban (:title "Board")
  "another board")
