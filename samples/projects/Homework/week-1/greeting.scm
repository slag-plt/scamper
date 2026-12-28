; Week 1: strings and functions.

;;; (greet name) -> string?
;;;   name : string?
;;; Returns a greeting for `name`.
(define greet
  (lambda (name)
    (string-append "Hello, " name "!")))

(greet "Ada")
(map greet (list "Grace" "Alan"))
