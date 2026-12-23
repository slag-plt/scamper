;;; Sections: a procedure with some of its arguments filled in ahead of time.
;;; Each name has one letter per argument of the procedure: a `v` is a value you give now, and a `*` is an argument the result takes. For example, `(Sf*v - 1)` is a procedure that subtracts `1` from its argument.

;;; (Sf*v f x2) -> procedure?
;;;  f : procedure?
;;;   that takes two arguments
;;;  x2 : any
;;; Returns `(lambda (x1) (f x1 x2))`. `((Sf*v - 1) 10)` is `9`. The same as `r-s`.
;;; @category function composition, r-s, Sfv*
(define-export Sf*v
  (lambda (f x2)
    (lambda (x1) (f x1 x2))))

;;; (Sfv* f x1) -> procedure?
;;;  f : procedure?
;;;   that takes two arguments
;;;  x1 : any
;;; Returns `(lambda (x2) (f x1 x2))`. `((Sfv* - 1) 10)` is `-9`. The same as `l-s`.
;;; @category function composition, l-s, Sf*v
(define-export Sfv*
  (lambda (f x1)
    (lambda (x2) (f x1 x2))))

;;; (Sf*vv f x2 x3) -> procedure?
;;;  f : procedure?
;;;   that takes three arguments
;;;  x2 : any
;;;  x3 : any
;;; Returns `(lambda (x1) (f x1 x2 x3))`. `((Sf*vv substring 1 3) "abcd")` is `"bc"`.
;;; @category function composition, Sfv*v, Sfvv*, Sf**v, Sf*v*, Sfv**
(define-export Sf*vv
  (lambda (f x2 x3)
    (lambda (x1) (f x1 x2 x3))))

;;; (Sfv*v f x1 x3) -> procedure?
;;;  f : procedure?
;;;   that takes three arguments
;;;  x1 : any
;;;  x3 : any
;;; Returns `(lambda (x2) (f x1 x2 x3))`. `((Sfv*v substring "abcd" 3) 1)` is `"bc"`.
;;; @category function composition, Sf*vv, Sfvv*, Sf**v, Sf*v*, Sfv**
(define-export Sfv*v
  (lambda (f x1 x3)
    (lambda (x2) (f x1 x2 x3))))

;;; (Sfvv* f x1 x2) -> procedure?
;;;  f : procedure?
;;;   that takes three arguments
;;;  x1 : any
;;;  x2 : any
;;; Returns `(lambda (x3) (f x1 x2 x3))`. `((Sfvv* substring "abcd" 1) 3)` is `"bc"`.
;;; @category function composition, Sf*vv, Sfv*v, Sf**v, Sf*v*, Sfv**
(define-export Sfvv*
  (lambda (f x1 x2)
    (lambda (x3) (f x1 x2 x3))))

;;; (Sf**v f x3) -> procedure?
;;;  f : procedure?
;;;   that takes three arguments
;;;  x3 : any
;;; Returns `(lambda (x1 x2) (f x1 x2 x3))`. `((Sf**v substring 3) "abcd" 1)` is `"bc"`.
;;; @category function composition, Sf*vv, Sfv*v, Sfvv*, Sf*v*, Sfv**
(define-export Sf**v
  (lambda (f x3)
    (lambda (x1 x2) (f x1 x2 x3))))

;;; (Sf*v* f x2) -> procedure?
;;;  f : procedure?
;;;   that takes three arguments
;;;  x2 : any
;;; Returns `(lambda (x1 x3) (f x1 x2 x3))`. `((Sf*v* substring 1) "abcd" 3)` is `"bc"`.
;;; @category function composition, Sf*vv, Sfv*v, Sfvv*, Sf**v, Sfv**
(define-export Sf*v*
  (lambda (f x2)
    (lambda (x1 x3) (f x1 x2 x3))))

;;; (Sfv** f x1) -> procedure?
;;;  f : procedure?
;;;   that takes three arguments
;;;  x1 : any
;;; Returns `(lambda (x2 x3) (f x1 x2 x3))`. `((Sfv** substring "abcd") 1 3)` is `"bc"`.
;;; @category function composition, Sf*vv, Sfv*v, Sfvv*, Sf**v, Sf*v*
(define-export Sfv**
  (lambda (f x1)
    (lambda (x2 x3) (f x1 x2 x3))))
