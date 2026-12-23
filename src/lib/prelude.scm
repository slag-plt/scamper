;;; The Scamper core library

;;; (apply f args) -> any?
;;;  f : procedure?
;;;  args : list?
;;; Calls `f` with the elements of `args` as its arguments, so
;;; `(apply + (list 1 2 3))` is `(+ 1 2 3)`.
;;; @category function
(define-export apply (js-var "prelude_apply"))

;;; (with-handler handler thunk) -> any?
;;;  handler : procedure?
;;;  thunk : procedure?
;;; Runs `(thunk)`. Returns its value if it completes normally; if it raises an
;;; error, calls `(handler msg)` with the error's message string and returns that
;;; instead. `handler`/`thunk` being procedures is enforced by this contract,
;;; which runs before the handler is installed.
;;; @category function
(define-export with-handler (js-var "prelude_withHandler"))

;;; (error msg) -> any?
;;;  msg : string?
;;; Raises a runtime error reporting `msg`, stopping the program unless a
;;; `with-handler` is waiting for it. It never returns a value. R7RS allows
;;; extra values after the message, which Scamper does not: it shows only the
;;; message, so accepting more would silently drop them.
;;; @category function, with-handler
(define-export error (js-var "prelude_error"))

;;; (equal? v1 v2) -> boolean?
;;;  v1 : any
;;;  v2 : any
;;; Returns `#t` if and only if `v1` and `v2` are structurally equal, i.e. they
;;; are built the same way out of equal parts. Two separately created vectors
;;; holding the same elements are `equal?`; use `eqv?` to ask the sharper
;;; question of whether they are the very same vector.
;;; @category predicates, eq?, eqv?
(define-export equal? (js-var "prelude_equalQ"))

;;; (eqv? v1 v2) -> boolean?
;;;  v1 : any
;;;  v2 : any
;;; Returns `#t` if and only if `v1` and `v2` are the same value: the same
;;; vector, map, or reference cell rather than merely equal ones, and otherwise
;;; the same number, string, character, or boolean. So `(eqv? (ref 1) (ref 1))`
;;; is `#f` while `equal?` of the two is `#t`. Unlike R7RS, `2` and `2.0` are
;;; `eqv?` (Scamper has no exactness) and so are `0` and `-0`; `(sqrt -1)` is
;;; not `eqv?` to itself, matching `=` and `equal?`.
;;; @category predicates, eq?, equal?
(define-export eqv? (js-var "prelude_eqvQ"))

;;; (eq? v1 v2) -> boolean?
;;;  v1 : any
;;;  v2 : any
;;; An alias for `(eqv? v1 v2)`. R7RS allows `eq?` to draw finer distinctions
;;; than `eqv?`, but Scamper represents values so that there are none to draw,
;;; so the two always agree here.
;;; @category predicates, eqv?, equal?
(define-export eq? (js-var "prelude_eqvQ"))

;;; (number? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is a number.
;;; @category math, comparator, typecheck, predicates, even?, integer?, negative?, odd?, positive?, real?, zero?
(define-export number? (js-var "prelude_numberQ"))

;;; (real? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is a real number.
;;; @category math, comparator, typecheck, predicates, even?, integer?, negative?, number?, odd?, positive?, zero?
(define-export real? (js-var "prelude_realQ"))

;;; (integer? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is an integer.
;;; @category math, comparator, typecheck, predicates, boolean?, char?, string?, even?, negative?, nonnegative-integer?, number?, odd?, positive?, positive-integer?, real?, zero?
(define-export integer? (js-var "prelude_integerQ"))

;;; (nonnegative-integer? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is an integer that is zero or greater, i.e., a
;;; possible size or length.
;;; @category math, typecheck, predicates, integer?, negative?, positive?, positive-integer?, zero?, make-list, make-string, make-vector
(define-export nonnegative-integer? (js-var "prelude_nonnegativeIntegerQ"))

;;; (positive-integer? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is an integer that is greater than zero, i.e.,
;;; a possible count of things to choose from.
;;; @category math, typecheck, predicates, integer?, negative?, nonnegative-integer?, positive?, zero?, random
(define-export positive-integer? (js-var "prelude_positiveIntegerQ"))

;;; (nan? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is the number `NaN`.
;;; @category math, comparator, typecheck, predicates, min, max, >=, >, <=, <, = 
(define-export nan? (js-var "prelude_nanQ"))

;;; (< v1 v2 & v3) -> boolean?
;;;  v1 : number?
;;;  v2 : number?
;;;  v3 : number?
;;; Returns `#t` if and only `v1`, `v2`, ... are strictly increasing.
;;; @category math, comparator, min, max, nan?, >=, >, <=, =
(define-export < (js-var "prelude_lt"))

;;; (<= v1 v2 & v3) -> boolean?
;;;  v1 : number?
;;;  v2 : number?
;;;  v3 : number?
;;; Returns `#t` if and only `v1`, `v2`, ... are non-decreasing.
;;; @category math, comparator, min, max, nan?, >=, >, <, =
(define-export <= (js-var "prelude_leq"))

;;; (> v1 v2 & v3) -> boolean?
;;;  v1 : number?
;;;  v2 : number?
;;;  v3 : number?
;;; Returns `#t` if and only `v1`, `v2`, ... are strictly decreasing.
;;; @category math, comparator, min, max, nan?, >=, <=, <, =
(define-export > (js-var "prelude_gt"))

;;; (>= v1 v2 & v3) -> boolean?
;;;  v1 : number?
;;;  v2 : number?
;;;  v3 : number?
;;; Returns `#t` if and only `v1`, `v2`, ... are non-increasing.
;;; @category math, comparator, min, max, nan?, >, <=, <, =
(define-export >= (js-var "prelude_geq"))

;;; (= v1 v2 & v3) -> boolean?
;;;  v1 : number?
;;;  v2 : number?
;;;  v3 : number?
;;; Returns `#t` if and only `v1`, `v2`, ... are all equal.
;;; @category math, comparator, min, max, nan?, >=, >, <=, <
(define-export = (js-var "prelude_eq"))

;;; (=-eps n) -> procedure?
;;;  n : number?
;;; Returns a function that takes two numbers `x` and `y` as input returns `#t` if `|x - y| < n`.
;;; @category function composition, all-of, any-of, compose, o, |>
(define-export =-eps (js-var "prelude_equalsEps"))

;;; (zero? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is zero.
;;; @category comparator, math, predicates, typecheck, even?, integer?, negative?, number?, odd?, positive?, real?
(define-export zero? (js-var "prelude_zeroQ"))

;;; (positive? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is positive.
;;; @category math, comparator, typecheck, predicates, even?, integer?, negative?, nonnegative-integer?, number?, odd?, positive-integer?, real?, zero?
(define-export positive? (js-var "prelude_positiveQ"))

;;; (negative? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is negative.
;;; @category math, comparator, typecheck, predicates, even?, integer?, nonnegative-integer?, number?, odd?, positive?, positive-integer?, real?, zero?
(define-export negative? (js-var "prelude_negativeQ"))

;;; (odd? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is odd.
;;; @category math, comparator, typecheck, predicates, even?, integer?, negative?, number?, positive?, real?, zero?
(define-export odd? (js-var "prelude_oddQ"))

;;; (even? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is even.
;;; @category math, comparator, predicates, integer?, negative?, number?, odd?, positive?, real?, zero?
(define-export even? (js-var "prelude_evenQ"))

;;; (max v1 & v) -> number?
;;;  v1 : number?
;;;  v : number?
;;; Returns the maximum of the given numbers.
;;; @category math, comparator, min, nan?, >=, >, <=, <, =
(define-export max (js-var "prelude_max"))

;;; (min v1 & v) -> number?
;;;  v1 : number?
;;;  v : number?
;;; Returns the minimum of the given numbers.
;;; @category math, comparator, max, nan?, >=, >, <=, <, =
(define-export min (js-var "prelude_min"))

;;; (+ & v1) -> number?
;;;  v1 : number?
;;; Returns the sum of `v1`, `v2`, ... .
;;; @category math, algebra, -, *, /, modulo, quotient, remainder 
(define-export + (js-var "prelude_plus"))

;;; (- v1 & v2) -> number?
;;;  v1 : number?
;;;  v2 : number?
;;; Returns the difference of `v1`, `v2`, ... . Given `v1` alone, returns its
;;; additive inverse, so `(- 5)` is `-5`.
;;; @category math, algebra, +, *, /, modulo, quotient, remainder
(define-export - (js-var "prelude_minus"))

;;; (* & v1) -> number?
;;;  v1 : number?
;;; Returns the product of `v1`, `v2`, ... .
;;; @category math, algebra, +, -, /, modulo, quotient, remainder
(define-export * (js-var "prelude_times"))

;;; (/ v1 & v2) -> number?
;;;  v1 : number?
;;;  v2 : number?
;;; Returns the quotient of `v1`, `v2`, ... . Given `v1` alone, returns its
;;; reciprocal, so `(/ 4)` is `0.25`.
;;; @category math, algebra, +, -, *, modulo, quotient, remainder
(define-export / (js-var "prelude_div"))

;;; (add1 n) -> number?
;;;  n : number?
;;; Returns `n` plus one.
;;; @category math, algebra, sub1, increment, decrement
(define-export add1 (lambda (n) (+ n 1)))

;;; (sub1 n) -> number?
;;;  n : number?
;;; Returns `n` minus one.
;;; @category math, algebra, add1, increment, decrement
(define-export sub1 (lambda (n) (- n 1)))

;;; (increment n) -> number?
;;;  n : number?
;;; Returns `n` plus one. The same as `add1`.
;;; @category math, algebra, add1, sub1, decrement
(define-export increment (lambda (n) (+ n 1)))

;;; (decrement n) -> number?
;;;  n : number?
;;; Returns `n` minus one. The same as `sub1`.
;;; @category math, algebra, add1, sub1, increment
(define-export decrement (lambda (n) (- n 1)))

;;; (abs v) -> number?
;;;  v : number?
;;; Returns the absolute value of `v`.
;;; @category math, algebra, ceiling, floor, round, truncate
(define-export abs (js-var "prelude_abs"))

;;; (quotient v1 v2) -> number?
;;;  v1 : integer?
;;;  v2 : integer?
;;; Returns the quotient of `v1` and `v2`, _i.e._, the whole number part of `v1 / v2`.
;;; @category math, algebra, +, -, *, /, modulo, remainder
(define-export quotient (js-var "prelude_quotient"))

;;; (remainder v1 v2) -> number?
;;;  v1 : integer?
;;;  v2 : integer?
;;; Returns the remainder of `v1` and `v2`, _i.e._, the remainder of `v1 / v2`.
;;; @category math, algebra, +, -, *, /, modulo, quotient
(define-export remainder (js-var "prelude_remainder"))

;;; (modulo v1 v2) -> number?
;;;  v1 : number?
;;;  v2 : number?
;;; Returns `k = n - d * q` where `q` is the integer such that `k` has the same sign as the divisor `d` while being as close to 0 as possible. (Source: [MDN docs](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Operators/Remainder).)
;;; @category math, algebra, +, -, *, /, quotient, remainder
(define-export modulo (js-var "prelude_modulo"))

;;; (floor v) -> integer?
;;;  v : number?
;;; Returns the largest integer less than or equal to `v`.
;;; @category math, algebra, abs, ceiling, round, truncate
(define-export floor (js-var "prelude_floor"))

;;; (ceiling v) -> integer?
;;;  v : number?
;;; Returns the smallest integer greater than or equal to `v`.
;;; @category math, algebra, abs, floor, round, truncate
(define-export ceiling (js-var "prelude_ceiling"))

;;; (truncate v) -> integer?
;;;  v : number?
;;; Returns the integer closest to `v` less than or equal to `v`.
;;; @category math, algebra, abs, ceiling, floor, round
(define-export truncate (js-var "prelude_truncate"))

;;; (round v) -> integer?
;;;  v : number?
;;; Returns the integer closest to `v`.
;;; @category math, algebra, abs, ceiling, floor, truncate
(define-export round (js-var "prelude_round"))

;;; (sqr v) -> number?
;;;  v : number?
;;; Returns the square of `v`.
;;; @category math, algebra, exp, expt, sqrt, log
(define-export sqr (js-var "prelude_sqr"))

;;; (sqrt v) -> number?
;;;  v : number?
;;; Returns the square root of `v`.
;;; @category math, algebra, exp, expt, sqr, log
(define-export sqrt (js-var "prelude_sqrt"))

;;; (expt x y) -> number?
;;;  x : number?
;;;  y : number?
;;; Returns `x` raised to the power of `y`.
;;; @category math, algebra, exp, sqr, sqrt, log  
(define-export expt (js-var "prelude_expt"))

;;; (number->string v) -> string?
;;;  v : number?
;;; Returns the string representation of `v`.
;;; @category string, char->integer, digit-value, integer->char, string->number
(define-export number->string (js-var "prelude_numberToString"))

;;; (value->string v) -> string?
;;;  v : any
;;; Returns `v` as text, written as Scheme code where it can be. So a string comes back in quotes: `(value->string "a")` is `"\"a\""`.
;;; @category string, number->string, list->string, vector->string, string-append
(define-export value->string (js-var "prelude_valueToString"))

;;; (string->number s [radix]) -> number?
;;;  s : string?
;;;  radix : integer?
;;;   the base `s` is written in, from 2 to 36; defaults to 10
;;; Returns the number denoted by `s`, or `#f` if `s`
;;; does not denote a number. In a base other than 10, only whole numbers are
;;; read, so `s` written with a decimal point gives `#f`.
;;; @category string, number->string, string->list, string->words, string->vector, char->integer, digit-value, integer->char
(define-export string->number (js-var "prelude_stringToNumber"))

;;; (exp v) -> number?
;;;  v : number?
;;; Returns the exponential of `v`.
;;; @category math, algebra, expt, sqr, sqrt, log
(define-export exp (js-var "prelude_exp"))

;;; (log v) -> number?
;;;  v : number?
;;; Returns the natural logarithm of `v`.
;;; @category math, algebra, exp, expt, sqr, sqrt
(define-export log (js-var "prelude_log"))

;;; (sin v) -> number?
;;;  v : number?
;;; Returns the sine of `v`.
;;; @category math, trigonometry, acos, asin, atan, cos, tan, pi, π  
(define-export sin (js-var "prelude_sin"))

;;; (cos v) -> number?
;;;  v : number?
;;; Returns the cosine of `v`.
;;; @category math, trigonometry, acos, asin, atan, sin, tan, pi, π  
(define-export cos (js-var "prelude_cos"))

;;; (tan v) -> number?
;;;  v : number?
;;; Returns the tangent of `v`.
;;; @category math, trigonometry, acos, asin, atan, cos, sin, pi, π  
(define-export tan (js-var "prelude_tan"))

;;; (asin v) -> number?
;;;  v : number?
;;; Returns the arc sine of `v`.
;;; @category math, trigonometry, acos, atan, cos, sin, tan, pi, π  
(define-export asin (js-var "prelude_asin"))

;;; (acos v) -> number?
;;;  v : number?
;;; Returns the arc cosine of `v`.
;;; @category math, trigonometry, asin, atan, cos, sin, tan, pi, π  
(define-export acos (js-var "prelude_acos"))

;;; (atan v) -> number?
;;;  v : number?
;;; Returns the arc tangent of `v`.
;;; @category math, trigonometry, acos, asin, cos, sin, tan, pi, π  
(define-export atan (js-var "prelude_atan"))

;;; (not v) -> boolean?
;;;  v : boolean?
;;; Returns `#t` if and only `v` is `#f`.
;;; @category boolean/logic, and, nand, nor, xor, or, true?, false?
(define-export not (js-var "prelude_not"))

;;; (boolean? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is a boolean.
;;; @category typecheck, boolean/logic, predicates, char?, string?, integer?, true?, false?
(define-export boolean? (js-var "prelude_booleanQ"))

;;; (true? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is `#t`. Equivalent to `(equal? v #t)`.
;;; @category boolean/logic, predicates, boolean?, false?, not
(define-export true? (js-var "prelude_trueQ"))

;;; (false? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is `#f`. Equivalent to `(equal? v #f)`; unlike `not`, it accepts any value.
;;; @category boolean/logic, predicates, boolean?, true?, not
(define-export false? (js-var "prelude_falseQ"))

;;; (nand & v1) -> boolean?
;;;  v1 : boolean?
;;; Equivalent to `(not (and v1 v2 ...))`.
;;; @category boolean/logic, and, nor, not, xor, or
(define-export nand (js-var "prelude_nand"))

;;; (nor & v1) -> boolean?
;;;  v1 : boolean?
;;; Equivalent to `(not (or v1 v2 ...))`.
;;; @category boolean/logic, and, nand, not, xor, or
(define-export nor (js-var "prelude_nor"))

;;; (implies v1 v2) -> boolean?
;;;  v1 : boolean?
;;;  v2 : boolean?
;;; Equivalent to `(if v1 v2 #t)`.
;;; @category boolean/logic, predicates
(define-export implies (js-var "prelude_implies"))

;;; (xor v1 v2) -> boolean?
;;;  v1 : boolean?
;;;  v2 : boolean?
;;; Equivalent to `(or (and v1 (not v2)) (and (not v1) v2))`.
;;; @category boolean/logic, and, nand, nor, not, or
(define-export xor (js-var "prelude_xor"))

;;; (any-of & f1) -> procedure?
;;;  f1 : procedure?
;;;   that takes a value as input and returns a boolean.
;;; Returns a unary function that returns `#t` if and only one of `f1`, `f2`, ... is `#t` for its argument.
;;; @category function composition, boolean/logic, all-of, andmap, ormap, compose, =-eps, o, |>
(define-export any-of
  (lambda (& fs)
    (lambda (v)
      (some-satisfy? (lambda (g) (g v)) fs))))

;;; (all-of & f1) -> procedure?
;;;  f1 : procedure?
;;;   that takes a value as input and returns a boolean.
;;; Returns a unary function that returns `#t` if and only all of `f1`, `f2`, ... are `#t` for its argument.
;;; @category function composition, boolean/logic, any-of, andmap, ormap, compose, =-eps, o, |>
(define-export all-of
  (lambda (& fs)
    (lambda (v)
      (all-satisfy? (lambda (g) (g v)) fs))))

;;; (non pred?) -> procedure?
;;;  pred? : procedure?
;;;   that takes a value as input and returns a boolean.
;;; Returns a unary function that returns `#t` if and only if `pred?` is `#f` for its argument. It is an error if `pred?` answers anything but a boolean.
;;; @category function composition, boolean/logic, predicates, all-of, any-of, not, compose, o
;; N.B., applying `not` here reaches it *behind* its contract, since a library
;; definition that names a sibling at top level gets the value the wrapper
;; wraps (#553/#476). `prelude_not` is guarded for that reason -- see the note
;; there -- and is listed on the surface that
;; library-native-bypass-surface.test.ts pins.
(define-export non
  (lambda (pred?)
    (lambda (v)
      (not (pred? v)))))

;;; (pair? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is a pair.
;;; @category typecheck, predicates, list?, null?, procedure?, function?, ref?, rex?, vector?, void?
(define-export pair? (js-var "prelude_pairQ"))

;;; (list-of p) -> procedure?
;;;  p : procedure?
;;;   returns `#t` if its argument is of the desired type
;;; Returns a new predicate that tests whether its argument is a list of elements that satisfy the predicate `p`.
;;; @category list, function composition, association list, vector-of, andmap, apply, filter, fold, fold-left, fold-right, for-range, map, ormap, reduce, reduce-right
(define-export list-of
  (lambda (p)
    (lambda (l)
      (and (list? l) (all-satisfy? p l)))))

;;; (vector-of p) -> procedure?
;;;  p : procedure?
;;;   returns `#t` if its argument is of the desired type
;;; Returns a new predicate that tests whether its argument is a vector of elements that satisfy the predicate `p`.
;;; @category vectors, function composition, predicates, list-of, all-of, any-of, vector-filter, vector-map
(define-export vector-of
  (lambda (p)
    (lambda (v)
      (and (vector? v) (all-satisfy? p (vector->list v))))))

;; N.B., deliberately plain Scamper (not js-var-backed): the contract-check
;; codegen (contract.ts) needs to call an arbitrary predicate -- possibly a
;; user-defined closure -- once per element of a variadic argument's
;; collected rest-list, and JS code can no longer call back into Scamper
;; (Closure.call/callScamperFn are both disabled). Written in Scamper, the
;; call to pred? is ordinary application, so it works uniformly whether
;; pred? is a closure or a js-var-backed primitive.
;; N.B., left undocumented like "any", for the same reason: it's
;; compiler-support infrastructure, not a documented user-facing binding.
(define-export all-satisfy?
  (lambda (pred? lst)
    (if (null? lst)
        #t
        (if (pred? (car lst))
            (all-satisfy? pred? (cdr lst))
            #f))))

;;; (cons v1 v2) -> list?
;;;  v1 : any
;;;  v2 : list?
;;; Returns a new list with `v1` at the front of the list `v2`.
;;; @category list, list manipulation, association list, car, cdr
(define-export cons (js-var "prelude_cons"))

;;; (pair v1 v2) -> pair?
;;;  v1 : any
;;;  v2 : any
;;; Returns a new pair containing `v1` and `v2`.
;;; @category list, list creation, list, string, regex, vector, void
(define-export pair (js-var "prelude_pair"))

;; N.B., left undocumented, like all-satisfy?: it's contract-support
;; infrastructure (or/p's fold over its predicates), not a user-facing
;; binding. Documenting it would make contract.ts wrap it in a checking
;; lambda whose own checks call all-satisfy? -> car/cdr -> back into the
;; contracted car/cdr, so it MUST stay undocumented to avoid that cycle.
;; Uses match (not car/cdr) to walk the list for the same reason: match
;; decomposes via the runtime's pMatch, so it never reaches contracted car/cdr.
(define-export some-satisfy?
  (lambda (pred? lst)
    (match lst
      [null #f]
      [(cons x rest) (if (pred? x) #t (some-satisfy? pred? rest))])))

;; N.B., or/p combines predicates disjunctively: (or/p p q) is a predicate
;; that holds when p OR q holds. Written in plain Scamper (not a js-var) so
;; that applying each predicate is ordinary Scamper application -- JS code can
;; no longer call back into Scamper (Closure.call/callScamperFn are disabled).
;; Left UNDOCUMENTED for the same reason as some-satisfy?: a docstring would
;; make contract.ts wrap it, and that wrapper's checks would recurse through
;; car/cdr into or/p (which car/cdr's own contract references), re-creating the
;; cycle. Requires at least one predicate: the arglist grammar has no
;; zero-fixed-param rest form, and or/p over no predicates is never needed.
(define-export or/p
  (lambda (first & rest)
    (lambda (x) (some-satisfy? (lambda (p) (p x)) (cons first rest)))))

;;; (car v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Returns the first element of `v`.
;;; @category list, list manipulation, association list, cdr, cons
(define-export car (js-var "prelude_car"))

;;; (cdr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Returns the second element of `v`.
;;; @category list, list manipulation, association list, car, cons
(define-export cdr (js-var "prelude_cdr"))

;;; (null? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is the empty list.
;;; @category list, association list, typecheck, predicates, pair?, list?, procedure?, function?, ref?, vector?, void?
(define-export null? (js-var "prelude_nullQ"))

;;; (list? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is a list.
;;; @category list, association list, typecheck, predicates, pair?, null?, procedure?, function?, ref?, rex?, vector?, void?
(define-export list? (js-var "prelude_listQ"))

;;; (nonempty-list? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is a non-empty list.
;;; @category typecheck, predicates, cons?
(define-export nonempty-list? (js-var "prelude_nonemptyListQ"))

;;; (cons? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is a cons cell, _i.e._, a non-empty list. The same test as `nonempty-list?`. A cons cell is not a pair, so use `(any-of pair? cons?)` to ask whether `car` and `cdr` will accept a value.
;;; @category typecheck, predicates, nonempty-list?, pair?, list?, null?, car, cdr
(define-export cons? (js-var "prelude_nonemptyListQ"))

;;; (list & v1) -> list?
;;;  v1 : any
;;; Returns a new list containing `v1`, `v2`, ... .
;;; @category list, list creation, association list, pair, string, regex, vector, void
(define-export list (js-var "prelude_list"))

;;; (make-list n v) -> list?
;;;  n : nonnegative-integer?
;;;  v : any
;;; Returns a new list containing `n` copies of `v`.
;;; @category list, list creation, association list, make-string, make-vector, append, list-drop, list-tail, list-take, nonnegative-integer?, range, reverse, sort
(define-export make-list (js-var "prelude_makeList"))

;;; (length v) -> integer?
;;;  v : list?
;;; Returns the length of `v`.
;;; @category list, list manipulation, index-of, range, string-length, tally, tally-value, vector-length, vector-range, vector-ref 
(define-export length (js-var "prelude_length"))

;;; (append & l1) -> list?
;;;  l1 : list?
;;; Returns a new list containing the elements of lists `l1`, `l2`, ... in sequence.
;;; @category list, list manipulation, list-drop, list-tail, list-take, make-list, range, reverse, sort
(define-export append (js-var "prelude_append"))

;;; (reverse l) -> list?
;;;  l : list?
;;; Returns a new list containing the elements of `l` in reverse order.
;;; @category list, list manipulation, append, list-drop, list-tail, list-take, make-list, make-string, range, sort
(define-export reverse (js-var "prelude_reverse"))

;;; (list-tail l k) -> list?
;;;  l : list?
;;;  k : integer?
;;;   0 <= k <= (length l)
;;; Returns `l` but with the first `k` elements of `l` omitted.
;;; @category list, list manipulation, association list, append, list-drop, list-take, make-list, range, reverse, sort
(define-export list-tail (js-var "prelude_listTail"))

;;; (list-take l k) -> list?
;;;  l : list?
;;;  k : integer?
;;;   0 <= k <= (length l)
;;; Returns a new list containing the first `k` elements of `l`.
;;; @category list, list manipulation, association list, append, list-drop, list-tail, make-list, range, reverse, sort
(define-export list-take (js-var "prelude_listTake"))

;;; (list-drop l k) -> list?
;;;  l : list?
;;;  k : integer?
;;;   0 <= k <= (length l)
;;; An alias for `(list-tail l k)`.
;;; @category list, list manipulation, association list, append, list-tail, list-take, make-list, range, reverse, sort
(define-export list-drop (js-var "prelude_listTail"))

;;; (list-ref l n) -> any
;;;  l : list?
;;;  n : integer?
;;;   0 <= n < (length l)
;;; Returns the `n`th element of `l`.
;;; @category list, association list, assoc-ref, deref, ref, ref-set!, string-ref
(define-export list-ref (js-var "prelude_listRef"))

;;; (index-of v l) -> integer?
;;;  v : any
;;;  l : list?
;;; Returns the index of the first occurrence of `v` in `l` or `-1` if `v` is not in `l`.
;;; @category list, list manipulation, association list, member?, range, string-length, tally, tally-value, vector-length, vector-range, vector-ref
(define-export index-of (js-var "prelude_indexOf"))

;;; (member? v l) -> boolean?
;;;  v : any
;;;  l : list?
;;; Returns `#t` if and only if `v` appears in `l`, compared with `equal?`.
;;; @category list, predicates, assoc-key?, index-of, tally-value
(define-export member? (js-var "prelude_memberQ"))

;;; (assoc-key? k l) -> any
;;;  k : any
;;;  l : list?
;;;   an association list
;;; Returns `#t` if `k` is a key in association list `l`.
;;; @category list, list manipulation, association list, predicates, assoc-ref, assoc-set, member?
(define-export assoc-key? (js-var "prelude_assocKey"))

;;; (assoc-ref k l) -> any
;;;  k : any
;;;  l : list?
;;;   an association list
;;; Returns the value associated with key `k` in association list `l`.
;;; @category list, list manipulation, association list, deref, list-ref, ref, ref-set!, string-ref, assoc-key?
(define-export assoc-ref (js-var "prelude_assocRef"))

;;; (assoc-set k v l) -> list?
;;;  k : any
;;;  v : any
;;;  l : list?
;;;   an association list
;;; Returns a new association list containing the same key-value pairs as `l` except that `k` is associated with `v`.
;;; @category list, list manipulation, association list, assoc-key?, assoc-ref
(define-export assoc-set (js-var "prelude_assocSet"))

;; N.B., internal helper for sort: merges two lists that are each already
;; sorted by lt? into one sorted list, onto `acc`, which holds the elements
;; merged so far in reverse. Tail-recursive (#794) and undocumented for the
;; reasons given above map-onto. Ties favor xs (the left list) to keep sort
;; stable.
(define-export sort-merge
  (lambda (lt? xs ys acc)
    (cond
      [(null? xs) (append (reverse acc) ys)]
      [(null? ys) (append (reverse acc) xs)]
      [(lt? (car ys) (car xs)) (sort-merge lt? xs (cdr ys) (cons (car ys) acc))]
      [else (sort-merge lt? (cdr xs) ys (cons (car xs) acc))])))

;;; (sort l lt?) -> list?
;;;  l : list?
;;;  lt? : procedure?
;;;   returns `#t` if the first arg is less than the second
;;; Returns a new list containing the elements of `l` sorted in ascending order according to the comparison function `lt?`.
;;; @category list, list manipulation, association list, append, list-drop, list-tail, list-take, make-list, make-string, range, reverse
(define-export sort
  (lambda (l lt?)
    (if (<= (length l) 1)
        l
        (let ([mid (quotient (length l) 2)])
          (sort-merge lt?
                      (sort (list-take l mid) lt?)
                      (sort (list-drop l mid) lt?)
                      null)))))

;;; (char? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is a character.
;;; @category typecheck, char, predicates, boolean?, string?, integer?
(define-export char? (js-var "prelude_charQ"))

;;; (digit-value c) -> integer?
;;;  c : char?
;;; Returns the numeric value of `c` if `c` is a decimal digit (0-10), otherwise raises an error.
;;; @category typecheck, char, char->integer, integer->char, number->string, string->number
(define-export digit-value (js-var "prelude_digitalValue"))

;;; (char->integer c) -> integer?
;;;  c : char?
;;; Returns the codepoint value of character `c`.
;;; @category char, digit-value, integer->char, number->string, string->number
(define-export char->integer (js-var "prelude_charToInteger"))

;;; (integer->char n) -> char?
;;;  n : integer?
;;; Returns the character with codepoint value `n`.
;;; @category char, char->integer, digit-value, number->string, string->number
(define-export integer->char (js-var "prelude_integerToChar"))

;;; (char-upcase c) -> char?
;;;  c : char?
;;; Returns the upper-case equivalent of `c`, or `c` itself when its upper-case form is more than one character.
;;; @category char, char-downcase, char-foldcase
(define-export char-upcase (js-var "prelude_charUpcase"))

;;; (char-downcase c) -> char?
;;;  c : char?
;;; Returns the lower-case equivalent of `c`, or `c` itself when its lower-case form is more than one character.
;;; @category char, char-upcase, char-foldcase
(define-export char-downcase (js-var "prelude_charDowncase"))

;;; (char-foldcase c) -> char?
;;;  c : char?
;;; Returns the case-folded equivalent of `c`, or `c` itself when its folded form is more than one character. This is a version of `c` that is appropriate for case-insensitive comparison.
;;; @category char, char-upcase, char-downcase
(define-export char-foldcase (js-var "prelude_charFoldcase"))

;;; (string? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is a string.
;;; @category typecheck, string, predicates, boolean?, char?, integer? 
(define-export string? (js-var "prelude_stringQ"))

;;; (make-string k c) -> string?
;;;  k : nonnegative-integer?
;;;  c : char?
;;; Returns a string of length `k` with each character set to `c`.
;;; @category string, make-list, make-vector, nonnegative-integer?, string-append, string-map
(define-export make-string (js-var "prelude_makeString"))

;;; (string & c1) -> string?
;;;  c1 : char?
;;; Returns a string consisting of the characters `c1`, `c2`, ...
;;; @category string, list, pair, rex, vector
(define-export string (js-var "prelude_string"))

;;; (string-length v) -> integer?
;;;  v : string?
;;; Returns the length of `v`.
;;; @category string, index-of, length, range, string-length, vector-range, vector-ref 
(define-export string-length (js-var "prelude_stringLength"))

;;; (string-ref s n) -> char?
;;;  s : string?
;;;  n : integer?
;;;   a valid index into s
;;; Returns the character at index `n` of string `s`.
;;; @category string, assoc-ref, deref, list-ref, ref, ref-set!
(define-export string-ref (js-var "prelude_stringRef"))

;;; (string-upcase s) -> string?
;;;  s : string?
;;; Returns the upper-case version of `s`.
;;; @category string, string-downcase, string-foldcase, string-titlecase, substring, string-split, string-split-vector
(define-export string-upcase (js-var "prelude_stringUpcase"))

;;; (string-downcase s) -> string?
;;;  s : string?
;;; Returns the lower-case version of `s`.
;;; @category string, string-upcase, string-foldcase, string-titlecase, substring, string-split, string-split-vector
(define-export string-downcase (js-var "prelude_stringDowncase"))

;;; (string-foldcase s) -> string?
;;;  s : string?
;;; Returns the case-folded version of `s`. This is a version of `s` that is appropriate for case-insensitive comparison.
;;; @category string, string-downcase, string-upcase, string-titlecase, substring, string-split, string-split-vector
(define-export string-foldcase (js-var "prelude_stringFoldcase"))

;;; (string-titlecase s) -> string?
;;;  s : string?
;;; Returns a version of `s` with each word capitalized: the word's first letter is upper-cased and the rest lower-cased. A word runs through letters, digits and underscores and may hold an apostrophe, so `"y2k"` becomes `"Y2k"` and `"don't"` becomes `"Don't"`; a hyphen or a space ends one, so `"hello-world"` becomes `"Hello-World"`.
;;; @category string, string-upcase, string-downcase, string-foldcase, substring, string-split, string-split-vector
(define-export string-titlecase (js-var "prelude_stringTitlecase"))

;;; (substring s start [end]) -> string?
;;;  s : string?
;;;  start : integer?
;;;   0 <= start <= end <= (string-length s)
;;;  end : integer?
;;;   where the substring ends; defaults to the end of `s`
;;; Returns the substring of `s` from index `start` (inclusive) to index `end` (exclusive), or to the end of `s` when `end` is left out.
;;; @category string, string-downcase, string-upcase, string-foldcase, string-split, string-split-vector
(define-export substring (js-var "prelude_substring"))

;;; (string-append & s1) -> string?
;;;  s1 : string?
;;; Returns a string made by joining `s1`, `s2`, ... together.
;;; @category string, append, make-string, range, string-map
(define-export string-append (js-var "prelude_stringAppend"))

;;; (string->list s) -> list?
;;;  s : string?
;;; Returns a list of the characters in `s`.
;;; @category list, list creation, string, list->string, string->number, string->words, string->vector
(define-export string->list (js-var "prelude_stringToList"))

;;; (list->string l) -> string?
;;;  l : list?
;;; Returns a string made by joining the characters in `l` together.
;;; @category list, list manipulation, association list, string->list, list->vector
(define-export list->string (js-var "prelude_listToString"))

;;; (string->vector s) -> vector?
;;;  s : string?
;;; Returns a vector of the characters in `s`.
;;; @category string, vectors, vector->string, string->list, string->number, string->words
(define-export string->vector (js-var "prelude_stringToVector"))

;;; (vector->string v) -> string?
;;;  v : vector?
;;; Returns a string made by joining the characters in `v` together.
;;; @category vectors, string->vector, vector->list
(define-export vector->string (js-var "prelude_vectorToString"))

;;; (string-contains s1 s2) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;; Returns `#t` if and only if string `s1` contains string `s2`.
;;; @category string, string=?, string>=?, string>?, string<=?, string<?, string-ci=?, string-ci>=?, string-ci>?, string-ci<=?, string-ci<?
(define-export string-contains (js-var "prelude_stringContains"))

;;; (string-split s sep) -> list?
;;;  s : string?
;;;  sep : string?
;;; Returns a list of strings obtained by splitting `s` at occurrences of `sep`.
;;; One `sep` at each end of `s` is ignored, so it does not produce an empty
;;; string in the result; a string that is nothing but `sep` splits into
;;; nothing at all.
;;; @category string, string-downcase, string-upcase, string-foldcase, substring, string-split-vector
(define-export string-split (js-var "prelude_stringSplit"))

;;; (string-split-vector s sep) -> vector?
;;;  s : string?
;;;  sep : string?
;;; Returns a vector of strings obtained by splitting `s` at occurrences of `sep`.
;;; One `sep` at each end of `s` is ignored, so it does not produce an empty
;;; string in the result; a string that is nothing but `sep` splits into
;;; nothing at all.
;;; @category string, vectors, string-downcase, string-upcase, string-foldcase, substring, string-split 
(define-export string-split-vector (js-var "prelude_stringSplitVector"))

;;; (vector? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is a vector.
;;; @category typecheck, vectors, predicates, pair?, list?, null?, procedure?, function?, ref?, rex?, void?
(define-export vector? (js-var "prelude_vectorQ"))

;;; (vector & v1) -> vector?
;;;  v1 : any
;;; Returns a vector consisting of the values `v1`, `v2`, ...
;;; @category vectors, list, pair, string, regex, void
(define-export vector (js-var "prelude_vector"))

;;; (make-vector k v) -> vector?
;;;  k : nonnegative-integer?
;;;  v : any
;;; Returns a vector of length `k` with each element set to `v`.
;;; @category vectors, make-list, make-string, nonnegative-integer?
(define-export make-vector (js-var "prelude_makeVector"))

;;; (vector-length v) -> integer?
;;;  v : vector?
;;; Returns the length of vector `v`.
;;; @category vectors, vector-range, vector-ref, string-length, index-of, length, range
(define-export vector-length (js-var "prelude_vectorLength"))

;;; (vector-ref v n) -> any
;;;  v : vector?
;;;  n : integer?
;;;   a valid index into v
;;; Returns the value at index `n` of vector `v`.
;;; @category vectors, index-of, length, range, string-length, vector-length, vector-range
(define-export vector-ref (js-var "prelude_vectorRef"))

;;; (vector-set! v n x) -> void?
;;;  v : vector?
;;;  n : integer?
;;;   a valid index into v
;;;  x : any
;;; Sets the value at index `n` of vector `v` to `x`.
;;; @category vectors, mutation, predicates, vector-append, vector-fill!, vector-filter, vector-for-each, vector-map, vector-map!
(define-export vector-set! (js-var "prelude_vectorSet"))

;;; (vector-fill! v x) -> void?
;;;  v : vector?
;;;  x : any
;;; Sets each element of vector `v` to `x`.
;;; @category vectors, mutation, predicates, vector-append, vector-filter, vector-for-each, vector-map, vector-map!, vector-set!
(define-export vector-fill! (js-var "prelude_vectorFill"))

;;; (vector->list v) -> list?
;;;  v : vector?
;;; Returns a list consisting of the values in vector `v`.
;;; @category list, list creation, vectors, list->vector, vector->string
(define-export vector->list (js-var "prelude_vectorToList"))

;;; (list->vector l) -> vector?
;;;  l : list?
;;; Returns a vector consisting of the values in list `l`.
;;; @category list, list manipulation, association list, vectors, list->vector, vector->list
(define-export list->vector (js-var "prelude_listToVector"))

;;; (vector-range n1 & args) -> vector?
;;;  n1 : integer?
;;;  args : integer?
;;; Can be called with one, two, or three arguments, all of which are integers.
;;; (vector-range end) returns a vector containing the numbers from 0 to `end` (exclusive).
;;; (vector-range beg end) returns a vector containing the numbers from `beg` to `end`
;;; (exclusive). (vector-range beg end step) returns a vector containing the numbers from
;;; `beg` to `end` (exclusive) with a step size of `step`. `step` must be non-zero
;;; to avoid an infinite loop.
;;; @category vectors,  index-of, length, range, string-length, vector-length, vector-ref 
(define-export vector-range (js-var "prelude_vectorRange"))

;;; (vector-append & v1) -> vector?
;;;  v1 : vector?
;;; Returns a new vector containing the elements of `v1`, ..., `vk` in order.
;;; @category vectors, vector-fill!, vector-filter, vector-for-each, vector-map, vector-map!, vector-set!
(define-export vector-append (js-var "prelude_vectorAppend"))

;;; (vector-copy v [start] [end]) -> vector?
;;;  v : vector?
;;;  start : integer?
;;;   where the copy begins; 0 <= start <= end <= (vector-length v), and defaults to 0
;;;  end : integer?
;;;   where the copy ends; defaults to the length of `v`
;;; Returns a new vector holding the elements of `v` from index `start` (inclusive) to index `end` (exclusive), or to the end of `v` when `end` is left out. The result is a new vector, so `vector-set!` on one does not affect the other; its elements are the same values, so a mutable element -- a vector, a `ref` or a map -- is still shared.
;;; @category vectors, vector-append, vector-fill!, vector-filter, vector-length, vector-ref, list-take, substring
(define-export vector-copy (js-var "prelude_vectorCopy"))

;;; (procedure? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is a procedure.
;;; @category typecheck, predicates, function?, pair?, list?, null?, ref?, rex?, vector?, void?
(define-export procedure? (js-var "prelude_procedureQ"))

;;; (function? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is a function. The same test as `procedure?`.
;;; @category typecheck, predicates, procedure?, pair?, list?, null?, ref?, rex?, vector?, void?
(define-export function? (js-var "prelude_procedureQ"))

;;; (string-map f s) -> string?
;;;  f : procedure?
;;;  s : string?
;;; Returns a new string containing the results of applying `f` to each character of `s`.
;;; @category string, make-string, string-append, map, vector-map, vector-map!
(define-export string-map
  (lambda (f s)
    (list->string (map f (string->list s)))))

;; N.B., internal helpers for n-ary map, andmap and ormap: given a list of
;; lists, collect the cars (heads) or cdrs (tails) of each, or ask whether the
;; walk is done. Natives, since they never call back into Scheme and run once
;; per element (#787). Undocumented (like all-satisfy?) so the contract-check
;; codegen leaves them alone: a contract here would be checked on every step.
(define-export lists-cars (js-var "prelude_listsCars"))

(define-export lists-cdrs (js-var "prelude_listsCdrs"))

(define-export lists-done? (js-var "prelude_listsDone"))

;; N.B., the `-onto` helpers below (map-onto, filter-onto, fold-right-onto)
;; exist so that map, filter, fold-right, and reduce-right recurse in *tail*
;; position. Written naively they held one live frame per element and blew
;; past Fiber.maxCallStackDepth at ~10,000 elements -- a 100x100 image (#453).
;;
;; Two rules govern where such a helper may go, both learned the hard way:
;;
;;   1. Define it at the top level, and never as a `let`-bound lambda inside
;;      the function it serves. A tail call *replaces* the caller's frame, so
;;      tail-calling a helper built at call time pops the frame that was hiding
;;      the library's insides. That used to spill map's `cond` into the
;;      student's reduction trace: a closure built at call time was not marked
;;      as library code. Since #476 it is (a closure takes the origin of the
;;      frame that built it -- see ClsHandler), and since #478 the shield
;;      survives the tail call itself (see Frame.hidden), so the machine now
;;      holds this rather than the rule; keeping the helpers at the top level
;;      is still clearer.
;;   2. Put it *above* the neighbouring `;;;` docstring block, never between
;;      that block and the function it documents -- a docstring binds to the
;;      define directly below it. Since #479 the compiler checks this, so
;;      getting it wrong stops the library from loading rather than handing
;;      the helper someone else's contract.
;;
;; They are undocumented (like lists-cars above) so the codegen leaves them
;; alone, which also means map's own contract is checked once per call rather
;; than once per element.
(define-export map-onto
  (lambda (f lsts acc)
    (cond
      ;; N.B., lists-done? holds for no lists at all, and all-satisfy? is
      ;; vacuously true, so `(map f)` lands here and yields null.
      [(lists-done? lsts)
       (if (all-satisfy? null? lsts)
           (reverse acc)
           (error "map: all lists must have the same length"))]
      [else (map-onto f (lists-cdrs lsts)
                      (cons (apply f (lists-cars lsts)) acc))])))

; N.B., map-onto for exactly one list, which calls `f` directly rather than
; through lists-cars and apply (#787). andmap and ormap use all-satisfy? and
; some-satisfy? the same way.
(define-export map-one-onto
  (lambda (f l acc)
    (if (null? l)
        (reverse acc)
        (map-one-onto f (cdr l) (cons (f (car l)) acc)))))

;;; (map f & l) -> list?
;;;  f : procedure?
;;;  l : list?
;;; Returns a new list containing the results of applying `f` to each element of `l`. When several lists are given, `f` is applied element-wise across them and all lists must have the same length.
;;; @category list, list manipulation, association list, andmap, ormap, reduce, reduce-right, set-maximum-recursion-depth!, string-map, vector-map, vector-map!
(define-export map
  (lambda (f & lsts)
    (match lsts
      [(cons l null) (map-one-onto f l null)]
      [_ (map-onto f lsts null)])))

; N.B., filter's tail-recursive worker; see the note above map-onto.
(define-export filter-onto
  (lambda (f l acc)
    (cond
      [(null? l) (reverse acc)]
      [(f (car l)) (filter-onto f (cdr l) (cons (car l) acc))]
      [else (filter-onto f (cdr l) acc)])))

;;; (filter f l) -> list?
;;;  f : procedure?
;;;  l : list?
;;; Returns a new list containing the elements of `l` for which `f` returns `#t`.
;;; @category list, list manipulation, association list, andmap, apply, fold, fold-left, fold-right, for-range, list-of, map, ormap, reduce, reduce-right, tally
(define-export filter
  (lambda (f l)
    (filter-onto f l null)))

; N.B., andmap's and ormap's tail-recursive workers; see the note above
; map-onto, whose shape and length check these copy. They are not named `-onto`
; because there is nothing to accumulate onto: each stops as soon as one element
; decides the answer, so the answer *is* the return value.
;
; N.B., all-satisfy? and some-satisfy? above are the single-list versions of
; exactly these walks. Resist folding the two spellings together: those two must
; stay undocumented, because documenting them makes contract.ts wrap them and
; the wrapper's own rest-parameter check calls all-satisfy? -> car/cdr -> back
; into the contracted car/cdr, a cycle. andmap and ormap are documented, so they
; have to be separate definitions that *call* them -- one contracted wrapper
; around uncontracted internals, which is fine.
(define-export andmap-lists
  (lambda (f lsts)
    (cond
      ;; N.B., as in map-onto, `(andmap f)` lands here and yields #t.
      [(lists-done? lsts)
       (if (all-satisfy? null? lsts)
           #t
           (error "andmap: all lists must have the same length"))]
      [(apply f (lists-cars lsts)) (andmap-lists f (lists-cdrs lsts))]
      [else #f])))

;;; (andmap f & l) -> boolean?
;;;  f : procedure?
;;;   takes one element from each list and returns a boolean
;;;  l : list?
;;; Returns `#t` if and only if `f` returns `#t` for every element of `l`, stopping at the first element for which it does not. An empty list, or no list at all, yields `#t`. When several lists are given, `f` is applied element-wise across them and all lists must have the same length.
;;; @category list, list manipulation, boolean/logic, ormap, all-of, any-of, filter, list-of, map
(define-export andmap
  (lambda (f & lsts)
    (match lsts
      [(cons l null) (all-satisfy? f l)]
      [_ (andmap-lists f lsts)])))

; N.B., ormap's worker; see andmap-lists above.
(define-export ormap-lists
  (lambda (f lsts)
    (cond
      [(lists-done? lsts)
       (if (all-satisfy? null? lsts)
           #f
           (error "ormap: all lists must have the same length"))]
      [(apply f (lists-cars lsts)) #t]
      [else (ormap-lists f (lists-cdrs lsts))])))

;;; (ormap f & l) -> boolean?
;;;  f : procedure?
;;;   takes one element from each list and returns a boolean
;;;  l : list?
;;; Returns `#t` if and only if `f` returns `#t` for at least one element of `l`, stopping at the first element for which it does. An empty list, or no list at all, yields `#f`. When several lists are given, `f` is applied element-wise across them and all lists must have the same length.
;;; @category list, list manipulation, boolean/logic, andmap, all-of, any-of, filter, list-of, map
(define-export ormap
  (lambda (f & lsts)
    (match lsts
      [(cons l null) (some-satisfy? f l)]
      [_ (ormap-lists f lsts)])))

;;; (fold f v l) -> any
;;;  f : procedure?
;;;  v : any
;;;  l : list?
;;; Returns the result of accumulating the result of applying `f` to each element of `l`, starting with initial value `v`. The function `f` takes two arguments, the first is the accumulated value and the second is the current element.
;;; @category list, list manipulation, association list, fold-left, fold-right, for-range, list-of, map, reduce, reduce-left, reduce-right, apply, filter
(define-export fold
  (lambda (f v l)
    (if (null? l)
        v
        (fold f (f v (car l)) (cdr l)))))

;;; (reduce f l) -> any
;;;  f : procedure?
;;;  l : list?
;;; Like `fold` but uses the first element of `l` as the initial value.
;;; @category list, list manipulation, reduce-left, reduce-right, apply, filter, fold, fold-left, fold-right, for-range, list-of, map, set-maximum-recursion-depth!
(define-export reduce
  (lambda (f l)
    (fold f (car l) (cdr l))))

;;; (fold-left f v l) -> any
;;;  f : procedure?
;;;  v : any
;;;  l : list?
;;; Like `fold`, but the combining function `f` takes the current element as its first argument and the accumulated value as its second.
;;; @category list, list manipulation, association list, fold, fold-right, for-range, list-of, map, reduce, reduce-left, reduce-right, apply, filter
(define-export fold-left
  (lambda (f v l)
    (if (null? l) v (fold-left f (f (car l) v) (cdr l)))))

; N.B., reduce-left repeats reduce's body rather than calling it, deliberately
; (#664, #712): the point of the name is to pin the leftward direction while
; `reduce` stays free to change its implementation. Delegating would also
; re-label the empty-list error as `(reduce)`, which both test suites pin.

;;; (reduce-left f l) -> any
;;;  f : procedure?
;;;  l : list?
;;; Like `reduce`, with the leftward direction of the fold fixed in the name: the combining function `f` takes the accumulated value as its first argument and the current element as its second.
;;; @category list, list manipulation, reduce, reduce-right, apply, filter, fold, fold-left, fold-right, for-range, list-of, map, set-maximum-recursion-depth!
(define-export reduce-left
  (lambda (f l)
    (fold f (car l) (cdr l))))

; N.B., fold-right's and reduce-right's tail-recursive worker: `rev` is the
; list reversed, so walking it forwards combines from the right end inwards --
; and so `f` is applied to the rightmost element first, exactly as the naive
; nesting did. See the note above map-onto.
(define-export fold-right-onto
  (lambda (f acc rev)
    (if (null? rev)
        acc
        (fold-right-onto f (f (car rev) acc) (cdr rev)))))

;;; (fold-right f v l) -> any
;;;  f : procedure?
;;;  v : any
;;;  l : list?
;;; Returns the result of accumulating the result of applying `f` to each element of `l` in reverse order, starting with initial value `v`. The function `f` takes two arguments, the first is the current element and the second is the accumulated value.
;;; @category list, list manipulation, association list, fold, fold-left, for-range, list-of, map, reduce, reduce-left, reduce-right, apply, filter
(define-export fold-right
  (lambda (f v l)
    (fold-right-onto f v (reverse l))))

;;; (reduce-right f l) -> any
;;;  f : procedure?
;;;  l : list?
;;; Like `fold-right` but uses the last element of `l` as the initial value.
;;; @category list, list manipulation, reduce, reduce-left, apply, filter, fold, fold-left, fold-right, for-range, list-of, map, set-maximum-recursion-depth!
(define-export reduce-right
  (lambda (f l)
    (match (reverse l)
      [(cons x null) x]
      [(cons x rest) (fold-right-onto f x rest)])))

;;; (tally lst pred?) -> integer?
;;;  lst : list?
;;;  pred? : procedure?
;;;   returns `#t` for an element that should be counted
;;; Returns the number of elements of `lst` for which `pred?` returns `#t`.
;;; @category list, list manipulation, filter, index-of, length, map, tally-value
(define-export tally
  (lambda (lst pred?)
    (length (filter pred? lst))))

;;; (tally-value lst value) -> integer?
;;;  lst : list?
;;;  value : any
;;; Returns the number of times `value` appears in `lst`, compared with `equal?`.
;;; @category list, list manipulation, equal?, index-of, length, tally, tally-all, member?
(define-export tally-value
  (lambda (lst value)
    (tally lst (lambda (x) (equal? x value)))))

;;; (vector-map f & v) -> vector?
;;;  f : procedure?
;;;  v : vector?
;;; Returns a new vector containing the results of applying `f` to each element of `v1`, ..., `vk` in a element-wise fashion.
;;; @category vectors, map, string-map, vector-append, vector-fill!, vector-filter, vector-for-each, vector-map!, vector-set!
(define-export vector-map
  (lambda (f & vs)
    (match vs
      ;; The one-vector case -- overwhelmingly the common one, and the one
      ;; `pixel-map` drives -- fills a result vector directly, rather than
      ;; routing a whole image through a list and back (#453). The k-vector
      ;; case still does, since `map` is what defines element-wise behavior
      ;; across several vectors.
      [(cons v null)
       (let ([result (make-vector (vector-length v) void)])
         (begin
           (for-range (lambda (i) (vector-set! result i (f (vector-ref v i))))
             0 (vector-length v))
           result))]
      [_ (list->vector (apply map (cons f (map vector->list vs))))])))

;;; (vector-map! f v) -> void?
;;;  f : procedure?
;;;  v : vector?
;;; Mutates `v` in place, replacing each element with the result of applying `f` to it.
;;; @category vectors, mutation, predicates, map, string-map, vector-append, vector-fill!, vector-filter, vector-for-each, vector-map, vector-set!
(define-export vector-map!
  (lambda (f v)
    (for-range (lambda (i) (vector-set! v i (f (vector-ref v i))))
      0 (vector-length v))))

;;; (vector-for-each f v) -> void?
;;;  f : procedure?
;;;  v : vector?
;;; Runs `f` on each element of `v` in order, for its side effects.
;;; @category vectors, vector-append, vector-fill!, vector-filter, vector-map, vector-map!, vector-set!
(define-export vector-for-each
  (lambda (f v)
    (for-range (lambda (i) (f (vector-ref v i)))
      0 (vector-length v))))

;;; (for-range f beg end) -> void?
;;;  f : procedure?
;;;  beg : number?
;;;  end : number?
;;; Runs `f` on each integer in the range `[beg, end)`. `f` takes one argument, the current value of integer.
;;; @category other, fold-left, fold-right, list-of, map, reduce, reduce-right, apply, filter
(define-export for-range
  (lambda (f beg end)
    (cond
      [(< beg end) (begin (f beg) (for-range f (+ beg 1) end))]
      [(> beg end) (begin (f beg) (for-range f (- beg 1) end))]
      [else void])))

;;; (vector-filter f v) -> vector?
;;;  f : procedure?
;;;  v : vector?
;;; Returns a new vector containing the elements of `v` for which `f` returns `#t`.
;;; @category vectors, vector-append, vector-fill!, vector-for-each, vector-map, vector-map!, vector-set!
(define-export vector-filter
  (lambda (f v)
    (list->vector (filter f (vector->list v)))))

;;; (void? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is the void value.
;;; @category predicates, typecheck, pair?, list?, null?, procedure?, function?, ref?, vector?
(define-export void? (js-var "prelude_voidQ"))

;;; (compose & f1) -> procedure?
;;;  f1 : procedure?
;;; Returns a new procedure that is the composition of the given functions, _i.e._, `f(x) = f1(f2(...(fk(x))))`.
;;; @category function composition, all-of, any-of, =-eps, o, |>, l-s, r-s, id
(define-export compose
  (lambda (& fs)
    (lambda (x)
      (fold-right (lambda (g acc) (g acc)) x fs))))

;;; (o & f) -> procedure?
;;;  f : procedure?
;;; A synonym for `compose`.
;;; @category function composition, all-of, any-of, compose, =-eps, |>, l-s, r-s, id
(define-export o
  (lambda (& fs)
    (apply compose fs)))

;;; (|> v & f1) -> any
;;;  v : any
;;;  f1 : procedure?
;;; Returns the result of applying the given function in sequence, starting with initial value `v`, _i.e._, `(fk (fk-1(...(f1 v)))`.
;;; @category function composition, all-of, any-of, compose, =-eps, o, l-s, r-s, id
(define-export |>
  (lambda (v & fs)
    (fold (lambda (acc f) (f acc)) v fs)))

;;; (l-s f x) -> procedure?
;;;  f : procedure?
;;;  x : any
;;; Returns a procedure that takes one argument `y` and computes `(f x y)`, _i.e._, `f` with its left argument fixed to `x`. `((l-s - 10) 3)` is `7`.
;;; @category function composition, compose, o, |>, r-s, id
(define-export l-s
  (lambda (f x)
    (lambda (y) (f x y))))

;;; (r-s f x) -> procedure?
;;;  f : procedure?
;;;  x : any
;;; Returns a procedure that takes one argument `y` and computes `(f y x)`, _i.e._, `f` with its right argument fixed to `x`. `((r-s - 10) 3)` is `-7`.
;;; @category function composition, compose, o, |>, l-s, id
(define-export r-s
  (lambda (f x)
    (lambda (y) (f y x))))

;;; (id val) -> any
;;;  val : any
;;; Returns `val` itself. The identity function.
;;; @category function composition, compose, o, |>, l-s, r-s
(define-export id
  (lambda (val)
    val))

;;; (range n1 & args) -> list?
;;;  n1 : integer?
;;;  args : integer?
;;; Can be called with one, two, or three arguments, all of which are integers.
;;; (range end) returns a list containing the numbers from 0 to `end` (exclusive).
;;; (range beg end) returns a list containing the numbers from `beg` to `end`
;;; (exclusive). (range beg end step) returns a list containing the numbers from
;;; `beg` to `end` (exclusive) with a step size of `step`. `step` must be non-zero
;;; to avoid an infinite loop.
;;; @category list, list creation, append, list-drop, list-tail, list-take, make-list, reverse, sort, index-of, length, string-length, vector-length, vector-range, vector-ref 
(define-export range (js-var "prelude_range"))

;;; (random n) -> number?
;;;  n : positive-integer?
;;; Returns a random number in the range 0 to n (exclusive).
;;; @category other, positive-integer?
(define-export random (js-var "prelude_random"))

;;; (ignore v) -> void?
;;;  v : any
;;; Suppresses the output of value `v` to the page.
;;; @category other
(define-export ignore (js-var "prelude_ignore"))

;;; (dark-mode?) -> boolean?
;;; Returns `#t` if and only if the page is in dark mode, so that a program can choose colors that suit it, ex. `(if (dark-mode?) "white" "black")`. The answer is for the moment of the call: after switching between light and dark, run the program again to see the difference. Always `#f` outside of a browser.
;;; @category other, color, predicates
(define-export dark-mode? (js-var "prelude_darkModeQ"))

;;; (set-maximum-recursion-depth! n) -> void?
;;;  n : integer?
;;;   a whole number between 1 and 200000
;;; Sets the maximum recursion depth of Scamper to `n`, in effect until the program is run again. Note that tail call-optimized functions do _not_ count towards this limit. Each level of recursion costs memory, so a very deep limit may exhaust it before it is reached.
;;; @category mutation, predicates, map, reduce, reduce-right
(define-export set-maximum-recursion-depth! (js-var "prelude_setMaximumRecursionDepth"))

;;; (string->words s) -> list?
;;;  s : string?
;;; Returns a list of the words in `s`, stripping whitespace and punctuation.
;;; @category string, string->list, string->number, string->vector, string->chars, string->lines
(define-export string->words (js-var "prelude_stringToWords"))

;;; (ref v) -> ref?
;;;  v : any
;;; Returns a reference cell initially containing `v`.
;;; @category other
(define-export ref (js-var "prelude_ref"))

;;; (ref? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only `v` is a reference cell.
;;; @category typecheck, predicates, pair?, list?, null?, procedure?, function?, rex?, vector?, void?
(define-export ref? (js-var "prelude_isRef"))

;;; (deref r) -> any
;;;  r : ref?
;;; Returns the value contained in reference cell `r`.
;;; @category other, assoc-ref, list-ref, ref-set!, string-ref
(define-export deref (js-var "prelude_deref"))

;;; (ref-set! r v) -> void?
;;;  r : ref?
;;;  v : any
;;; Sets the value contained in reference cell `r` to `v`.
;;; @category mutation, assoc-ref, deref, list-ref, string-ref
(define-export ref-set! (js-var "prelude_refSet"))

;;; (make-hash & k1) -> hash?
;;;  k1 : any
;;; Returns a new map pairing `k1` with the value after it, `k2` with the value after that, and so on. Every key must be a string. This is the `{k1 v1 ...}` literal written as a call, so `(make-hash)` is the empty map `{}`.
;;; @category hashmap, hash-set, hash-ref, list->hash, hash-keys
(define-export make-hash (js-var "prelude_makeHash"))

;;; (hash? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is a map, the kind of value a `{ ... }` literal or `make-hash` produces.
;;; @category hashmap, typecheck, predicates, make-hash, hash-ref, hash-set, hash-keys
(define-export hash? (js-var "prelude_hashQ"))

;;; (hash-ref h k) -> any
;;;  h : hash?
;;;  k : string?
;;; Returns the value that map `h` associates with key `k`. Raises an error if `h` has no such key; use `hash-ref-or` to supply a default instead.
;;; @category hashmap, hash-ref-or, hash-has-key?, hash-set, hash-keys
(define-export hash-ref (js-var "prelude_hashRef"))

;;; (hash-ref-or h k default) -> any
;;;  h : hash?
;;;  k : string?
;;;  default : any
;;; Returns the value that map `h` associates with key `k`, or `default` if `h` has no such key.
;;; @category hashmap, hash-ref, hash-has-key?, hash-set
(define-export hash-ref-or (js-var "prelude_hashRefOr"))

;;; (hash-has-key? h k) -> boolean?
;;;  h : hash?
;;;  k : string?
;;; Returns `#t` if and only if map `h` associates a value with key `k`.
;;; @category hashmap, typecheck, predicates, hash-ref, hash-ref-or, hash-keys
(define-export hash-has-key? (js-var "prelude_hashHasKeyQ"))

;;; (hash-set h k v) -> hash?
;;;  h : hash?
;;;  k : string?
;;;  v : any
;;; Returns a new map like `h` but with key `k` associated with `v`. `h` itself is unchanged.
;;; @category hashmap, hash-remove, hash-ref, hash-count
(define-export hash-set (js-var "prelude_hashSet"))

;;; (hash-set! h k v) -> void?
;;;  h : hash?
;;;  k : string?
;;;  v : any
;;; Mutates map `h` in place, associating key `k` with `v`. Unlike `hash-set`, no new map is made, so every binding that refers to `h` sees the change.
;;; @category hashmap, mutation, hash-set, hash-ref, hash-remove
(define-export hash-set! (js-var "prelude_hashSetBang"))

;;; (hash-remove h k) -> hash?
;;;  h : hash?
;;;  k : string?
;;; Returns a new map like `h` but with key `k` removed. `h` itself is unchanged, and removing a key that is not present is not an error.
;;; @category hashmap, hash-set, hash-ref, hash-count
(define-export hash-remove (js-var "prelude_hashRemove"))

;;; (hash-count h) -> integer?
;;;  h : hash?
;;; Returns the number of key-value pairs in map `h`.
;;; @category hashmap, hash-keys, hash-values, hash-set
(define-export hash-count (js-var "prelude_hashCount"))

;;; (hash-keys h) -> list?
;;;  h : hash?
;;; Returns a list of the keys of map `h`.
;;; @category hashmap, hash-values, hash->list, hash-count, hash-has-key?
(define-export hash-keys (js-var "prelude_hashKeys"))

;;; (hash-values h) -> list?
;;;  h : hash?
;;; Returns a list of the values of map `h`, in the same order as `hash-keys`.
;;; @category hashmap, hash-keys, hash->list, hash-count
(define-export hash-values (js-var "prelude_hashValues"))

;;; (hash->list h) -> list?
;;;  h : hash?
;;; Returns the contents of map `h` as a list of key-value pairs.
;;; @category hashmap, list->hash, hash-keys, hash-values
(define-export hash->list (js-var "prelude_hashToList"))

;;; (list->hash l) -> hash?
;;;  l : list?
;;; Returns a map built from `l`, a list of key-value pairs whose keys are strings. If a key appears more than once, the last pair wins.
;;; @category hashmap, hash->list, make-hash, hash-set, hash-keys
(define-export list->hash (js-var "prelude_listToHash"))

;;; null: list?
;;; The empty list.
;;; @category list, list creation, association list, constants
(define-export null (js-var "prelude_nullConst"))

;;; pi: number?
;;; The constant π.
;;; @category math, algebra, constants, acos, asin, atan, cos, sin, tan, π  
(define-export pi (js-var "prelude_piConst"))

;;; π: number?
;;; The constant π.
;;; @category math, algebra, constants, acos, asin, atan, cos, sin, tan, pi  
(define-export π (js-var "prelude_piConst"))

;;; void: void?
;;; The void value.
;;; @category constants, list, pair, vector
(define-export void (js-var "prelude_voidConst"))

;;; (with-file filename fn) -> any
;;;  filename : string?
;;;  fn : procedure?
;;; Loads `filename` from storage and passes its contents to `fn` as input. The output of `fn` is returned (and rendered to the screen if this is a top-level expression).
;;; @category other, with-file-chooser, with-handler, file->lines, file->string
(define-export with-file
  (lambda (filename fn)
    (fn ((js-var "prelude_blockOnReadFile") filename))))

;;; (with-file-chooser fn) -> void?
;;;  fn : procedure?
;;; Renders a file chooser widget. When the user selects a file, its contents are passed to `fn` as input. The output of `fn` is then rendered to the screen.
;;; @category interactive, with-file, with-handler, file->lines, file->string
(define-export with-file-chooser (js-var "prelude_withFileChooser"))

;;; (caar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(car (car v))`.
;;; @category list, list manipulation, association list
(define-export caar (lambda (v) (car (car v))))

;;; (cadr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(car (cdr v))`.
;;; @category list, list manipulation, association list
(define-export cadr (lambda (v) (car (cdr v))))

;;; (cdar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(cdr (car v))`.
;;; @category list, list manipulation, association list
(define-export cdar (lambda (v) (cdr (car v))))

;;; (cddr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(cdr (cdr v))`.
;;; @category list, list manipulation, association list
(define-export cddr (lambda (v) (cdr (cdr v))))

;;; (caaar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(car (car (car v)))`.
;;; @category list, list manipulation, association list
(define-export caaar (lambda (v) (car (car (car v)))))

;;; (cadar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(car (cdr (car v)))`.
;;; @category list, list manipulation, association list
(define-export cadar (lambda (v) (car (cdr (car v)))))

;;; (cdaar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(cdr (car (car v)))`.
;;; @category list, list manipulation, association list
(define-export cdaar (lambda (v) (cdr (car (car v)))))

;;; (cddar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(cdr (cdr (car v)))`.
;;; @category list, list manipulation, association list
(define-export cddar (lambda (v) (cdr (cdr (car v)))))

;;; (caadr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(car (car (cdr v)))`.
;;; @category list, list manipulation, association list
(define-export caadr (lambda (v) (car (car (cdr v)))))

;;; (caddr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(car (cdr (cdr v)))`.
;;; @category list, list manipulation, association list
(define-export caddr (lambda (v) (car (cdr (cdr v)))))

;;; (cdadr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(cdr (car (cdr v)))`.
;;; @category list, list manipulation, association list
(define-export cdadr (lambda (v) (cdr (car (cdr v)))))

;;; (cdddr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(cdr (cdr (cdr v)))`.
;;; @category list, list manipulation, association list
(define-export cdddr (lambda (v) (cdr (cdr (cdr v)))))

;;; (caaaar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(car (car (car (car v))))`.
;;; @category list, list manipulation, association list
(define-export caaaar (lambda (v) (car (car (car (car v))))))

;;; (cadaar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(car (cdr (car (car v))))`.
;;; @category list, list manipulation, association list
(define-export cadaar (lambda (v) (car (cdr (car (car v))))))

;;; (cdaaar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(cdr (car (car (car v))))`.
;;; @category list, list manipulation, association list
(define-export cdaaar (lambda (v) (cdr (car (car (car v))))))

;;; (cddaar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(cdr (cdr (car (car v))))`.
;;; @category list, list manipulation, association list
(define-export cddaar (lambda (v) (cdr (cdr (car (car v))))))

;;; (caadar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(car (car (cdr (car v))))`.
;;; @category list, list manipulation, association list
(define-export caadar (lambda (v) (car (car (cdr (car v))))))

;;; (caddar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(car (cdr (cdr (car v))))`.
;;; @category list, list manipulation, association list
(define-export caddar (lambda (v) (car (cdr (cdr (car v))))))

;;; (cdadar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(cdr (car (cdr (car v))))`.
;;; @category list, list manipulation, association list
(define-export cdadar (lambda (v) (cdr (car (cdr (car v))))))

;;; (cdddar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(cdr (cdr (cdr (car v))))`.
;;; @category list, list manipulation, association list
(define-export cdddar (lambda (v) (cdr (cdr (cdr (car v))))))

;;; (caaadr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(car (car (car (cdr v))))`.
;;; @category list, list manipulation, association list
(define-export caaadr (lambda (v) (car (car (car (cdr v))))))

;;; (cadadr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(car (cdr (car (cdr v))))`.
;;; @category list, list manipulation, association list
(define-export cadadr (lambda (v) (car (cdr (car (cdr v))))))

;;; (cdaadr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(cdr (car (car (cdr v))))`.
;;; @category list, list manipulation, association list
(define-export cdaadr (lambda (v) (cdr (car (car (cdr v))))))

;;; (cddadr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(cdr (cdr (car (cdr v))))`.
;;; @category list, list manipulation, association list
(define-export cddadr (lambda (v) (cdr (cdr (car (cdr v))))))

;;; (caaddr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(car (car (cdr (cdr v))))`.
;;; @category list, list manipulation, association list
(define-export caaddr (lambda (v) (car (car (cdr (cdr v))))))

;;; (cadddr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(car (cdr (cdr (cdr v))))`.
;;; @category list, list manipulation, association list
(define-export cadddr (lambda (v) (car (cdr (cdr (cdr v))))))

;;; (cdaddr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(cdr (car (cdr (cdr v))))`.
;;; @category list, list manipulation, association list
(define-export cdaddr (lambda (v) (cdr (car (cdr (cdr v))))))

;;; (cddddr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to `(cdr (cdr (cdr (cdr v))))`.
;;; @category list, list manipulation, association list
(define-export cddddr (lambda (v) (cdr (cdr (cdr (cdr v))))))

;;; (char=? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns `#t` if and only `c1`, `c2`, ... are all equivalent characters.
;;; @category char, predicates, char>=?, char>?, char<=?, char<?
(define-export char=? (js-var "prelude_char=?"))

;;; (char<? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns `#t` if and only `c1`, `c2`, ... have strictly increasing character values.
;;; @category char, predicates, char=?, char>=?, char>?, char<=?
(define-export char<? (js-var "prelude_char<?"))

;;; (char>? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns `#t` if and only `c1`, `c2`, ... have strictly decreasing character values.
;;; @category char, predicates, char=?, char>=?, char<=?, char<?
(define-export char>? (js-var "prelude_char>?"))

;;; (char<=? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns `#t` if and only `c1`, `c2`, ... have non-decreasing character values.
;;; @category char, predicates, char=?, char>=?, char>?, char<?
(define-export char<=? (js-var "prelude_char<=?"))

;;; (char>=? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns `#t` if and only `c1`, `c2`, ... have non-increasing character values.
;;; @category char, predicates, char=?, char>?, char<=?, char<?
(define-export char>=? (js-var "prelude_char>=?"))

;;; (char-ci=? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns `#t` if and only `c1`, `c2`, ... are all equivalent characters, ignoring case.
;;; @category char, predicates, char-ci>=?, char-ci>?, char-ci<=?, char-ci<?
(define-export char-ci=? (js-var "prelude_char-ci=?"))

;;; (char-ci<? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns `#t` if and only `c1`, `c2`, ... have strictly increasing character values, ignoring case.
;;; @category char, predicates, char-ci=?, char-ci>=?, char-ci>?, char-ci<=?
(define-export char-ci<? (js-var "prelude_char-ci<?"))

;;; (char-ci>? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns `#t` if and only `c1`, `c2`, ... have strictly decreasing character values, ignoring case.
;;; @category char, predicates, char-ci=?, char-ci>=?, char-ci<=?, char-ci<?
(define-export char-ci>? (js-var "prelude_char-ci>?"))

;;; (char-ci<=? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns `#t` if and only `c1`, `c2`, ... have non-decreasing character values, ignoring case.
;;; @category char, predicates, char-ci=?, char-ci>=?, char-ci>?, char-ci<?
(define-export char-ci<=? (js-var "prelude_char-ci<=?"))

;;; (char-ci>=? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns `#t` if and only `c1`, `c2`, ... have non-increasing character values, ignoring case.
;;; @category char, predicates, char-ci=?, char-ci>?, char-ci<=?, char-ci<?
(define-export char-ci>=? (js-var "prelude_char-ci>=?"))

;;; (char-alphabetic? c) -> boolean?
;;;  c : char?
;;; Returns `#t` if and only `c` is an alphabetic character.
;;; @category typecheck, char, predicates, char-numeric?, char-lower-case?, char-upper-case?, char-whitespace?
(define-export char-alphabetic? (js-var "prelude_char-alphabetic?"))

;;; (char-numeric? c) -> boolean?
;;;  c : char?
;;; Returns `#t` if and only `c` is a numeric character.
;;; @category typecheck, char, predicates, char-alphabetic?, char-lower-case?, char-upper-case?, char-whitespace?
(define-export char-numeric? (js-var "prelude_char-numeric?"))

;;; (char-whitespace? c) -> boolean?
;;;  c : char?
;;; Returns `#t` if and only `c` is a whitespace character.
;;; @category typecheck, char, predicates, char-alphabetic?, char-numeric?, char-lower-case?, char-upper-case?
(define-export char-whitespace? (js-var "prelude_char-whitespace?"))

;;; (char-upper-case? c) -> boolean?
;;;  c : char?
;;; Returns `#t` if and only `c` is an upper-case character.
;;; @category typecheck, char, predicates, char-alphabetic?, char-numeric?, char-lower-case?, char-whitespace?
(define-export char-upper-case? (js-var "prelude_char-upper-case?"))

;;; (char-lower-case? c) -> boolean?
;;;  c : char?
;;; Returns `#t` if and only `c` is a lower-case character.
;;; @category char, predicates, char-alphabetic?, char-numeric?, char-upper-case?, char-whitespace?
(define-export char-lower-case? (js-var "prelude_char-lower-case?"))

;;; (string=? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns `#t` if and only `s1`, `s2`, ... are equivalent strings.
;;; @category string, predicates, string>=?, string>?, string<=?, string<?, string-contains
(define-export string=? (js-var "prelude_string=?"))

;;; (string<? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns `#t` if and only `s1`, `s2`, ... are in strictly lexicographically increasing order.
;;; @category string, predicates, string=?, string>=?, string>?, string<=?, string-contains
(define-export string<? (js-var "prelude_string<?"))

;;; (string>? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns `#t` if and only `s1`, `s2`, ... are in strictly lexicographically decreasing order.
;;; @category string, predicates, string=?, string>=?, string<=?, string<?, string-contains
(define-export string>? (js-var "prelude_string>?"))

;;; (string<=? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns `#t` if and only `s1`, `s2`, ... are in lexicographical order.
;;; @category string, predicates, string=?, string>=?, string>?, string<?, string-contains
(define-export string<=? (js-var "prelude_string<=?"))

;;; (string>=? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns `#t` if and only `s1`, `s2`, ... are in reverse lexicographical order.
;;; @category string, predicates, string=?, string>?, string<=?, string<?, string-contains
(define-export string>=? (js-var "prelude_string>=?"))

;;; (string-ci=? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns `#t` if and only `s1`, `s2`, ... are equivalent strings, ignoring case.
;;; @category string, predicates, string-ci>=?, string-ci>?, string-ci<=?, string-ci<?, string-contains
(define-export string-ci=? (js-var "prelude_string-ci=?"))

;;; (string-ci<? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns `#t` if and only `s1`, `s2`, ... are in strictly lexicographically increasing order, ignoring case.
;;; @category string, predicates, string-ci=?, string-ci>=?, string-ci>?, string-ci<=?, string-contains
(define-export string-ci<? (js-var "prelude_string-ci<?"))

;;; (string-ci>? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns `#t` if and only `s1`, `s2`, ... are in strictly lexicographically decreasing order, ignoring case.
;;; @category string, predicates, string-ci=?, string-ci>=?, string-ci<=?, string-ci<?, string-contains
(define-export string-ci>? (js-var "prelude_string-ci>?"))

;;; (string-ci<=? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns `#t` if and only `s1`, `s2`, ... are in lexicographical order, ignoring case.
;;; @category string, predicates, string-ci=?, string-ci>=?, string-ci>?, string-ci<?, string-contains
(define-export string-ci<=? (js-var "prelude_string-ci<=?"))

;;; (string-ci>=? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns `#t` if and only `s1`, `s2`, ... are in reverse lexicographical order, ignoring case.
;;; @category string, predicates, string-ci=?, string-ci>?, string-ci<=?, string-ci<?, string-contains
(define-export string-ci>=? (js-var "prelude_string-ci>=?"))
