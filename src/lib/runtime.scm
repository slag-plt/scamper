; The interop layer: the `##...##` primitives expansion and contract insertion
; inject by reference. This is the one file allowed to write that shape (the
; reader's `allowInternalNames`, set by src/lib/index.ts); anywhere else, naming
; one is a parse error, reference as well as binding (#532).
;
; N.B., a `;;;` docstring here may not use an `@example` that calls one of
; these, nor an internal as a parameter or return predicate: those parts are
; re-parsed by the docstring sub-parsers (src/scheme/docstring/) with
; tokenizeAndParse's *default* options, which reject the name -- and that makes
; the whole docstring malformed, which is silently dropped (no contract, no docs
; entry). The signature line itself is hand-tokenized, so it may name one.
; Threading the option through those sub-parsers can wait until one is wanted.

(define-export ##mkPredFn## (js-var "runtime_mkPredFn"))

(define-export ##mkCtorFn## (js-var "runtime_mkCtorFn"))

(define-export ##mkGetFn## (js-var "runtime_mkGetFn"))

; Internal: builds the vector a vector literal [e1 ... ek] denotes, and the
; Javascript object a map literal {k1 v1 ... kn vn} denotes. Expansion rewrites
; every [...] / {...} into a call to these. They are internal (rather than the
; prelude's `vector`) so that a user binding cannot change what a literal means.
(define-export ##mkVec## (js-var "runtime_mkVec"))

(define-export ##mkObj## (js-var "runtime_mkObj"))

; Internal: raises a runtime error carrying its argument. Expansion injects it
; for a `cond` fall-through. It is internal (rather than the prelude's `error`)
; so that a user binding named `error` cannot change what those forms do.
(define-export ##error## (js-var "runtime_error"))

; Internal: aborts the running fiber and reports its argument as the answer to a
; live-evaluation query. A query wraps its target sub-expression in
; (##report## <expr>).
(define-export ##report## (js-var "runtime_report"))

; Internal: the pieces a contract wrapper needs to take a signature's optional
; parameters off its own rest parameter -- the i'th optional (or void), what
; follows the optionals, the too-many-arguments check, and the void test the
; predicate checks skip on. They are internal (rather than the prelude's `car`,
; `list-tail`, and `void?`) so that a documented parameter named after one of
; those cannot change what every call to its own function does.
(define-export ##optArg## (js-var "runtime_optArg"))

(define-export ##optRest## (js-var "runtime_optRest"))

(define-export ##checkArity## (js-var "runtime_checkArity"))

(define-export ##voidQ## (js-var "runtime_voidQ"))

; Internal: how a contract wrapper reports an argument that fails its predicate,
; and how it checks the arguments a rest parameter collected, reporting the first
; that fails. The check is written here since only Scamper code can apply a
; predicate that is a closure.
(define-export ##contractError## (js-var "runtime_contractError"))

(define-export ##restError## (js-var "runtime_restError"))

(define-export ##nullQ## (js-var "runtime_nullQ"))

(define-export ##checkRest##
  (lambda (pred? all left numBefore expected name)
    (if (##nullQ## left)
        #t
        (if (pred? (##optArg## left 0))
            (##checkRest## pred? all (##optRest## left 1) numBefore expected name)
            (##restError## all left numBefore expected name)))))

; Internal: tags a contract wrapper with the value it wraps, so that library
; code naming this function reaches that value and skips the checks (see
; VarHandler), and with the spec applyFn checks it natively from. Contract
; insertion injects it; it is internal for the same reason the rest of this
; file's bindings are.
(define-export ##contracted## (js-var "runtime_contracted"))

(define-export any (js-var "runtime_any"))
