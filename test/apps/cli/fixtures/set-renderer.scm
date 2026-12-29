(import renderer)
(set-renderer! number? (lambda (n) "hidden"))
(+ 1 2)
