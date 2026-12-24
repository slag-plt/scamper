;;; Renderers: procedures that decide how values are shown. A renderer you set applies to everything your program prints after it, also inside a list or another value.

;;; (set-renderer! pred? render [category]) -> void?
;;;  pred? : procedure?
;;;   that takes a value and returns `#t` if `render` is for it
;;;  render : procedure?
;;;   that takes such a value and returns what to show in its place
;;;  category : string?
;;;   one of `"default"` (the default), `"debug"` or `"text"`: which choice in the View menu it is for
;;; Shows every value that `pred?` accepts as what `render` returns for it. A string is shown without its quotes, and anything else, such as an image, as usual; to show the value itself as usual, return it. When several renderers accept a value, the last one set is used.
;;;
;;; Where only text can be shown, such as on the command line, a `"text"` renderer is used. Without one, a `"default"` renderer is used if it returns a string.
;;;
;;; A renderer runs when a value is drawn, which can be later than when it was printed, so what it returns should depend on nothing that changes. It cannot wait for something else, as `with-file` does, and it is stopped if it takes longer than a second.
;;; @category renderers
(define-export set-renderer! (js-var "renderer_setRenderer"))
