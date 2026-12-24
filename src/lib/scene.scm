;;; Scenes: pictures of a fixed size, made by placing drawings and other scenes at coordinates. A scene is a value like a number or a list, so it can be compared, taken apart with `match`, and used again inside another scene.

;;
;; N.B., as in tree.scm, `struct` has no place for docstrings, so its procedures
;; are defined again below, each under its docstring. src/js/scene paints these
;; structs, and makes one for an image file.

(struct scene (width height placements))
(struct image-at (x y image))
(struct image-at/center (x y image))

;;; (scene? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is a scene.
;;; @category scene, image, predicates, typecheck, placement?
(define-export scene? (js-var "scene_sceneQ"))

;;; (placement? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is a placement: something `image-at` or `image-at/center` returns, or that a scene is made of.
;;; @category scene, image, predicates, typecheck, scene?, image-at, image-at/center, scene-placements
(define-export placement? (js-var "scene_placementQ"))

;;; (scene width height placements) -> scene?
;;;  width : nonnegative-integer?
;;;  height : nonnegative-integer?
;;;  placements : (list-of placement?)
;;; Returns a scene of the given size, in pixels, that shows `placements`. Later placements cover earlier ones, whatever lies outside the scene is cut off, and whatever is left empty is transparent. A `match` takes a scene apart with the pattern `(scene width height placements)`.
;;; @category scene, image, image-at, image-at/center, reactive-scene
(define-export scene scene)

;; Named by the contracts below; `drawing` is the library that provides it.
(define drawing? (js-var "drawing_drawingQ"))

;;; (image-at x y image) -> placement?
;;;  x : number?
;;;  y : number?
;;;  image : (or/p drawing? scene?)
;;; Returns a placement of `image` whose top-left corner is `x` pixels from the left and `y` pixels from the top of the scene it is put in.
;;; @category scene, image, image-at/center
(define-export image-at image-at)

;;; (image-at/center x y image) -> placement?
;;;  x : number?
;;;  y : number?
;;;  image : (or/p drawing? scene?)
;;; Returns a placement of `image` whose center is `x` pixels from the left and `y` pixels from the top of the scene it is put in.
;;; @category scene, image, image-at
(define-export image-at/center image-at/center)

;;; (scene-width s) -> nonnegative-integer?
;;;  s : scene?
;;; Returns the width of `s` in pixels.
;;; @category scene, image, scene-height
(define-export scene-width scene-width)

;;; (scene-height s) -> nonnegative-integer?
;;;  s : scene?
;;; Returns the height of `s` in pixels.
;;; @category scene, image, scene-width
(define-export scene-height scene-height)

;;; (scene-placements s) -> list?
;;;  s : scene?
;;; Returns the list of placements that `s` is made of, in the order they are painted.
;;; @category scene, image, placement?
(define-export scene-placements scene-placements)
