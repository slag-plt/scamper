;;; Scenes: pictures of a fixed size, made by placing drawings and other scenes at coordinates. A scene is a value like a number or a list, so it can be compared, taken apart with `match`, and used again inside another scene.

;;
;; N.B., as in tree.scm, `struct` has no place for docstrings, so its procedures
;; are defined again below, each under its docstring. src/js/scene paints these
;; structs, and makes one for an image file.

(struct scene (width height placements))
(struct image-at (x y image))
(struct image-at/center (x y image))

; The pixels of a scene that is not made of drawings. It is a placement that
; fills its scene, and `source` is a vector of rgb values that cannot be changed,
; or the picture that the browser read from a file.
(struct bitmap (width height source))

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

;; What this library needs of `drawing`, which a program may not have imported.
(define drawing? (js-var "drawing_drawingQ"))
(define drawing-width (js-var "drawing_drawingWidth"))
(define drawing-height (js-var "drawing_drawingHeight"))
(define solid-rectangle (js-var "drawing_solidRectangle"))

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

;;; (drawing->scene d) -> scene?
;;;  d : drawing?
;;; Returns a scene that shows `d` on a white background and is just big enough to hold it.
;;; @category scene, image, drawing->pixels, pixels->scene
(define-export drawing->scene
  (lambda (d)
    (let ([width (ceiling (drawing-width d))]
          [height (ceiling (drawing-height d))])
      (scene width height
             (list (image-at 0 0 (solid-rectangle width height "white"))
                   (image-at 0 0 d))))))

;;; (drawing->pixels d) -> pixels?
;;;  d : drawing?
;;; Returns a vector of rgb values corresponding to the pixels of the given drawing.
;;; @category image, pixel, drawing->scene
(define-export drawing->pixels (js-var "drawing_drawingToPixels"))

;;; (pixels? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is a vector of `rgb` values, the representation `scene->pixels` produces and `pixels->scene` consumes.
;;; @category image, pixel, typecheck, predicates, scene->pixels, pixels->scene
(define-export pixels? (js-var "scene_pixelsQ"))

(define frozen-copy (js-var "scene_frozenCopy"))

;;; (pixels->scene pixels width height) -> scene?
;;;  pixels : pixels?
;;;  width : nonnegative-integer?
;;;  height : nonnegative-integer?
;;; Returns a scene of the given size that shows `pixels`, which are read left-to-right and top-to-bottom and must number `width × height`. The scene keeps a copy, so changing the vector does not change it.
;;; @category scene, image, pixel, pixel-map, scene-get-pixel, scene->pixels
(define-export pixels->scene
  (lambda (pixels width height)
    (if (= (vector-length pixels) (* width height))
        (scene width height (list (bitmap width height (frozen-copy pixels))))
        (error (string-append "pixels->scene: expected " (number->string (* width height))
                              " pixels for a scene of this size, received "
                              (number->string (vector-length pixels)))))))

;;; (scene->pixels s) -> pixels?
;;;  s : scene?
;;; Returns the pixels of `s` as a new vector of `rgb` values, read left-to-right and top-to-bottom.
;;; @category scene, image, pixel, pixel-map, scene-get-pixel, pixels->scene
(define-export scene->pixels (js-var "scene_sceneToPixels"))

;;; (scene-get-pixel s x y) -> rgb?
;;;  s : scene?
;;;  x : integer?
;;;  y : integer?
;;; Returns the rgb value of the pixel at position `(x, y)` of `s`. A position outside the scene is transparent.
;;; @category scene, color, image, pixel, rgb, pixel-map, scene->pixels, pixels->scene
(define-export scene-get-pixel (js-var "scene_sceneGetPixel"))

;;; (pixel-map fn s) -> scene?
;;;  fn : procedure?
;;;  s : scene?
;;; Returns a scene that is the result of applying `fn` to each pixel (an rgb value) of `s`. `fn` must return an rgb value for each pixel it is given.
;;; @category scene, image, pixel, scene-get-pixel, scene->pixels, pixels->scene
(define-export pixel-map
  (lambda (fn s)
    ;; N.B., `pixels->scene` is called here without its contract (#553), and the
    ;; error should name `fn` in any case, so what it returned is checked here.
    (let ([pixels (vector-map fn (scene->pixels s))])
      (if (pixels? pixels)
          (pixels->scene pixels (scene-width s) (scene-height s))
          (error "pixel-map: expected fn to return an rgb value for each pixel")))))
