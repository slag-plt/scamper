;;; Functions for images of every kind: drawings, scenes, and vectors of pixels. Importing `image` also imports everything in `color`, `drawing`, `scene`, and `canvas`.

;;
;; N.B., the loader is what includes those three (see `libraryIncludes` in
;; src/lib/index.ts), so their names are in scope here.

;;; (image? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is an image: a drawing, a scene, or a vector of pixels.
;;; @category image, predicates, typecheck, drawing?, scene?, pixels?
(define-export image?
  (lambda (v) (or (drawing? v) (scene? v) (pixels? v))))

;;; (image->pixels img) -> pixels?
;;;  img : image?
;;; Returns the pixels of `img` as a vector of rgb values, read left-to-right and top-to-bottom. A vector of pixels is returned as it is.
;;; @category image, pixel, image?, drawing->pixels, scene->pixels
(define-export image->pixels
  (lambda (img)
    (cond
      [(drawing? img) (drawing->pixels img)]
      [(scene? img) (scene->pixels img)]
      [else img])))

;;; (html? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is an HTML element.
;;; @category html, typecheck, predicates
(define-export html? (js-var "html_isElement"))

;;; (with-image-file callback) -> html?
;;;  callback : procedure?
;;; Returns a container with a file chooser that, when used, calls `callback` with the selected image, a scene, and replaces the container's contents with the output produced by `callback`.
;;; @category image, with-image-from-url, image-load
(define-export with-image-file (js-var "image_withImageFile"))

;;; (image-load fname) -> scene?
;;;  fname : string?
;;; Reads the image stored in the file named `fname` and returns it as a scene. Raises an error if the file does not exist, if its name does not end in an image extension such as `.png` or `.jpg`, or if its contents are not a readable image.
;;; @category image, image-save!, with-image-file, with-image-from-url
(define-export image-load (js-var "image_imageLoad"))

;;; (image-save! s fname) -> void?
;;;  s : scene?
;;;  fname : string?
;;; Writes `s` to the file named `fname`, creating the file if it does not exist and replacing its contents if it does. The image is written in the format `fname` names, which must be one of `.png`, `.jpg`, `.jpeg`, or `.webp`.
;;; @category image, image-load, scene
(define-export image-save! (js-var "image_imageSave"))

;;; (with-image-from-url url callback) -> any
;;;  url : string?
;;;  callback : procedure?
;;; Loads the image at `url` and passes it (as a scene) to `callback`. The output of `callback` is returned (and rendered to the screen if this is a top-level expression).
;;; @category image, with-image-file, image-load
(define-export with-image-from-url
  (lambda (url callback)
    (callback ((js-var "image_blockOnFetchImage") url))))
