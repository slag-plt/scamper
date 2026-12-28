; Week 2: the pieces of quilt.scm, which is in the same folder.
(import image)

;;; (patch color) -> drawing?
;;;   color : string?
;;; Returns one patch of a quilt.
(define-export patch
  (lambda (color)
    (overlay (circle 12 "solid" "white")
             (square 40 "solid" color))))

;;; (row colors) -> drawing?
;;;   colors : list?
;;; Returns patches beside each other, one of each color.
(define-export row
  (lambda (colors)
    (apply beside (map patch colors))))
