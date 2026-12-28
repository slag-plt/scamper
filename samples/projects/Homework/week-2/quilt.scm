; Week 2: a quilt, with its patches from another file.
(import image)
(import "patches.scm")

(define colors (list "seagreen" "goldenrod" "steelblue"))

(above (row colors)
       (row (reverse colors))
       (row colors))
