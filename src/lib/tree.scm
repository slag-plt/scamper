;;; Binary trees: a value at the top, with a left and a right subtree below it.
;;; A tree is either the empty tree, `(leaf)`, or a node, `(node left right value)`, so a procedure over trees can take one apart with `match`. A tree that is not empty is shown as a picture, with a drawing in it drawn as itself and any other value written as code. For its code, use `value->string`, or choose "Values as Text" in the View menu.

;;
;; The library is these two structs and the procedures of the CSC 151 reading on
;; trees (#836).
;;
;; N.B., `struct` has no place for docstrings, which are also what checks the
;; arguments, so its procedures are defined again below, each under its docstring.

(struct leaf ())
(struct node (left right value))

; The struct's own `leaf`, since the one below also takes a value.
(define make-empty-tree leaf)

;;; (binary-tree? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is a binary tree: the empty tree or a node.
;;; @category trees, predicates, typecheck, leaf?, node?, empty-tree?
(define-export binary-tree?
  (lambda (v) (or (leaf? v) (node? v))))

;;; (leaf? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is the empty tree. A tree made by `(leaf value)` is a node, so it is not one.
;;; @category trees, predicates, typecheck, empty-tree?, node?, binary-tree?, leaf
(define-export leaf? leaf?)

;;; (node? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is a binary tree that is not empty.
;;; @category trees, predicates, typecheck, leaf?, empty-tree?, binary-tree?, node
(define-export node? node?)

;;; (node left right value) -> node?
;;;  left : binary-tree?
;;;  right : binary-tree?
;;;  value : any
;;; Returns a tree with `value` at its top and the subtrees `left` and `right`. `binary-tree` does the same, but takes the value first.
;;; @category trees, binary-tree, leaf, node-left, node-right, node-value
(define-export node node)

;;; (leaf [value]) -> binary-tree?
;;;  value : any
;;; Returns a tree with `value` at its top and no subtrees or, without a `value`, the empty tree. In a `match`, the pattern `(leaf)` is the empty tree, and `(node (leaf) (leaf) value)` is a tree made by `(leaf value)`.
;;; @category trees, empty-tree, node, binary-tree, leaf?
(define-export leaf
  ; A missing argument arrives as void, so a void `value` counts as missing too.
  (lambda (value)
    (if (void? value)
        (make-empty-tree)
        (node (make-empty-tree) (make-empty-tree) value))))

;;; (node-left t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of `t`.
;;; @category trees, binary-tree-left, node-right, node-value
(define-export node-left node-left)

;;; (node-right t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of `t`.
;;; @category trees, binary-tree-right, node-left, node-value
(define-export node-right node-right)

;;; (node-value t) -> any
;;;  t : node?
;;; Returns the value at the top of `t`.
;;; @category trees, binary-tree-top, node-left, node-right
(define-export node-value node-value)

;;; (empty-tree) -> binary-tree?
;;; Returns the empty tree, as `(leaf)` does.
;;; @category trees, leaf, empty-tree?
(define-export empty-tree
  (lambda () (make-empty-tree)))

;;; (empty-tree? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is the empty tree. A synonym for `leaf?`.
;;; @category trees, predicates, typecheck, leaf?, node?, binary-tree?, empty-tree
(define-export empty-tree? leaf?)

;;; (binary-tree value left right) -> node?
;;;  value : any
;;;  left : binary-tree?
;;;  right : binary-tree?
;;; Returns a tree with `value` at its top and the subtrees `left` and `right`. `node` does the same, but takes the value last.
;;; @category trees, node, leaf, empty-tree, binary-tree-top, binary-tree-left, binary-tree-right
(define-export binary-tree
  (lambda (value left right) (node left right value)))

;;; (binary-tree-top t) -> any
;;;  t : node?
;;; Returns the value at the top of `t`.
;;; @category trees, bt/t, node-value, binary-tree-left, binary-tree-right
(define-export binary-tree-top node-value)

;;; (binary-tree-left t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of `t`.
;;; @category trees, bt/l, node-left, binary-tree-top, binary-tree-right
(define-export binary-tree-left node-left)

;;; (binary-tree-right t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of `t`.
;;; @category trees, bt/r, node-right, binary-tree-top, binary-tree-left
(define-export binary-tree-right node-right)

;; The reading's short names. As in `cadr`, the letters apply from right to left:
;; `bt/tl` is the top of the left subtree.

;;; (bt/t t) -> any
;;;  t : node?
;;; Returns the value at the top of `t`. A synonym for `binary-tree-top`.
;;; @category trees, binary-tree-top, bt/l, bt/r
(define-export bt/t node-value)

;;; (bt/l t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of `t`. A synonym for `binary-tree-left`.
;;; @category trees, binary-tree-left, bt/t, bt/r
(define-export bt/l node-left)

;;; (bt/r t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of `t`. A synonym for `binary-tree-right`.
;;; @category trees, binary-tree-right, bt/t, bt/l
(define-export bt/r node-right)

;;; (bt/tl t) -> any
;;;  t : node?
;;; Returns the value at the top of the left subtree of `t`, i.e., `(bt/t (bt/l t))`.
;;; @category trees, bt/t, bt/ll, bt/rl
(define-export bt/tl
  (lambda (t) (bt/t (bt/l t))))

;;; (bt/ll t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of the left subtree of `t`, i.e., `(bt/l (bt/l t))`.
;;; @category trees, bt/l, bt/tl, bt/rl
(define-export bt/ll
  (lambda (t) (bt/l (bt/l t))))

;;; (bt/rl t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of the left subtree of `t`, i.e., `(bt/r (bt/l t))`.
;;; @category trees, bt/r, bt/tl, bt/ll
(define-export bt/rl
  (lambda (t) (bt/r (bt/l t))))

;;; (bt/tr t) -> any
;;;  t : node?
;;; Returns the value at the top of the right subtree of `t`, i.e., `(bt/t (bt/r t))`.
;;; @category trees, bt/t, bt/lr, bt/rr
(define-export bt/tr
  (lambda (t) (bt/t (bt/r t))))

;;; (bt/lr t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of the right subtree of `t`, i.e., `(bt/l (bt/r t))`.
;;; @category trees, bt/l, bt/tr, bt/rr
(define-export bt/lr
  (lambda (t) (bt/l (bt/r t))))

;;; (bt/rr t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of the right subtree of `t`, i.e., `(bt/r (bt/r t))`.
;;; @category trees, bt/r, bt/tr, bt/lr
(define-export bt/rr
  (lambda (t) (bt/r (bt/r t))))

;;; (bt/tll t) -> any
;;;  t : node?
;;; Returns the value at the top of the left subtree of the left subtree of `t`, i.e., `(bt/t (bt/l (bt/l t)))`.
;;; @category trees, bt/t, bt/lll, bt/rll
(define-export bt/tll
  (lambda (t) (bt/t (bt/l (bt/l t)))))

;;; (bt/lll t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of the left subtree of the left subtree of `t`, i.e., `(bt/l (bt/l (bt/l t)))`.
;;; @category trees, bt/l, bt/tll, bt/rll
(define-export bt/lll
  (lambda (t) (bt/l (bt/l (bt/l t)))))

;;; (bt/rll t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of the left subtree of the left subtree of `t`, i.e., `(bt/r (bt/l (bt/l t)))`.
;;; @category trees, bt/r, bt/tll, bt/lll
(define-export bt/rll
  (lambda (t) (bt/r (bt/l (bt/l t)))))

;;; (bt/trl t) -> any
;;;  t : node?
;;; Returns the value at the top of the right subtree of the left subtree of `t`, i.e., `(bt/t (bt/r (bt/l t)))`.
;;; @category trees, bt/t, bt/lrl, bt/rrl
(define-export bt/trl
  (lambda (t) (bt/t (bt/r (bt/l t)))))

;;; (bt/lrl t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of the right subtree of the left subtree of `t`, i.e., `(bt/l (bt/r (bt/l t)))`.
;;; @category trees, bt/l, bt/trl, bt/rrl
(define-export bt/lrl
  (lambda (t) (bt/l (bt/r (bt/l t)))))

;;; (bt/rrl t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of the right subtree of the left subtree of `t`, i.e., `(bt/r (bt/r (bt/l t)))`.
;;; @category trees, bt/r, bt/trl, bt/lrl
(define-export bt/rrl
  (lambda (t) (bt/r (bt/r (bt/l t)))))

;;; (bt/tlr t) -> any
;;;  t : node?
;;; Returns the value at the top of the left subtree of the right subtree of `t`, i.e., `(bt/t (bt/l (bt/r t)))`.
;;; @category trees, bt/t, bt/llr, bt/rlr
(define-export bt/tlr
  (lambda (t) (bt/t (bt/l (bt/r t)))))

;;; (bt/llr t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of the left subtree of the right subtree of `t`, i.e., `(bt/l (bt/l (bt/r t)))`.
;;; @category trees, bt/l, bt/tlr, bt/rlr
(define-export bt/llr
  (lambda (t) (bt/l (bt/l (bt/r t)))))

;;; (bt/rlr t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of the left subtree of the right subtree of `t`, i.e., `(bt/r (bt/l (bt/r t)))`.
;;; @category trees, bt/r, bt/tlr, bt/llr
(define-export bt/rlr
  (lambda (t) (bt/r (bt/l (bt/r t)))))

;;; (bt/trr t) -> any
;;;  t : node?
;;; Returns the value at the top of the right subtree of the right subtree of `t`, i.e., `(bt/t (bt/r (bt/r t)))`.
;;; @category trees, bt/t, bt/lrr, bt/rrr
(define-export bt/trr
  (lambda (t) (bt/t (bt/r (bt/r t)))))

;;; (bt/lrr t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of the right subtree of the right subtree of `t`, i.e., `(bt/l (bt/r (bt/r t)))`.
;;; @category trees, bt/l, bt/trr, bt/rrr
(define-export bt/lrr
  (lambda (t) (bt/l (bt/r (bt/r t)))))

;;; (bt/rrr t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of the right subtree of the right subtree of `t`, i.e., `(bt/r (bt/r (bt/r t)))`.
;;; @category trees, bt/r, bt/trr, bt/lrr
(define-export bt/rrr
  (lambda (t) (bt/r (bt/r (bt/r t)))))

;;
;; The picture of a tree: each value above its subtrees, joined to them by lines.
;;

(define set-renderer! (js-var "renderer_setRenderer"))
(define rgb (js-var "color_rgb"))
(define drawing? (js-var "drawing_drawingQ"))
(define rectangle (js-var "drawing_rectangle"))
(define ellipse (js-var "drawing_ellipse"))
(define path (js-var "drawing_path"))
(define text (js-var "drawing_text"))
(define beside/align (js-var "drawing_besideAlign"))
(define above/align (js-var "drawing_aboveAlign"))
(define overlay (js-var "drawing_overlay"))
(define overlay/align (js-var "drawing_overlayAlign"))
(define drawing-width (js-var "drawing_drawingWidth"))
(define drawing-height (js-var "drawing_drawingHeight"))
(define drawing-description (js-var "drawing_drawingDescription"))
(define redescribe (js-var "drawing_redescribe"))

; A tree with more nodes, or whose picture is wider or higher than so many pixels,
; is written as code: a browser needs a lot of memory for a large picture, and
; shows nothing at all for one that is larger still.
(define max-nodes 200)
(define max-size 4000)

; Returns `n` less the number of nodes in `t`, or some number below 0 if there are
; more than that. It stops counting then.
(define count-down
  (lambda (n t)
    (if (or (< n 0) (leaf? t))
        n
        (count-down (count-down (- n 1) (node-left t)) (node-right t)))))

; What the picture shows for a value, cut short if it is long.
(define value->label
  (lambda (v)
    (let ([s (value->string v)])
      (if (<= (string-length s) 40)
          s
          (string-append (substring s 0 39) "…")))))

; In words, for a screen reader.
(define describe
  (lambda (t)
    (let ([v (if (drawing? (node-value t))
                 (drawing-description (node-value t))
                 (value->label (node-value t)))]
          [side (lambda (name subtree)
                  (string-append name ": " (describe subtree)))]
          [left (node-left t)]
          [right (node-right t)])
      (cond
        [(and (leaf? left) (leaf? right)) v]
        [(leaf? right) (string-append v " (" (side "left" left) ")")]
        [(leaf? left) (string-append v " (" (side "right" right) ")")]
        [else (string-append v " (" (side "left" left) ", " (side "right" right) ")")]))))

; Returns the value of a node in an oval, without which a tree of one node would look
; the same as its value.
(define draw-value
  (lambda (v color)
    (let ([inside (if (drawing? v) v (text (value->label v) 16 color))])
      (overlay inside
               (ellipse (max 30 (+ 14 (* 1.15 (drawing-width inside))))
                        (if (drawing? v) (+ 14 (* 1.15 (drawing-height v))) 30)
                        "outline" color)))))

(define space
  (lambda (width height)
    (rectangle width height "solid" (rgb 0 0 0 0))))

; Returns a pair of the picture of `t` and the x at which a line to it ends: the
; middle of its value.
(define draw-tree
  (lambda (t color)
    (if (leaf? t)
        (pair (space 20 1) 10)
        (let ([value (draw-value (node-value t) color)]
              [half (/ (drawing-width value) 2)])
          (if (and (leaf? (node-left t)) (leaf? (node-right t)))
              (pair value half)
              (draw-above value half color (node-left t) (node-right t)))))))

; Draws `value` above and between the pictures of its subtrees.
(define draw-above
  (lambda (value half color left right)
    (let ([l (draw-tree left color)]
          [r (draw-tree right color)]
          [gap 14]
          [below (beside/align "top" (car l) (space gap 1) (car r))]
          [left-x (cdr l)]
          [right-x (+ (drawing-width (car l)) gap (cdr r))]
          [x (/ (+ left-x right-x) 2)]
          [line-to (lambda (subtree to-x)
                     (path (drawing-width below) 24
                           (if (leaf? subtree) null (list (pair x 0) (pair to-x 24)))
                           "outline" color))]
          [lines (overlay/align "left" "top"
                                (line-to left left-x) (line-to right right-x))]
          ; How far a wide value sticks out to the left of what is below it.
          [out (max 0 (- half x))])
      (pair (above/align "left"
              (beside/align "top" (space (max 0 (- x half)) 1) value)
              (beside/align "top" (space out 1) (above/align "left" lines below)))
            (+ x out)))))

; Returns the picture of `t`, or its code if that would be too large.
(define show-tree
  (lambda (t)
    (if (< (count-down max-nodes t) 0)
        (value->string t)
        (let ([picture (car (draw-tree t (if (dark-mode?) (rgb 255 255 255) (rgb 0 0 0))))])
          (if (> (max (drawing-width picture) (drawing-height picture)) max-size)
              (value->string t)
              (redescribe picture (string-append "binary tree: " (describe t))))))))

(set-renderer! node? show-tree)

; As code: the pictures would be made only to be thrown away.
(set-renderer! node? (lambda (t) t) "text")
