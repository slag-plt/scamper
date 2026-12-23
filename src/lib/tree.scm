;;; Binary trees: a value at the top, with a left and a right subtree below it.
;;; A tree is either the empty tree, `(leaf)`, or a node, `(node left right value)`, so a procedure over trees can take one apart with `match`.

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
