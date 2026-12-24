; libs.scm -- a tour of the Scamper libraries, one section each.
;
; Every statement produces a value rather than starting playback or waiting for
; a click, so the file can be run start to finish and read as a transcript. Open
; it in the IDE to see the drawings, charts, and widgets rendered.
;
; Unlike showcase.scm, this file needs a browser: elements, reactive components
; and the pixels of a drawing do not exist without one, so it does not run under
; `npm run cli`.
;
; The `file` library is not shown here. Its functions read and write a user's
; own files, so they need a file system to talk to and there is nothing sensible
; for a sample to open.
;
; A file's imports come before everything else in it, so they are all here.
; `image` already includes `scene`, as it does `color` and `drawing`: that import
; only matters to a program without `image`.
(import image)
(import scene)
(import data)
(import music)
(import html)
(import reactive)
(import lab)
(import rex)
(import tree)
(import renderer)
(import section)
(import test)

; ---------------------------------------------------------------------------
; prelude -- always available, no import needed
; ---------------------------------------------------------------------------

(range 5)
(map #(* % %) (range 5))
(string-append "scam" "per")

; ---------------------------------------------------------------------------
; image -- shapes, combined into pictures, and the colors they are drawn in
; ---------------------------------------------------------------------------

; A shape is a value like any other, described by its size, whether it is
; filled, and its color.
(circle 50 "solid" "cornflowerblue")
(rectangle 80 30 "outline" "black")
(triangle 40 "solid" "seagreen")

; Pictures are built by putting shapes next to, above, or on top of each other.
(beside (circle 40 "solid" "red")
        (circle 40 "solid" "gold")
        (circle 40 "solid" "green"))

(above (rectangle 60 20 "solid" "tomato")
       (rectangle 60 20 "solid" "orange"))

(overlay (circle 20 "solid" "white")
         (circle 50 "solid" "midnightblue"))

(rotate 30 (square 50 "solid" "purple"))

(text "Scamper" 24 "black")

; A color is a value too, and can be taken apart and recombined.
(rgb 255 128 0)
(rgb-red (color-name->rgb "teal"))
(rgb-lighter (rgb 100 100 100))
(rgb->hsv (rgb 255 0 0))

; The `color-` procedures take a color in any form: a name, an rgb or an hsv.
(color-hue "teal")
(color-complement (hsv 180 100 50))

; A drawing knows its own dimensions.
(drawing-width (circle 50 "solid" "red"))

; ---------------------------------------------------------------------------
; scene -- placing images at precise coordinates
; ---------------------------------------------------------------------------

; Where `drawing` composes shapes, `scene` places them. A scene has a size and a
; list of placements, and later ones cover earlier ones.
(define sun-and-house
  (scene 200 100
    (list (image-at 0 0 (outlined-rectangle 199 99 "black"))
          (image-at/center 50 45 (solid-circle 60 "orange"))
          (image-at 110 20 (solid-square 60 "steelblue"))
          (image-at 10 80 (text "placed in a scene" 12 "black")))))
sun-and-house

; A scene is an image too, so it can be placed in another one.
(scene 200 60
  (list (image-at -100 0 sun-and-house)
        (image-at 100 0 sun-and-house)))

; Any image can be read pixel by pixel, and `pixel-map` changes them all.
(define dot (drawing->scene (solid-circle 40 "teal")))
(scene-get-pixel dot 20 20)
(pixel-map rgb-complement dot)

; ---------------------------------------------------------------------------
; data -- charts and tabular data
; ---------------------------------------------------------------------------

(plot-category
  (list "red" "green" "blue")
  (dataset-bar "votes" (list 8 5 12)))

(plot-linear
  (dataset-line "squares" (map #(pair % (* % %)) (range 10))))

(parse-csv "name,score\nAda,95\nAlan,91")
(tally-all (list "a" "b" "a" "c" "a"))

; ---------------------------------------------------------------------------
; music -- compositions
; ---------------------------------------------------------------------------

; A note is a MIDI number and a duration; `seq` plays compositions one after
; another and `par` plays them at the same time.
(note 60 qn)
(seq (note 60 qn) (note 62 qn) (note 64 hn))
(par (note 60 wn) (note 64 wn) (note 67 wn))
(repeat 2 (seq (note 60 en) (rest en)))

; A mod wraps a composition to change how it is played.
(mod (tempo qn 120)
     (seq (note 60 qn) (note 64 qn) (note 67 hn)))

; A composition is only a value until it is handed to `play-composition`, which
; is left to the reader so that opening this file stays quiet.

; ---------------------------------------------------------------------------
; html -- buttons, text areas, and raw elements
; ---------------------------------------------------------------------------

; A button's callback is run for its effect, so the interesting ones change
; something the reader can see -- here, an element defined above it. Drawings and
; scenes can go inside an element, as text can.
(define panel (tag "div" (solid-circle 50 "lightgray")))
panel
(button "color the circle"
        (lambda () (tag-set-children! panel (solid-circle 50 "orchid"))))

(text-area "notes")
(tag "p" "an ordinary paragraph element")

; ---------------------------------------------------------------------------
; reactive -- components that respond to events
; ---------------------------------------------------------------------------

; A reactive component is a model, a view that returns the scene that shows it, an
; update that responds to events, and as many subscriptions as it needs. This one
; counts the clicks and key presses it receives, so it takes two.
(reactive-scene 0
  (lambda (st)
    (scene 200 60
      (list (image-at 0 0 (outlined-rectangle 199 59 "black"))
            (image-at/center 100 30
              (text (string-append "events: " (number->string st)) 16 "black")))))
  (lambda (msg st)
    (match msg
      [(event-mouse-click btn x y) (+ st 1)]
      [(event-key-up key) (+ st 1)]))
  (on-mouse-click)
  (on-key-up))

; ---------------------------------------------------------------------------
; lab -- structuring a worksheet
; ---------------------------------------------------------------------------

(title "A Lab About Colors")
(part "Part 1: Mixing")
(problem "Write a function that averages two colors.")
(description "Use rgb-average and check it against a color you know.")

; ---------------------------------------------------------------------------
; rex -- regular expressions
; ---------------------------------------------------------------------------

(define digits (rex-repeat (rex-char-range #\0 #\9)))
(rex-matches? digits "12345")
(rex-find-matches (regex "[a-z]+") "one two three")
(rex-split-string (regex ",") "a,b,c")
(rex->string digits)

; ---------------------------------------------------------------------------
; tree -- binary trees
; ---------------------------------------------------------------------------

; (leaf) is the empty tree, and (leaf v) is a tree holding only v.
(define management
  (binary-tree "CEO"
    (binary-tree "Head of Engineering"
      (leaf "Software Developer")
      (leaf "Tester"))
    (leaf "Head of Legal")))
management
(bt/tl management)

(define tree-size
  (lambda (t)
    (match t
      [(leaf) 0]
      [(node l r _) (+ 1 (tree-size l) (tree-size r))])))
(tree-size management)

; ---------------------------------------------------------------------------
; renderer -- saying how values are shown
; ---------------------------------------------------------------------------

(struct fraction (num den))
(set-renderer! fraction?
  (lambda (f)
    (string-append (number->string (fraction-num f)) "/"
                   (number->string (fraction-den f)))))
(list (fraction 1 2) (fraction 3 4))

; ---------------------------------------------------------------------------
; section -- filling in some of a procedure's arguments
; ---------------------------------------------------------------------------

; One letter per argument: v is given now, and * later.
(map (Sf*v - 1) (list 1 2 3))
((Sfv*v substring "abcdef" 4) 1)

; ---------------------------------------------------------------------------
; test -- checking that code does what it should
; ---------------------------------------------------------------------------

(test-case "adding two numbers"
  equal? 4
  (lambda () (+ 2 2)))

(test-case "a failing case reports what it got instead"
  equal? 5
  (lambda () (+ 2 2)))

(test-exn "dividing by a non-number raises an error"
  (lambda () (/ 1 "two")))

; ---------------------------------------------------------------------------
; audio -- synthesized sound
; ---------------------------------------------------------------------------

; The `audio` library builds sound from oscillators and filters, and needs a
; real browser audio context to do it -- so, like playback above, it is left to
; the reader rather than run here:
;
;   (import audio)
;   (define ctx (audio-context 44100))
;   (play-sample (audio-pipeline ctx (oscillator-node ctx "sine" 440)))
