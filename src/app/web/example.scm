; Change a number or a color, and see what happens.
(import image)

(define house
  (lambda (size color)
    (above (triangle size "solid" "firebrick")
           (square size "solid" color))))

(house 80 "tan")

(beside (house 40 "gold")
        (house 60 "skyblue")
        (house 80 "plum"))
