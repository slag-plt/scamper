; Counts the words of "Who Has Seen the Wind?" by Christina Rossetti (1872). The files of
; this project belong together: words.scm has the functions, and poem.txt the poem.
(import file)
(import "words.scm")

(define poem (words-in (file->string "poem.txt")))

(length poem)
(count-of "wind" poem)
(count-of "the" poem)
