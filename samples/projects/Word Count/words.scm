; What main.scm needs to count words.

;;; (words-in text) -> list?
;;;   text : string?
;;; Returns the words of `text` in lower case, without punctuation.
(define-export words-in
  (lambda (text)
    (map string-downcase
         (string->words (list->string (filter #(not (member? % (list #\. #\, #\: #\?)))
                                              (string->list text)))))))

;;; (count-of word words) -> integer?
;;;   word : string?
;;;   words : list?
;;; Returns how often `word` is in `words`.
(define-export count-of
  (lambda (word words)
    (tally words #(equal? % word))))
