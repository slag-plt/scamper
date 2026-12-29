;; An example Gradescope harness. Replace the tests with your own, and make the
;; imported file name match what the assignment asks students to submit.
;;
;; The rules are simple:
;;
;;   + the student's file is imported by name: run_autograder has this program use
;;     the files of the submission;
;;   + it is imported under a name, here `student`, and what it defines is used as
;;     `student.double`. Without one, a file that defines its own `test-case` would
;;     replace the one that grades it;
;;   + the last expression must be the call to gradescope-test-suite, and
;;     nothing else may print, since this program's output *is* results.json.

(import test)
(import gradescope)
(import "hw01.scm" student)

(gradescope-test-suite
  (list
    (test-case "double 4 is 8" equal? 8 (lambda () (student.double 4)))
    (test-case "double 0 is 0" equal? 0 (lambda () (student.double 0)))
    (test-case "double -3 is -6" equal? -6 (lambda () (student.double -3)))
    (test-exn "double rejects a string" (lambda () (student.double "four")))))
