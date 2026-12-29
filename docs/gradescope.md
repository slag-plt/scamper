# Grading Scamper work on Gradescope

A Gradescope autograder for Scamper is an ordinary Scamper program.
It imports the student's file, runs the tests written with the `test` library, and passes them to `gradescope-test-suite`, which prints the JSON Gradescope reads.

An autograder is built from three files in `gradescope/`:

| File | Role |
| --- | --- |
| `gradescope/autograder.scm` | the example harness, to copy and adapt |
| `gradescope/setup.sh` | installs Scamper when the autograder image is built |
| `gradescope/run_autograder` | runs the harness against a submission |

## Setup

1. Write the harness.
   Start from `gradescope/autograder.scm`: import the file the assignment asks students to submit [under a name](#importing-the-students-file), and end with a call to `gradescope-test-suite`.
2. Zip `setup.sh`, `run_autograder`, and the harness together, as three files at the top level of the archive rather than inside a folder.
3. Upload the zip on the assignment's *Configure Autograder* page with **Ubuntu 22.04** as the base image, and let it build.

Set the assignment's point value to the number of tests written.
Each test is worth one point, awarded only if it passed.
To report the fraction of tests passed instead, see [Scoring by fraction](#scoring-by-fraction).

**The assignment must ask for a specific file name.**
The harness imports the student's file by name, so a submission named anything else fails to import and scores zero.

The harness sees only the files of the submission, and the student's program only those too: `run_autograder` keeps the harness out of its reach, or it would find the answers there.
So a harness cannot import a file of your own, and a submitted `autograder.scm` does not displace it.

## Writing the harness

### Importing the student's file

Import it under a name of your choice, and use that for what the file defines:

```scheme
(import test)
(import gradescope)
(import "hw01.scm" student)

(test-case "double 4 is 8" equal? 8 (lambda () (student.double 4)))
```

Without the name, whatever the file exports replaces what the harness has under the same name, such as `test-case`, and the submission can decide its own score.

In the pattern of a `match`, a struct that the file defines keeps its plain name, as in `(match v [(point x y) x])`.

`run_autograder` shows the results without any renderer that a file set with `set-renderer!`, the harness included, and deletes the symbolic links of a submission.

**An autograder from before 2026-12-29 has to be changed**, since a submission can decide its own score there:

1. Import the student's file under a name, and use that for what it defines.
2. Replace `run_autograder` and `setup.sh` with the ones in `gradescope/`.
   If you had set `SCAMPER_REF`, see [Versioning](#versioning).
3. Upload the zip again, and have Gradescope grade the submissions again.

### The results

`gradescope-test-suite` takes a list of the test results produced by the `test` library's `test-case` and `test-exn`, and returns a value that prints as Gradescope's results JSON:

```scheme
(gradescope-test-suite
  (list (test-case "double 4 is 8" equal? 8 (lambda () (student.double 4)))
        (test-exn "double rejects a string" (lambda () (student.double "four")))))
```

Each test becomes one Gradescope test case, named by its description.
Its output is the message Scamper shows in the IDE, such as "Expected 8, received 16".

**A `test-exn` passes with any error**, also with the one that says that the file does not define `double`.
So a submission that does nothing gets that point.

For a case that is not worth one point — a bonus mark, or something scored by hand — construct it directly and include it in the same list:

```scheme
(gradescope-test-suite
  (list (test-case "double 4 is 8" equal? 8 (lambda () (student.double 4)))
        (gradescope-test-result "style" "passed" 2 3 "Nicely done.")))
```

### Scoring by fraction

Give `gradescope-test-suite` a second argument, a cap, to report the fraction of tests passed rather than how many:

```scheme
(gradescope-test-suite
  (list (test-case "double 4 is 8" equal? 8 (lambda () (student.double 4)))
        (test-exn "double rejects a string" (lambda () (student.double "four"))))
  0.99)
```

The submission's score is then a number from 0 to 1, but never more than the cap: here, 0.5 with one test passed, and 0.99 with both.
Use `1` for no limit.
Set the assignment's point value to 1 to match, however many tests there are.

The cap needs a release of Scamper later than 4.11.0.
An older one, pinned as [Versioning](#versioning) describes, rejects the second argument, and every submission scores zero.

The fraction is points earned over points possible, so a case built by hand counts for its own maximum score.
Students still see each test and whether it passed.

### Grading a view

The view of a `reactive-scene` returns a *scene*, a value that `equal?` can compare, so a harness can test it like any other procedure:

```scheme
(import test)
(import gradescope)
(import image)
(import "ball.scm" student)

(struct event-timer (time elapsed))

(gradescope-test-suite
  (list
    (test-case "the ball starts at the left" equal?
      (scene 200 60
        (list (image-at 0 20 (solid-circle 20 "red"))))
      (lambda () (student.ball-view 0)))
    (test-case "the ball moves right" equal? 5
      (lambda () (student.ball-update (event-timer 25 25) 0)))))
```

The `struct` is for the second test: `reactive` makes the messages that an update receives, but has no procedure to make one, so the harness defines the kind it needs, with the fields the documentation gives it.

+ **The assignment must ask for the view and the update by name.**
  Students can leave their call to `reactive-scene` in the file, since it does nothing in the autograder.
  Everything else that needs a page, such as `tag`, `button` and `reactive-container`, is still an error there, which at the top level scores zero.
+ **Two scenes are equal if they have the same size and place the same images at the same coordinates in the same order**, not if they look alike.
  To accept more than one answer, compare what matters, such as `(length (scene-placements (student.ball-view 0)))`.
+ **Text can be placed in a scene, but its size needs a browser.**
  A view that calls `drawing-width` or `beside` on a `text` reports an error in the autograder.

Scenes need a release of Scamper later than 4.11.0.

### Constraints

+ **The program's output is the results file.**
  Only the call to `gradescope-test-suite` may print.
  A stray top-level expression in the harness corrupts the JSON.
  A stray one in the student's file is harmless, since an imported file's output is discarded.
+ **A failing test is not an error.**
  `test-case` catches the exception a student's code throws and reports it as a failed test.
  An error *outside* a test — in the harness, or at the top level of a student's file — stops the run, and the student receives a zero with the error message.
+ **An `export` of a name that is not defined is such an error.**
  If a starter file listed every exercise in one `export`, a student who skipped one would receive a zero.
  Have students write `define-export` for each exercise instead.

## Versioning

`gradescope/setup.sh` clones this repository's `main` when the autograder image is built.
To pin a semester, so that later work on Scamper cannot change how already-submitted work is graded, set `SCAMPER_REF` at the top of `gradescope/setup.sh` to a [commit of `main`](https://github.com/slag-plt/scamper/commits/main), with all 40 of its digits:

```bash
SCAMPER_REF="${SCAMPER_REF:-<commit>}"
```

Take `run_autograder` and `setup.sh` from that commit too.
With an older Scamper than they are for, the autograder does not build.

Either way, the change takes effect when the autograder is rebuilt.

## When a submission will not run

If the student's file does not compile, one of its statements or imports fails, or the run exceeds `SCAMPER_TIMEOUT` seconds (120 by default), `gradescope/run_autograder` writes a zero with the error message as the submission's output.
