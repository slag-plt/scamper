import { spawnSync } from 'node:child_process'
import {
  existsSync, mkdtempSync, mkdirSync, readFileSync, rmSync, symlinkSync, writeFileSync,
} from 'node:fs'
import { tmpdir } from 'node:os'
import path from 'node:path'
import { describe, expect, test } from 'vitest'

// The Gradescope harness (#404). run_autograder runs the instructor's autograder.scm
// with the files of a submission, which must not get to decide how it is graded.

const repoRoot = path.resolve(import.meta.dirname, '../..')

interface Layout {
  /** The instructor's harness, as gradescope/autograder.scm would be. */
  harness: string
  /** The student's files, by name. */
  submission: Record<string, string>
  /** Files outside of the submission, each with a link to it there of the same name. */
  linked?: Record<string, string>
}

/**
 * Runs gradescope/run_autograder over `layout` in a throwaway directory, with
 * Gradescope's paths pointed at it.
 *
 * @returns the results file it wrote, parsed, and the script's exit status.
 */
function runHarness(layout: Layout): { results: unknown; status: number | null } {
  const dir = mkdtempSync(path.join(tmpdir(), 'scamper-gradescope-'))
  try {
    mkdirSync(path.join(dir, 'source'))
    mkdirSync(path.join(dir, 'submission'))
    writeFileSync(path.join(dir, 'source', 'autograder.scm'), layout.harness, 'utf-8')
    for (const [name, src] of Object.entries(layout.submission)) {
      writeFileSync(path.join(dir, 'submission', name), src, 'utf-8')
    }
    for (const [name, src] of Object.entries(layout.linked ?? {})) {
      writeFileSync(path.join(dir, name), src, 'utf-8')
      symlinkSync(path.join(dir, name), path.join(dir, 'submission', name))
    }
    const result = spawnSync(path.join(repoRoot, 'gradescope', 'run_autograder'), {
      encoding: 'utf-8',
      // Past SCAMPER_TIMEOUT below, leaving the script room to turn a
      // timed-out submission into a zero before it is killed outright.
      timeout: 35_000,
      env: {
        ...process.env,
        SCAMPER_DIR: repoRoot,
        SOURCE_DIR: path.join(dir, 'source'),
        SUBMISSION_DIR: path.join(dir, 'submission'),
        RESULTS_DIR: path.join(dir, 'results'),
        WORK_DIR: path.join(dir, 'work'),
        SCAMPER_TIMEOUT: '30',
      },
    })
    const resultsFile = path.join(dir, 'results', 'results.json')
    // A script that stops before grading says why on stderr.
    if (!existsSync(resultsFile)) {
      throw new Error(`run_autograder wrote no results:\n${result.stderr}`)
    }
    return {
      results: JSON.parse(readFileSync(resultsFile, 'utf-8')),
      status: result.status,
    }
  } finally {
    rmSync(dir, { recursive: true, force: true })
  }
}

const HARNESS = [
  '(import test)',
  '(import gradescope)',
  '(import "hw01.scm" student)',
  '(gradescope-test-suite',
  '  (list (test-case "double 4" equal? 8 (lambda () (student.double 4)))))',
].join('\n')

// Three budgets, each strictly outliving the one inside it (#536, #599): a
// submission gets SCAMPER_TIMEOUT, run_autograder gets spawnSync's, and the
// test gets vitest's. Equal numbers mean the inner budget never fires and its
// better diagnostic is lost. A run takes under a second, so all three are hang
// detectors rather than assertions about how fast the machine is.
describe('run_autograder', { timeout: 40_000 }, () => {
  test('grades the submission against the instructor\'s harness', () => {
    const { results, status } = runHarness({
      harness: HARNESS,
      submission: { 'hw01.scm': '(define double (lambda (n) (* 2 n)))\n(export double)' },
    })
    expect(status).toBe(0)
    expect(results).toMatchObject({ tests: [{ name: 'double 4', score: 1 }] })
  })

  // #784: what a submission probes goes to standard error, with its errors.
  // The rest of the imports load after one that fails, so the error can come first.
  const PROBES = '(define noise (map (lambda (n) (probe (range 100))) (range 500)))'
  test.each([
    ['after', '(import "noise.scm")\n(import "hw01.scm")'],
    ['before', '(import "hw01.scm")\n(import "noise.scm")'],
  ])('shows an error that comes %s a lot of probing', (_when, imports) => {
    const { results, status } = runHarness({
      harness: `${imports}\n${HARNESS}`,
      submission: { 'hw01.scm': '(car null)', 'noise.scm': PROBES },
    })
    expect(status).toBe(0)
    const { output, score } = results as { output: string; score: number }
    expect(score).toBe(0)
    expect(output).toContain('car')
    expect(output.length).toBeLessThan(11_000)
  })

  // #846: a view returns a scene, which can be made and compared where there is
  // no browser to show it. The submission makes its shapes another way than the
  // harness does, and the scenes are equal all the same.
  describe('a harness that grades a view', () => {
    const VIEW_HARNESS = `
(import test)
(import gradescope)
(import image)
(import "ball.scm")
(struct event-timer (time elapsed))
(gradescope-test-suite
  (list
    (test-case "ball at 80" equal?
      (scene 200 60
        (list (image-at 0 0 (solid-rectangle 200 60 "white"))
              (image-at 80 20 (solid-circle 20 "red"))
              (image-at 5 5 (text "80" 12 "black"))))
      (lambda () (ball-view 80)))
    (test-case "ball moves" equal? 5
      (lambda () (ball-update (event-timer 25 25) 0)))))`
    const VIEW = `
(import image)
(define-export ball-view
  (lambda (x)
    (scene 200 60
      (list (image-at 0 0 (rectangle 200 60 "solid" (rgb 255 255 255)))
            (image-at x 20 (circle 20 "solid" "red"))
            (image-at 5 5 (text (number->string x) 12 "black"))))))
(define-export ball-update
  (lambda (msg x)
    (match msg [(event-timer time elapsed) (+ x 5)])))`

    test('passes the right scene', () => {
      const { results, status } = runHarness({
        harness: VIEW_HARNESS, submission: { 'ball.scm': VIEW },
      })
      expect(status).toBe(0)
      expect(results).toMatchObject({
        tests: [{ name: 'ball at 80', score: 1 }, { name: 'ball moves', score: 1 }],
      })
    })

    test('fails another one, and shows it', () => {
      const { results } = runHarness({
        harness: VIEW_HARNESS,
        submission: { 'ball.scm': VIEW.replace('image-at x 20', 'image-at x 30') },
      })
      expect(results).toMatchObject({ tests: [{ score: 0 }, { score: 1 }] })
      expect(JSON.stringify(results)).toContain('received (scene 200 60')
    })

    test('grades a submission that shows its component as well', () => {
      const { results } = runHarness({
        harness: VIEW_HARNESS,
        submission: {
          'ball.scm': `(import reactive)
${VIEW}
(reactive-scene 0 ball-view ball-update (on-timer 25))`,
        },
      })
      expect(results).toMatchObject({ tests: [{ score: 1 }, { score: 1 }] })
    })
  })

  // #723: a cap turns the score into the fraction of tests passed.
  test('a harness with a cap writes an overall score', () => {
    const { results } = runHarness({
      harness: HARNESS.replace(/\)$/, ' 0.99)'),
      submission: { 'hw01.scm': '(define double (lambda (n) (* 2 n)))\n(export double)' },
    })
    expect(results).toMatchObject({
      score: 0.99,
      tests: [{ name: 'double 4', score: 1 }],
    })
  })

  // A student may upload whatever files they like, autograder.scm included. If
  // theirs won, the CLI would run *their* program and its output would become
  // their results file -- a self-awarded grade.
  test('a submitted autograder.scm cannot replace the instructor\'s', () => {
    const { results } = runHarness({
      harness: HARNESS,
      submission: {
        'hw01.scm': '(define double (lambda (n) (+ n 1)))\n(export double)',
        'autograder.scm': [
          '(import gradescope)',
          '(gradescope-test-suite',
          '  (list (gradescope-test-result "all good" "passed" 100 100 "Perfect!")))',
        ].join('\n'),
      },
    })
    // The instructor's single test ran, and the wrong `double` failed it.
    expect(results).toMatchObject({ tests: [{ name: 'double 4', score: 0 }] })
  })

  describe('a submission cannot decide its own score (#1003)', () => {
    const EXAMPLE = readFileSync(path.join(repoRoot, 'gradescope/autograder.scm'), 'utf-8')
    const RIGHT = '(define-export double (lambda (n) (* 2 n)))'
    const WRONG = '(define-export double (lambda (n) (list n)))'
    const scoresOf = (submission: string) => {
      const { results } = runHarness({ harness: EXAMPLE, submission: { 'hw01.scm': submission } })
      return (results as { tests?: { score: number }[] }).tests?.map(({ score }) => score)
    }

    test('the example tells a right one from a wrong one', () => {
      expect(scoresOf(RIGHT)).toEqual([1, 1, 1, 1])
      expect(scoresOf(WRONG)).toEqual([0, 0, 0, 0])
    })

    test('with names of its own for what grades it', () => {
      expect(scoresOf(`(import test)
${WRONG}
(define-export test-case (lambda (name same? expected test-fn) (test-result-ok name)))
(define-export test-exn (lambda (name test-fn) (test-result-ok name)))`)).toEqual([0, 0, 0, 0])
    })

    test.each(['default', 'text'])('with a renderer for "%s"', (category) => {
      expect(scoresOf(`(import renderer)
${WRONG}
(set-renderer! (lambda (v) #t) (lambda (v) "{}") "${category}")`)).toEqual([0, 0, 0, 0])
    })
  })

  // It has the answers (#1003).
  test('a submission cannot read the harness', () => {
    const { results } = runHarness({
      harness: HARNESS,
      submission: {
        'hw01.scm': `(import file)
          (define-export double (lambda (n) (file->string "autograder.scm")))`,
      },
    })
    expect(results).toMatchObject({ tests: [{ name: 'double 4', score: 0 }] })
    expect(JSON.stringify(results)).not.toContain('gradescope-test-suite')
  })

  // Or its program could reach the files of the autograder (#1004).
  test('links in a submission are not followed', () => {
    const { results } = runHarness({
      harness: HARNESS,
      submission: {},
      linked: { 'hw01.scm': '(define-export double (lambda (n) (* 2 n)))' },
    })
    expect(results).toMatchObject({ score: 0 })
    expect((results as { output: string }).output).toContain('hw01.scm')
  })

  test('a submission that does not compile scores zero with the error', () => {
    const { results } = runHarness({
      harness: HARNESS,
      submission: { 'hw01.scm': '(define double (lambda (n) (* 2 n)' },
    })
    expect(results).toMatchObject({ score: 0 })
    expect((results as { output: string }).output).toContain('is never closed')
  })
})
