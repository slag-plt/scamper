import { describe, expect, test } from 'vitest'
import { runProgram } from './harness.js'

/** One case of Gradescope's results JSON, as the renderer emits it. */
interface Case {
  name: string
  status: string
  score: number
  max_score: number
  output: string
}

/**
 * Runs `src`, which must produce exactly one value, and parses that value's
 * rendering as JSON -- which is what the gradescope renderers emit.
 */
async function runJson<T>(src: string): Promise<T> {
  const lines = await runProgram(src)
  expect(lines).toHaveLength(1)
  return JSON.parse(lines[0]) as T
}

test('a suite renders as the JSON blob Gradescope reads', async () => {
  expect(
    await runJson(`
    (import test)
    (import gradescope)
    (gradescope-test-suite
      (list (test-case "add" equal? 4 (lambda () (+ 2 2)))
            (test-case "bad" equal? 5 (lambda () (+ 2 2)))))
    `),
  ).toEqual({
    tests: [
      {
        name: 'add',
        status: 'passed',
        score: 1,
        max_score: 1,
        output: 'Test "add"\n✅ Passed!',
      },
      {
        name: 'bad',
        status: 'failed',
        score: 0,
        max_score: 1,
        output: 'Test "bad"\n❌ Failed! Expected 5, received 4',
      },
    ],
  })
})

test('every kind of failure scores zero and carries its own message', async () => {
  const { tests } = await runJson<{ tests: Case[] }>(`
  (import test)
  (import gradescope)
  (gradescope-test-suite
    (list (test-result-error-expected "exp" 5 4)
          (test-result-error-exn "exn" "boom")
          (test-result-error-gen "gen" "just because")))
  `)
  expect(tests.map((t) => [t.name, t.status, t.score])).toEqual([
    ['exp', 'failed', 0],
    ['exn', 'failed', 0],
    ['gen', 'failed', 0],
  ])
  expect(tests.map((t) => t.output)).toEqual([
    'Test "exp"\n❌ Failed! Expected 5, received 4',
    'Test "exn"\n❌ Failed! Exception thrown: "boom"',
    'Test "gen"\n❌ Failed! just because',
  ])
})

test('an empty suite is an empty tests array, not an error', async () => {
  expect(
    await runJson(`
    (import gradescope)
    (gradescope-test-suite null)
    `),
  ).toEqual({ tests: [] })
})

// The point of a struct rather than a bare string: an instructor can build a
// case by hand, and a string output is used verbatim rather than re-rendered
// (which would print it with its quotes).
test('a hand-built test result renders on its own, with a string output verbatim', async () => {
  expect(
    await runJson(`
    (import gradescope)
    (gradescope-test-result "style" "passed" 2 3 "Nicely done.")
    `),
  ).toEqual({
    name: 'style',
    status: 'passed',
    score: 2,
    max_score: 3,
    output: 'Nicely done.',
  })
})

// The hand-built constructor is exported precisely so a bonus mark or a case
// worth more than a point can join a suite; it is already in final form.
test('a hand-built case passes through a suite unchanged', async () => {
  expect(
    await runJson(`
    (import test)
    (import gradescope)
    (gradescope-test-suite
      (list (test-result-ok "a")
            (gradescope-test-result "style" "passed" 2 3 "Nicely done.")))
    `),
  ).toEqual({
    tests: [
      {
        name: 'a',
        status: 'passed',
        score: 1,
        max_score: 1,
        output: 'Test "a"\n\u2705 Passed!',
      },
      {
        name: 'style',
        status: 'passed',
        score: 2,
        max_score: 3,
        output: 'Nicely done.',
      },
    ],
  })
})

// #723: an assignment graded out of 1 wants the fraction of tests passed, held
// below full marks. The overall score is Gradescope's own field, which takes
// the place of the sum of the tests' scores.
describe('a suite given a cap', () => {
  /** The JSON of a suite of `cases`, scored as a fraction up to `cap`. */
  const suite = (cases: string, cap: string) =>
    runJson<{ score: number; tests: Case[] }>(`
    (import test)
    (import gradescope)
    (gradescope-test-suite (list ${cases}) ${cap})
    `)

  const PASS = '(test-result-ok "a")'
  const FAIL = '(test-result-error-gen "b" "because")'

  test.each([
    { name: 'half passed', cases: `${PASS} ${FAIL}`, cap: '0.99', score: 0.5 },
    { name: 'none passed', cases: `${FAIL} ${FAIL}`, cap: '0.99', score: 0 },
    { name: 'all passed', cases: `${PASS} ${PASS}`, cap: '0.99', score: 0.99 },
    { name: 'all passed, no limit', cases: PASS, cap: '1', score: 1 },
    { name: 'no tests', cases: '', cap: '0.99', score: 0 },
  ])('$name: scores $score', async ({ cases, cap, score }) => {
    expect((await suite(cases, cap)).score).toBe(score)
  })

  test('weighs a hand-built case by its own points', async () => {
    const style = '(gradescope-test-result "style" "passed" 2 3 "Nice.")'
    // 1 of 1 and 2 of 3.
    expect((await suite(`${PASS} ${style}`, '0.99')).score).toBe(0.75)
  })

  test('still reports every test as it would without one', async () => {
    const { tests } = await suite(`${PASS} ${FAIL}`, '0.99')
    expect(tests.map((t) => [t.name, t.status, t.score, t.max_score])).toEqual([
      ['a', 'passed', 1, 1],
      ['b', 'failed', 0, 1],
    ])
  })

  test('must be a number', async () => {
    expect(
      await runProgram(`
      (import gradescope)
      (gradescope-test-suite null "0.99")
      `),
    ).toEqual([
      'Runtime error: (gradescope-test-suite) expected a number as the second argument, received string',
    ])
  })

  // 99 is the one to expect: a percentage, which would never limit anything.
  test.each(['99', '-1', '(sqrt -1)'])('cannot be %s', async (cap) => {
    expect(
      await runProgram(`
      (import gradescope)
      (gradescope-test-suite null ${cap})
      `),
    ).toEqual([
      'Runtime error: (error) gradescope-test-suite: expected a cap from 0 to 1, ex. 0.99',
    ])
  })

  test('is what the score accessor reads, which is #f without one', async () => {
    expect(
      await runProgram(`
      (import gradescope)
      (gradescope-test-suite-output-score (gradescope-test-suite null 1))
      (gradescope-test-suite-output-score (gradescope-test-suite null))
      `),
    ).toEqual(['0', '#f'])
  })
})

// gradescope-test-suite is the only way to build a suite, so its check on every
// element is the only check the renderer needs. See src/lib/gradescope.scm.
test('the raw suite constructor is not exported', async () => {
  expect(
    await runProgram(`
    (import gradescope)
    (gradescope-test-suite-output (list 1 2))
    `),
  ).toEqual([
    'Runtime error: Variable not found: gradescope-test-suite-output',
  ])
})

test('the suite accessors reach the cases it built', async () => {
  expect(
    await runProgram(`
    (import test)
    (import gradescope)
    (length (gradescope-test-suite-output-tests
              (gradescope-test-suite (list (test-result-ok "a") (test-result-ok "b")))))
    `),
  ).toEqual(['2'])
})

test('a list of something other than test results is an error', async () => {
  expect(
    await runProgram(`
    (import gradescope)
    (gradescope-test-suite (list 1 2))
    `),
  ).toEqual([
    'Runtime error: (error) gradescope-test-suite: expected a list of test results',
  ])
})

test('a non-list is caught by the contract', async () => {
  expect(
    await runProgram(`
    (import gradescope)
    (gradescope-test-suite 5)
    `),
  ).toEqual(['Runtime error: (gradescope-test-suite) expected a list as the first argument, received number'])
})

// The library is written in Scamper and calls its own struct constructors, so
// it has to keep working when its names are not in the importer's scope.
test('a qualified import works', async () => {
  expect(
    await runJson(`
    (import test)
    (import gradescope gs)
    (gs.gradescope-test-suite (list (test-result-ok "a")))
    `),
  ).toEqual({
    tests: [
      {
        name: 'a',
        status: 'passed',
        score: 1,
        max_score: 1,
        output: 'Test "a"\n✅ Passed!',
      },
    ],
  })
})
