import { beforeEach, describe, expect, test, vi } from 'vitest'
import { localBackend, setBackend } from '../../src/fs'
import { LoggingChannel, mkList } from '../../src/lpm'
import Scamper, { initialize } from '../../src/scamper'
import { MockFileSystem } from '../stubs/mock-file-system'
import { reductionTrace, runProgram as runWithRanges } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/848
//
// `Fiber.handleError` called the handler itself, from inside the scheduler's
// error path, so nothing that a step does around a call was done around this
// one. An error or a suspension from the call escaped and ended the run, and a
// native handler left its frame finished but never completed, which the next
// step reported as an ICE.

await initialize()

beforeEach(async () => {
  const fs = await MockFileSystem.create()
  await fs.saveFile('notes.txt', 'hello')
  setBackend(localBackend(fs))
})

const run = (src: string) => runWithRanges(src, { stripRanges: true })

const ARITY = 'Arity mismatch in function call: expected 0 arguments, got 1'

describe('#848: a handler that fails as soon as it is called', () => {
  test('is one error, and the program goes on', async () => {
    expect(await runWithRanges(`
      (with-handler (lambda () 1) (lambda () (car 5)))
      (display "after")
    `)).toEqual([`Runtime error [1:1-1:48]: ${ARITY}`, '"after"'])
  })

  test('is caught by the handler around it', async () => {
    expect(await run(`
      (with-handler
        (lambda (msg) (string-append "outer: " msg))
        (lambda () (with-handler (lambda () 1) (lambda () (car 5)))))
    `)).toEqual([`"outer: ${ARITY}"`])
  })

  test('can be `error`, to raise the message again', async () => {
    expect(await run(`
      (with-handler error (lambda () (error "boom")))
      (with-handler string-length (lambda () (with-handler error (lambda () (error "boom")))))
    `)).toEqual(['Runtime error: (error) boom', '4'])
  })
})

describe('#848: a handler that is a library procedure', () => {
  test('gives its result, and the program goes on', async () => {
    expect(await run(`
      (with-handler string-length (lambda () (error "boom")))
      (display "after")
    `)).toEqual(['4', '"after"'])
  })

  test.each([
    ['an argument', '(+ 1 (with-handler string-length (lambda () (error "boom"))) 10)', '15'],
    ['a definition', '(define x (with-handler string-length (lambda () (error "boom"))))\nx', '4'],
    [
      'the end of a function',
      '(define f (lambda () (with-handler string-length (lambda () (error "boom")))))\n(+ 1 (f))',
      '5',
    ],
    [
      'a function given to another',
      '(map (lambda (s) (with-handler string-length (lambda () (error s)))) (list "a" "bb"))',
      '(list 1 2)',
    ],
  ])('works as %s', async (_where, src, expected) => {
    expect(await run(src)).toEqual([expected])
  })

  test('or a struct\'s constructor', async () => {
    expect(await run(`
      (struct failure (msg))
      (with-handler failure (lambda () (error "boom")))
    `)).toEqual(['(failure "boom")'])
  })

  test('can wait for something, such as a file being read', async () => {
    expect(await run(`
      (import file)
      (with-handler file->string (lambda () (error "notes.txt")))
      (display "after")
    `)).toEqual(['"hello"', '"after"'])
  })

  test('is a step of a trace like any other', async () => {
    expect(await reductionTrace(
      '(+ 1 (with-handler string-length (lambda () (error "boom"))))',
    )).toEqual([
      '(+ 1 (with-handler string-length (lambda () (error "boom"))))',
      '(+ 1 4)',
      '5',
    ])
  })
})

// The other places that hand an error to `handleError`.

test('#848: handlers work for an error raised while waiting for a file', async () => {
  expect(await run(`
    (with-handler string-upcase (lambda () (with-file "none" (lambda (s) s))))
    (with-handler (lambda () 1) (lambda () (with-file "none" (lambda (s) s))))
    (display "after")
  `)).toEqual([
    '"FILE \\"NONE\\" DOES NOT EXIST"',
    `Runtime error: ${ARITY}`,
    '"after"',
  ])
})

test('#848: a library procedure works as a handler in a renderer', async () => {
  expect(await run(`
    (import renderer)
    (struct box (v))
    (set-renderer! box?
      (lambda (b) (with-handler string-upcase (lambda () (error "boom")))) "text")
    (list (box 1))
  `)).toEqual(['void', '(list BOOM)'])
})

test('#848: a library procedure works as a handler in a callback', async () => {
  const out = new LoggingChannel(false)
  const request = await Scamper.getInstance().execute({
    src: `
      (import html)
      (define lengths (ref null))
      (define press
        (button "Press"
          (lambda ()
            (ref-set! lengths
              (list (with-handler string-length (lambda () (error "boom"))))))))
      press
      lengths`,
    out,
    err: out,
  })
  await request?.done
  const [press, lengths] = out.log as [HTMLButtonElement, { value: unknown }]
  press.click()
  await vi.waitFor(() => { expect(lengths.value).toEqual(mkList(4)) })
  expect(out.log).toHaveLength(2)
})
