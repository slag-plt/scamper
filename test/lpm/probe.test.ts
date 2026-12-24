import { afterEach, beforeAll, beforeEach, describe, expect, test, vi } from 'vitest'
import * as FS from '../../src/fs'
import Scamper, { initialize } from '../../src/scamper'
import { LoggingChannel } from '../../src/lpm'
import { MockFileSystem } from '../stubs/mock-file-system'

beforeAll(async () => {
  await initialize()
})

afterEach(() => {
  document.body.innerHTML = ''
})

/** Runs `src` to the end. @returns what it probed, and what it printed. */
async function run(src: string, out = new LoggingChannel()) {
  const probed: string[] = []
  const request = await Scamper.getInstance().execute({
    src,
    out,
    err: out,
    debug: (text) => probed.push(text),
  })
  await request?.done
  return { probed, out }
}

// `probe` returns its argument, and prints it to the run's debug console (#784).
describe('probe', () => {
  test('returns the value it prints, and leaves the output alone', async () => {
    const { probed, out } = await run('(+ 1 (probe (* 2 3)))')
    expect(probed).toEqual(['6'])
    expect(out.log).toEqual(['7'])
  })

  test('prints each value as code, in the order they were made', async () => {
    const { probed } = await run(
      '(define f (lambda (x) (probe (list x "a\\nb"))))\n(define r (map f (list 1 "1")))',
    )
    expect(probed).toEqual(['(list 1 "a\\nb")', '(list "1" "a\\nb")'])
  })

  test("does not use the program's own renderers", async () => {
    const { probed } = await run(
      `(import renderer)
       (struct point (x y))
       (set-renderer! point? (lambda (p) "a point"))
       (define p (probe (point 1 2)))`,
    )
    expect(probed).toEqual(['(point 1 2)'])
  })

  test('cuts a long value short, however deep it is', async () => {
    const { probed, out } = await run(
      `(struct node (value next))
       (define chain (lambda (n so-far) (if (zero? n) so-far (chain (- n 1) (node n so-far)))))
       (define c (probe (chain 5000 null)))
       (define nest (lambda (n so-far) (if (zero? n) so-far (nest (- n 1) (vector so-far)))))
       (define v (probe (nest 5000 null)))
       (define l (probe (range 5000)))
       (node-value c)`,
    )
    expect(out.log).toEqual(['1'])
    expect(probed.map((text) => text.length)).toEqual([2001, 2001, 2001])
    expect(probed[0]).toMatch(/^\(node 1 \(node 2 .*…$/)
  })

  test('prints nothing, without failing, when nobody reads it', async () => {
    const out = new LoggingChannel()
    const request = await Scamper.getInstance().execute({
      src: '(probe 5)',
      out,
      err: out,
    })
    await request?.done
    expect(out.log).toEqual(['5'])
  })
})

describe('probe in the REPL', () => {
  test('prints what an entry probes, but not what the file does', async () => {
    const probed: string[] = []
    const out = new LoggingChannel()
    const session = Scamper.getInstance().startRepl({
      out,
      err: out,
      debug: (text) => probed.push(text),
    })
    await session.seed('(define f (lambda (x) (probe x)))\n(f 1)')
    expect(probed).toEqual([])
    await session.evaluate('(f 2)')
    expect(probed).toEqual(['2'])
    session.end()
  })

  // The file's own run prints them, so with both going each would show twice.
  test('nor what the file starts, such as a timer', async () => {
    const probed: string[] = []
    const out = new LoggingChannel(false)
    const session = Scamper.getInstance().startRepl({
      out,
      err: out,
      debug: (text) => probed.push(text),
    })
    const press = (button: unknown) => { (button as HTMLButtonElement).click() }
    await session.seed(
      `(import html)
       (define presses (ref 0))
       (define press (lambda () (ref-set! presses (+ 1 (deref (probe presses))))))
       (define from-file (button "File" press))`,
    )
    await session.evaluate('from-file')
    press(out.log[0])
    await session.evaluate('presses')
    const presses = out.log[1] as { value: number }
    await vi.waitFor(() => {
      expect(presses.value).toBe(1)
    })
    expect(probed).toEqual([])

    await session.evaluate('(button "Prompt" press)')
    press(out.log[2])
    await vi.waitFor(() => {
      expect(probed).toEqual(['(ref 1)'])
    })
    session.end()
  })
})

describe('probe in a file that is imported', () => {
  beforeEach(() => {
    FS.setBackend(FS.localBackend(new MockFileSystem()))
  })

  test('prints to the console of the program that imports it', async () => {
    await FS.getFS().saveFile('helper.scm', '(define-export x (probe (* 6 7)))')
    const { probed, out } = await run('(import "helper.scm")\nx')
    expect(probed).toEqual(['42'])
    expect(out.log).toEqual(['42'])
  })
})

// Code that a page event runs belongs to the program that registered it.
describe('probe in a handler', () => {
  test('prints to the console of its program', async () => {
    const { probed, out } = await run(
      `(import html)
       (button "Go" (lambda () (probe "pressed")))`,
      new LoggingChannel(false),
    )
    ;(out.log[0] as HTMLButtonElement).click()
    await vi.waitFor(() => {
      expect(probed).toEqual(['"pressed"'])
    })
  })
})
