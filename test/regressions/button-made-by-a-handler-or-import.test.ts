import { afterEach, beforeAll, expect, test, vi } from 'vitest'
import * as FS from '../../src/fs'
import Scamper, { initialize } from '../../src/scamper'
import { LoggingChannel, type Value } from '../../src/lpm'
import TextRenderer from '../../src/lpm/renderers/text'
import { MockFileSystem } from '../stubs/mock-file-system'

beforeAll(async () => {
  await initialize()
})

afterEach(() => {
  document.body.innerHTML = ''
})

// Bug (#784): a callback, and a file being imported, run as tasks of their own,
// which were not among the programs that are running. So whatever they made could
// not find its program, and a button did nothing when it was pressed.

/** Runs `src` to the end. @returns the values it printed. */
async function run(src: string): Promise<unknown[]> {
  const out = new LoggingChannel(false)
  const request = await Scamper.getInstance().execute({ src, out, err: out })
  await request?.done
  return out.log
}

test('a button made by a handler works', async () => {
  const [outer, made, presses] = (await run(`
    (import html)
    (define made (ref null))
    (define presses (ref 0))
    (button "Outer"
      (lambda ()
        (ref-set! made
          (button "Inner"
            (lambda () (ref-set! presses (+ 1 (deref presses))))))))
    made
    presses`)) as [
    HTMLButtonElement,
    { value: HTMLButtonElement | null },
    { value: number },
  ]

  outer.click()
  await vi.waitFor(() => {
    expect(made.value).not.toBeNull()
  })
  made.value?.click()
  await vi.waitFor(() => {
    expect(presses.value).toBe(1)
  })
})

test("a button made by an imported file can call one of the program's functions", async () => {
  const fs = new MockFileSystem()
  FS.setBackend(FS.localBackend(fs))
  await fs.saveFile(
    'helper.scm',
    `(import html)
     (define-export action (ref null))
     (define-export press (button "Press" (lambda () ((deref action)))))`,
  )
  const [press, pressed] = (await run(`
    (import "helper.scm")
    (define pressed (ref null))
    (define answer 42)
    (ref-set! action (lambda () (ref-set! pressed answer)))
    press
    pressed`)).filter((v) => v !== undefined) as [HTMLButtonElement, { value: Value }]

  press.click()
  await vi.waitFor(() => {
    expect(pressed.value).toBe(42)
  })
})

test('a button made by an imported file works, and finds names in that file', async () => {
  const fs = new MockFileSystem()
  FS.setBackend(FS.localBackend(fs))
  await fs.saveFile(
    'helper.scm',
    `(import html)
     (import music)
     (define secret 7)
     (define-export size 5)
     (define-export pressed (ref null))
     (define-export inner (ref null))
     (define-export outer
       (button "Outer"
         (lambda ()
           (ref-set! inner
             (button "Inner"
               (lambda ()
                 (ref-set! pressed (list secret size (pitch? "A")))))))))`,
  )
  const [outer, inner, pressed] = (await run(
    '(import "helper.scm")\n(define size 999)\nouter\ninner\npressed',
  )) as [HTMLButtonElement, { value: HTMLButtonElement | null }, { value: Value }]

  outer.click()
  await vi.waitFor(() => {
    expect(inner.value).not.toBeNull()
  })
  inner.value?.click()
  await vi.waitFor(() => {
    expect(TextRenderer.render(pressed.value)).toBe('(list 7 5 #t)')
  })
})
