import { fireEvent } from '@testing-library/dom'
import { afterEach, expect, test } from 'vitest'

import { DiscardOutput } from '../../src/lpm/output/discard'
import Scamper, { initialize } from '../../src/scamper'

// A program can listen for keys on the whole page, and someone else can have written it. It
// must not learn what is typed into the IDE's dialogs, such as a password (#1005).

await initialize()

/** @returns a program that probes the key of each message that `subscription` sends */
const reacting = (subscription: string, kind: string) => `
  (import html)
  (import reactive)
  (struct ${kind} (key))
  (reactive-container 0 (lambda (state) (tag "p"))
    (lambda (msg state) (begin (probe (${kind}-key msg)) state)) (${subscription}))`

const PROGRAMS = {
  'on-keydown!': '(import html) (on-keydown! probe)',
  'on-key-down': reacting('on-key-down', 'event-key-down'),
  'on-key-up': reacting('on-key-up', 'event-key-up'),
}

let stop = () => { /* nothing runs yet */ }

afterEach(() => {
  stop()
  document.body.replaceChildren()
})

test.each(Object.entries(PROGRAMS))('%s', async (_, src) => {
  const probed: string[] = []
  const out = new DiscardOutput()
  const run = await Scamper.getInstance().execute({
    src, out, err: { report: (error) => { throw error } }, debug: (text) => { probed.push(text) },
  })
  if (run === null) throw new Error('The program did not start')
  stop = () => { Scamper.getInstance().cancel(run.id) }
  await run.done

  document.body.innerHTML = `
    <textarea></textarea>
    <input type="password">
    <dialog open><input type="email"></dialog>
    <div role="dialog"><button>Close</button></div>`
  for (const [selector, key] of Object.entries({
    textarea: 'a', '[type=password]': 'b', '[type=email]': 'c', button: 'd', body: 'e',
  })) {
    const element = document.querySelector(selector)
    if (element === null) throw new Error(`There is no ${selector}`)
    fireEvent.keyDown(element, { key })
    fireEvent.keyUp(element, { key })
  }
  await expect.poll(() => probed).toEqual(['"a"', '"e"'])
})
