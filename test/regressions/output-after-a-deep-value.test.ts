import { mount } from '@vue/test-utils'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { nextTick } from 'vue'
import OutputPane from '../../src/app/web/components/OutputPane.vue'
import type { ErrorChannel, OutputChannel } from '../../src/lpm/output'
import Scamper, { initialize } from '../../src/scamper'
import { required } from '../dom'

await initialize()

// https://github.com/slag-plt/scamper/issues/812
//
// The components that draw a value nest as deep as the value does, and a few
// hundred levels -- a list a student builds out of their own structs, say -- was
// enough to run out of stack. That broke the output pane: the value, and all
// the output after it, never appeared. Past 100 levels a value is now drawn as
// text, which takes far less.

// jsdom gives every element a height of zero, and the pane draws only the rows
// that fit in it.
beforeEach(() => {
  vi.spyOn(HTMLElement.prototype, 'offsetHeight', 'get').mockReturnValue(600)
  vi.spyOn(HTMLElement.prototype, 'offsetWidth', 'get').mockReturnValue(400)
})

afterEach(() => {
  vi.restoreAllMocks()
})

/**
 * @param act something to do to the pane once the program has run.
 * @returns what the output pane shows for each value that `src` displays, as
 *   if on one line.
 */
async function shownInPane(
  src: string,
  act: (pane: HTMLElement) => Promise<void> = () => Promise.resolve(),
): Promise<string[]> {
  const pane = mount(OutputPane, { attachTo: document.body })
  try {
    const { display } = pane.vm as unknown as {
      display: OutputChannel & ErrorChannel
    }
    const run = await Scamper.getInstance().execute({
      src,
      out: display,
      err: display,
    })
    await run?.done
    // The pane adds its rows in the next animation frame.
    await new Promise(requestAnimationFrame)
    await nextTick()
    await act(pane.element as HTMLElement)
    return pane
      .findAll('.base-item')
      .map((row) => row.element.textContent.replace(/\s+/g, ' '))
  } finally {
    pane.unmount()
  }
}

const DEPTH = 500

describe('#812: the output pane goes on after a value', () => {
  test('hundreds of levels deep, which it shows in full', async () => {
    expect(
      await shownInPane(`
(struct node (value next))
(define build
  (lambda (n rest) (if (= n 0) rest (build (- n 1) (node 7 rest)))))
(build ${DEPTH} null)
"after"`),
    ).toEqual([
      `${'(node 7 '.repeat(DEPTH)}null${')'.repeat(DEPTH)}`,
      '"after"',
    ])
  })

  test('that contains itself', async () => {
    expect(
      await shownInPane(`
(define v (vector 1 2 3))
(vector-set! v 1 v)
v
"after"`),
    ).toEqual(['', '(vector 1 [circular] 3)', '"after"'])
  })
})

// What the callback returns is drawn inside the chooser but is not a part of it,
// so to look for a loop in the chooser is not enough.
test('#812: a file chooser shows a value that contains itself', async () => {
  const chooseFile = async (pane: HTMLElement) => {
    const input = required(pane.querySelector('input'), 'a file input')
    Object.defineProperty(input, 'files', { value: [new File(['x'], 'x.txt')] })
    input.dispatchEvent(new Event('change'))
    await vi.waitFor(() => {
      expect(pane.textContent).toContain('[circular]')
    })
  }
  const shown = await shownInPane(
    `
(define r (ref 0))
(ignore (ref-set! r r))
(with-file-chooser (lambda (text) r))`,
    chooseFile,
  )
  expect(shown.at(-1)).toBe('(ref [circular])')
})
