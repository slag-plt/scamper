import { mount } from '@vue/test-utils'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { nextTick } from 'vue'
import OutputPane from '../../src/app/web/components/OutputPane.vue'
import type { ErrorChannel, OutputChannel } from '../../src/lpm/output'
import Scamper, { initialize } from '../../src/scamper'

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

/** @returns what the output pane shows for each value that `src` displays. */
async function shownInPane(src: string): Promise<(string | null)[]> {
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
    return pane.findAll('.base-item').map((row) => row.element.textContent)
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
