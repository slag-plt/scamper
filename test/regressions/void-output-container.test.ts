import { beforeEach, describe, expect, test } from 'vitest'
import { EMBED_CLASS, runEmbeds } from '../../src/app/web/embed/embed'
import { initialize } from '../../src/scamper'
import { query } from '../dom'
import '../../src/app/web/renderers'

await initialize()

// https://github.com/slag-plt/scamper/issues/635
//
// #612 made a void draw as an element that takes up no space. A void is still a
// *send*, though, so the reading widget, which wraps a value in a container of
// its own, went on drawing the container: a statement such as
// `(vector-set! v 0 5)` left a padded, completely empty output region where the
// word `void` used to be.
//
// The container is what this pins, not its spacing: a void-only statement draws
// no container at all, so there is nothing for a stylesheet to pad.

/** A statement whose only result is void. */
const VOID_STATEMENT = '(vector-set! (vector 1 2) 0 5)'

describe('a reading widget', () => {
  /** Builds a widget from `code` and runs it. */
  async function widget(code: string): Promise<HTMLElement> {
    document.body.innerHTML = `<div class="${EMBED_CLASS}">${code}</div>`
    const el = query(document.body, `.${EMBED_CLASS}`)
    await runEmbeds()
    return el
  }

  beforeEach(() => {
    document.body.innerHTML = ''
  })

  test('wraps nothing around a statement producing only void', async () => {
    const el = await widget(VOID_STATEMENT)
    // The statement is still in the transcript; only its empty output block is
    // gone.
    expect(el.querySelectorAll('.scamper-transcript-source')).toHaveLength(1)
    expect(el.querySelector('.scamper-output')).toBeNull()
  })

  // Two controls: a value keeps its box, and nothing at all still has none.
  test('still wraps a statement producing a value', async () => {
    const el = await widget('(+ 2 3)')
    expect(query(el, '.scamper-output').textContent).toContain('5')
  })

  test('wraps nothing around a statement producing nothing at all', async () => {
    const el = await widget('(define x 5)')
    expect(el.querySelectorAll('.scamper-transcript-source')).toHaveLength(1)
    expect(el.querySelector('.scamper-output')).toBeNull()
  })
})
