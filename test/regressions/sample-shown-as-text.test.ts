import { mount } from '@vue/test-utils'
import { describe, expect, test } from 'vitest'
import { transcriptText } from '../../src/app/web/repl-transcript'
import HtmlRenderer from '../../src/lpm/renderers/html'
import MessageRenderer from '../../src/lpm/renderers/message'
import TextRenderer from '../../src/lpm/renderers/text'
import ValueRenderer from '../../src/lpm/renderers/vue/ValueRenderer.vue'
import { initialize } from '../../src/scamper'
import { runProgram, runProgramValues } from '../harness.js'

await initialize()

// https://github.com/slag-plt/scamper/issues/812
//
// The web draws a sound sample as a player, but text had nothing for one: its
// numbers are a Float32Array, which came out as `[Blob: {"0":0.25,...}]`, all
// of them turned into JSON even when a message then showed 200 characters. Now
// it says how many there are.

const SAMPLE = '(import audio)\n(sample-node (vector 0.25 0.5))'

describe('#812: a sample as text shows no runtime data', () => {
  test('in a message', async () => {
    expect(
      await runProgram('(import audio)\n((sample-node (vector 0.25 0.5)) 1)'),
    ).toEqual([
      'Runtime error [2:1-2:35]: Not a function or closure: [sample: 2 values]',
    ])
  })

  test('on its own, and inside another value', async () => {
    expect(
      await runProgram(`${SAMPLE}\n(list (sample-node (vector 0.25)) 1)`),
    ).toEqual(['[sample: 2 values]', '(list [sample: 1 value] 1)'])
  })

  test('in a copied transcript', async () => {
    const values = await runProgramValues(SAMPLE)
    expect(transcriptText([{ source: 's', values }])).toBe('s\n[sample: 2 values]')
  })

  test('its numbers are never written out', async () => {
    const [sample] = await runProgramValues(SAMPLE)
    // JSON.stringify asks for this first, so a renderer that reads the whole
    // array only to cut it short is caught as well.
    Object.assign((sample as { data: object }).data, {
      toJSON: () => {
        throw new Error('the numbers of a sample were turned into JSON')
      },
    })
    expect(MessageRenderer.render(sample)).toBe('[sample: 2 values]')
    expect(TextRenderer.render(sample)).toBe('[sample: 2 values]')
  })
})

// `sample` is not a reserved name, so what a sample looks like must not depend
// on the name alone.
describe("#812: a student's own struct called sample is not a sound", () => {
  const OWN = '(struct sample (name))\n(sample "x")'

  test('as text', async () => {
    expect(await runProgram(`${OWN}\n((sample "x") 1)`)).toEqual([
      '(sample "x")',
      'Runtime error [3:1-3:16]: Not a function or closure: (sample "x")',
    ])
  })

  test('in the IDE, and in an embedded reading', async () => {
    const [value] = await runProgramValues(OWN)
    expect(HtmlRenderer.render(value).textContent).toBe('(sample "x")')
    const drawn = mount(ValueRenderer, { props: { value } }).element as HTMLElement
    expect(drawn.textContent).toBe('(sample "x")')
  })
})
