import { mount } from '@vue/test-utils'
import { describe, expect, test } from 'vitest'
import TraceWindow from '../../src/app/web/components/TraceWindow.vue'
import type { Value } from '../../src/lpm'
import { SimpleErrorChannel } from '../../src/lpm/output/simple-error'
import { mkLoc } from '../../src/lpm/range'
import TextRenderer from '../../src/lpm/renderers/text'
import ValueRenderer from '../../src/lpm/renderers/vue/ValueRenderer.vue'
import Scamper, { initialize } from '../../src/scamper'
import { runProgram, runProgramTraced, runProgramValues } from '../harness.js'

await initialize()

// https://github.com/slag-plt/scamper/issues/812
//
// The renderers knew an AST node by its keys, so a student's map or struct with
// a "tag" that names a kind of node and a "range" was drawn as syntax: as the
// variable `x`, say, or as a crash when the rest of the node was missing. #334
// was the same mistake with "tag" alone (see literal-hygiene.test.ts).

/** Maps with the keys of a node: a variable, a literal and a statement. */
const WHOLE = [
  '{"tag" "id" "name" "x" "range" 1}',
  '{"tag" "lit" "value" 5 "range" 1}',
  '{"tag" "pwild" "range" 1}',
  '{"tag" "import" "module" "m" "kind" "builtin" "range" 1}',
]

/** Maps that are missing the rest of the node, which used to be a TypeError. */
const PARTIAL = ['{"tag" "app" "range" 1}', '{"tag" "define" "range" 1}']

/** The same for structs: a definition, and a value it makes. */
const STRUCTS: [string, string][] = [
  ['(struct token (tag name range))', '(token "id" "x" 1)'],
  ['(struct token (tag range))', '(token "app" 1)'],
  // The names of the trace's own steps, before a student could not write them.
  ['(struct trace-output (output))', '(trace-output 5)'],
  ['(struct trace-start (preamble output))', '(trace-start "" 5)'],
]

const textOf = (component: { element: unknown }): string | null =>
  (component.element as HTMLElement).textContent

const vueText = (value: Value): string | null =>
  textOf(mount(ValueRenderer, { props: { value } }))

describe('#812: a map with the keys of an AST node prints as a map', () => {
  test.each([...WHOLE, ...PARTIAL])('as text: %s', async (src) => {
    expect(await runProgram(src)).toEqual([src])
  })

  test.each([...WHOLE, ...PARTIAL])('in the IDE: %s', async (src) => {
    const [value] = await runProgramValues(src)
    expect(vueText(value)).toBe(src)
  })

  test('inside another value', async () => {
    const src = `(list ${WHOLE[0]} 2)`
    expect(await runProgram(src)).toEqual([src])
    const [value] = await runProgramValues(src)
    expect(vueText(value)).toBe(src)
  })
})

describe('#812: a struct with the fields of an AST node prints as a struct', () => {
  test.each(STRUCTS)('%s', async (definition, src) => {
    const program = `${definition}\n${src}`
    expect(await runProgram(program)).toEqual([src])
    const [value] = await runProgramValues(program)
    expect(vueText(value)).toBe(src)
  })
})

describe('#812: a trace still draws its steps as syntax', () => {
  const src = `(hash-ref ${WHOLE[0]} "name")`

  test('on the console', async () => {
    expect(await runProgramTraced(src)).toEqual([src, '--> "x"'])
  })

  // Through `traceStatement`, since the IDE copies each step before it draws
  // one, and the copy has to be recognized as syntax too.
  test('in the trace window, with the change marked', async () => {
    const result = await Scamper.getInstance().traceStatement({
      src: `(+ (+ 1 2) (hash-count ${WHOLE[0]}))`,
      cursorLoc: mkLoc(1, 2, 1),
      err: new SimpleErrorChannel(),
    })
    if (result === null) throw new Error('no statement under the cursor')
    const { source, steps } = result
    expect(steps.map((s) => TextRenderer.render(s))).toEqual([
      `(+ (+ 1 2) (hash-count ${WHOLE[0]}))`,
      `--> (+ 3 (hash-count ${WHOLE[0]}))`,
      '--> (+ 3 3)',
      '--> 6',
    ])
    const wrapper = mount(TraceWindow, { props: { source, steps, index: 1 } })
    expect(textOf(wrapper.find('.trace-step'))).toBe(
      `(+ 3 (hash-count ${WHOLE[0]}))`,
    )
    expect(textOf(wrapper.find('.trace-changed'))).toBe('3')
  })
})
