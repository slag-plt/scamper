import { mount } from '@vue/test-utils'
import { describe, expect, test } from 'vitest'
import HtmlRenderer from '../../src/lpm/renderers/html'
import ValueRenderer from '../../src/lpm/renderers/vue/ValueRenderer.vue'
import { initialize } from '../../src/scamper'
import { runProgram, runProgramValues } from '../harness.js'

await initialize()

// https://github.com/slag-plt/scamper/issues/829
//
// The struct that `rgb` makes was named `rgba`, so a color was written as a
// call to a procedure that does not exist. Text output is otherwise code that
// can be pasted back into a program.

describe('#829: an rgb color is written as a call to rgb', () => {
  test.each([
    '(rgb 255 128 0)',
    '(rgb 255 128 0 64)',
    '(rectangle 20 10 "solid" (rgb 255 0 0))',
  ])('what %s prints makes an equal value', async (src) => {
    const [printed] = await runProgram(`(import image)\n${src}`)
    expect(await runProgram(`(import image)\n(equal? ${src} ${printed})`)).toEqual(['#t'])
  })

  test('on its own, and inside a drawing', async () => {
    expect(await runProgram(`
(import image)
(rgb 255 128 0)
(rectangle 20 10 "solid" "red")
`)).toEqual(['(rgb 255 128 0 255)', '(rectangle 20 10 "solid" (rgb 255 0 0 255))'])
  })

  test('in a message about the wrong kind of value', async () => {
    expect(await runProgram('(import image)\n(car (rgb 255 128 0))')).toEqual([
      'Runtime error [2:1-2:21]: (car) expected pair or nonempty-list as the first argument, received (rgb 255 128 0 255)',
    ])
  })

  // Javascript finds "5" to be between 0 and 255, so rgb used to make a color
  // with such an alpha, which rgb? would now turn away.
  test('and holds only numbers', async () => {
    expect(await runProgram(`
(import image)
(rgb-component? "5")
(rgb-component? #t)
(rgb 1 2 3 "5")
`)).toEqual([
      '#f',
      '#f',
      expect.stringMatching(/\(rgb\) expected .*rgb-component/),
    ])
  })

  test('and is matched by the pattern rgb, as an hsv is by hsv', async () => {
    expect(await runProgram(`
(import image)
(match (rgb 1 2 3) [(rgb r g b a) (list r g b a)] [_ "no match"])
(match (hsv 1 2 3) [(hsv h s v a) (list h s v a)] [_ "no match"])
`)).toEqual(['(list 1 2 3 255)', '(list 1 2 3 255)'])
  })
})

// Neither name is reserved, so what a color looks like must not depend on the
// name alone.
describe("#829: a student's own struct called rgb or hsv is not a color", () => {
  const structs = [
    { own: '(struct rgb (r g b))', made: '(rgb 1 2 3)' },
    { own: '(struct rgb (red green blue))', made: '(rgb 1 2 3)' },
    { own: '(struct rgb (red green blue alpha))', made: '(rgb "a" "b" "c" "d")' },
    { own: '(struct hsv (h s v))', made: '(hsv 1 2 3)' },
  ]

  test.each(structs)('to the image library: $own', async ({ own, made }) => {
    expect(await runProgram(`
(import image)
${own}
(color? ${made})
(circle 10 "solid" ${made})
`)).toEqual([
      '#f',
      expect.stringContaining(`(circle) expected a color as the third argument, received ${made}`),
    ])
  })

  // The renderers are registered whether or not a program imports image.
  test.each(structs)('in the IDE, and in an embedded reading: $own', async ({ own, made }) => {
    const [value] = await runProgramValues(`${own}\n${made}`)
    expect(HtmlRenderer.render(value).textContent).toBe(made)
    const drawn = mount(ValueRenderer, { props: { value } }).element as HTMLElement
    expect(drawn.textContent).toBe(made)
  })

  test('to the pixel procedures', async () => {
    expect(await runProgram(`
(import image)
(struct rgb (r g b))
(pixels->canvas (vector (rgb 1 2 3)) 1 1)
`)).toEqual([
      'Runtime error [3:1-3:41]: (pixels->canvas) expected a pixels as the first argument, received (vector (rgb 1 2 3))',
    ])
  })
})
