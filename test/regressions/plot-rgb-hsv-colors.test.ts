import { expect, test } from 'vitest'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/840
//
// Chart.js was handed an `rgb` or an `hsv` as it was. It only reads CSS strings,
// so it drew the color black, and a vector of them stopped it drawing at all.

/** The dataset that `color`, an expression, makes as an option. */
async function dataset (option: string, color: string): Promise<string> {
  const [out] = await runProgram(`
    (import data)
    (import image)
    (with-dataset-options (list (pair "${option}" ${color})) (dataset-bar "t" (list 1 1)))
  `)
  return out
}

const red = '"rgb(255  0  0 / 100%)"'
const blue = '"rgb(0  0  255 / 50%)"'

test.each([
  ['an rgb', '(rgb 255 0 0)', red],
  ['a transparent rgb', '(rgb 0 0 0 0)', '"rgb(0  0  0 / 0%)"'],
  ['an hsv', '(hsv 240 100 100 128)', blue],
  ['a vector of colors', '(vector (rgb 255 0 0) "green" (hsv 240 100 100 128))', `(vector ${red} "green" ${blue})`],
  ['a list of colors', '(list (rgb 255 0 0) "green" (hsv 240 100 100 128))', `(vector ${red} "green" ${blue})`],
  ['an empty list', '(list)', 'null'],
  ['a color name', '"red"', '"red"'],
  ['a CSS color', '"#ff000080"', '"#ff000080"'],
])('#840: Chart.js can read %s', async (_, color, css) => {
  expect(await dataset('background-color', color)).toContain(`"backgroundColor" ${css}}`)
  expect(await dataset('border-color', color)).toContain(`"borderColor" ${css}}`)
})
