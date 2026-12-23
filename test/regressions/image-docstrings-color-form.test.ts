import { describe, expect, test } from 'vitest'
import { docRegistry } from '../../src/lib'
import { expToString } from '../../src/scheme/ast'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/834
//
// 31 docstrings said that a color may be written "rgba(r, g, b, a)", and that of
// rgb->string said that its result can be the color of a shape. The only
// strings that are colors are the names of colors.

describe('#834: a docstring only offers colors that are accepted', () => {
  test('a color parameter lists the forms that color? accepts', () => {
    const listed = [...docRegistry().values()]
      .flatMap((docs) => [...docs.values()])
      .flatMap((doc) => [...doc.params, ...doc.optParams])
      .filter((param) => expToString(param.predicate) === 'color?')
      .flatMap((param) => param.description ?? [])
    expect(new Set(listed)).toEqual(
      new Set(['either a color name, or a color made by rgb or hsv']),
    )
  })

  test('and those are the ones it accepts', async () => {
    expect(await runProgram(`
(import image)
(color? "red")
(color? (rgb 255 0 0))
(color? (hsv 0 100 100))
(color? "rgba(255, 0, 0, 1)")
(color? (rgb->string (rgb 255 0 0)))
`)).toEqual(['#t', '#t', '#t', '#f', '#f'])
  })

  test('rgb->string does not offer its result as the color of a shape', () => {
    const doc = docRegistry().get('image')?.get('rgb->string')
    expect(doc?.description).toBeDefined()
    expect(doc?.description).not.toMatch(/for use as a shape color/)
  })
})
