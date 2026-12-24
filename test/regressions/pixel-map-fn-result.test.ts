import { describe, expect, test } from 'vitest'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/553
//
// `pixel-map`'s contract constrains `fn` to a procedure but says nothing about
// what it *returns*, and the `pixels?` contract on `pixels->scene` -- which
// would catch it -- does not run, because `pixel-map` names `pixels->scene` at
// top level from a library frame (see VarHandler, #476). So it returned an
// all-black, fully transparent image with no error at all, while the same
// value handed to `pixels->scene` directly was properly rejected.
//
// `pixel-map` makes the check itself: the mistake is in the `fn` the student
// wrote, and only `pixel-map` is in a position to say so.
describe('pixel-map checks what fn returns (#553)', () => {
  test('an fn that does not return an rgb value is an error, naming fn', async () => {
    expect(
      await runProgram(`
(import image)
(pixel-map (lambda (p) 5) (scene 2 2 null))
`),
    ).toEqual([
      'Runtime error [2:1-2:43]: (error) pixel-map: expected fn to return an rgb value for each pixel',
    ])
  })

  test('the same value reaches pixels->scene with a contract of its own', async () => {
    // The asymmetry that made the bug: this call was always rejected.
    expect(
      await runProgram(`
(import image)
(pixels->scene (vector 5 5 5 5) 2 2)
`),
    ).toEqual([
      'Runtime error [2:1-2:36]: (pixels->scene) expected a pixels as the first argument, received (vector 5 5 5 5)',
    ])
  })

  test('an fn that does return rgb values still maps the scene', async () => {
    expect(
      await runProgram(`
(import image)
(scene->pixels (pixel-map (lambda (p) (rgb 1 2 3)) (scene 2 1 null)))
`),
    ).toEqual(['(vector (rgb 1 2 3 255) (rgb 1 2 3 255))'])
  })
})
