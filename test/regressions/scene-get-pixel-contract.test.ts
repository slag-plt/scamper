import { expect, test } from 'vitest'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/487
//
// `canvas-get-pixel`, which `scene-get-pixel` replaced, declared a parameter
// of the wrong type in its docstring. That line is also a runtime contract, so
// the one kind of value the function works on was the one kind it rejected.
//
// These run programs on purpose: a test that calls the native directly never
// builds the contract, and cannot see this kind of bug.
test('scene-get-pixel accepts a scene and returns that pixel', async () => {
  expect(await runProgram(`
  (import image)
  (define s (pixels->scene (vector (rgb 1 2 3) (rgb 4 5 6)) 2 1))
  (scene-get-pixel s 1 0)
  (scene-get-pixel (drawing->scene (solid-square 10 "red")) 0 0)
  `)).toEqual(['(rgb 4 5 6 255)', expect.stringMatching(/^\(rgb /)])
})

test('scene-get-pixel rejects a drawing via its contract', async () => {
  const out = await runProgram(`
  (import image)
  (scene-get-pixel (solid-square 10 "red") 0 0)
  `)
  expect(out).toHaveLength(1)
  expect(out[0]).toContain('expected a scene')
})
