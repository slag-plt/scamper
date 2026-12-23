import { expect, test } from 'vitest'
import { runProgram } from '../harness.js'

// #843: the components were rounded down, so most hsv colors came out with one
// that was too low by 1. The expected values are csc151's.
test('hsv->rgb rounds to the nearest rgb value', async () => {
  expect(
    await runProgram(`
(import image)
(hsv->rgb (hsv 0 0 50))
(hsv->rgb (rgb->hsv (rgb 128 128 128)))
(rgb-complement (rgb 128 128 128))
`),
  ).toEqual(['(rgb 128 128 128 255)', '(rgb 128 128 128 255)', '(rgb 128 128 128 255)'])
})

test('hsv->rgb converts a hue from each sixth of the color wheel', async () => {
  expect(
    await runProgram(`
(import image)
(map (lambda (hue) (hsv->rgb (hsv hue 60 80))) (list 20 80 140 200 260 320 360))
`),
  ).toEqual([
    '(list (rgb 204 122 82 255) (rgb 163 204 82 255) (rgb 82 204 122 255) (rgb 82 163 204 255) (rgb 122 82 204 255) (rgb 204 82 163 255) (rgb 204 82 82 255))',
  ])
})
