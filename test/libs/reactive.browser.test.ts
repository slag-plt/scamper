// Reactive components end to end, under real headless Chromium: the real
// scheduler, real frames, and the pixels a student would be looking at.
import { afterEach, beforeAll, describe, expect, test, vi } from 'vitest'
import Scamper, { initialize } from '../../src/scamper'
import * as LPM from '../../src/lpm'
import type { SchedulerId } from '../../src/lpm/scheduler'

const runs: SchedulerId[] = []

beforeAll(async () => {
  await initialize()
  // Settles what importing scamper.ts started; see reactive-scene-flicker.
  await import('../../src/app/web/renderers.js')
})

afterEach(() => {
  runs.splice(0).forEach((id) => { Scamper.getInstance().cancel(id) })
  document.body.replaceChildren()
})

/** Runs `src` and puts the element it displays first on the page. */
async function run(src: string): Promise<{ element: HTMLElement, errors: string[] }> {
  const out = new LPM.LoggingChannel(false, false)
  const req = await Scamper.getInstance().execute({
    src: `(import image)\n(import html)\n(import reactive)\n${src}`, out, err: out,
  })
  if (req === null) { throw new Error(out.errLog.join('; ')) }
  runs.push(req.id)
  await req.done
  const element = out.log.find((v) => v instanceof HTMLElement)
  if (element === undefined) { throw new Error(`nothing to show: ${out.errLog.join('; ')}`) }
  document.body.appendChild(element)
  return { element, errors: out.errLog }
}

/** As {@link run}, for a program that displays a reactive scene. */
async function runScene(src: string): Promise<{ canvas: HTMLCanvasElement, errors: string[] }> {
  const { element, errors } = await run(src)
  if (!(element instanceof HTMLCanvasElement)) { throw new Error('expected a canvas') }
  return { canvas: element, errors }
}

function pixel(canvas: HTMLCanvasElement, x: number, y: number): number[] {
  return Array.from(canvas.getContext('2d')?.getImageData(x, y, 1, 1).data ?? [])
}

const RED = [255, 0, 0, 255]
const BLUE = [0, 0, 255, 255]
const EMPTY = [0, 0, 0, 0]

const UPDATE = '(lambda (msg st) (match msg [(event-mouse-click button x y) (pair x y)]))'

describe('reactive-scene', () => {
  test('a click reaches update relative to the scene, and the view leaves no trail', async () => {
    const { canvas, errors } = await runScene(`
(reactive-scene (pair 5 5)
  (lambda (st) (scene 60 40 (list (image-at/center (car st) (cdr st) (solid-square 6 "red")))))
  ${UPDATE}
  (on-mouse-click))
`)
    canvas.style.margin = '30px'
    await vi.waitFor(() => { expect(pixel(canvas, 5, 5)).toEqual(RED) })
    expect([canvas.width, canvas.height]).toEqual([60, 40])

    const { left, top } = canvas.getBoundingClientRect()
    canvas.dispatchEvent(new MouseEvent('click', { clientX: left + 40, clientY: top + 20 }))
    await vi.waitFor(() => { expect(pixel(canvas, 40, 20)).toEqual(RED) })
    expect(pixel(canvas, 5, 5)).toEqual(EMPTY)
    expect(errors).toEqual([])
  })

  test('it has the size and the description of the scene it shows now', async () => {
    const { canvas } = await runScene(`
(reactive-scene (pair 10 10)
  (lambda (st) (scene (car st) (cdr st) (list (image-at 0 0 (solid-square 6 "red")))))
  ${UPDATE}
  (on-mouse-click))
`)
    await vi.waitFor(() => { expect(canvas.width).toBe(10) })
    expect(canvas.classList.contains('scamper-canvas')).toBe(true)

    const { left, top } = canvas.getBoundingClientRect()
    canvas.dispatchEvent(new MouseEvent('click', { clientX: left + 30, clientY: top + 20 }))
    await vi.waitFor(() => { expect([canvas.width, canvas.height]).toEqual([30, 20]) })
    expect(canvas.getAttribute('aria-label')).toBe(
      'a scene with width 30 and height 20 (a solid red square with side 6)',
    )
  })

  // Each view works for the first state, so there is a scene to keep.
  test.each([
    ['a view that returns something else',
      '(solid-square 6 "blue")',
      '(reactive-scene) expected view to return a scene, received (rectangle 6 6 "solid" (rgb 0 0 255 255))'],
    ['a view that returns the empty list', 'null',
      '(reactive-scene) expected view to return a scene, received null'],
    ['a view that fails', '(error "no such state")', '(error) no such state'],
  ])('%s is reported, and the last scene stays', async (_what, result, message) => {
    const { canvas, errors } = await runScene(`
(reactive-scene (pair 0 0)
  (lambda (st)
    (if (= (car st) 0)
        (scene 10 10 (list (image-at 0 0 (solid-square 6 "red"))))
        ${result}))
  ${UPDATE}
  (on-mouse-click))
`)
    await vi.waitFor(() => { expect(pixel(canvas, 1, 1)).toEqual(RED) })
    const { left, top } = canvas.getBoundingClientRect()
    canvas.dispatchEvent(new MouseEvent('click', { clientX: left + 3, clientY: top + 3 }))
    await vi.waitFor(() => { expect(errors).toHaveLength(1) })
    expect(errors[0]).toContain(message)
    expect(pixel(canvas, 1, 1)).toEqual(RED)
  })
})

describe('the state of a component', () => {
  // The result of a callback that failed is `null` too, and the component used
  // to stop, saying nothing, once its state was an empty list.
  test.each(['reactive-scene', 'reactive-container'])('%s goes on after its state becomes the empty list', async (name) => {
    const { element, errors } = await run(`
(${name} (list 0)
  (lambda (st) (scene 10 10 (map (lambda (x) (image-at x 0 (solid-square 6 "red"))) st)))
  (lambda (msg st) (if (null? st) (list 0) null))
  (on-mouse-click))
`)
    const shown = () => {
      const canvas = element instanceof HTMLCanvasElement ? element : element.querySelector('canvas')
      return canvas === null || canvas.width === 0 ? undefined : pixel(canvas, 1, 1)
    }
    await vi.waitFor(() => { expect(shown()).toEqual(RED) })
    element.dispatchEvent(new MouseEvent('click'))
    await vi.waitFor(() => { expect(shown()).toEqual(EMPTY) })
    element.dispatchEvent(new MouseEvent('click'))
    await vi.waitFor(() => { expect(shown()).toEqual(RED) })
    expect(errors).toEqual([])
  })
})

describe('scenes and drawings among HTML elements', () => {
  test('tag and tag-set-children! show both', async () => {
    const { element } = await run(`
(define elt (tag "div" (scene 8 8 (list (image-at 0 0 (solid-square 6 "red")))) (solid-square 6 "blue")))
(tag-set-children! elt (solid-square 6 "blue") (tag "p" "between") (scene 5 5 null))
(tag "div" (scene 8 8 (list (image-at 0 0 (solid-square 6 "red")))) (solid-square 6 "blue") elt)
`)
    const [scene, drawing, elt] = [...element.children]
    expect(pixel(scene as HTMLCanvasElement, 1, 1)).toEqual(RED)
    expect(pixel(drawing as HTMLCanvasElement, 1, 1)).toEqual(BLUE)
    expect([...elt.children].map((c) => c.tagName)).toEqual(['CANVAS', 'P', 'CANVAS'])
    expect(elt.children[2].getAttribute('aria-label')).toBe('an empty scene with width 5 and height 5')
  })

  test('a string among the children of tag keeps the ones before it', async () => {
    const { element } = await run('(tag "p" "A " (solid-square 6 "red") " square" void)')
    expect(element.children).toHaveLength(1)
    expect(element.textContent).toBe('A  square')
  })

  // Painting happens after the view has returned, and a negative size fails there.
  test('a reactive-container reports a scene it cannot paint, and goes on', async () => {
    const { element, errors } = await run(`
(reactive-container 1
  (lambda (st) (scene 10 10 (list (image-at 0 0 (if (= st 2) (solid-circle -3 "red") (solid-square 6 (if (= st 1) "red" "blue")))))))
  (lambda (msg st) (+ st 1))
  (on-mouse-click))
`)
    const shown = () => pixel(element.querySelector('canvas') ?? document.createElement('canvas'), 1, 1)
    await vi.waitFor(() => { expect(shown()).toEqual(RED) })
    element.dispatchEvent(new MouseEvent('click'))
    await vi.waitFor(() => { expect(errors).toHaveLength(1) })
    expect(shown()).toEqual(RED)
    element.dispatchEvent(new MouseEvent('click'))
    await vi.waitFor(() => { expect(shown()).toEqual(BLUE) })
  })

  test('the view of a reactive-container can return either', async () => {
    const { element } = await run(`
(reactive-container (pair 0 0)
  (lambda (st)
    (if (= (car st) 0)
        (scene 10 10 (list (image-at 0 0 (solid-square 6 "red"))))
        (solid-square 6 "blue")))
  ${UPDATE}
  (on-mouse-click))
`)
    const shown = () => pixel(element.querySelector('canvas') ?? document.createElement('canvas'), 1, 1)
    await vi.waitFor(() => { expect(shown()).toEqual(RED) })
    element.dispatchEvent(new MouseEvent('click', { clientX: 500, clientY: 5 }))
    await vi.waitFor(() => { expect(shown()).toEqual(BLUE) })
  })
})
