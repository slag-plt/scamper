// What the picture of a tree looks like (#836), under real headless Chromium:
// it is as wide as its words are, which only a browser can measure.
import { beforeAll, describe, expect, test } from 'vitest'
import { LoggingChannel, type Value } from '../../src/lpm'
import { Fiber } from '../../src/lpm/fiber'
import type { ProgramRenderers } from '../../src/lpm/program-renderers'
import type { Category } from '../../src/lpm/renderers'
import HtmlRenderer from '../../src/lpm/renderers/html.js'
import { runFiberOnScheduler } from '../../src/lpm/run'
import { initialize } from '../../src/scamper'
import { compile, mkInitialEnv } from '../../src/scheme'
import { query } from '../dom'
import '../../src/app/web/renderers'

beforeAll(async () => {
  await initialize()
})

/** Shows what each value is with the renderers of the program that prints it. */
class Page extends LoggingChannel {
  readonly host = document.createElement('div')

  constructor(private readonly category?: Category) {
    super(false)
  }

  override send(v: Value, program?: ProgramRenderers) {
    this.host.append(HtmlRenderer.render(v, { category: this.category, program }))
  }
}

/** Runs `expr` with the library imported, and puts what it prints on a page. */
async function show(expr: string, category?: Category): Promise<HTMLElement> {
  const out = new Page(category)
  const { prog = [] } = await compile(`(import tree)\n${expr}`)
  await runFiberOnScheduler(new Fiber(prog, mkInitialEnv()), { out, err: out })
  expect(out.log).toEqual([])
  return out.host
}

const picture = async (expr: string) =>
  query(await show(expr), 'canvas') as HTMLCanvasElement

/** The first and last x at which there is ink between rows `from` and `to`. */
function inkBetween(canvas: HTMLCanvasElement, from: number, to: number): [number, number] {
  const ctx = canvas.getContext('2d')
  if (ctx === null) throw new Error('no canvas context')
  const { data, width } = ctx.getImageData(0, from, canvas.width, to - from)
  const xs: number[] = []
  for (let i = 0; i < data.length; i += 4) {
    // The background is light and even, and the ink black.
    if (data[i + 3] > 0 && data[i] < 100) xs.push((i / 4) % width)
  }
  if (xs.length === 0) throw new Error('no ink there')
  return [Math.min(...xs), Math.max(...xs)]
}

/** The height of a value in its oval, and of the lines below it. */
const VALUE = 31
const LINES = 25

describe('the picture', () => {
  test('puts the subtrees below their value, each on its side', async () => {
    const canvas = await picture('(binary-tree 5 (leaf 3) (leaf 8))')
    expect(canvas.height).toBe(2 * VALUE + LINES)
    const [top, right] = inkBetween(canvas, 0, VALUE)
    const below = inkBetween(canvas, VALUE + LINES, canvas.height)
    expect(below[0]).toBeLessThan(top)
    expect(below[1]).toBeGreaterThan(right)
    // The value is in the middle, and nothing is cut off.
    expect(Math.abs(top + right - (below[0] + below[1]))).toBeLessThanOrEqual(2)
    expect(below[1]).toBeLessThan(canvas.width)
  })

  test('shows on which side an only child is', async () => {
    const middle = ([from, to]: [number, number]) => (from + to) / 2
    const child = (canvas: HTMLCanvasElement) =>
      middle(inkBetween(canvas, VALUE + LINES, canvas.height)) -
      middle(inkBetween(canvas, 0, VALUE))
    expect(child(await picture('(binary-tree 1 (leaf 2) (leaf))'))).toBeLessThan(-5)
    expect(child(await picture('(binary-tree 1 (leaf) (leaf 2))'))).toBeGreaterThan(5)
  })

  test('lines meet the values they join', async () => {
    const canvas = await picture(
      '(binary-tree "a long value at the top" (leaf 1) (leaf "another long value"))',
    )
    const top = inkBetween(canvas, 0, VALUE)
    const start = inkBetween(canvas, VALUE, VALUE + 2)
    expect(Math.abs(top[0] + top[1] - (start[0] + start[1]))).toBeLessThanOrEqual(6)
    // The lines end above the middles of the values, so inside the row of them.
    const end = inkBetween(canvas, VALUE + LINES - 2, VALUE + LINES)
    const below = inkBetween(canvas, VALUE + LINES, canvas.height)
    expect(end[0]).toBeGreaterThan(below[0])
    expect(end[1]).toBeLessThan(below[1])
  })

  test('is described in words, sides and all', async () => {
    const canvas = await picture(
      '(binary-tree 5 (binary-tree 3 (leaf 1) (leaf)) (binary-tree "x" (leaf) (leaf (list 9))))',
    )
    expect(canvas.getAttribute('aria-label')).toBe(
      'binary tree: 5 (left: 3 (left: 1), right: "x" (right: (list 9)))',
    )
  })

  test('cuts a long value short', async () => {
    const canvas = await picture(`(leaf "${'a'.repeat(100)}")`)
    expect(canvas.getAttribute('aria-label')).toBe(
      `binary tree: "${'a'.repeat(38)}…`,
    )
  })

  test('draws a value that is an image as that image', async () => {
    const canvas = await picture(
      '(import image)\n(leaf (solid-square 40 (rgb 0 0 0)))',
    )
    expect(canvas.height).toBeGreaterThan(40)
    const [from, to] = inkBetween(canvas, canvas.height / 2, canvas.height / 2 + 1)
    expect(to - from).toBeGreaterThan(40)
  })

  test('describes a drawing in it as the drawing is described', async () => {
    const canvas = await picture(
      '(import image)\n(binary-tree (solid-circle 40 "red" "a red ball") (leaf 1) (leaf))',
    )
    expect(canvas.getAttribute('aria-label')).toBe(
      'binary tree: a red ball (left: 1)',
    )
  })

  test('is in the ink of the page: light on a dark one', async () => {
    document.documentElement.style.colorScheme = 'dark'
    try {
      const host = await show('(leaf 1)')
      const canvas = query(host, 'canvas') as HTMLCanvasElement
      const data = canvas.getContext('2d')?.getImageData(0, VALUE / 2, 4, 1).data
      expect(Math.max(...(data ?? []).slice(0, 3))).toBeGreaterThan(150)
    } finally {
      document.documentElement.style.colorScheme = ''
    }
  })
})

describe('where a tree is not a picture', () => {
  test('the empty tree is written as code', async () => {
    expect((await show('(leaf)')).textContent).toBe('(leaf)')
  })

  test('a tree inside another value is still a picture', async () => {
    const host = await show('(list (leaf 1) (leaf) 7)')
    expect(host.querySelectorAll('canvas')).toHaveLength(1)
    expect(host.textContent.replace(/\s+/g, ' ')).toBe('(list (leaf) 7)')
  })

  test('as text it is code, and as boxes its nodes', async () => {
    const text = await show('(leaf 1)', 'text')
    expect(text.textContent).toBe('(node (leaf) (leaf) 1)')
    const boxes = await show('(leaf 1)', 'debug')
    expect(boxes.querySelector('canvas')).toBeNull()
    expect(boxes.textContent).toContain('value')
  })
})

describe('a large tree', () => {
  /** A tree of `n` nodes, each the right child of the one above. */
  const chain = (n: number) => `
    (define chain
      (lambda (n) (if (zero? n) (leaf) (binary-tree n (leaf) (chain (- n 1))))))
    (chain ${n.toString()})`

  /** A tree with a node at each place down to `depth`, holding `value`. */
  const full = (depth: number, value: string) => `
    (define full
      (lambda (d)
        (if (zero? d) (leaf) (binary-tree ${value} (full (- d 1)) (full (- d 1))))))
    (full ${depth.toString()})`

  test('is drawn while a browser can show it', async () => {
    for (const expr of [chain(60), full(7, 'd')]) {
      const canvas = await picture(expr)
      expect(Math.max(canvas.width, canvas.height)).toBeLessThanOrEqual(4000)
    }
  })

  test.each([
    ['is too deep', chain(100)],
    ['is too wide', full(6, '"a value of thirty characters."')],
    ['has too many nodes', full(8, 'd')],
    ['has very many nodes', full(14, 'd')],
  ])('is written as code if it %s', async (_why, expr) => {
    const host = await show(expr)
    expect(host.querySelector('canvas')).toBeNull()
    expect(host.textContent).toMatch(/^\(node \((node|leaf).*\)$/)
    expect(host.textContent).not.toContain('error')
  })
})
