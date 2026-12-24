import { mount } from '@vue/test-utils'
import { afterEach, expect, test } from 'vitest'
import { h } from 'vue'
import OutputPane from '../../../src/app/web/components/OutputPane.vue'
import ReplWindow from '../../../src/app/web/components/ReplWindow.vue'
import { Env, type Value } from '../../../src/lpm'
import { ScamperError } from '../../../src/lpm/error'
import type { OutputChannel } from '../../../src/lpm/output'
import { initialize } from '../../../src/scamper'
import '../../../src/app/web/renderers'
import { query, required } from '../../dom'
import { runProgramValues } from '../../harness'

await initialize()

// Values laid out for the width of the window they are in (#457). jsdom has no
// widths, so there every value gets 80 columns.

const STUDENTS = `
  (import image)
  (struct student (name age course))
  (list (student "Ada" 36 "Mathematics") (student "Grace" 85 "Computer Science"))
  (range 100)`

let wrapper: ReturnType<typeof mount> | undefined
afterEach(() => {
  wrapper?.unmount()
  document.body.innerHTML = ''
})

/** Mounts what `render` gives in a box that is `width` wide. */
function mountIn(width: number, render: () => ReturnType<typeof h>): HTMLElement {
  const box = document.createElement('div')
  document.body.append(box)
  wrapper = mount(render, { attachTo: box })
  const root = required(box.firstElementChild as HTMLElement | null, 'a root')
  root.style.cssText = `display: flex; flex-direction: column; height: 400px; width: ${String(width)}px`
  return root
}

const mountRepl = (width: number, values: Value[]) =>
  mountIn(width, () =>
    h(ReplWindow, {
      banner: '',
      isBusy: false,
      entries: [
        { id: 0, source: '', values, programs: [], isRunning: false, ran: true, env: Env.empty },
      ],
    }),
  )

/** Lets a ResizeObserver fire and Vue draw again afterwards. */
async function settle() {
  for (let i = 0; i < 4; i++) await new Promise(requestAnimationFrame)
}

/** @returns the lines of text in `el`, having checked that the browser broke none. */
function linesOf(el: Element): string[] {
  const code = required(el.querySelector('code'), 'code')
  const lines = code.textContent.split('\n')
  const range = document.createRange()
  range.selectNodeContents(code)
  const tops = new Set([...range.getClientRects()].map((r) => Math.round(r.top)))
  expect(tops.size).toBe(lines.length)
  return lines
}

test('a value in the REPL follows the width of the window, up to 80 columns', async () => {
  const [students, numbers] = await runProgramValues(STUDENTS)
  const root = mountRepl(1200, [students, numbers])
  const longest = () =>
    [...root.querySelectorAll('.repl-value')].map((value) =>
      Math.max(...linesOf(value).map((line) => line.length)),
    )
  await settle()
  expect(longest()[0]).toBe(79)
  expect(longest()[1]).toBeGreaterThan(76)
  expect(longest()[1]).toBeLessThanOrEqual(80)

  root.style.width = '600px'
  await settle()
  const lines = [
    '(list (student "Ada" 36 "Mathematics")',
    '      (student "Grace" 85 "Computer Science"))',
  ]
  const value = query(root, '.repl-value')
  expect(linesOf(value)).toEqual(lines)
  getSelection()?.selectAllChildren(value)
  expect(String(getSelection()).trim()).toBe(lines.join('\n'))
  expect(longest()[1]).toBeGreaterThan(50)
  expect(longest()[1]).toBeLessThan(75)

  // Out of sight, as behind another tab, it keeps the layout that it had.
  const before = root.textContent
  root.style.display = 'none'
  await settle()
  expect(root.textContent).toBe(before)

  // A larger font fits fewer characters in the same width.
  root.style.display = 'flex'
  root.style.fontSize = '24px'
  await settle()
  expect(longest()[1]).toBeLessThan(42)

  root.style.fontSize = ''
  root.style.width = '1200px'
  await settle()
  expect(longest()[0]).toBe(79)
})

test('void and errors make no blank lines', async () => {
  const [voids] = await runProgramValues('(map (lambda (i) void) (range 20))')
  const error = new ScamperError('Runtime', 'a message that takes up the line')
  const root = mountRepl(400, [voids, [error, error, 5]])
  await settle()
  const text = [...root.querySelectorAll('.repl-value')].map((value) =>
    [...value.querySelectorAll('code')].map((code) => code.textContent),
  )
  expect(text).toEqual([[`(list${' '.repeat(20)})`], ['(vector ', ' ', ' 5)']])
})

/** Mounts an output pane `width` wide that shows `values`. */
function mountOutput(width: number, values: Value[]): HTMLElement {
  const root = mountIn(width, () => h(OutputPane))
  const pane = required(wrapper, 'a wrapper').findComponent(OutputPane)
  const { display } = pane.vm as unknown as { display: OutputChannel }
  values.forEach((v) => { display.send(v) })
  return root
}

// If a scroll bar could change the layout, a value could get shorter from one
// appearing, and longer again from it going away, without end.
test.each([
  ['output', mountOutput],
  ['REPL', mountRepl],
])('in the %s, a layout does not depend on a scroll bar', async (_where, mountWith) => {
  const values = await runProgramValues(`
    (struct classmates (name age course))
    (map (lambda (i)
           (classmates (string-append "Student " (number->string i)) (+ 18 i) "Mathematics"))
         (range 11))`)
  const root = mountWith(400, values)
  const layouts = new Set<string>()
  // In steps smaller than a scroll bar, so that none is passed over.
  for (let width = 240; width <= 480; width += 12) {
    const [scrolling, whole] = [100, 3000].map((height) => async () => {
      root.style.width = `${String(width)}px`
      root.style.height = `${String(height)}px`
      await settle()
      return root.textContent
    })
    const layout = await scrolling()
    expect(layout).toContain('Mathematics')
    expect(await whole()).toBe(layout)
    layouts.add(layout)
  }
  // Or the widths would prove nothing.
  expect(layouts.size).toBeGreaterThan(1)
})

test('the output has no room below its last value', async () => {
  const root = mountOutput(400, [1])
  await settle()
  const last = query(root, '.base-item').getBoundingClientRect().bottom
  root.style.height = `${String(Math.ceil(last - root.getBoundingClientRect().top))}px`
  await settle()
  const scroller = query(root, '.output-scroll')
  expect(scroller.scrollHeight).toBe(scroller.clientHeight)
})

// The browser rounds the size of a character, which adds up over a line.
test('at any width, no line that the layout made is broken again', async () => {
  const [numbers] = await runProgramValues('(range 100)')
  const root = mountRepl(400, [numbers])
  for (const size of ['14px', '17.6px']) {
    root.style.fontSize = size
    for (let width = 400; width < 440; width++) {
      root.style.width = `${String(width)}px`
      await settle()
      linesOf(query(root, '.repl-value'))
    }
  }
})

test.each([
  ['pictures', 'canvas', '(circle 20 "solid" "red")'],
  ['elements', 'button', '(button "Go" (lambda () 1))'],
])('a list of %s is left to the browser to wrap', async (_what, tag, code) => {
  const [list] = await runProgramValues(`
    (import image)
    (import html)
    (map (lambda (i) ${code}) (range 100))`)
  const root = mountRepl(600, [list])
  await settle()
  const value = query(root, '.repl-value')
  expect(value.querySelectorAll(tag)).toHaveLength(100)
  expect(value.textContent).not.toContain('\n')
  expect(value.scrollWidth).toBeLessThanOrEqual(600)
})

test('the output stays about where it was when the pane changes width', async () => {
  const [students, numbers] = await runProgramValues(STUDENTS)
  const root = mountOutput(
    900,
    Array.from({ length: 200 }, (_, i) => (i % 2 === 0 ? students : numbers)),
  )
  const scroller = query(root, '.output-scroll')
  await settle()

  /** Checks that the rows on the page touch, and finds the first in sight. */
  const firstRow = () => {
    const rows = [...root.querySelectorAll<HTMLElement>('.base-item')]
      .map((row) => ({ index: row.dataset.index, box: row.getBoundingClientRect() }))
      .sort((a, b) => a.box.top - b.box.top)
    rows.slice(1).forEach((row, i) => {
      expect(Math.abs(row.box.top - rows[i].box.bottom)).toBeLessThan(1.5)
    })
    const { top } = root.getBoundingClientRect()
    return Number(rows.find((row) => row.box.bottom > top + 1)?.index)
  }

  scroller.scrollTop = 4000
  await settle()
  const first = firstRow()
  expect(first).toBeGreaterThan(20)
  for (const width of [700, 450, 900]) {
    root.style.width = `${String(width)}px`
    await settle()
    // Not exactly the same, as the heights of the rows above are only known once
    // they have been in sight.
    expect(Math.abs(firstRow() - first)).toBeLessThan(15)
  }

  // The rows out of sight had another height when they were last seen.
  root.style.width = '450px'
  await settle()
  for (const top of [2000, 0, 6000]) {
    scroller.scrollTop = top
    await settle()
    firstRow()
  }
})
