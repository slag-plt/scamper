import { enableAutoUnmount, mount } from '@vue/test-utils'
import { getAllByRole, getByRole } from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { userEvent } from 'vitest/browser'
import OutputPane from '../../../src/app/web/components/OutputPane.vue'
import TraceWindow from '../../../src/app/web/components/TraceWindow.vue'
import type { OutputChannel } from '../../../src/lpm/output'
import { initialize } from '../../../src/scamper'
import { expToString } from '../../../src/scheme/ast'
import { traceStepExp } from '../../../src/scheme/trace'
import '../../../src/app/web/renderers'
import { query } from '../../dom'
import { traceSteps } from '../../harness'

await initialize()
enableAutoUnmount(afterEach)
afterEach(() => {
  document.body.innerHTML = ''
})

// The pop-up on a name in a trace, with what it stands for (#874). It is drawn
// in the browser's top layer, which jsdom does not have, and opens for a real
// pointer. What each name stands for is tested in test/scheme/raise.test.ts.

const PROGRAM = `
  (define gs (list car (lambda (x) (length gs))))
  (define f (lambda (n) (if (= n 0) (length gs) (f (- n 1)))))
  (+ 1 (f 1))`

/** The steps of `src`, from the one that reads `first`. */
async function stepsFrom(src: string, first: string) {
  const steps = await traceSteps(src)
  const at = steps.findIndex((s) => {
    const exp = traceStepExp(s)
    return exp !== undefined && expToString(exp) === first
  })
  if (at < 0) throw new Error(`no step ${first}`)
  return steps.slice(at)
}

const nameIn = (root: HTMLElement, name: string) =>
  getAllByRole(root, 'button', { name })[0]
/** The pop-ups, with any that has yet to appear, which has no role to find. */
const definitions = () => [
  ...document.querySelectorAll<HTMLElement>('.definition'),
]
const definitionOf = (name: string) =>
  getByRole(document.body, 'group', { name: `Definition of ${name}` })

/** Lets Vue draw, and the browser after it, without the wait before a pop-up. */
async function settle() {
  for (let i = 0; i < 3; i++) await new Promise(requestAnimationFrame)
  for (const definition of definitions()) {
    definition.getAnimations().forEach((a) => { a.finish() })
  }
}

/** Whether a click at (`x`, `y`) would be one on `el`. */
const isAt = (el: HTMLElement, x: number, y: number) =>
  el.contains(document.elementFromPoint(x, y))

describe('a name in the Step window', () => {
  let step: HTMLElement
  /** Somewhere that no pop-up reaches. */
  let elsewhere: HTMLElement

  beforeEach(async () => {
    document.body.innerHTML =
      '<div id="host"></div><p id="elsewhere" style="margin-top: 500px">Elsewhere</p>'
    elsewhere = query(document, '#elsewhere')
    await userEvent.hover(elsewhere)
    mount(TraceWindow, {
      props: { source: '', steps: await stepsFrom(PROGRAM, '(+ 1 (f 1))') },
      attachTo: query(document, '#host'),
    })
    step = query(document, '.trace-step')
  })

  test('shows its definition while the pointer is on either', async () => {
    await userEvent.hover(nameIn(step, 'f'))
    await settle()
    const definition = definitionOf('f')
    expect(definition.innerText).toBe(
      '(lambda (n)\n  (if (= n 0)\n      (length gs)\n      (f (- n 1))))',
    )
    await userEvent.hover(definition)
    await settle()
    expect(definitions()).toEqual([definition])
    await userEvent.hover(elsewhere)
    await settle()
    expect(definitions()).toEqual([])
  })

  test('keeps it open after a click, until the next or one elsewhere', async () => {
    const f = nameIn(step, 'f')
    for (const close of [f, elsewhere]) {
      await userEvent.click(f)
      await userEvent.hover(elsewhere)
      await settle()
      expect(definitions()).toHaveLength(1)
      await userEvent.click(close)
      await userEvent.hover(elsewhere)
      await settle()
      expect(definitions()).toEqual([])
    }
  })

  test('keeps it open after a click on a name in it', async () => {
    await userEvent.hover(nameIn(step, 'f'))
    await settle()
    await userEvent.click(nameIn(definitionOf('f'), 'gs'))
    await userEvent.hover(elsewhere)
    await settle()
    expect(definitions()).toHaveLength(2)
  })

  test('does not catch a pointer that only passes the name', async () => {
    const f = nameIn(step, 'f')
    await userEvent.hover(f)
    await vi.waitFor(() => { expect(definitions()).toHaveLength(1) })
    const [definition] = definitions()
    const [wait] = definition.getAnimations()
    wait.pause()
    const { left, top } = definition.getBoundingClientRect()
    wait.currentTime = 140
    expect(isAt(definition, left + 5, top + 5)).toBe(false)
    wait.currentTime = 200
    expect(isAt(definition, left + 5, top + 5)).toBe(true)
  })

  test('waits for the tap of a finger', async () => {
    const f = nameIn(step, 'f')
    const enter = (pointerType: string) =>
      f.parentElement?.dispatchEvent(new PointerEvent('pointerenter', { pointerType }))
    enter('touch')
    await settle()
    expect(definitions()).toEqual([])
    enter('mouse')
    await settle()
    expect(definitions()).toHaveLength(1)
  })

  test('leaves Ctrl+Enter to the IDE', async () => {
    nameIn(step, 'f').focus()
    await userEvent.keyboard('{Control>}{Enter}{/Control}')
    await settle()
    expect(definitions()).toEqual([])
  })

  test('closes when focus goes elsewhere', async () => {
    nameIn(step, 'f').focus()
    await userEvent.keyboard('{Enter}')
    await settle()
    await userEvent.keyboard('{Tab}')
    await settle()
    expect(definitions()).toHaveLength(1)
    await userEvent.keyboard('{Shift>}{Tab}{Tab}{/Shift}')
    await settle()
    expect(definitions()).toEqual([])
    expect(step.contains(document.activeElement)).toBe(true)
    expect(document.activeElement).not.toBe(nameIn(step, 'f'))
  })

  test.each(['{Enter}', ' '])('opens and closes with the key "%s"', async (key) => {
    const f = nameIn(step, 'f')
    f.focus()
    await settle()
    expect(definitions()).toEqual([])
    expect(f.ariaExpanded).toBe('false')
    await userEvent.keyboard(key)
    await settle()
    expect(f.ariaExpanded).toBe('true')
    expect(f.getAttribute('aria-controls')).toBe(definitionOf('f').id)
    await userEvent.keyboard(key)
    await settle()
    expect(definitions()).toEqual([])
  })

  test('closes with Escape, which goes no further, and gives focus back', async () => {
    const onKey = vi.fn()
    document.addEventListener('keydown', onKey)
    const f = nameIn(step, 'f')
    f.focus()
    await userEvent.keyboard('{Enter}')
    await settle()
    await userEvent.keyboard('{Tab}')
    expect(definitionOf('f').contains(document.activeElement)).toBe(true)
    onKey.mockClear()
    await userEvent.keyboard('{Escape}')
    await settle()
    document.removeEventListener('keydown', onKey)
    expect(definitions()).toEqual([])
    expect(document.activeElement).toBe(f)
    expect(onKey).not.toHaveBeenCalled()
  })

  test('shows the definitions of the names in a definition', async () => {
    await userEvent.hover(nameIn(step, 'f'))
    await settle()
    await userEvent.hover(nameIn(definitionOf('f'), 'gs'))
    await settle()
    expect(definitionOf('gs').innerText).toBe(
      '(list car\n      (lambda (x)\n        (length gs)))',
    )
    expect(definitions()).toHaveLength(2)
    await userEvent.keyboard('{Escape}')
    await settle()
    expect(definitions()).toEqual([])
  })

  test('closes when the window changes size, and gives focus back', async () => {
    nameIn(step, 'f').focus()
    await userEvent.keyboard('{Enter}')
    await settle()
    await userEvent.keyboard('{Tab}')
    expect(definitionOf('f').contains(document.activeElement)).toBe(true)
    window.dispatchEvent(new Event('resize'))
    await settle()
    expect(definitions()).toEqual([])
    expect(document.activeElement).toBe(nameIn(step, 'f'))
  })
})

test('closes when another step is shown, even with the name in the same place', async () => {
  mount(TraceWindow, {
    props: {
      source: '',
      steps: await stepsFrom(
        '(define f (lambda (n) n))\n(f (+ 1 2))',
        '(f (+ 1 2))',
      ),
    },
    attachTo: document.body,
  })
  const step = query(document, '.trace-step')
  nameIn(step, 'f').focus()
  await userEvent.keyboard('{Enter}')
  await settle()
  expect(definitions()).toHaveLength(1)
  // Not with the mouse, since pressing it elsewhere closes the pop-up anyway.
  getByRole(document.body, 'button', { name: 'Next step' }).click()
  await settle()
  expect(step.innerText).toBe('(f 3)')
  expect(definitions()).toEqual([])
})

test('a long definition does not cover the name, wherever that is', async () => {
  const steps = await stepsFrom(
    `(define fs (list ${'(lambda (x) x) '.repeat(60)}))\n(length fs)`,
    '(length fs)',
  )
  const host = document.createElement('div')
  host.style.position = 'absolute'
  document.body.append(host)
  mount(TraceWindow, { props: { source: '', steps }, attachTo: host })
  const fs = nameIn(host, 'fs')
  for (let at = 0; at < window.innerHeight - 40; at += 20) {
    host.style.top = `${String(at)}px`
    fs.focus()
    await userEvent.keyboard('{Enter}')
    await settle()
    const name = fs.getBoundingClientRect()
    const box = definitionOf('fs').getBoundingClientRect()
    expect(box.top >= name.bottom - 1 || box.bottom <= name.top + 1).toBe(true)
    await userEvent.keyboard('{Enter}')
    await settle()
  }
})

test('nothing in a definition is marked as changed', async () => {
  // The first step has nothing before it, and in the second all has changed.
  const steps = await stepsFrom(
    '(define f (lambda (n) (* n 2)))\n(if #t f 0)',
    '(if #t f 0)',
  )
  mount(TraceWindow, {
    props: { source: '', steps, index: 1 },
    attachTo: document.body,
  })
  const f = nameIn(query(document, '.trace-step .trace-changed'), 'f')
  await userEvent.click(f)
  await settle()
  expect(definitionOf('f').querySelector('.trace-changed')).toBeNull()
})

test('a button in a definition stays in the step', async () => {
  const steps = await stepsFrom(
    `(import html)
     (define b (button "Press" (lambda () 1)))
     (define f (lambda (n) (list n b)))
     (list b (f 1))`,
    '(list [HTMLElement] (f 1))',
  )
  mount(TraceWindow, { props: { source: '', steps }, attachTo: document.body })
  const step = query(document, '.trace-step')
  const press = query(step, 'button')
  await userEvent.click(nameIn(step, 'f'))
  await settle()
  expect(definitionOf('f').innerText).toContain('(list n [HTMLElement])')
  expect(definitionOf('f').contains(press)).toBe(false)
  expect(step.contains(press)).toBe(true)
})

describe('in a pane that scrolls', () => {
  /** An output pane of 90 pixels at `top`, showing a step that names `f`. */
  async function mountPane(top: number): Promise<HTMLElement> {
    const [step] = await stepsFrom(PROGRAM, '(+ 1 (f 1))')
    const host = document.createElement('div')
    host.style.cssText = `position: absolute; top: ${String(top)}px; width: 300px; height: 90px`
    document.body.append(host)
    const pane = mount(OutputPane, { attachTo: host })
    query(host, ':scope > div').style.height = '100%'
    const { display } = pane.vm as unknown as { display: OutputChannel }
    display.send('first')
    display.send(step)
    for (let i = 0; i < 20; i++) display.send(i)
    await vi.waitFor(() => nameIn(host, 'f'))
    await settle()
    const { scrollHeight, clientHeight } = query(host, '.output-scroll')
    expect(scrollHeight).toBeGreaterThan(clientHeight)
    return host
  }

  /** Whether all of `el` can be seen, with nothing over it. */
  function isInFullView(el: HTMLElement): boolean {
    const { left, right, top, bottom } = el.getBoundingClientRect()
    return [
      [left + 5, top + 5],
      [right - 5, top + 5],
      [left + 5, bottom - 5],
      [right - 5, bottom - 5],
    ].every(([x, y]) => isAt(el, x, y))
  }

  test.each([
    ['below the name', 100],
    ['above it, at the bottom of the window', window.innerHeight - 100],
  ])('is shown whole, %s', async (where, top) => {
    const f = nameIn(await mountPane(top), 'f')
    f.scrollIntoView({ block: 'nearest' })
    await settle()
    await userEvent.click(f)
    await settle()
    const definition = definitionOf('f')
    const name = f.getBoundingClientRect()
    const box = definition.getBoundingClientRect()
    if (where.startsWith('below')) expect(box.top).toBeCloseTo(name.bottom, 0)
    else expect(box.bottom).toBeCloseTo(name.top, 0)
    expect(box.left).toBeCloseTo(name.left, 0)
    expect(isInFullView(definition)).toBe(true)
  })

  test('closes when the pane scrolls, but not when another does', async () => {
    const host = await mountPane(100)
    const other = document.createElement('div')
    other.style.cssText = 'height: 20px; overflow: auto'
    other.innerHTML = '<div style="height: 200px"></div>'
    document.body.append(other)
    await userEvent.click(nameIn(host, 'f'))
    await settle()
    other.scrollTop = 30
    await settle()
    expect(definitions()).toHaveLength(1)
    query(host, '.output-scroll').scrollTop = 5
    await settle()
    expect(definitions()).toEqual([])
  })
})
