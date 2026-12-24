import { mount } from '@vue/test-utils'
import { afterEach, expect, test } from 'vitest'
import DebugConsole from '../../../src/app/web/components/DebugConsole.vue'
import type { DebugEntry } from '../../../src/app/web/composables/use-debug-console'
import { query } from '../../dom'

let wrapper: ReturnType<typeof mount> | undefined

afterEach(() => {
  wrapper?.unmount()
  document.body.innerHTML = ''
})

function numbers(n: number): DebugEntry[] {
  return Array.from({ length: n }, (_, id) => ({ id, text: `entry ${id}` }))
}

/** Whether `text` is in view in the console. */
function isInView(text: string): boolean {
  const box = query(document.body, '.debug-console').getBoundingClientRect()
  const entry = [...document.querySelectorAll('.debug-entry')].find(
    (el) => el.textContent === text,
  )
  if (entry === undefined) throw new Error(`no entry "${text}"`)
  const { top, bottom } = entry.getBoundingClientRect()
  return top >= box.top && bottom <= box.bottom
}

async function twoFrames() {
  await new Promise(requestAnimationFrame)
  await new Promise(requestAnimationFrame)
}

/** Mounts a console 200 pixels high. @returns what it is in, to hide it by. */
function mountWith(n: number): HTMLElement {
  const parent = document.createElement('div')
  document.body.append(parent)
  wrapper = mount(DebugConsole, {
    props: { entries: numbers(n) },
    attrs: { style: 'height: 200px' },
    attachTo: parent,
  })
  return parent
}

test('it follows what arrives, unless scrolled back', async () => {
  mountWith(100)
  expect(isInView('entry 0')).toBe(false)
  expect(isInView('entry 99')).toBe(true)
  await wrapper?.setProps({ entries: numbers(200) })
  expect(isInView('entry 199')).toBe(true)

  query(document.body, '.debug-console').scrollBy(0, -1000)
  // The browser notes what is in view when it draws, and holds on to that.
  await twoFrames()
  const isShown = (e: DebugEntry) => isInView(e.text)
  const before = numbers(200).filter(isShown)
  expect(before).not.toHaveLength(0)
  await wrapper?.setProps({ entries: numbers(300) })
  await twoFrames()
  expect(numbers(300).filter(isShown)).toEqual(before)
})

test('filled while its tab is hidden, it is shown at its end', async () => {
  // It usually is: the output stays in front when a program probes.
  const parent = mountWith(0)
  parent.style.display = 'none'
  await wrapper?.setProps({ entries: numbers(100) })
  parent.style.display = ''
  expect(isInView('entry 99')).toBe(true)
})

test('a few entries are at the top', () => {
  mountWith(2)
  const box = query(document.body, '.debug-console').getBoundingClientRect()
  const first = query(document.body, '.debug-entry').getBoundingClientRect()
  expect(first.top - box.top).toBeLessThan(20)
})
