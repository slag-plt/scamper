import { enableAutoUnmount, mount } from '@vue/test-utils'
import { getAllByRole, getByRole } from '@testing-library/dom'
import { afterEach, beforeEach, expect, test } from 'vitest'
import { userEvent } from 'vitest/browser'

import FileHistoryModal from '../../../src/app/web/components/FileHistoryModal.vue'

// A file can have 200 versions (#953), so the list of them is one stop for Tab, and the
// arrow keys move in it. Where Tab goes and what scrolls are questions for a browser.

enableAutoUnmount(afterEach)

const snapshots = Array.from({ length: 40 }, (_, i) => ({
  id: i.toString(),
  // Half of them on each of two days.
  time: new Date(2025, 7, i < 20 ? 8 : 7, 14, 59 - i).toISOString(),
}))

let selections: () => number
let show: (versions: typeof snapshots) => Promise<void>
const list = () => getByRole(document.body, 'listbox')
const options = () => getAllByRole(list(), 'option')
const selected = () => options().indexOf(getByRole(list(), 'option', { selected: true }))
/** Which row has the focus, where 0 is the current version, or -1 for none of them. */
const focused = () => options().indexOf(document.activeElement as HTMLElement)
const isOn = (name: string) => document.activeElement === getByRole(document.body, 'button', { name })

beforeEach(() => {
  const dialog = mount(FileHistoryModal, {
    attachTo: document.body,
    props: {
      open: true, files: [{ filename: 'lab.scm' }], filename: 'lab.scm', snapshots,
      selectedContents: null, currentContents: 'now',
    },
  })
  show = (versions) => dialog.setProps({ snapshots: versions })
  selections = () => dialog.emitted('selectSnapshot')?.length ?? 0
  getByRole(document.body, 'combobox').focus()
})

test('Tab goes to the selected version, and from any version out of the list', async () => {
  await userEvent.tab()
  expect(focused()).toBe(1)
  await userEvent.keyboard('{ArrowUp}')
  await userEvent.tab()
  expect(isOn('Close')).toBe(true)
  await userEvent.tab({ shift: true })
  expect(focused()).toBe(1)
  await userEvent.keyboard('{End}')
  await userEvent.tab({ shift: true })
  expect(document.activeElement).toBe(getByRole(document.body, 'combobox'))
})

test('the arrow keys, Home and End move the focus, and Enter and Space select', async () => {
  await userEvent.tab()
  const before = selections()
  await userEvent.keyboard('{ArrowDown}{ArrowDown}')
  expect(focused()).toBe(3)
  await userEvent.keyboard('{Home}{ArrowUp}')
  expect(focused()).toBe(0)
  await userEvent.keyboard('{End}{ArrowDown}')
  expect(focused()).toBe(40)
  // Each selection has a version fetched.
  expect(selections()).toBe(before)

  await userEvent.keyboard('{Enter}')
  expect(selected()).toBe(40)
  await userEvent.keyboard('{ArrowUp} ')
  expect(selected()).toBe(39)
  expect(selections()).toBe(before + 2)
  await userEvent.tab()
  await userEvent.tab({ shift: true })
  expect(focused()).toBe(39)
})

test('no version has the focus under the heading of its day', async () => {
  await userEvent.tab()
  await userEvent.keyboard('{End}')
  for (let row = 40; row > 0; row--) {
    expect(focused()).toBe(row)
    const version = options()[row].getBoundingClientRect()
    const heading = options()[row].parentElement?.querySelector('.day')?.getBoundingClientRect()
    // They can touch, give or take a rounding error.
    expect(version.top - (heading?.bottom ?? NaN)).toBeGreaterThan(-0.1)
    await userEvent.keyboard('{ArrowUp}')
  }
})

test('the versions of another file are shown from the top, and Tab gets to them', async () => {
  await userEvent.tab()
  await userEvent.keyboard('{End}')
  expect(list().scrollTop).toBeGreaterThan(0)
  await show(snapshots.slice(0, 30).map((each) => ({ ...each, id: `other-${each.id}` })))
  expect(list().scrollTop).toBe(0)
  getByRole(document.body, 'combobox').focus()
  await userEvent.tab()
  expect(focused()).toBe(1)
})
