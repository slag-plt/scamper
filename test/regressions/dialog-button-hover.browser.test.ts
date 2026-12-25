import { mount } from '@vue/test-utils'
import { findByRole } from '@testing-library/dom'
import { userEvent } from 'vitest/browser'
import { afterEach, beforeEach, expect, test } from 'vitest'
import FileHistoryModal from '../../src/app/web/components/FileHistoryModal.vue'
import ModalHost from '../../src/app/web/components/ModalHost.vue'
import {
  activeModal,
  dismissModal,
  modalAlert,
  modalConfirm,
} from '../../src/app/web/composables/use-modals'

// The main button of a dialog took the pale hover color of the ordinary ones,
// under its white text. Which rule wins is a question for a browser.

const COLORS = {
  '--accent': 'rgb(0, 100, 0)',
  '--danger': 'rgb(150, 0, 0)',
  '--surface-hover': 'rgb(240, 240, 240)',
}

let unmount: () => void

// The palette is in public/css/theme.css, which nothing loads here.
beforeEach(() => {
  for (const [name, color] of Object.entries(COLORS)) {
    document.documentElement.style.setProperty(name, color)
  }
})

afterEach(() => {
  while (activeModal.value !== null) dismissModal()
  unmount()
  for (const name of Object.keys(COLORS)) {
    document.documentElement.style.removeProperty(name)
  }
})

async function colorUnderMouse(name: string): Promise<string> {
  const button = await findByRole(document.body, 'button', { name })
  await userEvent.hover(button)
  expect(button.matches(':hover')).toBe(true)
  return getComputedStyle(button).backgroundColor
}

test('a message keeps the color of its main button under the mouse', async () => {
  const dialogs = mount(ModalHost, { attachTo: document.body })
  unmount = () => { dialogs.unmount() }
  void modalAlert({ message: 'Hello' })
  expect(await colorUnderMouse('OK')).toBe(COLORS['--accent'])
})

test('so does a question about something that cannot be undone', async () => {
  const dialogs = mount(ModalHost, { attachTo: document.body })
  unmount = () => { dialogs.unmount() }
  void modalConfirm({ message: 'Sure?', confirmLabel: 'Delete', danger: true })
  expect(await colorUnderMouse('Delete')).toBe(COLORS['--danger'])
  expect(await colorUnderMouse('Cancel')).toBe(COLORS['--surface-hover'])
})

test('so does the file history', async () => {
  const history = mount(FileHistoryModal, {
    attachTo: document.body,
    props: {
      open: true,
      files: [{ filename: 'lab.scm' }],
      filename: 'lab.scm',
      snapshots: [{ id: '1', time: '2026-12-25T10:00:00.000Z' }],
      selectedContents: 'old',
      currentContents: 'new',
    },
  })
  unmount = () => { history.unmount() }
  expect(await colorUnderMouse('Restore this version')).toBe(COLORS['--accent'])
})
