import { mount } from '@vue/test-utils'
import { getByRole, waitFor } from '@testing-library/dom'
import { userEvent } from 'vitest/browser'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import '../../src/app/web/renderers'
import { requireWaf } from '../../src/js/music/webaudiofont/webaudiofont'
import type { Value } from '../../src/lpm'
import HtmlRenderer from '../../src/lpm/renderers/html'
import ValueRenderer from '../../src/lpm/renderers/vue/ValueRenderer.vue'
import { initialize } from '../../src/scamper'
import { runProgramValues } from '../harness.js'

// Pressing play twice played a sound twice, and stop ended only the last one. In the output,
// nothing was left to stop it with once the program ran again.

await initialize()

/** What can be heard. */
let playing: Set<unknown>

beforeEach(() => {
  playing = new Set()
  const { prototype } = AudioBufferSourceNode
  const start = Reflect.get(prototype, 'start') as () => void
  const stop = Reflect.get(prototype, 'stop') as () => void
  vi.spyOn(prototype, 'start').mockImplementation(function (this: AudioBufferSourceNode) {
    playing.add(this)
    start.call(this)
  })
  vi.spyOn(prototype, 'stop').mockImplementation(function (this: AudioBufferSourceNode) {
    playing.delete(this)
    stop.call(this)
  })
  // Without the instruments, which are loaded from another site.
  const { player } = requireWaf()
  vi.spyOn(requireWaf(), 'getInstrument').mockReturnValue({})
  vi.spyOn(player, 'queueWaveTable').mockImplementation(() => { playing.add({}) })
  vi.spyOn(player, 'cancelQueue').mockImplementation(() => { playing.clear() })
})

afterEach(() => {
  vi.restoreAllMocks()
  document.body.innerHTML = ''
})

/** @returns a new place on the page */
function place(): HTMLElement {
  const player = document.createElement('div')
  document.body.append(player)
  return player
}

/** Shows `value` as the IDE does. */
function inIde(value: Value) {
  const player = place()
  const wrapper = mount(ValueRenderer, { props: { value }, attachTo: player })
  return { player, close: () => { wrapper.unmount() } }
}

/** Shows `value` as a reading does. */
function inReading(value: Value) {
  const player = place()
  player.append(HtmlRenderer.render(value))
  return { player }
}

const press = (player: HTMLElement, name: string) =>
  userEvent.click(getByRole(player, 'button', { name }))

const isPlaying = (count: number) =>
  waitFor(() => { expect(playing.size).toBe(count) })

describe.each([
  ['a sample', '(import audio)\n(sample-node (make-vector 480000 0.1))'],
  ['a composition', '(import music)\n(note 60 wn)'],
])('%s', (_, program) => {
  test.each([
    ['in the IDE', inIde],
    ['in a reading', inReading],
  ])('is played once however often one presses play, and stopped, %s', async (_, show) => {
    const [value] = await runProgramValues(program)
    const { player } = show(value)
    await press(player, '▶')
    await isPlaying(1)
    const [first] = playing
    await press(player, '▶')
    await waitFor(() => { expect(playing.has(first)).toBe(false) })
    await isPlaying(1)
    await press(player, '■')
    await isPlaying(0)
  })

  test('stops as its player goes away', async () => {
    const [value] = await runProgramValues(program)
    const { player, close } = inIde(value)
    await press(player, '▶')
    await isPlaying(1)
    close()
    expect(playing.size).toBe(0)
  })
})

test('a composition that goes away leaves others playing', async () => {
  const [value] = await runProgramValues('(import music)\n(note 60 wn)')
  const silent = inIde(value)
  const { player } = inIde(value)
  await press(player, '▶')
  await isPlaying(1)
  silent.close()
  expect(playing.size).toBe(1)
})
