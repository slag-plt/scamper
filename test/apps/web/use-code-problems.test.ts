import { effectScope, nextTick, ref } from 'vue'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { QUIET_MS, useCodeProblems } from '../../../src/app/web/composables/use-code-problems'
import { setCodeProblems, setPaneWanted } from '../../../src/app/web/code-problems'
import { mkDiagnostic } from '../../../src/scheme/diagnostic'
import { mkLoc, mkRange } from '../../../src/lpm/range'
import { required } from '../../dom'

const problemOn = (line: number, lastLine = line) =>
  mkDiagnostic('Parse', 'error', 'oh no', mkRange(mkLoc(line, 1, 0), mkLoc(lastLine, 2, 1)))

describe('when the Code Problems pane opens and closes by itself', () => {
  const cursorLine = ref(1)
  const onShown = vi.fn()
  let scope: ReturnType<typeof effectScope>
  let pane: ReturnType<typeof useCodeProblems>

  beforeEach(() => {
    vi.useFakeTimers()
    localStorage.clear()
    onShown.mockClear()
    cursorLine.value = 5
    setCodeProblems([])
    setPaneWanted(true)
    scope = effectScope()
    pane = required(scope.run(() =>
      useCodeProblems({ cursorLine, resize: (change) => { change() }, onShown })), 'a pane')
  })

  afterEach(() => {
    scope.stop()
    vi.useRealTimers()
  })

  /** An edit after which the analysis finds problems on `lines`. */
  async function type(...lines: number[]) {
    pane.noteEdit()
    setCodeProblems(lines.map((line) => problemOn(line)))
    await nextTick()
  }

  test('it waits until nobody has typed for a while, and closes at once', async () => {
    await type(5)
    vi.advanceTimersByTime(QUIET_MS - 1)
    expect(pane.isOpen.value).toBe(false)
    await type(5)
    vi.advanceTimersByTime(QUIET_MS - 1)
    expect(pane.isOpen.value).toBe(false)
    vi.advanceTimersByTime(1)
    expect(pane.isOpen.value).toBe(true)
    expect(onShown).toHaveBeenCalledOnce()

    // It stays as one goes on typing, and is not news again.
    await type(5, 9)
    expect(pane.isOpen.value).toBe(true)
    expect(onShown).toHaveBeenCalledOnce()
    await type()
    expect(pane.isOpen.value).toBe(false)
  })

  test('it does not open for what is mended in time', async () => {
    await type(5)
    await type()
    vi.advanceTimersByTime(QUIET_MS * 2)
    expect(pane.isOpen.value).toBe(false)
    expect(onShown).not.toHaveBeenCalled()
  })

  test('it opens at once for a problem on another line, or as one leaves the line', async () => {
    await type(5, 7)
    expect(pane.isOpen.value).toBe(true)
    await type()
    await type(5)
    expect(pane.isOpen.value).toBe(false)
    cursorLine.value = 6
    await nextTick()
    expect(pane.isOpen.value).toBe(true)
  })

  test('a form of several lines is one place', async () => {
    setCodeProblems([problemOn(3, 8)])
    await nextTick()
    expect(pane.isOpen.value).toBe(false)
  })

  test('once closed by hand, it stays closed until someone runs such code', async () => {
    await type(7)
    pane.toggle()
    expect(pane.isOpen.value).toBe(false)
    await type(7)
    await type()
    await type(7)
    vi.advanceTimersByTime(QUIET_MS * 2)
    expect(pane.isOpen.value).toBe(false)

    pane.showForRun()
    expect(pane.isOpen.value).toBe(true)
    expect(onShown).toHaveBeenCalledTimes(2)
    // Whoever runs it again hears it again.
    pane.showForRun()
    expect(onShown).toHaveBeenCalledTimes(3)
  })

  test('opened by hand, it opens by itself again too', async () => {
    await type(7)
    pane.toggle()
    pane.toggle()
    expect(pane.isOpen.value).toBe(true)
    // They know that they have opened it.
    expect(onShown).toHaveBeenCalledOnce()
    await type()
    await type(7)
    expect(pane.isOpen.value).toBe(true)
  })

  test('there is nothing to show without a problem', () => {
    pane.showForRun()
    expect(pane.isOpen.value).toBe(false)
    expect(onShown).not.toHaveBeenCalled()
  })
})
