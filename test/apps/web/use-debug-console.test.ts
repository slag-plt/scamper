import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { useDebugConsole } from '../../../src/app/web/composables/use-debug-console'

beforeEach(() => {
  vi.useFakeTimers()
})

afterEach(() => {
  vi.useRealTimers()
})

describe('useDebugConsole', () => {
  test('printing opens it, once', () => {
    const onAutoOpen = vi.fn()
    const console = useDebugConsole(onAutoOpen)
    expect(console.isOpen.value).toBe(false)
    console.print('1')
    console.print('2')
    // Not at once: the program may be probing in the middle of a drawing.
    expect(console.isOpen.value).toBe(false)
    vi.runAllTimers()
    expect(console.isOpen.value).toBe(true)
    expect(onAutoOpen).toHaveBeenCalledOnce()
    expect(console.entries.value.map((e) => e.text)).toEqual(['1', '2'])
  })

  test('once closed it stays closed, still collecting, until another file', () => {
    const onAutoOpen = vi.fn()
    const console = useDebugConsole(onAutoOpen)
    console.print('1')
    console.close()
    console.clear()
    console.print('2')
    vi.runAllTimers()
    expect(console.isOpen.value).toBe(false)
    expect(console.entries.value.map((e) => e.text)).toEqual(['2'])

    console.forget()
    expect(console.entries.value).toEqual([])
    console.print('3')
    vi.runAllTimers()
    expect(console.isOpen.value).toBe(true)
  })

  test('clearing it takes away what has not been drawn yet', () => {
    const console = useDebugConsole(vi.fn())
    console.print('1')
    console.clear()
    vi.runAllTimers()
    expect(console.entries.value).toEqual([])
    expect(console.isOpen.value).toBe(false)
  })

  test('it keeps the last 1,000 entries, however they arrive', () => {
    const console = useDebugConsole(vi.fn())
    for (let i = 0; i < 5000; i++) console.print(String(i))
    vi.runAllTimers()
    console.print('last')
    vi.runAllTimers()
    const texts = console.entries.value.map((e) => e.text)
    expect(texts).toHaveLength(1000)
    expect(texts[0]).toBe('4001')
    expect(texts.at(-1)).toBe('last')
  })
})
