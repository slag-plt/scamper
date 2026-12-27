import { flushPromises, mount } from '@vue/test-utils'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import { ref } from 'vue'
import * as Y from 'yjs'

import { usePreviewedFile, type PreviewedFile } from '../../../src/app/shared/use-previewed-file'
import { ServerUnreachableError } from '../../../src/fs/unreachable'
import { textIn } from '../../../src/live/text'

// Which file is shown to someone who looks at a project (#904, #920), without a page. The
// server is slow here, or loses a request.

const listOf = (...names: string[]) =>
  names.map((name) => ({ name, preview: null, isDirectory: false }))

const files = {
  getFileList: vi.fn(() => Promise.resolve(listOf('a.scm', 'b.scm', 'cat.png'))),
  loadFile: vi.fn((name: string): Promise<string> => Promise.resolve(`in ${name}`)),
}
const follow = vi.fn<(name: string) => Promise<PreviewedFile | undefined>>()
const onFailure = vi.fn()
let isLive: boolean
let preview: ReturnType<typeof usePreviewedFile>
let unmount: () => void

/** @returns a file that others edit, as the server would have it */
function liveFile(name: string) {
  const text = textIn(new Y.Doc())
  text.insert(0, `live in ${name}`)
  return {
    name: ref(name), text, people: ref([]), awareness: null, isOver: ref(false), close: vi.fn(),
  } satisfies PreviewedFile
}

beforeEach(() => {
  vi.clearAllMocks()
  isLive = false
  const page = mount({
    setup() {
      preview = usePreviewedFile({
        files: () => files, ifNotText: 'It is a picture.', isLive: () => isLive, follow, onFailure,
      })
      return () => null
    },
  })
  unmount = () => { page.unmount() }
})

afterEach(() => { unmount() })

/** @returns the text of the file that is shown, or why there is none */
const shown = () => preview.file.value?.text.toJSON() ?? preview.note.value
const shows = (text: string) => vi.waitFor(() => { expect(shown()).toBe(text) })

// Nor does what comes late change anything.
test.each([['getFileList', listOf('old.scm')], ['loadFile', 'late']] as const)(
  'the next file does not wait for one that the server is slow with (%s)',
  async (question, answer) => {
    await preview.look()
    expect(shown()).toBe('in a.scm')
    let answerNow = () => { /* nobody has asked */ }
    vi.spyOn(files, question).mockImplementationOnce(() => new Promise((resolve) => {
      answerNow = () => { resolve(answer) }
    }))
    preview.choose('b.scm')
    await vi.waitFor(() => { expect(files[question]).toHaveBeenCalledTimes(2) })
    preview.choose('a.scm')
    await shows('in a.scm')
    answerNow()
    await flushPromises()
    expect([shown(), preview.chosen.value]).toEqual(['in a.scm', 'a.scm'])
    expect(preview.names.value).toEqual(['a.scm', 'b.scm', 'cat.png'])
    expect(onFailure).not.toHaveBeenCalled()
  },
)

test('a file that is late does not take the place of the next, and is let go of', async () => {
  isLive = true
  const [a, b] = ['a.scm', 'b.scm'].map(liveFile)
  let openNow = () => { /* nobody has asked */ }
  follow.mockImplementation((name) => name === 'b.scm'
    ? Promise.resolve(b)
    : new Promise((resolve) => { openNow = () => { resolve(a) } }))
  const looking = preview.look()
  await vi.waitFor(() => { expect(follow).toHaveBeenCalledWith('a.scm', expect.anything()) })
  preview.choose('b.scm')
  await looking
  await shows('live in b.scm')
  expect(a.close).not.toHaveBeenCalled()
  openNow()
  await vi.waitFor(() => { expect(a.close).toHaveBeenCalledOnce() })
  expect(shown()).toBe('live in b.scm')
  expect(b.close).not.toHaveBeenCalled()
})

test('a file that could not be shown can be chosen again', async () => {
  const lost = new ServerUnreachableError()
  files.loadFile.mockRejectedValueOnce(lost)
  await expect(preview.look()).rejects.toBe(lost)
  expect(shown()).toBe('This cannot be shown at the moment.')
  preview.choose('a.scm')
  await shows('in a.scm')
  expect(onFailure).not.toHaveBeenCalled()

  files.loadFile.mockRejectedValueOnce(lost)
  preview.choose('b.scm')
  await vi.waitFor(() => { expect(onFailure).toHaveBeenCalledOnce() })
  expect(shown()).toBe('This cannot be shown at the moment.')
  // One that is shown is not asked for again.
  preview.choose('b.scm')
  await shows('in b.scm')
  files.loadFile.mockClear()
  preview.choose('b.scm')
  await Promise.resolve()
  expect(shown()).toBe('in b.scm')
  expect(files.loadFile).not.toHaveBeenCalled()
})
