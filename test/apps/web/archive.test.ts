import { describe, expect, test, vi } from 'vitest'
import JSZip from 'jszip'
import {
  archiveFilename,
  buildArchive,
  buildArchiveOf,
  folderFor,
} from '../../../src/app/web/archive'
import { MockFileSystem } from '../../stubs/mock-file-system'

/** @returns the archive's entries as a name -> contents map. */
async function unzip(blob: Blob): Promise<Record<string, string>> {
  const zip = await JSZip.loadAsync(await blob.arrayBuffer())
  const contents: Record<string, string> = {}
  await Promise.all(
    Object.values(zip.files).map(async (entry) => {
      contents[entry.name] = await entry.async('string')
    }),
  )
  return contents
}

describe('buildArchive', () => {
  test('archives every user file with its contents', async () => {
    const fs = new MockFileSystem()
    await fs.saveFile('hello.scm', '(display "hello")')
    await fs.saveFile('shapes.scm', '(solid-square 100 "red")')

    expect(await unzip(await buildArchive(fs))).toEqual({
      'hello.scm': '(display "hello")',
      'shapes.scm': '(solid-square 100 "red")',
    })
  })

  test('leaves out internal dotfiles and directories', async () => {
    const fs = new MockFileSystem()
    await fs.saveFile('hello.scm', '(display "hello")')
    await fs.saveFile('.scamper.config', '{}')
    await fs.saveFile('.hello.scm.history', '{"version":1}')
    fs.addDirectory('assets')

    expect(Object.keys(await unzip(await buildArchive(fs)))).toEqual(['hello.scm'])
  })

  test('produces an empty archive when there are no user files', async () => {
    expect(await unzip(await buildArchive(new MockFileSystem()))).toEqual({})
  })

  test('preserves unicode contents through the round trip', async () => {
    const fs = new MockFileSystem()
    await fs.saveFile('notes.scm', '; λ is a lambda — really\n')

    expect((await unzip(await buildArchive(fs)))['notes.scm']).toBe(
      '; λ is a lambda — really\n',
    )
  })

  test('archives a binary file byte for byte', async () => {
    // Reading an image as text would put a broken copy in the archive, which
    // is what a student would find when they unzipped it (#385).
    const png = new Uint8Array([0x89, 0x50, 0x4e, 0x47, 0x00, 0xff, 0xfe])
    const fs = new MockFileSystem()
    await fs.saveFile('hw.scm', '(display 1)')
    await fs.saveBytes('cat.png', png)

    const zip = await JSZip.loadAsync(await (await buildArchive(fs)).arrayBuffer())
    expect(await zip.files['cat.png'].async('uint8array')).toEqual(png)
    expect(await zip.files['hw.scm'].async('string')).toBe('(display 1)')
  })

  test('keeps a text as it is that is not in UTF-8', async () => {
    const latin1 = new Uint8Array([0x5a, 0x6f, 0xeb])
    const fs = new MockFileSystem()
    await fs.saveBytes('names.csv', latin1)
    const zip = await JSZip.loadAsync(await (await buildArchive(fs)).arrayBuffer())
    expect(await zip.files['names.csv'].async('uint8array')).toEqual(latin1)
  })

  // Which Scamper lets nobody type, but the server takes it.
  test('has no name that leads out of the folder where it is unpacked', async () => {
    const fs = new MockFileSystem()
    const given = ['../../a.sh', '--/--/a.sh', 'b/../../c.sh', 'd\\..\\d.sh', 'e..f/g..scm']
    for (const name of given) await fs.saveFile(name, '1')
    const zip = await buildArchiveOf([{ name: 'Lab', files: fs }], () => undefined)
    // JSZip itself takes them out as it reads one, and keeps what was there.
    const { files } = await JSZip.loadAsync(await zip.arrayBuffer())
    const names = Object.values(files).map((file) => file.unsafeOriginalName ?? file.name)
    expect(names.filter((name) => !name.endsWith('/'))).toEqual(
      ['Lab/--/--/a.sh', 'Lab/---/--/a.sh', 'Lab/b/--/--/c.sh', 'Lab/d\\--\\d.sh',
        'Lab/e..f/g..scm'])
    expect(names.join()).not.toMatch(/\.\.[\\/]/)
  })

  test('names the unreadable file when a read fails', async () => {
    const fs = new MockFileSystem()
    await fs.saveFile('gone.scm', '(display 1)')
    // The file is listed, but is gone by the time it is read.
    vi.spyOn(fs, 'loadBytes').mockRejectedValue(new Error('NotFoundError'))

    await expect(buildArchive(fs)).rejects.toThrow(/gone\.scm/)
  })
})

// Of all projects of an account (#920).
test('buildArchiveOf has a folder for each project, also for those of the same name', async () => {
  const [first, second, empty] = [1, 2, 3].map(() => new MockFileSystem())
  await first.saveFile('main.scm', 'one')
  await first.saveFile('sub/cat.csv', 'a,b')
  await first.saveFile('old/.folder', '')
  await first.saveFile('.main.scm.history', '{}')
  await second.saveFile('main.scm', 'two')
  const onFile = vi.fn()
  const projects = [first, second, empty].map((files, i) =>
    ({ name: ['Lab 3', 'lab 3', 'Empty'][i], files }))
  expect(await unzip(await buildArchiveOf(projects, onFile))).toEqual({
    'Lab 3/': '',
    'Lab 3/main.scm': 'one',
    'Lab 3/sub/': '',
    'Lab 3/sub/cat.csv': 'a,b',
    'Lab 3/old/': '',
    'lab 3 (2)/': '',
    'lab 3 (2)/main.scm': 'two',
    'Empty/': '',
  })
  expect(onFile).toHaveBeenCalledTimes(3)

  vi.spyOn(second, 'loadBytes').mockRejectedValue(new Error('NotFoundError'))
  await expect(buildArchiveOf(projects, onFile)).rejects.toThrow('main.scm')
})

test('folderFor has names that every system takes, and takes for different ones', () => {
  const taken = new Set<string>()
  const folders = [
    'Übung', 'übung', 'U\u0308bung', 'a/b', 'a:b', '..', '.hidden', 'Lab 3.', 'Lab 3 ', ' ',
    'CON', 'con.scm', 'Console', 'COM1', 'x'.repeat(100), '𝄞'.repeat(100),
  ].map((name) => folderFor(name, taken))
  expect(folders).toEqual([
    'Übung', 'übung (2)', 'U\u0308bung (3)', 'a-b', 'a-b (2)', '-', '-hidden', 'Lab 3-',
    'Lab 3- (2)', '- (2)', 'CON-', 'con-.scm', 'Console', 'COM1-', 'x'.repeat(60),
    '𝄞'.repeat(60),
  ])
})

describe('archiveFilename', () => {
  test('stamps the archive with the local date, zero-padded', () => {
    // Late enough in the day that a UTC-based stamp would name the next one.
    expect(archiveFilename(undefined, new Date(2026, 0, 5, 23, 30))).toBe(
      'scamper-files-2026-01-05.zip',
    )
  })

  test('has the name of its project, as far as a file can', () => {
    const now = new Date(2026, 0, 5)
    expect(archiveFilename('Übung 3', now)).toBe('scamper-Übung 3-2026-01-05.zip')
    expect(archiveFilename('a/b\\c: "d"?\n', now)).toBe('scamper-a-b-c- -d----2026-01-05.zip')
  })
})
