import { afterEach, beforeEach, expect, test, vi } from 'vitest'

import { FileSession } from '../../src/app/web/file-session'
import { LiveFiles } from '../../src/app/web/live-files'
import { serverBackend } from '../../src/fs'
import { editTo } from '../../src/live/text'
import { required } from '../dom'
import { SCRATCH_PROJECT } from '../stubs/file-server'
import { LiveServer } from '../stubs/live-server'

// Regression for issue #884: a file left open on one computer was saved over the
// newer version from another. Autosave wrote it every few seconds whether or not
// it had changed, and the server took whatever it was sent.

let server: LiveServer
let computers: Computer[]

/** A computer with `lab.scm` open. */
class Computer {
  private readonly backend = serverBackend(server.url, SCRATCH_PROJECT)
  private readonly live = new LiveFiles(server.url, this.backend)
  readonly session = new FileSession(this.backend, { liveFiles: this.live })

  static async open(): Promise<Computer> {
    const computer = new Computer()
    await computer.session.switchTo('lab.scm', () => undefined)
    computers.push(computer)
    return computer
  }

  get file() {
    return required(this.session.getOpenFile(), 'an open file')
  }

  type(text: string) {
    editTo(this.file.text, text)
  }

  async sees(text: string) {
    await vi.waitFor(() => { expect(this.file.text.toString()).toBe(text) }, { timeout: 5000 })
  }

  close() {
    this.session.discardOpenFile()
    this.live.close()
  }
}

beforeEach(async () => {
  computers = []
  server = await LiveServer.start()
  await server.put('lab.scm', 'start\n')
})

afterEach(async () => {
  for (const computer of computers) computer.close()
  await server.stop()
  vi.unstubAllGlobals()
})

test('a computer that nobody types on leaves newer work alone', async () => {
  const [lab, home] = [await Computer.open(), await Computer.open()]
  home.type('start\nand an evening of work\n')
  await home.file.settled()

  await lab.session.finishOpenFile()
  await lab.sees('start\nand an evening of work\n')
  expect(await server.files()).toEqual({ 'lab.scm': 'start\nand an evening of work\n' })
})

test('when both computers changed the file, it has what both of them typed', async () => {
  const [lab, home] = [await Computer.open(), await Computer.open()]
  home.type('start\nfrom home\n')
  lab.type('from the lab\nstart\n')
  const both = 'from the lab\nstart\nfrom home\n'
  await Promise.all([lab.sees(both), home.sees(both)])
  await lab.file.settled()
  expect(await server.files()).toEqual({ 'lab.scm': both })
})

test('coming back online does not overwrite newer work', async () => {
  const lab = await Computer.open()
  await server.stop()
  lab.type('written offline\nstart\n')
  expect(await lab.file.settled()).toBe(false)
  await server.start()

  const home = await Computer.open()
  home.type(`${home.file.text.toString()}from home\n`)
  const both = 'written offline\nstart\nfrom home\n'
  await Promise.all([lab.sees(both), home.sees(both)])
  await home.file.settled()
  expect(await server.files()).toEqual({ 'lab.scm': both })
}, 15_000)
