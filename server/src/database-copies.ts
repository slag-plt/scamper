// Copies of the whole database, which administrators download (#920). They are the same as
// what scripts/server/server-dump writes, so that server-restore takes them.

import { spawn } from 'node:child_process'
import { once } from 'node:events'
import { readFileSync } from 'node:fs'
import type { Readable } from 'node:stream'
import { createGzip } from 'node:zlib'

/** How mariadb-dump writes one. server-dump goes by the same file. */
const OPTIONS = readFileSync(new URL('../dump-options.txt', import.meta.url), 'utf-8')
  .split('\n').filter((line) => line.startsWith('--'))

export class DatabaseCopies {
  private isMaking = false

  /**
   * @param url of the database, as in `env.ts`
   * @param stalledMs how long nothing of a copy may move. Others wait for it, whose reader
   *        can have gone to sleep, and a database that is gone does not always say so.
   */
  constructor(private readonly url: string, private readonly stalledMs = 60 * 1000) {}

  /**
   * Begins to make a copy.
   * @returns it, compressed, or undefined while another one is being made. It ends only if
   *          all of it is there, and fails otherwise. Whoever does not want the rest of it
   *          has to destroy it.
   * @throws if there cannot be one
   */
  async begin(): Promise<Readable | undefined> {
    if (this.isMaking) return undefined

    const copy = createGzip()
    copy.on('error', ({ message }) => {
      console.error(`A copy of the database broke off: ${message}`)
    })
    const { hostname, port, username, password, pathname, searchParams } = new URL(this.url)
    // Like the server's own connections (#1010). It has to be able to check the certificate:
    // without that, it would go on unencrypted if the database has no TLS.
    const isEncrypted = !['false', null].includes(searchParams.get('ssl'))
    const dump = spawn(
      'mariadb-dump',
      [
        `--host=${hostname}`, `--port=${port || '3306'}`, `--user=${decodeURIComponent(username)}`,
        isEncrypted ? '--ssl' : '--skip-ssl',
        ...OPTIONS, '--databases', decodeURIComponent(pathname.slice(1)),
      ],
      {
        // Not an argument, which everyone on the machine could see.
        env: { PATH: process.env.PATH, MYSQL_PWD: decodeURIComponent(password) },
        stdio: ['ignore', 'pipe', 'inherit'],
      },
    )
    dump.on('error', (error) => { copy.destroy(error) })
    // It has no output if the server has too many files open.
    dump.stdout.pipe(copy, { end: false })
    // Only now, since all of that can throw.
    this.isMaking = true

    const stalled = setTimeout(
      () => { copy.destroy(new Error('nothing of it moved for too long')) }, this.stalledMs)
    dump.stdout.on('data', () => { stalled.refresh() })
    // Only this tells whether what it wrote is all of it.
    dump.on('close', (code) => {
      if (code === 0) copy.end()
      else copy.destroy(new Error(`mariadb-dump ended with ${code ?? 'a signal'}`))
    })
    copy.on('close', () => {
      this.isMaking = false
      dump.kill()
    })

    // Until there is some of it, since it can still be said by then if there is none.
    await Promise.race([once(dump.stdout, 'data'), once(copy, 'close')])
    return copy
  }
}
