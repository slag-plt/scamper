import { vi } from 'vitest'

import { AccountProblem, goodName } from '../../server/src/accounts'
import { memoryStores } from '../../server/src/store'
import { answer, BASE_URL, USER } from './file-server'

/** All that is at the other end of a page: what tells it of a server, and that one. */
export class Site {
  readonly stores = memoryStores()
  /** Whether it has a server for files at all. */
  hasServer = true
  /** Whether that lets people sign in, unlike the one for development. */
  hasAccounts = true
  /** Whose session the browser has. */
  user: string | null = USER
  /** What they are called. */
  name = 'Ada'
  /** Whether the browser keeps a session, which is in a cookie. */
  keepsCookies = true
  /** Whether the server has forgotten that session, which it says at each request. */
  hasForgotten = false
  /** Which requests get no answer, by a part of their address. */
  isAway: (url: string) => boolean = () => false
  /** Whether those take for ever, rather than fail. */
  isSilent = false

  /** Has this page's requests answered by a new one. */
  static install(): Site {
    const site = new Site()
    vi.stubGlobal('fetch', site.respond)
    return site
  }

  private readonly respond = (
    input: string | URL | Request,
    init?: RequestInit,
  ): Promise<Response> => {
    const url = input instanceof Request ? input.url : String(input)
    if (this.isAway(url)) {
      return new Promise((_, reject) => {
        const fail = () => { reject(new TypeError('Failed to fetch')) }
        if (this.isSilent) init?.signal?.addEventListener('abort', fail)
        else fail()
      })
    }
    if (url.endsWith('/config.json')) {
      return Promise.resolve(this.hasServer
        ? Response.json({ serverUrl: BASE_URL })
        : new Response('', { status: 404 }))
    }
    if (url.endsWith('/auth/methods')) {
      return Promise.resolve(Response.json({ password: this.hasAccounts }))
    }
    if (url.endsWith('/get-session')) {
      const { user } = this
      return Promise.resolve(Response.json(
        user && {
          session: { id: 's' },
          user: { id: user, name: this.name, email: 'ada@example.edu' },
        }))
    }
    if (url.endsWith('/sign-in/email')) {
      const { password } = JSON.parse(init?.body as string) as { password: string }
      if (password !== PASSWORD) {
        return Promise.resolve(Response.json({ message: 'Wrong password' }, { status: 401 }))
      }
      if (this.keepsCookies) this.user = USER
      return Promise.resolve(Response.json({ user: { id: USER } }))
    }
    if (url.endsWith('/change-password') && !this.hasForgotten) {
      return Promise.resolve(Response.json({ status: true }))
    }
    if (url.endsWith('/update-user') && !this.hasForgotten) {
      const { name } = JSON.parse(init?.body as string) as { name: string }
      try {
        this.name = goodName(name)
      } catch (error) {
        if (!(error instanceof AccountProblem)) throw error
        return Promise.resolve(Response.json({ message: error.message }, { status: 400 }))
      }
      return Promise.resolve(Response.json({ status: true }))
    }
    if (url.endsWith('/sign-out')) {
      this.user = null
      return Promise.resolve(Response.json({ success: true }))
    }
    return this.hasForgotten
      ? Promise.resolve(Response.json({ error: 'Not signed in' }, { status: 401 }))
      : answer(this.stores, url, init)
  }
}

/** The password of {@link USER}. */
export const PASSWORD = 'right'
