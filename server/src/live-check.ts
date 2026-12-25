// Whether live sockets reach this server from outside. A proxy in front of it
// may not pass them on, or may close them after a while, and only trying tells.
//
//   echo <password> | node --import tsx server/src/live-check.ts <address> <email> [minutes]
//
// Run it with scripts/server/live-check. It signs in as a page does, opens a
// socket and holds it.

import { text } from 'node:stream/consumers'
import { WebSocket } from 'ws'

import { LIVE_PATH } from './live'

/** By when the server has said something, on a socket that works. */
const HEARD_WITHIN_MS = 40_000

/** @returns the cookies of a new session */
async function signIn(origin: string, email: string, password: string): Promise<string> {
  const response = await fetch(`${origin}/api/auth/sign-in/email`, {
    method: 'POST',
    headers: { 'Content-Type': 'application/json', Origin: origin },
    body: JSON.stringify({ email, password }),
  })
  if (!response.ok) {
    throw new Error(`Could not sign in: ${response.status.toString()} ${await response.text()}`)
  }
  return response.headers.getSetCookie().map((cookie) => cookie.split(';')[0]).join('; ')
}

/** Holds a socket for `ms`. Fails with what went wrong, if anything does. */
function hold(origin: string, cookie: string, ms: number): Promise<void> {
  return new Promise((resolve, reject) => {
    const socket = new WebSocket(`${origin.replace(/^http/, 'ws')}${LIVE_PATH}`, {
      origin,
      headers: { cookie },
    })
    const seconds = () => Math.round(performance.now() / 1000).toString()
    let heard = 0
    let silence: NodeJS.Timeout

    const listen = () => {
      clearTimeout(silence)
      silence = setTimeout(() => {
        reject(new Error('The socket is open, but nothing comes through it.'))
      }, HEARD_WITHIN_MS)
    }
    socket.on('open', () => {
      console.log(`Connected. Holding it for ${(ms / 60_000).toString()} minutes...`)
      listen()
      setTimeout(resolve, ms)
    })
    socket.on('ping', () => {
      heard++
      console.log(`  ${seconds()} s: heard from the server ${heard.toString()} times`)
      listen()
    })
    socket.on('unexpected-response', (_, { statusCode = 0 }) => {
      reject(new Error(
        `Answered ${statusCode.toString()} instead of connecting. ` +
          (statusCode === 403
            ? `The server does not know ${origin}: see BETTER_AUTH_URL in .env.`
            : 'Something in front of the server does not pass WebSockets on, ' +
              'or the server is from before it had a live channel.'),
      ))
    })
    socket.on('close', (code, reason) => {
      reject(new Error(
        `Closed after ${seconds()} s, with code ${code.toString()} ${reason.toString()}. ` +
          'Unless the server was stopped, something in front of it did that.',
      ))
    })
    socket.on('error', reject)
  })
}

const [address, email, minutes = '10'] = process.argv.slice(2) as (string | undefined)[]
if (address === undefined || email === undefined) {
  console.error('Usage: live-check <address> <email> [minutes]')
  process.exit(1)
}
if (!/^https?:\/\//.test(address)) {
  console.error(`The address has to start with https:// or http://, unlike ${address}`)
  process.exit(1)
}
if (!(Number(minutes) > 0)) {
  console.error(`The minutes have to be a number above 0, unlike ${minutes}`)
  process.exit(1)
}

try {
  const { origin } = new URL(address)
  const password = (await text(process.stdin)).replace(/\r?\n$/, '')
  await hold(origin, await signIn(origin, email, password), Number(minutes) * 60_000)
  console.log('It stayed open. Live sockets work here.')
  process.exit(0)
} catch (error) {
  console.error(error instanceof Error ? error.message : error)
  process.exit(1)
}
