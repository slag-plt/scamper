import { NotSignedInError } from './session'
import { fetchServer } from './unreachable'

/** Asks the server something, as whoever is signed in. */
export async function ask(
  method: string,
  url: string,
  body?: unknown,
  signal?: AbortSignal,
): Promise<Response> {
  const response = await fetchServer(url, {
    method,
    signal,
    credentials: 'include',
    headers: body === undefined ? undefined : { 'Content-Type': 'application/json' },
    body: body === undefined ? undefined : JSON.stringify(body),
  })
  if (response.status === 401) throw new NotSignedInError()
  return response
}

/** @returns `response`, or else throws what the server says about what it refused */
export async function accepted(response: Response): Promise<Response> {
  if (response.ok) return response
  const body = (await response.json().catch(() => ({}))) as { error?: string; taken?: string }
  throw new Error(
    body.taken !== undefined
      ? `There is a file called ${body.taken} already`
      : body.error ?? `The server answered ${response.status}.`)
}
