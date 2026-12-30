// @vitest-environment node

import { afterEach, describe, expect, test, vi } from 'vitest'

import { extraTrustedOrigins } from '../../server/src/env'

afterEach(() => { vi.unstubAllEnvs() })

function originsWith(base: string, more: string): string[] {
  vi.stubEnv('BETTER_AUTH_URL', base)
  vi.stubEnv('SCAMPER_TRUSTED_ORIGINS', more)
  return extraTrustedOrigins()
}

const HTTPS = 'https://scamper.example.edu'
const HTTP = 'http://localhost:8080'

// The session cookie is made for `BETTER_AUTH_URL`, and sent at all of them (#1008).
describe('the further addresses of a server', () => {
  test.each([
    [HTTPS, '', []],
    [HTTPS, 'https://a.example.edu, HTTPS://b.example.edu,',
      ['https://a.example.edu', 'HTTPS://b.example.edu']],
    [HTTP, 'http://localhost:5173,http://192.0.2.1:8080',
      ['http://localhost:5173', 'http://192.0.2.1:8080']],
    // Where browsers take the cookie also without HTTPS.
    [HTTPS, 'http://localhost:5173,http://127.0.0.1,http://[::1]:5173',
      ['http://localhost:5173', 'http://127.0.0.1', 'http://[::1]:5173']],
  ])('beside %s can be "%s"', (base, more, expected) => {
    expect(originsWith(base, more)).toEqual(expected)
  })

  test.each([
    [HTTP, HTTPS],
    [HTTP, `http://localhost:5173, ${HTTPS}`],
    [HTTPS, 'http://scamper.example.edu'],
    [HTTPS, 'http://localhost.example.edu'],
    [HTTPS, 'http://192.0.2.1'],
  ])('beside %s cannot be "%s"', (base, more) => {
    expect(() => originsWith(base, more)).toThrow('Both have to be https://, or both http://.')
  })
})
