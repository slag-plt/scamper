// Gives accounts of the test server their projects to begin with, each a copy of its own.
//
//   node test-content.mjs <email>...
//
// scripts/server/test-server runs this in a container (see docker-compose.test.yml). It goes
// through the API, like a page does, so what it makes is what a student would have made.

import { readdir, readFile } from 'node:fs/promises'
import { join } from 'node:path'

const SAMPLES = join(import.meta.dirname, 'samples')
const SERVER = 'http://web'

/** @typedef {{ name: string, files: { name: string, data: Buffer }[] }} Project */

/**
 * @param {string} name what the project is called
 * @param {string} dir the folder that has its files
 * @param {boolean} recursive whether the folders in it belong to it too
 * @returns {Promise<Project>}
 */
async function projectOf(name, dir, recursive) {
  const names = (await readdir(dir, { recursive })).filter((file) => /\.(scm|txt)$/.test(file))
  return {
    name,
    files: await Promise.all(
      names.sort().map(async (file) => ({ name: file, data: await readFile(join(dir, file)) }))),
  }
}

/**
 * @param {string} email of an account whose password is what comes before the @
 * @returns what asks the server for something as that person, and returns its answer
 */
async function signIn(email) {
  let cookie = ''
  /**
   * @param {string} method
   * @param {string} path
   * @param {object | Buffer} body JSON, unless it is the contents of a file
   */
  const ask = async (method, path, body) => {
    const isFile = Buffer.isBuffer(body)
    const response = await fetch(`${SERVER}/api${path}`, {
      method,
      headers: {
        cookie,
        origin: process.env.ORIGIN ?? '',
        'content-type': isFile ? 'application/octet-stream' : 'application/json',
        'scamper-client': 'test-server',
      },
      body: isFile ? new Uint8Array(body) : JSON.stringify(body),
    })
    if (!response.ok) {
      throw new Error(`${email}: ${method} ${path}: ${response.status} ${await response.text()}`)
    }
    return response
  }
  const { headers } = await ask('POST', '/auth/sign-in/email', { email, password: email.split('@')[0] })
  cookie = headers.getSetCookie().map((each) => each.split(';')[0]).join('; ')
  return ask
}

const projects = await Promise.all([
  projectOf('Showcase', SAMPLES, false),
  projectOf('Word Count', join(SAMPLES, 'projects', 'Word Count'), true),
  projectOf('Homework', join(SAMPLES, 'projects', 'Homework'), true),
])

await Promise.all(process.argv.slice(2).map(async (email) => {
  const ask = await signIn(email)
  // One after the other, so that they are in the same order for everyone.
  for (const { name, files } of projects) {
    const { id } = /** @type {{ id: string }} */ (
      await (await ask('POST', '/v1/projects', { name })).json())
    for (const file of files) {
      await ask('PUT', `/v1/projects/${id}/fs/files/${encodeURIComponent(file.name)}`, file.data)
    }
  }
}))
