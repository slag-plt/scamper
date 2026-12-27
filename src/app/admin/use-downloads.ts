import { ref, type Ref } from 'vue'

import type { AccountEntry } from '../../fs/admin'
import type { ServerAdmin } from '../../fs/server-admin'
import { download } from '../shared/download'
import type { useChanges } from '../shared/use-changes'
import { archiveFilename, buildArchiveOf } from '../web/archive'
import { counted } from './run'

export type Downloads = ReturnType<typeof useDownloads>

/**
 * Takes files of others from the server (#920), which has that in its log. It can take long,
 * so nothing else on the page waits for it.
 * @param admin the server, once somebody is signed in
 */
export function useDownloads(
  admin: Readonly<Ref<ServerAdmin | null>>,
  { announce }: ReturnType<typeof useChanges>,
) {
  /** How far a zip is, as in "12 of 300 files", or empty while there is none. */
  const progress = ref('')

  const server = () => {
    if (admin.value === null) throw new Error('Nobody is signed in.')
    return admin.value
  }

  /** Takes the file `name` from a project of someone. */
  const takeFile = (id: string, project: string, name: string) =>
    announce(`Downloading ${name}`, async () => {
      const bytes = await server().filesOf(id, project).loadBytes(name)
      // Of no other type, so that no browser shows it instead.
      download(name, new Blob([bytes], { type: 'application/octet-stream' }))
    }, `Downloaded ${name}.`)

  /**
   * Takes all files of someone, with a folder for each of their projects. This page makes
   * the zip, as the IDE does with one project: the server, on which everybody types, only
   * answers one file after the other.
   */
  async function takeAll({ id, name }: AccountEntry) {
    if (progress.value !== '') return
    progress.value = 'Starting…'
    await announce(`Making a zip of the files of ${name}`, async () => {
      const projects = await server().takeAll(id)
      const all = counted(projects.reduce((sum, { files }) => sum + files, 0), 'file')
      let done = 0
      const archive = await buildArchiveOf(
        projects.map((project) => (
          { name: project.name, files: server().filesOf(id, project.id) })),
        () => { progress.value = `${(++done).toString()} of ${all}` },
      )
      download(archiveFilename(name), archive)
    }, `Downloaded the files of ${name}.`)
    progress.value = ''
  }

  return { progress, takeFile, takeAll }
}
