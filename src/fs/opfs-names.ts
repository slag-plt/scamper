/*
 * A slash in a file's name says which folder it is in (#570), but the browser's
 * storage does not take one. So all files are in one list there, with the slash
 * written as `%2F`. Real directories would need a walk along the path for each
 * operation, in the worker of `opfs-writer.ts` too.
 *
 * A name that has `%2F` in it already gets one more `25`, as in `%252F`, so that
 * each name comes back as it was. Any other name is stored as it is, so the files
 * from before there were folders keep theirs, except one that had `%2F` in it.
 */

/** @returns the name under which the browser stores the file `name` */
export function toStoredName(name: string): string {
  return name.replace(/\/|%((?:25)*)2F/g, (found, escapes: string) =>
    found === '/' ? '%2F' : `%25${escapes}2F`)
}

/** @returns the name of the file that the browser stores as `stored` */
export function fromStoredName(stored: string): string {
  return stored.replace(/%(25)?((?:25)*)2F/g, (_, escape: string | undefined, escapes: string) =>
    escape === undefined ? '/' : `%${escapes}2F`)
}

/*
 * The projects in the browser (#903). Scratch is the root of the storage. Each other one
 * has a directory in this one, called by its id. The name is for the rescue page of older
 * releases, which shows this directory and offers to delete it.
 */
export const PROJECTS_DIRECTORY = '.scamper-projects-do-not-delete'

/** The file in the directory of a project that says the rest about it, as JSON. */
export const ABOUT_FILE = '.project'

/** What a project is called whose `.project` is missing, as after a crash. */
export const UNNAMED_PROJECT = 'Unnamed project'
