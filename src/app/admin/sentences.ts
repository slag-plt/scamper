import type { EventKind, LogEntry, LogPerson } from '../../fs/admin'

// What the log says of each thing that people do (#920). Free of the DOM, so that it tests
// by itself.

/** What one can ask the log for alone. */
export const GROUPS = ['Sharing', 'Labs', 'Accounts', 'Sign-ins', 'Administration'] as const

export type Group = (typeof GROUPS)[number]

/**
 * What each kind belongs to, and what someone did, which comes after who it was. In brackets
 * is what the entry has, where `access` is a `detail` that is "edit" or "view", and `wrong` one
 * that says how many wrong passwords there were. Another kind only needs a line here.
 */
const SENTENCES: Record<EventKind, readonly [Group, string]> = {
  'link-made': ['Sharing', 'made a link to {name}, to {access}'],
  'link-ended': ['Sharing', 'ended the link to {name}, to {access}'],
  'joined': ['Sharing', 'joined {name} of {subject}, to {access}'],
  'left': ['Sharing', 'left {name} of {subject}'],
  'member-removed': ['Sharing', 'removed {subject} from {name}'],
  'project-deleted': ['Sharing', 'deleted {name}, which others could open'],
  'project-passed-on': ['Sharing', 'passed {name} on to {subject}'],

  'lab-made': ['Labs', 'made the lab {name}'],
  'lab-renamed': ['Labs', 'renamed the lab {detail} to {name}'],
  'lab-deleted': ['Labs', 'deleted the lab {name}'],
  'lab-link-renewed': ['Labs', 'made a new link to the lab {name}'],
  'lab-link-ended': ['Labs', 'ended the link to the lab {name}'],
  'lab-starter-changed': ['Labs', 'had the lab {name} start with the files of {detail}'],
  'lab-starter-removed': ['Labs', 'had the lab {name} start without files'],
  'lab-instructor-added': ['Labs', 'added {subject} to those who run the lab {name}'],
  'lab-instructor-removed': ['Labs', 'removed {subject} from those who run the lab {name}'],
  'lab-left': ['Labs', 'stopped running the lab {name} of {subject}'],
  'lab-started': ['Labs', 'started the lab {name} of {subject}'],
  'lab-project-taken-out': ['Labs', 'took {name} out of the lab {detail} of {subject}'],

  'account-made': ['Accounts', 'added the account of {subject}'],
  'account-renamed': ['Accounts', 'renamed {subject} from {detail} to {name}'],
  'changed-address': ['Accounts', 'changed the address of {subject}, which was {detail}'],
  'account-deleted': ['Accounts', 'deleted the account {name}'],
  'own-name-changed': ['Accounts', 'changed their own name from {detail} to {name}'],
  'password-reset': ['Accounts', 'reset the password of {subject}'],
  'own-password-changed': ['Accounts', 'changed their own password'],
  'signed-out': ['Accounts', 'signed out {subject} everywhere'],
  'instructor-made': ['Accounts', 'made {subject} an instructor'],
  'instructor-ended': ['Accounts', 'took the role of an instructor from {subject}'],
  'administrator-made': ['Accounts', 'made {subject} an administrator'],
  'administrator-ended': ['Accounts', 'took the role of an administrator from {subject}'],
  'looked-at-project': ['Accounts', 'looked at {name} of {subject}'],
  'took-files': ['Accounts', 'downloaded all files of {subject}'],

  'signed-in': ['Sign-ins', 'signed in'],
  'sign-in-failed': ['Sign-ins', 'typed {wrong} for {subject}'],

  'database-dumped': ['Administration', 'made a backup of the database'],
  'database-copied': ['Administration', 'took a copy of the database'],
  'notice-set': ['Administration', 'set the notice {detail}'],
  'notice-removed': ['Administration', 'removed the notice {detail}'],
}

/** @returns the kinds that belong to `group` */
export const kindsOf = (group: Group): string[] =>
  Object.entries(SENTENCES).filter(([, [its]]) => its === group).map(([kind]) => kind)

/** A part of a sentence: words, someone, or what something is called. */
export type Piece = string | LogPerson | { called: string }

/** @returns what an entry says, from who did it on */
export function sentenceOf(entry: LogEntry): Piece[] {
  const { actor, kind, subject, name, detail } = entry
  // A server that is newer than this page can have others.
  const [, sentence] = (SENTENCES as Partial<typeof SENTENCES>)[kind] ?? ['', kind]
  // What something is called goes with the account that it is about.
  const called = (its: string | null): Piece => its === null ? '(deleted)' : { called: its }
  const parts: Record<string, Piece> = {
    subject: subject ?? 'someone whose account is deleted',
    name: called(name),
    detail: called(detail),
    access: detail ?? '',
    wrong: detail === '1' ? 'a wrong password' : `${detail ?? 'many'} wrong passwords in a row`,
  }
  const unknown = kind === 'sign-in-failed' ? 'Someone' : 'Someone whose account is deleted'
  const who = actor === 'script' ? 'Someone on the server' : actor ?? unknown
  // Every other part is what was in brackets.
  const pieces = sentence.split(/\{(\w+)\}/).map((part, i) => i % 2 === 0 ? part : parts[part])
  return [who, ' ', ...pieces]
}
