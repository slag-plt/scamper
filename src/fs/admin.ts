// What administrators see (#920). Only types, which is all that the server may import from
// here.

import type { Member, ProjectEntry } from './projects'

/** How the server is doing. */
export interface Overview {
  /** The version of Scamper that it runs, and since when. */
  version: string
  startedAt: string
  accounts: number
  files: number
  /** How many versions the save histories have, also of deleted files. */
  versions: number
  /** How many people have a file open now. */
  people: number
  /** Null for a server that has none, and keeps everything in memory. */
  database: {
    /** In bytes. */
    size: number
    /** When `server-dump` last made a backup, or null if the log has none. */
    backupAt: string | null
  } | null
}

/** Whom an account is for. */
export interface Person {
  name: string
  /** The address that they sign in with. */
  email: string
}

/** An account, in the list of all of them. */
export interface AccountEntry extends Person {
  id: string
  isInstructor: boolean
  isAdministrator: boolean
  createdAt: string
  /** When they were last here, to about a day, or null if there is no trace of that. */
  activeAt: string | null
  /** Whether that is because they never signed in, and not because it was too long ago. */
  isUnused: boolean
  /** How many files are in the projects that they own. */
  files: number
}

/**
 * An account with all that there is to know about it. Not the password, of which only a
 * hash is stored.
 */
export interface AccountDetail extends AccountEntry {
  /** When it was last changed, such as its name. */
  updatedAt: string
  /** In how many browsers they are signed in. */
  sessions: number
  projects: number
  /** How large those files are together, in bytes. */
  size: number
  /** How many files have a history, also deleted ones, and how many versions they have. */
  histories: number
  snapshots: number
}

/** A project of an account, as its owner has it in their list. */
export interface AccountProject extends ProjectEntry {
  /** Everyone else who has it, and what they may do. */
  members: Member[]
  /** How many files its owner sees in it. */
  files: number
}

/** What goes with some accounts if they are deleted, and what stays. */
export interface Deletion {
  projects: number
  files: number
  labs: number
  /** The names of the others who run those labs, for whom they are gone too. */
  labStaff: string[]
  /** The projects that others may edit too, and the name of whose each is then. */
  staying: { name: string; heir: string }[]
}

/**
 * What the log notes (#920). Another kind also needs its sentence in
 * src/app/admin/sentences.ts, and a place in `NAMES_PEOPLE` in server/src/event-log.ts if its
 * entries have what someone is or was called.
 */
export type EventKind =
  | 'link-made' | 'link-ended' | 'joined' | 'left' | 'member-removed' | 'project-deleted'
  | 'project-passed-on'
  | 'lab-made' | 'lab-renamed' | 'lab-deleted' | 'lab-link-renewed' | 'lab-link-ended'
  | 'lab-starter-changed' | 'lab-starter-removed' | 'lab-instructor-added'
  | 'lab-instructor-removed' | 'lab-left' | 'lab-started' | 'lab-project-taken-out'
  | 'account-made' | 'account-renamed' | 'changed-address' | 'account-deleted'
  | 'own-name-changed' | 'password-reset' | 'own-password-changed' | 'signed-out'
  | 'instructor-made' | 'instructor-ended' | 'administrator-made' | 'administrator-ended'
  | 'looked-at-project' | 'took-files'
  | 'signed-in' | 'sign-in-failed'
  | 'database-dumped' | 'database-copied'
  | 'notice-set' | 'notice-removed'

/** Someone in the log, as they are called now. */
export interface LogPerson extends Person {
  id: string
}

export interface LogEntry {
  id: number
  at: string
  kind: EventKind
  /** Who did it, or null if their account is deleted, or if nobody can tell. */
  actor: LogPerson | 'script' | null
  /**
   * Whom it is about. An entry of some kinds has always one, and of others never, so null for
   * one of the first is someone whose account is deleted.
   */
  subject: LogPerson | null
  /** What the project, the lab or the person is called since then, or an address that is gone. */
  name: string | null
  /** What else there is to say, such as what that was called before. */
  detail: string | null
}

/** Which entries to show. Whatever is left out makes no difference. */
export interface LogQuery {
  kinds?: string[]
  /** The id of someone who did it, or whom it is about. */
  person?: string
  /** The time of the oldest. */
  since?: string
  /** One that they all have to be older than. */
  before?: Pick<LogEntry, 'at' | 'id'>
}

/** Some of the entries that one asked for, the newest first. */
export interface LogPart {
  entries: LogEntry[]
  /** Whether there are older ones. */
  hasMore: boolean
}
