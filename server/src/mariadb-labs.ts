// Labs in the database (#904). server/schema.sql says what each table is for.

import type { ResultSetHeader, RowDataPacket } from 'mysql2'
import type { Pool as SqlPool } from 'mysql2/promise'

import type { Group, Instructor, LabEntry, Member } from '../../src/fs/labs'
import type { ProjectLab } from '../../src/fs/projects'
import { fromSql, retrying, toSql } from './sql'
import type {
  LabStore,
  LinkedLab,
  NewLab,
  Owned,
  ProjectEdit,
  StartedProject,
} from './stores'

/**
 * That someone runs one of `labs`: as its owner or as an assistant, and only while they are
 * an instructor. This alone says who does. Takes their id three times.
 */
export const RUNS_LAB = `(
  EXISTS (SELECT 1 FROM instructors WHERE instructors.user_id = ?)
  AND (labs.owner_id = ? OR EXISTS (
    SELECT 1 FROM lab_staff WHERE lab_staff.lab_id = labs.id AND lab_staff.user_id = ?)))`

/** That one of `projects` can be what the students of a lab start from. Takes its id. */
const IS_STARTER = 'projects.id = ? AND projects.scratch_of IS NULL'

export class MariaDbLabStore implements LabStore {
  constructor(private readonly sql: SqlPool) {}

  async isInstructor(userId: string): Promise<boolean> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT 1 FROM instructors WHERE user_id = ?',
      [userId],
    )
    return rows.length > 0
  }

  list(userId: string): Promise<LabEntry[]> {
    return this.entries(userId)
  }

  async find(userId: string, id: string): Promise<LabEntry | undefined> {
    return (await this.entries(userId, id)).at(0)
  }

  async infoOf(id: string): Promise<Owned | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT owner_id AS ownerId, name FROM labs WHERE id = ?', [id])
    return rows.at(0) as Owned | undefined
  }

  /** @returns the labs that `userId` runs, or only the one with the given `id` */
  private async entries(userId: string, id: string | null = null): Promise<LabEntry[]> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT labs.id, labs.name, user.name AS owner, labs.owner_id = ? AS isOwner,
              has_starter, starter_id, starter.name AS starter, token,
              (SELECT COUNT(*) FROM lab_projects WHERE lab_id = labs.id) AS started,
              (SELECT MAX(edited_at) FROM lab_projects WHERE lab_id = labs.id) AS editedAt
         FROM labs JOIN user ON user.id = labs.owner_id
         LEFT JOIN projects AS starter ON starter.id = starter_id
        WHERE ${RUNS_LAB} AND (? IS NULL OR labs.id = ?)
        ORDER BY labs.created_at DESC, labs.id`,
      [userId, userId, userId, userId, id, id],
    )
    return rows.map((row) => ({
      id: row.id as string,
      name: row.name as string,
      owner: row.owner as string,
      isOwner: row.isOwner === 1,
      starter: starterOf(row),
      link: row.token as string | null,
      groups: Number(row.started),
      editedAt: row.editedAt === null ? null : fromSql(row.editedAt as Date | string),
    }))
  }

  async create({ id, ownerId, name, starterId, token }: NewLab): Promise<boolean> {
    const [result] = await this.sql.query<ResultSetHeader>(
      `INSERT INTO labs (id, owner_id, name, has_starter, starter_id, token, created_at)
       SELECT ?, user_id, ?, ?, ?, ?, ? FROM instructors
        WHERE user_id = ? AND (? IS NULL OR EXISTS (
          SELECT 1 FROM projects WHERE ${IS_STARTER} AND projects.owner_id = user_id))`,
      [id, name, starterId !== null, starterId, token, toSql(new Date()),
        ownerId, starterId, starterId],
    )
    return result.affectedRows > 0
  }

  async rename(id: string, name: string): Promise<void> {
    await this.sql.query('UPDATE labs SET name = ? WHERE id = ?', [name, id])
  }

  async setStarter(id: string, starterId: string | null): Promise<boolean | undefined> {
    const starter = [starterId !== null, starterId]
    const [result] = await this.sql.query<ResultSetHeader>(
      `UPDATE labs SET has_starter = ?, starter_id = ?
        WHERE id = ? AND NOT (has_starter = ? AND starter_id <=> ?) AND (? IS NULL OR EXISTS (
          SELECT 1 FROM projects WHERE ${IS_STARTER} AND projects.owner_id = labs.owner_id))`,
      [...starter, id, ...starter, starterId, starterId],
    )
    if (result.affectedRows > 0) return true
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT 1 FROM labs WHERE id = ? AND has_starter = ? AND starter_id <=> ?',
      [id, ...starter])
    return rows.length > 0 ? false : undefined
  }

  async startingFrom(projectId: string): Promise<Owned[]> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT owner_id AS ownerId, name FROM labs WHERE starter_id = ?', [projectId])
    return rows as Owned[]
  }

  async setLink(id: string, token: string | null): Promise<boolean> {
    const [result] = await this.sql.query<ResultSetHeader>(
      'UPDATE labs SET token = ? WHERE id = ? AND NOT token <=> ?', [token, id, token])
    return result.affectedRows > 0
  }

  async remove(id: string): Promise<void> {
    await retrying(() => this.sql.query('DELETE FROM labs WHERE id = ?', [id]))
  }

  async staffOf(id: string): Promise<Instructor[]> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT user.id, user.name FROM lab_staff JOIN user ON user.id = user_id
        WHERE lab_id = ? ORDER BY joined_at, user.id`,
      [id],
    )
    return rows.map((row) => ({ id: row.id as string, name: row.name as string }))
  }

  async addStaff(id: string, email: string): Promise<boolean> {
    const [result] = await this.sql.query<ResultSetHeader>(
      `INSERT INTO lab_staff (lab_id, user_id, joined_at)
       SELECT labs.id, user.id, ? FROM labs
         -- To the letter, where the column takes é for e.
         JOIN user ON LOWER(user.email) COLLATE utf8mb4_nopad_bin = ?
          AND user.id <> labs.owner_id
         JOIN instructors ON instructors.user_id = user.id
        WHERE labs.id = ?
       ON DUPLICATE KEY UPDATE joined_at = lab_staff.joined_at`,
      [toSql(new Date()), email, id],
    )
    return result.affectedRows > 0
  }

  async removeStaff(id: string, userId: string): Promise<boolean> {
    const [result] = await this.sql.query<ResultSetHeader>(
      'DELETE FROM lab_staff WHERE lab_id = ? AND user_id = ?', [id, userId])
    return result.affectedRows > 0
  }

  async projectsOf(id: string): Promise<string[]> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT project_id FROM lab_projects WHERE lab_id = ?',
      [id],
    )
    return rows.map((row) => row.project_id as string)
  }

  async groupsOf(id: string): Promise<Group[]> {
    const [groups] = await this.sql.query<RowDataPacket[]>(
      `SELECT lab_projects.project_id AS id, user.id AS ownerId, user.name AS owner, user.email,
              started_at, edited_at, edited_place, files.name AS file, doc_id
         FROM lab_projects
         JOIN projects ON projects.id = lab_projects.project_id
         JOIN user ON user.id = projects.owner_id
         -- An id is never used again, so it is that file, or none any more.
         LEFT JOIN files ON files.id = edited_file AND files.project_id = projects.id
         LEFT JOIN documents ON documents.file_id = files.id
        WHERE lab_id = ? ORDER BY user.name, projects.id`,
      [id],
    )
    const [partners] = await this.sql.query<RowDataPacket[]>(
      `SELECT lab_projects.project_id, user.id, user.name, user.email
         FROM lab_projects
         JOIN project_members ON project_members.project_id = lab_projects.project_id
         JOIN user ON user.id = project_members.user_id
        WHERE lab_id = ? AND access = 'edit' ORDER BY joined_at, user.id`,
      [id],
    )
    return groups.map((row) => ({
      id: row.id as string,
      people: [
        memberIn({ id: row.ownerId, name: row.owner, email: row.email }),
        ...partners.filter(({ project_id }) => project_id === row.id).map(memberIn),
      ],
      startedAt: fromSql(row.started_at as Date | string),
      editedAt: row.edited_at === null ? null : fromSql(row.edited_at as Date | string),
      file: row.file as string | null,
      doc: row.doc_id as string | null,
      place: row.file === null ? null : row.edited_place as string | null,
    }))
  }

  async isInLab(projectId: string): Promise<boolean> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      'SELECT 1 FROM lab_projects WHERE project_id = ?',
      [projectId],
    )
    return rows.length > 0
  }

  async mayWatch(userId: string, id: string, projectId: string): Promise<boolean> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT 1 FROM lab_projects JOIN labs ON labs.id = lab_id
        WHERE project_id = ? AND lab_id = ? AND ${RUNS_LAB}`,
      [projectId, id, userId, userId, userId],
    )
    return rows.length > 0
  }

  async noteEdit({ projectId, userId, at, where }: ProjectEdit): Promise<void> {
    const time = toSql(at)
    const [update, values] = where === undefined
      ? ['UPDATE lab_projects SET edited_at = ?', [time]]
      : [
          `UPDATE lab_projects
             LEFT JOIN files ON files.project_id = lab_projects.project_id AND files.name = ?
              SET edited_at = ?, edited_file = files.id, edited_place = ?`,
          [where.file, time, where.place],
        ]
    await retrying(() =>
      this.sql.query(
        `${update}
          WHERE lab_projects.project_id = ? AND (edited_at IS NULL OR edited_at <= ?)
            AND (
              EXISTS (
                SELECT 1 FROM projects WHERE id = lab_projects.project_id AND owner_id = ?)
              OR EXISTS (
                SELECT 1 FROM project_members
                 WHERE project_members.project_id = lab_projects.project_id
                   AND user_id = ? AND access = 'edit'))`,
        [...values, projectId, time, userId, userId],
      ),
    )
  }

  // ---------- for students ----------

  async linked(userId: string, token: string): Promise<LinkedLab | undefined> {
    const [labs] = await this.sql.query<RowDataPacket[]>(
      'SELECT id, owner_id, name, starter_id FROM labs WHERE token = ?',
      [token],
    )
    if (labs.length === 0) return undefined

    const [lab] = labs
    const id = lab.id as string
    const [projects] = await this.sql.query<RowDataPacket[]>(
      `SELECT projects.id, projects.name, started_by <=> ? AS isStarted
         FROM lab_projects JOIN projects ON projects.id = lab_projects.project_id
         LEFT JOIN project_members
           ON project_members.project_id = projects.id AND user_id = ?
        WHERE lab_id = ? AND (owner_id = ? OR access = 'edit')
        ORDER BY joined_at DESC, projects.id`,
      [userId, userId, id, userId],
    )
    const find = (isStarted: number) => {
      const found = projects.find((project) => project.isStarted === isStarted)
      return found && { id: found.id as string, name: found.name as string }
    }
    return {
      id,
      ownerId: lab.owner_id as string,
      starterId: lab.starter_id as string | null,
      invitation: {
        name: lab.name as string,
        instructors: (await this.instructorsOf([id])).get(id) ?? [],
        started: find(1),
        joined: find(0),
      },
    }
  }

  async labsOf(projects: string[]): Promise<Map<string, ProjectLab>> {
    if (projects.length === 0) return new Map()
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT project_id, labs.id, name, token IS NOT NULL AS hasLink
         FROM lab_projects JOIN labs ON labs.id = lab_id WHERE project_id IN (?)`,
      [projects],
    )
    const instructors = await this.instructorsOf(rows.map(({ id }) => id as string))
    return new Map(rows.map((row) => [row.project_id as string, {
      id: row.id as string,
      name: row.name as string,
      instructors: instructors.get(row.id as string) ?? [],
      hasLink: row.hasLink === 1,
    }]))
  }

  /** @returns the names of those who run each of `labs`, its owner first, by its id */
  private async instructorsOf(labs: string[]): Promise<Map<string, string[]>> {
    if (labs.length === 0) return new Map()
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT labs.id, user.name
         FROM labs JOIN instructors JOIN user ON user.id = instructors.user_id
         LEFT JOIN lab_staff ON lab_id = labs.id AND lab_staff.user_id = user.id
        WHERE labs.id IN (?) AND (user.id = owner_id OR lab_id IS NOT NULL)
        ORDER BY user.id = owner_id DESC, joined_at, user.id`,
      [labs],
    )
    const names = new Map(labs.map((id) => [id, [] as string[]]))
    for (const row of rows) names.get(row.id as string)?.push(row.name as string)
    return names
  }

  async takeOut(projectId: string): Promise<boolean> {
    // The lab can be deleted at the same moment, which locks the same rows the other way
    // round.
    await retrying(() =>
      this.sql.query(
        `DELETE lab_projects FROM lab_projects JOIN labs ON labs.id = lab_id
          WHERE project_id = ? AND token IS NULL`,
        [projectId],
      ),
    )
    return !(await this.isInLab(projectId))
  }

  async startedBeside(projectId: string, userId: string): Promise<StartedProject | undefined> {
    const [rows] = await this.sql.query<RowDataPacket[]>(
      `SELECT projects.id, projects.name
         FROM lab_projects AS given
         JOIN lab_projects AS started ON started.lab_id = given.lab_id
         JOIN projects ON projects.id = started.project_id
        WHERE given.project_id = ? AND started.started_by = ?`,
      [projectId, userId],
    )
    const own = rows.at(0)
    return own && { id: own.id as string, name: own.name as string }
  }

  async removeUntouched(projectId: string, userId: string): Promise<boolean> {
    const [result] = await retrying(() =>
      this.sql.query<ResultSetHeader>(
        `DELETE projects FROM projects JOIN lab_projects ON project_id = projects.id
          WHERE projects.id = ? AND owner_id = ? AND edited_at IS NULL
            AND NOT EXISTS (
              SELECT 1 FROM project_members WHERE project_members.project_id = projects.id)
            AND NOT EXISTS (SELECT 1 FROM labs WHERE starter_id = projects.id)
            -- By an instructor, or by an older server, which notes nothing.
            AND NOT EXISTS (
              SELECT 1 FROM files WHERE files.project_id = projects.id
                 AND updated_at > started_at)`,
        [projectId, userId],
      ),
    )
    return result.affectedRows > 0
  }
}

function memberIn({ id, name, email }: Record<string, unknown>): Member {
  return { id: id as string, name: name as string, email: email as string }
}

function starterOf(row: RowDataPacket): LabEntry['starter'] {
  if (row.has_starter !== 1) return null
  return row.starter_id === null
    ? 'gone'
    : { id: row.starter_id as string, name: row.starter as string }
}
