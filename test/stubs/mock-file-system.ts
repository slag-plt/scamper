import { FileChangedError, refuseBinary } from '../../src/fs/fs'
import { MemoryFileSystem } from '../../src/fs/memory'

export class MockFileSystem extends MemoryFileSystem {
  private readonly directories = new Set<string>()

  static create(): Promise<MockFileSystem> {
    return Promise.resolve(new MockFileSystem())
  }

  /**
   * Adds a directory to the listing. Nothing in the IDE creates one, but both
   * the file drawer and the zip export have to leave them alone.
   */
  addDirectory(name: string): void {
    this.directories.add(name)
  }

  override getFileList() {
    const directories = [...this.directories]
      .map((name) => ({ name, preview: null, isDirectory: true }))
    return Promise.resolve([...this.entries(), ...directories])
  }

  /** Checks `expected` as the server does, for tests of what happens then. */
  override async saveFile(filename: string, contents: string, expected?: string) {
    refuseBinary(filename)
    if (
      expected !== undefined &&
      (await this.fileExists(filename)) &&
      (await this.loadFile(filename)) !== expected
    ) {
      throw new FileChangedError()
    }
    await super.saveFile(filename, contents)
  }
}
