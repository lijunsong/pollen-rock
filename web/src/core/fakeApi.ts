import type {
  DirectoryBeginningsResult, Build, DocumentPreviewParams, DocumentPreviewResult, Edit, FileReadResult, FileWriteResult, FinishedBuild, GivenValue, ProjectSyncParams,
  Rendering, Role, SyncEvent, TagDetails, TagSummary, Use, UsedValue,
} from '../protocol/messages';
import type { Api } from './api';
import { ApiError } from './errors';
import { ancestors, isPage, isSource, isWithin, movedPath, nameOf, outputOf, parentOf } from './paths';

export const BUILT: FinishedBuild = {
  status: 'done', version: '', commandChar: '◊', targets: [], calls: [], truncated: false, output: null, error: null,
};

/**
 * A server in memory, for tests that control timing or failures. Versions are the text itself.
 * It follows its files at once; a test that changes them by hand calls `changed`.
 */
export class FakeApi implements Api {
  readonly files = new Map<string, string>();
  readonly directories = new Set<string>();
  /** What each file had after each write. */
  readonly writes: string[] = [];
  readonly reads: string[] = [];
  readonly tagsById = new Map<string, TagSummary & { details: TagDetails }>();
  readonly syncs: ProjectSyncParams[] = [];
  /** What becomes of a document at a version. */
  buildOf: (path: string, version: string, target: string | null) => Build = (path, version) =>
    ({ ...BUILT, version, output: { path: outputOf(path) ?? '', version } });
  readonly previews: DocumentPreviewParams[] = [];
  onPreview: (params: DocumentPreviewParams) => Promise<DocumentPreviewResult> = ({ path, edit }) =>
    Promise.resolve({ path, html: edit?.insert ?? '', value: null, error: null });
  rendering: Rendering | null = null;
  problems: Record<string, string> = {};
  startedAt = 1;
  code = '';
  cleaned = 0;
  builds = 0;
  /** Set to hold back changes until the test resolves it. */
  gate: Promise<void> = Promise.resolve();
  /** Set to let the connection fail, before or after the server did what was asked. */
  failure: { readonly at: 'request' | 'answer'; readonly error: Error } | null = null;
  readonly #stamps = new Map<string, number>();
  #listeners: (() => void)[] = [];
  #token = 0;

  /** Tells whoever follows the project. */
  changed(path?: string): void {
    if (path !== undefined) this.#stamps.set(path, ++this.#token);
    for (const listener of this.#listeners.splice(0)) listener();
  }

  async *sync(params: ProjectSyncParams, signal: AbortSignal): AsyncGenerator<SyncEvent> {
    this.syncs.push(params);
    const isLatest = () => this.syncs.at(-1) === params && !signal.aborted;
    signal.addEventListener('abort', () => { this.changed(); });
    this.changed(); // ends the one before
    while (isLatest()) {
      const changed = new Promise<void>((resolve) => { this.#listeners.push(resolve); });
      this.#throwIf('request');
      yield this.#stateFor(params);
      await changed;
    }
  }

  #stateFor({ directories, documents }: ProjectSyncParams): SyncEvent {
    const open = documents.filter(({ path }) => this.files.has(path));
    return {
      token: String(++this.#token),
      complete: true,
      server: { startedAt: this.startedAt, project: 'site', indexing: false, code: this.code, rendering: this.rendering },
      directories: Object.fromEntries(directories.filter((path) => path === '' || this.directories.has(path)).map((path) => [path, this.#list(path)])),
      tags: Object.fromEntries([...this.tagsById].map(([id, { name, path, uses, scopes, version }]) => [id, { name, path, uses, scopes, version }])),
      setups: { '': { commandChar: '◊', polyTargets: ['html'] } },
      files: Object.fromEntries(open.map(({ path }) =>
        [path, { stamp: String(this.#stamps.get(path) ?? 0), version: this.files.get(path) ?? '' }])),
      builds: Object.fromEntries(open.filter(({ path, build }) => build && path.endsWith('.pm')).map(({ path, target }) =>
        [path, this.buildOf(path, this.files.get(path) ?? '', target)])),
      problems: this.problems,
    };
  }

  #list(directory: string): Record<string, Role> {
    const inside = (path: string) => parentOf(path) === directory;
    const files = [...this.files.keys()].filter(inside);
    const outputs = files.map(outputOf);
    return Object.fromEntries([
      ...[...this.directories].filter(inside).map((path) => [nameOf(path), 'directory'] as const),
      ...files.map((path) => [nameOf(path), outputs.includes(path) ? 'output' : isSource(path) ? 'source' : 'file'] as const),
    ]);
  }

  #throwIf(at: 'request' | 'answer'): void {
    if (this.failure?.at === at) throw this.failure.error;
  }

  /** Does something that changes files. */
  async #change<T>(action: () => T): Promise<T> {
    await this.gate;
    this.#throwIf('request');
    const result = action();
    this.changed();
    this.#throwIf('answer');
    return result;
  }

  #exists(path: string): boolean {
    return this.files.has(path) || this.directories.has(path);
  }

  #checkNew(path: string): void {
    if (this.#exists(path)) throw new ApiError('conflict', `${path} already exists`);
    const parent = ancestors(path).at(-1);
    if (parent !== undefined && !this.directories.has(parent)) throw new ApiError('not_found', `no such directory: ${parent}`);
  }

  find(query: string): Promise<readonly string[]> {
    return Promise.resolve([...this.files.keys()].filter((path) => nameOf(path).includes(query)));
  }

  tags(ids: readonly string[]): Promise<Readonly<Record<string, TagDetails>>> {
    return Promise.resolve(Object.fromEntries(ids.flatMap((id) => {
      const tag = this.tagsById.get(id);
      return tag ? [[id, tag.details]] : [];
    })));
  }

  uses(): Promise<readonly Use[]> {
    return Promise.resolve([]);
  }

  given(): Promise<readonly GivenValue[]> {
    return Promise.resolve([]);
  }

  values(id: string, argument: string, typed: string): Promise<readonly UsedValue[]> {
    const given = this.tagsById.get(id)?.details.arguments.find(({ name }) => name === argument);
    return Promise.resolve((given?.values ?? []).filter(({ source }) => source.includes(typed)));
  }

  read(path: string, known: string | null = null): Promise<FileReadResult> {
    if (this.failure) return Promise.reject(this.failure.error);
    this.reads.push(path);
    const content = this.files.get(path);
    if (content === undefined) return Promise.reject(new ApiError('not_found', 'no such file'));
    return Promise.resolve({ content: content === known ? null : content, version: content, buildable: path.endsWith('.pm') });
  }

  write(path: string, baseVersion: string | null, { from, to, insert }: Edit): Promise<FileWriteResult> {
    return this.#change(() => {
      if (baseVersion === null) this.#checkNew(path);
      else if (this.files.get(path) !== baseVersion) throw new ApiError('conflict', 'changed');
      const before = Array.from(baseVersion ?? '');
      const version = [...before.slice(0, from), insert, ...before.slice(to)].join('');
      this.files.set(path, version);
      this.#stamps.set(path, ++this.#token);
      this.writes.push(version);
      return { version };
    });
  }

  beginnings(directory: string): Promise<DirectoryBeginningsResult> {
    const files = [...this.files].filter(([path]) => parentOf(path) === directory && isPage(path)).map(([path, text]) => ({ name: nameOf(path), text }));
    return Promise.resolve({ files, names: files.map(({ name }) => name) });
  }

  createDirectory(path: string): Promise<void> {
    return this.#change(() => {
      this.#checkNew(path);
      this.directories.add(path);
    });
  }

  move(from: string, to: string, deleteOutput: boolean): Promise<void> {
    return this.#change(() => {
      if (!this.#exists(from)) throw new ApiError('not_found', `no such file or directory: ${from}`);
      this.#checkNew(to);
      if (deleteOutput) this.files.delete(outputOf(from) ?? '');
      for (const [path, content] of [...this.files]) {
        if (this.files.delete(path)) this.files.set(movedPath(path, from, to), content);
      }
      for (const path of [...this.directories]) {
        if (isWithin(path, from) && this.directories.delete(path)) this.directories.add(movedPath(path, from, to));
      }
    });
  }

  delete(path: string, deleteOutput: boolean): Promise<void> {
    return this.#change(() => {
      if (!this.#exists(path)) throw new ApiError('not_found', `no such file or directory: ${path}`);
      if (deleteOutput) this.files.delete(outputOf(path) ?? '');
      for (const entries of [this.files, this.directories]) {
        for (const child of [...entries.keys()]) if (isWithin(child, path)) entries.delete(child);
      }
    });
  }

  build(): Promise<void> {
    return this.#change(() => { this.builds++; });
  }

  preview(params: DocumentPreviewParams): Promise<DocumentPreviewResult> {
    this.previews.push(params);
    return this.onPreview(params);
  }

  clean(): Promise<void> {
    return this.#change(() => { this.cleaned++; });
  }

  render(start: boolean): Promise<void> {
    return this.#change(() => {
      this.rendering = start ? { status: 'running', done: 0, total: 2 } : { ...(this.rendering ?? { done: 0, total: 0 }), status: 'stopped' };
    });
  }

  restart(): Promise<void> {
    return this.#change(() => { this.startedAt++; });
  }
}
