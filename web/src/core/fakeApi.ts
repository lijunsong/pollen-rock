import type {
  BuildEvent, DocumentPreviewParams, DocumentPreviewResult, Entry, FileReadResult, FileWriteResult, ProjectListResult,
  ProjectSourcesResult, RenderEvent, ServerStatusResult, WatchEvent,
} from '../protocol/messages';
import type { Api } from './api';
import { ApiError } from './errors';
import { ancestors, isWithin, mayHaveTags, movedPath, nameOf, outputOf, parentOf } from './paths';

/** A server in memory, for tests that control timing or failures. Versions are the text itself. */
export class FakeApi implements Api {
  readonly files = new Map<string, string>();
  readonly directories = new Set<string>();
  readonly writes: string[] = [];
  readonly builds: { path: string; target: string | null; signal: AbortSignal }[] = [];
  events: (version: string) => AsyncIterable<BuildEvent> = async function* (version) {
    await Promise.resolve();
    yield { seq: 1, type: 'started', version };
    yield { seq: 2, type: 'preview', output: 'a.html' };
    yield { seq: 3, type: 'done' };
  };
  /** What `watch` reports. */
  changes: () => AsyncIterable<WatchEvent> = async function* () {
    yield { seq: 1, type: 'ready' };
    await new Promise(() => {});
  };
  readonly previews: DocumentPreviewParams[] = [];
  onPreview: (params: DocumentPreviewParams) => Promise<DocumentPreviewResult> = ({ text }) =>
    Promise.resolve({ html: text, value: null, error: null });
  rendered: () => AsyncIterable<RenderEvent> = async function* () {
    await Promise.resolve();
    yield { seq: 1, type: 'total', pages: 0 };
    yield { seq: 2, type: 'done' };
  };
  startedAt = 1;
  cleaned = 0;
  /** Set to hold back changes until the test resolves it. */
  gate: Promise<void> = Promise.resolve();

  #exists(path: string): boolean {
    return this.files.has(path) || this.directories.has(path);
  }

  #checkNew(path: string): void {
    if (this.#exists(path)) throw new ApiError('conflict', `${path} already exists`);
    const parent = ancestors(path).at(-1);
    if (parent !== undefined && !this.directories.has(parent)) throw new ApiError('not_found', `no such directory: ${parent}`);
  }

  list(path: string): Promise<ProjectListResult> {
    if (path !== '' && !this.directories.has(path)) return Promise.reject(new ApiError('not_found', 'no such directory'));
    const inside = (child: string) => parentOf(child) === path;
    const entry = (kind: Entry['kind']) => (child: string) => ({ name: nameOf(child), kind });
    return Promise.resolve({
      entries: [
        ...[...this.directories].filter(inside).map(entry('directory')),
        ...[...this.files.keys()].filter(inside).map(entry('file')),
      ],
    });
  }

  watch(): AsyncIterable<WatchEvent> {
    return this.changes();
  }

  read(path: string): Promise<FileReadResult> {
    const content = this.files.get(path);
    if (content === undefined) return Promise.reject(new ApiError('not_found', 'no such file'));
    return Promise.resolve({ content, version: content, buildable: path.endsWith('.pm') });
  }

  async write(path: string, content: string, baseVersion: string | null): Promise<FileWriteResult> {
    await this.gate;
    if (baseVersion === null) this.#checkNew(path);
    else if (this.files.get(path) !== baseVersion) throw new ApiError('conflict', 'changed');
    this.files.set(path, content);
    this.writes.push(content);
    return { version: content };
  }

  async createDirectory(path: string): Promise<void> {
    await this.gate;
    this.#checkNew(path);
    this.directories.add(path);
  }

  async move(from: string, to: string, deleteOutput: boolean): Promise<void> {
    await this.gate;
    if (!this.#exists(from)) throw new ApiError('not_found', `no such file or directory: ${from}`);
    this.#checkNew(to);
    if (deleteOutput) this.files.delete(outputOf(from) ?? '');
    for (const [path, content] of [...this.files]) {
      if (this.files.delete(path)) this.files.set(movedPath(path, from, to), content);
    }
    for (const path of [...this.directories]) {
      if (isWithin(path, from) && this.directories.delete(path)) this.directories.add(movedPath(path, from, to));
    }
  }

  async delete(path: string, deleteOutput: boolean): Promise<void> {
    await this.gate;
    if (!this.#exists(path)) throw new ApiError('not_found', `no such file or directory: ${path}`);
    if (deleteOutput) this.files.delete(outputOf(path) ?? '');
    for (const entries of [this.files, this.directories]) {
      for (const child of [...entries.keys()]) if (isWithin(child, path)) entries.delete(child);
    }
  }

  build(path: string, target: string | null, signal: AbortSignal): AsyncIterable<BuildEvent> {
    this.builds.push({ path, target, signal });
    return this.events(this.files.get(path) ?? '');
  }

  preview(params: DocumentPreviewParams): Promise<DocumentPreviewResult> {
    this.previews.push(params);
    return this.onPreview(params);
  }

  sources(): Promise<ProjectSourcesResult> {
    return Promise.resolve({
      files: [...this.files].filter(([path]) => mayHaveTags(path)).map(([path, content]) => ({ path, content })),
    });
  }

  clean(): Promise<void> {
    this.cleaned++;
    return Promise.resolve();
  }

  render(): AsyncIterable<RenderEvent> {
    return this.rendered();
  }

  status(): Promise<ServerStatusResult> {
    return Promise.resolve({ startedAt: this.startedAt, project: 'site' });
  }

  restart(): Promise<void> {
    this.startedAt++;
    return Promise.resolve();
  }
}
