import {
  parseMessage,
  ProtocolError,
  type DirectoryBeginningsResult,
  type DocumentPreviewParams,
  type DocumentPreviewResult,
  type Edit,
  type FileReadResult,
  type FileWriteResult,
  type GivenValue,
  type Methods,
  type ProjectFindParams,
  type ProjectSyncParams,
  type Protocol,
  type SyncEvent,
  type TagsUsesParams,
  type TagDetails,
  type Use,
  type UsedValue,
} from '../protocol/messages';
import { ApiError, ConnectionError } from './errors';

/** What the rest of the app needs from the server. Tests can supply their own. */
export interface Api {
  /** Never ends by itself, unless the same client asks again. Null is only a sign of life. */
  sync(params: ProjectSyncParams, signal: AbortSignal): AsyncIterable<SyncEvent | null>;
  find(query: string, kind: ProjectFindParams['kind']): Promise<readonly string[]>;
  /** By id. Tags that are gone are left out. */
  tags(ids: readonly string[]): Promise<Readonly<Record<string, TagDetails>>>;
  /** The uses of a tag, or only some of them: `take` after the first `skip`. */
  uses(id: string, only: TagsUsesParams['only'], skip: number, take: number): Promise<readonly Use[]>;
  /** The values that an argument was given: `take` after the first `skip`. */
  given(id: string, argument: string, skip: number, take: number): Promise<readonly GivenValue[]>;
  /** For suggestions: the most common of all values that an argument was given and that contain what was typed. */
  values(id: string, argument: string, typed: string): Promise<readonly UsedValue[]>;
  /** The content is null if the file is still at the `known` version. */
  read(path: string, known?: string | null): Promise<FileReadResult>;
  /** Changes what is at `baseVersion`, or makes a new file if that is null. */
  write(path: string, baseVersion: string | null, edit: Edit): Promise<FileWriteResult>;
  /** How the newest markup and Markdown sources in a directory begin, the newest first. */
  beginnings(directory: string): Promise<DirectoryBeginningsResult>;
  createDirectory(path: string): Promise<void>;
  /** Refuses to replace anything that is at `to`. `deleteOutput`: also delete what was rendered from it. */
  move(from: string, to: string, deleteOutput: boolean): Promise<void>;
  /** Deletes a file, or a directory and everything in it, for good. */
  delete(path: string, deleteOutput: boolean): Promise<void>;
  /** Forgets what became of a document, so that `sync` builds it again. */
  build(path: string): Promise<void>;
  /** Runs text that need not be saved. Writes nothing. */
  preview(params: DocumentPreviewParams): Promise<DocumentPreviewResult>;
  /** Deletes what Pollen saved to be faster. */
  clean(): Promise<void>;
  /** Renders every page, or stops doing so. `sync` tells how far it is. */
  render(start: boolean): Promise<void>;
  /** Answers before the server goes away. It is back when `sync` gives another `startedAt`. */
  restart(): Promise<void>;
}

/** Longer than the server lets anything take. A connection that is dead does not say so. */
const TIME_LIMIT = 45_000;
/** Those that can be asked again if the answer is lost, as nothing changes. A lost one is noticed sooner. */
const READING: ReadonlySet<keyof Methods> = new Set(['project.find', 'tags.read', 'tags.uses', 'tags.given', 'tags.values', 'file.read', 'directory.beginnings']);
const READING_TIME_LIMIT = 15_000;
const PAUSES = [100, 500, 2000];

export class HttpApi implements Api {
  constructor(readonly baseUrl = '') {}

  async *sync(params: ProjectSyncParams, signal: AbortSignal): AsyncGenerator<SyncEvent | null> {
    const { body } = await this.#post('project.sync', params, signal);
    if (!body) throw new ProtocolError('project.sync sent no body');
    for await (const line of readLines(body)) yield line === '' ? null : parseMessage('SyncEvent', JSON.parse(line));
  }

  async find(query: string, kind: ProjectFindParams['kind']): Promise<readonly string[]> {
    return (await this.#call('project.find', { query, kind }, 'ProjectFindResult')).paths;
  }

  async tags(ids: readonly string[]): Promise<Readonly<Record<string, TagDetails>>> {
    return (await this.#call('tags.read', { ids: [...ids] }, 'TagsReadResult')).tags;
  }

  async uses(id: string, only: TagsUsesParams['only'], skip: number, take: number): Promise<readonly Use[]> {
    return (await this.#call('tags.uses', { id, only, skip, take }, 'TagsUsesResult')).uses;
  }

  async given(id: string, argument: string, skip: number, take: number): Promise<readonly GivenValue[]> {
    return (await this.#call('tags.given', { id, argument, skip, take }, 'TagsGivenResult')).values;
  }

  async values(id: string, argument: string, typed: string): Promise<readonly UsedValue[]> {
    return (await this.#call('tags.values', { id, argument, typed }, 'TagsValuesResult')).values;
  }

  read(path: string, known: string | null = null): Promise<FileReadResult> {
    return this.#call('file.read', { path, known }, 'FileReadResult');
  }

  write(path: string, baseVersion: string | null, edit: Edit): Promise<FileWriteResult> {
    return this.#call('file.write', { path, baseVersion, edit }, 'FileWriteResult');
  }

  beginnings(directory: string): Promise<DirectoryBeginningsResult> {
    return this.#call('directory.beginnings', { directory }, 'DirectoryBeginningsResult');
  }

  async createDirectory(path: string): Promise<void> {
    await this.#call('directory.create', { path }, 'EmptyResult');
  }

  async move(from: string, to: string, deleteOutput: boolean): Promise<void> {
    await this.#call('entry.move', { from, to, deleteOutput }, 'EmptyResult');
  }

  async delete(path: string, deleteOutput: boolean): Promise<void> {
    await this.#call('entry.delete', { path, deleteOutput }, 'EmptyResult');
  }

  async build(path: string): Promise<void> {
    await this.#call('document.build', { path }, 'EmptyResult');
  }

  preview(params: DocumentPreviewParams): Promise<DocumentPreviewResult> {
    return this.#call('document.preview', params, 'DocumentPreviewResult');
  }

  async clean(): Promise<void> {
    await this.#call('project.clean', {}, 'EmptyResult');
  }

  async render(start: boolean): Promise<void> {
    await this.#call('project.render', { start }, 'EmptyResult');
  }

  async restart(): Promise<void> {
    await this.#call('server.restart', {}, 'EmptyResult');
  }

  async #call<M extends keyof Methods>(
    method: M,
    params: Methods[M]['params'],
    result: Methods[M]['result'],
  ): Promise<Protocol[Methods[M]['result']]> {
    const isReading = READING.has(method);
    for (let failures = 0; ; failures++) {
      try {
        const response = await this.#post(method, params, AbortSignal.timeout(isReading ? READING_TIME_LIMIT : TIME_LIMIT));
        return parseMessage(result, await orLost(response.json()));
      } catch (error) {
        const pause = isReading && error instanceof ConnectionError ? PAUSES[failures] : undefined;
        if (pause === undefined) throw error;
        await new Promise((resolve) => setTimeout(resolve, pause));
      }
    }
  }

  async #post<M extends keyof Methods>(method: M, params: Methods[M]['params'], signal: AbortSignal): Promise<Response> {
    const response = await orLost(fetch(`${this.baseUrl}/rpc/${method}`, {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify(params),
      signal,
    }));
    if (response.ok) return response;
    const body = await orLost(response.text());
    if (response.headers.get('Content-Type')?.startsWith('application/json')) {
      const { error } = parseMessage('ErrorResult', JSON.parse(body));
      throw new ApiError(error.code, error.message);
    }
    throw new ApiError('internal', body.trim());
  }
}

/** Browsers have many errors for a connection that broke. */
async function orLost<T>(answer: Promise<T>): Promise<T> {
  try {
    return await answer;
  } catch {
    throw new ConnectionError();
  }
}

/** Where the browser finds a file of the project. */
export function fileUrl(path: string): string {
  return `/${path.split('/').map(encodeURIComponent).join('/')}`;
}

/** Where to see a rendered file as a build left it. The browser keeps each version. */
export function previewUrl(output: string, version: string): string {
  return `${fileUrl(output)}?built=${version}`;
}

/** Splits a stream into lines as they arrive. Cancels the stream if the reader stops early. */
export async function* readLines(stream: ReadableStream<Uint8Array>): AsyncGenerator<string> {
  const reader = stream.getReader();
  const decoder = new TextDecoder();
  const pending: string[] = []; // a long line comes in many pieces
  try {
    for (;;) {
      const { done, value } = await reader.read();
      if (done) break;
      const [first = '', ...others] = decoder.decode(value, { stream: true }).split('\n');
      pending.push(first);
      for (const next of others) {
        yield pending.splice(0).join('');
        pending.push(next);
      }
    }
    const last = pending.join('');
    if (last !== '') yield last;
  } finally {
    await reader.cancel().catch(() => undefined);
  }
}
