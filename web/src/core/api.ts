import {
  parseMessage,
  ProtocolError,
  type BuildEvent,
  type DocumentPreviewParams,
  type DocumentPreviewResult,
  type FileReadResult,
  type FileWriteResult,
  type Methods,
  type ProjectListResult,
  type ProjectSourcesResult,
  type Protocol,
  type RenderEvent,
  type ServerStatusResult,
  type WatchEvent,
} from '../protocol/messages';
import { ApiError } from './errors';

/** What the rest of the app needs from the server. Tests can supply their own. */
export interface Api {
  list(path: string): Promise<ProjectListResult>;
  /** Never ends by itself. */
  watch(signal: AbortSignal): AsyncIterable<WatchEvent>;
  read(path: string): Promise<FileReadResult>;
  write(path: string, content: string, baseVersion: string | null): Promise<FileWriteResult>;
  createDirectory(path: string): Promise<void>;
  /** Refuses to replace anything that is at `to`. `deleteOutput`: also delete what was rendered from it. */
  move(from: string, to: string, deleteOutput: boolean): Promise<void>;
  /** Deletes a file, or a directory and everything in it, for good. */
  delete(path: string, deleteOutput: boolean): Promise<void>;
  /**
   * Ends after exactly one "done" or "error" event. Abort the signal to stop the work.
   * `target`: which one to render a poly source to, or null for the first.
   */
  build(path: string, target: string | null, signal: AbortSignal): AsyncIterable<BuildEvent>;
  /** Runs text that need not be saved. Writes nothing. */
  preview(params: DocumentPreviewParams): Promise<DocumentPreviewResult>;
  /** Everything written in Pollen or Racket. */
  sources(): Promise<ProjectSourcesResult>;
  /** Deletes what Pollen saved to be faster. */
  clean(): Promise<void>;
  /** Renders every page, and ends with "done". Abort the signal to stop. */
  render(signal: AbortSignal): AsyncIterable<RenderEvent>;
  status(): Promise<ServerStatusResult>;
  /** Answers before the server goes away. It is back when `status` gives another `startedAt`. */
  restart(): Promise<void>;
}

export class HttpApi implements Api {
  constructor(readonly baseUrl = '') {}

  list(path: string): Promise<ProjectListResult> {
    return this.#call('project.list', { path }, 'ProjectListResult');
  }

  read(path: string): Promise<FileReadResult> {
    return this.#call('file.read', { path }, 'FileReadResult');
  }

  write(path: string, content: string, baseVersion: string | null): Promise<FileWriteResult> {
    return this.#call('file.write', { path, content, baseVersion }, 'FileWriteResult');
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

  watch(signal: AbortSignal): AsyncIterable<WatchEvent> {
    return this.#stream('project.watch', {}, 'WatchEvent', signal);
  }

  preview(params: DocumentPreviewParams): Promise<DocumentPreviewResult> {
    return this.#call('document.preview', params, 'DocumentPreviewResult');
  }

  sources(): Promise<ProjectSourcesResult> {
    return this.#call('project.sources', {}, 'ProjectSourcesResult');
  }

  async clean(): Promise<void> {
    await this.#call('project.clean', {}, 'EmptyResult');
  }

  async *render(signal: AbortSignal): AsyncGenerator<RenderEvent> {
    for await (const event of this.#stream('project.render', {}, 'RenderEvent', signal)) {
      yield event;
      if (event.type === 'done') return;
    }
    throw new ProtocolError('project.render ended without "done"');
  }

  status(): Promise<ServerStatusResult> {
    return this.#call('server.status', {}, 'ServerStatusResult');
  }

  async restart(): Promise<void> {
    await this.#call('server.restart', {}, 'EmptyResult');
  }

  async *build(path: string, target: string | null, signal: AbortSignal): AsyncGenerator<BuildEvent> {
    for await (const event of this.#stream('document.build', { path, target }, 'BuildEvent', signal)) {
      yield event;
      if (event.type === 'done' || event.type === 'error') return;
    }
    throw new ProtocolError('document.build ended without "done" or "error"');
  }

  async *#stream<M extends 'project.watch' | 'project.render' | 'document.build'>(
    method: M,
    params: Methods[M]['params'],
    result: Methods[M]['result'],
    signal: AbortSignal,
  ): AsyncGenerator<Protocol[Methods[M]['result']]> {
    const response = await this.#post(method, params, signal);
    if (!response.body) throw new ProtocolError(`${method} sent no body`);
    let expectedSeq = 1;
    for await (const line of readLines(response.body)) {
      if (line === '') continue; // heartbeat
      const event = parseMessage(result, JSON.parse(line));
      if (event.seq !== expectedSeq++) throw new ProtocolError(`${method} skipped an event`);
      yield event;
    }
  }

  async #call<M extends keyof Methods>(
    method: M,
    params: Methods[M]['params'],
    result: Methods[M]['result'],
  ): Promise<Protocol[Methods[M]['result']]> {
    const response = await this.#post(method, params);
    return parseMessage(result, await response.json());
  }

  async #post<M extends keyof Methods>(
    method: M,
    params: Methods[M]['params'],
    signal?: AbortSignal,
  ): Promise<Response> {
    const response = await fetch(`${this.baseUrl}/rpc/${method}`, {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify(params),
      ...(signal && { signal }),
    });
    if (response.ok) return response;
    const body = await response.text();
    if (response.headers.get('Content-Type')?.startsWith('application/json')) {
      const { error } = parseMessage('ErrorResult', JSON.parse(body));
      throw new ApiError(error.code, error.message);
    }
    throw new ApiError('internal', body.trim());
  }
}

/** Where the browser finds a file of the project. */
export function fileUrl(path: string): string {
  return `/${path.split('/').map(encodeURIComponent).join('/')}`;
}

/**
 * Where to see a rendered file. "built" asks for it as it is on disk, since
 * document.build just rendered it; the number makes the browser load it again.
 */
export function previewUrl(output: string, revision: number): string {
  return `${fileUrl(output)}?built=${String(revision)}`;
}

/** Splits a stream into lines as they arrive. Cancels the stream if the reader stops early. */
export async function* readLines(stream: ReadableStream<Uint8Array>): AsyncGenerator<string> {
  const reader = stream.getReader();
  const decoder = new TextDecoder();
  let pending = '';
  try {
    for (;;) {
      const { done, value } = await reader.read();
      if (done) break;
      pending += decoder.decode(value, { stream: true });
      const lines = pending.split('\n');
      pending = lines.pop() ?? '';
      yield* lines;
    }
    if (pending !== '') yield pending;
  } finally {
    await reader.cancel().catch(() => undefined);
  }
}
