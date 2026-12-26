import {
  parseMessage,
  ProtocolError,
  type BuildEvent,
  type ErrorCode,
  type FileReadResult,
  type FileWriteResult,
  type Methods,
  type ProjectListResult,
  type Protocol,
  type WatchEvent,
} from '../protocol/messages';

/** The server understood the request and refused it, or could not carry it out. */
export class ApiError extends Error {
  override name = 'ApiError';
  constructor(
    readonly code: ErrorCode,
    message: string,
  ) {
    super(message);
  }
}

export function isNotFound(error: unknown): boolean {
  return error instanceof ApiError && error.code === 'not_found';
}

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
  /** Ends after exactly one "done" or "error" event. Abort the signal to stop the work. */
  build(path: string, signal: AbortSignal): AsyncIterable<BuildEvent>;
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

  async *build(path: string, signal: AbortSignal): AsyncGenerator<BuildEvent> {
    for await (const event of this.#stream('document.build', { path }, 'BuildEvent', signal)) {
      yield event;
      if (event.type === 'done' || event.type === 'error') return;
    }
    throw new ProtocolError('document.build ended without "done" or "error"');
  }

  async *#stream<M extends 'project.watch' | 'document.build'>(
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

/**
 * Where to see a rendered file. "built" asks for it as it is on disk, since
 * document.build just rendered it; the number makes the browser load it again.
 */
export function previewUrl(output: string, revision: number): string {
  return `/${output.split('/').map(encodeURIComponent).join('/')}?built=${String(revision)}`;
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
