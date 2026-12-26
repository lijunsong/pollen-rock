import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import type { BuildEvent } from '../protocol/messages';
import { ApiError, type Api } from './api';
import { currentTrace, DocumentSession } from './document';
import { Workspace } from './workspace';

/** A server in memory. Versions are the text itself. */
class FakeApi implements Api {
  readonly files = new Map<string, string>();
  readonly writes: string[] = [];
  readonly builds: { path: string; signal: AbortSignal }[] = [];
  events: (version: string) => AsyncIterable<BuildEvent> = async function* (version) {
    await Promise.resolve();
    yield { seq: 1, type: 'started', version };
    yield { seq: 2, type: 'preview', output: 'a.html' };
    yield { seq: 3, type: 'done' };
  };
  /** Set to hold back writes until the test calls it. */
  gate: Promise<void> = Promise.resolve();

  list() {
    return Promise.resolve({ entries: [...this.files.keys()].map((name) => ({ name, kind: 'file' as const })) });
  }
  read(path: string) {
    const content = this.files.get(path);
    if (content === undefined) return Promise.reject(new ApiError('not_found', 'no such file'));
    return Promise.resolve({ content, version: content, buildable: path.endsWith('.pm') });
  }
  async write(path: string, content: string, baseVersion: string | null) {
    await this.gate;
    if ((this.files.get(path) ?? null) !== baseVersion) throw new ApiError('conflict', 'changed');
    this.files.set(path, content);
    this.writes.push(content);
    return { version: content };
  }
  build(path: string, signal: AbortSignal) {
    this.builds.push({ path, signal });
    return this.events(this.files.get(path) ?? '');
  }
}

let api: FakeApi;
beforeEach(() => {
  vi.useFakeTimers();
  api = new FakeApi();
  api.files.set('a.html.pm', 'one\n');
  api.files.set('b.txt', 'bee');
});
afterEach(() => vi.useRealTimers());

const settle = () => vi.advanceTimersByTimeAsync(2000);

async function open(path = 'a.html.pm') {
  const session = new DocumentSession(path, api);
  await session.load();
  await settle();
  return session;
}

describe('saving', () => {
  it('waits for a pause in typing, then saves once and builds', async () => {
    const session = await open();
    expect(api.builds).toHaveLength(1);
    session.edit('two');
    await vi.advanceTimersByTimeAsync(500);
    session.edit('three');
    await vi.advanceTimersByTimeAsync(500);
    expect(api.writes).toEqual([]);
    expect(session.state.get().save.kind).toBe('unsaved');
    await settle();
    expect(api.writes).toEqual(['three']);
    expect(session.state.get().save.kind).toBe('saved');
    expect(api.builds).toHaveLength(2);
    expect(session.state.get().preview).toEqual({ output: 'a.html', revision: 2 });
  });

  it('also saves what is typed while a save is under way', async () => {
    const session = await open();
    let release = () => {};
    api.gate = new Promise((resolve) => (release = resolve));
    session.edit('two');
    const saved = session.save();
    session.edit('three');
    release();
    expect(await saved).toBe(true);
    expect(api.writes).toEqual(['two', 'three']);
    expect(session.isDirty()).toBe(false);
  });

  it('stays unsaved, and says so, when the server is gone', async () => {
    const session = await open();
    vi.spyOn(api, 'write').mockRejectedValueOnce(new TypeError('fetch failed'));
    session.edit('two');
    await settle();
    expect(session.isDirty()).toBe(true);
    expect(session.state.get().save).toMatchObject({ kind: 'failed' });
    expect(await session.save()).toBe(true);
    expect(api.files.get('a.html.pm')).toBe('two');
  });

  it('keeps Windows line breaks', async () => {
    api.files.set('a.html.pm', 'a\r\nb\r\n');
    const session = await open();
    expect(session.state.get().text).toBe('a\nb\n');
    session.edit('a\nb\nc\n');
    await session.save();
    expect(api.files.get('a.html.pm')).toBe('a\r\nb\r\nc\r\n');
  });
});

describe('when another program changes the file', () => {
  async function conflict() {
    const session = await open();
    api.files.set('a.html.pm', 'theirs');
    session.edit('mine');
    await settle();
    expect(session.state.get().save.kind).toBe('conflict');
    return session;
  }

  it('never overwrites it by itself', async () => {
    const session = await conflict();
    session.edit('mine, more');
    await settle();
    expect(await session.save()).toBe(false);
    expect(api.files.get('a.html.pm')).toBe('theirs');
    expect(session.state.get().text).toBe('mine, more');
  });

  it('can keep my version', async () => {
    const session = await conflict();
    expect(await session.keepMine()).toBe(true);
    expect(api.files.get('a.html.pm')).toBe('mine');
  });

  it('can keep my version after the file was deleted', async () => {
    const session = await conflict();
    api.files.delete('a.html.pm');
    expect(await session.keepMine()).toBe(true);
    expect(api.files.get('a.html.pm')).toBe('mine');
  });

  it('can load theirs', async () => {
    const session = await conflict();
    await session.load();
    expect(session.state.get()).toMatchObject({ text: 'theirs', save: { kind: 'saved' }, loads: 2 });
  });
});

describe('building', () => {
  it('stops the previous build and ignores its events', async () => {
    let calls = 0;
    api.events = async function* (version) {
      const output = `${String(++calls)}.html`;
      yield { seq: 1, type: 'started', version };
      await new Promise((resolve) => setTimeout(resolve, 100));
      yield { seq: 2, type: 'preview', output };
      yield { seq: 3, type: 'done' };
    };
    const session = new DocumentSession('a.html.pm', api);
    await session.load();
    await vi.advanceTimersByTimeAsync(50);
    void session.build();
    await settle();
    expect(api.builds.map(({ signal }) => signal.aborted)).toEqual([true, false]);
    expect(session.state.get().preview).toEqual({ output: '2.html', revision: 1 });
  });

  it('shows calls while the document is still running', async () => {
    api.events = async function* (version) {
      yield { seq: 1, type: 'started', version };
      yield { seq: 2, type: 'call', id: 0, name: 'f', range: [0, 3], args: [], kwargs: [] };
      await new Promise(() => {});
    };
    const session = await open();
    expect(session.state.get().trace).toMatchObject({ status: 'running', calls: [{ name: 'f' }] });
  });

  it('knows whether results are for the text in the editor', async () => {
    const session = await open();
    expect(currentTrace(session.state.get())?.status).toBe('done');
    session.edit('two');
    expect(currentTrace(session.state.get())).toBeNull();
  });

  it('does not match results to text they do not belong to', async () => {
    api.events = async function* () {
      await Promise.resolve();
      yield { seq: 1, type: 'started', version: 'something else' };
      yield { seq: 2, type: 'done' };
    };
    const session = await open();
    expect(session.state.get().trace?.status).toBe('failed');
  });

  it('leaves files that are not Pollen documents alone', async () => {
    await open('b.txt');
    expect(api.builds).toEqual([]);
  });
});

describe('Workspace', () => {
  it('saves the open file before switching', async () => {
    const workspace = new Workspace(api);
    await workspace.open('a.html.pm');
    workspace.state.get().document?.edit('two');
    await workspace.open('b.txt');
    expect(api.files.get('a.html.pm')).toBe('two');
    expect(workspace.state.get().document?.path).toBe('b.txt');
  });

  it('stays on a file it cannot save', async () => {
    const workspace = new Workspace(api);
    await workspace.open('a.html.pm');
    api.files.set('a.html.pm', 'theirs');
    workspace.state.get().document?.edit('mine');
    await workspace.open('b.txt');
    expect(workspace.state.get().document?.path).toBe('a.html.pm');
    expect(workspace.state.get().notice).toContain('a.html.pm');
  });
});
