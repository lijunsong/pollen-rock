import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import type { ProjectSyncParams, SyncEvent } from '../protocol/messages';
import { ConnectionError } from './errors';
import { follow, ProjectSync } from './sync';

const VIEW = { directories: [''], documents: [] };
const TAG = { name: 'em', path: null, uses: 1, scopes: [], version: '1' };

beforeEach(() => vi.useFakeTimers());
afterEach(() => vi.useRealTimers());

describe('the state after an event', () => {
  const none = follow(new ProjectSync({ sync: () => { throw new Error(); } }).state.get(), { token: '0', complete: true }, VIEW);

  it('has what was added, and not what was removed', () => {
    const one = follow(none, { token: '1', complete: false, directories: { '': { a: 'source', b: 'file' }, d: {} }, tags: { '#em': TAG } }, VIEW);
    const two = follow(one, { token: '2', complete: false, directories: { '': { b: null, c: 'sources' }, d: null } }, VIEW);
    expect(two.directories).toEqual(new Map([['', new Map([['a', 'source'], ['c', 'sources']])]]));
    expect(two.tags).toBe(one.tags); // so that nobody works it out again
    expect(one.directories.get('')?.size).toBe(2);
  });

  it('has nothing from before if the event is complete', () => {
    const one = follow(none, { token: '1', complete: false, tags: { '#em': TAG }, problems: { a: 'boom' } }, VIEW);
    expect(follow(one, { token: '2', complete: true, problems: { b: 'bang' } }, VIEW)).toMatchObject({ tags: new Map(), problems: new Map([['b', 'bang']]) });
  });
});

/** Answers that the test writes. */
class Line {
  readonly #waiting: ((event: SyncEvent | null | Error | undefined) => void)[] = [];
  readonly #sent: (SyncEvent | null | Error | undefined)[] = [];
  isAborted = false;

  constructor(readonly params: ProjectSyncParams, signal: AbortSignal) {
    signal.addEventListener('abort', () => {
      this.isAborted = true;
      this.send(new ConnectionError());
    });
  }

  /** An error breaks the connection, and undefined ends the answer. */
  send(event: SyncEvent | null | Error | undefined): void {
    const next = this.#waiting.shift();
    if (next) next(event);
    else this.#sent.push(event);
  }

  async *read(): AsyncGenerator<SyncEvent | null> {
    for (;;) {
      const event = this.#sent.length > 0 ? this.#sent.shift() : await new Promise<SyncEvent | null | Error | undefined>((resolve) => { this.#waiting.push(resolve); });
      if (event instanceof Error) throw event;
      if (event === undefined) return;
      yield event;
    }
  }
}

describe('the connection', () => {
  let lines: Line[];
  let sync: ProjectSync;
  let page: AbortController;
  beforeEach(async () => {
    lines = [];
    page = new AbortController();
    sync = new ProjectSync({
      sync: (params, signal) => {
        const line = new Line(params, signal);
        lines.push(line);
        return line.read();
      },
    });
    void sync.run(page.signal);
    await vi.advanceTimersByTimeAsync(0);
  });
  afterEach(() => { page.abort(); });

  const wait = (ms = 0) => vi.advanceTimersByTimeAsync(ms);
  const event = (token: string, more: Partial<SyncEvent> = {}): SyncEvent => ({ token, complete: false, ...more });

  it('names what it has when it comes back, and does not mind one break', async () => {
    const seen: (boolean | null)[] = [];
    sync.isConnected.subscribe(() => { seen.push(sync.isConnected.get()); });
    lines[0]?.send(event('1', { complete: true, tags: { '#em': TAG } }));
    await wait();
    lines[0]?.send(new ConnectionError());
    await wait(100);
    expect(lines.map(({ params }) => params.have)).toEqual([null, '1']);
    expect(lines[1]?.params.client).toBe(lines[0]?.params.client);
    lines[1]?.send(event('2', { problems: { a: 'boom' } }));
    await wait();
    expect(sync.state.get()).toMatchObject({ tags: new Map([['#em', TAG]]), problems: new Map([['a', 'boom']]) });
    expect(seen).toEqual([true]);
  });

  it('keeps trying, but not all the time, and at once when told', async () => {
    for (let time = 0; time < 60_000; time += 50) {
      lines.at(-1)?.send(new ConnectionError());
      await wait(50);
    }
    expect(sync.isConnected.get()).toBe(false);
    expect(lines.length).toBeGreaterThan(12);
    expect(lines.length).toBeLessThan(25);
    lines.at(-1)?.send(new ConnectionError());
    await wait(10);
    const { length } = lines;
    sync.retry();
    await wait();
    expect(lines).toHaveLength(length + 1);
  });

  it('does not trust a silent connection', async () => {
    lines[0]?.send(event('1'));
    await wait(20_000);
    lines[0]?.send(null); // still there
    await wait(20_000);
    expect(lines).toHaveLength(1);
    await wait(6000);
    expect(lines).toHaveLength(2);
    expect(lines[0]?.isAborted).toBe(true);
  });

  it('asks anew to look at something else, and ignores what the last answer still says', async () => {
    lines[0]?.send(event('1', { complete: true }));
    await wait();
    sync.look({ directories: ['', 'a'], documents: [] });
    sync.look({ directories: ['', 'a'], documents: [] });
    await wait();
    expect(lines.map(({ params }) => [params.have, params.directories])).toEqual([[null, ['']], ['1', ['', 'a']]]);
    lines[0]?.send(event('2', { problems: { late: 'boom' } }));
    lines[0]?.send(undefined);
    lines[1]?.send(event('3', { directories: { a: {} } }));
    await wait();
    expect(sync.state.get()).toMatchObject({ view: { directories: ['', 'a'] }, problems: new Map() });
    expect([...sync.state.get().directories.keys()]).toEqual(['a']);
    expect(lines[0]?.isAborted).toBe(false); // which would cost a new connection
  });

  it('has directories read when they are unfolded, until that was answered', async () => {
    lines[0]?.send(event('1', { complete: true }));
    await wait();
    const opened = () => lines.at(-1)?.params.opened;
    expect(opened()).toEqual([]); // the server looks at everything anyway
    sync.look({ directories: ['', 'a'], documents: [] });
    await wait();
    expect(opened()).toEqual(['a']);
    lines.at(-1)?.send(new ConnectionError());
    await wait(100);
    expect(opened()).toEqual(['a']);
    sync.readAgain('');
    await wait();
    expect(opened()).toEqual(['a', '']);
    lines.at(-1)?.send(event('2'));
    await wait();
    const { length } = lines;
    lines.at(-1)?.send(new ConnectionError());
    await wait(100);
    expect(opened()).toEqual([]); // coming back costs nothing
    expect(lines).toHaveLength(length + 1);
    sync.look({ directories: [''], documents: [] });
    await wait();
    sync.look({ directories: ['', 'a'], documents: [] });
    await wait();
    expect(opened()).toEqual(['a']); // again
  });

  it('looks at something else also while it cannot reach the server', async () => {
    lines[0]?.send(new ConnectionError());
    await wait(10);
    sync.look({ directories: ['b'], documents: [] });
    await wait();
    expect(lines.at(-1)?.params.directories).toEqual(['b']);
  });

  it('stops when told', async () => {
    page.abort();
    await wait(60_000);
    expect(lines).toHaveLength(1);
    expect(lines[0]?.isAborted).toBe(true);
    expect(sync.isConnected.get()).toBeNull();
  });
});
