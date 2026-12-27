import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { currentTrace, DocumentSession } from './document';
import { FakeApi } from './fakeApi';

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

describe('targets', () => {
  const targets = ['html', 'ltx', 'epub'];
  beforeEach(() => {
    api.files.set('p.poly.pm', 'x').set('p.ltx', '\\section{x}');
    api.events = async function* () {
      await Promise.resolve();
      yield { seq: 1, type: 'config', commandChar: '◊', targets };
      yield { seq: 2, type: 'preview', output: `p.${api.builds.at(-1)?.target ?? 'html'}` };
      yield { seq: 3, type: 'done' };
    };
  });

  it('renders a poly source to the target that was chosen, also after the next change', async () => {
    const session = await open('p.poly.pm');
    expect(session.state.get()).toMatchObject({ targets, target: null, preview: { output: 'p.html', kind: 'page' } });
    session.setTarget('ltx');
    expect(session.state.get().preview).toBeNull();
    await settle();
    expect(session.state.get().preview).toMatchObject({ output: 'p.ltx', kind: 'text', text: '\\section{x}' });
    session.edit('y');
    await settle();
    expect(api.builds.map(({ target }) => target)).toEqual([null, 'ltx', 'ltx']);
  });

  it('says so when an output is no text', async () => {
    const session = await open('p.poly.pm');
    session.setTarget('epub');
    await settle(); // the server refuses to read it
    expect(session.state.get().preview).toMatchObject({ output: 'p.epub', kind: 'text', text: null });
  });
});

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
    expect(session.state.get().preview).toEqual({ output: 'a.html', kind: 'page', text: null, revision: 2 });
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
    expect(session.state.get()).toMatchObject({ text: 'theirs', save: { kind: 'saved' } });
  });
});

describe('sync', () => {
  it('shows what another program wrote, and builds it', async () => {
    const session = await open();
    api.files.set('a.html.pm', 'theirs');
    expect(await session.sync()).toBe(true);
    await settle();
    expect(session.state.get()).toMatchObject({ text: 'theirs', save: { kind: 'saved' }, trace: { text: 'theirs' } });
    session.edit('and mine');
    await settle();
    expect(api.files.get('a.html.pm')).toBe('and mine');
  });

  it('does nothing after our own save', async () => {
    const session = await open();
    session.edit('two');
    await settle();
    expect(await session.sync()).toBe(false);
    await settle();
    expect(api.builds).toHaveLength(2);
  });

  it('never drops an edit', async () => {
    const session = await open();
    session.edit('mine');
    api.files.set('a.html.pm', 'theirs');
    expect(await session.sync()).toBe(false);
    expect(session.state.get().text).toBe('mine');
    await settle();
    expect(session.state.get().save.kind).toBe('conflict');

    // typed while the file is being read
    const other = await open('b.txt');
    api.files.set('b.txt', 'theirs');
    const synced = other.sync();
    other.edit('mine');
    expect(await synced).toBe(false);
    expect(other.state.get().text).toBe('mine');
  });

  it('says when the file is gone, lets you leave or keep it, and notices when it is back', async () => {
    const session = await open();
    api.files.delete('a.html.pm');
    await session.sync();
    expect(session.state.get()).toMatchObject({ text: 'one\n', save: { kind: 'conflict' } });
    expect(await session.save()).toBe(true); // nothing to lose, so other files can be opened
    expect(api.files.has('a.html.pm')).toBe(false);

    api.files.set('a.html.pm', 'one\n');
    await session.sync();
    expect(session.state.get().save.kind).toBe('saved');

    api.files.delete('a.html.pm');
    await session.sync();
    expect(await session.keepMine()).toBe(true);
    expect(api.files.get('a.html.pm')).toBe('one\n');
  });

  it('loads a file that could not be read before', async () => {
    const session = new DocumentSession('later.txt', api);
    await session.load();
    expect(session.state.get().phase).toBe('failed');
    api.files.set('later.txt', 'here');
    expect(await session.sync()).toBe(true);
    expect(session.state.get()).toMatchObject({ phase: 'ready', text: 'here' });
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
    expect(session.state.get().preview).toMatchObject({ output: '2.html', revision: 1 });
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
