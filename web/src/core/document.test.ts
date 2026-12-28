import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { currentTrace, DocumentSession } from './document';
import { ConnectionError } from './errors';
import { BUILT, FakeApi } from './fakeApi';
import { ProjectSync } from './sync';

let api: FakeApi;
let page: AbortController;
const built = vi.fn();
const reloaded = vi.fn();
beforeEach(() => {
  vi.useFakeTimers();
  vi.clearAllMocks();
  page = new AbortController();
  api = new FakeApi();
  api.files.set('a.html.pm', 'one\n');
  api.files.set('b.txt', 'bee');
});
afterEach(() => {
  page.abort();
  vi.useRealTimers();
});

const settle = () => vi.advanceTimersByTimeAsync(2000);

/** Opens a file and follows it, as the workspace does. */
async function open(path = 'a.html.pm') {
  const session = new DocumentSession(path, api, { onBuilt: (_, trace) => { built(trace); }, onReloaded: reloaded });
  const project = new ProjectSync(api);
  const look = () => {
    project.look({ directories: [], documents: [{ path: session.path, target: session.state.get().target, build: true }] });
  };
  look();
  session.state.subscribe(look);
  project.state.subscribe(() => {
    const { files, builds } = project.state.get();
    session.follow(files.get(session.path) ?? null, builds.get(session.path));
  });
  void project.run(page.signal);
  await session.load();
  await settle();
  return session;
}

/** Another program writes a file, or deletes it. */
async function theirs(path: string, text: string | null) {
  if (text === null) api.files.delete(path);
  else api.files.set(path, text);
  api.changed(path);
  await settle();
}

describe('targets', () => {
  const targets = ['html', 'ltx', 'epub'];
  beforeEach(() => {
    api.files.set('p.poly.pm', 'x').set('p.ltx', '\\section{x}');
    api.buildOf = (_, version, target) => ({ ...BUILT, version, targets, output: { path: `p.${target ?? 'html'}`, version: `${version} ${target ?? ''}` } });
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
    expect(session.state.get()).toMatchObject({ trace: { text: 'y' }, preview: { output: 'p.ltx', version: 'y ltx' } });
  });

  it('says so when an output is no text', async () => {
    const session = await open('p.poly.pm');
    session.setTarget('epub');
    await settle(); // the server refuses to read it
    expect(session.state.get().preview).toMatchObject({ output: 'p.epub', kind: 'text', text: null });
  });
});

describe('saving', () => {
  it('waits for a pause in typing, then saves once and hears what came of it', async () => {
    const session = await open();
    expect(built).toHaveBeenCalledTimes(1);
    session.edit('two');
    await vi.advanceTimersByTimeAsync(500);
    session.edit('three');
    await vi.advanceTimersByTimeAsync(500);
    expect(api.writes).toEqual([]);
    expect(session.state.get().save.kind).toBe('unsaved');
    await settle();
    expect(api.writes).toEqual(['three']);
    expect(session.state.get().save.kind).toBe('saved');
    expect(built).toHaveBeenCalledTimes(2);
    expect(session.state.get().preview).toMatchObject({ output: 'a.html', kind: 'page', text: null, version: 'three' });
    expect(api.reads).toEqual(['a.html.pm']); // our own change is no news
  });

  it('sends only what differs, counted as the server does', async () => {
    api.files.set('a.html.pm', '😀 one\r\n😀 two\r\n');
    const session = await open();
    const write = vi.spyOn(api, 'write');
    session.edit('😀 one\n😁 two\n'); // which differ in their second half
    await settle();
    expect(write).toHaveBeenCalledWith('a.html.pm', '😀 one\r\n😀 two\r\n', { from: 7, to: 8, insert: '😁' });
    expect(api.files.get('a.html.pm')).toBe('😀 one\r\n😁 two\r\n');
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

  it('stays unsaved, and says so, until the server can be reached again', async () => {
    const session = await open();
    api.failure = { at: 'request', error: new ConnectionError() };
    session.edit('two');
    await settle();
    expect(session.isDirty()).toBe(true);
    expect(session.state.get().save).toMatchObject({ kind: 'failed', isOffline: true });
    api.failure = null;
    await vi.advanceTimersByTimeAsync(5000);
    expect(session.state.get().save.kind).toBe('saved');
    expect(api.files.get('a.html.pm')).toBe('two');
  });

  it('is no conflict with a save that arrived, but whose answer was lost', async () => {
    const session = await open();
    api.failure = { at: 'answer', error: new ConnectionError() };
    session.edit('two');
    await session.save();
    expect(api.files.get('a.html.pm')).toBe('two');
    expect(session.isDirty()).toBe(true);
    session.edit('two and three');
    api.failure = null;
    await settle();
    expect(session.state.get().save.kind).toBe('saved');
    expect(api.files.get('a.html.pm')).toBe('two and three');

    // Unless someone else was there in the meantime
    api.failure = { at: 'answer', error: new ConnectionError() };
    session.edit('four');
    await session.save();
    api.failure = null;
    api.files.set('a.html.pm', 'theirs');
    await session.save();
    expect(session.state.get().save.kind).toBe('conflict');
    expect(api.files.get('a.html.pm')).toBe('theirs');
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

  it('shows what it wrote, and what came of it', async () => {
    const session = await open();
    await theirs('a.html.pm', 'theirs');
    expect(session.state.get()).toMatchObject({ text: 'theirs', save: { kind: 'saved' }, trace: { text: 'theirs' } });
    expect(reloaded).toHaveBeenCalledTimes(1);
    session.edit('and mine');
    await settle();
    expect(api.files.get('a.html.pm')).toBe('and mine');
  });

  it('never drops an edit', async () => {
    const session = await open();
    session.edit('mine');
    api.files.set('a.html.pm', 'theirs');
    api.changed('a.html.pm');
    await vi.advanceTimersByTimeAsync(100);
    expect(session.state.get().text).toBe('mine');
    await settle();
    expect(session.state.get().save.kind).toBe('conflict');
  });

  it('never drops what is typed while the file is being read', async () => {
    const session = await open('b.txt');
    let release = () => {};
    const read = new Promise<void>((resolve) => (release = resolve));
    vi.spyOn(api, 'read').mockImplementationOnce(async () => {
      await read;
      return { content: 'theirs', version: 'theirs', buildable: false };
    });
    await theirs('b.txt', 'theirs');
    session.edit('mine');
    release();
    await vi.advanceTimersByTimeAsync(0);
    expect(session.state.get().text).toBe('mine');
  });

  it('says when the file is gone, lets you leave or keep it, and notices when it is back', async () => {
    const session = await open();
    await theirs('a.html.pm', null);
    expect(session.state.get()).toMatchObject({ text: 'one\n', save: { kind: 'conflict' } });
    expect(await session.save()).toBe(true); // nothing to lose, so other files can be opened
    expect(api.files.has('a.html.pm')).toBe(false);
    await theirs('a.html.pm', 'one\n');
    expect(session.state.get().save.kind).toBe('saved');
    await theirs('a.html.pm', null);
    expect(await session.keepMine()).toBe(true);
    expect(api.files.get('a.html.pm')).toBe('one\n');
  });

  it('loads a file that could not be read before', async () => {
    const session = await open('later.txt');
    expect(session.state.get().phase).toBe('failed');
    await theirs('later.txt', 'here');
    expect(session.state.get()).toMatchObject({ phase: 'ready', text: 'here' });
  });
});

describe('building', () => {
  it('knows whether results are for the text in the editor', async () => {
    const session = await open();
    expect(currentTrace(session.state.get())?.status).toBe('done');
    session.edit('two');
    expect(currentTrace(session.state.get())).toBeNull();
  });

  it('does not match results to text they do not belong to', async () => {
    api.buildOf = () => ({ ...BUILT, version: 'something else' });
    const session = await open();
    expect(session.state.get().trace).toBeNull();
    expect(built).not.toHaveBeenCalled();
  });

  it('keeps the page while it runs, and when it fails', async () => {
    const session = await open();
    api.buildOf = () => ({ status: 'running' });
    session.edit('two');
    await settle();
    expect(session.state.get()).toMatchObject({ trace: { status: 'running', text: 'two' }, preview: { version: 'one\n' } });
    api.buildOf = (_, version) => ({ ...BUILT, version, error: { reason: 'document', message: 'boom', ranges: [[0, 3]] } });
    api.changed();
    await settle();
    expect(session.state.get()).toMatchObject({
      trace: { status: 'failed', error: { message: 'boom', spans: [{ from: 0, to: 3 }] } }, preview: { version: 'one\n' },
    });
  });

  it('tells of each result once, also when it is sent again', async () => {
    await open();
    api.changed();
    await settle();
    expect(built).toHaveBeenCalledTimes(1);
  });

  it('leaves files that are not Pollen documents alone', async () => {
    const session = await open('b.txt');
    expect(session.state.get()).toMatchObject({ buildable: false, trace: null });
  });
});
