import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import type { Entry } from '../protocol/messages';
import { getCommand, type CommandId } from './commands';
import { FakeApi } from './fakeApi';
import { Workspace } from './workspace';

let api: FakeApi;
let workspace: Workspace;
beforeEach(async () => {
  vi.useFakeTimers();
  api = new FakeApi();
  api.directories.add('notes').add('notes/old');
  api.files.set('a.html.pm', 'one').set('b.txt', 'bee').set('notes/n.html.pm', 'note').set('notes/old/o.txt', 'old');
  workspace = new Workspace(api);
  await workspace.refresh();
});
afterEach(() => vi.useRealTimers());

const settle = () => vi.advanceTimersByTimeAsync(2000);
const state = () => workspace.state.get();
const run = (id: CommandId) => getCommand(id).run(workspace);
const openText = () => state().document?.state.get().text;

/** What the tree shows, with directories ending in "/". */
function tree(directory = ''): string[] {
  return (state().directories.get(directory) ?? []).flatMap(({ name, kind }: Entry) => {
    const path = directory === '' ? name : `${directory}/${name}`;
    if (kind === 'file') return [path];
    return [`${path}/`, ...(state().expanded.has(path) ? tree(path) : [])];
  });
}

describe('opening', () => {
  it('saves the open file before switching', async () => {
    await workspace.open('a.html.pm');
    state().document?.edit('two');
    await workspace.open('b.txt');
    expect(api.files.get('a.html.pm')).toBe('two');
    expect(state().document?.path).toBe('b.txt');
  });

  it('stays on a file it cannot save', async () => {
    await workspace.open('a.html.pm');
    api.files.set('a.html.pm', 'theirs');
    state().document?.edit('mine');
    await workspace.open('b.txt');
    expect(state().document?.path).toBe('a.html.pm');
    expect(state().notice).toContain('a.html.pm');
  });

  it('forgets directories that are gone, without a fuss', async () => {
    await workspace.toggleDirectory('notes');
    await workspace.toggleDirectory('notes/old');
    api.directories.delete('notes/old');
    api.files.delete('notes/old/o.txt');
    await workspace.refresh();
    expect(tree()).toEqual(['notes/', 'notes/n.html.pm', 'a.html.pm', 'b.txt']);
    expect(state().notice).toBeNull();
  });
});

describe('creating', () => {
  it('starts in the directory of what is selected', async () => {
    void run('file.create');
    expect(state().prompt).toMatchObject({ path: '' });
    await workspace.open('notes/n.html.pm');
    void run('file.create');
    expect(state().prompt).toMatchObject({ path: 'notes/' });
    await workspace.toggleDirectory('notes/old');
    void run('directory.create');
    expect(state().prompt).toMatchObject({ path: 'notes/old/' });
  });

  it('makes a file, shows it in the tree and opens it', async () => {
    void run('file.create');
    await workspace.answer('notes/old/new.html.pm');
    expect(state().prompt).toBeNull();
    expect(tree()).toContain('notes/old/new.html.pm');
    expect(openText()).toBe('#lang pollen\n\n');
    void run('file.create');
    await workspace.answer('plain.txt');
    expect(openText()).toBe('');
  });

  it('makes a directory and selects it', async () => {
    void run('directory.create');
    await workspace.answer('notes/more');
    expect(tree()).toContain('notes/more/');
    expect(state().selected).toEqual({ path: 'notes/more', kind: 'directory' });
  });

  it('keeps asking when that fails', async () => {
    void run('file.create');
    await workspace.answer('b.txt');
    expect(state().prompt).toMatchObject({ kind: 'newFile', error: 'b.txt already exists' });
    expect(api.files.get('b.txt')).toBe('bee');
    await workspace.answer('c.txt');
    expect(state().prompt).toBeNull();
  });

  it('answers once when Enter is pressed twice', async () => {
    void run('file.create');
    await Promise.all([workspace.answer('c.txt'), workspace.answer('c.txt')]);
    expect(state().prompt).toBeNull();
    expect(state().document?.path).toBe('c.txt');
  });
});

describe('moving', () => {
  async function move(to: string) {
    void run('entry.move');
    await workspace.answer(to);
  }

  it('keeps the open document, saving it first', async () => {
    await workspace.open('a.html.pm');
    const { document } = state();
    document?.edit('two');
    await move('notes/z.html.pm');
    await settle();
    expect(state().document).toBe(document);
    expect(document?.path).toBe('notes/z.html.pm');
    expect(api.files.get('notes/z.html.pm')).toBe('two');
    expect(api.files.has('a.html.pm')).toBe(false);
    expect(api.builds.at(-1)?.path).toBe('notes/z.html.pm');
    expect(tree()).toContain('notes/z.html.pm');
  });

  it('holds back saves until the server has moved the file', async () => {
    await workspace.open('a.html.pm');
    const { document } = state();
    let release = () => {};
    api.gate = new Promise((resolve) => (release = resolve));
    void run('entry.move');
    const answered = workspace.answer('z.html.pm');
    await vi.advanceTimersByTimeAsync(0);
    document?.edit('typed during the move');
    await settle();
    expect(api.writes).toEqual([]);
    release();
    await answered;
    expect(api.files.get('z.html.pm')).toBe('typed during the move');
    expect(document?.state.get().save.kind).toBe('saved');
  });

  it('follows a directory above the open file, and leaves it expanded', async () => {
    await workspace.open('notes/old/o.txt');
    await workspace.toggleDirectory('notes/old');
    await workspace.toggleDirectory('notes');
    await move('texts');
    expect(state().document?.path).toBe('texts/old/o.txt');
    expect(tree()).toEqual(['texts/', 'texts/old/', 'texts/old/o.txt', 'texts/n.html.pm', 'a.html.pm', 'b.txt']);
    expect(state().selected?.path).toBe('texts');
  });

  it('notices when the new name makes it a Pollen document', async () => {
    await workspace.open('b.txt');
    await move('b.html.pm');
    await settle();
    expect(state().document?.state.get()).toMatchObject({ buildable: true, trace: { status: 'done' } });
    await move('b.txt');
    expect(state().document?.state.get()).toMatchObject({ buildable: false, trace: null, preview: null });
  });

  it('changes nothing if the name is taken', async () => {
    await workspace.open('a.html.pm');
    await move('b.txt');
    expect(state().prompt).toMatchObject({ kind: 'move', error: 'b.txt already exists' });
    expect(state().document?.path).toBe('a.html.pm');
    state().document?.edit('still saved');
    await settle();
    expect(api.files.get('a.html.pm')).toBe('still saved');
  });
});

describe('rendered files', () => {
  beforeEach(async () => {
    api.files.set('a.html', '<p>one</p>');
    await workspace.open('a.html.pm');
    await workspace.refresh();
  });

  it('go when their source is deleted or renamed, after saying so', async () => {
    void run('entry.move');
    expect(state().prompt).toMatchObject({ output: 'a.html' });
    await workspace.answer('z.html.pm');
    expect(tree()).toEqual(['notes/', 'b.txt', 'z.html.pm']);
    api.files.set('z.html', '<p>one</p>');
    await workspace.refresh();
    void run('entry.delete');
    expect(state().prompt).toMatchObject({ output: 'z.html' });
    await workspace.answer();
    expect(tree()).toEqual(['notes/', 'b.txt']);
  });

  it('stay if the setting is off', async () => {
    workspace.settings.update({ deleteOutput: false });
    void run('entry.delete');
    expect(state().prompt).toMatchObject({ output: null });
    await workspace.answer();
    expect(tree()).toEqual(['notes/', 'a.html', 'b.txt']);
  });
});

describe('deleting', () => {
  it('asks first', async () => {
    await workspace.open('a.html.pm');
    void run('entry.delete');
    expect(state().prompt).toEqual({ kind: 'delete', path: 'a.html.pm', entry: 'file', output: null, error: null });
    workspace.dismissPrompt();
    await settle();
    expect(api.files.has('a.html.pm')).toBe(true);
    expect(state().document?.path).toBe('a.html.pm');
  });

  it('closes the file, and an edit just before does not bring it back', async () => {
    await workspace.open('a.html.pm');
    state().document?.edit('not saved yet');
    void run('entry.delete');
    await workspace.answer();
    await settle();
    expect(api.files.has('a.html.pm')).toBe(false);
    expect(state()).toMatchObject({ document: null, selected: null, prompt: null, notice: null });
    expect(tree()).toEqual(['notes/', 'b.txt']);
  });

  it('deletes a directory with the open file in it', async () => {
    await workspace.open('notes/old/o.txt');
    await workspace.toggleDirectory('notes');
    void run('entry.delete');
    expect(state().prompt).toMatchObject({ kind: 'delete', entry: 'directory' });
    await workspace.answer();
    expect(state().document).toBeNull();
    expect([...api.files.keys()]).toEqual(['a.html.pm', 'b.txt']);
    expect(tree()).toEqual(['a.html.pm', 'b.txt']);
  });

  it('leaves other open files alone', async () => {
    await workspace.open('a.html.pm');
    await workspace.toggleDirectory('notes');
    void run('entry.delete');
    await workspace.answer();
    expect(state().document?.path).toBe('a.html.pm');
  });

  it('keeps the file open when that fails', async () => {
    await workspace.open('a.html.pm');
    void run('entry.delete');
    vi.spyOn(api, 'delete').mockRejectedValueOnce(new TypeError('fetch failed'));
    await workspace.answer();
    expect(state().prompt?.error).toContain('Cannot reach the server');
    expect(state().document?.path).toBe('a.html.pm');
  });
});

describe('watching', () => {
  /** Reports one change, then stays silent. */
  function report(change: { added?: string[]; removed?: string[]; modified?: string[] }) {
    api.changes = async function* () {
      yield { seq: 1, type: 'ready' };
      yield { seq: 2, type: 'changed', added: [], removed: [], modified: [], ...change };
      await new Promise(() => {});
    };
    void workspace.watch(new AbortController().signal);
    return settle();
  }

  it('shows files as they come and go', async () => {
    api.files.set('new.txt', '');
    await report({ added: ['new.txt'] });
    expect(tree()).toContain('new.txt');
  });

  it('catches up with what happened before it started', async () => {
    await workspace.open('b.txt');
    api.files.set('b.txt', 'theirs').set('new.txt', '');
    void workspace.watch(new AbortController().signal);
    await settle();
    expect(openText()).toBe('theirs');
    expect(tree()).toContain('new.txt');
  });

  it('builds again when what the document depends on changes, once', async () => {
    await workspace.open('notes/n.html.pm');
    await settle();
    expect(api.builds).toHaveLength(1);
    await report({ modified: ['b.txt', 'pollen.rkt', 'template.html.p'] });
    expect(api.builds).toHaveLength(2);
  });

  it('does not build for anything else', async () => {
    await workspace.open('a.html.pm');
    await settle();
    await report({ modified: ['a.html', 'notes/pollen.rkt', 'a.html.pm'] });
    expect(api.builds).toHaveLength(1);
  });

  it('does not build a template again because building wrote it', async () => {
    api.files.set('template.html.pm', '');
    await workspace.open('template.html.pm');
    await settle();
    await report({ modified: ['template.html', 'template.html.pm'] });
    expect(api.builds).toHaveLength(1);
  });

  it('lists only the directories that changed', async () => {
    await workspace.toggleDirectory('notes');
    await workspace.toggleDirectory('notes/old');
    api.directories.delete('notes/old');
    api.files.delete('notes/old/o.txt');
    const watching = report({ removed: ['notes/old', 'notes/old/o.txt'], added: ['closed/new.txt'] });
    const list = vi.spyOn(api, 'list');
    await watching;
    // All three because watching starts with that, then what changed
    expect(list.mock.calls.flat()).toEqual(['', 'notes', 'notes/old', 'notes']);
    expect(tree()).toEqual(['notes/', 'notes/n.html.pm', 'a.html.pm', 'b.txt']);
  });

  it('comes back after the server was gone, and stops when told', async () => {
    let connections = 0;
    // eslint-disable-next-line @typescript-eslint/require-await
    api.changes = async function* () {
      connections++;
      throw new TypeError('fetch failed');
    };
    const controller = new AbortController();
    const watching = workspace.watch(controller.signal);
    await vi.advanceTimersByTimeAsync(5000);
    expect(connections).toBe(3);
    expect(state().notice).toBeNull();
    controller.abort();
    await vi.advanceTimersByTimeAsync(5000);
    await watching;
    expect(connections).toBe(3);
  });
});
