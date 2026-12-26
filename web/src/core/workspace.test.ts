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
    expect(state().notice).toMatchObject({ kind: 'error', message: expect.stringContaining('a.html.pm') as string });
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
    expect(state().prompt?.initial).toBe('');
    await workspace.open('notes/n.html.pm');
    void run('file.create');
    expect(state().prompt?.initial).toBe('notes/');
    await workspace.toggleDirectory('notes/old');
    void run('directory.create');
    expect(state().prompt?.initial).toBe('notes/old/');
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

describe('deleting', () => {
  it('does not close what was opened meanwhile', async () => {
    await workspace.open('a.html.pm');
    let release = () => {};
    api.gate = new Promise((resolve) => (release = resolve));
    const deleted = run('entry.trash');
    await workspace.open('b.txt');
    release();
    await deleted;
    expect(state().document?.path).toBe('b.txt');
  });

  it('closes the file, and undo brings back what was typed', async () => {
    await workspace.open('a.html.pm');
    state().document?.edit('not saved yet');
    await run('entry.trash');
    expect(state()).toMatchObject({ document: null, selected: null, notice: { kind: 'trashed', path: 'a.html.pm' } });
    expect(tree()).toEqual(['notes/', 'b.txt']);
    await run('entry.restore');
    expect(openText()).toBe('not saved yet');
    expect(tree()).toContain('a.html.pm');
    expect(state().notice).toBeNull();
  });

  it('can be undone after opening something else, which stays open', async () => {
    await workspace.open('notes/n.html.pm');
    await workspace.toggleDirectory('notes');
    await run('entry.trash');
    expect(state().document).toBeNull();
    await workspace.open('b.txt');
    await run('entry.restore');
    expect(tree()).toContain('notes/');
    expect(api.files.get('notes/n.html.pm')).toBe('note');
    expect(state().document?.path).toBe('b.txt');
  });

  it('leaves other open files alone', async () => {
    await workspace.open('a.html.pm');
    await workspace.toggleDirectory('notes');
    await run('entry.trash');
    expect(state().document?.path).toBe('a.html.pm');
  });

  it('refuses while there are changes it cannot save', async () => {
    await workspace.open('a.html.pm');
    api.files.set('a.html.pm', 'theirs');
    state().document?.edit('mine');
    await run('entry.trash');
    expect(api.files.get('a.html.pm')).toBe('theirs');
    expect(openText()).toBe('mine');
    expect(state().notice?.kind).toBe('error');
  });

  it('says where the file is if undo fails', async () => {
    await workspace.open('b.txt');
    await run('entry.trash');
    api.files.set('b.txt', 'a new one');
    await run('entry.restore');
    expect(api.files.get('b.txt')).toBe('a new one');
    expect(state().notice).toEqual({ kind: 'error', message: 'b.txt is still in .trash/b.txt: b.txt already exists' });
  });
});
