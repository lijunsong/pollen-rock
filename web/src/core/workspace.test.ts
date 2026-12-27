import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import type { Entry } from '../protocol/messages';
import { getCommand, type CommandId } from './commands';
import { FakeApi } from './fakeApi';
import { NEW_KINDS, newEntry, type NewKind } from './newFile';
import { isMaximized, showsSideBar as sideBarIn, shownLayout, Workspace } from './workspace';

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
const showsSideBar = () => sideBarIn(state(), workspace.settings.get());
/** What is in front of the maximized text; undefined if it is not maximized. */
const inFront = () => isMaximized(state(), workspace.settings.get()) ? state().peek : undefined;
const run = (id: CommandId) => getCommand(id).run(workspace);
const create = (kind: NewKind['id'], directory: string, name: string) => {
  const found = NEW_KINDS.find(({ id }) => id === kind);
  if (!found) throw new Error(kind);
  void run('entry.create');
  return workspace.create(newEntry(found, directory, name, workspace.library.state.get().index));
};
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

describe('tabs', () => {
  const paths = () => state().tabs.map(({ path }) => path);

  it('keep files open, with what was typed', async () => {
    await workspace.open('a.html.pm');
    const first = state().document;
    await workspace.open('b.txt');
    await workspace.open('a.html.pm');
    expect(state().document).toBe(first);
    expect(paths()).toEqual(['a.html.pm', 'b.txt']);
  });

  it('show the one next to a closed one, which is saved', async () => {
    await workspace.open('a.html.pm');
    await workspace.open('b.txt');
    await workspace.open('notes/n.html.pm');
    await workspace.open('b.txt');
    state().document?.edit('two');
    await run('document.close');
    expect(api.files.get('b.txt')).toBe('two');
    expect(state().document?.path).toBe('notes/n.html.pm');
    await run('document.close');
    await run('document.close');
    expect(state()).toMatchObject({ tabs: [], document: null, page: null });
  });

  it('leave the last page visible beside a file without one', async () => {
    await workspace.open('a.html.pm');
    await workspace.open('b.txt');
    expect(state().page?.path).toBe('a.html.pm');
  });
});

describe('views', () => {
  const layout = () => shownLayout(state());

  it('starts with only the text, and goes back to it', async () => {
    await workspace.open('a.html.pm');
    expect(layout()).toBe('text');
    void run('view.both');
    expect(layout()).toBe('both');
    void run('view.page');
    expect(layout()).toBe('page');
    void run('view.page');
    expect(layout()).toBe('text');
  });

  it('has nothing beside the text without a page', async () => {
    workspace.setLayout('both');
    await workspace.open('b.txt');
    expect(layout()).toBe('text');
    expect(getCommand('view.both').isEnabled(workspace)).toBe(false);
  });

  it('shows the text of a file without a page of its own', async () => {
    await workspace.open('a.html.pm');
    workspace.setLayout('page');
    await workspace.open('b.txt');
    expect(layout()).toBe('both');
    expect(getCommand('view.page').isEnabled(workspace)).toBe(false);
    await workspace.open('a.html.pm');
    expect(layout()).toBe('page');
  });

  it('shows the text to go to a place in it', async () => {
    await workspace.open('a.html.pm');
    workspace.setLayout('page');
    await workspace.open('a.html.pm', { from: 1, to: 2 });
    expect(layout()).toBe('both');
  });

  it('goes from what is selected on the page to its place in the text', async () => {
    await workspace.open('a.html.pm');
    const { document } = state();
    document?.change({ from: 0, to: document.state.get().text.length, insert: 'One ◊em{two}' });
    document?.select(4);
    expect(getCommand('document.editSelected').isEnabled(workspace)).toBe(false); // it is in view already
    workspace.setLayout('page');
    expect(getCommand('document.editSelected').isEnabled(workspace)).toBe(true);
    await run('document.editSelected');
    expect(layout()).toBe('both');
    expect(document?.state.get().goal).toEqual({ from: 7, to: 7 });
  });

  it('goes back to the layout from another screen', async () => {
    await workspace.open('a.html.pm');
    void run('view.both');
    void run('view.server');
    void run('view.both');
    expect(state().screen).toBe('write');
    expect(layout()).toBe('both');
  });

  it('puts the side bar away for a page, and back as it was', async () => {
    await workspace.open('a.html.pm');
    expect(showsSideBar()).toBe(true);
    void run('view.both');
    expect(showsSideBar()).toBe(false);
    void run('view.sideBar');
    void run('view.both');
    void run('view.sideBar');
    expect(showsSideBar()).toBe(false);
    void run('view.both');
    expect(showsSideBar()).toBe(true);
    void run('view.sideBar');
    void run('view.tags');
    expect(showsSideBar()).toBe(true);
  });

  it('is calm while someone types, until they turn to something else', async () => {
    await workspace.open('a.html.pm');
    const changed = vi.fn();
    workspace.state.subscribe(changed);
    workspace.setCalm(true);
    workspace.setCalm(true);
    expect(changed).toHaveBeenCalledTimes(1);
    void run('view.sideBar'); // is there, but not to be seen
    expect(state().isCalm).toBe(false);
    expect(showsSideBar()).toBe(true);
    for (const id of ['view.sideBar', 'view.both', 'view.tags', 'view.server'] as const) {
      workspace.setCalm(true);
      void run(id);
      expect(state().isCalm).toBe(false);
    }
  });

  it('has room for one thing on a narrow screen', async () => {
    workspace.setNarrow(true);
    expect(showsSideBar()).toBe(true);
    await workspace.open('a.html.pm');
    expect(showsSideBar()).toBe(false);
    workspace.setLayout('both');
    expect(layout()).toBe('text');
    void run('view.sideBar');
    void run('view.page');
    expect(layout()).toBe('page');
    expect(showsSideBar()).toBe(false);
    void run('view.tags');
    expect(showsSideBar()).toBe(true);
    workspace.showTag('#em');
    expect(showsSideBar()).toBe(false);
    workspace.setNarrow(false);
    expect(showsSideBar()).toBe(true);
  });

  it('has nothing around a maximized text but what someone reaches for', async () => {
    await workspace.open('a.html.pm');
    void run('view.maximize');
    expect(showsSideBar()).toBe(false);
    expect(inFront()).toBeNull();
    workspace.peekAt('tabs');
    expect(inFront()).toBe('tabs');
    void run('view.sideBar');
    expect(inFront()).toBe('sideBar');
    void run('view.sideBar');
    expect(inFront()).toBeNull();

    workspace.peekAt('sideBar');
    workspace.setCalm(true); // typing
    expect(inFront()).toBeNull();
    void run('view.both');
    expect(layout()).toBe('both');
    expect(inFront()).toBeNull();

    // Other screens need the side bar and the tabs, and so does an empty one
    void run('view.tags');
    expect(inFront()).toBeUndefined();
    expect(showsSideBar()).toBe(true);
    void run('view.write');
    await workspace.open('a.html.pm');
    void run('view.maximize');
    expect(inFront()).toBeUndefined();
    expect(showsSideBar()).toBe(true);
  });

  it('puts away what covers a narrow maximized text once something is chosen', async () => {
    workspace.setNarrow(true);
    await workspace.open('a.html.pm');
    void run('view.maximize');
    workspace.peekAt('sideBar');
    await workspace.open('b.txt');
    expect(inFront()).toBeNull();
  });

  it('offers to focus on a paragraph only where there are some', async () => {
    const isOffered = () => getCommand('view.focus').isEnabled(workspace);
    expect(isOffered()).toBe(false);
    await workspace.open('a.html.pm');
    expect(isOffered()).toBe(true);
    workspace.setLayout('page');
    expect(isOffered()).toBe(false);
    workspace.setLayout('text');
    state().document?.edit('#lang racket\n'); // whatever its name says
    expect(isOffered()).toBe(false);
  });
});

describe('creating', () => {
  it('starts in the directory of what is selected', async () => {
    void run('entry.create');
    expect(state().dialog).toMatchObject({ kind: 'new', directory: '' });
    await workspace.open('notes/n.html.pm');
    void run('entry.create');
    expect(state().dialog).toMatchObject({ directory: 'notes' });
    await workspace.toggleDirectory('notes/old');
    void run('entry.create');
    expect(state().dialog).toMatchObject({ directory: 'notes/old' });
  });

  it('makes a file, shows it in the tree and opens it', async () => {
    workspace.toggleSection('sources');
    workspace.toggleSection('others');
    workspace.toggleSection('others');
    expect([...state().collapsed]).toEqual(['sources']);
    await create('markup', 'notes/old', 'new');
    expect(state().dialog).toBeNull();
    expect(tree()).toContain('notes/old/new.html.pm');
    expect(state().collapsed.size).toBe(0);
    expect(openText()).toBe('#lang pollen\n\n');
    await create('static', '', 'plain.txt');
    expect(openText()).toBe('');
  });

  it('makes a directory and selects it', async () => {
    await create('folder', 'notes', 'more');
    expect(tree()).toContain('notes/more/');
    expect(state().selected).toEqual({ path: 'notes/more', kind: 'directory' });
  });

  it('keeps asking when that fails', async () => {
    await create('static', '', 'b.txt');
    expect(state().dialog).toMatchObject({ kind: 'new', error: 'b.txt already exists' });
    expect(api.files.get('b.txt')).toBe('bee');
    await create('static', '', 'c.txt');
    expect(state().dialog).toBeNull();
  });

  it('makes one file when Enter is pressed twice', async () => {
    await Promise.all([create('static', '', 'c.txt'), create('static', '', 'c.txt')]);
    expect(state().document?.path).toBe('c.txt');
    expect(state().notice).toBeNull();
  });

  it('copies a file under a free name', async () => {
    await workspace.open('a.html.pm');
    state().document?.edit('two');
    await run('entry.duplicate');
    expect(api.files.get('a-copy.html.pm')).toBe('two');
    expect(state().document?.path).toBe('a-copy.html.pm');
    workspace.select({ path: 'a.html.pm', kind: 'file' });
    await run('entry.duplicate');
    expect(state().document?.path).toBe('a-copy2.html.pm');
  });
});

describe('moving', () => {
  async function move(to: string) {
    void run('entry.move');
    await workspace.moveTo(to);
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
    const answered = workspace.moveTo('z.html.pm');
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

  it('moves into a directory it is dropped on, unless there is one like it', async () => {
    await workspace.open('a.html.pm');
    await workspace.moveInto('a.html.pm', 'notes');
    expect(state().document?.path).toBe('notes/a.html.pm');
    await workspace.moveInto('notes', 'notes/old'); // makes no sense
    expect(tree()).toContain('notes/a.html.pm');
    api.files.set('a.html.pm', 'another');
    await workspace.moveInto('a.html.pm', 'notes');
    expect(state().notice).toBe('notes/a.html.pm already exists');
    expect(api.files.get('notes/a.html.pm')).toBe('one');
  });

  it('changes nothing if the name is taken', async () => {
    await workspace.open('a.html.pm');
    await move('b.txt');
    expect(state().dialog).toMatchObject({ kind: 'move', error: 'b.txt already exists' });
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
    expect(state().dialog).toMatchObject({ output: 'a.html' });
    await workspace.moveTo('z.html.pm');
    expect(tree()).toEqual(['notes/', 'b.txt', 'z.html.pm']);
    api.files.set('z.html', '<p>one</p>');
    await workspace.refresh();
    void run('entry.delete');
    expect(state().dialog).toMatchObject({ output: 'z.html' });
    await workspace.confirmDelete();
    expect(tree()).toEqual(['notes/', 'b.txt']);
  });

  it('stay if the setting is off', async () => {
    workspace.settings.update({ deleteOutput: false });
    void run('entry.delete');
    expect(state().dialog).toMatchObject({ output: null });
    await workspace.confirmDelete();
    expect(tree()).toEqual(['notes/', 'a.html', 'b.txt']);
  });
});

describe('deleting', () => {
  it('asks first', async () => {
    await workspace.open('a.html.pm');
    void run('entry.delete');
    expect(state().dialog).toEqual({ kind: 'delete', path: 'a.html.pm', entry: 'file', output: null, error: null });
    workspace.closeDialog();
    await settle();
    expect(api.files.has('a.html.pm')).toBe(true);
    expect(state().document?.path).toBe('a.html.pm');
  });

  it('closes the file, and an edit just before does not bring it back', async () => {
    await workspace.open('a.html.pm');
    state().document?.edit('not saved yet');
    void run('entry.delete');
    await workspace.confirmDelete();
    await settle();
    expect(api.files.has('a.html.pm')).toBe(false);
    expect(state()).toMatchObject({ document: null, selected: null, dialog: null, notice: null });
    expect(tree()).toEqual(['notes/', 'b.txt']);
  });

  it('deletes a directory with the open file in it', async () => {
    await workspace.open('notes/old/o.txt');
    await workspace.toggleDirectory('notes');
    void run('entry.delete');
    expect(state().dialog).toMatchObject({ kind: 'delete', entry: 'directory' });
    await workspace.confirmDelete();
    expect(state().document).toBeNull();
    expect([...api.files.keys()]).toEqual(['a.html.pm', 'b.txt']);
    expect(tree()).toEqual(['a.html.pm', 'b.txt']);
  });

  it('leaves other open files alone', async () => {
    await workspace.open('a.html.pm');
    await workspace.toggleDirectory('notes');
    void run('entry.delete');
    await workspace.confirmDelete();
    expect(state().document?.path).toBe('a.html.pm');
  });

  it('keeps the file open when that fails', async () => {
    await workspace.open('a.html.pm');
    void run('entry.delete');
    vi.spyOn(api, 'delete').mockRejectedValueOnce(new TypeError('fetch failed'));
    await workspace.confirmDelete();
    expect(state().dialog).toMatchObject({ error: expect.stringContaining('Cannot reach the server') as string });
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

  it('builds when a file that pollen.rkt requires changes, hidden tabs once they are shown', async () => {
    api.files.set('pollen.rkt', '(require "conf/tags.rkt")').set('conf/tags.rkt', '(define (x) 1)');
    await workspace.library.load();
    await workspace.open('a.html.pm');
    await workspace.open('notes/n.html.pm');
    await settle();
    expect(api.builds).toHaveLength(2);
    await report({ modified: ['conf/tags.rkt'] });
    expect(api.builds.slice(2).map(({ path }) => path)).toEqual(['notes/n.html.pm']);
    await workspace.open('a.html.pm');
    expect(api.builds.slice(3).map(({ path }) => path)).toEqual(['a.html.pm']);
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

  it('runs the page again once the cache is reset', async () => {
    await workspace.server.check();
    await workspace.open('a.html.pm');
    await settle();
    const before = api.builds.length;
    await run('server.reset');
    expect(api.cleaned).toBe(1);
    expect(api.builds.slice(before)).toMatchObject([{ path: 'a.html.pm' }]);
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
