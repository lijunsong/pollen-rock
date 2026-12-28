import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { FakeApi } from './fakeApi';
import { addressOf, isSamePlace, routeAt, routeOf, titleOf, type Route } from './route';
import { Workspace } from './workspace';

describe('addresses', () => {
  const START: Route = { screen: 'write', path: null, layout: 'text' };

  it('are easy to read, and lead back to what they are of', () => {
    const cases: [Route, string][] = [
      [START, '?screen=write'],
      [{ screen: 'write', path: 'notes/a.html.pm', layout: 'text' }, '?file=notes/a.html.pm'],
      [{ screen: 'write', path: 'a.html.pm', layout: 'both' }, '?file=a.html.pm&view=both'],
      [{ screen: 'write', path: 'a b+c&d=#%?é.pm', layout: 'page' }, '?file=a%20b%2Bc%26d%3D%23%25%3F%C3%A9.pm&view=page'],
      [{ screen: 'tags', tag: null }, '?screen=tags'],
      [{ screen: 'tags', tag: 'conf/tags.rkt#right-margin' }, '?screen=tags&tag=conf/tags.rkt%23right-margin'],
      [{ screen: 'server' }, '?screen=server'],
    ];
    for (const [route, address] of cases) {
      expect(addressOf(route)).toBe(address);
      expect(routeAt(address)).toEqual(route);
    }
  });

  it('have a title that starts with what is there', () => {
    const titles = ['', '?file=notes/a.html.pm&view=both', '?screen=tags&tag=x', '?screen=server'].map((address) => titleOf(routeAt(address)));
    expect(titles).toEqual(['Pollen Rock', 'a.html.pm – Pollen Rock', 'Tags – Pollen Rock', 'Project server – Pollen Rock']);
  });

  it('that make no sense lead to the start, and never out of the project', () => {
    const files = ['', '..', '../a', '/etc/hosts', 'a//b', 'a/', './a', 'a\\b', 'a%00'];
    for (const address of ['', '?', '?x=1', '?screen=no', '?%', ...files.map((file) => `?file=${file}`)]) expect(routeAt(address), address).toEqual(START);
    expect(routeAt('?file=a.pm&view=no')).toEqual({ screen: 'write', path: 'a.pm', layout: 'text' });
  });
});

describe('going to a route', () => {
  let api: FakeApi;
  let workspace: Workspace;
  let page: AbortController;
  beforeEach(async () => {
    vi.useFakeTimers();
    api = new FakeApi();
    api.directories.add('notes').add('notes/old');
    api.files.set('a.html.pm', 'one').set('b.txt', 'bee').set('notes/old/n.html.pm', 'note');
    workspace = new Workspace(api);
    page = new AbortController();
    void workspace.run(page.signal);
    await vi.advanceTimersByTimeAsync(0);
  });
  afterEach(() => {
    page.abort();
    vi.useRealTimers();
  });
  const state = () => workspace.state.get();
  /** Each address on the way, and whether it is another place than the one before. */
  function follow(): string[] {
    const seen: string[] = [];
    let last = state();
    workspace.state.subscribe(() => {
      const [before, now] = [addressOf(routeOf(last)), addressOf(routeOf(state()))];
      if (now !== before) seen.push(`${isSamePlace(last, state()) ? 'instead' : 'new'} ${now}`);
      last = state();
    });
    return seen;
  }

  it('shows a file as it was, and unfolds the list to it', async () => {
    const seen = follow();
    await workspace.go({ screen: 'write', path: 'notes/old/n.html.pm', layout: 'both' });
    expect(state()).toMatchObject({ screen: 'write', layout: 'both', opening: null, selected: { path: 'notes/old/n.html.pm' } });
    expect(state().document?.state.get().text).toBe('note');
    expect([...state().expanded]).toEqual(['notes', 'notes/old']);
    expect(seen).toEqual(['new ?file=notes/old/n.html.pm&view=both']); // and none on the way
  });

  it('shows a tag, the server and the start', async () => {
    await workspace.open('a.html.pm');
    await workspace.go({ screen: 'tags', tag: '#em' });
    expect(state()).toMatchObject({ screen: 'tags', tag: '#em' });
    await workspace.go({ screen: 'server' });
    expect(state().screen).toBe('server');
    await workspace.go({ screen: 'write', path: null, layout: 'text' });
    expect(state()).toMatchObject({ screen: 'write', document: null, tabs: [{ path: 'a.html.pm' }] });
  });

  it('is one step for each place, and none for how it looks', async () => {
    const seen = follow();
    await workspace.open('a.html.pm');
    workspace.setLayout('both');
    workspace.showTag('#em');
    await workspace.open('b.txt'); // never by way of the file that was open
    workspace.setLayout('text');
    expect(seen).toEqual([
      'new ?file=a.html.pm', 'instead ?file=a.html.pm&view=both', 'new ?screen=tags&tag=%23em',
      'new ?file=b.txt&view=both', 'instead ?file=b.txt',
    ]);
  });

  it('follows a file that is renamed', async () => {
    await workspace.open('b.txt');
    const seen = follow();
    workspace.askForMove();
    await workspace.moveTo('c.txt');
    expect(addressOf(routeOf(state()))).toBe('?file=c.txt');
    expect(seen.filter((step) => step.startsWith('new'))).toEqual([]);
  });

  it('stays at a file that cannot be saved', async () => {
    await workspace.open('a.html.pm');
    api.files.set('a.html.pm', 'theirs');
    state().document?.edit('mine');
    await workspace.open('b.txt');
    expect(routeOf(state())).toMatchObject({ path: 'a.html.pm' });
    expect(state().opening).toBeNull();
  });
});
