import { beforeEach, describe, expect, it, vi } from 'vitest';
import type { TagDetails, TagSummary } from '../protocol/messages';
import { FakeApi } from './fakeApi';
import { draftOf, firstChoice, helpAt, nextStop, wordsToWrap, type Help, type HelpContext } from './help';
import { TagLibrary } from './library';
import { parse } from './parser';
import { ProjectSync } from './sync';
import { TagIndex } from './tags';

// What the server finds in projects is tested in rpc/index.rkt. Here: what the editor makes of it.

const setup = (commandChar = '◊') => ({ commandChar, polyTargets: ['html'] });

function tag(name: string, path: string | null, uses: number, scopes: string[], details: Partial<TagDetails> = {}): [string, TagSummary & { details: TagDetails }] {
  return [`${path ?? ''}#${name}`, {
    name, path, uses, scopes, version: '1', details: { files: 1, definition: null, forms: [], arguments: [], ...details },
  }];
}

const TAGS = [
  tag('link', 'conf/tags.rkt', 3, ['', 'at']),
  tag('margin', 'conf/tags.rkt', 0, ['', 'at', 'sicp']),
  tag('link', 'sicp/pollen.rkt', 1, ['sicp']),
  tag('em', null, 9, []),
  tag('code', 'sicp/pollen.rkt', 4, ['sicp'], {
    definition: {
      line: 2, note: null, source: '',
      params: [{ kind: 'keyword', name: '#:start', optional: true }, { kind: 'positional', name: 'file', optional: false }],
    },
    forms: [
      { key: '#:start body', arguments: ['#:start', 'file'], uses: 3, first: [], source: '◊code[#:start ";; y"]{2.scm}' },
      { key: 'body', arguments: ['file'], uses: 1, first: [], source: '◊code{3.scm}' },
    ],
    arguments: [
      { name: '#:start', optional: true, uses: 3, distinct: 2, values: [{ source: ';; x', kind: 'string', uses: 2 }, { source: ';; y', kind: 'string', uses: 1 }, { source: ' ', kind: 'string', uses: 1 }] },
      { name: 'file', optional: false, uses: 4, distinct: 40, values: [{ source: '1.scm', kind: 'body', uses: 1 }] },
    ],
  }),
];
const SETUPS = new Map([['', setup()], ['sicp', setup()], ['at', setup('@')]]);

describe('the index of tags', () => {
  const index = new TagIndex(new Map(TAGS), SETUPS);

  it('knows what a name means in each directory', () => {
    const ids = (name: string) => ['a.html.pm', 'sicp/deep/c.html.pm', 'at/x.html.pm'].map((path) => index.idFor(name, path));
    expect(ids('link')).toEqual(['conf/tags.rkt#link', 'sicp/pollen.rkt#link', 'conf/tags.rkt#link']);
    expect(ids('code')).toEqual(['#code', 'sicp/pollen.rkt#code', '#code']);
    expect(ids('em')).toEqual(['#em', '#em', '#em']);
    expect(index.lookUp('code', 'a.html.pm')).toBeUndefined();
  });

  it('lists the tags of a file, the most used first', () => {
    expect(index.tagsFor('a.html.pm').map(({ name }) => name)).toEqual(['em', 'link', 'margin']);
    expect(index.tagsFor('sicp/c.html.pm').map(({ name }) => name)).toEqual(['em', 'code', 'link', 'margin']);
  });

  it('knows where a tag can be used, without the directories in those', () => {
    expect(index.tags.map((one) => index.scopeOf(one))).toEqual([[], ['sicp'], [''], ['sicp'], ['']]);
  });

  it('knows the settings of each directory', () => {
    expect(['at/deep/p.html.pm', 'a.html.pm'].map((path) => index.setupFor(path).commandChar)).toEqual(['@', '◊']);
    expect(new TagIndex().setupFor('a.html.pm')).toEqual(setup());
    expect(index.outputsOf('at/p.poly.pm')).toEqual(['at/p.html']);
  });
});

let api: FakeApi;
let library: TagLibrary;
beforeEach(() => {
  api = new FakeApi();
  for (const [id, one] of TAGS) api.tagsById.set(id, one);
  library = new TagLibrary(api);
  follow();
});

/** As if the server had told of the tags again. */
function follow() {
  library.follow({
    ...new ProjectSync(api).state.get(), setups: SETUPS, tags: new Map(api.tagsById),
    server: { startedAt: 1, project: 'site', indexing: false, code: '', rendering: null },
  });
}

describe('the library', () => {
  const CODE = 'sicp/pollen.rkt#code';

  it('asks for all details at once, and only for those that it does not have', async () => {
    const tags = vi.spyOn(api, 'tags');
    await Promise.all([library.ask([{ id: CODE }, { id: '#em' }]), library.ask([{ id: CODE }]), library.ask([{ id: '#gone' }])]);
    await library.ask([{ id: CODE }]);
    expect(tags.mock.calls).toEqual([[[CODE, '#em']]]);
    expect(library.state.get().details.get(CODE)?.forms).toHaveLength(2);
  });

  it('asks again when they have changed, showing the last ones until then', async () => {
    await library.ask([{ id: CODE }]);
    const [, before] = TAGS[4] ?? [];
    if (!before) throw new Error();
    api.tagsById.set(CODE, { ...before, version: '2', details: { ...before.details, forms: [] } });
    follow();
    const asked = library.ask([{ id: CODE }]);
    expect(library.state.get().details.get(CODE)?.forms).toHaveLength(2);
    await asked;
    expect(library.state.get().details.get(CODE)?.forms).toHaveLength(0);
  });

  it('can ask again after there was no answer', async () => {
    vi.spyOn(api, 'tags').mockRejectedValueOnce(new Error('lost'));
    await library.ask([{ id: CODE }]);
    expect(library.state.get().details.size).toBe(0);
    await library.ask([{ id: CODE }]);
    expect(library.state.get().details.size).toBe(1);
  });

  it('stays the same while nothing changes', () => {
    const { index } = library.state.get();
    const { tags, setups } = new ProjectSync(api).state.get();
    const state = { ...new ProjectSync(api).state.get(), tags, setups };
    library.follow(state);
    const now = library.state.get().index;
    library.follow({ ...state });
    expect(now).not.toBe(index);
    expect(library.state.get().index).toBe(now);
  });
});

describe('help while typing', () => {
  const context = (path: string): HelpContext => ({
    commandChar: '◊', path, index: library.state.get().index, details: library.state.get().details,
    valuesOf: (id, argument, typed) => library.valuesOf(id, argument, typed),
  });
  /** "|" is the cursor. Two of them are a selection. Asks for what is missing, as the editor does. */
  async function help(marked: string, path = 'sicp/d.html.pm'): Promise<Help | null> {
    const [before = '', middle = '', after] = marked.split('|');
    const text = before + middle + (after ?? '');
    const look = () => helpAt(text, { from: before.length, to: before.length + (after === undefined ? 0 : middle.length) }, context(path));
    for (let round = 0; round < 2; round++) await library.ask(look().questions);
    expect(look().isComplete).toBe(true);
    return look().help;
  }
  const labels = async (marked: string, path?: string) => (await help(marked, path))?.suggestions.map(({ label }) => label);

  it('offers whole uses of the tags that this file can use, those in it first', async () => {
    expect(await labels('a ◊co|')).toEqual(['code[#:start ";; y"]{2.scm}', 'code{3.scm}']);
    expect(await labels('◊code[#:start "new"]{4.scm} ◊code["x"]{5.scm} ◊co|')).toEqual(['code[#:start "new"]{4.scm}', 'code{3.scm}', 'code["x"]{5.scm}']);
    expect(await labels('◊mar|', 'a.html.pm')).toEqual(['margin{}']);
    expect(await labels('no command|')).toBeUndefined();
  });

  it('keeps nested uses separate for each suggested tag', async () => {
    const offered = await labels('◊em{◊margin{inside}} ◊m|');
    expect(offered).toEqual(['margin{inside}', 'em{◊margin{inside}}']);
  });

  it('offers names before anything else is known', () => {
    const { help: found, isComplete } = helpAt('◊co', { from: 3, to: 3 }, context('sicp/d.html.pm'));
    expect(found?.suggestions).toMatchObject([{ label: 'code{}', count: 4 }]);
    expect(isComplete).toBe(false);
  });

  it('offers only the name when the arguments are there', async () => {
    expect(await labels('◊co|[#:start "x"]{y}')).toEqual(['code']);
  });

  it('offers the values that an argument has had, this file first, without blank ones', async () => {
    expect(await labels('◊code[#:start "|"]{a}')).toEqual([';; x', ';; y']);
    expect(await labels('◊code[#:start ";; y"]{} ◊code[#:start ";; z"]{} ◊code[#:start "|"]{a}')).toEqual([';; y', ';; z', ';; x']);
    expect(await labels('◊code[#:start ";; y|"]{a}')).toBeUndefined(); // written already
    expect(await labels('◊code[#:start "|;; y|"]{a}')).toEqual([';; y', ';; x']); // what is there stays first
    expect((await help('◊code[#:start "|"]{a}'))?.about).toMatchObject({ name: '#:start', optional: true, uses: 3 });
  });

  it('offers rare values once the start is typed', async () => {
    const values = vi.spyOn(api, 'values').mockResolvedValue([{ source: 'rare 7.scm', kind: 'body', uses: 1 }]);
    expect(await labels('◊code{|}')).toEqual(['1.scm']);
    expect(await labels('◊code{7|}')).toEqual(['rare 7.scm']);
    expect(await labels('◊code[#:start "x|"]{}')).toEqual([';; x']); // all are known
    expect(values.mock.calls).toEqual([['sicp/pollen.rkt#code', 'file', '7']]);
  });

  it('offers no prose', async () => {
    expect(await labels('◊link["x"]{lon|}', 'a.html.pm')).toBeUndefined();
  });

  it('offers keywords that are missing', async () => {
    expect(await labels('◊code[#|]{a}')).toEqual(['#:start']);
    expect(await labels('◊code[#:start "x" #:|]{a}')).toBeUndefined();
  });

  it('goes from value to value', async () => {
    const text = '◊code[#:start ";; x"]{4.scm} b';
    await library.ask([{ id: 'sicp/pollen.rkt#code' }]);
    expect(firstChoice(text, 5, context('sicp/d.html.pm'))).toEqual({ from: 15, to: 19 });
    expect(nextStop(text, 19, '◊')).toEqual({ from: 22, to: 27 });
    expect(nextStop(text, 27, '◊')).toEqual({ from: 28, to: 28 });
    expect(nextStop(text, 28, '◊')).toBeNull();
    expect(nextStop(text, 27, '◊', true)).toEqual({ from: 15, to: 19 });
  });

  it('shows a suggestion where it would go', async () => {
    const text = '😀 say ◊co';
    const found = await help(`${text}|`);
    const [first] = found?.suggestions ?? [];
    expect(found && first && draftOf(text, found, first, '◊')).toEqual({
      text: '😀 say ', example: { source: '◊code[#:start ";; y"]{2.scm}', at: 6, inline: true },
    });
  });

  it('goes around the words that are selected, but not around code', () => {
    const wrapped = (marked: string) => {
      const from = marked.indexOf('|');
      const to = marked.indexOf('|', from + 1) - 1;
      const text = marked.replaceAll('|', '');
      const words = wordsToWrap(text, parse(text), { from, to });
      return words && text.slice(words.from, words.to);
    };
    expect(wrapped('some |words |here')).toBe('words');
    expect(wrapped('◊em{|some| words}')).toBe('some');
    expect(wrapped('|◊em{some} words|')).toBe('◊em{some} words');
    expect(wrapped('some| |words')).toBeNull();
    expect(wrapped('◊link["|url|"]{text}')).toBeNull();
    expect(wrapped('◊(f |x|)')).toBeNull();
  });

  it('runs a name with the words that were there before it', async () => {
    const text = 'say ◊{a ◊em{few} words} now';
    const found = await help('say ◊|{a ◊em{few} words} now');
    const link = found?.suggestions.find(({ label }) => label === 'link');
    expect(found && link && draftOf(text, found, link, '◊')).toEqual({
      text: 'say  now', example: { source: '◊link{a ◊em{few} words}', at: 4, inline: true },
    });
  });
});
