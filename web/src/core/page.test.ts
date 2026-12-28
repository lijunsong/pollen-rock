import { describe, expect, it, vi } from 'vitest';
import type { DocumentPreviewResult, Value } from '../protocol/messages';
import { DraftRunner, PreviewQueue } from './draft';
import { ApiError } from './errors';
import { FakeApi } from './fakeApi';
import { find } from './find';
import { racketTokens, tokensOf } from './highlight';
import { dialectOf, hostFile, hostText } from './languages';
import { editedAmong, elementOfSpan, newElements, spanOfElement } from './match';
import { NEW_KINDS, newEntry } from './newFile';
import { onlyExample, withBase } from './page';
import { parse } from './parser';
import { TagIndex } from './tags';
import type { Trace } from './trace';
import { Workspace } from './workspace';

describe('matching a page with its source', () => {
  const element = (tag: string, text: string): Value => ({
    kind: 'list',
    truncated: false,
    items: [
      { kind: 'symbol', text: tag },
      { kind: 'list', truncated: false, items: [] },
      { kind: 'string', text, truncated: false },
    ],
  });
  const call = (from: number, value: Value) => ({
    name: 'f', span: { from, to: from + 5 }, args: [], kwargs: [], outcome: { kind: 'returned' as const, values: [value] },
  });
  const trace: Trace = {
    text: '', status: 'done', truncated: false, error: null,
    calls: [call(20, element('em', 'same')), call(10, element('em', 'same')), call(30, element('h3', 'It\'s -- "here"'))],
  };
  const elements = [
    { tag: 'body', text: 'all of it' }, { tag: 'em', text: 'same' }, { tag: 'h3', text: 'It’s — “here”' }, { tag: 'em', text: 'same' },
  ];

  it('tells equal elements apart by their order, and forgives typography', () => {
    expect(spanOfElement(trace, elements, 1)?.from).toBe(10);
    expect(spanOfElement(trace, elements, 3)?.from).toBe(20);
    expect(spanOfElement(trace, elements, 2)?.from).toBe(30);
    expect(spanOfElement(trace, elements, 0)).toBeNull();
    expect(elementOfSpan(trace, elements, { from: 20, to: 25 })).toBe(3);
    expect(elementOfSpan(trace, elements, { from: 99, to: 104 })).toBeNull();
  });
});

it('matches what tags return as text in Markdown', () => {
  const texts = ['<mark class="x">a &amp; <b>b</b></mark>', '**c**', '*d*', '`e`', '[f](g)', 'h'];
  const trace: Trace = {
    text: '', status: 'done', truncated: false, error: null,
    calls: texts.map((text, from) => ({
      name: 'f', span: { from, to: from + 1 }, args: [], kwargs: [],
      outcome: { kind: 'returned', values: [{ kind: 'string', text, truncated: false }] },
    })),
  };
  const elements = [['mark', 'a & b'], ['strong', 'c'], ['em', 'd'], ['code', 'e'], ['a', 'f'], ['p', 'h']].map(([tag = '', text = '']) => ({ tag, text }));
  expect(elements.map((_, i) => spanOfElement(trace, elements, i)?.from)).toEqual([0, 1, 2, 3, 4, undefined]);
});

it('adds to the head of a page, wherever that is', () => {
  expect(withBase('<!doctype html><html><head lang="x"><title>', 'a b/c.html.pm')).toBe(
    '<!doctype html><html><head lang="x"><base href="/a%20b/"><title>',
  );
  expect(withBase('<!doctype html><p>', 'c.html.pm')).toBe('<!doctype html><base href="/"><p>');
  expect(withBase('<header>', 'c.html.pm')).toBe('<base href="/"><header>');
  expect(onlyExample('<head></head><p>')).toMatch(/^<head><style>[^<]*<\/style><\/head><p>$/);
});

describe('what is new on a page', () => {
  const page = (...paragraphs: string[]) => [
    { tag: 'main', text: paragraphs.join('') }, ...paragraphs.map((text) => ({ tag: 'p', text })),
  ];

  it('is what changed, and all that it is in', () => {
    expect(newElements(page('one', 'two', 'three'), page('one', 'two!', 'three'))).toEqual([0, 2]);
    expect(newElements(page('one', 'two', 'three'), page('one', 'two', 'and', 'three'))).toEqual([0, 3]);
  });

  it('is nothing when the page is the same, is another one, or was not there before', () => {
    expect(newElements(page('one', 'two'), page('one', 'two'))).toEqual([]);
    expect(newElements(page('one', 'two'), page('three', 'four'))).toEqual([]);
    expect(newElements([], page('one', 'two'))).toEqual([]);
  });
});

describe('what an edited paragraph became on the page', () => {
  const edited = (source: string, texts: string[]) => editedAmong(texts, `◊title{T}\n\n\n\nLast words`, `◊title{T}\n\n${source}\n\nLast words`);

  it('is what shares the most words with it, whatever its tags do', () => {
    expect(edited('◊em{Some} words, and more', ['Last words', 'some “words” and more.', 'Some words in a much longer text'])).toBe(1);
    expect(edited('这是第一段', ['另外一段', '这是第一段。', '完全不同'])).toBe(1);
  });

  it('is the heading, and not its entry in the table of contents before it', () => {
    expect(edited('◊section{A new name}', ['A new name', 'A new name'])).toBe(1);
  });

  it('is nothing if nothing changed, here or there', () => {
    expect(edited('text', [])).toBeNull();
    expect(editedAmong(['text'], 'text', 'text')).toBeNull();
  });
});

describe('the language around commands', () => {
  it('is told by the name without what Pollen adds', () => {
    const paths = ['d/a.html.pm', 'index.ptree', 'd/a.css.pp', 'main_js.pp', 'template.html.p', 'a.html.pmd', 'pollen.rkt', 'Makefile.pp'];
    expect(paths.map((path) => hostFile(path, dialectOf(path, '#lang pollen'))))
      .toEqual([null, null, 'a.css', 'main.js', 'template.html', 'a.html.md', 'pollen.rkt', 'Makefile']);
  });

  it('is told by the first line, if that says more than the name', () => {
    const dialects = (path: string) =>
      ['', 'pollen', 'pollen/markup', 'pollen/markdown', 'pollen/pre', 'racket/base', 'scribble/manual'].map((lang) => dialectOf(path, lang && `#lang ${lang}\n\nx`));
    expect(dialects('a.html.pm')).toEqual(['markup', 'markup', 'markup', 'markdown', 'preprocessor', 'racket', 'racket']);
    expect(dialects('feed.xml.pp')).toEqual(['preprocessor', 'preprocessor', 'markup', 'markdown', 'preprocessor', 'racket', 'racket']);
    expect(['template.html', 'cover.html.p', 'index.ptree', 'a.rkt', 'a.html'].map((path) => dialectOf(path, ''))).toEqual(['template', 'template', 'pagetree', 'racket', null]);
    expect(hostFile('feed.xml.pp', 'racket')).toBe('feed.xml.pp.rkt');
  });

  const host = (text: string, isProse = false) => {
    const result = hostText(text, parse(text).nodes, { isProse });
    expect(result).toHaveLength(text.length);
    return result;
  };

  it('sees names for values, bodies for commands around text, and nothing of the rest', () => {
    expect(host('#lang pollen\na: ◊(f "}" x);')).toBe('            \na: xxxxxxxxxx;');
    expect(host('◊when[x]{b { c: ◊d; }}')).toBe('         b { c: xx; } ');
    expect(host('a ◊;{no ◊b} c')).toBe('a           c');
    expect(host('◊(define a 1)\n◊(define-values (b) 2)◊(defined)')).toBe(`${' '.repeat(13)}\n${' '.repeat(22)}xxxxxxxxxx`);
    expect(host('w: ◊|w|px')).toBe('w: xxxxpx');
    expect(host('◊(f\n  ◊b{text})')).toBe('xxx\n           ');
    expect(host('◊a|{b |◊c{d} e}|')).toBe('    b     d  e  ');
  });

  it('does not take a command at the start of a line for an indent', () => {
    expect(host('◊mark{a} b\n ◊note{\n# c\n}', true)).toBe('xxxxx a  b\n       \n# c\n ');
  });
});

it('colours names, keywords and strings', () => {
  const colour = (text: string) => tokensOf(text, parse(text).nodes).map(({ from, to, kind }) => [text.slice(from, to), kind]);
  expect(colour('◊a[#:b "c"]{d ◊e{f}} ◊(define g "h") ◊;{i}')).toEqual([
    ['◊a', 'name'], ['#:b', 'keyword'], ['"c"', 'string'], ['◊e', 'name'],
    ['◊', 'name'], ['define', 'keyword'], ['"h"', 'string'], ['◊;{i}', 'comment'],
  ]);
  expect(colour('◊|a|b ◊|(f "c") ◊d{}|')).toEqual([['◊|a|', 'name'], ['◊', 'name'], ['"c"', 'string'], ['◊d', 'name']]);
  expect(racketTokens('(let ([x "a;b"]) x) ; c')).toHaveLength(3);
  expect(racketTokens('#| a "b\n(define |# "c"').map(({ kind }) => kind)).toEqual(['comment', 'string']);
});

it('names new files by what they are for', () => {
  const index = new TagIndex(new Map(), new Map([['at', { commandChar: '@', polyTargets: ['html', 'pdf'] }]]));
  const all = (name: string) => NEW_KINDS.map((kind) => newEntry(kind, 'd', name, index).path.slice(2));
  expect(all('x')).toEqual(['x.html.pm', 'x.html.pmd', 'x.pp', 'x.ptree', 'x.html.p', 'x.rkt', 'x', 'x']);
  expect(all('x.css')).toEqual(['x.css.pm', 'x.css.pmd', 'x.css.pp', 'x.css.ptree', 'x.css.p', 'x.css.rkt', 'x.css', 'x.css']);
  expect(new Set(all('x_html.pm'))).toEqual(new Set(['x_html.pm'])); // whoever types it all knows what they want
  const [markup, , , , template] = NEW_KINDS;
  if (!markup || !template) throw new Error('no kinds');
  expect(newEntry(markup, 'at', 'x.poly', index)).toMatchObject({ path: 'at/x.poly.pm', text: '#lang pollen\n\n', outputs: ['at/x.html', 'at/x.pdf'] });
  expect(newEntry(template, 'at', 'template', index).text).toContain('@(->html doc');
  expect(newEntry(template, '', 'template', index).text).toContain('◊(->html doc');
  expect(newEntry(template, '', 'template.ltx', index).text).toBe('');
});

describe('running drafts', () => {
  const page = { changesTo: (insert: string) => ({ baseVersion: '1', edit: { from: 0, to: 0, insert } }) };
  const params = (text: string) => ({ path: 'a.html.pm', text, example: { source: '', at: null, inline: false }, page });

  it('makes one request at a time, for the latest text only', async () => {
    vi.useFakeTimers();
    const api = new FakeApi();
    const answers: ((result: DocumentPreviewResult) => void)[] = [];
    api.onPreview = () => new Promise((resolve) => answers.push(resolve));
    const queue = new PreviewQueue(api);
    const draft = new DraftRunner(queue);
    const wait = () => vi.advanceTimersByTimeAsync(500);
    draft.show(params('a'));
    draft.show(params('ab'));
    await wait();
    draft.show(params('abc'));
    await wait();
    draft.show(params('abcd'));
    await wait();
    expect(api.previews.map(({ edit }) => edit?.insert)).toEqual(['ab']);
    answers[0]?.({ path: '', html: 'ab', value: null, error: null });
    await wait();
    expect(api.previews.map(({ edit }) => edit?.insert)).toEqual(['ab', 'abcd']);
    // Another one waits for its turn, and is given up before that comes
    const other = new DraftRunner(queue);
    other.show(params('x'));
    await wait();
    other.reset();
    draft.clear();
    answers[1]?.({ path: '', html: 'abcd', value: null, error: null });
    await wait();
    expect(draft.state.get()).toBeNull();
    expect(api.previews.map(({ edit }) => edit?.insert)).toEqual(['ab', 'abcd']);
    vi.useRealTimers();
  });

  it('tries again if the page was saved in the meantime', async () => {
    vi.useFakeTimers();
    const api = new FakeApi();
    vi.spyOn(api, 'preview').mockRejectedValueOnce(new ApiError('conflict', 'changed'));
    const draft = new DraftRunner(new PreviewQueue(api));
    draft.show(params('a'));
    await vi.advanceTimersByTimeAsync(500);
    expect(draft.state.get()?.result).toMatchObject({ html: 'a', error: null });
    vi.useRealTimers();
  });

  it('keeps what was accepted until the page has it', () => {
    const draft = new DraftRunner(new PreviewQueue(new FakeApi()));
    draft.show(params('a'));
    draft.built();
    expect(draft.state.get()).not.toBeNull();
    draft.keepUntilBuilt();
    draft.clear();
    expect(draft.state.get()).not.toBeNull();
    draft.built();
    expect(draft.state.get()).toBeNull();
  });
});

describe('finding', () => {
  it('looks through commands, files and tags', async () => {
    const api = new FakeApi();
    api.files.set('notes.txt', '');
    api.tagsById.set('#render-me', {
      name: 'render-me', path: null, uses: 1, scopes: [], version: '1', details: { files: 1, definition: null, forms: [], arguments: [] },
    });
    const workspace = new Workspace(api);
    const page = new AbortController();
    void workspace.run(page.signal);
    await vi.waitFor(() => { expect(workspace.server.state.get().status).toBe('running'); });
    const titles = (query: string) => find(workspace, query, ['deep/other notes.txt']).map(({ group, title }) => `${group}: ${title}`);
    // Not "Rename or move", as nothing is selected
    expect(titles('ren')).toEqual(['Commands: Render project', 'Commands: Reset cache and render project', 'Tags: render-me']);
    expect(titles('note')).toEqual(['Files: notes.txt', 'Files: other notes.txt']);
    expect(titles('deep/o')).toEqual(['Files: other notes.txt']);
    expect(titles('deep notes')).toEqual(['Files: other notes.txt']);
    expect(titles('project render')).toEqual(['Commands: Render project', 'Commands: Reset cache and render project']);
    expect(titles('')).toContain('Commands: Reset cache and restart');
    page.abort();
  });
});
