import { describe, expect, it, vi } from 'vitest';
import type { DocumentPreviewResult, Value } from '../protocol/messages';
import { DraftRunner, PreviewQueue } from './draft';
import { FakeApi } from './fakeApi';
import { find } from './find';
import { racketTokens, tokensOf } from './highlight';
import { hostFile, hostText } from './languages';
import { elementOfSpan, spanOfElement } from './match';
import { NEW_KINDS, newEntry } from './newFile';
import { onlyExample, withBase } from './page';
import { parse } from './parser';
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

describe('the language around commands', () => {
  it('is told by the name without what Pollen adds', () => {
    const paths = ['d/a.html.pm', 'index.ptree', 'd/a.css.pp', 'main_js.pp', 'template.html.p', 'a.html.pmd', 'pollen.rkt', 'Makefile.pp'];
    expect(paths.map(hostFile)).toEqual([null, null, 'a.css', 'main.js', 'template.html', 'a.html.md', 'pollen.rkt', 'Makefile']);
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
});

it('names new files by what they are for', () => {
  const paths = NEW_KINDS.map((kind) => newEntry(kind, 'd', 'x').path);
  expect(paths).toEqual(['d/x.html.pm', 'd/x.html.pmd', 'd/x.css.pp', 'd/x.js.pp', 'd/x.rkt', 'd/x.html.p', 'd/x']);
  const [page] = NEW_KINDS;
  expect(page && newEntry(page, '', 'notes.txt')).toEqual({ path: 'notes.txt', text: '', output: null });
  expect(page && newEntry(page, '', 'x').output).toBe('x.html');
});

describe('running drafts', () => {
  const params = (text: string) => ({ path: 'a.html.pm', text, example: { source: '', at: null, inline: false } });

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
    expect(api.previews.map(({ text }) => text)).toEqual(['ab']);
    answers[0]?.({ html: 'ab', value: null, error: null });
    await wait();
    expect(api.previews.map(({ text }) => text)).toEqual(['ab', 'abcd']);
    // Another one waits for its turn, and is given up before that comes
    const other = new DraftRunner(queue);
    other.show(params('x'));
    await wait();
    other.reset();
    draft.clear();
    answers[1]?.({ html: 'abcd', value: null, error: null });
    await wait();
    expect(draft.state.get()).toBeNull();
    expect(api.previews.map(({ text }) => text)).toEqual(['ab', 'abcd']);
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
    api.files.set('red.html.pm', '◊render-me{x}').set('notes.txt', '');
    const workspace = new Workspace(api);
    await workspace.start();
    const titles = (query: string) => find(workspace, query).map(({ group, title }) => `${group}: ${title}`);
    expect(titles('ren')).toEqual(['Commands: Render project', 'Commands: Rename or move', 'Tags: render-me'].filter((title) =>
      title !== 'Commands: Rename or move')); // nothing is selected
    expect(titles('note')).toEqual(['Files: notes.txt']);
    expect(titles('project render')).toEqual(['Commands: Render project']);
    expect(titles('')).toContain('Commands: Clean cache and restart');
  });
});
