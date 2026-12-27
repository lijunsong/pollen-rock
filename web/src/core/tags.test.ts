import { beforeEach, describe, expect, it } from 'vitest';
import { FakeApi } from './fakeApi';
import { draftOf, firstChoice, helpAt, nextStop, type HelpContext } from './help';
import { TagLibrary } from './library';
import { argumentNames, valuesOf, type Tag } from './tags';

let api: FakeApi;
let library: TagLibrary;
beforeEach(async () => {
  api = new FakeApi();
  api.files
    .set('pollen.rkt', '#lang racket/base\n(require "conf/tags.rkt" pollen/tag)\n(define (root . xs) xs)\n(define (helper x) x)')
    .set('conf/tags.rkt', [
      '#lang racket/base',
      ';; Reference to',
      ';; another page',
      '(define (link url #:class [class "plain"] . xs)',
      '  `(a ,@xs))',
      '',
      "(define-tag-alias+provide margin 'div)",
      '(define pi 3)',
    ].join('\n'))
    .set('sicp/pollen.rkt', '(require "../conf/tags.rkt")\n(define-tag+provide (code #:start [start #f] file) 1)\n(define-tag+provide (link . xs) 1)')
    .set('a.html.pm', '◊link["one"]{x} ◊link["two" #:class "big"]{y} ◊em{plain} ◊define-meta[a]{b}')
    .set('b.html.pm', '◊link["one"]{longer text} ◊(link "racket") ◊link')
    .set('sicp/c.html.pm', '◊code[#:start ";; x"]{1.scm} ◊code[#:start ";; y"]{2.scm} ◊code{3.scm} ◊link{z}')
    .set('sicp/d.html.pm', '◊code[#:start ";; x"]{4.scm}');
  library = new TagLibrary(api);
  await library.load();
});

const index = () => library.state.get().index;

function tag(name: string, path: string): Tag {
  const found = index().lookUp(name, path);
  if (!found) throw new Error(`no ${name}`);
  return found;
}

describe('the index of tags', () => {
  it('reads definitions without running them', () => {
    expect(tag('link', 'a.html.pm').definition).toMatchObject({
      path: 'conf/tags.rkt',
      line: 4,
      note: 'Reference to another page',
      params: [
        { kind: 'positional', name: 'url', optional: false },
        { kind: 'keyword', name: '#:class', optional: true },
        { kind: 'rest', name: 'xs', optional: true },
      ],
    });
  });

  it('counts the uses of the definition that applies in each directory', () => {
    expect(tag('link', 'a.html.pm').uses).toHaveLength(3);
    expect(tag('link', 'sicp/c.html.pm').definition?.path).toBe('sicp/pollen.rkt');
    expect(tag('link', 'sicp/c.html.pm').uses).toHaveLength(1);
  });

  it('lists tags, but no helpers, constants or functions of Pollen', () => {
    expect(index().tags.map(({ name }) => name).sort()).toEqual(['code', 'em', 'link', 'link', 'margin']);
  });

  it('knows where a tag can be used', () => {
    const { definition } = tag('code', 'sicp/c.html.pm');
    expect(definition && index().scopeOf(definition)).toEqual(['sicp']);
    expect(index().tagsFor('a.html.pm').map(({ name }) => name)).not.toContain('code');
  });

  it('knows what a page depends on', () => {
    const affected = (path: string) => ['a.html.pm', 'sicp/c.html.pm'].filter((document) => index().affects(path, document));
    expect(affected('conf/tags.rkt')).toEqual(['a.html.pm', 'sicp/c.html.pm']);
    expect(affected('sicp/pollen.rkt')).toEqual(['sicp/c.html.pm']);
    expect(affected('template.html')).toEqual(['a.html.pm', 'sicp/c.html.pm']);
    expect(affected('other.rkt')).toEqual([]);
  });

  it('knows templates that a source names, with their own source or without', async () => {
    api.files
      .set('sicp/d.html.pm', '◊(define-meta template "../cover.html")').set('cover.html.p', '')
      .set('e.poly.pm', '◊(define-meta template (list "one.html.p" "two.ltx"))').set('one.html.p', '')
      .set('f.html.pm', '◊define-meta[template]{three.html}◊define-meta[title]{x.html}').set('x.html.p', '');
    await library.load();
    expect(['cover.html.p', 'cover.html', 'one.html.p', 'two.ltx', 'three.html', 'template.html', 'x.html.p', 'f.html.pm'].filter((path) => index().isTemplate(path)))
      .toEqual(['cover.html.p', 'cover.html', 'one.html.p', 'two.ltx', 'three.html', 'template.html']);
    expect(['sicp/d.html.pm', 'e.poly.pm', 'f.html.pm'].filter((document) => index().affects('cover.html.p', document))).toEqual(['sicp/d.html.pm']);
  });

  it('finds no tags in a source that is written in Racket', async () => {
    api.files.set('feed.xml.pp', '#lang racket/base\n(define s "◊em{x}")');
    await library.load();
    expect(tag('em', 'a.html.pm').uses.some(({ path }) => path === 'feed.xml.pp')).toBe(false);
  });

  it('groups uses that differ only in values', () => {
    expect(tag('link', 'a.html.pm').forms.map(({ uses, key }) => [key, uses.length])).toEqual([
      ['string body', 2], ['#:class string body', 1],
    ]);
  });

  it('collects the values of an argument, those of this file first', () => {
    const code = tag('code', 'sicp/c.html.pm');
    expect(valuesOf(code, '#:start').map(({ source, count }) => [source, count])).toEqual([[';; x', 2], [';; y', 1]]);
    expect(valuesOf(code, 'file', 'sicp/d.html.pm')[0]?.source).toBe('4.scm');
    expect(argumentNames(code)).toEqual([
      { name: '#:start', optional: true, uses: 3 }, { name: 'file', optional: false, uses: 4 },
    ]);
  });

  it('stays the same object while nothing changes', async () => {
    const before = index();
    await library.load();
    await library.follow({ added: [], removed: [], modified: ['a.html.pm'] });
    expect(index()).toBe(before);
  });

  it('knows the command character of each file, and where a tag can be tried', async () => {
    api.files.set('at/pollen.rkt', '(module setup racket/base (define command-char #\\@))\n(define (shout . xs) xs)');
    api.files.set('at/p.html.pm', '@em{x}');
    api.files.set('at/s.css.pp', '@em{x}');
    await library.load();
    expect(['at/p.html.pm', 'a.html.pm'].map((path) => index().setupFor(path).commandChar)).toEqual(['@', '◊']);
    const shout = tag('shout', 'at/p.html.pm');
    expect([undefined, 'at/s.css.pp', 'other.html.pm'].map((path) => index().pageFor(shout, path)))
      .toEqual(['at/p.html.pm', 'at/p.html.pm', 'other.html.pm']);
  });

  it('follows changes', async () => {
    api.files.set('b.html.pm', '◊margin{new}');
    api.files.delete('a.html.pm');
    await library.follow({ added: [], removed: ['a.html.pm'], modified: ['b.html.pm'] });
    expect(tag('margin', 'b.html.pm').uses).toHaveLength(1);
    expect(tag('link', 'b.html.pm').uses).toHaveLength(0);
  });

  it('reads the command character of each directory', async () => {
    api.files.set('at/pollen.rkt', '(module setup racket/base (define command-char #\\@))').set('at/x.html.pm', '@em{a} ◊em{b}');
    await library.load();
    expect(tag('em', 'at/x.html.pm').uses.map(({ source }) => source)).toEqual(['◊em{plain}', '@em{a}']);
  });
});

describe('help while typing', () => {
  const context = (path: string): HelpContext => ({ commandChar: '◊', index: index(), path });
  /** "|" is the cursor. Two of them are a selection. */
  function help(marked: string, path = 'sicp/d.html.pm') {
    const [before = '', middle = '', after] = marked.split('|');
    const text = before + middle + (after ?? '');
    return helpAt(text, { from: before.length, to: before.length + (after === undefined ? 0 : middle.length) }, context(path));
  }
  const labels = (marked: string, path?: string) => help(marked, path)?.suggestions.map(({ label }) => label);

  it('offers whole uses of the tags that this file can use, closest first', () => {
    expect(labels('a ◊co|')).toEqual(['code[#:start ";; x"]{4.scm}', 'code{3.scm}']);
    expect(labels('◊lin|', 'a.html.pm')?.[0]).toMatch(/^link\["/);
    expect(labels('◊mar|', 'a.html.pm')).toEqual(['margin{}']);
    expect(labels('no command|')).toBeUndefined();
  });

  it('offers only the name when the arguments are there', () => {
    expect(labels('◊co|[#:start "x"]{y}')).toEqual(['code']);
  });

  it('offers the values that an argument has had', () => {
    expect(labels('◊code[#:start "|"]{a}')).toEqual([';; x', ';; y']);
    expect(labels('◊code[#:start ";; y|"]{a}')).toBeUndefined(); // written already
    expect(labels('◊code[#:start "|;; y|"]{a}')).toEqual([';; y', ';; x']); // what is there stays first
    expect(help('◊code[#:start "|"]{a}')?.about).toEqual({ name: '#:start', optional: true, distinct: 2, uses: 3 });
  });

  it('leaves out blank values, which would be rows without a word', async () => {
    api.files.set('sicp/e.html.pm', '◊code[#:start ""]{5.scm} ◊code[#:start " "]{6.scm}');
    await library.load();
    expect(labels('◊code[#:start "|"]{a}')).toEqual([';; x', ';; y']);
  });

  it('offers file names, but no prose', () => {
    expect(labels('◊code{1|}')).toEqual(['1.scm']);
    expect(labels('◊link["x"]{lon|}', 'a.html.pm')).toBeUndefined();
  });

  it('offers keywords that are missing', () => {
    expect(labels('◊code[#|]{a}')).toEqual(['#:start']);
    expect(labels('◊code[#:start "x" #:|]{a}')).toBeUndefined();
  });

  it('goes from value to value', () => {
    const text = '◊code[#:start ";; x"]{4.scm} b';
    expect(firstChoice(text, 5, context('sicp/d.html.pm'))).toEqual({ from: 15, to: 19 });
    expect(nextStop(text, 19, '◊')).toEqual({ from: 22, to: 27 });
    expect(nextStop(text, 27, '◊')).toEqual({ from: 28, to: 28 });
    expect(nextStop(text, 28, '◊')).toBeNull();
    expect(nextStop(text, 27, '◊', true)).toEqual({ from: 15, to: 19 });
  });

  it('shows a suggestion where it would go', () => {
    const text = '😀 say ◊co';
    const found = helpAt(text, { from: text.length, to: text.length }, context('sicp/d.html.pm'));
    const [first] = found?.suggestions ?? [];
    expect(found && first && draftOf(text, found, first, '◊')).toEqual({
      text: '😀 say ', example: { source: '◊code[#:start ";; x"]{4.scm}', at: 6, inline: true },
    });
  });
});
