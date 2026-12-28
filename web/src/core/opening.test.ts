import { describe, expect, it } from 'vitest';
import type { Beginning } from '../protocol/messages';
import { NEW_KINDS, newFileForm, type NewFileInput } from './newFile';
import { beginningWith, dayOf, openingOf, slug, type Opening } from './opening';
import { TagIndex } from './tags';

const TODAY = '2026-12-28';
const pages = (files: Beginning[], others: readonly string[] = []) => ({ files, names: [...files.map(({ name }) => name), ...others] });
const files = (...texts: string[]) => pages(texts.map((text, i) => ({ name: `${'abcde'.charAt(i)}.html.pm`, text: `#lang pollen\n\n${text}` })));
/** What a new file has, with "|" where one writes on. */
function begun(opening: Opening, named = ''): string {
  const { text, stops } = beginningWith(opening, named);
  const start = stops.find(({ from, to }) => from === to)?.from;
  return `${text.slice(0, start)}|${text.slice(start)}`;
}
const next = (...texts: string[]) => begun(openingOf(files(...texts), '◊', TODAY));

describe('a new file begins like most of the others', () => {
  it('with what differs left blank, the day of today, and what never differs', () => {
    expect(next(
      '◊title{One}\n◊date{2026-01-02}\n◊draft{}\n\nWords ◊em{here}',
      '◊title{Two}\n◊date{2025-01-02}\n◊draft{}\n\nWords',
    )).toBe(`◊title{|}\n◊date{${TODAY}}\n◊draft{}\n\n`);
  });

  it('with the tags before the first words, in their usual order', () => {
    expect(next('◊b{1}\n◊a{1}\n◊c{1} and\n◊d{1}', '◊a{2}\n◊b{2}\n\n◊em{Words} here', '◊a{3}\n◊b{3}\nWords\n◊d{1}')).toBe('◊a{|}\n◊b{}\n\n');
  });

  it('whatever comments there are, and however long a value is', () => {
    expect(next('◊; not this\n◊a{1}\n◊q{\nlong\n\ntext} ◊; the end of it\n◊;{◊no{x}}\n◊b{1}\n', '◊a{2}\n◊q{x}\n◊b{2}')).toBe('◊a{|}\n◊q{}\n◊b{}\n\n');
    expect(next('◊a{1}\n◊q{cut off', '◊a{2}\n◊q{x}')).toBe('◊a{|}\n◊q{}\n\n');
  });

  it('also with metas, and with code that is always the same', () => {
    expect(next(
      '◊(define-meta title "One")\n◊(define-meta published "2020-01-01")\n◊define-meta[tags]{a}\n◊(require "x.rkt")',
      '◊(define-meta title "Two")\n◊(define-meta published "2021-01-01")\n◊define-meta[tags]{b}\n◊(require "x.rkt")',
    )).toBe(`◊(define-meta title "|")\n◊(define-meta published "${TODAY}")\n◊define-meta[tags]{}\n◊(require "x.rkt")\n\n`);
  });

  it('written as most of them write it, and as the newest of those', () => {
    expect(next('◊a[1]{x}', '◊a[#:k "same" #:j "1"]{x}', '◊a[#:j "2" #:k "same"]{y}')).toBe('◊a[#:k "same" #:j "|"]{}\n\n');
  });

  it('in whichever way they write a meta', () => {
    expect(next('◊define-meta[title]{1}', '◊(define-meta title "2")', '◊(define-meta title "3")', 'Words', 'Words')).toBe('◊(define-meta title "|")\n\n');
  });

  it('so that one can go through what is to be filled in, and then to where the text goes', () => {
    const opening = openingOf(files('◊a{1}\n◊draft{}\n◊b[1]{x}', '◊a{2}\n◊draft{}\n◊b[2]{y}'), '◊', TODAY);
    expect(beginningWith(opening, '')).toEqual({
      text: '◊a{}\n◊draft{}\n◊b[]{}\n\n', stops: [3, 17, 19, 22].map((at) => ({ from: at, to: at })),
    });
  });

  it('unless there is nothing to learn from', () => {
    expect(next()).toBe('|');
    expect(next('◊a{1}')).toBe('|');
    expect(next('◊a{1}', 'Words', 'Words')).toBe('|');
  });

  it('and not with what begins the text, unless it is code', () => {
    expect(next('◊(define-meta a "1")\n\n◊(define-meta b "1")\n\n◊p{Some words.}', '◊(define-meta a "2")\n\n◊(define-meta b "2")\n\n◊p{Others.}'))
      .toBe('◊(define-meta a "|")\n◊(define-meta b "")\n\n');
  });

  it('with the next number where the others have that of their name', () => {
    const chapters = (...numbers: string[]) => pages(numbers.map((n) => ({ name: `${n}-chapter.poly.pm`, text: `◊(define-meta number "${String(Number(n))}")\n◊(define-meta title "On ${n}")` })));
    expect(begun(openingOf(chapters('10', '09', '08'), '◊', TODAY))).toBe('◊(define-meta number "11")\n◊(define-meta title "|")\n\n');
  });
});

describe('the name of a new file', () => {
  const named = (names: string[], texts: string[] = [], others: string[] = []) => openingOf(pages(names.map((name, i) => ({ name, text: texts[i] ?? '' })), others), '◊', TODAY);

  it('follows from what the others are named after, whatever that is called', () => {
    const opening = named(
      ['learning-erlang.html.pm', 'fibers.html.pm', 'x.html.pm'],
      ['◊date{2020-01-01}\n◊headline{Learning Erlang}\n', '◊date{2020-01-01}\n◊headline{About ◊em{fibers}}\n', '◊headline{Other}\n'],
    );
    expect(opening.naming).toMatchObject({ lead: { start: '' }, after: { label: '◊headline' }, separator: '-' });
    expect(begun(opening, 'New one')).toBe(`◊date{${TODAY}}\n◊headline{New one}\n\n|`);
    expect(begun(opening)).toBe(`◊date{${TODAY}}\n◊headline{|}\n\n`);
  });

  it('is written like the others', () => {
    const opening = named(['learning_erlang.html.pm', 'on_fibers.html.pm'], ['◊(define-meta title "Learning Erlang")', '◊(define-meta title "On Fibers")']);
    expect(opening.naming).toMatchObject({ separator: '_' });
    expect(begun(opening, 'Say "hi"')).toBe('◊(define-meta title "Say \\"hi\\"")\n\n|');
  });

  it.each([
    ['the day', ['2020-01-01.html.pm', '2020-01-02.html.pm', 'index.html.pm'], TODAY, true],
    ['the day and words', ['2020-01-01-one.html.pm', '2020-01-02-two.html.pm'], `${TODAY}-`, false],
    ['the next number and words', ['01-homes.poly.pm', '02-milkweed.poly.pm', '04-en-route.poly.pm', 'web.poly.pm'], '05-', false],
    ['the next number and what all have', ['10-chapter.poly.pm', '09-chapter.poly.pm', '08-chapter.poly.pm', 'preface.poly.pm'], '11-chapter', true],
    ['what all have and the next number', ['exercise5-9.html.pm', 'exercise5-10.html.pm', 'exercise5-7.html.pm'], 'exercise5-11', true],
    ['nothing, where numbers have gaps', ['1072.two-knights.html.pm', '1625.grid.html.pm', '2431.digits.html.pm'], '', false],
    ['nothing, where only few have a number', ['algo2026.html.pm', 'folly2019.html.pm', 'pollen.html.pm'], '', false],
  ])('starts with %s', (_, names, start, isWhole) => {
    expect(named(names).naming.lead).toMatchObject({ start, isWhole });
  });

  it('does not take the number of an older page', () => {
    expect(named(['chapter-2.html.pm', 'chapter-1.html.pm'], [], ['chapter-3.html.pm', 'other-9.html.pm']).naming.lead.start).toBe('chapter-4');
  });

  it('is left to people if nothing tells it', () => {
    expect(named(['a.html.pm', 'b.html.pm'], ['◊title{One}', '◊title{Two}']).naming.after).toBeNull();
    // A long text has every word in it
    const question = 'Exercise 5 asks to use the machine and to explain what happens when one does it again';
    expect(named(['exercise-5.html.pm', 'exercise-5b.html.pm'], [`◊q{${question}}`, `◊q{${question}, or 5b}`]).naming.after).toBeNull();
    // Nor is a file named after its number
    expect(named(['part-1.html.pm', 'part-3.html.pm'], ['◊n{1}', '◊n{3}']).naming.after).toBeNull();
  });

  it.each([
    ['Learning Erlang', 'learning-erlang'],
    ["  What's new? C++ & Café ", 'whats-new-c-cafe'],
    ['学习 Erlang', ''],
    ['练习 5.26', ''],
  ])('for %j is %j', (words, expected) => {
    expect(slug(words, '-')).toBe(expected);
  });
});

it('writes days as they are where someone is', () => {
  expect(dayOf(new Date(2026, 0, 2, 23, 59))).toBe('2026-01-02');
});

describe('the window for a new file', () => {
  const posts = [
    { name: 'one.html.pm', text: '◊title{One}\n◊tags{a}\n' },
    { name: 'two.html.pm', text: '◊title{Two}\n◊tags{b}\n' },
    { name: 'three.html.pm', text: '◊title{Three}\n◊tags{c}\n' },
  ];
  const kindNamed = (id: string) => NEW_KINDS.find((one) => one.id === id) ?? null;
  const form = (typed: string | null, input: Partial<NewFileInput> = {}, others = posts) => {
    const { kind, entry, ...rest } = newFileForm({ kind: null, directory: 'd', typed, isSuggested: true, ...input }, pages(others), new TagIndex(new Map(), new Map()), TODAY);
    return { ...rest, kind: kind.id, path: entry.path, text: entry.text };
  };

  it('makes the name from words, which are what files are named after', () => {
    expect(form('New one ')).toMatchObject({ path: 'd/new-one.html.pm', namedAfter: '◊title', beginning: '◊title{New one}\n◊tags{}\n\n', text: '#lang pollen\n\n◊title{New one}\n◊tags{}\n\n' });
    expect(form('学习')).toMatchObject({ path: 'd/学习.html.pm', beginning: '◊title{学习}\n◊tags{}\n\n' });
  });

  it('takes one word for both, since some titles are written small', () => {
    expect(form('kerning')).toMatchObject({ path: 'd/kerning.html.pm', beginning: '◊title{kerning}\n◊tags{}\n\n' });
    expect(form('')).toMatchObject({ path: 'd/name.html.pm', beginning: '◊title{}\n◊tags{}\n\n' });
  });

  it.each(['new-one', 'new_1'])('takes the name of a file as it is, such as %s', (name) => {
    expect(form(name)).toMatchObject({ path: `d/${name}.html.pm`, beginning: '◊title{}\n◊tags{}\n\n' });
  });

  it('takes any name as it is where files are not named after anything', () => {
    expect(form('New one', {}, [])).toMatchObject({ path: 'd/New one.html.pm', namedAfter: null, beginning: '' });
  });

  it('begins with nothing if someone wants no suggestion, but keeps the name', () => {
    expect(form('New one', { isSuggested: false })).toMatchObject({ namedAfter: null, path: 'd/new-one.html.pm', text: '#lang pollen\n\n' });
  });

  it('makes what the others are', () => {
    const others = ['01-one.poly.pmd', '02-two.poly.pmd', 'index.html.pm'].map((name, i) => ({ name, text: `◊title{${['One', 'Two', 'Home'][i] ?? ''}}` }));
    expect(form(null, {}, others)).toMatchObject({ kind: 'markdown', typed: '03-', isWhole: false });
    expect(form('03-Number three', {}, others)).toMatchObject({ path: 'd/03-number-three.poly.pmd', beginning: '◊title{Number three}\n\n' });
    expect(form('03-Number three', { kind: kindNamed('markup') }, others)).toMatchObject({ path: 'd/03-number-three.poly.pm' });
    expect(form('x.html', {}, others)).toMatchObject({ path: 'd/x.html.pmd' });
  });

  it('knows names with dots in them', () => {
    const others = ['1072.two-knights.html.pm', '1625.grid.html.pm', '2431.digits.html.pm'].map((name) => ({ name, text: '' }));
    expect(form('3000.towers', {}, others)).toMatchObject({ path: 'd/3000.towers.html.pm' });
  });

  it('goes by what the file will be, and not by what it was called', () => {
    expect(form('x.html.pm', { kind: kindNamed('static') }).beginning).not.toBe('');
    expect(form('x.css.pp')).toMatchObject({ path: 'd/x.css.pp', beginning: '', text: '#lang pollen\n\n' });
    expect(form('x.pm', { kind: kindNamed('folder') })).toMatchObject({ path: 'd/x.pm', beginning: '', text: null });
  });
});
