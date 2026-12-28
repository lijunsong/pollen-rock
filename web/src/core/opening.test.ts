import { describe, expect, it } from 'vitest';
import { NEW_KINDS, newFileForm, type NewFileInput } from './newFile';
import { beginningWith, dayOf, openingOf, slug, type Opening } from './opening';
import { TagIndex } from './tags';

const TODAY = '2026-12-28';
const files = (...texts: string[]) => texts.map((text, i) => ({ name: `file ${String(i)}.html.pm`, text: `#lang pollen\n\n${text}` }));
const usual = ({ tags }: Opening) => tags.filter(({ isUsual }) => isUsual);
/** What a new file has, with "|" where one writes on. */
function begun(opening: Opening, named = ''): string {
  const { text, stops } = beginningWith(usual(opening), opening.naming, named);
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
    expect(beginningWith(usual(opening), null, '')).toEqual({
      text: '◊a{}\n◊draft{}\n◊b[]{}\n\n', stops: [3, 17, 19, 22].map((at) => ({ from: at, to: at })),
    });
  });

  it('unless there is nothing to learn from', () => {
    expect(next()).toBe('|');
    expect(next('◊a{1}')).toBe('|');
    expect(next('◊a{1}', 'Words', 'Words')).toBe('|');
  });

  it('and what only some have is offered', () => {
    const opening = openingOf(files('◊a{1}\n◊b{1}\n◊c{1}', '◊a{2}\n◊b{2}', '◊a{3}', '◊a{4}', '◊a{5}'), '◊', TODAY);
    expect(opening.tags.map(({ key, isUsual }) => [key, isUsual])).toEqual([['a', true], ['b', false]]);
    expect(beginningWith(opening.tags.filter(({ isUsual }) => !isUsual), opening.naming, '').text).toBe('◊b{}\n\n');
  });
});

describe('the name of a new file', () => {
  const named = (names: string[], texts: string[]) => openingOf(names.map((name, i) => ({ name, text: texts[i] ?? '' })), '◊', TODAY);

  it('follows from what the others are named after, whatever that is called', () => {
    const opening = named(
      ['learning-erlang.html.pm', 'fibers.html.pm', 'x.html.pm'],
      ['◊date{2020-01-01}\n◊headline{Learning Erlang}\n', '◊date{2020-01-01}\n◊headline{About ◊em{fibers}}\n', '◊headline{Other}\n'],
    );
    expect(opening.naming).toMatchObject({ kind: 'blank', tag: { key: 'headline' }, separator: '-' });
    expect(begun(opening, 'New one')).toBe(`◊date{${TODAY}}\n◊headline{New one}\n\n|`);
    expect(begun(opening)).toBe(`◊date{${TODAY}}\n◊headline{|}\n\n`);
  });

  it('is written like the others', () => {
    const opening = named(['learning_erlang.html.pm', 'on_fibers.html.pm'], ['◊(define-meta title "Learning Erlang")', '◊(define-meta title "On Fibers")']);
    expect(opening.naming).toMatchObject({ separator: '_' });
    expect(begun(opening, 'Say "hi"')).toBe('◊(define-meta title "Say \\"hi\\"")\n\n|');
  });

  it('is the day if the others are days', () => {
    expect(named(['2020-01-01.html.pm', '2020-01-02.html.pm', 'index.html.pm'], []).naming).toEqual({ kind: 'today', name: TODAY });
  });

  it('is left to people if nothing tells it', () => {
    expect(named(['a.html.pm', 'b.html.pm'], ['◊title{One}', '◊title{Two}']).naming).toBeNull();
    // A long text has every word in it
    const question = 'Exercise 5 asks to use the machine and to explain what happens when one does it again';
    expect(named(['exercise-5.html.pm', 'exercise-5b.html.pm'], [`◊q{${question}}`, `◊q{${question}, or 5b}`]).naming).toBeNull();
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
    { name: 'one.html.pm', text: '◊title{One}\n◊tags{a}\n◊extra{1}\n' },
    { name: 'two.html.pm', text: '◊title{Two}\n◊tags{b}\n◊extra{2}\n' },
    { name: 'three.html.pm', text: '◊title{Three}\n◊tags{c}\n' },
    { name: 'four.html.pm', text: '◊title{Four}\n◊tags{d}\n' },
  ];
  const form = (id: string, input: Partial<NewFileInput> = {}) => {
    const kind = NEW_KINDS.find((one) => one.id === id);
    if (!kind) throw new Error(id);
    const { name, offered, entry } = newFileForm(
      { kind, directory: 'd', name: null, named: '', choices: new Map(), ...input }, posts, new TagIndex(new Map(), new Map()), TODAY);
    return { name, offered: offered.map(({ tag, isChosen }) => [tag.key, isChosen]), path: entry.path, text: entry.text };
  };

  it('asks what files are named after, and offers the rest', () => {
    expect(form('markup', { named: 'New one ' })).toEqual({
      name: 'new-one', offered: [['tags', true], ['extra', false]], path: 'd/new-one.html.pm', text: '#lang pollen\n\n◊title{New one}\n◊tags{}\n\n',
    });
  });

  it('does what someone chose instead', () => {
    expect(form('markdown', { named: 'New', name: 'other', choices: new Map([['tags', false], ['extra', true]]) })).toMatchObject({
      name: 'other', path: 'd/other.html.pmd', text: '#lang pollen\n\n◊title{New}\n◊extra{}\n\n',
    });
  });

  it('goes by what the file will be, and not by what it was called', () => {
    expect(form('static', { name: 'x.html.pm' }).offered).toHaveLength(2);
    expect(form('markup', { name: 'x.css.pp', named: 'New' })).toEqual({ name: 'x.css.pp', offered: [], path: 'd/x.css.pp', text: '#lang pollen\n\n' });
    expect(form('folder', { name: 'x.pm' })).toEqual({ name: 'x.pm', offered: [], path: 'd/x.pm', text: null });
  });
});
