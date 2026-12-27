import { describe, expect, it } from 'vitest';
import type { Form, GivenArgument, Param, TagDetails } from '../protocol/messages';
import { cellsOf, extentOf, firstOf, isSameUse, tableOf, titleOf, written } from './uses';

const PARAMS: Param[] = [
  { kind: 'keyword', name: '#:lang', optional: true },
  { kind: 'positional', name: 'path', optional: false },
];

const inFile = (source: string) => ({ path: 'a.html.pm', line: 3, source });
const form = (key: string, uses: number): Form => ({ key, uses, path: 'a.html.pm', source: '' });
const given = (name: string, uses: number, distinct = uses): GivenArgument => ({
  name, uses, distinct, optional: true, values: uses > 0 ? [{ source: 'scheme', kind: 'string', uses: 1 }] : [],
});

function details(args: GivenArgument[], forms: Form[] = [form('body', 1)]): TagDetails {
  return { files: 1, definition: { line: 1, note: null, source: '', params: PARAMS }, forms, arguments: args };
}

describe('the columns', () => {
  it('are the arguments that were given, in the order of the definition', () => {
    expect(tableOf(details([given('#:never', 0), given('#:id', 5), given('path', 9)]), 9).columns).toEqual(['#:id', 'path']);
  });

  it('leave out what would be the same in every row, or empty in all but one', () => {
    const table = tableOf(details([given('#:lang', 9, 1), given('#:once', 1), given('path', 9)]), 9);
    expect(table).toMatchObject({ columns: ['path'], constants: [{ name: '#:lang', source: '"scheme"' }] });
  });

  it('have all that is given in the only use', () => {
    expect(tableOf(details([given('#:lang', 1), given('path', 1)]), 1)).toMatchObject({ columns: ['#:lang', 'path'], constants: [] });
  });

  it('are the most common ones if there are many', () => {
    const many = ['a', 'b', 'c', 'd', 'e', 'f'].map((name, i) => given(`#:${name}`, 10 + i));
    expect(tableOf(details(many), 20).columns).toEqual(['#:c', '#:d', '#:e', '#:f']);
  });
});

it('orders the uses by arguments first, if there is more than one way', () => {
  const args = [given('path', 9)];
  expect(tableOf(details(args), 9).orders).toEqual([{ by: 'file' }, { by: 'value', argument: 'path' }]);
  expect(tableOf(details(args, [form('body', 8), form('', 1)]), 9).orders[0]).toEqual({ by: 'arguments' });
});

describe('the title of a form', () => {
  const all = details([given('#:lang', 9, 1), given('#:id', 3), given('#:once', 1), given('path', 9), given('text', 4)]);
  const title = (key: string, uses = 3, source = '') => titleOf(form(key, uses), all, tableOf(all, 9), source === '' ? undefined : cellsOf(inFile(source), '◊', PARAMS));

  it('says which arguments are given, as in the definition', () => {
    expect(title('#:lang argument')).toBe('With path only');
    expect(title('body')).toBe('With path only'); // by position, whichever way it is written
    expect(title('argument body')).toBe('With path and text');
    expect(title('#:id #:lang argument body')).toBe('With #:id, path and text');
    expect(title('')).toBe('Without arguments');
    expect(title('#:lang')).toBe('With #:lang only');
  });

  it('has the value of an argument without a column', () => {
    expect(title('#:lang #:once body', 1)).toBe('With #:once and path');
    expect(title('#:lang #:once body', 1, '◊code[#:lang "scheme" #:once "37"]{a}')).toBe('With #:once "37" and path');
  });
});

describe('the cells of a use', () => {
  const cells = (source: string, commandChar = '◊') => [...cellsOf(inFile(source), commandChar, PARAMS)].map(([name, cell]) => [name, written(cell)]);

  it('are what each argument was given', () => {
    expect(cells('◊code["a.scm" #:lang scheme]{see ◊em{it}}')).toEqual([['path', '"a.scm"'], ['#:lang', 'scheme'], ['text', 'see ◊em{it}']]);
    expect(cells('@code{}', '@')).toEqual([['path', '']]);
    expect(cells('◊code')).toEqual([]);
  });

  it('are also there when the end of a long use is missing', () => {
    expect(cells('◊code["a.scm"]{long…}')).toEqual([['path', '"a.scm"'], ['text', 'long…']]);
    expect(cells('◊code["a.scm" (list 1 2')[0]).toEqual(['path', '"a.scm"']);
    expect(cells('not a command')).toEqual([]);
  });
});

it('tells uses apart by where they are', () => {
  expect(isSameUse(inFile('◊a'), inFile('◊a'))).toBe(true);
  expect(isSameUse(inFile('◊a'), { ...inFile('◊a'), line: 4 })).toBe(false);
});

it('shows a few, then up to a hundred more at a time', () => {
  expect([firstOf(3, 8), firstOf(10, 8), firstOf(11, 8)]).toEqual([3, 10, 8]);
  expect(extentOf(8, 8)).toEqual({ shown: 8, next: null });
  expect(extentOf(108, 8)).toEqual({ shown: 8, next: { shown: 108, isAll: true } });
  expect(extentOf(109, 8)).toEqual({ shown: 8, next: { shown: 108, isAll: false } });
});
