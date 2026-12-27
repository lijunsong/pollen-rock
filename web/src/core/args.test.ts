import { describe, expect, it } from 'vitest';
import type { Param } from '../protocol/messages';
import { argumentsOf, fieldsOf, formKeyOf, setField, strayKeywords } from './args';
import { allCommands, parse } from './parser';
import { applyChange } from './positions';

const PARAMS: Param[] = [
  { kind: 'keyword', name: '#:id', optional: true },
  { kind: 'keyword', name: '#:lang', optional: true },
  { kind: 'positional', name: 'path', optional: false },
];

function commandIn(text: string) {
  const [command] = allCommands(parse(text).nodes);
  if (!command) throw new Error('no command');
  return command;
}

const fields = (text: string, params = PARAMS) => fieldsOf(text, commandIn(text), params);

function set(text: string, name: string, value: string): string {
  const command = commandIn(text);
  const field = fieldsOf(text, command, PARAMS).find((one) => one.name === name);
  if (!field) throw new Error(`no ${name}`);
  return applyChange(text, setField(text, command, field, value));
}

describe('fields', () => {
  it('are named by the definition, and include what was left out', () => {
    expect(fields('◊code[#:lang "scheme"]{a.scm}').map(({ name, kind, value }) => [name, kind, value])).toEqual([
      ['#:id', 'string', null], ['#:lang', 'string', 'scheme'], ['path', 'body', 'a.scm'],
    ]);
  });

  it('do without a definition', () => {
    expect(fields('◊a["x\\"y" (f 1)]{z}', []).map(({ name, value }) => [name, value])).toEqual([
      ['argument 1', 'x"y'], ['argument 2', '(f 1)'], ['text', 'z'],
    ]);
  });

  it('know which recorded argument is theirs', () => {
    expect(fields('◊code[#:lang x]{a}').map(({ name, position }) => [name, position])).toEqual([
      ['#:id', null], ['#:lang', null], ['path', 0],
    ]);
  });
});

describe('changing a field', () => {
  it.each([
    ['◊code[#:lang "a"]{p}', '#:lang', 'say "b"', '◊code[#:lang "say \\"b\\""]{p}'],
    ['◊code[#:lang "a"]{p}', 'path', 'q ◊em{r}', '◊code[#:lang "a"]{q ◊em{r}}'],
    ['◊code{p}', '#:id', 'x', '◊code[#:id "x"]{p}'],
    ['◊code[]{p}', '#:id', 'x', '◊code[#:id "x"]{p}'],
    ['◊code[#:lang "a"]{p}', '#:id', 'x', '◊code[#:lang "a" #:id "x"]{p}'],
    ['◊code[#:lang "a"]{p}', '#:id', '3', '◊code[#:lang "a" #:id 3]{p}'],
    ['◊code[#:lang "a"]{p}', '#:lang', '', '◊code{p}'],
    ['◊code[#:lang "a" #:id "b"]{p}', '#:lang', '', '◊code[#:id "b"]{p}'],
    ['◊code[#:lang "a" #:id "b"]{p}', '#:id', '', '◊code[#:lang "a"]{p}'],
  ])('%s: %s = %s', (text, name, value, expected) => {
    expect(set(text, name, value)).toBe(expected);
  });
});

it('finds keywords that a definition does not have', () => {
  const text = '◊code[#:lang "a" #:start-line "3"]{p}';
  const args = argumentsOf(text, commandIn(text));
  expect(strayKeywords(args, PARAMS)).toEqual(['#:start-line']);
  expect(strayKeywords(args, [])).toEqual([]);
});

describe('the form of a use', () => {
  const formOf = (text: string) => formKeyOf(argumentsOf(text, commandIn(text)));

  it('is which arguments are given, not how each is written', () => {
    for (const url of ['"u"', 'home', '◊home', '42']) expect(formOf(`◊link[${url}]{a}`)).toBe('argument body');
    expect(formOf('◊link["u" "v"]{a}')).toBe('argument argument body');
    expect(formOf('◊link["u"]')).toBe('argument');
    expect(formOf('◊link{a}')).toBe('body');
    expect(formOf('◊link[#:id "x" #:class c]{a}')).toBe('#:class #:id body');
  });
});
