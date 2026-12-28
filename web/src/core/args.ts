import type { Param } from '../protocol/messages';
import { expressions, type Command, type Datum } from './parser';
import { read, type Change, type Span } from './positions';

/** What a command was given, as it is written in the document. */
export interface Argument {
  /** "#:class" if it was given by keyword. */
  readonly keyword: string | null;
  readonly kind: 'string' | 'code' | 'body';
  /** The string, code or text itself, without quotes or braces. */
  readonly span: Span;
}

const BODY = 'text';

/** Whether an argument with this name is given by keyword. */
export function isNamed(name: string): boolean {
  return name.startsWith('#:');
}

export function argumentsOf(text: string, command: Command): Argument[] {
  const found = given(text, command.datums ?? []);
  if (command.body) found.push({ keyword: null, kind: 'body', span: command.body.content });
  return found;
}

/** What a command calls. Also of ◊(f "x"), of which `argumentsOf` tells nothing since it can be any code. */
export function callOf(text: string, command: Command): { readonly name: string; readonly args: Argument[]; readonly isCode: boolean } | null {
  if (!command.head) return null;
  if (text[command.head.from] !== '(') return { name: read(text, command.head), args: argumentsOf(text, command), isCode: false };
  const [name, ...datums] = expressions(text, command.head);
  return name ? { name: read(text, name), args: given(text, datums), isCode: true } : null;
}

function given(text: string, datums: readonly Datum[]): Argument[] {
  const found: Argument[] = [];
  let keyword: string | null = null;
  for (const datum of datums) {
    const source = text.slice(datum.from, datum.to);
    if (isNamed(source)) {
      keyword = source;
      continue;
    }
    const isString = source.startsWith('"');
    const closed = isString && source.length > 1 && source.endsWith('"');
    found.push({
      keyword,
      kind: isString ? 'string' : 'code',
      span: isString ? { from: datum.from + 1, to: closed ? datum.to - 1 : datum.to } : datum,
    });
    keyword = null;
  }
  return found;
}

/** The names of arguments, as far as the definition tells. */
export function namesOf(args: readonly Pick<Argument, 'keyword' | 'kind'>[], params: readonly Param[]): string[] {
  const positional = params.filter((param) => param.kind === 'positional');
  let next = 0;
  return args.map(({ keyword, kind }) => {
    if (keyword !== null) return keyword;
    const name = positional[next++]?.name;
    return name ?? (kind === 'body' ? BODY : `argument ${String(next)}`);
  });
}

/** The `key` of the Form in the protocol that a use has: the same for uses that give the same arguments,
 * whatever their values. Whether one is a string or code makes no difference. `form-key` in index.rkt does the same. */
export function formKeyOf(args: readonly Pick<Argument, 'keyword' | 'kind'>[]): string {
  const keywords = args.flatMap(({ keyword }) => keyword ?? []).sort();
  return [...keywords, ...args.filter(({ keyword }) => keyword === null).map(({ kind }) => (kind === 'body' ? 'body' : 'argument'))].join(' ');
}

/** One input of the form that shows a command. */
export interface Field {
  readonly name: string;
  readonly kind: Argument['kind'];
  /** What the input shows. Null if the argument was left out. */
  readonly value: string | null;
  /** Its place among all arguments given by position, from 0. Null if by keyword or left out. */
  readonly position: number | null;
  readonly optional: boolean;
  /** Where it is written, or null if it was left out. */
  readonly argument: Argument | null;
}

/** The arguments of a command, and those it could have been given. */
export function fieldsOf(text: string, command: Command, params: readonly Param[] = []): Field[] {
  const args = argumentsOf(text, command);
  const names = namesOf(args, params);
  let position = 0;
  const given = args.map((argument, i): Field => {
    const name = names[i] ?? '';
    const source = text.slice(argument.span.from, argument.span.to);
    return {
      name,
      kind: argument.kind,
      value: argument.kind === 'string' ? unescape(source) : source,
      position: argument.keyword === null ? position++ : null,
      optional: params.find((param) => param.name === name)?.optional ?? false,
      argument,
    };
  });
  const missing = params
    .filter((param) => param.kind === 'keyword' && !names.includes(param.name))
    .map(({ name, optional }): Field => ({ name, kind: 'string', value: null, position: null, optional, argument: null }));
  // In the order of the definition, so that a field stays in place while it is filled in
  const order = (field: Field) => {
    const index = params.findIndex((param) => param.kind === 'keyword' && param.name === field.name);
    return index < 0 ? params.length : index;
  };
  return [...given, ...missing].sort((a, b) => order(a) - order(b));
}

/** The change to the document that gives a field another value. */
export function setField(text: string, command: Command, field: Field, value: string): Change {
  const { argument } = field;
  if (!argument) {
    const at = command.datums ? endOfDatums(command) : (command.head?.to ?? command.to);
    const given = `${field.name} ${asDatum(value)}`;
    if (!command.datums) return { from: at, to: at, insert: `[${given}]` };
    return { from: at, to: at, insert: command.datums.length > 0 ? ` ${given}` : given };
  }
  if (value === '' && field.optional && argument.keyword !== null) return removal(text, command, argument);
  const { from, to } = argument.span;
  return { from, to, insert: asWritten(argument.kind, value) };
}

/** Takes out a keyword with its value, and brackets that would be left empty. */
function removal(text: string, command: Command, argument: Argument): Change {
  const datums = command.datums ?? [];
  const index = datums.findIndex((datum) => datum.from <= argument.span.from && argument.span.to <= datum.to);
  const keyword = datums[index - 1];
  const value = datums[index];
  if (!keyword || !value) return { from: argument.span.from, to: argument.span.to, insert: '' };
  if (datums.length === 2) {
    return { from: text.lastIndexOf('[', keyword.from), to: text.indexOf(']', value.to) + 1, insert: '' };
  }
  const before = datums[index - 2];
  const after = datums[index + 1];
  return before
    ? { from: before.to, to: value.to, insert: '' }
    : { from: keyword.from, to: after?.from ?? value.to, insert: '' };
}

function endOfDatums(command: Command): number {
  return command.datums?.at(-1)?.to ?? (command.head?.to ?? command.from) + 1;
}

/** Numbers, lists, quoted data and commands are code. Everything else is meant as a string. */
function asDatum(value: string): string {
  return /^(?:-?\d+(?:\.\d+)?|#[tf]|['`(◊].*)$/s.test(value) ? value : `"${escape(value)}"`;
}

export function asWritten(kind: Argument['kind'], value: string): string {
  return kind === 'string' ? escape(value) : value;
}

function escape(text: string): string {
  return text.replace(/["\\]/g, '\\$&');
}

/** What a Racket string means, without its quotes. */
export function unescape(source: string): string {
  return source.replace(/\\([^])/g, (_, char: string) => (char === 'n' ? '\n' : char));
}

/** Keywords a definition does not know, when it lists the ones it does. */
export function strayKeywords(args: readonly Pick<Argument, 'keyword'>[], params: readonly Param[]): string[] {
  const known = params.filter((param) => param.kind === 'keyword').map((param) => param.name);
  if (known.length === 0) return [];
  return args.flatMap(({ keyword }) => (keyword !== null && !known.includes(keyword) ? [keyword] : []));
}
