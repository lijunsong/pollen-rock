import type { Form, GivenArgument, Param, TagDetails, Use } from '../protocol/messages';
import { argumentsOf, namesOf, type Argument } from './args';
import { parse } from './parser';

/** The table of a tag's uses: what its columns are, in which orders it can be, and what is in a cell. */
export interface UsesTable {
  /** Arguments with a column of their own, in the order of the definition. */
  readonly columns: readonly string[];
  /** Named arguments that are the same in every use, as they are written. A column would only repeat them. */
  readonly constants: readonly { readonly name: string; readonly source: string }[];
  /** The first is the one to begin with. */
  readonly orders: readonly Order[];
}

export type Order =
  | { readonly by: 'arguments' } // which of them are given
  | { readonly by: 'file' }
  | { readonly by: 'value'; readonly argument: string };

/** With more, too little of each could be read. */
const MOST_COLUMNS = 4;

export function tableOf({ arguments: given, forms }: TagDetails, uses: number): UsesTable {
  const constants = given.flatMap(({ name, uses: times, distinct, values }) => {
    const [value] = values;
    const isConstant = isNamed(name) && uses > 1 && times === uses && distinct === 1 && value;
    return isConstant ? [{ name, source: written(value) }] : [];
  });
  const variable = given.filter(({ name, uses: times }) =>
    times > 0 && !constants.some((constant) => constant.name === name) && !isRare(name, times, uses));
  const most = [...variable].sort((a, b) => b.uses - a.uses).slice(0, MOST_COLUMNS);
  const columns = variable.filter((argument) => most.includes(argument)).map(({ name }) => name);
  return {
    columns,
    constants,
    orders: [
      ...(forms.length > 1 ? [{ by: 'arguments' } as const] : []),
      { by: 'file' },
      ...columns.map((argument) => ({ by: 'value', argument } as const)),
    ],
  };
}

function isNamed(name: string): boolean {
  return name.startsWith('#:');
}

/** One use out of many does not need a column that is empty in all others. The heading above it has the value. */
function isRare(name: string, times: number, uses: number): boolean {
  return isNamed(name) && times === 1 && uses > 1;
}

/** What the uses of a form are given: "filename and text", "filename only". `first`: one of them, if it is known. */
export function titleOf(
  form: Form, { arguments: given, definition }: TagDetails, { columns, constants }: UsesTable, first: Cells | undefined,
): string {
  const names = namesOf(argumentsOfForm(form.key), definition?.params ?? []);
  const place = (name: string) => given.findIndex((argument: GivenArgument) => argument.name === name);
  const told = names
    .filter((name) => !constants.some((constant) => constant.name === name))
    .sort((a, b) => place(a) - place(b))
    .map((name) => {
      const cell = form.uses === 1 && !columns.includes(name) ? first?.get(name) : undefined;
      return cell ? `${name} ${written(cell)}` : name;
    });
  const last = told.pop();
  if (last === undefined) return names.length > 0 ? `With ${names.join(' and ')} only` : 'Without arguments';
  return told.length > 0 ? `With ${told.join(', ')} and ${last}` : `With ${last} only`;
}

/** What `formKeyOf` made the key from. */
function argumentsOfForm(key: string): Pick<Argument, 'keyword' | 'kind'>[] {
  return key.split(' ').filter((part) => part !== '').map((part) => ({
    keyword: isNamed(part) ? part : null,
    kind: part === 'body' ? 'body' : 'code',
  }));
}

export interface Cell {
  readonly kind: Argument['kind'];
  /** Without quotes or braces. */
  readonly source: string;
}

/** By the names of the arguments. One that was not given is not in it. */
export type Cells = ReadonlyMap<string, Cell>;

export function cellsOf({ source }: Use, commandChar: string, params: readonly Param[]): Cells {
  const [command] = parse(source, commandChar).nodes;
  if (command?.kind !== 'command') return new Map();
  const args = argumentsOf(source, command);
  const names = namesOf(args, params);
  return new Map(args.map(({ kind, span }, i) => [names[i] ?? '', { kind, source: source.slice(span.from, span.to) }]));
}

/** As in the document, but without braces. */
export function written({ kind, source }: Cell): string {
  return kind === 'string' ? `"${source}"` : source;
}

export function isSameUse(a: Use, b: Use): boolean {
  return a.path === b.path && a.line === b.line && a.source === b.source;
}

/** How many of a list are in sight, at first and after someone asks for more. */
export interface Extent {
  readonly shown: number;
  /** Null if there are no more. */
  readonly next: { readonly shown: number; readonly isAll: boolean } | null;
}

/** The most that the server sends at once. */
const STEP = 100;
/** To unfold one or two more would take as much room as showing them. */
const SPARE = 2;

export function firstOf(total: number, few: number): number {
  return total <= few + SPARE ? total : few;
}

/** What comes after the `shown` first ones. */
export function extentOf(total: number, shown: number): Extent {
  if (shown >= total) return { shown: total, next: null };
  const more = Math.min(total, shown + STEP);
  return { shown, next: { shown: more, isAll: more === total } };
}
