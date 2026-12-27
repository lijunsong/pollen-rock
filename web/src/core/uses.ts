import type { Form, Param, TagDetails, Use } from '../protocol/messages';
import { argumentsOf, isNamed, namesOf, type Argument } from './args';
import { MOST_AT_ONCE } from './listing';
import { parse } from './parser';
import { read } from './positions';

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

/** One use out of many does not need a column that is empty in all others. The heading above it has the value. */
function isRare(name: string, times: number, uses: number): boolean {
  return isNamed(name) && times === 1 && uses > 1;
}

/** What the uses of a form are given: "With url and text", "With url only". `first`: one of them. */
export function titleOf(
  form: Pick<Form, 'arguments' | 'uses'>, details: TagDetails, { columns, constants }: UsesTable, first: Cells | undefined,
): string {
  const place = (name: string) => details.arguments.findIndex((argument) => argument.name === name);
  const told = form.arguments
    .filter((name) => !constants.some((constant) => constant.name === name))
    .sort((a, b) => place(a) - place(b))
    .map((name) => {
      const cell = form.uses === 1 && !columns.includes(name) ? first?.get(name) : undefined;
      return cell ? `${name} ${written(cell)}` : name;
    });
  const last = told.pop();
  if (last === undefined) return form.arguments.length > 0 ? `With ${form.arguments.join(' and ')} only` : 'Without arguments';
  return told.length > 0 ? `With ${told.join(', ')} and ${last}` : `With ${last} only`;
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
  return new Map(args.map(({ kind, span }, i) => [names[i] ?? '', { kind, source: read(source, span) }]));
}

/** As in the document, but without braces. */
export function written({ kind, source }: Cell): string {
  return kind === 'string' ? `"${source}"` : source;
}

export function isSameUse(a: Use, b: Use): boolean {
  return a.path === b.path && a.line === b.line && a.source === b.source;
}

/** To unfold one or two more would take as much room as showing them. */
const SPARE = 2;

/** How many of a list to show at first. */
export function firstOf(total: number, few: number): number {
  return total <= few + SPARE ? total : few;
}

/** How many to show when someone wants more. Null if all are there. */
export function nextOf(total: number, shown: number): number | null {
  return shown >= total ? null : Math.min(total, shown + MOST_AT_ONCE);
}
