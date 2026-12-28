import type { Beginning } from '../protocol/messages';
import { asWritten, callOf, formKeyOf, namesOf, type Argument } from './args';
import { startOf } from './languages';
import { parse, type Node } from './parser';
import { stem } from './paths';
import { read, type Span } from './positions';

/** What the files of a directory begin with, such as their title and date, to begin another one in the same way. */
export interface Opening {
  /** In the order in which they are usually written. */
  readonly tags: readonly OpeningTag[];
  readonly naming: Naming;
}

export interface OpeningTag {
  /** The same in every file. */
  readonly key: string;
  readonly label: string;
  /** Most files have it. The others are only worth an offer. */
  readonly isUsual: boolean;
  /** How it is written, with what is known filled in. */
  readonly source: string;
  /** Where something is to be filled in, and what kind of thing. */
  readonly blanks: readonly Blank[];
}

interface Blank {
  readonly at: number;
  readonly kind: Argument['kind'];
  /** Of the argument. */
  readonly name: string;
}

/** What the files are named after: something that one fills in, the day, or nothing that can be told. */
export type Naming =
  | { readonly kind: 'blank'; readonly tag: OpeningTag; readonly blank: Blank; readonly separator: string }
  | { readonly kind: 'today'; readonly name: string }
  | null;

/** One tag of one file. */
interface Entry {
  readonly file: string;
  readonly key: string;
  readonly label: string;
  /** Its place among the others. */
  readonly rank: number;
  readonly source: string;
  /** Whether the end of it is there, too. */
  readonly isWhole: boolean;
  readonly values: readonly Value[];
}

/** An argument in the source of an entry. */
interface Value extends Argument {
  readonly name: string;
  readonly text: string;
}

/** Fewer than this many files show no habit. */
const FEWEST = 2;
/** What part of the files has something that is worth an offer. */
const SOMETIMES = 1 / 5;
const DAY = /^\d{4}-\d\d-\d\d$/;

/** The day as it is written in files, where someone is. */
export function dayOf(date: Date): string {
  return [date.getFullYear(), date.getMonth() + 1, date.getDate()].map((n) => String(n).padStart(2, '0')).join('-');
}

/** `files`: the newest first. `today`: see `dayOf`. */
export function openingOf(files: readonly Beginning[], commandChar: string, today: string): Opening {
  const tags = groupsBy(files.flatMap((file) => entriesOf(file, commandChar)), ({ key }) => key)
    .filter((some) => some.length >= Math.max(FEWEST, files.length * SOMETIMES))
    .sort((a, b) => averageRank(a) - averageRank(b))
    .flatMap((some) => {
      const tag = tagOf(some, some.length > files.length / 2, today);
      return tag ? [{ some, tag }] : [];
    });
  return { tags: tags.map(({ tag }) => tag), naming: namingOf(files, tags.filter(({ tag }) => tag.isUsual), today) };
}

/** The tags before the first words of a text. A tag with words after it on its line is among words. */
function entriesOf({ name, text }: Beginning, commandChar: string): Entry[] {
  const found: Entry[] = [];
  const { nodes } = parse(text, commandChar);
  let end = startOf(text);
  for (const [i, node] of nodes.entries()) {
    if (text.slice(end, node.from).trim() !== '' || node.kind === 'values') break;
    end = node.to;
    if (node.kind === 'comment') continue;
    if (!/^[^\S\n]*(?:\n|$)/.test(text.slice(end, nodes[i + 1]?.from))) break;
    const entry = entryOf(read(text, node), commandChar);
    if (entry && !found.some(({ key }) => key === entry.key)) found.push({ ...entry, file: name, rank: found.length });
  }
  return found;
}

function entryOf(source: string, commandChar: string): Omit<Entry, 'file' | 'rank'> | null {
  const { nodes, errors } = parse(source, commandChar);
  const command = nodes.find((node: Node) => node.kind === 'command');
  const call = command && callOf(source, command);
  if (!call) return null;
  const written = (args: readonly Argument[]) => {
    const names = namesOf(args, []);
    const values = args.map((argument, i): Value => ({ ...argument, name: names[i] ?? '', text: read(source, argument.span) }));
    return { source, isWhole: errors.length === 0, values };
  };
  const [about, ...rest] = call.args;
  if (call.name === 'define-meta' && about) {
    const label = read(source, about.span);
    return { key: `define-meta ${label}`, label, ...written(rest) };
  }
  // Other code, such as ◊(require "tags.rkt"), is not to be filled in
  if (call.isCode) return { key: source, label: source, ...written([]) };
  return { key: call.name, label: commandChar + call.name, ...written(call.args) };
}

/** Written as in the newest file, of those that write it in the most common way. Null if no file shows all of it. */
function tagOf(some: readonly Entry[], isUsual: boolean, today: string): OpeningTag | null {
  const alike = groupsBy(some, ({ values }) => formKeyOf(values)).reduce((a, b) => (b.length > a.length ? b : a));
  const newest = alike.find(({ isWhole }) => isWhole);
  if (!newest) return null;
  const { key, label, values } = newest;
  const blanks: Blank[] = [];
  let source = '';
  let end = 0;
  for (const { name, kind, span, text } of values) {
    const isSame = alike.length >= FEWEST && alike.every((other) => textOf(other, name) === text);
    source += newest.source.slice(end, span.from);
    if (DAY.test(text.trim())) source += today;
    else if (isSame) source += text;
    else blanks.push({ at: source.length, kind, name });
    end = span.to;
  }
  return { key, label, isUsual, source: source + newest.source.slice(end), blanks };
}

function textOf({ values }: Entry, name: string): string | undefined {
  return values.find((value) => value.name === name)?.text;
}

/**
 * Names of tags mean nothing, so what files are named after shows in the files: it has the words
 * of the name in it.
 */
function namingOf(files: readonly Beginning[], tags: readonly { some: readonly Entry[]; tag: OpeningTag }[], today: string): Naming {
  const names = files.map(({ name }) => stemOf(name));
  const isHabit = (count: number, all: number) => count >= FEWEST && count > all / 2;
  if (isHabit(names.filter((name) => DAY.test(name)).length, names.length)) return { kind: 'today', name: today };
  for (const { some, tag } of tags) {
    for (const blank of tag.blanks) {
      const named = some.filter((entry) => isNamedAfter(stemOf(entry.file), textOf(entry, blank.name) ?? ''));
      if (isHabit(named.length, some.length)) {
        const count = (char: string) => names.filter((name) => name.includes(char)).length;
        return { kind: 'blank', tag, blank, separator: count('_') > count('-') ? '_' : '-' };
      }
    }
  }
  return null;
}

function stemOf(name: string): string {
  return read(name, stem(name));
}

/** A long text has the words of any name in it, so many of its words have to be in the name, too. */
function isNamedAfter(name: string, value: string): boolean {
  const words = wordsOf(name);
  const others = wordsOf(value);
  const shared = [...words].filter((word) => others.has(word)).length;
  return shared > 0 && shared >= words.size / 2 && shared >= others.size / 3;
}

function wordsOf(text: string): ReadonlySet<string> {
  return new Set(slug(text, ' ').split(' ').filter((word) => word !== ''));
}

/** Some words as the name of a file. Blank if they have letters that are not from A to Z, since nobody can tell how to write those. */
export function slug(words: string, separator: string): string {
  const plain = words.normalize('NFKD').replace(/[\p{M}'’]/gu, '').toLowerCase();
  if (/[^\P{L}a-z]/u.test(plain)) return '';
  return plain.split(/[^a-z0-9]+/).filter((word) => word !== '').join(separator);
}

/** What a new file has below its #lang line. */
export interface Start {
  readonly text: string;
  /** Where one goes with Tab: what is to be filled in, and last the place for the words. */
  readonly stops: readonly Span[];
}

/** `named`: what the file is named after, if that is known. */
export function beginningWith(tags: readonly OpeningTag[], naming: Naming, named: string): Start {
  let text = '';
  const stops: Span[] = [];
  for (const { source, blanks } of tags) {
    let end = 0;
    for (const blank of blanks) {
      text += source.slice(end, blank.at);
      const from = text.length;
      if (naming?.kind === 'blank' && naming.blank === blank) text += asWritten(blank.kind, named);
      stops.push({ from, to: text.length });
      end = blank.at;
    }
    text += `${source.slice(end)}\n`;
  }
  if (text !== '') text += '\n';
  return { text, stops: [...stops, { from: text.length, to: text.length }] };
}

function groupsBy<T>(items: readonly T[], keyOf: (item: T) => string): T[][] {
  const groups = new Map<string, T[]>();
  for (const item of items) {
    const key = keyOf(item);
    const group = groups.get(key);
    if (group) group.push(item);
    else groups.set(key, [item]);
  }
  return [...groups.values()];
}

function averageRank(some: readonly Entry[]): number {
  return some.reduce((sum, { rank }) => sum + rank, 0) / some.length;
}
