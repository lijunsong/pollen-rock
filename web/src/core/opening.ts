import type { Beginning, DirectoryBeginningsResult } from '../protocol/messages';
import { asWritten, callOf, formKeyOf, namesOf, type Argument } from './args';
import { startOf } from './languages';
import { parse, type Node } from './parser';
import { pageParts } from './paths';
import { read, type Span } from './positions';

/** What the files of a directory begin with, such as their title and date, to begin another one in the same way. */
export interface Opening {
  /** In the order in which they are usually written. */
  readonly tags: readonly OpeningTag[];
  readonly naming: Naming;
}

interface OpeningTag {
  readonly label: string;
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

/** How the files are named, to name another one in the same way. */
interface Naming {
  readonly lead: Lead;
  /** What the words of a name are taken from. Null if that is nothing in the files. */
  readonly after: { readonly label: string; readonly blank: Blank } | null;
  /** Between two words. */
  readonly separator: string;
}

/** What comes before the words of a name, or is all of it. */
interface Lead {
  /** That of the next file: the day or the next number, if the others have such a thing. */
  readonly start: string;
  /** The start is all of the name. */
  readonly isWhole: boolean;
  readonly pattern: RegExp;
  /** Null if the files are not numbered one after another. */
  readonly row: { readonly next: number; numberOf(file: string): number | null } | null;
}

/** One tag of one file. */
interface Entry {
  readonly file: string;
  readonly key: string;
  readonly label: string;
  /** Its place among the others. */
  readonly rank: number;
  readonly source: string;
  /** Such as ◊(define-meta title "One"). */
  readonly isCode: boolean;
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
const DAY = /^\d{4}-\d\d-\d\d$/;

function isHabit(count: number, all: number): boolean {
  return count >= FEWEST && count > all / 2;
}

/** The day as it is written in files, where someone is. */
export function dayOf(date: Date): string {
  return [date.getFullYear(), date.getMonth() + 1, date.getDate()].map((n) => String(n).padStart(2, '0')).join('-');
}

/** `today`: see `dayOf`. */
export function openingOf({ files, names }: DirectoryBeginningsResult, commandChar: string, today: string): Opening {
  const stems = files.map(({ name }) => stemOf(name));
  const lead = leadOf(stems, names.map(stemOf), today);
  const tags = groupsBy(files.flatMap((file) => entriesOf(file, commandChar)), ({ key }) => key)
    .filter((some) => isHabit(some.length, files.length))
    .sort((a, b) => averageRank(a) - averageRank(b))
    .flatMap((some) => {
      const tag = tagOf(some, lead, today);
      return tag ? [{ some, tag }] : [];
    });
  const count = (char: string) => stems.filter((stem) => stem.replace(lead.pattern, '').includes(char)).length;
  return {
    tags: tags.map(({ tag }) => tag),
    naming: { lead, after: namedAfter(tags, lead.pattern), separator: count('_') > count('-') ? '_' : '-' },
  };
}

/**
 * The name for what someone typed, without its extensions, and the words in it for the tag that files are
 * named after. Blank if there are none.
 */
export function nameFrom({ lead, after, separator }: Naming, typed: string): { readonly stem: string; readonly words: string } {
  const before = lead.pattern.exec(typed)?.[0] ?? '';
  const rest = typed.slice(before.length).trim();
  if (!after || !isWords(rest)) return { stem: before + rest, words: '' };
  return { stem: before + (slug(rest, separator) || rest), words: rest };
}

/**
 * The tags before the first words of a text. A tag with words after it on its line is among words, and
 * one after an empty line begins the text, such as the tag of a paragraph. Code does not.
 */
function entriesOf({ name, text }: Beginning, commandChar: string): Entry[] {
  const found: Entry[] = [];
  const { nodes } = parse(text, commandChar);
  let end = startOf(text);
  for (const [i, node] of nodes.entries()) {
    const before = text.slice(end, node.from);
    if (before.trim() !== '' || node.kind === 'values') break;
    end = node.to;
    if (node.kind === 'comment') continue;
    if (!/^[^\S\n]*(?:\n|$)/.test(text.slice(end, nodes[i + 1]?.from))) break;
    const entry = entryOf(read(text, node), commandChar);
    if (!entry) continue;
    if (found.length > 0 && !entry.isCode && /\n[^\S\n]*\n/.test(before)) break;
    if (!found.some(({ key }) => key === entry.key)) found.push({ ...entry, file: name, rank: found.length });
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
    return { source, isCode: call.isCode, isWhole: errors.length === 0, values };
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
function tagOf(some: readonly Entry[], { row }: Lead, today: string): OpeningTag | null {
  const alike = commonest(some, ({ values }) => formKeyOf(values));
  const newest = alike.find(({ isWhole }) => isWhole);
  if (!newest) return null;
  const { label, values } = newest;
  const all = (test: (one: Entry) => boolean) => alike.length >= FEWEST && alike.every(test);
  const blanks: Blank[] = [];
  let source = '';
  let end = 0;
  for (const { name, kind, span, text } of values) {
    source += newest.source.slice(end, span.from);
    if (DAY.test(text.trim())) source += today;
    else if (row && all((one) => isNumberOf(textOf(one, name), row.numberOf(one.file)))) source += String(row.next).padStart(text.startsWith('0') ? text.length : 0, '0');
    else if (all((one) => textOf(one, name) === text)) source += text;
    else blanks.push({ at: source.length, kind, name });
    end = span.to;
  }
  return { label, source: source + newest.source.slice(end), blanks };
}

function textOf({ values }: Entry, name: string): string | undefined {
  return values.find((value) => value.name === name)?.text;
}

const DAY_LEAD = /^\d{4}-\d\d-\d\d(?!\d)[^\p{L}\p{N}]*/u;
const NUMBER_LEAD = /^\d{1,4}(?!\d)[^\p{L}\p{N}\s]+/u;
/** A number in a name, and what is before and after it. More digits are not a number of something, but a date, for example. */
const NUMBER_FIRST = /^()(\d{1,4})(?!\d)(.*)$/;
const NUMBER_LAST = /^(|.*?\D)(\d{1,4})()$/;
const NO_LEAD: Lead = { start: '', isWhole: false, pattern: /^/, row: null };

/** `stems`: names of the newest pages, which show the habit. `all`: also of the others, or the next number could be taken. */
function leadOf(stems: readonly string[], all: readonly string[], today: string): Lead {
  const afterDay = stems.flatMap((stem) => DAY_LEAD.test(stem) ? [stem.slice(today.length)] : []);
  if (isHabit(afterDay.length, stems.length)) return { ...startOfName(today, afterDay), pattern: DAY_LEAD, row: null };
  const isNumbered = isHabit(stems.filter((stem) => NUMBER_FIRST.test(stem)).length, stems.length);
  if (isNumbered) return rowOf(NUMBER_FIRST, stems, all) ?? { ...NO_LEAD, pattern: NUMBER_LEAD };
  return rowOf(NUMBER_LAST, stems, all) ?? NO_LEAD;
}

/** Null if most are not numbered one after another. */
function rowOf(shape: RegExp, stems: readonly string[], all: readonly string[]): Lead | null {
  const numbered = (names: readonly string[]) => names.flatMap((name) => {
    const [, before = '', digits, after = ''] = shape.exec(name) ?? [];
    return digits === undefined ? [] : [{ before, digits, after, number: Number(digits) }];
  });
  const some = commonest(numbered(stems), ({ before }) => before);
  const [newest] = some;
  if (!newest || !isHabit(some.length, stems.length)) return null;
  const { before } = newest;
  const numbers = new Set(numbered(all).filter((one) => one.before === before).map(({ number }) => number));
  const last = Math.max(...numbers);
  // With large gaps they are numbers from elsewhere, such as those of the problems on a site
  if (!isHabit(numbers.size, last - Math.min(...numbers) + 1)) return null;
  const width = Math.min(...some.map(({ digits }) => digits.length));
  return {
    ...startOfName(before + String(last + 1).padStart(width, '0'), some.map(({ after }) => after)),
    pattern: NUMBER_LEAD,
    row: { next: last + 1, numberOf: (file) => numbered([stemOf(file)])[0]?.number ?? null },
  };
}

/** `rests`: what comes after such a start in the other names. */
function startOfName(start: string, rests: readonly string[]): Pick<Lead, 'start' | 'isWhole'> {
  const itself = (text: string) => text;
  const same = commonest(rests, itself);
  const isWhole = isHabit(same.length, rests.length);
  const [next = ''] = isWhole ? same : commonest(rests.map((rest) => /^[^\p{L}\p{N}]*/u.exec(rest)?.[0] ?? ''), itself);
  return { start: start + next, isWhole };
}

function isNumberOf(text: string | undefined, number: number | null): boolean {
  return text !== undefined && /^\d+$/.test(text) && Number(text) === number;
}

/**
 * Names of tags mean nothing, so what files are named after shows in the files: it has the words
 * of the name in it.
 */
function namedAfter(tags: readonly { some: readonly Entry[]; tag: OpeningTag }[], lead: RegExp): Naming['after'] {
  for (const { some, tag } of tags) {
    for (const blank of tag.blanks) {
      const named = some.filter((entry) => isNamedAfter(stemOf(entry.file).replace(lead, ''), textOf(entry, blank.name) ?? ''));
      if (isHabit(named.length, some.length)) return { label: tag.label, blank };
    }
  }
  return null;
}

/** Without its extensions. The rest can have dots, too. */
function stemOf(name: string): string {
  return pageParts(name)[0];
}

/**
 * A long text has the words of any name in it, so many of its words have to be in the name, too. The same
 * number in both means nothing.
 */
function isNamedAfter(name: string, value: string): boolean {
  const words = wordsOf(name);
  const others = wordsOf(value);
  const shared = [...words].filter((word) => others.has(word));
  return shared.some((word) => /\D/.test(word)) && shared.length >= words.size / 2 && shared.length >= others.size / 3;
}

function wordsOf(text: string): ReadonlySet<string> {
  return new Set(slug(text, ' ').split(' ').filter((word) => word !== ''));
}

/** Whether someone typed words and not the name of a file, such as "learning-erlang" or "x.html". One word can be both. */
function isWords(typed: string): boolean {
  return !/^(?:\S*[./]\S*|[a-z0-9_-]*[_-][a-z0-9_-]*)$/.test(typed.trim());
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
export function beginningWith({ tags, naming }: Opening, named: string): Start {
  let text = '';
  const stops: Span[] = [];
  for (const { source, blanks } of tags) {
    let end = 0;
    for (const blank of blanks) {
      text += source.slice(end, blank.at);
      const from = text.length;
      if (naming.after?.blank === blank) text += asWritten(blank.kind, named);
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

/** The largest group, or the first of those. */
export function commonest<T>(items: readonly T[], keyOf: (item: T) => string): readonly T[] {
  return groupsBy(items, keyOf).reduce<readonly T[]>((a, b) => (b.length > a.length ? b : a), []);
}

function averageRank(some: readonly Entry[]): number {
  return some.reduce((sum, { rank }) => sum + rank, 0) / some.length;
}
