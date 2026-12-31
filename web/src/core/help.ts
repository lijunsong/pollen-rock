import type { TagDetails, UsedValue } from '../protocol/messages';
import { argumentsOf, formKeyOf, namesOf, type Argument } from './args';
import type { Draft } from './draft';
import type { Question } from './library';
import { commandFrom, commandsAt, isInCode, parse, type Command, type ParseResult } from './parser';
import { applyChange, lineEnd, lineStart, read, toCodePoints, type Span } from './positions';
import type { Tag, TagIndex } from './tags';

/** What to offer at the cursor, all of it taken from what the project already does. */
export interface Help extends Span {
  readonly suggestions: readonly Suggestion[];
  /** The argument that is being written, or null while choosing a tag. */
  readonly about: ArgumentFacts | null;
  /** The command that is being written. Null while choosing a tag, unless its arguments are there already. */
  readonly command: Span | null;
}

export interface Suggestion {
  /** The tag, or the kind of thing. Suggestions of one group follow each other. */
  readonly group: string;
  readonly kind: 'use' | 'value' | 'keyword';
  /** What the user reads: a whole use, a value or a keyword. */
  readonly label: string;
  /** Replaces the text between `from` and `to`. */
  readonly insert: string;
  readonly count: number;
  readonly here: boolean;
}

export interface ArgumentFacts {
  readonly name: string;
  readonly optional: boolean;
  readonly distinct: number;
  readonly uses: number;
}

export interface HelpContext {
  readonly commandChar: string;
  readonly path: string;
  readonly index: TagIndex;
  readonly details: ReadonlyMap<string, TagDetails>;
  /** Those values with `typed` in them that the server was asked for. */
  valuesOf(id: string, argument: string, typed: string): readonly UsedValue[] | undefined;
}

export interface Answer {
  readonly help: Help | null;
  /** What this is based on, to ask for again, since it may have changed. */
  readonly questions: readonly Question[];
  /** Whether nothing was missing that could make the help better. */
  readonly isComplete: boolean;
}

const MOST_ROWS = 12;
const MOST_USES_PER_TAG = 5;

/** Looks things up, and remembers what it looked for. */
class Lookup {
  readonly questions: Question[] = [];
  isComplete = true;

  constructor(readonly context: HelpContext) {}

  details(id: string): TagDetails | undefined {
    const found = this.context.details.get(id);
    this.questions.push({ id });
    this.isComplete &&= found !== undefined;
    return found;
  }

  values(id: string, argument: string, typed: string): readonly UsedValue[] {
    const found = this.context.valuesOf(id, argument, typed);
    this.questions.push({ id, about: { argument, typed } });
    this.isComplete &&= found !== undefined;
    return found ?? [];
  }
}

/** `selected` is the text that typing would replace. */
export function helpAt(text: string, selected: Span, context: HelpContext): Answer {
  const lookup = new Lookup(context);
  const help = tagHelp(text, selected, lookup) ?? argumentHelp(text, selected, lookup);
  return { help, questions: lookup.questions, isComplete: lookup.isComplete };
}

function tagHelp(text: string, { from, to }: Span, lookup: Lookup): Help | null {
  const { commandChar, index, path } = lookup.context;
  if (from !== to) return null;
  const line = text.slice(lineStart(text, from), from);
  const at = line.lastIndexOf(commandChar);
  const typed = line.slice(at + commandChar.length);
  if (at < 0 || /[\s()[\]{}"',;|`]/.test(typed)) return null;
  const start = from - typed.length;
  const matches = index.tagsFor(path).filter(({ name }) => name.includes(typed));
  // Names that start with it first; tags are sorted by use already
  const tags = [...matches.filter(({ name }) => name.startsWith(typed)), ...matches.filter(({ name }) => !name.startsWith(typed))].slice(0, MOST_ROWS);
  if (tags.length === 0) return null;
  const nameOnly = /^[[{]/.test(text.slice(from));
  const each = nameOnly ? 1 : Math.max(1, Math.min(MOST_USES_PER_TAG, Math.floor(MOST_ROWS / tags.length)));
  const local = nameOnly ? null : usesIn(text, commandChar, tags, from);
  const suggestions = tags.flatMap((tag): Suggestion[] => {
    const forms = nameOnly ? [] : formsOf(tag, lookup.details(tag.id), local?.get(tag.name) ?? []);
    const insert = nameOnly ? tag.name : `${tag.name}{}`;
    const all = forms.length > 0 ? forms : [{ insert, count: tag.uses }];
    return all.slice(0, each).map((form) => ({ group: tag.name, kind: 'use', label: form.insert, here: false, ...form }));
  });
  const command = nameOnly ? commandFrom(parse(text, commandChar), start - commandChar.length) ?? null : null;
  return { from: start, to: from, suggestions, about: null, command };
}

/** A use of a tag in the file at hand. The server knows it only as it was saved. */
interface Use {
  readonly source: string;
  readonly args: readonly (Pick<Argument, 'keyword' | 'kind'> & { readonly source: string })[];
}

/** All but those that are being written, at `position`. */
function usesIn(text: string, commandChar: string, tags: readonly Tag[], position: number | null): Map<string, Use[]> {
  const found = new Map<string, Use[]>(tags.map(({ name }) => [name, []]));
  for (const command of parse(text, commandChar).commands) {
    const { from, to, head, datums, body } = command;
    if (!head || !(datums ?? body) || (position !== null && from < position && position <= to)) continue;
    found.get(read(text, head))?.push({
      source: read(text, command),
      args: argumentsOf(text, command).map(({ keyword, kind, span }) => ({ keyword, kind, source: read(text, span) })),
    });
  }
  return found;
}

/** The ways to use a tag, the most common first. Examples from this file are closest to what is needed. */
function formsOf({ name }: Tag, details: TagDetails | undefined, here: readonly Use[]): Pick<Suggestion, 'insert' | 'count'>[] {
  const own = new Map<string, { source: string; count: number }>();
  for (const { source, args } of here) {
    const key = formKeyOf(args);
    own.set(key, { source, count: (own.get(key)?.count ?? 0) + 1 });
  }
  const forms = (details?.forms ?? []).map(({ key, source, uses }) => {
    const mine = own.get(key);
    own.delete(key);
    return { source: mine?.source ?? source, count: uses };
  });
  return [...forms, ...own.values()].map(({ source, count }) => ({ insert: source.slice(source.indexOf(name)), count }));
}

function argumentHelp(text: string, selected: Span, lookup: Lookup): Help | null {
  const { commandChar, index, path } = lookup.context;
  const command = innermost(text, selected.from, commandChar);
  if (!command?.head) return null;
  const tag = index.lookUp(read(text, command.head), path);
  const details = tag && lookup.details(tag.id);
  if (!details) return null;
  const args = argumentsOf(text, command);
  const params = details.definition?.params ?? [];
  const names = namesOf(args, params);

  const i = args.findIndex(({ kind, span }) => kind !== 'code' && span.from <= selected.from && selected.to <= span.to);
  const argument = args[i];
  const name = names[i];
  if (argument && name !== undefined) {
    // Prose is not worth repeating, but a file name is
    if (argument.kind === 'body' && name === 'text') return null;
    const { kind, span } = argument;
    const { optional = false, uses = 0, distinct = 0, values = [] } = details.arguments.find((given) => given.name === name) ?? {};
    const isSelected = selected.from === span.from && selected.to === span.to;
    const current = read(text, span);
    const typed = isSelected ? '' : text.slice(span.from, selected.from);
    const isAll = typed === '' || distinct <= values.length;
    const here = (usesIn(text, commandChar, [tag], isSelected ? null : selected.from).get(tag.name) ?? []).flatMap((use) => {
      const itsNames = namesOf(use.args, params);
      return use.args.filter((other, n) => itsNames[n] === name && other.kind === kind).map(({ source }) => source);
    });
    const counts = new Map<string, number>();
    for (const source of here) counts.set(source, (counts.get(source) ?? 0) + 1);
    const local = new Set(counts.keys());
    for (const value of [...values, ...(isAll ? [] : lookup.values(tag.id, name, typed))]) {
      if (value.kind === kind) counts.set(value.source, Math.max(value.uses, counts.get(value.source) ?? 0));
    }
    // What is written comes first while all of it is selected, so that Tab keeps it. Then this file's values.
    const rank = (source: string) => (isSelected && source === current ? 2 : local.has(source) ? 1 : 0);
    const suggestions = [...counts]
      .filter(([source]) => source.trim() !== '') // a row without a word in it
      .filter(([source]) => isSelected || (source !== current && source.includes(typed)))
      .sort(([a, x], [b, y]) => rank(b) - rank(a) || y - x)
      .slice(0, MOST_ROWS)
      .map(([source, count]): Suggestion =>
        ({ group: name, kind: 'value', label: source, insert: source, count, here: local.has(source) }));
    if (suggestions.length === 0) return null;
    return { ...span, suggestions, about: { name, optional, distinct: Math.max(distinct, counts.size), uses }, command };
  }

  if (!command.datums || selected.from !== selected.to || (command.body && selected.from >= command.body.from)) return null;
  const typed = /(?:^|[\s[])(#:?[^\s"[\](){}]*)$/.exec(text.slice(command.from, selected.from))?.[1];
  if (typed === undefined) return null;
  const suggestions = details.arguments
    .filter((given) => given.name.startsWith(typed) && !names.includes(given.name))
    .map((given): Suggestion =>
      ({ group: 'Arguments', kind: 'keyword', label: given.name, insert: `${given.name} ""`, count: given.uses, here: false }));
  if (suggestions.length === 0) return null;
  return { from: selected.from - typed.length, to: selected.from, suggestions, about: null, command };
}

function innermost(text: string, position: number, commandChar: string): Command | undefined {
  return commandsAt(parse(text, commandChar), position).at(-1);
}

/** The part of what is selected that a new command can go around. Null in code, where braces mean something else. */
export function wordsToWrap(text: string, parsed: ParseResult, { from, to }: Span): Span | null {
  const selected = text.slice(from, to);
  if (selected.trim() === '' || isInCode(parsed, from)) return null;
  // Selecting a word often takes the space after it along
  return { from: to - selected.trimStart().length, to: from + selected.trimEnd().length };
}

/**
 * What to select after a use was inserted at `position`: the first value that
 * differs from use to use, since the others are probably right.
 */
export function firstChoice(text: string, position: number, { commandChar, index, details, path }: HelpContext): Span | null {
  const command = innermost(text, position, commandChar);
  if (!command?.head) return null;
  const known = details.get(index.idFor(read(text, command.head), path));
  const args = argumentsOf(text, command);
  const names = namesOf(args, known?.definition?.params ?? []);
  const choice = args.find((_, i) => known?.arguments.some(({ name, distinct }) => name === names[i] && distinct > 1)) ?? args[0];
  return choice?.span ?? null;
}

/** Where Tab goes from inside a command: to its next value, or past its end. Null if it should indent. */
export function nextStop(text: string, position: number, commandChar: string, backwards = false): Span | null {
  const command = innermost(text, position, commandChar);
  if (!command || position <= (command.head?.to ?? command.from) || position >= command.to) return null;
  if (text.slice(command.from, command.to).includes('\n')) return null;
  const spans = argumentsOf(text, command).map(({ span }: Argument) => span);
  if (backwards) return spans.findLast((span) => span.to < position) ?? null;
  return spans.find((span) => span.from > position) ?? { from: command.to, to: command.to };
}

/** The document without the command being written, and that command with the suggestion in it. */
export function draftOf(text: string, help: Help, { insert }: Suggestion, commandChar: string): Pick<Draft, 'text' | 'example'> {
  const { from, to } = help.command ?? { from: help.from - commandChar.length, to: help.to };
  const source = applyChange(text.slice(from, to), { from: help.from - from, to: help.to - from, insert });
  const before = text.slice(lineStart(text, from), from);
  const after = text.slice(to, lineEnd(text, to));
  return {
    text: applyChange(text, { from, to, insert: '' }),
    example: { source, at: toCodePoints(text, from), inline: (before + after).trim() !== '' },
  };
}
