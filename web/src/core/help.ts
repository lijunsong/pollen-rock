import type { DocumentPreviewParams } from '../protocol/messages';
import { argumentsOf, namesOf, type Argument } from './args';
import { commandsAt, parse, type Command } from './parser';
import { applyChange, toCodePoints, type Span } from './positions';
import { argumentNames, valuesOf, type Tag, type TagIndex } from './tags';

/** What to offer at the cursor, all of it taken from what the project already does. */
export interface Help extends Span {
  readonly suggestions: readonly Suggestion[];
  /** The argument that is being written, or null while choosing a tag. */
  readonly about: ArgumentFacts | null;
  /** The command that is being written. Null while choosing a tag. */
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
  readonly index: TagIndex;
  readonly path: string;
}

const MOST_ROWS = 12;
const MOST_USES_PER_TAG = 5;

/** `selected` is the text that typing would replace. */
export function helpAt(text: string, selected: Span, context: HelpContext): Help | null {
  return tagHelp(text, selected, context) ?? argumentHelp(text, selected, context);
}

function tagHelp(text: string, { from, to }: Span, { commandChar, index, path }: HelpContext): Help | null {
  if (from !== to) return null;
  const line = text.slice(text.lastIndexOf('\n', from - 1) + 1, from);
  const at = line.lastIndexOf(commandChar);
  const typed = line.slice(at + commandChar.length);
  if (at < 0 || /[\s()[\]{}"',;|`]/.test(typed)) return null;
  const start = from - typed.length;
  const matches = index.tagsFor(path).filter(({ name }) => name.includes(typed));
  // Names that start with it first; tags are sorted by use already
  const tags = [...matches.filter(({ name }) => name.startsWith(typed)), ...matches.filter(({ name }) => !name.startsWith(typed))];
  // The arguments are there already
  const nameOnly = /^[[{]/.test(text.slice(from));
  const each = nameOnly ? 1 : Math.max(1, Math.min(MOST_USES_PER_TAG, Math.floor(MOST_ROWS / tags.length)));
  const suggestions = tags.slice(0, MOST_ROWS).flatMap((tag) => usesOf(tag, path, nameOnly).slice(0, each));
  if (suggestions.length === 0) return null;
  return { from: start, to: from, suggestions, about: null, command: null };
}

function usesOf(tag: Tag, path: string, nameOnly: boolean): Suggestion[] {
  const group = tag.name;
  if (nameOnly || tag.forms.length === 0) {
    const insert = nameOnly ? group : `${group}{}`;
    return [{ group, kind: 'use', label: insert, insert, count: tag.uses.length, here: false }];
  }
  return tag.forms.map(({ example, uses }) => {
    // One from this file is closest to what is needed
    const { source } = uses.findLast((use) => use.path === path) ?? example;
    const insert = source.slice(source.indexOf(tag.name));
    return { group, kind: 'use', label: insert, insert, count: uses.length, here: false };
  });
}

function argumentHelp(text: string, selected: Span, { commandChar, index, path }: HelpContext): Help | null {
  const command = innermost(text, selected.from, commandChar);
  if (!command?.head) return null;
  const tag = index.lookUp(text.slice(command.head.from, command.head.to), path);
  if (!tag) return null;
  const args = argumentsOf(text, command);
  const names = namesOf(args, tag.definition?.params ?? []);
  const facts = argumentNames(tag);

  const i = args.findIndex(({ kind, span }) => kind !== 'code' && span.from <= selected.from && selected.to <= span.to);
  const argument = args[i];
  const name = names[i];
  if (argument && name !== undefined) {
    // Prose is not worth repeating, but a file name is
    if (argument.kind === 'body' && name === 'text') return null;
    const isSelected = selected.from === argument.span.from && selected.to === argument.span.to;
    const current = text.slice(argument.span.from, argument.span.to);
    // What is written comes first while all of it is selected, so that Tab keeps it
    const values = valuesOf(tag, name, path)
      .filter(({ kind }) => kind === argument.kind)
      .sort((a, b) => Number(isSelected && b.source === current) - Number(isSelected && a.source === current));
    const suggestions = values
      .filter(({ source }) => source.trim() !== '') // a row without a word in it
      .filter(({ source }) => isSelected || (source !== current && source.includes(text.slice(argument.span.from, selected.from))))
      .slice(0, MOST_ROWS)
      .map(({ source, count, here }): Suggestion =>
        ({ group: name, kind: 'value', label: source, insert: source, count, here }));
    const { optional = false, uses = 0 } = facts.find((fact) => fact.name === name) ?? {};
    if (suggestions.length === 0) return null;
    return { ...argument.span, suggestions, about: { name, optional, distinct: values.length, uses }, command };
  }

  if (!command.datums || selected.from !== selected.to || (command.body && selected.from >= command.body.from)) return null;
  const typed = /(?:^|[\s[])(#:?[^\s"[\](){}]*)$/.exec(text.slice(command.from, selected.from))?.[1];
  if (typed === undefined) return null;
  const suggestions = facts
    .filter((fact) => fact.name.startsWith(typed) && !names.includes(fact.name))
    .map((fact): Suggestion =>
      ({ group: 'Arguments', kind: 'keyword', label: fact.name, insert: `${fact.name} ""`, count: fact.uses, here: false }));
  if (suggestions.length === 0) return null;
  return { from: selected.from - typed.length, to: selected.from, suggestions, about: null, command };
}

function innermost(text: string, position: number, commandChar: string): Command | undefined {
  return commandsAt(parse(text, commandChar), position).at(-1);
}

/**
 * What to select after a use was inserted at `position`: the first value that
 * differs from use to use, since the others are probably right.
 */
export function firstChoice(text: string, position: number, { commandChar, index, path }: HelpContext): Span | null {
  const command = innermost(text, position, commandChar);
  if (!command?.head) return null;
  const tag = index.lookUp(text.slice(command.head.from, command.head.to), path);
  const args = argumentsOf(text, command);
  const names = namesOf(args, tag?.definition?.params ?? []);
  const choice = args.find((_, i) => tag && valuesOf(tag, names[i] ?? '').length > 1) ?? args[0];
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

export type Draft = Pick<DocumentPreviewParams, 'text' | 'example'>;

/** The document without the command being written, and that command with the suggestion in it. */
export function draftOf(text: string, help: Help, { insert }: Suggestion, commandChar: string): Draft {
  const { from, to } = help.command ?? { from: help.from - commandChar.length, to: help.to };
  const source = applyChange(text.slice(from, to), { from: help.from - from, to: help.to - from, insert });
  const before = text.slice(text.lastIndexOf('\n', from - 1) + 1, from);
  const after = /^[^\n]*/.exec(text.slice(to))?.[0] ?? '';
  return {
    text: applyChange(text, { from, to, insert: '' }),
    example: { source, at: toCodePoints(text, from), inline: (before + after).trim() !== '' },
  };
}
