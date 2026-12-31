import type { Edit, Range } from '../protocol/messages';

export interface Span {
  readonly from: number;
  readonly to: number;
}

export function read(text: string, { from, to }: Span): string {
  return text.slice(from, to);
}

/** Replaces the text of a span. */
export interface Change extends Span {
  readonly insert: string;
}

/** Whether a character that takes two units is cut in two at a position. */
function isInsideCharacter(text: string, position: number): boolean {
  return position > 0 && (text.codePointAt(position - 1) ?? 0) > 0xffff;
}

/** The one change that turns `before` into `after`, or null if they are the same. */
export function difference(before: string, after: string): Change | null {
  if (before === after) return null;
  const shorter = Math.min(before.length, after.length);
  let start = 0;
  while (start < shorter && before[start] === after[start]) start++;
  if (isInsideCharacter(before, start) || isInsideCharacter(after, start)) start--;
  let end = 0;
  while (end < shorter - start && before.at(-1 - end) === after.at(-1 - end)) end++;
  if (isInsideCharacter(before, before.length - end) || isInsideCharacter(after, after.length - end)) end--;
  return { from: start, to: before.length - end, insert: after.slice(start, after.length - end) };
}

export function applyChange(text: string, { from, to, insert }: Change): string {
  return text.slice(0, from) + insert + text.slice(to);
}

// Match UTF-16 pairs as two code units, so an unpaired surrogate still counts as one.
const PAIR = /[\uD800-\uDBFF][\uDC00-\uDFFF]/g;

/** Counts in code points, as the server does. */
export function toCodePoints(text: string, position: number): number {
  return position - (text.slice(0, position).match(PAIR)?.length ?? 0);
}

/** The change that turns `before` into `after`, for the server. */
export function editBetween(before: string, after: string): Edit {
  const change = difference(before, after);
  if (!change) return { from: 0, to: 0, insert: '' };
  const from = toCodePoints(before, change.from);
  return { from, to: from + toCodePoints(before.slice(change.from, change.to), change.to - change.from), insert: change.insert };
}

/** A place in a text that was not read yet: where some words are, at a line or after it. */
export interface Place {
  readonly line: number;
  readonly words: string;
}

/** Where a place turns out to be. If the words are gone, the start of the line. */
export function spanOf(text: string, { line, words }: Place): Span {
  const start = text.split('\n').slice(0, line - 1).join('\n').length + (line > 1 ? 1 : 0);
  const from = text.indexOf(words, start);
  if (from >= 0) return { from, to: from + words.length };
  return { from: Math.min(start, text.length), to: Math.min(start, text.length) };
}

/**
 * Converts the server's ranges, counted in code points, to positions in a
 * JavaScript string, where characters such as emoji take two units.
 */
export function rangeToSpan(text: string): (range: Range) => Span {
  // code point index of every character that takes two units
  const wide = Array.from(text.matchAll(PAIR), (match, i) => match.index - i);
  const convert = (position: number): number => {
    let low = 0;
    let high = wide.length;
    while (low < high) {
      const middle = (low + high) >> 1;
      if ((wide[middle] ?? 0) < position) low = middle + 1;
      else high = middle;
    }
    return position + low;
  };
  return ([from, to]) => ({ from: convert(from), to: convert(to) });
}

/** Its number, from 1. */
export function lineOf(text: string, position: number): number {
  return text.slice(0, position).split('\n').length;
}

export function lineStart(text: string, position: number): number {
  return position === 0 ? 0 : text.lastIndexOf('\n', position - 1) + 1; // it takes a negative start for 0
}

export function lineEnd(text: string, position: number): number {
  const end = text.indexOf('\n', position);
  return end < 0 ? text.length : end;
}

/** The lines around a span, up to the next empty ones. An empty line is on its own. */
export function paragraphAround(text: string, { from, to }: Span): Span {
  const isEmpty = (position: number) => text.slice(lineStart(text, position), lineEnd(text, position)).trim() === '';
  let start = lineStart(text, from);
  let end = lineEnd(text, to);
  if (!isEmpty(from)) while (start > 0 && !isEmpty(start - 1)) start = lineStart(text, start - 1);
  if (!isEmpty(to)) while (end < text.length && !isEmpty(end + 1)) end = lineEnd(text, end + 1);
  return { from: start, to: end };
}
