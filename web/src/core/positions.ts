import type { Range } from '../protocol/messages';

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

/** The one change that turns `before` into `after`, or null if they are the same. */
export function difference(before: string, after: string): Change | null {
  if (before === after) return null;
  const shorter = Math.min(before.length, after.length);
  let start = 0;
  while (start < shorter && before[start] === after[start]) start++;
  let end = 0;
  while (end < shorter - start && before.at(-1 - end) === after.at(-1 - end)) end++;
  return { from: start, to: before.length - end, insert: after.slice(start, after.length - end) };
}

export function applyChange(text: string, { from, to, insert }: Change): string {
  return text.slice(0, from) + insert + text.slice(to);
}

/** Counts in code points, as the server does. */
export function toCodePoints(text: string, position: number): number {
  return Array.from(text.slice(0, position)).length;
}

export function lineAt(text: string, position: number): number {
  return text.slice(0, position).split('\n').length;
}

/**
 * Converts the server's ranges, counted in code points, to positions in a
 * JavaScript string, where characters such as emoji take two units.
 */
export function rangeToSpan(text: string): (range: Range) => Span {
  // code point index of every character that takes two units
  const wide: number[] = [];
  let index = 0;
  for (const char of text) {
    if (char.length === 2) wide.push(index);
    index++;
  }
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
