import type { Value } from '../protocol/messages';
import { difference, paragraphAround, read, type Span } from './positions';
import type { Trace } from './trace';

/** An element of a rendered page, as far as needed to find what made it. */
export interface PageElement {
  readonly tag: string;
  readonly text: string;
}

/**
 * Pages do not say which command made which element, so the two are matched by
 * the tag and the text. A template or `root` function can change the text; then
 * nothing matches. Equal ones are told apart by their order.
 */
export function spanOfElement(trace: Trace, elements: readonly PageElement[], index: number): Span | null {
  const element = elements[index];
  if (!element) return null;
  const key = keyOf(element.tag, element.text);
  const nth = elements.slice(0, index).filter(({ tag, text }) => keyOf(tag, text) === key).length;
  const made = results(trace).filter((result) => result.key === key);
  return (made[nth] ?? made.at(-1))?.span ?? null;
}

/** The element that a command made, by its number in the page. */
export function elementOfSpan(trace: Trace, elements: readonly PageElement[], span: Span): number | null {
  const all = results(trace);
  const own = all.find((result) => result.span.from === span.from && result.span.to === span.to);
  if (!own) return null;
  const nth = all.filter(({ key }) => key === own.key).indexOf(own);
  const found = elements.flatMap(({ tag, text }, i) => (keyOf(tag, text) === own.key ? [i] : []));
  return found[nth] ?? found.at(-1) ?? null;
}

/**
 * What is new on a page since it was rendered last, by number. An element counts as
 * changed if its text did, and so do all that it is in. When most of the page is
 * another one, nothing in it is worth pointing out.
 */
export function newElements(before: readonly PageElement[], now: readonly PageElement[]): number[] {
  const exact = ({ tag, text }: PageElement) => `${tag} ${text}`;
  const known = new Set(before.map(exact));
  const found = now.flatMap((element, i) => (known.has(exact(element)) ? [] : [i]));
  return found.length > now.length / 2 ? [] : found;
}

/**
 * Which of several texts on a page a change to its source became most likely: the one that shares
 * the most words with the paragraph that was changed. The last of those that are equal, since a
 * table of contents comes before a heading. Null if nothing changed.
 */
export function editedAmong(texts: readonly string[], before: string, after: string): number | null {
  const change = difference(before, after);
  if (!change) return null;
  const words = wordsOf(read(after, paragraphAround(after, { from: change.from, to: change.from + change.insert.length })));
  let best: { readonly index: number; readonly likeness: number } | null = null;
  for (const [index, text] of texts.entries()) {
    const others = wordsOf(text);
    const shared = [...others].filter((word) => words.has(word)).length;
    const likeness = 2 * shared / Math.max(1, words.size + others.size);
    if (!best || likeness >= best.likeness) best = { index, likeness };
  }
  return best && best.index;
}

/** Chinese has no spaces, so each of its characters counts as a word. */
function wordsOf(text: string): Set<string> {
  return new Set(text.toLowerCase().match(/\p{Script=Han}|(?:(?!\p{Script=Han})[\p{L}\p{N}])+/gu) ?? []);
}

function results(trace: Trace): { readonly key: string; readonly span: Span }[] {
  return trace.calls
    .flatMap(({ outcome, span }) => {
      const value = outcome.kind === 'returned' && outcome.values.length === 1 ? outcome.values[0] : undefined;
      if (value?.kind === 'string') {
        const written = elementIn(value.text);
        return written ? [{ key: keyOf(written.tag, written.text), span }] : [];
      }
      const [tag] = value?.kind === 'list' ? value.items : [];
      return value && tag?.kind === 'symbol' ? [{ key: keyOf(tag.text, textOf(value)), span }] : [];
    })
    .sort((a, b) => a.span.from - b.span.from); // inner calls return before outer ones
}

/** What each notation becomes, for tags that return Markdown or HTML as text. */
const NOTATIONS: readonly (readonly [string, RegExp])[] = [
  ['strong', /^\*\*([^]+)\*\*$/], ['em', /^([*_])([^]+)\1$/], ['code', /^`([^`]+)`$/], ['a', /^\[([^]+)\]\([^)]*\)$/],
];

/** The element that Markdown or HTML makes, if it makes one. */
function elementIn(source: string): PageElement | null {
  const trimmed = source.trim();
  const html = /^<([a-z][\w-]*)(?:\s[^>]*)?>([^]*)<\/\1>$/i.exec(trimmed);
  if (html) return { tag: html[1] ?? '', text: (html[2] ?? '').replace(/<[^>]*>|&#?\w+;/g, '') };
  for (const [tag, notation] of NOTATIONS) {
    const text = notation.exec(trimmed)?.at(-1);
    if (text !== undefined) return { tag, text };
  }
  return null;
}

function textOf(value: Value): string {
  switch (value.kind) {
    case 'string':
      return value.text;
    case 'list': {
      const [, second, ...rest] = value.items;
      const isAttributes = second?.kind === 'list' && second.items.every((item) => item.kind === 'list');
      return (isAttributes ? rest : value.items.slice(1)).map(textOf).join('');
    }
    default:
      return '';
  }
}

/** The server cuts long values short, so only the start can be compared. */
const KEY_LENGTH = 80;

/** Without what typography changes: spaces, quotes, dashes and dots. */
function keyOf(tag: string, text: string): string {
  return `${tag.toLowerCase()} ${text.replace(/[^\p{L}\p{N}]/gu, '').slice(0, KEY_LENGTH)}`;
}
