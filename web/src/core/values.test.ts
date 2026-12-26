import { describe, expect, it } from 'vitest';
import type { Value } from '../protocol/messages';
import { formatValue, toHtml } from './values';

const string = (text: string): Value => ({ kind: 'string', text, truncated: false });
const symbol = (text: string): Value => ({ kind: 'symbol', text });
const list = (...items: Value[]): Value => ({ kind: 'list', items, truncated: false });

const link = list(
  symbol('a'),
  list(list(symbol('href'), string('/?a=1&b="2"'))),
  string('1 < 2 '),
  list(symbol('br')),
  list(symbol('em'), string('x')),
);

describe('formatValue', () => {
  it('writes values as Racket would', () => {
    expect(formatValue(list(symbol('em'), string('a "b"\n'), { kind: 'boolean', value: false }))).toBe(
      '(em "a \\"b\\"\\n" #f)',
    );
  });
  it('breaks long lists into lines', () => {
    expect(formatValue(list(symbol('p'), string('x'.repeat(40)), string('y'.repeat(40))))).toBe(
      `(p\n "${'x'.repeat(40)}"\n "${'y'.repeat(40)}")`,
    );
  });
  it('shows what was cut off', () => {
    expect(formatValue({ kind: 'list', items: [string('a')], truncated: true })).toBe('("a" …)');
  });
});

describe('toHtml', () => {
  it('converts X-expressions, escaping text and attributes', () => {
    expect(toHtml(link)).toBe('<a href="/?a=1&amp;b=&quot;2&quot;">1 &lt; 2 <br><em>x</em></a>');
  });
  it('knows entities', () => {
    expect(toHtml(list(symbol('p'), symbol('nbsp'), { kind: 'number', value: 8212 }))).toBe('<p>&nbsp;&#8212;</p>');
  });
  it('gives up on other values', () => {
    expect(toHtml(list(string('not'), string('a tag')))).toBeNull();
    expect(toHtml(list(symbol('em'), { kind: 'opaque', printed: '#<procedure>' }))).toBeNull();
  });
});
