import { expect, test } from 'vitest';
import { rangeToSpan, toCodePoints } from './positions';

test('server and editor positions agree around adjacent pairs and lone surrogates', () => {
  const text = '◊文😀🚀x\uD800y\uDC00🪶';
  const span = rangeToSpan(text);
  const points = Array.from(text);
  for (let i = 0; i <= points.length; i++) {
    const offset = points.slice(0, i).join('').length;
    expect(toCodePoints(text, offset)).toBe(i);
    expect(span([i, points.length])).toEqual({ from: offset, to: text.length });
  }
});
