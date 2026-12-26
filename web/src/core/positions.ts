import type { Range } from '../protocol/messages';

export interface Span {
  readonly from: number;
  readonly to: number;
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
