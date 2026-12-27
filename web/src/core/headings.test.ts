import { expect, it, vi } from 'vitest';
import type { Value } from '../protocol/messages';
import { FakeApi } from './fakeApi';
import { TagLibrary } from './library';
import { Headings, isHeading } from './headings';
import type { Trace } from './trace';

const symbol = (text: string): Value => ({ kind: 'symbol', text });
const string = (text: string): Value => ({ kind: 'string', text, truncated: false });
const element = (name: string): Value => ({ kind: 'list', items: [symbol(name), string('x')], truncated: false });

function traceOf(text: string, returned: readonly Value[]): Trace {
  const starts = [...text.matchAll(/◊/g)].map(({ index }) => index);
  return {
    text, status: 'done', truncated: false, error: null,
    calls: returned.map((value, i) => {
      const from = starts[i] ?? 0;
      return { name: 'f', args: [], kwargs: [], span: { from, to: text.indexOf('}', from) + 1 }, outcome: { kind: 'returned', values: [value] } };
    }),
  };
}

it('knows a heading by what its tag was seen to make', async () => {
  const api = new FakeApi();
  api.files.set('pollen.rkt', '(define (section . xs) xs) (define (h2 . xs) xs)').set('a.html.pm', '◊section{a}').set('b/pollen.rkt', '').set('b/b.html.pm', '');
  const library = new TagLibrary(api);
  await library.load();
  const { index } = library.state.get();
  const headings = new Headings();
  const areHeadings = (names: readonly string[], path = 'a.html.pm') => names.filter((name) => isHeading(name, path, headings.state.get(), index));

  // Before anything ran, only plain HTML is known, and not what a function of the same name does
  expect(areHeadings(['section', 'h2', 'h1', 'title', 'em'])).toEqual(['h1', 'title']);

  const changed = vi.fn();
  headings.state.subscribe(changed);
  const trace = traceOf('◊section{a} ◊h2{b} ◊key{c} ◊chapter{d}', [element('h3'), element('span'), string('<h2>c</h2>'), string('<h2>d and more')]);
  headings.learn(trace, 'a.html.pm', index);
  headings.learn(trace, 'a.html.pm', index);
  expect(changed).toHaveBeenCalledTimes(1);
  expect(areHeadings(['section', 'h2', 'key', 'chapter'])).toEqual(['section', 'key', 'chapter']);
  // Where the same names have no function, or mean another one
  expect(areHeadings(['section', 'h2'], 'b/b.html.pm')).toEqual(['h2']);
});
