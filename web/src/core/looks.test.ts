import { expect, it, vi } from 'vitest';
import type { Value } from '../protocol/messages';
import { FakeApi } from './fakeApi';
import { TagLibrary } from './library';
import { lookFor, Looks } from './looks';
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

it('draws a tag as what it was seen to make', async () => {
  const api = new FakeApi();
  api.files.set('pollen.rkt', '(define (section . xs) xs) (define (em . xs) xs)').set('a.html.pm', '◊section{a}').set('b/pollen.rkt', '').set('b/b.html.pm', '');
  const library = new TagLibrary(api);
  await library.load();
  const { index } = library.state.get();
  const looks = new Looks();
  const look = (name: string, path = 'a.html.pm') => lookFor(name, path, looks.state.get(), index);

  // Before anything ran, only plain HTML is known, and not what a function of the same name does
  expect(['section', 'em', 'strong', 'title', 'div'].map((name) => look(name))).toEqual([null, null, 'strong', 'title', null]);

  const changed = vi.fn();
  looks.state.subscribe(changed);
  const trace = traceOf('◊section{a} ◊em{b} ◊key{c} ◊listing{d} ◊strongly{e} ◊long{f}', [element('h3'), element('span'), string('<kbd>c</kbd>'), element('pre'), string('**e**'), string('<h2>f and more')]);
  looks.learn(trace, 'a.html.pm', index);
  looks.learn(trace, 'a.html.pm', index);
  expect(changed).toHaveBeenCalledTimes(1);
  expect(['section', 'em', 'key', 'listing', 'strongly', 'long'].map((name) => look(name))).toEqual(['h3', null, 'code', 'code', 'strong', 'h2']);
  // Where the same names have no function, or mean another one
  expect(['section', 'em'].map((name) => look(name, 'b/b.html.pm'))).toEqual([null, 'emphasis']);
});
