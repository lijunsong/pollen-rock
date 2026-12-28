import { describe, expect, it } from 'vitest';
import { Bookmarks } from './bookmarks';
import { memoryStorage } from './storage';

/** Where `|` is in the first text, looked for in the second one. */
function found(marked: string, text: string): string | null {
  const bookmarks = new Bookmarks();
  bookmarks.put('site', 'a.pm', marked.replace('|', ''), marked.indexOf('|'));
  const position = bookmarks.positionIn('a.pm', text);
  return position === null ? null : `${text.slice(0, position)}|${text.slice(position)}`;
}

describe('a bookmark', () => {
  const long = 'Many words that are here, and more words that follow them.';

  it.each([
    ['at the end', 'one two|', 'one two', 'one two|'],
    ['at the start', '|one two', 'one two', '|one two'],
    ['after something was added before it', 'one |two', 'zero, one two', 'zero, one |two'],
    ['after what follows it changed', `${long} |two`, `${long} three`, `${long} |three`],
    ['after what precedes it changed', `one |${long}`, `three ${long}`, `three |${long}`],
    ['where the same words are elsewhere too', 'x\n\nx|\n\nx', 'x\n\nx\n\nx', 'x\n\nx|\n\nx'],
  ])('is found %s', (_, marked, text, expected) => {
    expect(found(marked, text)).toBe(expected);
  });

  it('is not found in another text', () => {
    expect(found('one |two', 'something else')).toBeNull();
    expect(found('|', 'something else')).toBeNull();
  });
});

it('knows the last file of each project', () => {
  const storage = memoryStorage();
  const bookmarks = new Bookmarks(storage);
  expect(bookmarks.lastIn('site')).toBeNull();
  bookmarks.put('site', 'a.pm', 'one', 1);
  bookmarks.put('site', 'b.pm', 'two', 2);
  bookmarks.put('other', 'c.pm', 'three', 3);
  expect(new Bookmarks(storage).lastIn('site')).toBe('b.pm');
  bookmarks.put('site', 'a.pm', 'one', 3);
  expect(bookmarks.lastIn('site')).toBe('a.pm');
  expect(bookmarks.positionIn('a.pm', 'one')).toBe(3);
});

it.each(['not json', '{}', 'null', '[1, null, {"project":"site"}]'])('ignores %s', (stored) => {
  const bookmarks = new Bookmarks({ getItem: () => stored, setItem: () => { throw new Error('full'); } });
  expect(bookmarks.lastIn('site')).toBeNull();
  bookmarks.put('site', 'a.pm', 'one', 1);
});
