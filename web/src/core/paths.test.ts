import { expect, it } from 'vitest';
import { affects, ancestors, movedPath, nameOf, outputOf, parentOf, stem } from './paths';

it('ancestors', () => {
  expect(ancestors('a/b/c.pm')).toEqual(['a', 'a/b']);
  expect(ancestors('c.pm')).toEqual([]);
});

it('parentOf and nameOf', () => {
  expect(['a/b/c.pm', 'c.pm'].map(parentOf)).toEqual(['a/b', '']);
  expect(['a/b/c.pm', 'c.pm'].map(nameOf)).toEqual(['c.pm', 'c.pm']);
});

it('movedPath follows a file and the directories it is in, and nothing else', () => {
  expect(movedPath('a/b/c', 'a/b/c', 'd')).toBe('d');
  expect(movedPath('a/b/c', 'a', 'x/y')).toBe('x/y/b/c');
  expect(movedPath('ab/c', 'a', 'x')).toBe('ab/c');
});

it('stem', () => {
  const text = (path: string) => path.slice(stem(path).from, stem(path).to);
  expect(text('dir.d/page.html.pm')).toBe('page');
  expect(text('dir/README')).toBe('README');
  expect(text('.gitignore')).toBe('.gitignore');
  expect(text('dir/')).toBe('');
});

it('outputOf', () => {
  expect(['a.html.pm', 'd.d/s.css.pp', 'a_html.pmd', 'i.ptree', 'a.html', 'd/.pm'].map(outputOf)).toEqual([
    'a.html', 'd.d/s.css', 'a.html', null, null, null,
  ]);
});

it('affects', () => {
  const affecting = (document: string) =>
    ['pollen.rkt', 'a/pollen.rkt', 'a/template.html.p', 'ab/pollen.rkt', 'a/other.rkt'].filter((path) => affects(path, document));
  expect(affecting('a/b/c.html.pm')).toEqual(['pollen.rkt', 'a/pollen.rkt', 'a/template.html.p']);
  expect(affecting('c.html.pm')).toEqual(['pollen.rkt']);
  expect(affecting('a/s.css.pp')).toEqual(['pollen.rkt', 'a/pollen.rkt']);
});
