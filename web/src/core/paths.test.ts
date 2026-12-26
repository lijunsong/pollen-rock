import { expect, it } from 'vitest';
import { ancestors, movedPath, stem } from './paths';

it('ancestors', () => {
  expect(ancestors('a/b/c.pm')).toEqual(['a', 'a/b']);
  expect(ancestors('c.pm')).toEqual([]);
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
