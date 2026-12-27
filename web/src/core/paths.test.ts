import { expect, it } from 'vitest';
import { ancestors, distinctNames, isTemplateFor, movedPath, nameOf, nameParts, outputKind, outputOf, outputsOf, parentOf, stem } from './paths';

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
  // As in the test of `output-of` in rpc/files.rkt, which decides what is deleted with a source
  const paths = ['a.html.pm', 'd/s.css.pp', 'a_html.pmd', 'i.ptree', 'x.poly.pm', 'x_poly.pp', 'a.html', 'pollen.rkt', 'a.js.p', 'm.scrbl', 'd/.pm'];
  expect(paths.map(outputOf)).toEqual(['a.html', 'd/s.css', 'a.html', null, null, null, null, null, 'a.js', 'm.html', null]);
});

it('outputsOf', () => {
  const outputs = (path: string) => outputsOf(path, ['html', 'ltx']);
  expect(['d/x.poly.pm', 'x_poly.pp', 'a.html.pm', 'i.ptree'].map(outputs)).toEqual([['d/x.html', 'd/x.ltx'], ['x.html', 'x.ltx'], ['a.html'], []]);
});

it('outputKind', () => {
  expect(['a.html', 'a.xhtml', 'a.pdf', 'a.svg', 'a.ltx', 'feed.xml', 'robots', 'html'].map(outputKind))
    .toEqual(['page', 'page', 'browser', 'browser', 'text', 'text', 'text', 'text']);
});

it('nameParts', () => {
  expect(['a.html.pm', 'x.poly.pmd', 's.css.pp', 'index.ptree', 'a.html', '.pm'].map(nameParts))
    .toEqual([['a.html', '.pm'], ['x.poly', '.pmd'], ['s.css', '.pp'], ['index.ptree', ''], ['a.html', ''], ['.pm', '']]);
});

it('distinctNames', () => {
  expect(distinctNames(['index.html.pm', 'a/index.html.pm', 'a/b/index.html.pm', 'c.html.pm']))
    .toEqual(['index.html.pm (project root)', 'index.html.pm (a)', 'index.html.pm (a/b)', 'c.html.pm']);
});

it('isTemplateFor', () => {
  const templates = (document: string) =>
    ['template.html', 'a/template.html.p', 'ab/template.html', 'a/other.html'].filter((path) => isTemplateFor(path, document));
  expect(templates('a/b/c.html.pm')).toEqual(['template.html', 'a/template.html.p']);
  expect(templates('c.html.pm')).toEqual(['template.html']);
  expect(templates('a/s.css.pp')).toEqual([]);
});
