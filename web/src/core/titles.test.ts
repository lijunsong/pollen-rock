import { expect, it } from 'vitest';
import { parse } from './parser';
import { isForReaders, labelOf, labelsOf, titleIn } from './titles';

it.each([
  ['a.html.pm', '#lang pollen\n◊title{Why  Another\nEditor}\n◊title{Second}', 'Why Another Editor'],
  ['a.html.pm', '◊Title{3.1.1 局部}', '3.1.1 局部'],
  ['a.html.pm', '◊(define-meta title "Say \\"hi\\"")', 'Say "hi"'],
  ['a.html.pm', '◊(define-meta title "Two\\nlines")', 'Two lines'],
  ['a.html.pm', '◊(define-meta title (string-append "a" "b"))', null],
  ['a.html.pm', '◊(define-meta template "t.html") ◊(define-meta title "T")', 'T'],
  ['a.html.pm', '◊define-meta[title]{About}', 'About'],
  ['a.html.pm', '◊title{With ◊em{a tag}}', null], // what that gives is only known by running it
  ['a.html.pm', '◊em{◊title{inside}} ◊title{}', null],
  ['a.html.pm', '# Not Markdown', null],
  ['a.html.pmd', 'x\n\n## Keys ##\n# More', 'Keys'],
  ['a.html.pmd', '# Press ◊key{Enter}', null],
  ['a.html.pmd', '◊(define-meta title "Work")\n# Other', 'Work'],
])('finds the title in %s: %s', (path, text, title) => {
  expect(titleIn(path, text, parse(text))).toBe(title);
});

it('calls pages by their title, and other files by their name', () => {
  expect(labelOf('cses/1093.two-sets.html.pm', null)).toBe('1093.two-sets');
  expect(labelOf('index_html.pp', null)).toBe('index');
  expect(labelOf('a.html.pm', 'A')).toBe('A');
  expect(labelOf('css/a.css.pp', 'A')).toBe('a.css.pp');
  expect([labelOf('cv.pdf.pm', 'CV'), labelOf('cv.pdf.pm', null), labelOf('post.poly.pm', null)]).toEqual(['CV', 'cv.pdf', 'post.poly']);
  expect(['a.html.pm', 'a.html', 'a_html.pp', 'cv.pdf.pm', 'n.txt.pmd', 'post.poly.pm'].every(isForReaders)).toBe(true);
  expect(['template.html.p', 'a.css.pp', 'pollen.rkt', 'index.ptree'].some(isForReaders)).toBe(false);
});

it('tells files with the same title apart', () => {
  const titles = new Map([['a.html.pm', 'One'], ['b.html.pm', 'One'], ['x/a.html.pm', 'Two'], ['y/a.html.pm', 'Two'], ['index.html.pm', 'Three']]);
  expect(labelsOf([...titles.keys()], (path) => titles.get(path) ?? null))
    .toEqual(['One (a.html.pm)', 'One (b.html.pm)', 'Two (x)', 'Two (y)', 'Three']);
});
