import { expect, it } from 'vitest';
import { FakeApi } from './fakeApi';
import { TagLibrary } from './library';
import { listing } from './listing';

async function listed(files: readonly string[], setup = '', directory = '') {
  const api = new FakeApi();
  api.files.set('pollen.rkt', setup);
  for (const path of files) {
    api.files.set(path, path === 'index.html.pm' ? '◊(define-meta template "cover.html")' : '');
    if (path.includes('/')) api.directories.add(path.slice(0, path.indexOf('/')));
  }
  const library = new TagLibrary(api);
  await library.load();
  const { sources, others } = listing(directory, (await api.list(directory)).entries, library.state.get().index);
  return { sources: sources.map(({ name }) => name), others: others.map(({ name }) => name) };
}

it('lists what Pollen renders by the names of the files, with numbers in order, and the rest apart', async () => {
  expect(await listed([
    '10-end.html.pm', '9-middle.html.pmd', 'Appendix.html.pm', 'index.html.pm', 'index.ptree', 'style.css.pp', 'lib.js.p',
    'cover.html.p', 'template.html.p', 'logo.svg', 'notes/a.html.pm', 'fonts/x.woff',
  ])).toEqual({
    sources: ['notes', '9-middle.html.pmd', '10-end.html.pm', 'Appendix.html.pm', 'index.html.pm', 'index.ptree', 'lib.js.p', 'style.css.pp'],
    others: ['fonts', 'cover.html.p', 'logo.svg', 'pollen.rkt', 'template.html.p'],
  });
});

it('leaves out output files, those of each target too', async () => {
  const files = ['a.html.pm', 'a.html', 'b.poly.pm', 'b.html', 'b.ltx', 'b.pdf', 'lib.js.p', 'lib.js', 'own.html'];
  const setup = "(module setup racket/base (provide (all-defined-out)) (define poly-targets '(html ltx)))";
  expect(await listed(files, setup)).toEqual({ sources: ['a.html.pm', 'b.poly.pm', 'lib.js.p'], others: ['b.pdf', 'own.html', 'pollen.rkt'] });
  expect((await listed(files.map((path) => `posts/${path}`), setup, 'posts')).others).toEqual(['b.pdf', 'own.html']);
  expect((await listed(files)).others).toEqual(['b.ltx', 'b.pdf', 'own.html', 'pollen.rkt']); // html is what Pollen assumes
});
