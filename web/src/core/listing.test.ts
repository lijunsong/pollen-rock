import { expect, it } from 'vitest';
import { FakeApi } from './fakeApi';
import { TagLibrary } from './library';
import { listing } from './listing';

it('lists pages by title, apart from what they are made with', async () => {
  const api = new FakeApi();
  api.files
    .set('b.html.pm', '◊title{Exercise 10}').set('c.html.pmd', '# Exercise 9').set('b.html', 'x')
    .set('pollen.rkt', '').set('template.html.p', '').set('notes/old/n.html.pm', '').set('cv.pdf.pm', '◊title{My CV}').set('css/a.css.pp', '');
  api.directories.add('notes').add('notes/old').add('css');
  const library = new TagLibrary(api);
  await library.load();
  const { entries } = await api.list('');
  const { pages, others } = listing('', entries, library.state.get().index);
  expect(pages.map(({ path, label }) => [path, label])).toEqual([
    ['notes', 'notes'], ['c.html.pmd', 'Exercise 9'], ['b.html.pm', 'Exercise 10'], ['cv.pdf.pm', 'My CV'],
  ]);
  expect(others.map(({ label }) => label)).toEqual(['css', 'pollen.rkt', 'template.html.p']);
});
