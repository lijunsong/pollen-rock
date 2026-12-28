import { expect, it } from 'vitest';
import { DEFAULT_SETTINGS, fontFamily, storedSettings } from './settings';

function memory(initial?: string) {
  let value = initial ?? null;
  return { getItem: () => value, setItem: (_: string, next: string) => { value = next; } };
}

it('remembers changes', () => {
  const storage = memory();
  expect(storedSettings(storage).get()).toEqual(DEFAULT_SETTINGS);
  const changes = { deleteOutput: false, suggestBeginning: false, focus: true, focusOn: 'line', maximize: true, maximizeTo: 'screen', editorFont: 'Menlo', lineLength: 100 } as const;
  storedSettings(storage).update(changes);
  expect(storedSettings(storage).get()).toEqual({ ...DEFAULT_SETTINGS, ...changes });
});

it('stores only what is not as usual', () => {
  const storage = memory();
  const settings = storedSettings(storage);
  settings.update({ focus: true, editorFont: 'Menlo' });
  settings.update({ editorFont: DEFAULT_SETTINGS.editorFont });
  expect(storage.getItem()).toBe('{"focus":true}');
});

it.each(['not json', 'null', '[]', '{"deleteOutput":"no"}', '{"colours":"pink"}', '{"focusOn":"word","maximizeTo":1}', '{"lineLength":"90"}', '{"lineLength":0,"editorFont":7}'])('ignores %s', (stored) => {
  expect(storedSettings(memory(stored)).get()).toEqual(DEFAULT_SETTINGS);
});

it.each([
  ['Menlo', '"Menlo", "Usual", monospace'],
  [' "Fira Code",  Menlo ,', '"Fira Code", "Menlo", "Usual", monospace'],
  ['system-ui', 'system-ui, "Usual", monospace'],
  ['', '"Usual", monospace'],
  ['"; } \\', '"; }", "Usual", monospace'], // still a name, and not the end of the rule
  ['ibm plex sans', '"IBM Plex Sans Variable", "Usual", monospace'], // which we bring
])('makes a list of fonts from %j', (list, expected) => {
  expect(fontFamily(list, 'Usual, monospace')).toBe(expected);
});

it('works without storage', () => {
  const refuse = () => { throw new Error('denied'); };
  const settings = storedSettings({ getItem: refuse, setItem: refuse });
  settings.update({ deleteOutput: false });
  expect(settings.get().deleteOutput).toBe(false);
});
