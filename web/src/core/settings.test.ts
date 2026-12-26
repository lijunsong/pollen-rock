import { expect, it } from 'vitest';
import { DEFAULT_SETTINGS, storedSettings } from './settings';

function memory(initial?: string) {
  let value = initial ?? null;
  return { getItem: () => value, setItem: (_: string, next: string) => { value = next; } };
}

it('remembers changes', () => {
  const storage = memory();
  expect(storedSettings(storage).get()).toEqual(DEFAULT_SETTINGS);
  storedSettings(storage).update({ deleteOutput: false });
  expect(storedSettings(storage).get()).toEqual({ ...DEFAULT_SETTINGS, deleteOutput: false });
});

it.each(['not json', 'null', '[]', '{"deleteOutput":"no"}', '{"colours":"pink"}'])('ignores %s', (stored) => {
  expect(storedSettings(memory(stored)).get()).toEqual(DEFAULT_SETTINGS);
});

it('works without storage', () => {
  const refuse = () => { throw new Error('denied'); };
  const settings = storedSettings({ getItem: refuse, setItem: refuse });
  settings.update({ deleteOutput: false });
  expect(settings.get().deleteOutput).toBe(false);
});
