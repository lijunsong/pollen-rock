/** The part of localStorage that we use. */
export interface BrowserStorage {
  getItem(key: string): string | null;
  setItem(key: string, value: string): void;
}

/** One that forgets everything when the page is closed. */
export function memoryStorage(): BrowserStorage {
  const values = new Map<string, string>();
  return { getItem: (key) => values.get(key) ?? null, setItem: (key, value) => { values.set(key, value); } };
}

/** What was stored, which anything can have written. Null if there is nothing that makes sense. */
export function stored(storage: BrowserStorage, key: string): unknown {
  try {
    return JSON.parse(storage.getItem(key) ?? 'null');
  } catch {
    return null;
  }
}

export function store(storage: BrowserStorage, key: string, value: unknown): void {
  try {
    storage.setItem(key, JSON.stringify(value));
  } catch {
    // Browsers can refuse to store anything; then it lasts until the page is closed.
  }
}

export const isString = (value: unknown): value is string => typeof value === 'string';
