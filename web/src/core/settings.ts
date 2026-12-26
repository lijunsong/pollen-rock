import { Store } from './store';

export interface Settings {
  /** Renaming or deleting a source also deletes the file rendered from it. */
  readonly deleteOutput: boolean;
}

export const DEFAULT_SETTINGS: Settings = { deleteOutput: true };

/** The part of localStorage that we use. */
export interface SettingsStorage {
  getItem(key: string): string | null;
  setItem(key: string, value: string): void;
}

const KEY = 'pollen-rock.settings';

/** Settings that are written to `storage` whenever they change. */
export function storedSettings(storage: SettingsStorage): Store<Settings> {
  const settings = new Store(read(storage));
  settings.subscribe(() => {
    try {
      storage.setItem(KEY, JSON.stringify(settings.get()));
    } catch {
      // Browsers can refuse to store anything; then settings last until the page is closed.
    }
  });
  return settings;
}

function read(storage: SettingsStorage): Settings {
  try {
    const stored: unknown = JSON.parse(storage.getItem(KEY) ?? '{}');
    if (typeof stored === 'object' && stored && 'deleteOutput' in stored && typeof stored.deleteOutput === 'boolean') {
      return { deleteOutput: stored.deleteOutput };
    }
  } catch {
    // unreadable: use the defaults
  }
  return DEFAULT_SETTINGS;
}
