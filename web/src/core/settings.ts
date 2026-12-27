import { Store } from './store';

export interface Settings {
  /** Renaming or deleting a source also deletes the file rendered from it. */
  readonly deleteOutput: boolean;
  /** Typing "{" or a quote also types its other half. */
  readonly closeBrackets: boolean;
  /** Typing "@" gives the command character. */
  readonly typeWithAt: boolean;
  readonly colours: Colours;
  /** All but the paragraph with the cursor steps back. */
  readonly focus: boolean;
  /** The side bar and the tabs are there only when someone reaches for them. */
  readonly maximize: boolean;
}

export type Colours = 'system' | 'light' | 'dark';

export function isColours(value: unknown): value is Colours {
  return value === 'system' || value === 'light' || value === 'dark';
}

export const DEFAULT_SETTINGS: Settings = {
  deleteOutput: true,
  closeBrackets: true,
  typeWithAt: true,
  colours: 'system',
  focus: false,
  maximize: false,
};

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
  let stored: unknown;
  try {
    stored = JSON.parse(storage.getItem(KEY) ?? '{}');
  } catch {
    // unreadable: use the defaults
  }
  const given = new Map(Object.entries(typeof stored === 'object' && stored ? stored : {}));
  const flag = (name: Exclude<keyof Settings, 'colours'>): boolean => {
    const value: unknown = given.get(name);
    return typeof value === 'boolean' ? value : DEFAULT_SETTINGS[name];
  };
  const colours: unknown = given.get('colours');
  return {
    deleteOutput: flag('deleteOutput'),
    closeBrackets: flag('closeBrackets'),
    typeWithAt: flag('typeWithAt'),
    colours: isColours(colours) ? colours : DEFAULT_SETTINGS.colours,
    focus: flag('focus'),
    maximize: flag('maximize'),
  };
}
