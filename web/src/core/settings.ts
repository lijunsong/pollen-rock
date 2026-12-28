import { Store } from './store';

export interface Settings {
  /** Renaming or deleting a source also deletes the file rendered from it. */
  readonly deleteOutput: boolean;
  /** Typing "{" or a quote also types its other half. */
  readonly closeBrackets: boolean;
  /** Typing "@" gives the command character. */
  readonly typeWithAt: boolean;
  readonly colours: Colours;
  /** Names of fonts with commas between them, as in CSS. The first that there is counts. */
  readonly interfaceFont: string;
  readonly editorFont: string;
  /** How many characters fit in a line of text to write, if the window has room for them. */
  readonly lineLength: number;
  /** All but what the cursor is in steps back. */
  readonly focus: boolean;
  readonly focusOn: FocusOn;
  /** The side bar and the tabs are there only when someone reaches for them. */
  readonly maximize: boolean;
  readonly maximizeTo: MaximizeTo;
}

export type Colours = 'system' | 'light' | 'dark';
/** A line is what is between two line breaks, however often it is wrapped. */
export type FocusOn = 'paragraph' | 'line';
/** The screen, if the browser lets us. */
export type MaximizeTo = 'window' | 'screen';

/** The longest is wider than any window. */
export const LINE_LENGTH = { min: 30, max: 400 } as const;

export function isLineLength(value: unknown): value is number {
  return typeof value === 'number' && value >= LINE_LENGTH.min && value <= LINE_LENGTH.max;
}

export const DEFAULT_SETTINGS: Settings = {
  deleteOutput: true,
  closeBrackets: true,
  typeWithAt: true,
  colours: 'system',
  interfaceFont: 'IBM Plex Sans, Schibsted Grotesk, system-ui, sans-serif',
  editorFont: 'IBM Plex Mono, iA Writer Mono, monospace',
  lineLength: 80,
  focus: false,
  focusOn: 'paragraph',
  maximize: false,
  maximizeTo: 'window',
};

const GENERIC_FONT = /^(?:(?:ui-)?(?:serif|sans-serif|monospace)|ui-rounded|system-ui|cursive|fantasy|math)$/;

/** Variable fonts that come with the editor have other names than those that people know, and may have installed. */
const BUNDLED: ReadonlyMap<string, string> = new Map(
  ['IBM Plex Sans', 'Schibsted Grotesk'].map((name) => [name.toLowerCase(), `${name} Variable`]),
);

/**
 * A list of fonts that someone wrote, for CSS. With the usual ones after them, because
 * nobody says whether a font exists. Whatever is in it, the result is valid.
 */
export function fontFamily(list: string, usual: string): string {
  return `${list},${usual}`
    .split(',')
    .map((name) => name.replace(/["'\\]/g, '').trim())
    .filter((name) => name !== '')
    .map((name) => GENERIC_FONT.test(name) ? name : JSON.stringify(BUNDLED.get(name.toLowerCase()) ?? name))
    .join(', ');
}

/** The part of localStorage that we use. */
export interface SettingsStorage {
  getItem(key: string): string | null;
  setItem(key: string, value: string): void;
}

const KEY = 'pollen-rock.settings';

/** Settings that are written to `storage` whenever they change: only what someone chose, so that they get better defaults. */
export function storedSettings(storage: SettingsStorage): Store<Settings> {
  const settings = new Store(read(storage));
  settings.subscribe(() => {
    const usual = new Map<string, unknown>(Object.entries(DEFAULT_SETTINGS));
    const chosen = Object.entries(settings.get()).filter(([name, value]) => value !== usual.get(name));
    try {
      storage.setItem(KEY, JSON.stringify(Object.fromEntries(chosen)));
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
  const setting = <K extends keyof Settings>(name: K, isValid: (value: unknown) => value is Settings[K]): Settings[K] => {
    const value: unknown = given.get(name);
    return isValid(value) ? value : DEFAULT_SETTINGS[name];
  };
  return {
    deleteOutput: setting('deleteOutput', isBoolean),
    closeBrackets: setting('closeBrackets', isBoolean),
    typeWithAt: setting('typeWithAt', isBoolean),
    colours: setting('colours', isOneOf<Colours>('system', 'light', 'dark')),
    interfaceFont: setting('interfaceFont', isString),
    editorFont: setting('editorFont', isString),
    lineLength: setting('lineLength', isLineLength),
    focus: setting('focus', isBoolean),
    focusOn: setting('focusOn', isOneOf<FocusOn>('paragraph', 'line')),
    maximize: setting('maximize', isBoolean),
    maximizeTo: setting('maximizeTo', isOneOf<MaximizeTo>('window', 'screen')),
  };
}

const isBoolean = (value: unknown): value is boolean => typeof value === 'boolean';
const isString = (value: unknown): value is string => typeof value === 'string';
const isOneOf = <T extends string>(...values: readonly T[]) => (value: unknown): value is T => values.some((one) => one === value);
