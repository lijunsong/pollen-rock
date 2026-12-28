import { isString, memoryStorage, store, stored, type BrowserStorage } from './storage';

/** Where someone was in a file. */
export interface Bookmark {
  /** The name of the project, since one address can lead to another one tomorrow. */
  readonly project: string;
  readonly path: string;
  readonly position: number;
  /** What is around it, to find it again in a text that was changed elsewhere. */
  readonly before: string;
  readonly after: string;
}

const KEY = 'pollen-rock.bookmarks';
const MOST = 200;
/** How many characters on each side. */
const AROUND = 40;

export class Bookmarks {
  constructor(readonly storage: BrowserStorage = memoryStorage()) {}

  /** The latest first. Read each time, because other windows write there too. */
  #all(): readonly Bookmark[] {
    const all = stored(this.storage, KEY);
    return Array.isArray(all) ? all.filter(isBookmark) : [];
  }

  put(project: string, path: string, text: string, position: number): void {
    const others = this.#all().filter((one) => one.project !== project || one.path !== path);
    const before = text.slice(Math.max(0, position - AROUND), position);
    const after = text.slice(position, position + AROUND);
    store(this.storage, KEY, [{ project, path, position, before, after }, ...others].slice(0, MOST));
  }

  /** The file that someone was in last. */
  lastIn(project: string): string | null {
    return this.#all().find((one) => one.project === project)?.path ?? null;
  }

  /**
   * Where someone was in this text, if that is still there. The project need not be known: what
   * is around the place tells whether this is the file.
   */
  positionIn(path: string, text: string): number | null {
    for (const one of this.#all()) {
      const position = one.path === path ? find(text, one) : null;
      if (position !== null) return position;
    }
    return null;
  }
}

function find(text: string, { position, before, after }: Bookmark): number | null {
  for (const [words, offset] of [[before + after, before.length], [before, before.length], [after, 0]] as const) {
    const start = words.trim() === '' ? null : nearest(text, words, position - offset);
    if (start !== null) return start + offset;
  }
  return null;
}

/** Where the words are that are closest to a position. */
function nearest(text: string, words: string, position: number): number | null {
  const found = [text.lastIndexOf(words, position), text.indexOf(words, position)].filter((at) => at >= 0);
  return found.sort((a, b) => Math.abs(a - position) - Math.abs(b - position))[0] ?? null;
}

function isBookmark(value: unknown): value is Bookmark {
  if (typeof value !== 'object' || !value) return false;
  const { project, path, position, before, after }: Partial<Record<keyof Bookmark, unknown>> = value;
  return [project, path, before, after].every(isString) && Number.isInteger(position);
}
