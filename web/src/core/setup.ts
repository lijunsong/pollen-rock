import { DEFAULT_COMMAND_CHAR, expressions } from './parser';
import { ancestors, joinPath } from './paths';
import { read } from './positions';

/** What a project can set in the `setup` submodule of a pollen.rkt, as far as the editor needs it. */
export interface Setup {
  readonly commandChar: string;
  /** What poly sources are rendered to. */
  readonly polyTargets: readonly string[];
}

/** Of Pollen, for what a project does not set. */
export const DEFAULT_SETUP: Setup = { commandChar: DEFAULT_COMMAND_CHAR, polyTargets: ['html'] };

export const SETUP_FILE = 'pollen.rkt';

/** Reads a pollen.rkt without running it, so only values that are written out are found. */
export function setupIn(text: string): Setup {
  const settings = new Map<string, string>();
  for (const form of expressions(text)) {
    const [kind, name, ...body] = expressions(text, form);
    if (!kind || !name || !/^module[*+]?$/.test(read(text, kind)) || read(text, name) !== 'setup') continue;
    for (const definition of body) {
      const [define, key, value] = expressions(text, definition);
      if (define && key && value && read(text, define) === 'define') settings.set(read(text, key), read(text, value));
    }
  }
  const commandChar = /^#\\(\S)$/u.exec(settings.get('command-char') ?? '')?.[1];
  const polyTargets = /^(?:'|\(quote\s|\(list\s)[\s('\w-]+\)+$/.exec(settings.get('poly-targets') ?? '')?.[0]
    .replace(/^\((?:quote|list)\s/, '').match(/[\w-]+/g);
  return { commandChar: commandChar ?? DEFAULT_SETUP.commandChar, polyTargets: polyTargets ?? DEFAULT_SETUP.polyTargets };
}

/** The pollen.rkt that Pollen uses for a file: the closest one above it. */
export function setupOf(path: string, exists: (path: string) => boolean): string | null {
  const directories = ['', ...ancestors(path)].reverse();
  return directories.map((directory) => joinPath(directory, SETUP_FILE)).find(exists) ?? null;
}
