import type { Entry } from '../protocol/messages';
import { joinPath, withoutOutputs } from './paths';
import type { TagIndex } from './tags';

/** The two parts of the list of files: what Pollen renders, and the rest. */
export type Section = 'sources' | 'others';

export interface Listed extends Entry {
  readonly path: string;
}

/** Numbers in order. Kept, because making one for each comparison takes longer than all the rest. */
const byName = new Intl.Collator(undefined, { numeric: true });

/** What to list of a directory. Its order and names are those of the files, which people chose for this. */
export function listing(directory: string, entries: readonly Entry[], index: TagIndex): Record<Section, Listed[]> {
  const { polyTargets } = index.setupFor(joinPath(directory, 'any'));
  const all = withoutOutputs(entries, polyTargets).map((entry): Listed => ({ ...entry, path: joinPath(directory, entry.name) }));
  const rank = ({ kind }: Listed) => (kind === 'directory' ? 0 : 1);
  all.sort((a, b) => rank(a) - rank(b) || byName.compare(a.name, b.name));
  const isSource = ({ path, kind }: Listed) => (kind === 'directory' ? index.directoriesWithSources.has(path) : index.isRendered(path));
  return { sources: all.filter(isSource), others: all.filter((one) => !isSource(one)) };
}
