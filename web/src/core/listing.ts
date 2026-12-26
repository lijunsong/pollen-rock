import type { Entry } from '../protocol/messages';
import { joinPath, withoutOutputs } from './paths';
import type { TagIndex } from './tags';
import { isForReaders } from './titles';

/** The two parts of the list of files. */
export type Section = 'pages' | 'others';

export interface Listed extends Entry {
  readonly path: string;
  readonly label: string;
}

/** Kept, because making one for each comparison takes longer than all the rest. */
const byLabel = new Intl.Collator(undefined, { numeric: true });

/** What to list of a directory: what is written, and apart from it what that is made with. */
export function listing(directory: string, entries: readonly Entry[], index: TagIndex): Record<Section, Listed[]> {
  const all = withoutOutputs(entries).map((entry): Listed => {
    const path = joinPath(directory, entry.name);
    return { ...entry, path, label: entry.kind === 'directory' ? entry.name : index.labelOf(path) };
  });
  const rank = ({ kind }: Listed) => (kind === 'directory' ? 0 : 1);
  all.sort((a, b) => rank(a) - rank(b) || byLabel.compare(a.label, b.label));
  const isPage = ({ path, kind }: Listed) => (kind === 'directory' ? index.directoriesWithPages.has(path) : isForReaders(path));
  return { pages: all.filter(isPage), others: all.filter((one) => !isPage(one)) };
}
