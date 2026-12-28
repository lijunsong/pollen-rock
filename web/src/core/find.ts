import { commands } from './commands';
import { joinPath, nameOf, parentOf } from './paths';
import { count } from './words';
import type { Workspace } from './workspace';

export interface Found {
  readonly id: string;
  readonly group: 'Commands' | 'Files' | 'Tags';
  readonly title: string;
  readonly detail: string;
  run(): unknown;
}

const MOST_PER_GROUP = 8;

/** Everything that matches what was typed in the search box, best matches first. `paths` are those that the server found. */
export function find(workspace: Workspace, query: string, paths: readonly string[]): Found[] {
  const words = query.toLowerCase().split(/\s+/).filter((word) => word !== '');
  const best = <T>(candidates: readonly T[], rankOfOne: (one: T) => number | null, show: (one: T) => Found) =>
    candidates
      .flatMap((one) => {
        const rank = rankOfOne(one);
        return rank === null ? [] : [{ one, rank }];
      })
      .sort((a, b) => b.rank - a.rank)
      .slice(0, words.length === 0 ? MOST_PER_GROUP / 2 : MOST_PER_GROUP)
      .map(({ one }) => show(one));

  const { index } = workspace.library.state.get();
  return [
    ...best(
      commands.filter((command) => command.hidden !== true && command.isEnabled(workspace)),
      ({ title, group }) => rankOf(`${title} ${group}`, words),
      (command) => ({ id: command.id, group: 'Commands', title: command.title, detail: command.group, run: () => command.run(workspace) }),
    ),
    ...best(
      filesOf(workspace, paths),
      // The directory counts only when the name alone does not have all the words
      (path) => rankOf(nameOf(path), words) ?? (rankOf(path, words) === null ? null : 0),
      (path) => ({ id: `file ${path}`, group: 'Files', title: nameOf(path), detail: parentOf(path), run: () => workspace.open(path) }),
    ),
    ...best(
      index.tags,
      ({ name }) => rankOf(name, words),
      ({ id, name, uses }) => ({ id: `tag ${id}`, group: 'Tags', title: name, detail: count(uses, 'use'), run: () => { workspace.showTag(id); } }),
    ),
  ];
}

/** `rank-of` in rpc/project.rkt does the same for files. Null if a word is missing. More if words are found at the start of a name. */
function rankOf(name: string, words: readonly string[]): number | null {
  const text = name.toLowerCase();
  let rank = 1;
  for (const word of words) {
    const at = text.indexOf(word);
    if (at < 0) return null;
    rank += at === 0 ? 3 : /[^\p{L}\p{N}]/u.test(text[at - 1] ?? '') ? 2 : 1;
  }
  return rank;
}

/** What is known already is there without waiting for the server. Open files come first. */
function filesOf(workspace: Workspace, paths: readonly string[]): string[] {
  const { directories } = workspace.project.state.get();
  const listed = [...directories].flatMap(([directory, entries]) =>
    [...entries].filter(([, role]) => role === 'source' || role === 'file').map(([name]) => joinPath(directory, name)));
  return [...new Set([...workspace.state.get().tabs.map((tab) => tab.path), ...paths, ...listed])];
}
