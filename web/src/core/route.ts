import { getCommand } from './commands';
import { isProjectPath, nameOf } from './paths';
import type { Layout, WorkspaceState } from './workspace';

/** What is in front of the user, as far as an address tells: enough to show it again after a reload. */
export type Route =
  /** `path`: null while no file is open. */
  | { readonly screen: 'write'; readonly path: string | null; readonly layout: Layout }
  /** `tag`: its id, or null for whichever is shown first. */
  | { readonly screen: 'tags'; readonly tag: string | null }
  | { readonly screen: 'server' };

/** Where nothing is open. */
const START: Route = { screen: 'write', path: null, layout: 'text' };

export function routeOf({ screen, opening, document, layout, tag }: WorkspaceState): Route {
  switch (screen) {
    case 'write': {
      const path = opening ?? document?.path ?? null;
      return path === null ? START : { screen, path, layout };
    }
    case 'tags':
      return { screen, tag };
    case 'server':
      return { screen };
    default:
      return screen satisfies never;
  }
}

/**
 * The query of an address, with its "?", or "". Everything is in the query, because the server
 * need not know about it, and because ids of tags have a "#" and paths of files any extension.
 */
export function addressOf(route: Route): string {
  switch (route.screen) {
    case 'write':
      if (route.path === null) return query({ screen: 'write' });
      return query({ file: route.path, ...(route.layout !== 'text' && { view: route.layout }) });
    case 'tags':
      return query({ screen: 'tags', ...(route.tag !== null && { tag: route.tag }) });
    case 'server':
      return query({ screen: 'server' });
    default:
      return route satisfies never;
  }
}

function query(values: Readonly<Record<string, string>>): string {
  // A "/" is allowed there, and easier to read
  return `?${Object.entries(values).map(([name, value]) => `${name}=${encodeURIComponent(value).replaceAll('%2F', '/')}`).join('&')}`;
}

/** What the browser calls the place, on its tab and in its history. What differs comes first, as tabs are narrow. */
export function titleOf(route: Route): string {
  const name = placeOf(route);
  return name === null ? 'Pollen Rock' : `${name} – Pollen Rock`;
}

function placeOf(route: Route): string | null {
  switch (route.screen) {
    case 'write':
      return route.path === null ? null : nameOf(route.path);
    case 'tags':
      return getCommand('view.tags').title;
    case 'server':
      return getCommand('view.server').title;
    default:
      return route satisfies never;
  }
}

/** Anyone can write an address. One that makes no sense leads to the start. None at all is for `lastRoute`. */
export function routeAt(address: string): Route {
  const values = new URLSearchParams(address);
  const screen = values.get('screen');
  if (screen === 'tags') return { screen, tag: values.get('tag') };
  if (screen === 'server') return { screen };
  const path = values.get('file');
  if (path === null || !isProjectPath(path)) return START;
  const view = values.get('view');
  return { screen: 'write', path, layout: view === 'both' || view === 'page' ? view : 'text' };
}

/**
 * Whether only the look of a place changed, or its name, so that there is nothing to go back to:
 * a file with its page beside it, or a file that was renamed.
 */
export function isSamePlace(before: WorkspaceState, after: WorkspaceState): boolean {
  if (before.screen !== after.screen) return false;
  switch (after.screen) {
    case 'write':
      return before.document === after.document && (after.opening === null || after.opening === before.opening);
    case 'tags':
      return before.tag === after.tag;
    case 'server':
      return true;
    default:
      return after.screen satisfies never;
  }
}
