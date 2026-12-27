import { addressOf, isSamePlace, routeAt, routeOf } from '../core/route';
import type { Workspace } from '../core/workspace';

/**
 * Shows what the address of this page says, and keeps it up to date, so that reloading leads to
 * the same place, and Back and Forward to the others. Returns how to stop.
 */
export function followAddress(workspace: Workspace): () => void {
  let address = '';
  const visit = () => {
    const route = routeAt(location.search);
    address = addressOf(route);
    void workspace.go(route);
  };
  let last = workspace.state.get();
  const write = () => {
    const now = workspace.state.get();
    const next = addressOf(routeOf(now));
    // Not compared with the address of the page, in which browsers write some characters in another way
    if (next !== address) {
      address = next;
      if (isSamePlace(last, now)) history.replaceState(null, '', location.pathname + next);
      else history.pushState(null, '', location.pathname + next);
    }
    last = now;
  };
  visit();
  last = workspace.state.get();
  const unsubscribe = workspace.state.subscribe(write);
  window.addEventListener('popstate', visit);
  return () => {
    unsubscribe();
    window.removeEventListener('popstate', visit);
  };
}
