import { addressOf, isSamePlace, routeAt, routeOf, titleOf } from '../core/route';
import type { Workspace } from '../core/workspace';

/**
 * Shows what the address of this page says, and keeps it up to date, so that reloading leads to
 * the same place, and Back and Forward to the others. The title says the same. Returns how to stop.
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
    const route = routeOf(now);
    const next = addressOf(route);
    // Not compared with the address of the page, in which browsers write some characters in another way
    if (next !== address) {
      address = next;
      if (isSamePlace(last, now)) history.replaceState(null, '', location.pathname + next);
      else history.pushState(null, '', location.pathname + next);
    }
    last = now;
    document.title = titleOf(route); // after the step, or the last place would get this name
  };
  visit();
  last = workspace.state.get();
  document.title = titleOf(routeOf(last));
  const unsubscribe = workspace.state.subscribe(write);
  window.addEventListener('popstate', visit);
  // Without an address, someone goes on where they were. That is where they start, and no step.
  if (location.search === '') {
    const start = address;
    void workspace.lastRoute().then((route) => {
      if (!route || address !== start) return; // or they were quicker
      address = addressOf(route);
      history.replaceState(null, '', location.pathname + address);
      void workspace.go(route);
    });
  }
  return () => {
    address = ''; // whoever still looks for the last place need not go there
    unsubscribe();
    window.removeEventListener('popstate', visit);
  };
}
