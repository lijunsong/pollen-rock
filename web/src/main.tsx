import { StrictMode } from 'react';
import { createRoot } from 'react-dom/client';
import { HttpApi } from './core/api';
import { Bookmarks } from './core/bookmarks';
import { storedSettings } from './core/settings';
import { Workspace } from './core/workspace';
import { App } from './ui/App';
import '@fontsource-variable/ibm-plex-sans/wght.css';
import '@fontsource/ibm-plex-mono/400.css';
import '@fontsource/ibm-plex-mono/600.css';
import '@fontsource/ia-writer-mono/400.css';
import '@fontsource/ia-writer-mono/600.css';
import '@fontsource-variable/schibsted-grotesk/wght.css';
import './ui/styles.css';

const workspace = new Workspace(new HttpApi(), storedSettings(localStorage), new Bookmarks(localStorage));
// Only while the page can be seen: each page keeps a connection open, and browsers allow
// about six of those to one server. A phone stops them anyway. Coming back costs little.
let following = new AbortController();
function followWhileVisible(): void {
  following.abort();
  if (document.hidden) {
    workspace.bookmark(); // a page hears no more than this of its end
    return;
  }
  following = new AbortController();
  void workspace.run(following.signal);
}
document.addEventListener('visibilitychange', followWhileVisible);
followWhileVisible();
window.addEventListener('online', () => { workspace.project.retry(); });

const root = document.getElementById('root');
if (!root) throw new Error('index.html has no #root');
createRoot(root).render(
  <StrictMode>
    <App workspace={workspace} />
  </StrictMode>,
);
