import { StrictMode } from 'react';
import { createRoot } from 'react-dom/client';
import { HttpApi } from './core/api';
import { storedSettings } from './core/settings';
import { Workspace } from './core/workspace';
import { App } from './ui/App';
import './ui/styles.css';

const workspace = new Workspace(new HttpApi(), storedSettings(localStorage));
void workspace.refresh();

// Watch only while the page can be seen: each watching page keeps a connection
// open, and browsers allow about six of those to one server.
let watching: AbortController | null = null;
function watchWhileVisible(): void {
  if (document.hidden) {
    watching?.abort();
    watching = null;
  } else if (!watching) {
    watching = new AbortController();
    void workspace.watch(watching.signal);
  }
}
document.addEventListener('visibilitychange', watchWhileVisible);
watchWhileVisible();

const root = document.getElementById('root');
if (!root) throw new Error('index.html has no #root');
createRoot(root).render(
  <StrictMode>
    <App workspace={workspace} />
  </StrictMode>,
);
