import { StrictMode } from 'react';
import { createRoot } from 'react-dom/client';
import { HttpApi } from './core/api';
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

const workspace = new Workspace(new HttpApi(), storedSettings(localStorage));
// Watch only while the page can be seen: each watching page keeps a connection
// open, and browsers allow about six of those to one server.
let watching = new AbortController();
function watchWhileVisible(): void {
  watching.abort();
  if (document.hidden) return;
  watching = new AbortController();
  void workspace.watch(watching.signal);
}
document.addEventListener('visibilitychange', watchWhileVisible);
if (document.hidden) void workspace.start(); // watching starts with this too
else watchWhileVisible();

const root = document.getElementById('root');
if (!root) throw new Error('index.html has no #root');
createRoot(root).render(
  <StrictMode>
    <App workspace={workspace} />
  </StrictMode>,
);
