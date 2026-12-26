import { StrictMode } from 'react';
import { createRoot } from 'react-dom/client';
import { HttpApi } from './core/api';
import { Workspace } from './core/workspace';
import { App } from './ui/App';
import './ui/styles.css';

const workspace = new Workspace(new HttpApi());
void workspace.refresh();

const root = document.getElementById('root');
if (!root) throw new Error('index.html has no #root');
createRoot(root).render(
  <StrictMode>
    <App workspace={workspace} />
  </StrictMode>,
);
