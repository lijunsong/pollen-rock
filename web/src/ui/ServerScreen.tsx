import { useRef } from 'react';
import type { ServerState } from '../core/server';
import { count } from '../core/words';
import type { Workspace } from '../core/workspace';
import type { Rendering } from '../protocol/messages';
import { CommandButton } from './controls';
import { Icon } from './icons';
import { useGlide } from './motion';
import { useStore } from './useStore';

const TITLES: Record<ServerState['status'], string> = {
  connecting: 'Connecting to the server…',
  running: 'Server is running',
  cleaning: 'Resetting the cache…',
  restarting: 'Server is restarting…',
  stopped: 'Server has stopped',
};

export function ServerScreen({ workspace }: { workspace: Workspace }) {
  const { status, startedAt, rendering, problems } = useStore(workspace.server.state);
  const since = startedAt === null ? null : new Date(startedAt);
  return (
    <main className="server">
      <article>
        <h1>{TITLES[status]}</h1>
        <p className="note">
          {status === 'stopped'
            ? 'Start pollen-rock again in a terminal. This page connects by itself.'
            : since && `Since ${timeOf(since)}, on ${location.host}`}
        </p>

        <h2>A page looks wrong or out of date</h2>
        <p>Clears what Pollen has saved and loads your Racket code again. Your files are not touched.</p>
        <CommandButton id="server.resetAndRestart" workspace={workspace} className="primary" />
        <p>
          Or do only one:{' '}
          <CommandButton id="server.reset" workspace={workspace} className="link" />
          <CommandButton id="server.restart" workspace={workspace} className="link" />
        </p>

        <h2>Check every page</h2>
        <p>Renders the whole project and lists the pages with problems.</p>
        {rendering?.status === 'running'
          ? <CommandButton id="project.stopRendering" workspace={workspace} className="outlined" />
          : <CommandButton id="project.render" workspace={workspace} className="outlined" />}
        <p>
          Pages that Pollen believes to be up to date come from its cache. To render those too:{' '}
          <CommandButton id="project.resetAndRender" workspace={workspace} className="link" />
        </p>
        {rendering && <Progress rendering={rendering} problems={[...problems]} workspace={workspace} />}
      </article>
      <ActivityList workspace={workspace} />
    </main>
  );
}

function Progress({ rendering: { status, done, total }, problems, workspace }: {
  rendering: Rendering;
  problems: readonly (readonly [path: string, message: string])[];
  workspace: Workspace;
}) {
  return (
    <section aria-label="Rendering">
      <progress value={done} max={total || 1} aria-label="Pages rendered" />
      <p role="status">
        {status === 'done' && problems.length === 0 && <span className="fine"><Icon name="check" />All {count(total, 'page')} are fine.</span>}
        {status === 'done' && problems.length > 0 && `${count(problems.length, 'page')} of ${total.toLocaleString()} with problems:`}
        {status === 'running' && `${done.toLocaleString()} of ${count(total, 'page')}`}
        {status === 'stopped' && `Stopped after ${done.toLocaleString()} of ${count(total, 'page')}.`}
      </p>
      <ul className="problems">
        {problems.map(([path, message]) => (
          <li key={path}>
            <button type="button" className="link" onClick={() => void workspace.open(path)}>{path}</button>
            <p className="problem">{message}</p>
          </li>
        ))}
      </ul>
    </section>
  );
}

function ActivityList({ workspace }: { workspace: Workspace }) {
  const entries = useStore(workspace.activity.state);
  const list = useRef<HTMLOListElement>(null);
  useGlide(list, 'li');
  return (
    <section className="activity" aria-label="Activity">
      <header>
        <h2>Activity</h2>
        {entries.length > 0 && <button type="button" className="link" onClick={() => { workspace.activity.clear(); }}>Clear</button>}
      </header>
      {entries.length === 0 && <p>What the server does will be listed here.</p>}
      <ol ref={list}>
        {entries.map(({ id, time, text, problem }) => (
          <li key={id}>
            <time dateTime={time.toISOString()}>{timeOf(time, true)}</time>
            <div>
              <p className={problem ? 'problem' : undefined}>{text}</p>
              {problem && (
                <button
                  type="button" className="link"
                  onClick={() => void workspace.open(problem.path, problem.position === null ? undefined : { from: problem.position, to: problem.position })}
                >
                  Open {problem.path}
                </button>
              )}
            </div>
          </li>
        ))}
      </ol>
    </section>
  );
}

function timeOf(time: Date, seconds = false): string {
  return time.toLocaleTimeString([], { hourCycle: 'h23', hour: '2-digit', minute: '2-digit', ...(seconds && { second: '2-digit' }) });
}
