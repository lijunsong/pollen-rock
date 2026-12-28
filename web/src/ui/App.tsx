import { useEffect, useLayoutEffect, useRef } from 'react';
import { commandForKey } from '../core/commands';
import { DEFAULT_SETTINGS, fontFamily, type Settings } from '../core/settings';
import { isMaximized, shownLayout, showsSideBar, type Screen, type Workspace } from '../core/workspace';
import { followAddress } from './address';
import { isMac } from './controls';
import { Dialogs } from './Dialogs';
import { Edges } from './Edges';
import { followFullScreen } from './fullScreen';
import { ServerScreen } from './ServerScreen';
import { SideBar } from './SideBar';
import { TagsScreen } from './TagsScreen';
import { TopBar } from './TopBar';
import { useStore } from './useStore';
import { WriteScreen } from './WriteScreen';

/** Narrower than this, one thing is shown at a time. The style sheet has the same limit. */
const NARROW = '(max-width: 860px)';

export function App({ workspace }: { workspace: Workspace }) {
  const state = useStore(workspace.state);
  const { screen, notice } = state;
  const app = useCalm(workspace);
  const settings = useStore(workspace.settings);
  useAppearance(settings);
  const hasEdges = isMaximized(state, settings);

  useEffect(() => {
    const onKeyDown = (event: KeyboardEvent) => {
      const command = commandForKey(event, isMac);
      if (!command) return;
      event.preventDefault(); // even when disabled: Mod+S must not open the browser's dialog
      event.stopPropagation();
      if (command.isEnabled(workspace)) command.run(workspace);
    };
    const onBeforeUnload = (event: BeforeUnloadEvent) => {
      const unsaved = workspace.unsaved();
      if (unsaved.length === 0) return;
      for (const document of unsaved) void document.save();
      event.preventDefault();
    };
    // Capture, so that shortcuts win over the text editor's own keys
    window.addEventListener('keydown', onKeyDown, true);
    window.addEventListener('beforeunload', onBeforeUnload);
    return () => {
      window.removeEventListener('keydown', onKeyDown, true);
      window.removeEventListener('beforeunload', onBeforeUnload);
    };
  }, [workspace]);

  // Before the first paint, so that nobody sees another place first
  useLayoutEffect(() => {
    const narrow = matchMedia(NARROW);
    const follow = () => { workspace.setNarrow(narrow.matches); };
    follow();
    narrow.addEventListener('change', follow);
    return () => { narrow.removeEventListener('change', follow); };
  }, [workspace]);
  useLayoutEffect(() => followFullScreen(workspace), [workspace]);
  useLayoutEffect(() => followAddress(workspace), [workspace]); // after it is known what there is room for

  return (
    <div className="app" ref={app} data-calm={state.isCalm || undefined} data-layout={screen === 'write' ? shownLayout(state) : undefined}>
      {showsSideBar(state, settings) && <SideBar workspace={workspace} />}
      {hasEdges && <Edges workspace={workspace} peek={state.peek} />}
      <div className="desk">
        {!hasEdges && <TopBar workspace={workspace} />}
        {notice !== null && (
          <div className="notice" role="alert">
            <span>{notice}</span>
            <button type="button" onClick={() => { workspace.dismissNotice(); }}>Dismiss</button>
          </div>
        )}
        <Main workspace={workspace} screen={screen} />
      </div>
      <Dialogs workspace={workspace} />
    </div>
  );
}

function Main({ workspace, screen }: { workspace: Workspace; screen: Screen }) {
  switch (screen) {
    case 'write':
      return <WriteScreen workspace={workspace} />;
    case 'tags':
      return <TagsScreen workspace={workspace} />;
    case 'server':
      return <ServerScreen workspace={workspace} />;
    default:
      return screen satisfies never;
  }
}

/** Gives the style sheet what someone chose. Before the first paint, so that nothing is seen to change. */
function useAppearance({ colours, interfaceFont, editorFont, lineLength }: Settings) {
  useLayoutEffect(() => {
    const { dataset, style } = document.documentElement;
    dataset['colours'] = colours;
    style.setProperty('--text', fontFamily(interfaceFont, DEFAULT_SETTINGS.interfaceFont));
    style.setProperty('--code', fontFamily(editorFont, DEFAULT_SETTINGS.editorFont));
    style.setProperty('--line-length', String(lineLength));
  }, [colours, interfaceFont, editorFont, lineLength]);
}

/** What steps back while someone types, and comes back when they reach for it. */
const CONTROLS = '.top, .sidebar';

function useCalm(workspace: Workspace) {
  const app = useRef<HTMLDivElement>(null);
  useEffect(() => {
    const element = app.current;
    if (!element) return;
    const isIn = ({ target }: Event, selector: string) => target instanceof Element && target.closest(selector) !== null;
    const listening = new AbortController();
    const on = <K extends keyof HTMLElementEventMap>(type: K, listener: (event: HTMLElementEventMap[K]) => void) => {
      element.addEventListener(type, listener, { signal: listening.signal });
    };
    const wakeIf = (isWanted: boolean) => { if (isWanted) workspace.setCalm(false); };
    on('beforeinput', (event) => { if (isIn(event, '.cm-content')) workspace.setCalm(true); });
    // Some browsers also report a move when something appears under a mouse at rest
    on('pointermove', (event) => { wakeIf((event.movementX !== 0 || event.movementY !== 0) && isIn(event, CONTROLS)); });
    // A finger cannot point at something first, to see it
    on('pointerdown', (event) => { wakeIf(event.pointerType !== 'mouse' || isIn(event, CONTROLS)); });
    on('focusin', (event) => { wakeIf(isIn(event, CONTROLS)); });
    return () => { listening.abort(); };
  }, [workspace]);
  return app;
}
