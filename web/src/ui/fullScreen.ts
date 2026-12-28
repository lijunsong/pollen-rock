import type { Workspace } from '../core/workspace';

declare global {
  interface Navigator {
    /** Only some browsers have it. */
    readonly keyboard?: { lock(keys: readonly string[]): Promise<void> };
  }
}

/**
 * Fills the screen while the editing area is maximized, for those who chose that. Browsers can
 * refuse, and then it fills the window. Returns how to stop.
 */
export function followFullScreen(workspace: Workspace): () => void {
  if (!document.fullscreenEnabled) return () => undefined;
  const { settings } = workspace;
  const isWanted = () => {
    const { maximize, maximizeTo } = settings.get();
    return maximize && maximizeTo === 'screen';
  };
  const isOn = () => document.fullscreenElement !== null;
  // A reload ends it, and only a click or a key can bring it back. The button must not say otherwise.
  if (isWanted() && !isOn()) workspace.toggleMaximize();
  let was = isWanted();
  const unsubscribe = settings.subscribe(() => {
    if (isWanted() === was) return;
    was = !was;
    if (was) void enter(isWanted);
    else if (isOn()) void document.exitFullscreen();
  });
  // With Escape, or in another way that the browser has
  const onChange = () => { if (!isOn() && isWanted()) workspace.toggleMaximize(); };
  document.addEventListener('fullscreenchange', onChange);
  return () => {
    unsubscribe();
    document.removeEventListener('fullscreenchange', onChange);
  };
}

async function enter(isWanted: () => boolean): Promise<void> {
  try {
    // All of it, or what is in front of the text would not show
    await document.documentElement.requestFullscreen();
    if (!isWanted()) await document.exitFullscreen(); // someone was faster than that
    // Escape also puts away suggestions and the details of a command. Where this works, one leaves by holding it.
    else await navigator.keyboard?.lock(['Escape']);
  } catch {
    // It fills the window
  }
}
