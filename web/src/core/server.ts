import type { ActivityLog } from './activity';
import type { Api } from './api';
import { messageOf } from './errors';
import { Store } from './store';
import { count } from './words';

const POLL_DELAY = 250;
const RESTART_LIMIT = 30_000;

export interface ServerState {
  readonly status: 'connecting' | 'running' | 'cleaning' | 'restarting' | 'stopped';
  readonly project: string;
  readonly startedAt: number | null;
  readonly rendering: Rendering | null;
}

export interface Rendering {
  readonly status: 'running' | 'done' | 'stopped';
  readonly done: number;
  readonly total: number;
  readonly problems: readonly { readonly path: string; readonly message: string }[];
}

/** The server itself, as something the user can operate. */
export class ServerControl {
  readonly state = new Store<ServerState>({ status: 'connecting', project: '', startedAt: null, rendering: null });
  #render: AbortController | null = null;

  constructor(
    readonly api: Api,
    readonly activity: ActivityLog,
  ) {}

  /** Asks the server how it is. False if there is no answer. */
  async check(): Promise<boolean> {
    try {
      const { startedAt, project } = await this.api.status();
      const { startedAt: before } = this.state.get();
      if (before !== startedAt) this.activity.add(before === null ? 'Connected to the server' : 'Server restarted');
      this.state.update({ status: 'running', startedAt, project });
      return true;
    } catch {
      this.lost();
      return false;
    }
  }

  /** The connection broke. */
  lost(): void {
    if (this.state.get().status !== 'running') return;
    this.state.update({ status: 'stopped' });
    this.activity.add('Lost the connection to the server');
  }

  async clean(): Promise<boolean> {
    if (this.state.get().status !== 'running') return false;
    this.stopRendering(); // which would fill the cache again
    this.state.update({ status: 'cleaning' });
    try {
      await this.api.clean();
      this.activity.add('Cleaned the cache');
      return true;
    } catch (error) {
      this.activity.add(`Could not clean the cache: ${messageOf(error)}`);
      return false;
    } finally {
      this.state.update({ status: 'running' });
    }
  }

  /** Resolves when the new server answers, or to false if none does. */
  async restart(): Promise<boolean> {
    const { startedAt, status } = this.state.get();
    if (status !== 'running') return false;
    this.stopRendering();
    this.state.update({ status: 'restarting' });
    try {
      await this.api.restart();
    } catch (error) {
      this.state.update({ status: 'running' });
      this.activity.add(`Could not restart: ${messageOf(error)}`);
      return false;
    }
    const limit = Date.now() + RESTART_LIMIT;
    while (Date.now() < limit) {
      await new Promise((resolve) => setTimeout(resolve, POLL_DELAY));
      // The old server may still answer for a moment
      const now = await this.api.status().catch(() => null);
      if (now && now.startedAt !== startedAt) return this.check();
    }
    this.state.update({ status: 'stopped' });
    this.activity.add('The server did not come back. Start pollen-rock again in a terminal.');
    return false;
  }

  /** Renders every page, collecting those with problems. */
  async render(): Promise<void> {
    if (this.#render) return;
    const controller = new AbortController();
    this.#render = controller;
    let rendering: Rendering = { status: 'running', done: 0, total: 0, problems: [] };
    const update = (change: Partial<Rendering>) => {
      rendering = { ...rendering, ...change };
      this.state.update({ rendering });
    };
    update({});
    try {
      for await (const event of this.api.render(controller.signal)) {
        switch (event.type) {
          case 'total':
            update({ total: event.pages });
            break;
          case 'rendered': {
            const { path, error } = event;
            update({
              done: rendering.done + 1,
              ...(error !== null && { problems: [...rendering.problems, { path, message: error }] }),
            });
            break;
          }
          case 'done':
            update({ status: 'done' });
            break;
          default:
            event satisfies never;
        }
      }
      const { problems, total } = rendering;
      this.activity.add(`Rendered ${count(total, 'page')}, ${problems.length === 0 ? 'all fine' : `${String(problems.length)} with problems`}`);
    } catch (error) {
      update({ status: 'stopped' });
      this.activity.add(controller.signal.aborted
        ? `Stopped rendering after ${String(rendering.done)} of ${count(rendering.total, 'page')}`
        : `Rendering stopped: ${messageOf(error)}`);
    } finally {
      this.#render = null;
    }
  }

  stopRendering(): void {
    this.#render?.abort();
  }
}
