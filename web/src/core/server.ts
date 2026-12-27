import type { Rendering } from '../protocol/messages';
import type { ActivityLog } from './activity';
import type { Api } from './api';
import { messageOf } from './errors';
import { Store } from './store';
import type { ProjectState } from './sync';
import { count } from './words';

const RESTART_LIMIT = 30_000;

export interface ServerState {
  readonly status: 'connecting' | 'running' | 'cleaning' | 'restarting' | 'stopped';
  readonly project: string;
  readonly startedAt: number | null;
  readonly rendering: Rendering | null;
  /** What went wrong in the pages that were rendered, by their paths. */
  readonly problems: ReadonlyMap<string, string>;
}

/** The server itself, as something the user can operate. */
export class ServerControl {
  readonly state = new Store<ServerState>({ status: 'connecting', project: '', startedAt: null, rendering: null, problems: new Map() });
  #isConnected = false;

  constructor(
    readonly api: Pick<Api, 'clean' | 'render' | 'restart'>,
    readonly activity: ActivityLog,
  ) {}

  /** What the server says about itself, and whether it does so now. */
  follow({ server, problems }: ProjectState, isConnected: boolean | null): void {
    const { status, startedAt, rendering } = this.state.get();
    this.#isConnected = isConnected === true;
    if (server) {
      const { project, rendering: now } = server;
      if (startedAt === null) this.activity.add('Connected to the server');
      else if (startedAt !== server.startedAt) this.activity.add('Server restarted');
      this.state.update({ project, startedAt: server.startedAt, rendering: now, problems });
      if (rendering?.status === 'running' && now && now.status !== 'running') this.#tellOfRendering(now);
    }
    if (status === 'cleaning' || status === 'restarting') return; // whoever waits for that will see
    this.state.update({ status: this.#statusNow(isConnected) });
    if (status === 'running' && isConnected === false) this.activity.add('Lost the connection to the server');
  }

  #statusNow(isConnected: boolean | null): ServerState['status'] {
    if (isConnected === null) return 'connecting';
    return isConnected ? 'running' : 'stopped';
  }

  #tellOfRendering({ status, done, total }: Rendering): void {
    const { size } = this.state.get().problems;
    this.activity.add(status === 'done'
      ? `Rendered ${count(total, 'page')}, ${size === 0 ? 'all fine' : `${String(size)} with problems`}`
      : `Stopped rendering after ${String(done)} of ${count(total, 'page')}`);
  }

  async clean(): Promise<boolean> {
    if (this.state.get().status !== 'running') return false;
    this.state.update({ status: 'cleaning' });
    try {
      await this.#stopRenderingIfRunning(); // which would fill the cache again
      await this.api.clean();
      this.activity.add('Cleaned the cache');
      return true;
    } catch (error) {
      this.activity.add(`Could not clean the cache: ${messageOf(error)}`);
      return false;
    } finally {
      this.state.update({ status: this.#statusNow(this.#isConnected) });
    }
  }

  /** Resolves when the new server answers, or to false if none does. */
  async restart(): Promise<boolean> {
    const { startedAt, status } = this.state.get();
    if (status !== 'running') return false;
    this.state.update({ status: 'restarting' });
    try {
      await this.#stopRenderingIfRunning();
      await this.api.restart();
    } catch (error) {
      this.state.update({ status: this.#statusNow(this.#isConnected) });
      this.activity.add(`Could not restart: ${messageOf(error)}`);
      return false;
    }
    const isBack = await this.#waitFor(() => this.state.get().startedAt !== startedAt, RESTART_LIMIT);
    this.state.update({ status: this.#statusNow(isBack) });
    if (!isBack) this.activity.add('The server did not come back. Start pollen-rock again in a terminal.');
    return isBack;
  }

  #waitFor(isDone: () => boolean, limit: number): Promise<boolean> {
    return new Promise((resolve) => {
      const finish = (answer: boolean) => {
        clearTimeout(timer);
        stop();
        resolve(answer);
      };
      const timer = setTimeout(() => { finish(false); }, limit);
      const stop = this.state.subscribe(() => { if (isDone()) finish(true); });
    });
  }

  /** Renders every page, collecting those with problems. The server goes on by itself, whoever listens. */
  async render(): Promise<void> {
    await this.#ask(true);
  }

  async stopRendering(): Promise<void> {
    await this.#ask(false);
  }

  async #stopRenderingIfRunning(): Promise<void> {
    if (this.state.get().rendering?.status === 'running') await this.api.render(false);
  }

  async #ask(start: boolean): Promise<void> {
    try {
      await this.api.render(start);
    } catch (error) {
      this.activity.add(`Could not ${start ? 'render the project' : 'stop rendering'}: ${messageOf(error)}`);
    }
  }
}
