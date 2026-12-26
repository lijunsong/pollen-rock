import { Store } from './store';

export interface Activity {
  readonly id: number;
  readonly time: Date;
  readonly text: string;
  /** What to open to repair it. Null if nothing is wrong. */
  readonly problem: { readonly path: string; readonly position: number | null } | null;
}

const MOST = 200;

/** What happened since the page was opened, latest first. */
export class ActivityLog {
  readonly state = new Store<readonly Activity[]>([]);
  #next = 0;

  add(text: string, problem: Activity['problem'] = null): void {
    const entry = { id: this.#next++, time: new Date(), text, problem };
    this.state.set([entry, ...this.state.get()].slice(0, MOST));
  }

  clear(): void {
    this.state.set([]);
  }
}
