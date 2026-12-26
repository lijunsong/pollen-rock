import type { DocumentPreviewParams, DocumentPreviewResult } from '../protocol/messages';
import type { Api } from './api';
import { messageOf } from './errors';
import { Store } from './store';

/** Long enough that a word typed at once is run once. */
const PAUSE = 150;

export interface DraftState {
  readonly params: DocumentPreviewParams;
  /** Null until the first answer. While newer text is running, still that of the last. */
  readonly result: DocumentPreviewResult | null;
}

/**
 * The server makes one preview at a time. Waiting for that here, and not there,
 * lets those that nobody wants any more be left out.
 */
export class PreviewQueue {
  #last: Promise<unknown> = Promise.resolve();

  constructor(readonly api: Pick<Api, 'preview'>) {}

  /** Asks what to preview when it is its turn. Resolves to null if that is nothing. */
  run(wanted: () => DocumentPreviewParams | null): Promise<DocumentPreviewResult | null> {
    const result = this.#last.then(async () => {
      const params = wanted();
      if (!params) return null;
      return this.api.preview(params).catch((error: unknown) => ({ html: null, value: null, error: messageOf(error) }));
    });
    this.#last = result;
    return result;
  }
}

/** Runs text that is not saved and keeps the latest result. */
export class DraftRunner {
  readonly state = new Store<DraftState | null>(null);
  #timer: ReturnType<typeof setTimeout> | undefined;
  #running = false;
  #isKept = false;

  constructor(readonly queue: PreviewQueue) {}

  show(params: DocumentPreviewParams): void {
    this.#isKept = false;
    const now = this.state.get();
    if (now && JSON.stringify(now.params) === JSON.stringify(params)) return;
    this.state.set({ params, result: now?.result ?? null });
    this.#schedule();
  }

  /** Runs the same again, for example after a tag function changed. */
  refresh(): void {
    const now = this.state.get();
    if (!now) return;
    this.state.set({ ...now, params: { ...now.params } }); // a new object is a new wish
    this.#schedule();
  }

  /** What is shown was accepted, so it stays until the page itself has it. */
  keepUntilBuilt(): void {
    this.#isKept = this.state.get() !== null;
  }

  built(): void {
    if (this.#isKept) this.reset();
  }

  clear(): void {
    if (!this.#isKept) this.reset();
  }

  reset(): void {
    this.#isKept = false;
    clearTimeout(this.#timer);
    this.state.set(null);
  }

  #schedule(): void {
    clearTimeout(this.#timer);
    this.#timer = setTimeout(() => void this.#run(), PAUSE);
  }

  async #run(): Promise<void> {
    if (this.#running) return; // it will see that there is something newer
    this.#running = true;
    let done: DocumentPreviewParams | null = null;
    for (;;) {
      const result = await this.queue.run(() => {
        const params = this.state.get()?.params ?? null;
        if (params === done) return null;
        done = params;
        return params;
      });
      if (!result) break;
      if (this.state.get()) this.state.update({ result });
    }
    this.#running = false;
  }
}
