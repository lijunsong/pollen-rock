import type { DocumentPreviewParams, DocumentPreviewResult, Example } from '../protocol/messages';
import type { Api } from './api';
import { isConflict, messageOf } from './errors';
import { Store } from './store';

/** Long enough that a word typed at once is run once. */
const PAUSE = 150;

/** An example, and the page to show it in. */
export interface Draft {
  readonly path: string;
  readonly example: Example;
  /** Of the page. Null for what is on disk. */
  readonly text: string | null;
  /** Tells how a text of the page differs from what is on disk. */
  readonly page?: { changesTo(text: string): Pick<DocumentPreviewParams, 'baseVersion' | 'edit'> };
}

export interface DraftState {
  readonly draft: Draft;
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
  run(wanted: () => Draft | null): Promise<DocumentPreviewResult | null> {
    const result = this.#last.then(() => {
      const draft = wanted();
      return draft && this.#preview(draft).catch((error: unknown) => {
        // The page was just saved, so this now differs from another text
        if (isConflict(error)) return this.#preview(draft);
        throw error;
      }).catch((error: unknown) => ({ path: draft.path, html: null, value: null, error: messageOf(error) }));
    });
    this.#last = result;
    return result;
  }

  #preview({ path, example, text, page }: Draft): Promise<DocumentPreviewResult> {
    const changes = text === null ? undefined : page?.changesTo(text);
    return this.api.preview({ path, example, ...(changes ?? { baseVersion: null, edit: null }) });
  }
}

/** Runs text that is not saved and keeps the latest result. */
export class DraftRunner {
  readonly state = new Store<DraftState | null>(null);
  #timer: ReturnType<typeof setTimeout> | undefined;
  #running = false;
  #isKept = false;

  constructor(readonly queue: PreviewQueue) {}

  show(draft: Draft): void {
    this.#isKept = false;
    const now = this.state.get();
    const keyOf = ({ path, text, example }: Draft) => JSON.stringify([path, text, example]);
    if (now && keyOf(now.draft) === keyOf(draft)) return;
    this.state.set({ draft, result: now?.result ?? null });
    this.#schedule();
  }

  /** Runs the same again, for example after a tag function changed. */
  refresh(): void {
    const now = this.state.get();
    if (!now) return;
    this.state.set({ ...now, draft: { ...now.draft } }); // a new object is a new wish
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
    let done: Draft | null = null;
    for (;;) {
      const result = await this.queue.run(() => {
        const draft = this.state.get()?.draft ?? null;
        if (draft === done) return null;
        done = draft;
        return draft;
      });
      if (!result) break;
      if (this.state.get()) this.state.update({ result });
    }
    this.#running = false;
  }
}
