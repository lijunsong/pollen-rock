import { Store } from './store';

export interface ListingState<T> {
  readonly items: readonly T[];
  readonly status: 'loading' | 'ready' | 'failed';
  /** Whether there was nothing after these when we last asked. */
  readonly isWhole: boolean;
}

/** Something of which there can be many, and of which the server sends the next few when someone wants to see them. */
export class Listing<T> {
  readonly state = new Store<ListingState<T>>({ items: [], status: 'ready', isWhole: false });

  /** `next`: gets what comes after the first `skip`. */
  constructor(readonly next: (skip: number) => Promise<readonly T[]>) {}

  /** Never fails: after a failure one can try again. */
  async more(): Promise<void> {
    const { items, status, isWhole } = this.state.get();
    if (status === 'loading' || isWhole) return;
    this.state.update({ status: 'loading' });
    try {
      const found = await this.next(items.length);
      this.state.update({ items: [...items, ...found], status: 'ready', isWhole: found.length === 0 });
    } catch {
      this.state.update({ status: 'failed' });
    }
  }
}

/** Puts what is about the same file together. The files stay in the order in which they come. */
export function byPath<T extends { readonly path: string }>(items: readonly T[]): ReadonlyMap<string, readonly T[]> {
  const groups = new Map<string, T[]>();
  for (const item of items) {
    const group = groups.get(item.path);
    if (group) group.push(item);
    else groups.set(item.path, [item]);
  }
  return groups;
}
