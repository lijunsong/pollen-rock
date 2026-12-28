/** A value that can be observed. React reads it through useStore (ui/useStore.ts). */
export class Store<T> {
  #value: T;
  readonly #listeners = new Set<() => void>();

  constructor(initial: T) {
    this.#value = initial;
  }

  get = (): T => this.#value;

  set(value: T): void {
    if (Object.is(value, this.#value)) return;
    this.#value = value;
    for (const listener of [...this.#listeners]) listener();
  }

  update(change: Partial<T>): void {
    this.set({ ...this.#value, ...change });
  }

  /** What `select` finds in the first value in which it finds something: this one, or a later one. */
  until<Found>(select: (value: T) => Found | null): Promise<Found> {
    return new Promise((resolve) => {
      const look = () => {
        const found = select(this.#value);
        if (found === null) return;
        stop();
        resolve(found);
      };
      const stop = this.subscribe(look);
      look();
    });
  }

  subscribe = (listener: () => void): (() => void) => {
    this.#listeners.add(listener);
    return () => this.#listeners.delete(listener);
  };
}
