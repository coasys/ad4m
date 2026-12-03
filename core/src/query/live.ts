/**
 * A read that stays up to date.
 *
 * Each query that the read asks has a live query on the executor, which says when its answer
 * changes. A change starts the read again. The read gets its rows with `querySparql`, the same as a
 * one-time read. The client of the SDK answers such a call from the live result of the same text.
 */
import { canonical, type Unsubscribe } from '../mirror/Entry';
import { callSafely } from '../notifyListeners';
import {
  type LiveOptions,
  type LiveQuery,
  type LiveQueryStatus,
  reopenDelay,
  type Snapshot,
} from '../perspectives/LiveQuery';
import type { RowPerspective } from './rows';

/** What a live read needs from a perspective, more than a read does. `PerspectiveProxy` has it. */
export interface WatchedPerspective extends RowPerspective {
  owners?: readonly string[];
  liveSparql(sparql: string, options?: LiveOptions): LiveQuery<unknown>;
}

interface Watch {
  live: LiveQuery<unknown>;
  open: Promise<unknown>;
}

class LiveRead<R, T> implements LiveQuery<T> {
  readonly first: Promise<T>;
  private readonly watches = new Map<string, Watch>();
  private readonly listeners = new Set<(snapshot: Snapshot<T>) => void>();
  private readonly statusListeners = new Set<(status: LiveQueryStatus) => void>();
  private snapshot: Snapshot<T> = { status: 'loading', reopening: false, initial: false };
  /** The stable form of the last result, to tell a change from a repeat. */
  private key?: string;
  private revision = 0;
  private running = false;
  private dirty = false;
  private disposed = false;
  private failures = 0;
  private retry?: ReturnType<typeof setTimeout>;
  private resolveFirst!: (value: T) => void;
  private rejectFirst!: (error: Error) => void;

  constructor(
    private readonly perspective: WatchedPerspective,
    private readonly read: (source: WatchedPerspective) => Promise<R>,
    private readonly comparable: (result: R) => unknown,
    private readonly project: (result: R) => T,
    private readonly options: LiveOptions,
  ) {
    this.first = new Promise<T>((resolve, reject) => {
      this.resolveFirst = resolve;
      this.rejectFirst = reject;
    });
    // `first` rejects for whoever reads it. A caller that does not read it gets no unhandled rejection.
    this.first.catch(() => {});
    void this.run();
  }

  readonly getSnapshot = (): Snapshot<T> => this.snapshot;

  readonly subscribe = (listener: (snapshot: Snapshot<T>) => void): Unsubscribe => {
    if (this.disposed) return () => {};
    this.listeners.add(listener);
    if (this.snapshot.status !== 'loading') callSafely(listener, 'Error in live query listener:', this.snapshot);
    return () => void this.listeners.delete(listener);
  };

  onStatus(listener: (status: LiveQueryStatus) => void): Unsubscribe {
    if (this.disposed) return () => {};
    this.statusListeners.add(listener);
    return () => void this.statusListeners.delete(listener);
  }

  dispose(): void {
    if (this.disposed) return;
    this.disposed = true;
    this.listeners.clear();
    this.statusListeners.clear();
    this.stop();
    this.rejectFirst(new Error('The live query was disposed'));
  }

  /** Ends the timers and the watches. */
  private stop(): void {
    clearTimeout(this.retry);
    this.release(new Set());
  }

  private release(keep: ReadonlySet<string>): void {
    for (const [query, { live }] of this.watches) {
      if (keep.has(query)) continue;
      this.watches.delete(query);
      live.dispose();
    }
  }

  private watch(query: string): Promise<unknown> {
    const known = this.watches.get(query);
    if (known) return known.open;
    if (this.disposed) return Promise.reject(new Error('The live query was disposed'));
    const live = this.perspective.liveSparql(query, this.options);
    live.subscribe((snapshot) => {
      if (snapshot.status === 'ready' && !snapshot.initial) void this.run();
    });
    live.onStatus((status) => this.report(status));
    const open = live.first.catch((error: unknown) => {
      this.watches.delete(query);
      live.dispose();
      throw error;
    });
    this.watches.set(query, { live, open });
    return open;
  }

  /** Runs the read once, and then keeps only the watches of the queries that it asked. */
  private async readWatched(): Promise<R> {
    const used = new Set<string>();
    const { uuid, owners } = this.perspective;
    const result = await this.read({
      uuid,
      owners,
      // The watch opens before the query, so no change can fall between them.
      querySparql: async <Q>(query: string) => {
        used.add(query);
        await this.watch(query);
        return this.perspective.querySparql<Q>(query);
      },
      getExpression: (address) => this.perspective.getExpression(address),
      liveSparql: (query, options) => this.perspective.liveSparql(query, options),
    });
    if (!this.disposed) this.release(used);
    return result;
  }

  /** One read at a time. A change during a read starts one more read after it. */
  private async run(): Promise<void> {
    if (this.disposed) return;
    this.dirty = true;
    if (this.running) return;
    this.running = true;
    clearTimeout(this.retry);
    try {
      while (this.dirty && !this.disposed) {
        this.dirty = false;
        const result = await this.readWatched();
        if (!this.disposed) this.answer(result);
      }
    } catch (error) {
      if (!this.disposed) this.fail(error);
    } finally {
      this.running = false;
    }
  }

  private answer(result: R): void {
    const recovered = this.failures > 0;
    this.failures = 0;
    const key = canonical(this.comparable(result));
    const changed = key !== this.key;
    if (!changed && !this.snapshot.reopening) return;
    const initial = this.snapshot.status === 'loading';
    let data = this.snapshot.data as T;
    if (changed) {
      this.key = key;
      this.revision += 1;
      data = this.project(result);
    }
    this.emit({ status: 'ready', data, revision: this.revision, reopening: false, initial: initial && changed });
    if (initial) this.resolveFirst(data);
    if (recovered) this.report({ state: 'open' });
  }

  private fail(error: unknown): void {
    if (this.snapshot.status !== 'ready') {
      // The first read failed: nothing to keep up to date.
      const reason = error instanceof Error ? error : new Error(String(error));
      this.emit({ status: 'error', error: reason, reopening: false, initial: false });
      this.rejectFirst(reason);
      this.stop();
      this.disposed = true;
      return;
    }
    this.failures += 1;
    const retryInMs = reopenDelay(this.failures);
    if (!this.snapshot.reopening) this.emit({ ...this.snapshot, reopening: true, initial: false });
    this.report({ state: 'reopening', error, retryInMs });
    this.retry = setTimeout(() => void this.run(), retryInMs);
  }

  /** A listener that throws does not stop the others, and does not count as a failed read. */
  private emit(snapshot: Snapshot<T>): void {
    this.snapshot = snapshot;
    this.listeners.forEach((listener) => callSafely(listener, 'Error in live query listener:', snapshot));
  }

  private report(status: LiveQueryStatus): void {
    this.statusListeners.forEach((listener) => callSafely(listener, 'Error in live query status listener:', status));
  }
}

/**
 * The result of `read`, kept up to date. `comparable` gives the form of a result that says whether it
 * changed, and `project` makes what a caller gets from it.
 */
export function createLiveRead<R, T>(
  perspective: WatchedPerspective,
  read: (source: WatchedPerspective) => Promise<R>,
  comparable: (result: R) => unknown,
  project: (result: R) => T,
  options: LiveOptions = {},
): LiveQuery<T> {
  return new LiveRead(perspective, read, comparable, project, options);
}
