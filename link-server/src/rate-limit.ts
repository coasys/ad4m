/**
 * In-memory sliding-window rate limiter. No external store (Redis etc.)
 * needed — this is meant to run inside a single self-hosted server
 * process per the project brief.
 */
export interface RateLimitCheck {
  allowed: boolean;
  /** Seconds the caller should wait before retrying, only meaningful when !allowed. */
  retryAfterSec: number;
  remaining: number;
}

/**
 * One key's window: the costs counted in it, oldest first, and their sum.
 * `blockedUntil` is when the last refused cost fits again.
 */
interface WindowHits {
  entries: { at: number; cost: number }[];
  used: number;
  blockedUntil: number;
}

export class SlidingWindowLimiter {
  private hits = new Map<string, WindowHits>();
  private limit: number;
  private windowMs: number;
  private sweepTimer: NodeJS.Timeout;

  /** `limit` is what one key may spend per `windowMs`: requests, or bytes when callers pass a cost. */
  constructor(limit: number, windowMs: number) {
    this.limit = limit;
    this.windowMs = windowMs;
    // Periodically drop keys with no recent activity so memory doesn't grow
    // unboundedly across many distinct IPs/tokens over a long-running process.
    this.sweepTimer = setInterval(() => this.sweep(), Math.max(windowMs, 30_000));
    this.sweepTimer.unref();
  }

  /**
   * Spends `cost` (one request by default, or a body's bytes) from `key`'s
   * budget. A cost above the whole limit passes only into an empty window, so
   * a request the body limit admits is never refused for good. After a refusal
   * the key gets nothing until the refused cost fits: a smaller request does
   * not pass ahead of it, as a client's queue of diffs must keep its order.
   */
  check(key: string, cost = 1): RateLimitCheck {
    const now = Date.now();
    let hits = this.hits.get(key);
    if (!hits) {
      hits = { entries: [], used: 0, blockedUntil: 0 };
      this.hits.set(key, hits);
    }
    this.expire(hits, now - this.windowMs);

    if (now >= hits.blockedUntil) {
      if (hits.used === 0 || hits.used + cost <= this.limit) {
        hits.entries.push({ at: now, cost });
        hits.used += cost;
        return { allowed: true, retryAfterSec: 0, remaining: Math.max(0, this.limit - hits.used) };
      }
      // Wait until enough of the oldest entries leave the window for this cost.
      const toFree = Math.min(hits.used, hits.used + cost - this.limit);
      let freed = 0;
      let i = 0;
      while (freed < toFree) freed += hits.entries[i++].cost;
      hits.blockedUntil = hits.entries[i - 1].at + this.windowMs;
    }
    return {
      allowed: false,
      retryAfterSec: Math.max(1, Math.ceil((hits.blockedUntil - now) / 1000)),
      remaining: Math.max(0, this.limit - hits.used),
    };
  }

  /** Drops the entries at or before `windowStart`. */
  private expire(hits: WindowHits, windowStart: number): void {
    while (hits.entries.length > 0 && hits.entries[0].at <= windowStart) {
      hits.used -= hits.entries.shift()!.cost;
    }
  }

  private sweep(): void {
    const windowStart = Date.now() - this.windowMs;
    for (const [key, hits] of this.hits) {
      this.expire(hits, windowStart);
      if (hits.entries.length === 0) this.hits.delete(key);
    }
  }

  close(): void {
    clearInterval(this.sweepTimer);
  }
}
