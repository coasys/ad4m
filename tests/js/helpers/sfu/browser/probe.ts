/** A browser reports observations; the scenario alone says which tabs should be joined. */
import { Monitor, DEFAULT_RULES, type Probe } from "../invariants.js";
import { report, type BrowserUser } from "./browsers.js";
export class BrowserProbe implements Probe {
  constructor(readonly name: string, readonly user: BrowserUser) {}
  async tick() {
    const tick = (await report(this.user)).monitor;
    return { ...tick, user: this.name, pairs: tick.pairs.map((p) => ({ ...p, receiver: this.name })) };
  }
}
export class BrowserMonitor {
  readonly monitor: Monitor;
  private joined = new Set<string>();
  private tabs = new Map<BrowserUser, string>();
  constructor(run: string) {
    this.monitor = new Monitor([], DEFAULT_RULES, () => this.joined, {
      run, replay: "SFU_BROWSERS_REQUIRED=1 pnpm run test-sfu-browsers",
      capture: () => [...this.tabs].map(([tab, name]) => ({ name, console: tab.consoleErrors })),
    });
    this.monitor.start();
  }
  join(tab: BrowserUser): void {
    const name = `${tab.name}:${this.tabs.size + 1}`;
    this.tabs.set(tab, name); this.joined.add(name);
    this.monitor.probes.push(new BrowserProbe(name, tab)); this.monitor.truthChanged();
  }
  leave(tab: BrowserUser): void {
    const name = this.tabs.get(tab);
    if (name) this.joined.delete(name);
    this.monitor.truthChanged();
  }
  async stop(): Promise<void> {
    const { violations } = await this.monitor.stop();
    if (violations.length) throw new Error(violations.map((v) => `${v.rule}: ${v.detail}`).join("\n"));
  }
}
