/** Fault lifecycle ownership: probes never decide when a fault begins or clears. */
import type { FaultWindow, Monitor } from "../invariants.js";
export interface Fault { kind: string; apply(): Promise<void>; clear(): Promise<void> }
export interface InjectedFault extends Fault { readonly window: FaultWindow | undefined }
export function injectFault(monitor: Monitor, fault: Fault, users: string[], options: Pick<FaultWindow, "recoverMs" | "uninterrupted" | "expectedDepartures"> = {}): InjectedFault {
  let window: FaultWindow | undefined;
  return {
    kind: fault.kind,
    get window() { return window; },
    async apply() {
      if (window) throw new Error(`${fault.kind} already applied`);
      window = { id: `${fault.kind}-${monitor.faults.length + 1}`, kind: fault.kind, users: [...users], start: Date.now(), end: null, recoverMs: options.recoverMs, uninterrupted: options.uninterrupted, expectedDepartures: options.expectedDepartures };
      monitor.addFault(window);
      await fault.apply();
    },
    async clear() {
      if (!window || window.end !== null) return;
      await fault.clear();
      window.end = Date.now();
    },
  };
}
