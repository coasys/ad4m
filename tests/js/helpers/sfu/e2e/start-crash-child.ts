/**
 * A stand-in for `participant-child.ts` that dies before it is ready, for the test of
 * `Participant.start`'s retry. `E2E_START_CRASH` says how:
 * - `signal-once`: dies of SIGSEGV on its first start (it leaves the file `E2E_START_MARKER`), ready on the next;
 * - `signal-always`: dies of SIGSEGV every time;
 * - `exit`: exits with code 3, as a process does that found an error.
 */
import { existsSync, writeFileSync } from "node:fs";

const mode = process.env.E2E_START_CRASH;
const marker = process.env.E2E_START_MARKER!;

if (mode === "exit") process.exit(3);
if (mode === "signal-always" || (mode === "signal-once" && !existsSync(marker))) {
  if (mode === "signal-once") writeFileSync(marker, "started");
  process.kill(process.pid, "SIGSEGV");
  setInterval(() => {}, 1 << 30);
} else {
  process.send!({ ready: true });
  process.on("disconnect", () => process.exit(0));
}
