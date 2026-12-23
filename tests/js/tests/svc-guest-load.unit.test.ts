// Unit tests of the svc-guest-load helpers that need no executor and no link server: the request
// counter, the socket count, the guest addresses and keys, and the aggregate of the repeats.

import * as chai from "chai";
import { generateKeyPairSync } from "node:crypto";
import { mkdtempSync, readFileSync } from "node:fs";
import os from "node:os";
import path from "node:path";
import { RequestCounter, countEstablished, diffCounts, routeClass } from "../helpers/svc/link-server-probe";
import { didOf, guestAddress } from "../helpers/svc/guest-load";
import { aggregateRuns, formatGuestTable, guestCheck, guestsStalled, writeGuestResults, type Value } from "../helpers/svc/guest-results";

const expect = chai.expect;

const incoming = (reqId: string, url: string) => JSON.stringify({ msg: "incoming request", reqId, req: { url } });
const completed = (reqId: string, statusCode: number) => JSON.stringify({ msg: "request completed", reqId, res: { statusCode } });

describe("Svc guest load helpers", () => {
  it("classes a request path by route", () => {
    expect(routeClass("/rooms/abc/auth")).to.equal("auth");
    expect(routeClass("/rooms/abc/sync?since=5")).to.equal("sync");
    expect(routeClass("/rooms/abc/commit")).to.equal("commit");
    expect(routeClass("/rooms/abc/render")).to.equal("render");
    expect(routeClass("/health")).to.equal("other");
  });

  it("counts a request by the URL of its first log line and the status of its second", () => {
    const c = new RequestCounter();
    for (const line of [
      incoming("r1", "/rooms/x/auth"), incoming("r2", "/rooms/x/commit"), completed("r2", 200), completed("r1", 401),
      incoming("r3", "/rooms/x/sync?since=1"), completed("r3", 500), "not json", "{broken", JSON.stringify({ msg: "other", reqId: "r9" }),
    ]) c.onLine(line);
    const s = c.snapshot();
    expect(s.total).to.equal(3);
    expect(s.byRoute).to.deep.equal({ auth: 1, commit: 1, sync: 1, render: 0, other: 0 });
    expect(s.clientErrors).to.equal(1);
    expect(s.serverErrors).to.equal(1);
    c.onLine(incoming("r4", "/rooms/x/render"));
    c.onLine(completed("r4", 200));
    const d = diffCounts(s, c.snapshot());
    expect(d.total).to.equal(1);
    expect(d.byRoute.render).to.equal(1);
    expect(d.clientErrors).to.equal(0);
  });

  it("counts a completed request with no incoming line as other", () => {
    const c = new RequestCounter();
    c.onLine(completed("lost", 200));
    expect(c.snapshot().byRoute.other).to.equal(1);
  });

  it("counts the established sockets on the local port only", () => {
    const text = [
      "  sl  local_address rem_address   st tx_queue rx_queue",
      "   0: 0100007F:1F90 0100007F:C000 01 00000000:00000000 00:00000000 00000000",
      "   1: 0100007F:1F90 0100007F:C001 01 00000000:00000000 00:00000000 00000000",
      "   2: 0100007F:1F90 0100007F:C002 06 00000000:00000000 00:00000000 00000000",
      "   3: 0100007F:C000 0100007F:1F90 01 00000000:00000000 00:00000000 00000000",
      "   4: 00000000:1F90 00000000:0000 0A 00000000:00000000 00:00000000 00000000",
    ].join("\n");
    expect(countEstablished(text, 0x1f90)).to.equal(2);
    expect(countEstablished(text, 0xc000)).to.equal(1);
    expect(countEstablished("", 80)).to.equal(0);
  });

  it("gives each guest its own loopback address", () => {
    const addresses = new Set(Array.from({ length: 1000 }, (_, i) => guestAddress(i)));
    expect(addresses.size).to.equal(1000);
    expect(guestAddress(0)).to.equal("127.1.0.1");
    expect(guestAddress(253)).to.equal("127.1.0.254");
    expect(guestAddress(254)).to.equal("127.1.1.1");
    for (let i = 0; i < 1000; i++) expect(guestAddress(i)).to.match(/^127\.\d+\.\d+\.(?:[1-9]\d?|1\d\d|2[0-4]\d|25[0-4])$/);
  });

  it("makes a did:key from an Ed25519 key", () => {
    const { publicKey } = generateKeyPairSync("ed25519");
    const did = didOf(publicKey);
    expect(did).to.match(/^did:key:z6Mk[1-9A-HJ-NP-Za-km-z]+$/);
  });

  const run = (write: number): Record<string, Value> => ({ "tenant.write_ms.p95": { value: write, unit: "ms" } });

  it("aggregates the repeats into median, min and max", () => {
    const m = aggregateRuns([run(10), run(30), run(20)], 50, 10);
    const by = (s: string) => m.find((x) => x.metric === `svc_guest_load.tenant.write_ms.p95${s}`)!;
    expect(by("").value).to.equal(20);
    expect(by(".min").value).to.equal(10);
    expect(by(".max").value).to.equal(30);
    expect(by("").params).to.deep.equal({ guests: 50, tenants: 10, runs: 3 });
    expect(by("").better).to.equal("lower");
  });

  it("passes the check at 1.5 times and fails above it", () => {
    const at = (loaded: number) => [...aggregateRuns([run(10)], 0, 10), ...aggregateRuns([run(loaded)], 50, 10)];
    expect(guestCheck(at(15))!.passed).to.equal(true);
    expect(guestCheck(at(15.1))!.passed).to.equal(false);
    expect(guestCheck(at(15.1))!.ratio).to.be.closeTo(1.51, 1e-9);
    expect(guestCheck(aggregateRuns([run(10)], 0, 10))).to.equal(null);
  });

  it("finds a guest count where the tenants stopped replicating", () => {
    const commits = (n: number): Record<string, Value> => ({ "link_server.requests.commit": { value: n, unit: "count" } });
    const set = (loaded: number) => [...aggregateRuns([commits(1000)], 0, 10), ...aggregateRuns([commits(loaded)], 50, 10)];
    expect(guestsStalled(set(600))).to.equal(null);
    expect(guestsStalled(set(25))).to.contain("with 50 guests");
    expect(guestsStalled(aggregateRuns([commits(1000)], 50, 10))).to.equal(null);
  });

  it("writes the results file and prints a table with a column per count", () => {
    const metrics = [...aggregateRuns([run(10), run(12)], 0, 10), ...aggregateRuns([run(14)], 50, 10)];
    const dir = mkdtempSync(path.join(os.tmpdir(), "svc-guest-load-unit-"));
    const file = writeGuestResults(dir, metrics);
    expect(path.basename(file)).to.equal("svc-guest-load.json");
    const written = JSON.parse(readFileSync(file, "utf8"));
    expect(written.metrics.length).to.equal(metrics.length);
    const table = formatGuestTable(metrics);
    expect(table).to.contain("0 guests");
    expect(table).to.contain("50 guests");
    expect(table).to.contain("tenant.write_ms.p95");
    expect(table).to.contain("10 (10-12)");
  });
});
