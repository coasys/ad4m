/**
 * The shared spaces of a svc-sweep point: neighbourhoods that every member joins. In a multi-user
 * executor the members of a neighbourhood share ONE perspective with several owners. The first
 * member publishes each neighbourhood with the local link language (the one the JS tests use
 * when Holochain is off), or with `hcLinkLanguage`, the Holochain p2p one; the others join it by URL.
 */

import { randomUUID } from "node:crypto";
import { Link, Perspective } from "@coasys/ad4m";
import { pollUntil } from "../../utils/utils";
import { preparedLinkLanguage } from "../sfu/e2e/world";
import type { TenantDriver } from "./tenants";

/** What the setup of the shared spaces did. */
export interface SharedSetup {
  spaces: number;
  members: number;
  /** Distinct perspective uuids over all members; equal to `spaces` when the members share one perspective. */
  distinctUuids: number;
  publishMs: number[];
  joinMs: number[];
  syncedMs: number;
  /** The neighbourhood URL of each shared space, in the order the first driver published them. */
  urls: string[];
}

/** States in which the link language of a joined neighbourhood is installed. */
const READY = ["LINK_LANGUAGE_INSTALLED_BUT_NOT_SYNCED", "SYNCED"];

/**
 * The first driver publishes `spaces` neighbourhoods and writes `links` links into each; every
 * other driver joins each one, `concurrency` joins at a time. The joined perspectives are added to
 * each driver's `perspectives` (after its private ones), so the load rounds reach them too.
 */
export async function setupSharedSpaces(drivers: TenantDriver[], spaces: number, links: number, concurrency: number, hcLinkLanguage: string | null = null): Promise<SharedSetup> {
  const linkLanguage = hcLinkLanguage ?? preparedLinkLanguage();
  const owner = drivers[0];
  const publishMs: number[] = [];
  const urls: string[] = [];
  const uuids = new Set<string>();
  for (let s = 0; s < spaces; s++) {
    const t0 = performance.now();
    const name = `svc-sweep shared #${s}`;
    const perspective = await owner.handle.client.perspective.add(name);
    const language = await owner.handle.client.languages.applyTemplateAndPublish(linkLanguage, JSON.stringify({ uid: randomUUID(), name }));
    urls.push(await owner.handle.client.neighbourhood.publishFromPerspective(perspective.uuid, language.address, new Perspective([])));
    await perspective.addLinks(Array.from({ length: links }, (_, k) => new Link({
      source: `svc-scale://shared/item-${s}-${k}`,
      predicate: "svc-scale://has",
      target: `literal://string:${k}`,
    })));
    owner.perspectives.push(perspective);
    uuids.add(perspective.uuid);
    publishMs.push(performance.now() - t0);
  }

  const joinMs: number[] = [];
  const joined = drivers.slice(1).flatMap((d) => urls.map((url) => ({ d, url })));
  let next = 0;
  await Promise.all(Array.from({ length: Math.min(concurrency, joined.length) }, async () => {
    for (;;) {
      const job = joined[next++];
      if (!job) return;
      const t0 = performance.now();
      const proxy = await job.d.handle.client.neighbourhood.joinFromUrl(job.url);
      joinMs.push(performance.now() - t0);
      const perspective = await job.d.handle.client.perspective.byUUID(proxy.uuid);
      if (!perspective) throw new Error(`${job.d.handle.label} has no joined perspective ${proxy.uuid}`);
      job.d.perspectives.push(perspective);
      uuids.add(perspective.uuid);
    }
  }));

  const t1 = performance.now();
  await pollUntil(async () => {
    for (const d of drivers) {
      const state = new Map((await d.handle.client.perspective.all()).map((p) => [p.uuid, p.state as string]));
      for (const p of d.perspectives.slice(-spaces)) if (!READY.includes(state.get(p.uuid) ?? "")) return false;
    }
    return true;
  }, { timeoutMs: 600_000, intervalMs: 100, label: "the link language installed for every member of every shared space" });
  return { spaces, members: drivers.length, distinctUuids: uuids.size, publishMs, joinMs, syncedMs: performance.now() - t1, urls };
}
