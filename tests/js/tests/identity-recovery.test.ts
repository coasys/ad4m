/**
 * Social recovery end to end (key log format 2): a person loses the 12 words and the master key;
 * three of five guardians approve; after the delay the same `did:scid` has a new master key.
 *
 * One identity-store (with `test-clock`, `format-2`), and a named holder and executor for the
 * owner, four guardians and a reader (`Cast`), the real identity client (`holder` example) and the
 * real executors. A device that joins later (`new`) restores the identity with the new 12 words.
 * An executor built from origin/dev (`AD4M_OLD_EXECUTOR`, the path of its `ad4m-executor`)
 * stands for an old build: it must report `newerFormat` for the recovered identity.
 *
 * A guardian holds a relationship credential with the owner from before the `guard` (the owner
 * and each guardian make one in person through the holders' `vrcReceive`; the owner's flow refuses
 * a guardian without one). Each approval carries the guardian's credential and an in-person
 * nonce that the recovering device issued, one ask for each guardian. The store refuses a
 * credential younger than its change delay; the case runs before the first move of the store's
 * test clock (which makes every credential look old), and the move that follows lets it count.
 *
 * The delays are short (the store's `CHANGE_DELAY_S`, `MIN_RECOVER_DELAY_S`, the policy's
 * `delayS`) and the test crosses them with `fastForward`, then waits for the store's sweep
 * (every 60 s). A signed store request is good for 60 s on the store's clock, so the moves of
 * the clock add up to less than that: every jump is a few seconds, and the steps that sign a
 * request to the store (cancel, pending list) run with the clock moved by less than 60 s in all.
 *
 * Needs `pnpm run prepare-test-local` first, and `AD4M_OLD_EXECUTOR`.
 */
import { expect } from "chai";
import fs from "fs";
import { Ad4mClient, LinkQuery } from "@coasys/ad4m";
import { baseUrl, pollUntil } from "../utils/utils";
import { Cast, ClaimCommand, Holder, IdentityNode } from "../helpers/identity";

const NAMES = ["owner", "guardian-1", "guardian-2", "guardian-3", "guardian-4", "reader"];
const GUARDIANS = ["guardian-1", "guardian-2", "guardian-3", "guardian-4", "reader"];
// The store holds a `guard` for CHANGE_DELAY_S and a `recover` for the policy's delay, cut to
// MIN_RECOVER_DELAY_S .. MAX_RECOVER_DELAY_S. The sum of all jumps stays under 60 s.
const CHANGE_DELAY_S = 5;
const RECOVER_DELAY_S = 10;
const SETTINGS = {
    CHANGE_DELAY_S: String(CHANGE_DELAY_S),
    MIN_RECOVER_DELAY_S: "5",
    MAX_RECOVER_DELAY_S: "60",
};
const SWEEP_WAIT_MS = 150_000;
const ADMIN = "admin-credential-0123456789";
const CUSTODY = "custody-service-credential-0123456789";

describe("Social recovery: three of five guardians give a new master key to the same did:scid", function () {
    this.timeout(1_200_000);

    let cast: Cast;
    let did = "";
    const dids = new Map<string, string>();
    let ownerWords = "";
    let ownerKey = "";
    let policy: any;
    let recoverer: Holder;
    let newNode: IdentityNode;
    let watch: IdentityNode;
    let old: IdentityNode;
    let sessionClient: Ad4mClient;
    let perspective = "";
    let startedAt = 0;
    let jumpedMs = 0;

    const note = (id: string) => ({ source: `rec://${id}`, predicate: "rec://type", target: "rec://note" });

    async function jump(ms: number) {
        jumpedMs += ms;
        expect(jumpedMs, "the moves of the clock must keep signed requests valid").to.be.lessThan(55_000);
        await cast.fastForward(ms);
    }

    /** The events of the identity's log, as the store serves them (no signed request). */
    async function events(node: IdentityNode): Promise<any[]> {
        return (await node.client.identity.log(did, 0, true)).events as any[];
    }

    /** Waits until the log of `did` has `count` events, as `node` reads it. */
    async function logReaches(node: IdentityNode, count: number, label: string) {
        await pollUntil(async () => (await events(node)).length >= count, {
            timeoutMs: SWEEP_WAIT_MS,
            intervalMs: 500,
            label,
        });
    }

    async function refused(call: Promise<unknown>): Promise<string> {
        try {
            await call;
        } catch (e) {
            return e instanceof Error ? e.message : String(e);
        }
        throw new Error("the call was not refused");
    }

    /**
     * One attempt to recover: new words, one ask for each of the first three guardians (its own
     * in-person nonce and the share key of the recovery, in one handover: the app shows each as
     * a QR code), their approvals (each with its share of the guardians key, sealed to the share
     * key of the ask), the post. `vrcs` names the credential a guardian approves with, instead
     * of the oldest in its record.
     */
    async function attempt(vrcs: Record<string, unknown> = {}) {
        const names = GUARDIANS.slice(0, 3);
        const asked = await recoverer.send({ cmd: "recover-ask", did, count: names.length });
        const approvals = [];
        const shares = [];
        for (const [i, name] of names.entries()) {
            const answered = await cast.holder(name).send({
                cmd: "guardian-approve",
                did: dids.get(name),
                request: asked.requests[i],
                vrc: vrcs[name],
            });
            approvals.push(answered.approval);
            if (answered.share) shares.push(answered.share);
        }
        const issued = asked.requests.map((r: any) => r.nonce);
        const posted = await recoverer.send({ cmd: "recover", did, issued, approvals, policy });
        return { words: asked.words as string, pending: posted.pending, approvals, issued, shares };
    }

    /**
     * A relationship credential of the owner and `guardian`, made as two people do it in person:
     * the owner shows the offer, the guardian proposes, both write the credential to their record.
     */
    async function befriend(guardian: string) {
        const offer = await cast.node("owner").client.identity.vrcOffer();
        const { sealed } = await cast.node(guardian).client.identity.vrcPropose(offer, "guardian-of");
        const atOwner = await cast.holder("owner").send({ cmd: "vrcReceive", did, sealed });
        const atGuardian = await cast
            .holder(guardian)
            .send({ cmd: "vrcReceive", did: dids.get(guardian), sealed: atOwner.reply });
        expect(atGuardian.vrc).to.deep.equal(atOwner.vrc);
        return atOwner.vrc;
    }

    /** Hands each guardian the share of the owner's guardians key sealed to its device keys. */
    async function handOver(sealed: Record<string, any[]>) {
        for (const name of GUARDIANS) {
            const mine: any[] = sealed[dids.get(name)!];
            expect(mine, `${name} has a sealed share`).to.be.an("array").that.is.not.empty;
            // One sealed copy per device key the guardian's log lists; the device that holds the
            // matching key opens its own.
            let accepted = false;
            for (const share of mine) {
                try {
                    await cast.holder(name).send({ cmd: "guardians-accept", owner: did, share });
                    accepted = true;
                    break;
                } catch {
                    // another device's copy
                }
            }
            expect(accepted, `${name} opened one of its shares`).to.equal(true);
        }
    }

    before(async () => {
        const oldExecutor = process.env.AD4M_OLD_EXECUTOR;
        if (!oldExecutor || !fs.existsSync(oldExecutor)) {
            throw new Error("AD4M_OLD_EXECUTOR must name the ad4m-executor built from origin/dev");
        }
        startedAt = Date.now();
        cast = await Cast.start(NAMES, undefined, { storeSettings: SETTINGS });
    });

    after(async () => {
        await recoverer?.stop();
        await cast?.stop();
    });

    it("makes an identity for every holder", async () => {
        for (const name of NAMES) {
            const created = await cast.holder(name).send({ cmd: "create" });
            dids.set(name, created.did);
            if (name === "owner") ({ did, words: ownerWords } = created);
        }
        expect(new Set(dids.values()).size).to.equal(NAMES.length);
        ownerKey = (await cast.node("owner").client.identity.status()).deviceKey;
    });

    it("links a second executor that runs the old build, and one that takes the owner's key as operator", async () => {
        // The old build joins as a device of the owner's identity, so that it reads its log.
        old = await cast.addExecutor("old", ["--operator", did], { executable: process.env.AD4M_OLD_EXECUTOR });
        const opened = await cast.holder("owner").send({ cmd: "open", did, store: cast.store.url });
        const claim = new ClaimCommand(old.ports[0], opened.link, "old build");
        await claim.matchCode();
        await cast.holder("owner").send({ cmd: "waitClaim" });
        await cast.holder("owner").send({ cmd: "confirm" });
        expect(await claim.exited).to.equal(0);
        expect((await old.client.identity.status()).did).to.equal(did);

        // An executor that has the owner as its operator: the owner's device key logs in to it.
        watch = await cast.addExecutor("watch", ["--operator", did]);
        const challenge = await watch.client.agent.sessionChallenge();
        const proof = await cast.node("owner").client.agent.signSessionStatement({
            v: 1,
            purpose: "login",
            executor: challenge.executor,
            audience: baseUrl(watch.ports[0]),
            challenge: challenge.challenge,
            client: { kind: "native" },
            issuedAt: Math.floor(Date.now() / 1000),
        });
        const session = await watch.client.agent.loginWithKey(proof, {
            appName: "owner shell",
            appDesc: "recovery test",
            appDomain: "coasys.org",
            capabilities: [{ with: { domain: "*", pointers: ["*"] }, can: ["*"] }],
        });
        sessionClient = new Ad4mClient(baseUrl(watch.ports[0]), session.token);
        expect((await sessionClient.agent.currentSession()).role).to.equal("operator");
    });

    it("signs a link with the owner's device key before the recovery", async () => {
        const owner = cast.node("owner").client;
        perspective = (await owner.perspective.add("recovery")).uuid;
        const link = await owner.perspective.addLink(perspective, note("before"), "local");
        expect(link.verdict).to.deep.equal({ kind: "valid" });
        expect(link.person).to.equal(did);
    });

    it("refuses to name a guardian who holds no credential with the owner", async () => {
        const guardians = GUARDIANS.map((n) => dids.get(n));
        const message = await refused(
            cast.holder("owner").send({ cmd: "guardians-set", did, guardians, threshold: 3, delayS: RECOVER_DELAY_S }),
        );
        expect(message).to.contain("relationship credential");
    });

    it("makes a credential between the owner and each guardian", async () => {
        for (const name of GUARDIANS) {
            const vrc = await befriend(name);
            expect([vrc.a, vrc.b].sort()).to.deep.equal([did, dids.get(name)!].sort());
        }
        for (const name of GUARDIANS) {
            const held = await cast.holder(name).send({ cmd: "vrcs", did: dids.get(name) });
            expect(held, name).to.have.length(1);
        }
    });

    it("keeps a cancelled guard out of the log", async () => {
        const owner = cast.holder("owner");
        const before = (await events(cast.node("owner"))).length;
        const guardians = GUARDIANS.map((n) => dids.get(n));
        const set = await owner.send({ cmd: "guardians-set", did, guardians, threshold: 2, delayS: RECOVER_DELAY_S });
        expect(set.pending).to.include({ kind: "guard", state: "pending" });
        const listed = (await cast.node("owner").client.identity.status()).pending;
        expect(listed.map((p) => [p.id, p.kind, p.state])).to.deep.include([set.pending.id, "guard", "pending"]);

        const cancelled = await owner.send({ cmd: "cancel", did, id: set.pending.id });
        expect(cancelled.pending).to.include({ id: set.pending.id, state: "cancelled" });
        expect((await events(cast.node("owner"))).length).to.equal(before);
        const after = (await owner.send({ cmd: "pending" })).pending;
        expect(after.find((p: any) => p.id === set.pending.id).state).to.equal("cancelled");
    });

    it("sets three of five guardians: the log gets the guard when the delay has passed", async () => {
        const owner = cast.holder("owner");
        const before = (await events(cast.node("owner"))).length;
        const guardians = GUARDIANS.map((n) => dids.get(n));
        const set = await owner.send({ cmd: "guardians-set", did, guardians, threshold: 3, delayS: RECOVER_DELAY_S });
        expect(set.pending).to.include({ kind: "guard", state: "pending" });
        expect(set.policy).to.include({ threshold: 3, delayS: RECOVER_DELAY_S });
        // The guardians key is split: each guardian has a sealed share of its own.
        expect(Object.keys(set.shares).sort()).to.deep.equal(guardians.sort());
        await handOver(set.shares);
        // Before the delay, the log has not changed.
        expect((await events(cast.node("owner"))).length).to.equal(before);

        // The clock is not moved here: the store's clock still equals the executors', so a
        // credential made after the guard is new by the store's clock (see the case below). The
        // guard lands at the first sweep after the change delay has passed in real time.
        await logReaches(cast.node("owner"), before + 1, "the guard joins the log");
        const log = await events(cast.node("owner"));
        expect(log[log.length - 1].op).to.equal("guard");
        const listed = (await cast.node("owner").client.identity.status()).pending;
        expect(listed.find((p) => p.id === set.pending.id)?.state).to.equal("appended");

        // The policy is in the owner's private record; a surviving device reads it.
        const read = await owner.send({ cmd: "guardians-get", did });
        expect(read.policy).to.deep.equal(set.policy);
        policy = read.policy;
        // The log holds only the hash of the policy.
        expect(JSON.stringify(log[log.length - 1])).to.not.contain(dids.get("guardian-1"));
    });

    it("refuses an approval of a guardian that does not see the owner's log at the head", async () => {
        const recoverNew = new Holder();
        // A new executor for the recovering device, with the owner as operator. It has a
        // custody channel, as a restored computer keeps the new master key. The recovery's calls
        // (`recover-ask`, `recover`) go over the admin credential, which `identity.postPending`
        // needs; the restore goes over the custody credential.
        newNode = await cast.addExecutor("new", ["--operator", did], {
            env: { AD4M_CUSTODY_CHANNEL: "true" },
            custodyCredential: CUSTODY,
            credential: ADMIN,
        });
        await recoverNew.send({ cmd: "connect", url: baseUrl(newNode.ports[0]), token: ADMIN });
        recoverer = recoverNew;
        const asked = await recoverer.send({ cmd: "recover-ask", did });
        const request = asked.requests[0];
        const stale = { ...request, prev: "z".repeat(request.prev.length) };
        const message = await refused(
            cast.holder("guardian-1").send({ cmd: "guardian-approve", did: dids.get("guardian-1"), request: stale }),
        );
        expect(message).to.contain("at another head");
    });

    it("signs no approval with a credential of other people or a nonce that is not 16 bytes", async () => {
        const asked = await recoverer.send({ cmd: "recover-ask", did, count: 1 });
        const request = asked.requests[0];
        // The credential of guardian-1 with the owner does not link guardian-2 and the owner.
        const [other] = await cast.holder("guardian-1").send({ cmd: "vrcs", did: dids.get("guardian-1") });
        const foreign = await refused(
            cast.holder("guardian-2").send({
                cmd: "guardian-approve",
                did: dids.get("guardian-2"),
                request,
                vrc: other,
            }),
        );
        expect(foreign).to.contain("does not link");
        const short = await refused(
            cast.holder("guardian-2").send({
                cmd: "guardian-approve",
                did: dids.get("guardian-2"),
                request: { ...request, nonce: "abc" },
            }),
        );
        expect(short).to.contain("16 bytes");
    });

    it("refuses a recovery whose approvals reuse one in-person nonce", async () => {
        const asked = await recoverer.send({ cmd: "recover-ask", did, count: 1 });
        const approvals = [];
        for (const name of GUARDIANS.slice(0, 3)) {
            const answered = await cast.holder(name).send({
                cmd: "guardian-approve",
                did: dids.get(name),
                request: asked.requests[0],
            });
            approvals.push(answered.approval);
        }
        const issued = asked.requests.map((r: any) => r.nonce);
        const message = await refused(recoverer.send({ cmd: "recover", did, issued, approvals, policy }));
        expect(message).to.contain("NonceReused");
    });

    it("refuses a recovery with an approval whose nonce the recovering device did not issue", async () => {
        const tried = await recoverer.send({ cmd: "recover-ask", did, count: 3 });
        const approvals = [];
        for (const [i, name] of GUARDIANS.slice(0, 3).entries()) {
            const answered = await cast.holder(name).send({
                cmd: "guardian-approve",
                did: dids.get(name),
                request: tried.requests[i],
            });
            approvals.push(answered.approval);
        }
        // The device lost the nonce of the last ask: the client does not send the event.
        const issued = tried.requests.slice(0, 2).map((r: any) => r.nonce);
        const message = await refused(recoverer.send({ cmd: "recover", did, issued, approvals, policy }));
        expect(message).to.contain("did not issue");
    });

    it("refuses a guardian whose credential is younger than the change delay", async () => {
        // The store's clock has not been moved yet, so a credential made now is new by it.
        const fresh = await befriend("guardian-3");
        const oldest = async (name: string) =>
            Math.min(...(await cast.holder(name).send({ cmd: "vrcs", did: dids.get(name) })).map((v: any) => v.issuedMs));
        // The credentials of the other two guardians are older than the change delay.
        for (const name of ["guardian-1", "guardian-2"]) {
            await pollUntil(async () => Date.now() - (await oldest(name)) > CHANGE_DELAY_S * 1000, {
                timeoutMs: 30_000,
                intervalMs: 100,
                label: `the credential of ${name} is older than the change delay`,
            });
        }
        expect(Date.now() - fresh.issuedMs).to.be.lessThan(CHANGE_DELAY_S * 1000);
        const message = await refused(attempt({ "guardian-3": fresh }));
        expect(message).to.contain("CredentialTooYoung");
        const waiting = (await cast.holder("owner").send({ cmd: "pending" })).pending;
        expect(waiting.filter((p: any) => p.kind === "recover" && p.state === "pending")).to.have.length(0);

        // The store's clock moves past the change delay: the same credential counts now.
        await jump((CHANGE_DELAY_S + 1) * 1000);
        const tried = await attempt({ "guardian-3": fresh });
        expect(tried.pending).to.include({ kind: "recover", state: "pending" });
        const cancelled = await cast.holder("owner").send({ cmd: "cancel", did, id: tried.pending.id });
        expect(cancelled.pending.state).to.equal("cancelled");
    });

    it("lets the owner cancel a recovery with the master key: the log stays as it is", async () => {
        const before = (await events(cast.node("owner"))).length;
        const tried = await attempt();
        expect(tried.pending).to.include({ kind: "recover", state: "pending" });
        const seen = (await cast.node("owner").client.identity.status()).pending;
        expect(seen.find((p) => p.id === tried.pending.id)?.kind).to.equal("recover");

        const cancelled = await cast.holder("owner").send({ cmd: "cancel", did, id: tried.pending.id });
        expect(cancelled.pending.state).to.equal("cancelled");
        expect((await events(cast.node("owner"))).length).to.equal(before);
    });

    it("ends a pending recovery when the owner rotates the master key with the 12 words", async () => {
        const tried = await attempt();
        expect(tried.pending.state).to.equal("pending");
        const before = (await events(cast.node("owner"))).length;
        const rotated = await cast.holder("owner").send({ cmd: "rotate", did });
        expect(rotated.seq).to.be.greaterThan(0);
        expect((await events(cast.node("owner"))).length).to.equal(before + 1);
        const after = await cast.holder("owner").send({ cmd: "pending" });
        const row = after.pending.find((p: any) => p.id === tried.pending.id);
        expect(row.state).to.equal("failed");
    });

    it("recovers with three guardians: after the delay the same did has a new master key", async () => {
        // The credentials in the owner's private record before the loss (one for each guardian,
        // and the young one of guardian-3): the new device must read them after the recovery.
        const ownedBefore: string[] = (await cast.holder("owner").send({ cmd: "vrcs", did })).map((v: any) => v.id).sort();
        expect(ownedBefore.length, "the owner holds a credential for each guardian").to.be.at.least(GUARDIANS.length);
        const before = await events(cast.node("owner"));
        const tried = await attempt();
        expect(tried.pending).to.include({ kind: "recover", state: "pending" });
        // The delay has not passed: the log has no recover yet.
        expect(await events(cast.node("owner"))).to.have.length(before.length);

        await jump((RECOVER_DELAY_S + 1) * 1000);
        await logReaches(cast.node("reader"), before.length + 1, "the recover joins the log");
        const log = await events(cast.node("reader"));
        expect(log[log.length - 1].op).to.equal("recover");
        // Each approval carries the guardian's credential with the owner and the in-person nonce
        // the recovering device issued; the event lists those nonces.
        const landed = log[log.length - 1];
        expect(landed.nonces).to.have.members(tried.issued);
        expect(landed.approvals).to.have.length(3);
        for (const approval of landed.approvals) {
            expect(tried.issued).to.include(approval.nonce);
            expect([approval.vrc.a, approval.vrc.b]).to.include.members([did, approval.guardian]);
        }
        // Every reader of the store gets the same log, and the executors on this build accept it.
        expect((await events(cast.node("owner"))).length).to.equal(log.length);
        expect((await cast.node("reader").client.identity.status()).newerFormat ?? null).to.be.null;

        // Three guardians' shares rebuild the guardians key: the new device opens the old
        // record through it and writes it again for the new words. This runs before the restore,
        // which would write over the stored record.
        expect(tried.shares).to.have.length(3);
        const recovered = await recoverer.send({ cmd: "recover-record", did, shares: tried.shares, policy });
        expect(recovered.version).to.be.greaterThan(0);

        // The new device restores the identity with the new 12 words (named `did`: they are
        // not master #0 of it). The recover unlinked every old device key: nothing to lock out.
        const restorer = new Holder();
        await restorer.send({ cmd: "connect", url: baseUrl(newNode.ports[0]), token: CUSTODY, custody: true });
        const restored = await restorer.send({
            cmd: "restore",
            did,
            words: tried.words,
            name: "New",
            kind: "desktop-app",
            lockOut: [],
        });
        expect(restored.did).to.equal(did);
        expect(restored.enrolled, `the restore enrolled the new device: ${JSON.stringify(restored)}`).to.equal(undefined);
        const status = await newNode.client.identity.status();
        expect(status.did, JSON.stringify(status)).to.equal(did);
        expect(status.keyId).to.be.a("string");

        // The record the owner wrote before the loss is the one the new device reads now: the
        // guardian policy that the owner put into it (the recover unlinked every old device
        // key, so the device entries of the old record are gone by design). Before the
        // guardians' shares, no key of the new device opened that record.
        const read = await restorer.send({ cmd: "guardians-get", did });
        expect(read.policy, "the new device reads the old record's policy").to.deep.equal(policy);
        // It reads the owner's relationship credentials too: the old record came whole.
        const ownedAfter: string[] = (await restorer.send({ cmd: "vrcs", did })).map((v: any) => v.id).sort();
        expect(ownedAfter, "the new device reads the owner's credentials").to.deep.equal(ownedBefore);
        await restorer.stop();
    });

    it("ends the old device's key session and its device key", async () => {
        // A read of the log on `watch` makes it learn of the recovery: the owner's key is
        // unlinked, so its session ends.
        await pollUntil(
            async () => {
                await events(watch);
                const refusedNow = await sessionClient.agent.currentSession().then(() => null, (e) => e);
                return refusedNow?.status === 401;
            },
            { timeoutMs: 60_000, intervalMs: 500, label: "the old device's key session ends" },
        );
        await pollUntil(
            async () => {
                const status = await cast.node("owner").client.identity.status();
                return status.unlinked != null || status.deviceKey !== ownerKey;
            },
            { timeoutMs: 60_000, intervalMs: 500, label: "the old device learns that its key is unlinked" },
        );
    });

    it("keeps the verdict of a link the old device signed, and judges a link of the new device valid", async () => {
        const kept = await cast.node("owner").client.perspective.queryLinks(
            perspective,
            new LinkQuery({ source: "rec://before", predicate: "rec://type", includeUnverified: true }),
        );
        expect(kept).to.have.length(1);
        expect(kept[0].verdict).to.deep.equal({ kind: "valid" });

        const fresh = (await newNode.client.perspective.add("recovered")).uuid;
        const link = await newNode.client.perspective.addLink(fresh, note("after"), "local");
        expect(link.verdict).to.deep.equal({ kind: "valid" });
        expect(link.person).to.equal(did);
        expect(link.proof.anchor).to.equal((await events(newNode)).length - 1);
    });

    it("shows an executor of the old build that the log has a later format", async () => {
        const status = await old.client.identity.status();
        expect(status.did).to.equal(did);
        expect(status.newerFormat?.format).to.equal("coasys/2");
        console.log(
            `[recovery] suite ${Math.round((Date.now() - startedAt) / 1000)} s, store clock moved ${jumpedMs / 1000} s`,
        );
    });
});
