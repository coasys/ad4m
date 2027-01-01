import { PerspectiveExpression, Link, Perspective, LinkExpression, ExpressionProof, LinkQuery, PerspectiveState, NeighbourhoodProxy, PerspectiveUnsignedInput, PerspectiveProxy, PerspectiveHandle } from "@coasys/ad4m";
import { TestContext } from './test-context'
import { assertStaysFalse, listenForSignals, pollUntil, sleep } from "../utils/utils";
import { LinkLangConfig, publishLinkLanguage } from "../utils/linkLangConfig";
import { expect } from "chai";

let aliceP1: null | PerspectiveProxy = null;
let bobP1: null | PerspectiveHandle = null;

// `getLinkLang` is a getter (not a value) because callers wire the config in a
// `before()` hook — the value doesn't exist yet when this factory runs at
// import time. See integration.test.ts for the call sites.
export default function neighbourhoodTests(testContext: TestContext, getLinkLang: () => LinkLangConfig) {
    return () => {
        describe('Neighbourhood', () => {
            it('can publish and join locally @alice', async () => {
                const ad4mClient = testContext.alice!;

                const create = await ad4mClient!.perspective.add("publish-test");
                expect(create.name).to.be.equal("publish-test");
                expect(create.neighbourhood).to.be.null;
                expect(create.state).to.be.equal(PerspectiveState.Private);

                //Create unique perspective-diff-sync to simulate real scenario
                const socialContext = await publishLinkLanguage(ad4mClient, getLinkLang(), "Alice's perspective-diff-sync");
                expect(socialContext.name).to.be.equal("Alice's perspective-diff-sync");

                let link = new LinkExpression()
                link.author = "did:test";
                link.timestamp = new Date().toISOString();
                link.data = new Link({source: "ad4m://src", target: "test://target", predicate: "ad4m://pred"});
                link.proof = new ExpressionProof("sig", "key");
                const publishPerspective = await ad4mClient.neighbourhood.publishFromPerspective(create.uuid, socialContext.address,
                    new Perspective(
                        [link]
                    )
                );

                //Check that we got an ad4m url back
                expect(publishPerspective.split("://").length).to.be.equal(2);

                const perspective = await ad4mClient.perspective.byUUID(create.uuid);
                expect(perspective?.neighbourhood).not.to.be.undefined;
                expect(perspective?.neighbourhood!.data.linkLanguage).to.be.equal(socialContext.address);
                expect(perspective?.neighbourhood!.data.meta.links.length).to.be.equal(1);
                
                // The perspective should have left Private state. A publish wakes the
                // attach at once, so this poll can see any step on the way to Synced:
                // NeighbourhoodCreationInitiated, the link language installed but not
                // yet synced, or Synced.
                expect([
                    PerspectiveState.NeighboudhoodCreationInitiated,
                    PerspectiveState.LinkLanguageInstalledButNotSynced,
                    PerspectiveState.Synced,
                ]).to.include(perspective?.state);
                
                // Wait for the perspective to reach Synced. Holochain link-language
                // startup can take well over 10 s on a loaded CI runner, so the deadline
                // is 60 s and every attempt is logged: a timeout shows how far it got.
                let attempt = 0;
                await pollUntil(async () => {
                    const state = (await ad4mClient.perspective.byUUID(create.uuid))?.state;
                    console.log(`[publish-and-join-locally] attempt ${++attempt}: state=${state}`);
                    return state === PerspectiveState.Synced;
                }, { timeoutMs: 60000, intervalMs: 1000, label: "locally published perspective reaches Synced" });
            })

            it('a sync-state-change listener fires for its own perspective only @alice', async () => {
                const alice = testContext.alice!;
                const shared = await alice.perspective.add("sync-state-shared");
                const other = await alice.perspective.add("sync-state-other");
                const sharedStates: PerspectiveState[] = [];
                const otherStates: PerspectiveState[] = [];
                shared.on('sync-state-change', ({ state }) => { sharedStates.push(state); });
                other.on('sync-state-change', ({ state }) => { otherStates.push(state); });
                try {
                    const socialContext = await publishLinkLanguage(alice, getLinkLang(), "Alice's sync-state listener test");
                    await alice.neighbourhood.publishFromPerspective(shared.uuid, socialContext.address, new Perspective());

                    await pollUntil(() => sharedStates.length > 0, { timeoutMs: 30000, intervalMs: 500, label: "sync-state-change for the shared perspective" });
                    // Each state is a PerspectiveState value, not a JSON-encoded string.
                    for (const state of sharedStates) expect(Object.values(PerspectiveState)).to.include(state);
                    expect(otherStates).to.be.empty;
                } finally {
                    shared.dispose();
                    other.dispose();
                }
            })

            it('can be created by Alice and joined by Bob', async () => {
                const alice = testContext.alice
                const bob = testContext.bob

                const aliceP1 = await alice.perspective.add("friends")
                const socialContext = await publishLinkLanguage(alice, getLinkLang(), "Alice's neighbourhood with Bob");
                expect(socialContext.name).to.be.equal("Alice's neighbourhood with Bob");
                const neighbourhoodUrl = await alice.neighbourhood.publishFromPerspective(aliceP1.uuid, socialContext.address, new Perspective())

                let bobP1 = await bob.neighbourhood.joinFromUrl(neighbourhoodUrl);

                await testContext.makeAllNodesKnown([alice, aliceP1.uuid], [bob, bobP1.uuid])

                expect(bobP1!.name).not.to.be.undefined;
                expect(bobP1!.sharedUrl).to.be.equal(neighbourhoodUrl)
                expect(bobP1!.neighbourhood).not.to.be.undefined;;
                expect(bobP1!.neighbourhood!.data.linkLanguage).to.be.equal(socialContext.address);
                expect(bobP1!.neighbourhood!.data.meta.links.length).to.be.equal(0);
            })

            it('shared link created by Alice received by Bob', async () => {
                const alice = testContext.alice
                const bob = testContext.bob

                const aliceP1 = await alice.perspective.add("friends")
                const socialContext = await publishLinkLanguage(alice, getLinkLang(), "Alice's neighbourhood with Bob test shared links");
                const neighbourhoodUrl = await alice.neighbourhood.publishFromPerspective(aliceP1.uuid, socialContext.address, new Perspective())

                let bobP1 = await bob.neighbourhood.joinFromUrl(neighbourhoodUrl);

                await testContext.makeAllNodesKnown([alice, aliceP1.uuid], [bob, bobP1.uuid])
                // The join returns before Bob's link language is installed:
                // its state changes arrive as events from here on.
                expect(bobP1!.state).to.be.equal(PerspectiveState.NeighbourhoodJoinInitiated);

                // Wait for Alice's link language to be wired.
                // publishFromPerspective sets state=NeighbourhoodCreationInitiated.
                // ensure_link_language (5s-interval background task) detects
                // the neighbourhood, wires self.link_language, and sets state
                // to LinkLanguageInstalledButNotSynced. Wait for any state
                // past NeighboudhoodCreationInitiated (note: enum member has
                // typo) — that guarantees the language runtime exists and
                // addLink won't hit "LinkLanguage not available".
                await pollUntil(async () => {
                    const p = await alice.perspective.byUUID(aliceP1.uuid);
                    const s = p?.state;
                    return s !== PerspectiveState.Private
                        && s !== PerspectiveState.NeighboudhoodCreationInitiated;
                }, { timeoutMs: 30000, intervalMs: 500, label: "Alice link language wired" });

                await alice.perspective.addLink(aliceP1.uuid, {source: 'ad4m://root', target: 'test://test'})

                await pollUntil(async () => {
                    const links = await bob.perspective.queryLinks(bobP1!.uuid, new LinkQuery({source: 'ad4m://root'}));
                    return links.length >= 1;
                }, { timeoutMs: 60000, label: "bob receives alice's shared link" });

                const bobLinks = await bob.perspective.queryLinks(bobP1!.uuid, new LinkQuery({source: 'ad4m://root'}))
                expect(bobLinks.length).to.be.equal(1)
                expect(bobLinks[0].data.target).to.be.equal('test://test')
                expect(bobLinks[0].proof.valid).to.be.true;
            })


            // #1176: under the flow vocabulary a Shared link ends only by its
            // author's signed retraction. Bob's executor refuses his removal of
            // Alice's vote, so it never reaches the link language and Alice keeps
            // it. (A removal that does arrive by sync is dropped on ingest; the
            // Rust test t1_remote_removal_of_a_monotonic_link_is_dropped covers that.)
            it("Bob's removal of Alice's acceptedBy link is refused and Alice keeps it", async () => {
                const alice = testContext.alice
                const bob = testContext.bob

                const aliceP = await alice.perspective.add("monotonic")
                const socialContext = await publishLinkLanguage(alice, getLinkLang(), "Alice's neighbourhood with Bob test monotonic links");
                const neighbourhoodUrl = await alice.neighbourhood.publishFromPerspective(aliceP.uuid, socialContext.address, new Perspective())
                const bobP = await bob.neighbourhood.joinFromUrl(neighbourhoodUrl);

                await testContext.makeAllNodesKnown()
                await pollUntil(async () => {
                    const p = await alice.perspective.byUUID(aliceP.uuid);
                    const s = p?.state;
                    return s !== PerspectiveState.Private
                        && s !== PerspectiveState.NeighboudhoodCreationInitiated;
                }, { timeoutMs: 30000, intervalMs: 500, label: "Alice link language wired (monotonic)" });

                const aliceDid = (await alice.agent.me()).did
                const query = new LinkQuery({source: 'ad4m://proposal-1176', predicate: 'ad4m://acceptedBy'})
                await alice.perspective.addLink(aliceP.uuid, {source: 'ad4m://proposal-1176', predicate: 'ad4m://acceptedBy', target: aliceDid})

                let bobLinks = await bob.perspective.queryLinks(bobP.uuid, query)
                for (let tries = 0; bobLinks.length < 1 && tries < 60; tries++) {
                    await sleep(1000)
                    bobLinks = await bob.perspective.queryLinks(bobP.uuid, query)
                }
                expect(bobLinks.length, "Bob received Alice's vote").to.be.equal(1)

                let refusal: any = null
                try {
                    await bob.perspective.removeLink(bobP.uuid, bobLinks[0])
                } catch (e) {
                    refusal = e
                }
                expect(refusal, "Bob's removeLink must fail").to.not.be.null
                expect(String(refusal?.message ?? refusal)).to.contain("is monotonic")

                // Give a removal that did get committed time to reach Alice.
                await sleep(10000)
                const aliceLinks = await alice.perspective.queryLinks(aliceP.uuid, query)
                expect(aliceLinks.length, "Alice still holds her vote").to.be.equal(1)
                const bobAfter = await bob.perspective.queryLinks(bobP.uuid, query)
                expect(bobAfter.length, "and so does Bob's replica").to.be.equal(1)
            })

            it('local link created by Alice NOT received by Bob', async () => {
                const alice = testContext.alice
                const bob = testContext.bob

                aliceP1 = await alice.perspective.add("friends")
                const socialContext = await publishLinkLanguage(alice, getLinkLang(), "Alice's neighbourhood with Bob test local links");
                const neighbourhoodUrl = await alice.neighbourhood.publishFromPerspective(aliceP1.uuid, socialContext.address, new Perspective())
                console.log("neighbourhoodUrl", neighbourhoodUrl);
                bobP1 = await bob.neighbourhood.joinFromUrl(neighbourhoodUrl);

                await testContext.makeAllNodesKnown([alice, aliceP1.uuid], [bob, bobP1!.uuid])

                await alice.perspective.addLink(aliceP1.uuid, {source: 'ad4m://root', target: 'test://test'}, 'local')

                // Positive barrier: a shared link Alice adds AFTER the local one.
                // Alice's diffs are committed and delivered in order, so once Bob
                // sees the barrier, a wrongly-shared local link would have
                // arrived too. The short window afterwards covers a link that
                // lands in a later sync tick than the barrier.
                await alice.perspective.addLink(aliceP1.uuid, {source: 'ad4m://barrier', target: 'test://barrier'})
                await pollUntil(async () => {
                    const links = await bob.perspective.queryLinks(bobP1!.uuid, new LinkQuery({source: 'ad4m://barrier'}));
                    return links.length >= 1;
                }, { timeoutMs: 60000, label: "bob receives alice's shared barrier link" });

                await assertStaysFalse(async () => {
                    const links = await bob.perspective.queryLinks(bobP1!.uuid, new LinkQuery({source: 'ad4m://root'}));
                    return links.length > 0;
                }, { waitMs: 3000, label: "local link should NOT propagate to Bob" });

                const bobLinks = await bob.perspective.queryLinks(bobP1!.uuid, new LinkQuery({source: 'ad4m://root'}))
                expect(bobLinks.length).to.be.equal(0)
            })

            // #1146: Bob re-sends Alice's link with a signature that does not
            // verify. His executor keeps the verified proof it stored, and
            // Alice's executor drops the copy when it arrives by sync, so on
            // both nodes the link still reads back with Alice's signature and
            // `proof.valid`. A genuine link Bob adds afterwards shows the sync
            // reached Alice.
            it("Bob's copy of Alice's link with a bad signature does not flip it", async () => {
                const alice = testContext.alice
                const bob = testContext.bob

                const aliceP = await alice.perspective.add("forged copy")
                const socialContext = await publishLinkLanguage(alice, getLinkLang(), "Alice's neighbourhood with Bob test forged copy");
                const neighbourhoodUrl = await alice.neighbourhood.publishFromPerspective(aliceP.uuid, socialContext.address, new Perspective())
                const bobP = await bob.neighbourhood.joinFromUrl(neighbourhoodUrl);

                await testContext.makeAllNodesKnown()
                await pollUntil(async () => {
                    const p = await alice.perspective.byUUID(aliceP.uuid);
                    const s = p?.state;
                    return s !== PerspectiveState.Private
                        && s !== PerspectiveState.NeighboudhoodCreationInitiated;
                }, { timeoutMs: 30000, intervalMs: 500, label: "Alice link language wired (forged copy)" });

                const query = new LinkQuery({source: 'ad4m://forged-copy-1146'})
                const genuine = await alice.perspective.addLink(aliceP.uuid, {source: 'ad4m://forged-copy-1146', predicate: 'ad4m://pred', target: 'test://genuine'})
                await pollUntil(async () => (await bob.perspective.queryLinks(bobP.uuid, query)).length === 1,
                    { timeoutMs: 60000, intervalMs: 1000, label: "Bob received Alice's link" })

                const badSignature = genuine.proof.signature.replace(/./g, (c: string) => c === '0' ? '1' : '0')
                await bob.perspective.addLinkExpression(bobP.uuid, {
                    author: genuine.author,
                    timestamp: genuine.timestamp,
                    data: genuine.data,
                    proof: { key: genuine.proof.key, signature: badSignature },
                } as LinkExpression)

                const marker = new LinkQuery({source: 'ad4m://forged-copy-1146-marker'})
                await bob.perspective.addLink(bobP.uuid, {source: 'ad4m://forged-copy-1146-marker', target: 'test://marker'})
                await pollUntil(async () => (await alice.perspective.queryLinks(aliceP.uuid, marker)).length === 1,
                    { timeoutMs: 60000, intervalMs: 1000, label: "Alice received Bob's later link" })

                for (const [who, links] of [
                    ["Alice", await alice.perspective.queryLinks(aliceP.uuid, query)],
                    ["Bob", await bob.perspective.queryLinks(bobP.uuid, query)],
                ] as const) {
                    expect(links.length, `${who} holds the link once`).to.be.equal(1)
                    expect(links[0].proof.signature, `${who} keeps Alice's signature`).to.be.equal(genuine.proof.signature)
                    expect(links[0].proof.valid, `${who} still reads it verified`).to.be.true
                }
            })

            it('stress test - Bob receives 1500 links created rapidly by Alice', async () => {
                const alice = testContext.alice
                const bob = testContext.bob

                aliceP1 = await alice.perspective.add("friends")
                const socialContext = await publishLinkLanguage(alice, getLinkLang(), "Alice's neighbourhood with Bob stress test");
                const neighbourhoodUrl = await alice.neighbourhood.publishFromPerspective(aliceP1.uuid, socialContext.address, new Perspective())
                console.log("neighbourhoodUrl", neighbourhoodUrl);
                bobP1 = await bob.neighbourhood.joinFromUrl(neighbourhoodUrl);

                await testContext.makeAllNodesKnown([alice, aliceP1.uuid], [bob, bobP1!.uuid])

                // Wait for Alice's link language to be wired (see simple
                // test comment for rationale).
                await pollUntil(async () => {
                    const p = await alice.perspective.byUUID(aliceP1!.uuid);
                    const s = p?.state;
                    return s !== PerspectiveState.Private
                        && s !== PerspectiveState.NeighboudhoodCreationInitiated;
                }, { timeoutMs: 30000, intervalMs: 500, label: "Alice link language wired (stress)" });

                // Create 1500 links as fast as possible — the executor's own
                // pending_diffs_loop batches them (1s inactivity / 3s max /
                // 150 max count). No artificial throttling: this exercises
                // the continuous-burst path end-to-end.
                for(let i = 0; i < 1500; i++) {
                    console.log("Alice adding link ", i)
                    const link = await alice.perspective.addLink(aliceP1.uuid, {source: 'ad4m://root', target: `test://test/${i}`})
                    console.log("Link expression:", link)
                }

                // Wait for Bob to receive all 1500 links (initial sync + fallback)
                await pollUntil(async () => {
                    const links = await bob.perspective.queryLinks(bobP1!.uuid, new LinkQuery({source: 'ad4m://root'}));
                    console.log(`Bob has ${links.length}/1500 links`);
                    return links.length >= 1500;
                }, { timeoutMs: 195000, intervalMs: 1000, label: "bob receives 1500 links" });

                let bobLinks = await bob.perspective.queryLinks(bobP1!.uuid, new LinkQuery({source: 'ad4m://root'}))

                expect(bobLinks.length).to.be.equal(1500)
                // Verify a few random links to ensure data integrity
                expect(bobLinks.some(link => link.data.target === 'test://test/0')).to.be.true
                expect(bobLinks.some(link => link.data.target === 'test://test/749')).to.be.true
                expect(bobLinks.some(link => link.data.target === 'test://test/1499')).to.be.true
                bobLinks.forEach(link => {
                    expect(link.proof.valid).to.be.true
                })
                
                // No wait for burst mode to end: the poll above means every
                // batch was committed, and each successful pending commit
                // resets the immediate-commit counter (perspective_instance.rs).

                // Alice creates some links
                console.log("Alice creating links...")
                await testContext.alice.perspective.addLink(aliceP1.uuid, {source: 'ad4m://alice', target: 'test://alice/1'})
                await testContext.alice.perspective.addLink(aliceP1.uuid, {source: 'ad4m://alice', target: 'test://alice/2'})
                await testContext.alice.perspective.addLink(aliceP1.uuid, {source: 'ad4m://alice', target: 'test://alice/3'})

                // Wait for Bob to receive Alice's post-burst links
                await pollUntil(async () => {
                    const links = await testContext.bob.perspective.queryLinks(bobP1!.uuid, new LinkQuery({source: 'ad4m://alice'}));
                    console.log(`Bob has ${links.length}/3 of Alice's post-burst links`);
                    return links.length >= 3;
                }, { timeoutMs: 40000, intervalMs: 2000, label: "bob receives alice's post-burst links" });

                bobLinks = await testContext.bob.perspective.queryLinks(bobP1.uuid, new LinkQuery({source: 'ad4m://alice'}))

                // Verify Bob received Alice's links
                expect(bobLinks.length).to.equal(3)
                expect(bobLinks.some(link => link.data.target === 'test://alice/1')).to.be.true
                expect(bobLinks.some(link => link.data.target === 'test://alice/2')).to.be.true
                expect(bobLinks.some(link => link.data.target === 'test://alice/3')).to.be.true

                // Bob creates some links
                console.log("Bob creating links...")
                await testContext.bob.perspective.addLink(bobP1.uuid, {source: 'ad4m://bob', target: 'test://bob/1'})
                await testContext.bob.perspective.addLink(bobP1.uuid, {source: 'ad4m://bob', target: 'test://bob/2'})
                await testContext.bob.perspective.addLink(bobP1.uuid, {source: 'ad4m://bob', target: 'test://bob/3'})

                // Wait for Alice to receive Bob's links
                await pollUntil(async () => {
                    const links = await testContext.alice.perspective.queryLinks(aliceP1!.uuid, new LinkQuery({source: 'ad4m://bob'}));
                    console.log(`Alice has ${links.length}/3 of Bob's links`);
                    return links.length >= 3;
                }, { timeoutMs: 40000, intervalMs: 2000, label: "alice receives bob's links" });

                let aliceLinks = await testContext.alice.perspective.queryLinks(aliceP1.uuid, new LinkQuery({source: 'ad4m://bob'}))

                // Verify Alice received Bob's links
                //let aliceLinks = await testContext.alice.perspective.queryLinks(aliceP1.uuid, new LinkQuery({source: 'bob'}))
                expect(aliceLinks.length).to.equal(3)
                expect(aliceLinks.some(link => link.data.target === 'test://bob/1')).to.be.true
                expect(aliceLinks.some(link => link.data.target === 'test://bob/2')).to.be.true
                expect(aliceLinks.some(link => link.data.target === 'test://bob/3')).to.be.true
            })

            it('can delete neighbourhood', async () => {
                const alice = testContext.alice;
                const bob = testContext.bob;

                const deleteNeighbourhood = await alice.perspective.remove(aliceP1!.uuid);
                expect(deleteNeighbourhood.perspectiveRemove).to.be.true;

                const bobDeleteNeighbourhood = await bob.perspective.remove(bobP1!.uuid);
                expect(bobDeleteNeighbourhood.perspectiveRemove).to.be.true;

                const perspectives = await alice.perspective.all();
            })

            // it('can get the correct state change signals', async () => {
            //     const aliceP1 = await testContext.alice.perspective.add("state-changes")
            //     expect(aliceP1.state).to.be.equal(PerspectiveState.Private);

            //     const socialContext = await testContext.alice.languages.applyTemplateAndPublish(DIFF_SYNC_OFFICIAL, JSON.stringify({uid: uuidv4(), name: "Alice's neighbourhood with Bob"}));
            //     expect(socialContext.name).to.be.equal("Alice's neighbourhood with Bob");
            //     const neighbourhoodUrl = await testContext.alice.neighbourhood.publishFromPerspective(aliceP1.uuid, socialContext.address, new Perspective())

            //     let aliceSyncChangeCalls = 0;
            //     let aliceSyncChangeData = null;
            //     const aliceSyncChangeHandler = (payload: PerspectiveState) => {
            //         aliceSyncChangeCalls += 1;
            //         //@ts-ignore
            //         aliceSyncChangeData = payload;
            //         return null;
            //     };

            //     aliceP1.on('sync-state-change', ({ state }) => aliceSyncChangeHandler(state));

            //     await testContext.alice.perspective.addLink(aliceP1.uuid, {source: 'ad4m://root', target: 'test://test'})

            //     let bobSyncChangeCalls = 0;
            //     let bobSyncChangeData = null;
            //     const bobSyncChangeHandler = (payload: PerspectiveState) => {
            //         console.log("bob got new state", payload);
            //         bobSyncChangeCalls += 1;
            //         //@ts-ignore
            //         bobSyncChangeData = payload;
            //         return null;
            //     };

            //     let bobHandler = await testContext.bob.neighbourhood.joinFromUrl(neighbourhoodUrl);
            //     let bobP1 = await testContext.bob.perspective.byUUID(bobHandler.uuid);
            //     expect(bobP1?.state).to.be.equal(PerspectiveState.LinkLanguageInstalledButNotSynced);

            //     bobP1!.on('sync-state-change', ({ state }) => bobSyncChangeHandler(state));

            //     //These next assertions are flaky since they depend on holochain not syncing right away, which most of the time is the case

            //     let bobLinks = await testContext.bob.perspective.queryLinks(bobP1!.uuid, new LinkQuery({source: 'ad4m://root'}))
            //     let tries = 1

            //     await pollUntil(async () => {
            //         bobLinks = await testContext.bob.perspective.queryLinks(bobP1!.uuid, new LinkQuery({source: 'ad4m://root'}));
            //         return bobLinks.length >= 1;
            //     }, { timeoutMs: 300000, intervalMs: 1000, label: "bob receives link from alice" });

            //     expect(bobLinks.length).to.be.equal(1)

            //     await pollUntil(() => bobSyncChangeCalls >= 1, { timeoutMs: 5000, intervalMs: 200, label: "bob sync state change" });

            //     // expect(aliceSyncChangeCalls).to.be.equal(2);
            //     // expect(aliceSyncChangeData).to.be.equal(PerspectiveState.Synced);

            //     expect(bobSyncChangeCalls).to.be.equal(1);
            //     expect(bobSyncChangeData).to.be.equal(PerspectiveState.Synced);
            // })


            describe('with set up and joined NH for Telepresence', async () => {
                let aliceNH: NeighbourhoodProxy|undefined
                let bobNH: NeighbourhoodProxy|undefined
                let aliceDID: string|undefined
                let bobDID: string|undefined

                before(async () => {
                    const alice = testContext.alice
                    const bob = testContext.bob

                    const aliceP1 = await alice.perspective.add("telepresence")
                    const linkLang = await publishLinkLanguage(alice, getLinkLang(), "Alice's neighbourhood for Telepresence");
                    const neighbourhoodUrl = await alice.neighbourhood.publishFromPerspective(aliceP1.uuid, linkLang.address, new Perspective())

                    // Wait for Alice's neighbourhood to have its link language
                    // (same reasoning as Bob's side below).
                    await pollUntil(async () => {
                        const p = await alice.perspective.byUUID(aliceP1.uuid);
                        return p?.state === PerspectiveState.Synced
                            || p?.state === PerspectiveState.LinkLanguageInstalledButNotSynced;
                    }, { timeoutMs: 10000, label: "alice's telepresence perspective has its link language" });

                    const bobP1Handle = await bob.neighbourhood.joinFromUrl(neighbourhoodUrl);
                    const bobP1 = await bob.perspective.byUUID(bobP1Handle.uuid)
                    await testContext.makeAllNodesKnown([alice, aliceP1.uuid], [bob, bobP1Handle.uuid])

                    aliceNH = aliceP1.getNeighbourhoodProxy()
                    bobNH = bobP1!.getNeighbourhoodProxy()
                    aliceDID = (await alice.agent.me()).did
                    bobDID = (await bob.agent.me()).did

                    // Wait for Bob's joined perspective to have its link language.
                    // Synced needs a successful link_language.sync(), which can back
                    // off; telepresence only needs the language installed.
                    await pollUntil(async () => {
                        const p = await bob.perspective.byUUID(bobP1Handle.uuid);
                        return p?.state === PerspectiveState.Synced
                            || p?.state === PerspectiveState.LinkLanguageInstalledButNotSynced;
                    }, { timeoutMs: 10000, label: "bob's telepresence perspective has its link language" });
                })

                it('they see each other in `otherAgents`', async () => {
                    // Wait for agents to discover each other
                    await pollUntil(async () => {
                        const a = await aliceNH!.otherAgents();
                        const b = await bobNH!.otherAgents();
                        console.log(`Agents: Alice sees ${a.length}, Bob sees ${b.length}`);
                        return a.length >= 1 && b.length >= 1;
                    }, { timeoutMs: 60000, label: "agents discover each other" });

                    const aliceAgents = await aliceNH!.otherAgents()
                    const bobAgents = await bobNH!.otherAgents()
                    console.log("alice agents", aliceAgents);
                    console.log("bob agents", bobAgents);
                    expect(aliceAgents.length).to.be.equal(1)
                    expect(aliceAgents[0]).to.be.equal(bobDID)
                    expect(bobAgents.length).to.be.equal(1)
                    expect(bobAgents[0]).to.be.equal(aliceDID)
                })

                it('they can set their online status and see each others online status in `onlineAgents`', async () => {
                    let link = new LinkExpression()
                    link.author = "did:test";
                    link.timestamp = new Date().toISOString();
                    link.data = new Link({source: "ad4m://src", target: "test://target", predicate: "ad4m://pred"});
                    link.proof = new ExpressionProof("sig", "key");
                    link.proof.invalid = true;
                    link.proof.valid = false;
                    const testPerspective = new Perspective([link])
                    await aliceNH!.setOnlineStatus(testPerspective)
                    await bobNH!.setOnlineStatus(testPerspective)
                    // "sig" by "key" is no signature: the receiver judges the link
                    // invalid and says why.
                    link.verdict = { kind: "invalid", reason: "badSignature" };

                    // Both sides need to see the peer's status. Polling avoids
                    // racing propagation (fixed sleep here was Holochain-tuned).
                    // The roster is self-inclusive: this suite's clients are
                    // loopback operators, and the operator's `setOnlineStatus`
                    // beat counts as the main agent's activity on its own
                    // executor — so each node lists its own agent beside the
                    // remote one (the link language itself never reports its
                    // own node).
                    let aliceOnline = await aliceNH!.onlineAgents()
                    let bobOnline = await bobNH!.onlineAgents()
                    const bobOnAlice = () => aliceOnline.find(a => a.did === bobDID)
                    const aliceOnBob = () => bobOnline.find(a => a.did === aliceDID)
                    await pollUntil(async () => {
                        aliceOnline = await aliceNH!.onlineAgents()
                        bobOnline = await bobNH!.onlineAgents()
                        return (bobOnAlice()?.status?.data?.links?.length ?? 0) >= 1 &&
                            (aliceOnBob()?.status?.data?.links?.length ?? 0) >= 1
                    }, { label: "alice + bob see each other's online status" })

                    expect(aliceOnline.map(a => a.did)).to.have.members([aliceDID!, bobDID!])
                    console.log(bobOnAlice()!.status);
                    expect(bobOnAlice()!.status.data.links).to.deep.equal(testPerspective.links)

                    expect(bobOnline.map(a => a.did)).to.have.members([aliceDID!, bobDID!])
                    expect(aliceOnBob()!.status.data.links).to.deep.equal(testPerspective.links)


                    await aliceNH!.setOnlineStatusU(PerspectiveUnsignedInput.fromLink(new Link({
                        source: "test://source",
                        target: "test://target"
                    })))

                    // Poll until bob sees alice's UPDATED status (source == "test://source").
                    let bobOnline2 = await bobNH!.onlineAgents()
                    const aliceOnBob2 = () => bobOnline2.find(a => a.did === aliceDID)
                    await pollUntil(async () => {
                        bobOnline2 = await bobNH!.onlineAgents()
                        return aliceOnBob2()?.status?.data?.links?.[0]?.data?.source === "test://source"
                    }, { label: "bob sees alice's updated online status" })

                    expect(bobOnline2.map(a => a.did)).to.have.members([aliceDID!, bobDID!])
                    expect(aliceOnBob2()!.status.data.links[0].data.source).to.equal("test://source")
                    expect(aliceOnBob2()!.status.data.links[0].data.target).to.equal("test://target")
                    expect(aliceOnBob2()!.status.data.links[0].proof.valid).to.be.true
                    expect(aliceOnBob2()!.status.data.links[0].verdict).to.deep.equal({ kind: "valid" })
                    // TODO: Signature check for the whole perspective is broken
                    // Got to fix that and add back this assertion
                    //expect(bobOnline2[0].status.proof.valid).to.be.true

                })

                it('they can send signals via `sendSignal` and receive callbacks via `addSignalHandler`', async () => {
                    let aliceCalls = 0;
                    let aliceData = null;
                    const aliceHandler = async (payload: PerspectiveExpression) => {
                        aliceCalls += 1;
                        //@ts-ignore
                        aliceData = payload;
                    };
                    // A signal that arrives before the executor applied the
                    // socket's `signal` watch is not delivered to the client,
                    // nor sent again: listenForSignals returns once it did.
                    await listenForSignals(aliceNH!, aliceHandler)

                    let bobCalls = 0;
                    let bobData = null;
                    const bobHandler = async (payload: PerspectiveExpression) => {
                        bobCalls += 1;
                        //@ts-ignore
                        bobData = payload;
                    };
                    await listenForSignals(bobNH!, bobHandler)

                    let link = new LinkExpression()
                    link.author = aliceDID!;
                    link.timestamp = new Date().toISOString();
                    link.data = new Link({source: "alice", target: "bob", predicate: "signal"});
                    link.proof = new ExpressionProof("sig", "key");
                    const aliceSignal = new Perspective([link])

                    await aliceNH!.sendSignal(bobDID!, aliceSignal)

                    await pollUntil(() => bobCalls >= 1, { label: "bob receives signal" })

                    expect(bobCalls).to.be.equal(1)
                    expect(aliceCalls).to.be.equal(0)

                    link.proof.invalid = true;
                    link.proof.valid = false;
                    link.verdict = { kind: "invalid", reason: "badSignature" };
                    //@ts-ignore
                    expect(bobData.data.links).to.deep.equal(aliceSignal.links)


                    let link2 = new Link({source: "bob", target: "alice", predicate: "signal"});
                    const bobSignal = new PerspectiveUnsignedInput([link2])

                    await bobNH!.sendBroadcastU(bobSignal)

                    await pollUntil(() => aliceCalls >= 1, { label: "alice receives broadcast" })

                    expect(aliceCalls).to.be.equal(1)

                    //@ts-ignore
                    expect(aliceData.data.links[0].data).to.deep.equal(link2)
                })

                it('supports loopback functionality for broadcasts', async () => {
                    let aliceCalls = 0;
                    let aliceData = null;
                    const aliceHandler = async (payload: PerspectiveExpression) => {
                        aliceCalls += 1;
                        //@ts-ignore
                        aliceData = payload;
                    };
                    await listenForSignals(aliceNH!, aliceHandler)

                    let bobCalls = 0;
                    let bobData = null;
                    const bobHandler = async (payload: PerspectiveExpression) => {
                        bobCalls += 1;
                        //@ts-ignore
                        bobData = payload;
                    };
                    await listenForSignals(bobNH!, bobHandler)

                    // Test broadcast without loopback. The executor routes a
                    // broadcast to every agent it hosts in the neighbourhood,
                    // the sender's own agent too (its other clients must hear
                    // it), so Alice's client gets one copy of her broadcast.
                    let link = new Link({source: "alice", target: "broadcast", predicate: "test"});
                    const aliceSignal = new PerspectiveUnsignedInput([link])
                    await aliceNH!.sendBroadcastU(aliceSignal)

                    await pollUntil(() => bobCalls >= 1 && aliceCalls >= 1, { label: "alice+bob receive non-loopback broadcast" })

                    expect(bobCalls).to.be.equal(1)
                    expect(aliceCalls).to.be.equal(1) // her own agent's copy
                    //@ts-ignore
                    expect(aliceData.data.links[0].data).to.deep.equal(link)
                    //@ts-ignore
                    expect(bobData.data.links[0].data).to.deep.equal(link)

                    // Reset counters
                    bobCalls = 0
                    aliceCalls = 0
                    bobData = null
                    aliceData = null

                    // Test broadcast with loopback enabled
                    let link2 = new Link({source: "alice", target: "broadcast-loopback", predicate: "test"});
                    const aliceSignal2 = new PerspectiveUnsignedInput([link2])
                    // @ts-ignore - Ignoring the type error since we know the implementation supports loopback
                    await aliceNH!.sendBroadcastU(aliceSignal2, true)

                    // Loopback adds a second copy for the sender's executor:
                    // Alice gets two, Bob one. Wait for both counters, polling
                    // on just one would race the other's assertion.
                    await pollUntil(() => bobCalls >= 1 && aliceCalls >= 2, { label: "alice+bob receive loopback broadcast" })

                    expect(bobCalls).to.be.equal(1)
                    expect(aliceCalls).to.be.equal(2) // her agent's copy and the loopback copy
                    //@ts-ignore
                    expect(bobData.data.links[0].data).to.deep.equal(link2)
                    //@ts-ignore
                    expect(aliceData.data.links[0].data).to.deep.equal(link2)

                    // Test Bob's broadcast with loopback
                    let link3 = new Link({source: "bob", target: "broadcast-loopback", predicate: "test"});
                    const bobSignal = new PerspectiveUnsignedInput([link3])
                    // @ts-ignore - Ignoring the type error since we know the implementation supports loopback
                    await bobNH!.sendBroadcastU(bobSignal, true)

                    // Wait for BOTH counters. Bob's two local copies land
                    // on Bob's own pubsub within microseconds; Alice receives
                    // via the link-language broadcast which is much slower.
                    // Polling on just `bobCalls >= 3` returns as soon as the
                    // fast half lands and races the aliceCalls assertion below.
                    await pollUntil(() => bobCalls >= 3 && aliceCalls >= 3, { label: "bob+alice receive bob's loopback broadcast" })

                    expect(bobCalls).to.be.equal(3) // two copies of his own broadcast
                    expect(aliceCalls).to.be.equal(3) // Alice should receive Bob's broadcast
                    //@ts-ignore
                    expect(bobData.data.links[0].data).to.deep.equal(link3)
                    //@ts-ignore
                    expect(aliceData.data.links[0].data).to.deep.equal(link3)
                })
            })
        })
    }
}
