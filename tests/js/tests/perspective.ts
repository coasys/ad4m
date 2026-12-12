import { Ad4mClient, Ad4mModel, HasMany, Link, LinkQuery, Literal, MentionMessage, Mentioning, Model, PerspectiveProxy, PerspectiveState, Property, SparqlTriple, TextContent, WakerSubscriptionManager } from "@coasys/ad4m";
import { TestContext } from './test-context'
import { expect } from "chai";
import * as sinon from "sinon";
import { pollUntil, sleep } from "../utils/utils";

/** A note that takes part in TextContent and Mentioning, as an app's message would. */
@Model({ name: "WakerNote", implements: [TextContent, Mentioning] })
class WakerNote extends Ad4mModel {
    @Property({ through: "test://note_text", required: true, alias: { TextContent: "text" } })
    body: string = ""

    @HasMany({ through: "test://mentions", alias: { Mentioning: "mentions" } })
    mentioned: string[] = []
}

export default function perspectiveTests(testContext: TestContext) {
    return  () => {
        describe('Perspectives', () => {
            it('can create, get & delete perspective', async () => {
                const ad4mClient = testContext.ad4mClient!

                let perspectiveCount = (await ad4mClient.perspective.all()).length

                const create = await ad4mClient.perspective.add("test");
                expect(create.name).to.equal("test");

                const get = await ad4mClient!.perspective.byUUID(create.uuid);
                expect(get!.name).to.equal("test");

                const update = await ad4mClient!.perspective.update(create.uuid, "updated-test");
                expect(update.name).to.equal("updated-test");

                const getUpdated = await ad4mClient!.perspective.byUUID(update.uuid );
                expect(getUpdated!.name).to.equal("updated-test");

                const perspectives = await ad4mClient.perspective.all();
                expect(perspectives.length).to.equal(perspectiveCount + 1);

                const perspectiveSnaphot = await ad4mClient.perspective.snapshotByUUID(update.uuid );
                expect(perspectiveSnaphot!.links.length).to.equal(0);

                const deletePerspective = await ad4mClient!.perspective.remove(update.uuid );
                expect(deletePerspective.perspectiveRemove).to.be.true;

                const getDeleted = await ad4mClient!.perspective.byUUID(update.uuid );
                expect(getDeleted).to.be.null;
            })

            it('can CRUD local perspective links', async () => {
                const ad4mClient = testContext.ad4mClient!;

                const create = await ad4mClient.perspective.add("test-crud");
                expect(create.name).to.equal("test-crud");

                const linkAdd = await create.add(new Link({
                    source: "test://test-source",
                    predicate: "test://test-predicate",
                    target: "test://test-target"
                }));

                const links = await create.get({} as LinkQuery);
                expect(links.length).to.equal(1);

                await create.remove(linkAdd);

                const linksPostDelete = await create.get({} as LinkQuery);
                expect(linksPostDelete.length).to.equal(0);

                const snapshot = await create.snapshot();
                expect(snapshot.links.length).to.equal(0);
            })

            it('can CRUD local perspective links with local link method', async () => {
                const ad4mClient = testContext.ad4mClient!;

                const create = await ad4mClient.perspective.add("test-crud");
                expect(create.name).to.equal("test-crud");

                const linkAdd = await create.add(new Link({
                    source: "test://test-source",
                    predicate: "test://test-predicate",
                    target: "test://test-target"
                }), 'local');

                const links = await create.get({} as LinkQuery);
                expect(links.length).to.equal(1);
                expect(links[0].status).to.equal('LOCAL')

                await create.remove(linkAdd);

                const linksPostDelete = await create.get({} as LinkQuery);
                expect(linksPostDelete.length).to.equal(0);

                const snapshot = await create.snapshot();
                expect(snapshot.links.length).to.equal(0);
            })

            it('can make mutations using perspective addLinks(), removeLinks() & linkMutations()', async () => {
                const ad4mClient = testContext.ad4mClient!;

                const create = await ad4mClient.perspective.add("test-mutations");
                expect(create.name).to.equal("test-mutations");

                const links = [
                    new Link({
                        source: "test://test-source",
                        predicate: "test://test-predicate",
                        target: "test://test-target"
                    }),
                    new Link({
                        source: "test://test-source2",
                        predicate: "test://test-predicate2",
                        target: "test://test-target2"
                    })
                ];
                const linkAdds = await create.addLinks(links);
                expect(linkAdds.length).to.equal(2);

                const linksPostAdd = await create.get({} as LinkQuery);
                expect(linksPostAdd.length).to.equal(2);

                const linkRemoves = await create.removeLinks(linkAdds);
                expect(linkRemoves.length).to.equal(2);

                const linksPostRemove = await create.get({} as LinkQuery);
                expect(linksPostRemove.length).to.equal(0);

                const addTwoMore = await create.addLinks(links);

                const linkMutation = {
                    additions: links,
                    removals: addTwoMore
                };
                const linkMutations = await create.linkMutations(linkMutation);
                expect(linkMutations.additions.length).to.equal(2);
                expect(linkMutations.removals.length).to.equal(2);

                const linksPostMutation = await create.get({} as LinkQuery);
                expect(linksPostMutation.length).to.equal(2);
            })

            // #1176: flow links are monotonic only when Shared. The executor
            // reads the stored status, not the one a call names, so the
            // engine's Local cache stays replaceable: by a batched update whose
            // old link carries no status, and by a linkMutations removal
            // labelled 'shared' (the default).
            it('can replace a Local ad4m://flow/ link by batched update and by linkMutations', async () => {
                const ad4mClient = testContext.ad4mClient!;
                const p = await ad4mClient.perspective.add("test-local-flow-cache");
                const query = new LinkQuery({source: 'ad4m://proposal-1176', predicate: 'ad4m://flow/current_state'})
                const cache = await p.add(new Link({
                    source: 'ad4m://proposal-1176',
                    predicate: 'ad4m://flow/current_state',
                    target: 'literal:string:done'
                }), 'local')

                const { status: _status, ...oldWithoutStatus } = cache as any
                const batchId = await p.createBatch()
                await p.update(oldWithoutStatus, new Link({
                    source: 'ad4m://proposal-1176',
                    predicate: 'ad4m://flow/current_state',
                    target: 'literal:string:next'
                }), batchId)
                const committed = await p.commitBatch(batchId)
                expect(committed.removals.length).to.equal(1)
                let links = await p.get(query)
                expect(links.map(l => l.data.target)).to.deep.equal(['literal:string:next'])

                const removed = await p.linkMutations({additions: [], removals: links})
                expect(removed.removals.length).to.equal(1)
                links = await p.get(query)
                expect(links.length, "the Local cache link is gone").to.equal(0)

                await ad4mClient.perspective.remove(p.uuid)
            })

            it(`doesn't error when duplicate entries passed to removeLinks`, async () => {
                const ad4mClient = testContext.ad4mClient!;
                const perspective = await ad4mClient.perspective.add('test-duplicate-link-removal');
                expect(perspective.name).to.equal('test-duplicate-link-removal');

                // create link
                const link = { source: 'ad4m://root', predicate: 'ad4m://p', target: 'test://abc' };
                const addLink = await perspective.add(link);
                expect(addLink.data.target).to.equal("test://abc");

                // get link expression
                const linkExpression = (await perspective.get(new LinkQuery(link)))[0];
                expect(linkExpression.data.target).to.equal("test://abc");

                // attempt to remove link twice (currently errors and prevents further execution of code)
                await perspective.removeLinks([linkExpression, linkExpression])

                // check link is removed
                const links = await perspective.get(new LinkQuery(link));
                expect(links.length).to.equal(0);
            })

            it('test local perspective links - time query', async () => {
                const ad4mClient = testContext.ad4mClient!

                const create = await ad4mClient!.perspective.add("test-links-time");
                expect(create.name).to.equal("test-links-time");

                let addLink = await ad4mClient!.perspective.addLink(create.uuid, new Link({source: "lang://test", target: "lang://test-target", predicate: "lang://predicate"}));
                // Each wait ends once the clock has passed the last link's timestamp, so timestamps
                // strictly increase. The date bounds are inclusive, so the queries below bound on
                // the links' own timestamps.
                await pollUntil(() => Date.now() > new Date(addLink.timestamp).getTime(), { timeoutMs: 1000, intervalMs: 1, label: "timestamp separation after addLink" });
                let addLink2 = await ad4mClient!.perspective.addLink(create.uuid, new Link({source: "lang://test", target: "lang://test-target2", predicate: "lang://predicate"}));
                await pollUntil(() => Date.now() > new Date(addLink2.timestamp).getTime(), { timeoutMs: 1000, intervalMs: 1, label: "timestamp separation after addLink2" });
                let addLink3 = await ad4mClient!.perspective.addLink(create.uuid, new Link({source: "lang://test", target: "lang://test-target3", predicate: "lang://predicate"}));
                await pollUntil(() => Date.now() > new Date(addLink3.timestamp).getTime(), { timeoutMs: 1000, intervalMs: 1, label: "timestamp separation after addLink3" });
                let addLink4 = await ad4mClient!.perspective.addLink(create.uuid, new Link({source: "lang://test", target: "lang://test-target4", predicate: "lang://predicate"}));
                await pollUntil(() => Date.now() > new Date(addLink4.timestamp).getTime(), { timeoutMs: 1000, intervalMs: 1, label: "timestamp separation after addLink4" });
                let addLink5 = await ad4mClient!.perspective.addLink(create.uuid, new Link({source: "lang://test", target: "lang://test-target5", predicate: "lang://predicate"}));

                // Get all the links
                let queryLinksAll = await ad4mClient!.perspective.queryLinks(create.uuid, new LinkQuery({source: "lang://test", fromDate: new Date(new Date(addLink.timestamp).getTime()), untilDate: new Date()}));
                expect(queryLinksAll.length).to.equal(5);


                // Get 3 of the links in descending order
                let queryLinksAsc = await ad4mClient!.perspective.queryLinks(create.uuid, new LinkQuery({source: "lang://test", fromDate: new Date(), untilDate: new Date("August 19, 1975 23:15:30"), limit: 3}));
                expect(queryLinksAsc.length).to.equal(3);
                expect(queryLinksAsc[0].data.target).to.equal(addLink5.data.target)
                expect(queryLinksAsc[1].data.target).to.equal(addLink4.data.target)
                expect(queryLinksAsc[2].data.target).to.equal(addLink3.data.target)

                // Get 3 of the links in descending order
                let queryLinksDesc = await ad4mClient!.perspective.queryLinks(create.uuid, new LinkQuery({source: "lang://test", fromDate: new Date("August 19, 1975 23:15:30"), untilDate: new Date(), limit: 3}));
                expect(queryLinksDesc.length).to.equal(3);
                expect(queryLinksDesc[0].data.target).to.equal(addLink.data.target)
                expect(queryLinksDesc[1].data.target).to.equal(addLink2.data.target)
                expect(queryLinksDesc[2].data.target).to.equal(addLink3.data.target)


                //Test can get all links but first by querying from second timestamp
                let queryLinks = await ad4mClient!.perspective.queryLinks(create.uuid, new LinkQuery({source: "lang://test", fromDate: new Date(addLink2.timestamp), untilDate: new Date()}));
                expect(queryLinks.length).to.equal(4);

                //Test can get links limited
                let queryLinksLimited = await ad4mClient!.perspective.queryLinks(create.uuid, new LinkQuery({source: "lang://test", fromDate: new Date(addLink2.timestamp), untilDate: new Date(), limit: 3}));
                expect(queryLinksLimited.length).to.equal(3);

                //Test can get only the first link
                let queryLinksFirst = await ad4mClient!.perspective.queryLinks(create.uuid, new LinkQuery({
                    source: "lang://test", fromDate: new Date(addLink.timestamp),
                    untilDate: new Date(addLink.timestamp)
                }));
                expect(queryLinksFirst.length).to.equal(1);
                expect(queryLinksFirst[0].data.target).to.equal("lang://test-target");
            })

            it('test local perspective links', async () => {
                const ad4mClient = testContext.ad4mClient!

                const create = await ad4mClient!.perspective.add("test-links");
                expect(create.name).to.equal("test-links");

                let addLink = await ad4mClient!.perspective.addLink(create.uuid, new Link({source: "lang://test", target: "lang://test-target", predicate: "lang://predicate"}));
                expect(addLink.data.target).to.equal("lang://test-target");
                expect(addLink.data.source).to.equal("lang://test");

                //Test can get by source, target, predicate
                let queryLinks = await ad4mClient!.perspective.queryLinks(create.uuid, new LinkQuery({source: "lang://test"}));
                expect(queryLinks.length).to.equal(1);
                expect(queryLinks[0].data.target).to.equal("lang://test-target");
                expect(queryLinks[0].data.source).to.equal("lang://test");

                let queryLinksTarget = await ad4mClient!.perspective.queryLinks(create.uuid, new LinkQuery({target: "lang://test-target"}));
                expect(queryLinksTarget.length).to.equal(1);
                expect(queryLinksTarget[0].data.target).to.equal("lang://test-target");
                expect(queryLinksTarget[0].data.source).to.equal("lang://test");

                let queryLinksPredicate = await ad4mClient!.perspective.queryLinks(create.uuid, new LinkQuery({predicate: "lang://predicate"}));
                expect(queryLinksPredicate.length).to.equal(1);
                expect(queryLinksPredicate[0].data.target).to.equal("lang://test-target");
                expect(queryLinksPredicate[0].data.source).to.equal("lang://test");

                const perspectiveSnaphot = await ad4mClient.perspective.snapshotByUUID(create.uuid );
                expect(perspectiveSnaphot!.links.length).to.equal(1);

                //Update the link to new link
                const updateLink = await ad4mClient.perspective.updateLink(create.uuid, addLink,
                    new Link({source: "lang://test2", target: "lang://test-target2", predicate: "lang://predicate2"}));
                expect(updateLink.data.target).to.equal("lang://test-target2");
                expect(updateLink.data.source).to.equal("lang://test2");

                const perspectiveSnaphotLinkUpdate = await ad4mClient.perspective.snapshotByUUID(create.uuid );
                expect(perspectiveSnaphotLinkUpdate!.links.length).to.equal(1);

                //Test cannot get old link
                let queryLinksOld = await ad4mClient!.perspective.queryLinks(create.uuid, new LinkQuery({source: "lang://test"}));
                expect(queryLinksOld.length).to.equal(0);

                //Test can get new link
                let queryLinksUpdated = await ad4mClient!.perspective.queryLinks(create.uuid, new LinkQuery({source: "lang://test2"}));
                expect(queryLinksUpdated.length).to.equal(1);

                const deleteLink = await ad4mClient!.perspective.removeLink(create.uuid, updateLink);
                expect(deleteLink).to.equal(true);

                let queryLinksDeleted = await ad4mClient!.perspective.queryLinks(create.uuid, new LinkQuery({source: "lang://test2"}));
                expect(queryLinksDeleted.length).to.equal(0);
            })

            it('waker resolves the parent of a new mention', async () => {
                const ad4mClient: Ad4mClient = testContext.ad4mClient!
                const p = await ad4mClient.perspective.add("waker mention parents")
                const quiet = { info: () => {}, warn: () => {}, error: () => {}, debug: () => {} }
                const wakes: (MentionMessage[] | undefined)[] = []
                const manager = new WakerSubscriptionManager({
                    perspectiveClient: ad4mClient.perspective,
                    logger: quiet,
                    debounceMs: 50,
                    onWake: (_sub, _result, mentions) => { wakes.push(mentions) },
                })
                // The agent a mention is for: not the executor's agent, which writes
                // the links here, since the agent's own links never mention it.
                const me = 'did:test:me'
                try {
                    await WakerNote.register(p)
                    await manager.subscribe({
                        id: 'waker-mention-parents',
                        type: 'mention',
                        perspective: p.uuid,
                        channel: '',
                        // The shape of get_mention_waker_config's queries: names in
                        // TextContent text, and Mentioning's `mentions` (here `test://mentions`).
                        className: TextContent.builtinUri,
                        query: {
                            where: { OR: [{ text: { contains: 'Mia', author: { not: me } } }] },
                            properties: ['text'],
                            links: ['text'],
                        },
                        terms: ['Mia', me],
                        did: me,
                        mentionClass: Mentioning.builtinUri,
                        mentionQuery: {
                            where: { mentions: { eq: me, author: { not: me } } },
                            properties: ['mentions'],
                            links: ['mentions'],
                        },
                    })
                    await p.add(new Link({ source: 'test://channel', predicate: 'ad4m://has_child', target: 'test://msg1' }))
                    await p.add(new Link({ source: 'test://msg1', predicate: 'test://note_text', target: Literal.from('@Miai have news').toUrl() }))
                    await p.add(new Link({ source: 'test://msg1', predicate: 'test://mentions', target: me }))

                    await pollUntil(() => wakes.length > 0, { label: 'waker wake for test://msg1' })
                    const executorAgent = (await ad4mClient.agent.me()).did
                    expect(wakes).to.have.length(1)
                    expect(wakes[0]).to.have.length(1)
                    const [mention] = wakes[0]!
                    expect(mention).to.deep.include({
                        address: 'test://msg1',
                        parents: ['test://channel'],
                        ancestors: [],
                        // The mention link's provenance: who wrote it, verified. Its
                        // text holds "Mia" only as a substring, so the link woke it.
                        author: executorAgent,
                        verified: true,
                        via: 'mentions',
                    })
                    expect(mention.timestamp).to.be.a('string')
                } finally {
                    manager.disposeAll()
                    await ad4mClient.perspective.remove(p.uuid)
                }
            })

            it('a SPARQL live query follows a link that is added, then removed', async () => {
                const ad4mClient: Ad4mClient = testContext.ad4mClient!
                const p = await ad4mClient.perspective.add("live sparql rows")
                const live = p.liveSparql('SELECT ?target WHERE { <test://live-source> <test://live-predicate> ?target . }')
                const rows = () => (live.getSnapshot().data ?? []) as any[]
                try {
                    await live.first
                    expect(live.getSnapshot().initial).to.equal(true)
                    expect(rows()).to.eql([])

                    const link = await p.add(new Link({ source: 'test://live-source', predicate: 'test://live-predicate', target: 'test://live-target' }))
                    await pollUntil(() => rows().length === 1, { label: 'live query row for the added link' })
                    expect(JSON.stringify(rows()[0])).to.include('test://live-target')

                    await p.remove(link)
                    await pollUntil(() => rows().length === 0, { label: 'live query row removed with the link' })
                } finally {
                    live.dispose()
                    await ad4mClient.perspective.remove(p.uuid)
                }
            })

            it('a live graph holds a result of more than one part and follows each write', async () => {
                const ad4mClient: Ad4mClient = testContext.ad4mClient!
                const p = await ad4mClient.perspective.add("live graph")
                // More triples than the 5,000 one part of a result holds.
                const links = Array.from({ length: 5100 }, (_, i) =>
                    new Link({ source: `test://graph-${i}`, predicate: 'test://graph-predicate', target: 'test://graph-target' }))
                await p.addLinks(links)
                const live = p.liveSparql<SparqlTriple[]>('CONSTRUCT { ?s <test://graph-predicate> ?o } WHERE { ?s <test://graph-predicate> ?o }')
                const subjects = () => new Set((live.getSnapshot().data ?? []).map(t => (t.subject as { value: string }).value))
                try {
                    expect((await live.first).length).to.equal(5100)
                    expect(subjects().size).to.equal(5100)

                    const link = await p.add(new Link({ source: 'test://graph-new', predicate: 'test://graph-predicate', target: 'test://graph-target' }))
                    await pollUntil(() => subjects().has('test://graph-new'), { label: 'live graph triple for the added link' })
                    expect(subjects().size).to.equal(5101)

                    await p.remove(link)
                    await pollUntil(() => !subjects().has('test://graph-new'), { label: 'live graph triple removed with the link' })
                    expect(subjects().size).to.equal(5100)
                } finally {
                    live.dispose()
                    await ad4mClient.perspective.remove(p.uuid)
                }
            })

            it('a live copy of the dataset follows each write', async () => {
                const ad4mClient: Ad4mClient = testContext.ad4mClient!
                const p = await ad4mClient.perspective.add("live dataset copy")
                const copy = 'CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o }'
                const live = p.liveSparql<SparqlTriple[]>(copy)
                // The triple of the link and the facts about it all name its source.
                const naming = () => (live.getSnapshot().data ?? []).filter(t => JSON.stringify(t).includes('test://copy-source')).length
                try {
                    await live.first
                    const link = await p.add(new Link({ source: 'test://copy-source', predicate: 'test://copy-predicate', target: 'test://copy-target' }))
                    await pollUntil(() => naming() > 0, { label: 'dataset copy holds the added link' })
                    expect(live.getSnapshot().data).to.have.deep.members(await p.querySparql<SparqlTriple[]>(copy))

                    await p.remove(link)
                    await pollUntil(() => naming() === 0, { label: 'dataset copy dropped the removed link' })
                    expect(live.getSnapshot().data).to.have.deep.members(await p.querySparql<SparqlTriple[]>(copy))
                } finally {
                    live.dispose()
                    await ad4mClient.perspective.remove(p.uuid)
                }
            })

            it('subscriptions', async () => {
                const ad4mClient: Ad4mClient = testContext.ad4mClient!

                const perspectiveAdded = sinon.fake()
                ad4mClient.on('perspective-added', ({ perspective }) => perspectiveAdded(perspective))
                const perspectiveUpdated = sinon.fake()
                ad4mClient.on('perspective-updated', ({ perspective }) => perspectiveUpdated(perspective))
                const perspectiveRemoved = sinon.fake()
                ad4mClient.on('perspective-removed', ({ perspectiveUuid }) => perspectiveRemoved(perspectiveUuid))

                const name = "Subscription Test Perspective"
                const p = await ad4mClient.perspective.add(name)
                await pollUntil(() => perspectiveAdded.calledOnce, { timeoutMs: 5000, label: "perspectiveAdded callback fires" });
                expect(perspectiveAdded.calledOnce).to.be.true;
                const pSeenInAddCB = perspectiveAdded.getCall(0).args[0];
                expect(pSeenInAddCB.uuid).to.equal(p.uuid)
                expect(pSeenInAddCB.name).to.equal(p.name)

                const p1 = await ad4mClient.perspective.update(p.uuid , "New Name")
                await pollUntil(() => perspectiveUpdated.calledOnce, { timeoutMs: 5000, label: "perspectiveUpdated callback fires" });
                expect(perspectiveUpdated.calledOnce).to.be.true;
                const pSeenInUpdateCB = perspectiveUpdated.getCall(0).args[0];
                expect(pSeenInUpdateCB.uuid).to.equal(p1.uuid)
                expect(pSeenInUpdateCB.name).to.equal(p1.name)
                expect(pSeenInUpdateCB.state).to.equal(PerspectiveState.Private)

                const linkAdded = sinon.fake()
                ad4mClient.on('link-added', ({ link }) => linkAdded(link), { perspective: p1.uuid })
                const linkRemoved = sinon.fake()
                ad4mClient.on('link-removed', ({ link }) => linkRemoved(link), { perspective: p1.uuid })
                const linkUpdated = sinon.fake()
                ad4mClient.on('link-updated', ({ oldLink, newLink }) => linkUpdated({ oldLink, newLink }), { perspective: p1.uuid })

                const linkExpression = await ad4mClient.perspective.addLink(p1.uuid , {source: 'ad4m://root', target: 'lang://123'})
                await pollUntil(() => linkAdded.called, { timeoutMs: 5000, label: "linkAdded callback fires" });
                expect(linkAdded.called).to.be.true;
                expect(linkAdded.getCall(0).args[0]).to.eql(linkExpression)

                const updatedLinkExpression = await ad4mClient.perspective.updateLink(p1.uuid , linkExpression, {source: 'ad4m://root', target: 'lang://456'})
                await pollUntil(() => linkUpdated.called, { timeoutMs: 5000, label: "linkUpdated callback fires" });
                expect(linkUpdated.called).to.be.true;
                expect(linkUpdated.getCall(0).args[0].newLink).to.eql(updatedLinkExpression)

                const copiedUpdatedLinkExpression = {...updatedLinkExpression}

                await ad4mClient.perspective.removeLink(p1.uuid , updatedLinkExpression)
                await pollUntil(() => linkRemoved.called, { timeoutMs: 5000, label: "linkRemoved callback fires" });
                expect(linkRemoved.called).to.be.true;
                //expect(linkRemoved.getCall(0).args[0]).to.eql(copiedUpdatedLinkExpression)
            })

            // Updates a link inside Ad4mModel.transaction() (createBatch,
            // update(..., batchId), commitBatch) and returns what the
            // link-added / link-removed / link-updated listeners saw for it.
            async function updateLinkInTransaction(status: 'shared' | 'local') {
                const ad4mClient: Ad4mClient = testContext.ad4mClient!
                const p = await ad4mClient.perspective.add(`batched update (${status})`)
                const source = `test://batched-update-${status}`
                const oldTarget = `test://old-target-${status}`
                const newTarget = `test://new-target-${status}`

                const added: any[] = []
                const removed: any[] = []
                const updated: { oldLink: any, newLink: any }[] = []
                const unsubscribe = [
                    ad4mClient.on('link-added', ({ link }) => { if (link.data.source === source) added.push(link) }, { perspective: p.uuid }),
                    ad4mClient.on('link-removed', ({ link }) => { if (link.data.source === source) removed.push(link) }, { perspective: p.uuid }),
                    ad4mClient.on('link-updated', ({ oldLink, newLink }) => {
                        if (oldLink.data.source === source || newLink.data.source === source) updated.push({ oldLink, newLink })
                    }, { perspective: p.uuid }),
                ]

                try {
                    const original = await p.add(new Link({ source, predicate: 'test://predicate', target: oldTarget }), status)
                    await pollUntil(() => added.length === 1, { timeoutMs: 5000, label: 'link-added for the original link' })
                    added.length = 0

                    await Ad4mModel.transaction(p, async (tx) => {
                        await p.update(original, new Link({ source, predicate: 'test://predicate', target: newTarget }), tx.batchId)
                    })

                    await pollUntil(() => updated.length >= 1, { timeoutMs: 5000, label: 'link-updated for the batched update' })
                    // Give any stray link-added / link-removed (the old
                    // removal + addition shape) time to arrive.
                    await sleep(1000)

                    const stored = await p.get(new LinkQuery({ source }))
                    return { added, removed, updated, stored, oldTarget, newTarget }
                } finally {
                    unsubscribe.forEach(off => off())
                    await ad4mClient.perspective.remove(p.uuid)
                }
            }

            it('publishes a link updated inside a transaction as one link-updated', async () => {
                const { added, removed, updated, stored, oldTarget, newTarget } = await updateLinkInTransaction('shared')

                expect(updated.length).to.equal(1)
                expect(updated[0].oldLink.data.target).to.equal(oldTarget)
                expect(updated[0].newLink.data.target).to.equal(newTarget)
                expect(added, 'no link-added for a batched update').to.eql([])
                expect(removed, 'no link-removed for a batched update').to.eql([])

                expect(stored.length).to.equal(1)
                expect(stored[0].data.target).to.equal(newTarget)
                expect(String(stored[0].status).toLowerCase()).to.equal('shared')
            })

            it('keeps a Local link Local when it is updated inside a transaction', async () => {
                const { added, removed, updated, stored, oldTarget, newTarget } = await updateLinkInTransaction('local')

                expect(updated.length).to.equal(1)
                expect(updated[0].oldLink.data.target).to.equal(oldTarget)
                expect(updated[0].newLink.data.target).to.equal(newTarget)
                expect(String(updated[0].oldLink.status).toLowerCase()).to.equal('local')
                expect(String(updated[0].newLink.status).toLowerCase()).to.equal('local')
                expect(added, 'no link-added for a batched update').to.eql([])
                expect(removed, 'no link-removed for a batched update').to.eql([])

                expect(stored.length).to.equal(1)
                expect(stored[0].data.target).to.equal(newTarget)
                expect(String(stored[0].status).toLowerCase()).to.equal('local')
            })

        })

        describe.skip('Batch Operations', () => {
            let proxy: PerspectiveProxy
            let ad4mClient: Ad4mClient
            
            beforeEach(async () => {
                ad4mClient = testContext.ad4mClient!
                proxy = await ad4mClient.perspective.add("batch test");
            })

            it('can create and commit empty batch', async () => {
                const batchId = await proxy.createBatch()
                expect(batchId).to.be.a('string')
                
                const result = await proxy.commitBatch(batchId)
                expect(result.additions).to.be.an('array')
                expect(result.additions.length).to.equal(0)
                expect(result.removals).to.be.an('array')
                expect(result.removals.length).to.equal(0)
            })

            it('can add links in batch', async () => {
                const batchId = await proxy.createBatch()
                
                const link1 = new Link({
                    source: 'test://source1',
                    predicate: 'test://predicate1',
                    target: 'test://target1'
                })
                const link2 = new Link({
                    source: 'test://source2',
                    predicate: 'test://predicate2',
                    target: 'test://target2'
                })

                // Add links to batch
                await proxy.add(link1, 'shared', batchId)
                await proxy.add(link2, 'shared', batchId)

                // Links should not be visible before commit
                let links = await proxy.get({} as LinkQuery)
                expect(links.length).to.equal(0)

                // Commit batch
                const result = await proxy.commitBatch(batchId)
                expect(result.additions.length).to.equal(2)
                expect(result.removals.length).to.equal(0)

                // Verify links are now visible
                links = await proxy.get({} as LinkQuery)
                expect(links.length).to.equal(2)
                expect(links.map(l => l.data.target)).to.include('test://target1')
                expect(links.map(l => l.data.target)).to.include('test://target2')
            })

            it('can remove links in batch', async () => {
                // Add some initial links
                const link1 = new Link({
                    source: 'test://source1',
                    predicate: 'test://predicate1',
                    target: 'test://target1'
                })
                const link2 = new Link({
                    source: 'test://source2',
                    predicate: 'test://predicate2',
                    target: 'test://target2'
                })

                const expr1 = await proxy.add(link1)
                const expr2 = await proxy.add(link2)

                // Create batch for removals
                const batchId = await proxy.createBatch()
                
                // Remove links in batch
                await proxy.remove(expr1, batchId)
                await proxy.remove(expr2, batchId)

                // Links should still be visible before commit
                let links = await proxy.get({} as LinkQuery)
                expect(links.length).to.equal(2)

                // Commit batch
                const result = await proxy.commitBatch(batchId)
                expect(result.additions.length).to.equal(0)
                expect(result.removals.length).to.equal(2)

                // Verify links are now removed
                links = await proxy.get({} as LinkQuery)
                expect(links.length).to.equal(0)
            })

            it('can mix additions and removals in batch', async () => {
                // Add an initial link
                const link1 = new Link({
                    source: 'test://source1',
                    predicate: 'test://predicate1',
                    target: 'test://target1'
                })
                const expr1 = await proxy.add(link1)

                // Create batch
                const batchId = await proxy.createBatch()

                // Remove existing link and add new one in batch
                await proxy.remove(expr1, batchId)
                const link2 = new Link({
                    source: 'test://source2',
                    predicate: 'test://predicate2',
                    target: 'test://target2'
                })
                await proxy.add(link2, 'shared', batchId)

                // Original state should be unchanged before commit
                let links = await proxy.get({} as LinkQuery)
                expect(links.length).to.equal(1)
                expect(links[0].data.target).to.equal('test://target1')

                // Commit batch
                const result = await proxy.commitBatch(batchId)
                expect(result.additions.length).to.equal(1)
                expect(result.removals.length).to.equal(1)

                // Verify final state
                links = await proxy.get({} as LinkQuery)
                expect(links.length).to.equal(1)
                expect(links[0].data.target).to.equal('test://target2')
            })

            it('can update links in batch', async () => {
                // Add an initial link
                const link1 = new Link({
                    source: 'test://source1',
                    predicate: 'test://predicate1',
                    target: 'test://target1'
                })
                const expr1 = await proxy.add(link1)

                // Create batch
                const batchId = await proxy.createBatch()

                // Update link in batch
                const newLink = new Link({
                    source: 'test://source1',
                    predicate: 'test://predicate1',
                    target: 'test://updated-target'
                })
                await proxy.update(expr1, newLink, batchId)

                // Original state should be unchanged before commit
                let links = await proxy.get({} as LinkQuery)
                expect(links.length).to.equal(1)
                expect(links[0].data.target).to.equal('test://target1')

                // Commit batch
                const result = await proxy.commitBatch(batchId)
                expect(result.additions.length).to.equal(1)
                expect(result.removals.length).to.equal(1)

                // Verify final state
                links = await proxy.get({} as LinkQuery)
                expect(links.length).to.equal(1)
                expect(links[0].data.target).to.equal('test://updated-target')
            })

            it('can handle multiple batches concurrently', async () => {
                // Create two batches
                const batchId1 = await proxy.createBatch()
                const batchId2 = await proxy.createBatch()

                // Add different links to each batch
                const link1 = new Link({
                    source: 'test://source1',
                    predicate: 'test://predicate1',
                    target: 'test://target1'
                })
                const link2 = new Link({
                    source: 'test://source2',
                    predicate: 'test://predicate2',
                    target: 'test://target2'
                })

                await proxy.add(link1, 'shared', batchId1)
                await proxy.add(link2, 'shared', batchId2)

                // Verify no links are visible yet
                let links = await proxy.get({} as LinkQuery)
                expect(links.length).to.equal(0)

                // Commit first batch
                const result1 = await proxy.commitBatch(batchId1)
                expect(result1.additions.length).to.equal(1)
                expect(result1.removals.length).to.equal(0)

                // Verify only first link is visible
                links = await proxy.get({} as LinkQuery)
                expect(links.length).to.equal(1)
                expect(links[0].data.target).to.equal('test://target1')

                // Commit second batch
                const result2 = await proxy.commitBatch(batchId2)
                expect(result2.additions.length).to.equal(1)
                expect(result2.removals.length).to.equal(0)

                // Verify both links are now visible
                links = await proxy.get({} as LinkQuery)
                expect(links.length).to.equal(2)
                expect(links.map(l => l.data.target)).to.include('test://target1')
                expect(links.map(l => l.data.target)).to.include('test://target2')
            })

            it('handles batch operations with addLinks and removeLinks', async () => {
                const batchId = await proxy.createBatch()

                // Add multiple links in one call
                const links = [
                    new Link({
                        source: 'test://source1',
                        predicate: 'test://predicate1',
                        target: 'test://target1'
                    }),
                    new Link({
                        source: 'test://source2',
                        predicate: 'test://predicate2',
                        target: 'test://target2'
                    })
                ]

                await proxy.addLinks(links, 'shared', batchId)

                // Verify links are not visible yet
                let currentLinks = await proxy.get({} as LinkQuery)
                expect(currentLinks.length).to.equal(0)

                // Commit batch
                const result = await proxy.commitBatch(batchId)
                expect(result.additions.length).to.equal(2)
                expect(result.removals.length).to.equal(0)

                // Verify links are now visible
                currentLinks = await proxy.get({} as LinkQuery)
                expect(currentLinks.length).to.equal(2)

                // Create new batch for removal
                const removeBatchId = await proxy.createBatch()

                // Remove multiple links in one call
                await proxy.removeLinks(currentLinks, removeBatchId)

                // Verify links are still visible before commit
                currentLinks = await proxy.get({} as LinkQuery)
                expect(currentLinks.length).to.equal(2)

                // Commit removal batch
                const removeResult = await proxy.commitBatch(removeBatchId)
                expect(removeResult.additions.length).to.equal(0)
                expect(removeResult.removals.length).to.equal(2)

                // Verify all links are removed
                currentLinks = await proxy.get({} as LinkQuery)
                expect(currentLinks.length).to.equal(0)
            })

        })

        // Not under the skipped block above: these are the batch tests of
        // `perspective.mutate`, and they run.
        describe('Batch operations of mutate', () => {
            let ad4mClient: Ad4mClient

            beforeEach(() => {
                ad4mClient = testContext.ad4mClient!
            })

            describe("mutate in a batch", () => {
                @Model({ name: "BatchedNote" })
                class BatchedNote extends Ad4mModel {
                    @Property({ through: "batchnote://title", resolveLanguage: "literal" })
                    title: string = "";
                }
                const shape = BatchedNote.generateSHACL().shape;
                const instanceLinks = (perspective: PerspectiveProxy, id: string) =>
                    perspective.get(new LinkQuery({ source: id, predicate: "batchnote://title" }));

                it("stages the ops of several mutate calls until the commit", async () => {
                    const perspective = await ad4mClient.perspective.add("test-batch-mutate");
                    await perspective.registerShapes([shape]);
                    const batchId = await perspective.createBatch();

                    await perspective.mutate(
                        [{ op: "create", class: shape.targetClass, id: "test://note1", values: { title: "one" } }],
                        { batch: batchId },
                    );
                    await perspective.mutate(
                        [{ op: "create", class: shape.targetClass, id: "test://note2", values: { title: "two" } }],
                        { batch: batchId },
                    );

                    expect(await instanceLinks(perspective, "test://note1")).to.have.length(0);
                    expect(await instanceLinks(perspective, "test://note2")).to.have.length(0);

                    const diff = await perspective.commitBatch(batchId);
                    expect(diff.additions.length).to.be.greaterThan(1);
                    expect(diff.removals.length).to.equal(0);

                    expect(await instanceLinks(perspective, "test://note1")).to.have.length(1);
                    expect(await instanceLinks(perspective, "test://note2")).to.have.length(1);
                });

                it("commits an update and a delete staged in one batch", async () => {
                    const perspective = await ad4mClient.perspective.add("test-batch-mutate-update");
                    await perspective.registerShapes([shape]);
                    await perspective.mutate([
                        { op: "create", class: shape.targetClass, id: "test://keep", values: { title: "old" } },
                        { op: "create", class: shape.targetClass, id: "test://drop", values: { title: "gone" } },
                    ]);

                    const batchId = await perspective.createBatch();
                    await perspective.mutate(
                        [
                            { op: "update", class: shape.targetClass, id: "test://keep", set: { title: "new" } },
                            { op: "delete", class: shape.targetClass, id: "test://drop" },
                        ],
                        { batch: batchId },
                    );

                    // Nothing changed before the commit.
                    let keep = await instanceLinks(perspective, "test://keep");
                    expect(keep.map((l) => Literal.fromUrl(l.data.target).get().data)).to.deep.equal(["old"]);
                    expect(await instanceLinks(perspective, "test://drop")).to.have.length(1);

                    await perspective.commitBatch(batchId);

                    keep = await instanceLinks(perspective, "test://keep");
                    expect(keep.map((l) => Literal.fromUrl(l.data.target).get().data)).to.deep.equal(["new"]);
                    expect(await instanceLinks(perspective, "test://drop")).to.have.length(0);
                });
            });
        })

        describe('PerspectiveProxy', () => {
            let proxy: PerspectiveProxy
            let ad4mClient: Ad4mClient
            before(async () => {
                ad4mClient = testContext.ad4mClient!
                proxy = await ad4mClient.perspective.add("proxy test");
            })

            it('can do link CRUD', async () => {
                const all = new LinkQuery({})
                const testLink = new Link({
                    source: 'test://source',
                    predicate: 'test://predicate',
                    target: 'test://target'
                })

                expect(await proxy.get(all)).to.eql([])

                await proxy.add(testLink)
                let links = await proxy.get(all)
                expect(links.length).to.equal(1)

                let link = new Link(links[0].data)
                expect(link).to.eql(testLink)

                const updatedLink = new Link({
                    source: link.source,
                    predicate: link.predicate,
                    target: 'test://new_target'
                })
                await proxy.update(links[0], updatedLink)

                links = await proxy.get(all)
                expect(links.length).to.equal(1)
                link = new Link(links[0].data)
                expect(link).to.eql(updatedLink)

                await proxy.remove(links[0])
                expect(await proxy.get(all)).to.eql([])
            })

            it('an on() handler fires without awaiting; its release stops it and leaves the others listening', async () => {
                const p = await ad4mClient.perspective.add("proxy listener test")
                try {
                    const first = sinon.fake()
                    const releaseFirst = p.on('link-added', ({ link }) => first(link))
                    await p.add(new Link({ source: 'test://listener', predicate: 'test://p', target: 'test://one' }))
                    await pollUntil(() => first.callCount === 1, { label: 'link-added on the first handler' })

                    const same = (await ad4mClient.perspective.byUUID(p.uuid))!
                    expect(same).to.equal(p)
                    const second = sinon.fake()
                    same.on('link-added', ({ link }) => second(link))
                    releaseFirst()
                    await p.add(new Link({ source: 'test://listener', predicate: 'test://p', target: 'test://two' }))
                    await pollUntil(() => second.callCount === 1, { label: 'link-added on the second handler' })
                    // Both handlers share one socket, so the first would have seen the event by now.
                    expect(first.callCount).to.equal(1)
                    expect(second.getCall(0).args[0].data.target).to.equal('test://two')
                    p.dispose()
                } finally {
                    await ad4mClient.perspective.remove(p.uuid)
                }
            })

            it('perspective.all() is a live list that keeps one proxy per perspective', async () => {
                const list = ad4mClient.perspective.all()
                const unsubscribe = list.subscribe(() => {})
                const listed = (uuid: string) => list.getSnapshot().value?.find((x) => x.uuid === uuid)
                const p = await ad4mClient.perspective.add("live list test")
                try {
                    await pollUntil(() => listed(p.uuid) !== undefined, { label: 'the new perspective in the list' })
                    expect(listed(p.uuid)).to.equal(p)

                    await ad4mClient.perspective.update(p.uuid, "live list test renamed")
                    await pollUntil(() => p.name === "live list test renamed", { label: 'the new name on the proxy' })
                    expect((await list).find((x) => x.uuid === p.uuid)).to.equal(p)

                    await ad4mClient.perspective.remove(p.uuid)
                    await pollUntil(() => listed(p.uuid) === undefined, { label: 'the removed perspective gone from the list' })
                } finally {
                    unsubscribe()
                    if (await ad4mClient.perspective.byUUID(p.uuid)) await ad4mClient.perspective.remove(p.uuid)
                }
            })

            it('can do singleTarget operations', async () => {
                const all = new LinkQuery({})

                expect(await proxy.get(all)).to.eql([])
                const link1 = new Link({
                    source: 'test://source',
                    predicate: 'test://predicate',
                    target: 'test://target1'
                })

                await proxy.setSingleTarget(link1)
                const result1 = (await proxy.get(all))[0].data
                expect(result1.source).to.equal(link1.source)
                expect(result1.predicate).to.equal(link1.predicate)
                expect(result1.target).to.equal(link1.target)
                expect(await proxy.getSingleTarget(new LinkQuery(link1))).to.equal('test://target1')

                const link2 = new Link({
                    source: 'test://source',
                    predicate: 'test://predicate',
                    target: 'test://target2'
                })

                await proxy.setSingleTarget(link2)

                const result2 = (await proxy.get(all))[0].data
                expect(result2.source).to.equal(link2.source)
                expect(result2.predicate).to.equal(link2.predicate)
                expect(result2.target).to.equal(link2.target)
                expect(await proxy.getSingleTarget(new LinkQuery(link1))).to.equal('test://target2')
            })

            it('refuses a Prolog live query with 400', async () => {
                let error: any
                try {
                    await ad4mClient.perspective.subscribe(proxy.uuid, { sparql: 'triple(X, _, "todo-ontology://is-todo").' })
                } catch (e) {
                    error = e
                }
                expect(error, 'subscribe rejects').to.exist
                expect(error.status).to.equal(400)
                expect(error.body).to.include('Prolog live queries are no longer supported')
            })
        })
    }
}
