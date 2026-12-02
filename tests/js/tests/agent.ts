import { Perspective, LinkExpression, Link, ExpressionProof, EntanglementProofInput } from "@coasys/ad4m";
import { TestContext } from './test-context'
import { pollUntil } from '../utils/utils'
import { expect } from "chai";
import * as sinon from "sinon";

async function ensureAgentIsReady(testContext: TestContext) {
    const ad4mClient = testContext.ad4mClient!;
    const status = await ad4mClient.agent.status();

    if (!status.isInitialized) {
        await ad4mClient.agent.generate("passphrase");
        return;
    }

    if (!status.isUnlocked) {
        await ad4mClient.agent.unlock("passphrase");
    }
}

export default function agentTests(testContext: TestContext) {
    return () => {
        describe('basic agent operations', () => {
            it('can get and create agent store', async () => {
                const ad4mClient = testContext.ad4mClient!

                const agentUpdated = sinon.fake()
                ad4mClient.on('agent-status-changed', ({ agent }) => agentUpdated(agent))
                
                const generate = await ad4mClient.agent.generate("passphrase")
                expect(generate.isInitialized).to.be.true;
                expect(generate.isUnlocked).to.be.true;

                await pollUntil(() => agentUpdated.calledOnce, { timeoutMs: 5000, label: "agent status changed after generate" });
                expect(agentUpdated.calledOnce).to.be.true;

                const lockAgent = await ad4mClient.agent.lock("passphrase");

                expect(lockAgent.isInitialized).to.be.true;
                expect(lockAgent.isUnlocked).to.be.false;

                await pollUntil(() => agentUpdated.calledTwice, { timeoutMs: 5000, label: "agent status changed after lock" });
                expect(agentUpdated.calledTwice).to.be.true;

                const unlockAgent = await ad4mClient.agent.unlock("passphrase");
                expect(unlockAgent.isInitialized).to.be.true;
                expect(unlockAgent.isUnlocked).to.be.true;

                await pollUntil(() => agentUpdated.calledThrice, { timeoutMs: 5000, label: "agent status changed after unlock" });
                expect(agentUpdated.calledThrice).to.be.true;
    
                // //Should be able to create a perspective
                // const create = await ad4mClient.perspective.add("test3");
                // expect(create.name).to.equal("test3");
    
                const agentDump = await ad4mClient.agent.status();
                expect(agentDump.isInitialized).to.be.true;
                expect(agentDump.isUnlocked).to.be.true;

                // #1229: the DID document is public — no reply or event carries a private key.
                const replies = {
                    generate, lock: lockAgent, unlock: unlockAgent, status: agentDump,
                    ...Object.fromEntries(agentUpdated.getCalls().map((call, i) => [`agent-status-changed #${i + 1}`, call.args[0]])),
                };
                for (const [what, reply] of Object.entries(replies)) {
                    const serialized = JSON.stringify(reply);
                    expect(serialized, what).to.include('publicKeyBase58');
                    expect(serialized, what).not.to.include('privateKey');
                }
            }),
            it('can get and create agent expression profile', async () => {
                const ad4mClient = testContext.ad4mClient!

                await ensureAgentIsReady(testContext)

                const agentUpdated = sinon.fake()
                ad4mClient.on('agent-updated', ({ agent }) => agentUpdated(agent))

                const currentAgent = await ad4mClient.agent.me();
                expect(currentAgent.perspective).not.to.be.undefined;
                expect(currentAgent.perspective!.links.length).to.equal(0);
                expect(currentAgent.directMessageLanguage).not.to.be.undefined;
                const oldDmLang = currentAgent.directMessageLanguage!

                let link = new LinkExpression();
                link.author = "did:test";
                link.timestamp = new Date().toISOString();
                link.data = new Link({source: "ad4m://src", target: "test://target", predicate: "ad4m://pred"});
                link.proof = new ExpressionProof("sig", "key")
                const updatePerspective = await ad4mClient.agent.updatePublicPerspective(new Perspective([link]))
                expect(currentAgent.perspective).not.to.be.undefined
                expect(updatePerspective.perspective!.links.length).to.equal(1);

                await pollUntil(() => agentUpdated.calledOnce, { timeoutMs: 5000, label: "agent updated after perspective change" });
                expect(agentUpdated.calledOnce).to.be.true;
                expect(agentUpdated.getCall(0).args[0]).to.deep.equal(updatePerspective)

                const updatePublicLanguage = await ad4mClient.agent.updateDirectMessageLanguage("newlang");
                expect(currentAgent.perspective).not.to.be.undefined
                expect(updatePublicLanguage.perspective!.links.length).to.equal(1);
                expect(updatePublicLanguage.directMessageLanguage).to.equal("newlang");

                await pollUntil(() => agentUpdated.calledTwice, { timeoutMs: 5000, label: "agent updated after DM language change" });
                expect(agentUpdated.calledTwice).to.be.true;
                expect(agentUpdated.getCall(1).args[0]).to.deep.equal(updatePublicLanguage)

                const currentAgentPostUpdate = await ad4mClient.agent.me();
                expect(currentAgent.perspective).not.to.be.undefined;
                expect(currentAgentPostUpdate.perspective!.links.length).to.equal(1);
                expect(currentAgentPostUpdate.directMessageLanguage).to.equal("newlang");

                const getByDid = (await ad4mClient.agent.byDID(currentAgent.did))!;
                expect(getByDid.did).to.equal(currentAgent.did);
                expect(currentAgent.perspective).not.to.be.undefined;
                expect(getByDid.perspective!.links.length).to.equal(1);
                expect(getByDid.directMessageLanguage).to.equal("newlang");

                await ad4mClient.agent.updateDirectMessageLanguage(oldDmLang);

                const getInvalidDid = await ad4mClient.agent.byDID("na");
                expect(getInvalidDid).to.equal(null);
            })
            it('can mutate agent public profile', async () => {
                const ad4mClient = testContext.ad4mClient!;

                const currentAgent = await ad4mClient.agent.me();
                expect(currentAgent.perspective).not.to.be.undefined;
                expect(currentAgent.perspective!.links.length).to.equal(1);
                expect(currentAgent.directMessageLanguage).not.to.be.undefined;

                await ad4mClient.agent.mutatePublicPerspective({
                    additions: [new Link({
                        source: "test://source-test",
                        predicate: "test://predicate-test",
                        target: "test://target-test"
                    })],
                    removals: []
                });

                const currentAgentPostMutation = await ad4mClient.agent.me();
                expect(currentAgentPostMutation.perspective).not.to.be.undefined;
                expect(currentAgentPostMutation.perspective!.links.length).to.equal(2);
                const link = currentAgentPostMutation.perspective!.links[0];

                await ad4mClient.agent.mutatePublicPerspective({
                    additions: [],
                    removals: [link]
                });

                const currentAgentPostDeletion = await ad4mClient.agent.me();
                expect(currentAgentPostDeletion.perspective).not.to.be.undefined;
                expect(currentAgentPostDeletion.perspective!.links.length).to.equal(1);
            })
            it('mutatePublicPerspective leaves no temporary perspective behind', async () => {
                const ad4mClient = testContext.ad4mClient!;
                const before = (await ad4mClient.perspective.all()).length;

                await ad4mClient.agent.mutatePublicPerspective({
                    additions: [new Link({
                        source: "test://source-temp",
                        predicate: "test://predicate-temp",
                        target: "test://target-temp"
                    })],
                    removals: []
                });

                expect((await ad4mClient.perspective.all()).length).to.equal(before);

                const added = (await ad4mClient.agent.me()).perspective!.links
                    .filter(l => l.data.source === "test://source-temp");
                await ad4mClient.agent.mutatePublicPerspective({ additions: [], removals: added });
            })
            it('can create entanglementProofPreFlight', async () => {
                const ad4mClient = testContext.ad4mClient!;

                //Check can generate a preflight key
                const preFlight = await ad4mClient.agent.entanglementProofPreFlight("ethAddr", "ethereum");
                expect(preFlight.deviceKey).to.equal("ethAddr");
                expect(preFlight.deviceKeyType).to.equal("ethereum");
                expect(preFlight.didSignedByDeviceKey).to.be.null;

                const verify = await ad4mClient.runtime.verifyStringSignedByDid(preFlight.did, preFlight.didSigningKeyId, "ethAddr", preFlight.deviceKeySignedByDid);
                expect(verify).to.be.true;

                //Check can save a entanglement proof
                preFlight.didSignedByDeviceKey = "ethSignedDID";
                const addProof = await ad4mClient.agent.addEntanglementProofs([preFlight as EntanglementProofInput]);
                expect(addProof[0]).to.deep.equal(preFlight);

                //Check can get entanglment proofs
                const getProofs = await ad4mClient.agent.getEntanglementProofs();
                expect(getProofs[0]).to.deep.equal(preFlight);

                //Check can delete entanglement proofs
                const deleteProofs = await ad4mClient.agent.deleteEntanglementProofs([preFlight as EntanglementProofInput]);
                expect(deleteProofs.length).to.be.equal(0);

                //Check entanglement proof is deleted on get
                const getProofsPostDelete = await ad4mClient.agent.getEntanglementProofs();
                expect(getProofsPostDelete.length).to.be.equal(0);
            })
            it('can signMessage', async () => {
                const ad4mClient = testContext.ad4mClient!;

                const signed = await ad4mClient.agent.signMessage("test");
                expect(signed).to.not.be.null;
            })
        })
    }
}