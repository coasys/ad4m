import { ExpressionProof, Link, LinkExpressionInput, Literal, Perspective } from '@coasys/ad4m'
import { expect } from "chai";
import { TestContext } from './test-context'
import { pollUntil } from '../utils/utils'

function perspectiveSaying(text: string, source = "ad4m://self"): Perspective {
    const link = new LinkExpressionInput()
    link.author = "did:test"
    link.timestamp = new Date().toISOString()
    link.data = new Link({ source, predicate: "ad4m://says", target: Literal.from(text).toUrl() })
    link.proof = new ExpressionProof("sig", "key")
    return new Perspective([link])
}

const says = (text: string) => Literal.from(text).toUrl()

export default function directMessageTests(testContext: TestContext) {
    return () => {
        it("Alice's message reaches Bob's inbox, signed by Alice", async () => {
            const alice = testContext.alice!
            const bob = testContext.bob!
            const aliceDid = (await alice.agent.status()).did!
            const bobDid = (await bob.agent.status()).did!
            const text = `hello bob ${Date.now()}`

            expect(await alice.runtime.friendSendMessage(bobDid, perspectiveSaying(text))).to.be.true

            await pollUntil(async () => (await bob.runtime.messageInbox())
                .some(m => m.data.links[0]?.data.target === says(text)),
                { timeoutMs: 120000, intervalMs: 2000, label: "Alice's message in Bob's inbox" })
            const inbox = await bob.runtime.messageInbox()
            const received = inbox.filter(m => m.data.links[0]?.data.target === says(text))
            expect(received).to.have.length(1, "a message reads once")
            expect(received[0].author).to.equal(aliceDid)
            expect(received[0].proof.valid).to.be.true

            const sent = await alice.runtime.messageOutbox()
            expect(sent.some(s => s.recipient === bobDid && s.message.data.links[0]?.data.target === says(text))).to.be.true
            // Bob's inbox is Bob's: Alice's own holds nothing she sent him.
            expect((await alice.runtime.messageInbox()).some(m => m.data.links[0]?.data.target === says(text))).to.be.false
        })

        it("Bob's status reaches Alice, signed by Bob", async () => {
            const alice = testContext.alice!
            const bob = testContext.bob!
            const bobDid = (await bob.agent.status()).did!
            const text = `bob is in ${Date.now()}`

            expect(await bob.runtime.setStatus(perspectiveSaying(text, bobDid))).to.be.true

            await pollUntil(async () => (await alice.runtime.friendStatus(bobDid))
                ?.data.links[0]?.data.target === says(text),
                { timeoutMs: 120000, intervalMs: 2000, label: "Bob's status at Alice" })
            const status = await alice.runtime.friendStatus(bobDid)
            expect(status.author).to.equal(bobDid)
            expect(status.proof.valid).to.be.true
        })
    }
}
