/**
 * Ad4mModel — links a bulk import brings in
 *
 * Invariant: a link signed by an agent this executor has never seen counts
 * (`proof.valid`, and model reads) as soon as `runtime.importData` answers:
 * the import reads its file's signers before it judges the links.
 *
 * Run with:
 *   pnpm ts-mocha -p tsconfig.json --timeout 120000 --exit tests/model/model-import-verdicts.test.ts
 */

import { expect } from "chai";
import * as fs from "fs";
import * as os from "os";
import * as path from "path";
import { Ad4mClient, LinkQuery, PerspectiveProxy } from "@coasys/ad4m";
import { startAgent } from "../../helpers/index.js";
import { getSharedAgent } from "./hooks.js";
import { testPeer } from "../../utils/testPeer.js";
import { TestComment, TestPost } from "./models.js";

const HAS_COMMENT = "test://has_comment";

describe("Ad4mModel — imported links", function () {
  this.timeout(120_000);

  let ownStop: (() => Promise<void>) | null = null;
  let ad4m: Ad4mClient;
  let perspective: PerspectiveProxy;
  let dir: string;

  before(async () => {
    const shared = getSharedAgent();
    if (shared) {
      ad4m = shared.client;
    } else {
      const agent = await startAgent("model-import-verdicts");
      ad4m = agent.client;
      ownStop = agent.stop;
    }
    perspective = await ad4m.perspective.add("model-import-verdicts-test");
    await TestPost.register(perspective);
    await TestComment.register(perspective);
    dir = fs.mkdtempSync(path.join(os.tmpdir(), "ad4m-import-"));
  });

  after(async () => {
    // `dir` is unset when `before` failed, and the executor must stop whatever fails here.
    try {
      if (dir) fs.rmSync(dir, { recursive: true, force: true });
    } finally {
      if (ownStop) await ownStop();
    }
  });

  it("counts the links of a signer it has never seen, right after the import", async () => {
    const post = await TestPost.create(perspective, { title: "imported" });
    const comment = await TestComment.create(perspective, { body: "from a peer" });
    const peer = testPeer();
    const file = path.join(dir, "export.json");
    fs.writeFileSync(
      file,
      JSON.stringify({
        links: [peer.link({ source: post.id, predicate: HAS_COMMENT, target: comment.id })],
      }),
    );

    const result = await ad4m.runtime.importPerspective(perspective.uuid, file);
    expect(result.imported).to.equal(1);

    const [stored] = await perspective.get(
      new LinkQuery({ source: post.id, predicate: HAS_COMMENT }),
    );
    expect(stored.author).to.equal(peer.did);
    expect(stored.proof.valid).to.equal(true);

    // A model read counts only valid links.
    const [found] = await TestPost.findAll(perspective, { where: { id: post.id } });
    expect([...found.comments]).to.deep.equal([comment.id]);
  });
});
