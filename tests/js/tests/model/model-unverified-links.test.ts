/**
 * Ad4mModel — links whose signature does not verify are withheld (issue #1113)
 *
 * The store records a signature verdict for every link, computed from the
 * signature when the link is inserted. A model read reads the admitted links
 * only: a link whose signature does not verify gives no value, and the read
 * has no option that changes this.
 *
 * The forged link here is the one a peer without the author's key can produce:
 * a real signed link with its target swapped, stamped *later* than the
 * original. Under last-write-wins that later value would become the property,
 * so it is the case the rule exists for. Everything is driven through the
 * public model API (`findAll`, `findOne`) that a client uses. A raw
 * `queryLinks` with `includeUnverified` shows that the forged link is stored,
 * so no case can pass because the link was never there.
 *
 * The same rule applies to the rows under `__links`, the order behind
 * `limit` (a forged link must not reorder a page), and a typed relation, with
 * or without a `where`.
 *
 * Which instances are *selected* (`where`, `count`) follows the same rule, and
 * class membership reads verified links only; that is tested in
 * `model-selection-unverified.test.ts`.
 *
 * Run with:
 *   pnpm ts-mocha -p tsconfig.json --timeout 120000 --exit tests/model/model-unverified-links.test.ts
 */

import { expect } from "chai";
import {
  Ad4mClient,
  Ad4mModel,
  Flag,
  HasMany,
  Link,
  LinkExpression,
  LinkQuery,
  Literal,
  Model,
  PerspectiveProxy,
  Property,
} from "@coasys/ad4m";
import { startAgent } from "../../helpers/index.js";
import { getSharedAgent } from "./hooks.js";

@Model({ name: "UnverifiedRecipe" })
class UnverifiedRecipe extends Ad4mModel {
  @Flag({ through: "uvr://type", value: "uvr://recipe" })
  type = "uvr://recipe";

  /** Gets a forged later value. */
  @Property({ through: "uvr://name" })
  name: string = "";

  /** Only ever signed: the control, present both ways. */
  @Property({ through: "uvr://cuisine" })
  cuisine: string = "";
}

@Model({ name: "UnverifiedComment" })
class UnverifiedComment extends Ad4mModel {
  @Flag({ through: "uvc://type", value: "uvc://comment" })
  type = "uvc://comment";

  @Property({ through: "uvc://body" })
  body: string = "";

  @Property({ through: "uvc://status" })
  status: string = "";
}

/** A typed relation: the SDK gives it a generated conformance getter. */
@Model({ name: "UnverifiedPost" })
class UnverifiedPost extends Ad4mModel {
  @Flag({ through: "uvp://type", value: "uvp://post" })
  type = "uvp://post";

  @HasMany(() => UnverifiedComment, { through: "uvp://comment" })
  comments: string[] = [];
}

/** A typed relation with a `where`, read after the getter fills it. */
@Model({ name: "UnverifiedModeratedPost" })
class UnverifiedModeratedPost extends Ad4mModel {
  @Flag({ through: "uvm://type", value: "uvm://post" })
  type = "uvm://post";

  @HasMany(() => UnverifiedComment, {
    through: "uvm://comment",
    where: { status: "approved" },
  })
  approved: string[] = [];
}

describe("Ad4mModel — unverified links are withheld by default", function () {
  this.timeout(120_000);

  let ownStop: (() => Promise<void>) | null = null;
  let ad4m: Ad4mClient;
  let perspective: PerspectiveProxy;
  let recipeId: string;
  let realUpdatedAt: unknown;

  before(async () => {
    const shared = getSharedAgent();
    if (shared) {
      ad4m = shared.client;
    } else {
      const agent = await startAgent("model-unverified-links");
      ad4m = agent.client;
      ownStop = agent.stop;
    }
    perspective = await ad4m.perspective.add("model-unverified-links-test");
    await UnverifiedRecipe.register(perspective);
    await UnverifiedComment.register(perspective);
    await UnverifiedPost.register(perspective);
    await UnverifiedModeratedPost.register(perspective);

    const recipe = new UnverifiedRecipe(perspective);
    recipe.name = "real";
    recipe.cuisine = "thai";
    await recipe.save();
    recipeId = recipe.id;

    const before = await UnverifiedRecipe.findOne(perspective, { where: { id: recipeId } });
    realUpdatedAt = (before as any)?.updatedAt;

    // The agent's own signed `name` link, with its target swapped after
    // signing and its timestamp moved later. The signature no longer covers
    // the data, so the executor stores it as unverified.
    const [signed] = await perspective.get(
      new LinkQuery({ source: recipeId, predicate: "uvr://name" })
    );
    expect(signed, "the signed name link").to.exist;
    const forged = {
      author: signed.author,
      timestamp: new Date(Date.parse(signed.timestamp) + 60_000).toISOString(),
      data: {
        source: signed.data.source,
        predicate: signed.data.predicate,
        target: Literal.from("forged").toUrl(),
      },
      proof: { key: signed.proof.key, signature: signed.proof.signature },
    } as LinkExpression;
    await perspective.addLinkExpression(forged);

    // A display read hides the forged link (its verdict is invalid).
    const nameLinks = await perspective.get(
      new LinkQuery({ source: recipeId, predicate: "uvr://name" })
    );
    const shown = nameLinks.find((l) => l.data.target.includes("forged"));
    expect(shown, "perspective.get hides the forged link").to.not.exist;
    // Precondition: the forged link is stored.
    expect(await storedTargets(recipeId, "uvr://name")).to.include(forged.data.target);
  });

  after(async () => {
    if (ownStop) await ownStop();
  });

  /** The targets of all stored links, the unverified ones included. */
  const storedTargets = async (source: string, predicate: string) =>
    (
      await ad4m.perspective.queryLinks(
        perspective.uuid,
        new LinkQuery({ source, predicate, includeUnverified: true }),
      )
    ).map((l) => l.data.target);

  it("does not read a forged later value", async () => {
    const all = await UnverifiedRecipe.findAll(perspective);
    const recipe = all.find((r) => r.id === recipeId);
    expect(recipe, "the recipe is still returned").to.exist;
    expect(recipe!.name).to.equal("real");
    expect(recipe!.cuisine).to.equal("thai");
    expect((recipe as any).updatedAt, "the forged link must not move updatedAt").to.deep.equal(
      realUpdatedAt
    );

    const one = await UnverifiedRecipe.findOne(perspective, { where: { id: recipeId } });
    expect(one?.name).to.equal("real");
  });

  it("leaves the forged link out of __links", async () => {
    const [found] = await UnverifiedRecipe.findAll(perspective, {
      where: { id: recipeId },
      links: ["name"],
    });
    expect(found.__links!.name.map((row) => row.data.target)).to.deep.equal([
      Literal.from("real").toUrl(),
    ]);
  });

  it("does not let a forged link reorder a page", async () => {
    // A second recipe with no name at all: only its type link, written
    // directly (`save()` would also write the `name = ""` initializer).
    // Unnamed sorts last, so page 1 of `order: { name: "ASC" }, limit: 1` is
    // the first recipe. A forged name that sorts first would put the second
    // recipe there instead.
    const otherId = "uvr://recipe/unnamed";
    const typeLink = await perspective.add(
      new Link({ source: otherId, predicate: "uvr://type", target: "uvr://recipe" })
    );
    await perspective.addLinkExpression({
      author: typeLink.author,
      timestamp: typeLink.timestamp,
      data: {
        source: otherId,
        predicate: "uvr://name",
        target: Literal.from("aaa").toUrl(),
      },
      proof: { key: typeLink.proof.key, signature: typeLink.proof.signature },
    } as LinkExpression);

    const page = await UnverifiedRecipe.findAll(perspective, {
      order: { name: "ASC" },
      limit: 1,
    });
    expect(page.map((r) => r.id)).to.deep.equal([recipeId]);
    expect(await storedTargets(otherId, "uvr://name")).to.deep.equal([
      Literal.from("aaa").toUrl(),
    ]);
  });

  it("does not let a forged link add a target to a typed relation", async () => {
    const comment = async (body: string) => {
      const c = new UnverifiedComment(perspective);
      c.body = body;
      await c.save();
      return c.id;
    };
    const realId = await comment("real");
    const otherId = await comment("other");
    const post = new UnverifiedPost(perspective);
    await post.save();

    // A signed link to the real comment, then the same link re-targeted to
    // the other, genuine comment after signing.
    const signed = await perspective.add(
      new Link({ source: post.id, predicate: "uvp://comment", target: realId })
    );
    await perspective.addLinkExpression({
      author: signed.author,
      timestamp: new Date(Date.parse(signed.timestamp) + 60_000).toISOString(),
      data: { source: post.id, predicate: "uvp://comment", target: otherId },
      proof: { key: signed.proof.key, signature: signed.proof.signature },
    } as LinkExpression);

    const [found] = await UnverifiedPost.findAll(perspective, { where: { id: post.id } });
    expect(found.comments).to.deep.equal([realId]);
    expect(await storedTargets(post.id, "uvp://comment")).to.include(otherId);
  });

  it("does not let a forged value pass a typed relation's where", async () => {
    // Two genuine comments, each only its signed type link, so neither has a
    // `status` from `save()`'s initializers. One gets a signed "approved"; the
    // other's only `status` link is a forged "approved", re-targeted from its
    // signed type link.
    const comment = async (id: string) => {
      const typeLink = await perspective.add(
        new Link({ source: id, predicate: "uvc://type", target: "uvc://comment" })
      );
      return typeLink;
    };
    const signedId = "uvc://comment/approved-signed";
    const forgedId = "uvc://comment/approved-forged";
    await comment(signedId);
    const forgedType = await comment(forgedId);
    await perspective.add(
      new Link({
        source: signedId,
        predicate: "uvc://status",
        target: Literal.from("approved").toUrl(),
      })
    );
    await perspective.addLinkExpression({
      author: forgedType.author,
      timestamp: forgedType.timestamp,
      data: {
        source: forgedId,
        predicate: "uvc://status",
        target: Literal.from("approved").toUrl(),
      },
      proof: { key: forgedType.proof.key, signature: forgedType.proof.signature },
    } as LinkExpression);

    const post = new UnverifiedModeratedPost(perspective);
    await post.save();
    for (const target of [signedId, forgedId]) {
      await perspective.add(new Link({ source: post.id, predicate: "uvm://comment", target }));
    }

    const [found] = await UnverifiedModeratedPost.findAll(perspective, {
      where: { id: post.id },
    });
    expect(found.approved).to.deep.equal([signedId]);
    expect(await storedTargets(forgedId, "uvc://status")).to.include(
      Literal.from("approved").toUrl()
    );
  });

  it("refuses the removed includeUnverified option", async () => {
    const refused = await UnverifiedRecipe.findAll(perspective, {
      includeUnverified: true,
    } as any).then(
      () => "no error",
      (e: any) => String(e?.message ?? e),
    );
    expect(refused).to.match(/ad4m query: .*includeUnverified/);
  });
});
