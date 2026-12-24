import { Ad4mModel } from "./Ad4mModel";
import { Model, Property } from "./decorators";

/** One end's signature on a relationship credential. */
export interface VrcSignature {
  keyId: string;
  /** The head of the signer's key log that the signature names. */
  kelHash: string;
  sig: string;
}

/**
 * The relationship credential as `identity.vrcs` returns it and `identity.vrcCheck` takes it:
 * the terms both people signed, and the two signatures. `a` is the lower of the two DIDs.
 */
export interface VrcBody {
  id: string;
  a: string;
  b: string;
  context: string;
  issuedMs: number;
  nonce: string;
  sigA: VrcSignature;
  sigB: VrcSignature;
}

/**
 * A relationship credential (VRC) as the executor stores it: the links of the subject
 * `vrc://<id>` in the agent's local perspective `vrc-relationships`. The perspective has no
 * neighbourhood, so none of these links reaches another agent.
 *
 * The links are the executor's. Read them; do not write them: a credential is made by the
 * exchange of `identity.vrcOffer`, `identity.vrcPropose` and `identity.vrcReceive`, and a
 * link written by hand holds no signature of the other person.
 * `identity.vrcCheck(body)` is the check: it reads both key logs.
 *
 * ```typescript
 * const mine = await VerifiableRelationship.findAll(perspective);
 * const verdict = await ad4m.identity.vrcCheck(mine[0].body);
 * ```
 */
@Model({ name: "VerifiableRelationship" })
export class VerifiableRelationship extends Ad4mModel {
  /** The lower of the two DIDs. */
  @Property({ through: "vrc://a" })
  a: string = "";

  /** The higher of the two DIDs. */
  @Property({ through: "vrc://b" })
  b: string = "";

  /** What the relationship is, as both people signed it. */
  @Property({ through: "vrc://context" })
  context: string = "";

  /** The whole credential, to hand to `identity.vrcCheck`. */
  @Property({ through: "vrc://body" })
  body: VrcBody = undefined as unknown as VrcBody;
}
