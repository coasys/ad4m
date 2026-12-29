/**
 * # Neighbourhood Store
 *
 * Expression language that stores neighbourhood metadata via a centralized
 * proxy (Cloudflare Workers KV).
 */

import axiod from "https://deno.land/x/axiod/mod.ts";
import { defineLanguage, agentCreateSignedExpression, hash } from "@coasys/ad4m-ldk";

// The universe's bootstrap store gateway: replaced when the bundle is built (universe-build.ts).
const PROXY_URL = "@ad4m-universe:bootstrapStoreGateway@/";

// A neighbourhood's address is the hash of its content, so the expression under
// an address never changes: keep the ones written or read here, and answer a
// repeat read without another round trip to the store.
const expressions = new Map<string, any>();

const language = defineLanguage({
    name: "neighbourhood-store",
    version: "0.1.0",

    async init() {},
    async teardown() {},
    interactions() { return []; },

    expression: {
        async create(neighbourhood: object): Promise<string> {
            // The address hashes the signed data: the signer sorts its keys, so the
            // address does not depend on the key order the caller sent, and it is
            // the content address of the stored expression's data.
            const expression = agentCreateSignedExpression(neighbourhood);
            const address = hash(JSON.stringify(expression.data));

            const neighbourhoodPostData = {
                key: address,
                value: JSON.stringify(expression),
            };
            const neighbourhoodPostResult = await axiod.post(PROXY_URL, neighbourhoodPostData);
            if (neighbourhoodPostResult.status != 200) {
                console.error("Upload neighbourhood data gets error: ", neighbourhoodPostResult);
            } else {
                expressions.set(address, expression);
            }

            return address;
        },

        async get(address: string): Promise<any> {
            const cid = address.toString();
            if (expressions.has(cid)) return expressions.get(cid);

            let presignedUrl;
            try {
                const getPresignedUrl = await axiod.get(PROXY_URL + `?key=${cid}`);
                presignedUrl = getPresignedUrl.data.url;
            } catch (e) {
                console.error("Get neighbourhood failed at getting presigned url", e);
                return null;
            }

            let neighbourhoodObject;
            try {
                const getNeighbourhoodObject = await axiod.get(presignedUrl);
                neighbourhoodObject = getNeighbourhoodObject.data;
            } catch (e) {
                console.error("Get meta information failed at getting meta information", e);
                return null;
            }

            // Not there (yet): not kept, so the next read asks again.
            if (neighbourhoodObject) expressions.set(cid, neighbourhoodObject);
            return neighbourhoodObject;
        },
    },
});

export const {
    name,
    version,
    init,
    teardown,
    interactions,
    expressionGet,
    expressionCreate,
} = language;
