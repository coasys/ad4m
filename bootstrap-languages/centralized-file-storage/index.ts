/**
 * # Centralized File Store
 *
 * Expression language that stores files via a centralized proxy
 * (Cloudflare Workers KV).
 */

import axiod from "https://deno.land/x/axiod/mod.ts";
import { defineLanguage, agentCreateSignedExpression, hash } from "@coasys/ad4m-ldk";

// The universe's bootstrap store gateway: replaced when the bundle is built (universe-build.ts).
const PROXY_URL = "@ad4m-universe:bootstrapStoreGateway@/";

export interface FileData {
    name: string;
    file_type: string;
    data_base64: string;
}

const language = defineLanguage({
    name: "centralized-file-store",
    version: "0.1.0",

    async init() {},
    async teardown() {},
    interactions() { return []; },

    expression: {
        async create(fileData: any): Promise<string> {
            try {
                if (typeof fileData === "string") {
                    fileData = JSON.parse(fileData);
                }
            } catch (_e) {}

            const data_uncompressed = Uint8Array.from(
                Buffer.from(fileData.data_base64, "base64")
            );

            const fileMetadata = {
                name: fileData.name,
                size: data_uncompressed.length,
                file_type: fileData.file_type,
                data_base64: fileData.data_base64,
            };

            // The address is the hash of the signed `data` as it is stored (signing sorts its keys),
            // which is what the gateway checks the key against.
            const expression = agentCreateSignedExpression(fileMetadata);
            const address = hash(JSON.stringify(expression.data));

            const postData = {
                key: address,
                value: JSON.stringify(expression),
            };
            try {
                const postResult = await axiod.post(PROXY_URL, postData);
                // An upload that stored nothing must not return an address.
                if (postResult.status != 200) {
                    throw new Error(`Upload of file ${address} failed: ${postResult.status} ${JSON.stringify(postResult.data)}`);
                }
            } catch (e: any) {
                if (e?.response?.status === 400 && e?.response?.data === "Key already exists") {
                    console.log("File already exists at key:", address, "— reusing existing upload");
                } else {
                    throw e;
                }
            }

            return address;
        },

        async get(address: string): Promise<any> {
            const cid = address.toString();

            let presignedUrl;
            try {
                const getPresignedUrl = await axiod.get(PROXY_URL + `?key=${cid}`);
                presignedUrl = getPresignedUrl.data.url;
            } catch (e) {
                console.error("Get File failed at getting presigned url", e);
                return null;
            }

            let object;
            try {
                const getObject = await axiod.get(presignedUrl);
                object = getObject.data;
            } catch (e) {
                console.error("Get meta information failed at getting meta information", e);
                return null;
            }

            return object;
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
