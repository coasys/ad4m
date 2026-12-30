// The local bootstrap languages and their addresses, read by
// scripts/build-universe-seeds.mjs (the `local` universe's seed holds exactly these) and by the
// Dockerfile (the file-storage language's address).
//
// The address algorithm is the executor's legacy_content_hash() (ad4m-legacy-hash-v0):
// SHA-256 -> multihash -> CIDv1 (codec 0x00) -> base58btc multibase -> "Qm" prefix. No npm
// dependencies: Docker builds run this without `pnpm install`.

import { createHash } from "node:crypto";
import { existsSync, readdirSync, readFileSync, statSync, writeFileSync } from "node:fs";
import { dirname, join, relative } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

export const LOCAL_DIR = dirname(fileURLToPath(import.meta.url));

/** The local languages: the role in the seed and the file that holds the bundle. */
export const LOCAL_LANGUAGES = [
    // The real language-language, neighbourhood language and file storage language, built for the local universe: they
    // keep their data in the universe's bootstrap store gateway, so every executor of the universe finds the spaces,
    // languages and files of the others (see README, "Stores").
    { role: "languageLanguage", file: "gateway-language-language.js" },
    { role: "agentLanguage", file: "agent-language.js" },
    { role: "neighbourhoodLanguage", file: "gateway-neighbourhood-language.js" },
    { role: "perspectiveLanguage", file: "perspective-language.js" },
    { role: "linkLanguage", file: "link-language.js" },
    {
        role: "serverLinkLanguage",
        file: "server-link-language.js",
        // Its template parameters are those of the language (an app offers a template that has `SERVER_URL`
        // as a server link language).
        meta: {
            name: "Server Link Language",
            description: "Link language that syncs through the link server of the local universe",
            possibleTemplateParams: ["SERVER_URL", "UID"],
        },
    },
    { role: "fileStorageLanguage", file: "gateway-file-storage-language.js" },
];

const BASE58_ALPHABET = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";

function base58Encode(bytes) {
    const digits = [0];
    for (let i = 0; i < bytes.length; i++) {
        let carry = bytes[i];
        for (let j = 0; j < digits.length; j++) {
            carry += digits[j] << 8;
            digits[j] = carry % 58;
            carry = (carry / 58) | 0;
        }
        while (carry > 0) {
            digits.push(carry % 58);
            carry = (carry / 58) | 0;
        }
    }
    let result = "";
    for (let i = 0; i < bytes.length && bytes[i] === 0; i++) result += BASE58_ALPHABET[0];
    for (let i = digits.length - 1; i >= 0; i--) result += BASE58_ALPHABET[digits[i]];
    return result;
}

/** The address of a bundle: the executor's `legacy_content_hash` (`Qmz...`). */
export function legacyAddress(bundle) {
    const sha256 = createHash("sha256").update(bundle, "utf8").digest();
    const cid = Buffer.concat([Buffer.from([0x01, 0x00, 0x12, 0x20]), sha256]);
    return "Qmz" + base58Encode(cid);
}

/**
 * `{ addresses, bundles, entries }` by role, read from `dir` (default: this directory). `entries` are the
 * `{ key, value }` pairs the language-language keeps in the gateway for every one of these languages, as
 * a publish writes them: the bundle under its address and its meta under `meta-<address>`.
 * `publishLocalLanguages` puts them there.
 */
export function readLocalLanguages(dir = LOCAL_DIR) {
    const addresses = {};
    const bundles = {};
    for (const { role, file } of LOCAL_LANGUAGES) {
        const path = join(dir, file);
        if (!existsSync(path)) throw new Error(`Missing: ${path}`);
        bundles[role] = readFileSync(path, "utf8");
        addresses[role] = legacyAddress(bundles[role]);
    }
    const entries = [];
    for (const { role, meta } of LOCAL_LANGUAGES) {
        const address = addresses[role];
        entries.push({ key: address, value: bundles[role] });
        entries.push({
            key: `meta-${address}`,
            value: JSON.stringify({
                author: "",
                timestamp: "1970-01-01T00:00:00.000Z",
                data: {
                    address,
                    author: "",
                    name: meta?.name ?? role,
                    description: meta?.description ?? `Bootstrap ${role}`,
                    possibleTemplateParams: meta?.possibleTemplateParams ?? ["uid", "name"],
                    templateAppliedParams: null,
                    templateSourceLanguageAddress: null,
                    templated: false,
                },
                proof: { key: "", signature: "" },
            }),
        });
    }
    return { addresses, bundles, entries };
}

/**
 * Puts the local languages in the gateway at `gatewayUrl` (the universe's `bootstrapStoreGateway`), so an
 * executor that has the seed finds every system language through its language-language. A key the gateway
 * holds already is the same content (the key is its hash), so that is no failure; any other answer throws.
 * A gateway that checks a membrane (`STORE_KEYS`) takes the write only with its `replaceToken` (its `REPLACE_TOKEN`),
 * as the deployed bootstrap publish sends its operator token.
 */
export async function publishLocalLanguages(gatewayUrl, dir = LOCAL_DIR, replaceToken = undefined) {
    for (const { key, value } of readLocalLanguages(dir).entries) {
        const response = await fetch(gatewayUrl, {
            method: "POST",
            headers: {
                "content-type": "application/json",
                ...(replaceToken ? { authorization: `Bearer ${replaceToken}` } : {}),
            },
            body: JSON.stringify({ key, value }),
        });
        const answer = await response.text();
        if (response.status === 400 && answer.includes("Key already exists")) continue;
        if (!response.ok) throw new Error(`The gateway ${gatewayUrl} refused ${key}: ${response.status} ${answer}`);
    }
}

/** The language fields of the `local` universe's seed, in `{ field: value }` form. */
export function localLanguageFields(dir = LOCAL_DIR) {
    const { addresses, bundles } = readLocalLanguages(dir);
    return {
        // The server link language first: it syncs through the local link server, so two executors that
        // find each other's neighbourhoods and languages in the local gateway share a space. The plain-JS
        // one keeps its links in one executor.
        knownLinkLanguages: [addresses.serverLinkLanguage, addresses.linkLanguage],
        directMessageLanguage: "",
        agentLanguage: addresses.agentLanguage,
        perspectiveLanguage: addresses.perspectiveLanguage,
        neighbourhoodLanguage: addresses.neighbourhoodLanguage,
        fileStorageLanguage: addresses.fileStorageLanguage,
        languageLanguageBundle: bundles.languageLanguage,
    };
}

// The files each build below is made from (`AD4M_UNIVERSE=local`), relative to the repository root. A change to one
// of them makes the committed build old: `checkLanguageBuilds` then fails until it is rebuilt.
// `universe-build.ts` is what every `esbuild.ts` builds through: it writes the universe header and replaces the
// `@ad4m-universe:` tokens. Of `universes.json`, the `local` entry counts (`buildSourceHash`): the build writes its
// URLs into every bundle.
const BUILD_COMMON = ["bootstrap-languages/universe-build.ts", "ad4m-ldk/js/package.json", "ad4m-ldk/js/src"];
const buildSources = (folder) => [`${folder}/index.ts`, `${folder}/esbuild.ts`, `${folder}/package.json`, ...BUILD_COMMON];
export const BUILT_LANGUAGES = {
    "server-link-language.js": [...buildSources("bootstrap-languages/server-link-language"), "bootstrap-languages/server-link-language/src"],
    "gateway-neighbourhood-language.js": buildSources("bootstrap-languages/neighbourhood-language"),
    "gateway-language-language.js": buildSources("bootstrap-languages/language-language"),
    "gateway-file-storage-language.js": buildSources("bootstrap-languages/centralized-file-storage"),
};

/** The record of what each committed build was built from. */
export const BUILD_RECORD = join(LOCAL_DIR, "built-languages.json");

/** SHA-256 over every source of the build `file` (folders walked), each as its path and its bytes, in path order. */
export function buildSourceHash(root, file) {
    const files = [];
    const walk = (path) => {
        if (statSync(path).isDirectory()) for (const name of readdirSync(path)) walk(join(path, name));
        else files.push(relative(root, path).split("\\").join("/"));
    };
    for (const source of BUILT_LANGUAGES[file]) walk(join(root, source));
    const hash = createHash("sha256");
    for (const name of files.sort()) hash.update(`${name}\0`).update(readFileSync(join(root, name))).update("\0");
    // The build writes the local universe's URLs (gateway, link server) into the bundle, so they count as a source.
    hash.update(JSON.stringify(JSON.parse(readFileSync(join(root, "universes.json"), "utf8")).universes.local));
    return hash.digest("hex");
}

/** `{ file: { sources, bundle } }`: the hashes of the sources and of each committed build, as they are now. */
export function languageBuilds(root, dir = LOCAL_DIR) {
    return Object.fromEntries(
        Object.keys(BUILT_LANGUAGES).map((file) => [
            file,
            { sources: buildSourceHash(root, file), bundle: createHash("sha256").update(readFileSync(join(dir, file))).digest("hex") },
        ]),
    );
}

/**
 * Throws unless every committed build (`BUILT_LANGUAGES`) is the one recorded in `BUILD_RECORD` and was built from
 * the sources as they are now. The rebuild steps are in this folder's README.
 */
export function checkLanguageBuilds(root, dir = LOCAL_DIR, record = BUILD_RECORD) {
    const recorded = JSON.parse(readFileSync(record, "utf8"));
    const now = languageBuilds(root, dir);
    const rebuild = "rebuild it (bootstrap-languages/local/README.md, \"Built languages\")";
    for (const file of Object.keys(BUILT_LANGUAGES)) {
        if (recorded[file]?.bundle !== now[file].bundle) throw new Error(`bootstrap-languages/local/${file} is not the recorded build: ${rebuild}`);
        if (recorded[file].sources !== now[file].sources) throw new Error(`the sources of bootstrap-languages/local/${file} changed since it was built: ${rebuild}`);
    }
}

// `node bootstrap-languages/local/languages.mjs record-builds` writes the record after a rebuild.
if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href && process.argv[2] === "record-builds") {
    writeFileSync(BUILD_RECORD, `${JSON.stringify(languageBuilds(join(LOCAL_DIR, "..", "..")), null, 2)}\n`);
    console.log(`wrote ${BUILD_RECORD}`);
}
