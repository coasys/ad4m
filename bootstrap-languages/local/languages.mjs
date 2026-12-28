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
    { role: "languageLanguage", file: "language-language.js" },
    { role: "agentLanguage", file: "agent-language.js" },
    { role: "neighbourhoodLanguage", file: "neighbourhood-language.js" },
    { role: "perspectiveLanguage", file: "perspective-language.js" },
    { role: "linkLanguage", file: "link-language.js" },
    {
        role: "serverLinkLanguage",
        file: "server-link-language.js",
        // Its template parameters are those of the language (WE offers a template that has `SERVER_URL`
        // as a server link language).
        meta: {
            name: "Server Link Language",
            description: "Link language that syncs through the link server of the local universe",
            possibleTemplateParams: ["SERVER_URL", "UID"],
        },
    },
    { role: "fileStorageLanguage", file: "file-storage-language.js" },
];

/** The empty table in language-language.js that `readLocalLanguages` fills. */
const BOOTSTRAP_TABLE = "/*bootstrap*/{}";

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
 * `{ addresses, bundles }` by role, read from `dir` (default: this directory). The language-language
 * bundle is the file with the other languages' store entries put in its `BOOTSTRAP` table
 * (language-language.js), so a fresh executor of the local universe finds every system language
 * with no store to fill.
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
    const store = {};
    for (const { role, meta } of LOCAL_LANGUAGES) {
        if (role === "languageLanguage") continue;
        const address = addresses[role];
        store[`bundle-${address}`] = bundles[role];
        store[`meta-${address}`] = JSON.stringify({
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
        });
    }
    if (!bundles.languageLanguage.includes(BOOTSTRAP_TABLE)) {
        throw new Error(`language-language.js has no ${BOOTSTRAP_TABLE}`);
    }
    bundles.languageLanguage = bundles.languageLanguage.replace(
        BOOTSTRAP_TABLE,
        () => `/*bootstrap*/${JSON.stringify(store)}`,
    );
    addresses.languageLanguage = legacyAddress(bundles.languageLanguage);
    return { addresses, bundles };
}

/** The language fields of the `local` universe's seed, in `{ field: value }` form. */
export function localLanguageFields(dir = LOCAL_DIR) {
    const { addresses, bundles } = readLocalLanguages(dir);
    return {
        // The server link language first: it syncs through the local link server, so two executors that
        // also share the neighbourhood and language stores (`storagePath`, see README) share a space. The
        // plain-JS one keeps its links in one executor.
        knownLinkLanguages: [addresses.serverLinkLanguage, addresses.linkLanguage],
        directMessageLanguage: "",
        agentLanguage: addresses.agentLanguage,
        perspectiveLanguage: addresses.perspectiveLanguage,
        neighbourhoodLanguage: addresses.neighbourhoodLanguage,
        fileStorageLanguage: addresses.fileStorageLanguage,
        languageLanguageBundle: bundles.languageLanguage,
    };
}

/**
 * The files `server-link-language.js` is built from, relative to the repository root. A change to one of
 * them makes the committed build old: `checkServerLinkBuild` then fails until it is rebuilt.
 */
export const SERVER_LINK_SOURCES = [
    "bootstrap-languages/server-link-language/index.ts",
    "bootstrap-languages/server-link-language/esbuild.ts",
    "bootstrap-languages/server-link-language/package.json",
    "bootstrap-languages/server-link-language/src",
    // `esbuild.ts` builds through it: it writes the universe header and replaces the `@ad4m-universe:` tokens.
    // `universes.json` is not listed: the seed check compares the link server the build names with the seed's.
    "bootstrap-languages/universe-build.ts",
    "ad4m-ldk/js/package.json",
    "ad4m-ldk/js/src",
];

/** The record of what the committed `server-link-language.js` was built from. */
export const SERVER_LINK_RECORD = join(LOCAL_DIR, "server-link-language.sources.json");

/** SHA-256 over every file of `SERVER_LINK_SOURCES` (folders walked), each as its path and its bytes, in path order. */
export function serverLinkSourceHash(root) {
    const files = [];
    const walk = (path) => {
        if (statSync(path).isDirectory()) for (const name of readdirSync(path)) walk(join(path, name));
        else files.push(relative(root, path).split("\\").join("/"));
    };
    for (const source of SERVER_LINK_SOURCES) walk(join(root, source));
    const hash = createHash("sha256");
    for (const file of files.sort()) hash.update(`${file}\0`).update(readFileSync(join(root, file))).update("\0");
    return hash.digest("hex");
}

/** `{ sources, bundle }`: the hashes of the sources and of the committed build, as they are now. */
export function serverLinkBuild(root, dir = LOCAL_DIR) {
    const bundle = readFileSync(join(dir, "server-link-language.js"));
    return { sources: serverLinkSourceHash(root), bundle: createHash("sha256").update(bundle).digest("hex") };
}

/**
 * Throws unless the committed `server-link-language.js` is the one recorded in `SERVER_LINK_RECORD` and
 * was built from the sources as they are now. The rebuild steps are in this folder's README.
 */
export function checkServerLinkBuild(root, dir = LOCAL_DIR, record = SERVER_LINK_RECORD) {
    const recorded = JSON.parse(readFileSync(record, "utf8"));
    const now = serverLinkBuild(root, dir);
    const rebuild = "rebuild it (bootstrap-languages/local/README.md, \"Link languages of the seed\")";
    if (recorded.bundle !== now.bundle) throw new Error(`bootstrap-languages/local/server-link-language.js is not the recorded build: ${rebuild}`);
    if (recorded.sources !== now.sources) throw new Error(`the server link language's sources changed since bootstrap-languages/local/server-link-language.js was built: ${rebuild}`);
}

// `node bootstrap-languages/local/languages.mjs record-server-link` writes the record after a rebuild.
if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href && process.argv[2] === "record-server-link") {
    writeFileSync(SERVER_LINK_RECORD, `${JSON.stringify(serverLinkBuild(join(LOCAL_DIR, "..", "..")), null, 2)}\n`);
    console.log(`wrote ${SERVER_LINK_RECORD}`);
}
