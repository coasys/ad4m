#!/usr/bin/env node
// generate-seed.mjs — Writes the seed of the `local` network and the bundles it names.
//
// Usage: node generate-seed.mjs <bootstrap-dir> <output-dir>
//
// The output directory receives:
//   docker_seed.json           — seeds/local.json
//   languages/<hash>/bundle.js — the language bundles under their addresses
//
// The seed is the committed seeds/local.json, which scripts/build-network-seeds.mjs writes from
// the same files (languages.mjs); this script fails when it does not name these bundles.

import { readFileSync, mkdirSync, writeFileSync } from "node:fs";
import { join, resolve } from "node:path";
import { readLocalLanguages, localLanguageFields, LOCAL_LANGUAGES } from "./languages.mjs";

const bootstrapDir = resolve(process.argv[2] || ".");
const outputDir = resolve(process.argv[3] || "dist");

const { addresses, bundles } = readLocalLanguages(bootstrapDir);
for (const lang of LOCAL_LANGUAGES) {
    const hash = addresses[lang.role];
    const langDir = join(outputDir, "languages", hash);
    mkdirSync(langDir, { recursive: true });
    writeFileSync(join(langDir, "bundle.js"), bundles[lang.role]);
    console.log(lang.role + ": " + hash);
}

const committed = JSON.parse(readFileSync(join(import.meta.dirname, "../../seeds/local.json"), "utf8"));
for (const [field, value] of Object.entries(localLanguageFields(bootstrapDir))) {
    if (JSON.stringify(committed[field]) !== JSON.stringify(value)) {
        console.error(`seeds/local.json is out of date (${field}): run node scripts/build-network-seeds.mjs local`);
        process.exit(1);
    }
}
writeFileSync(join(outputDir, "docker_seed.json"), JSON.stringify(committed, null, 2));
console.log("Seed written to: " + join(outputDir, "docker_seed.json"));
