# Language addresses

A **language address** is the content hash of a language's `bundle.js`: a CIDv1 (raw codec `0x55`) over the SHA-256 of the bundle text, base32-lower multibase — addresses start with `bafk`. Languages published under `ad4m-legacy-hash-v0` (`Qm` + base58btc multibase of a CIDv1 with codec `0x00` → `Qmz…`) keep those addresses; verification accepts both formats, while every new address uses the CIDv1 form. The executor keys every runtime, settings file and storage directory by this address — on disk the address is the bundle's directory name. Five **aliases** (`did`, `lang`, `neighbourhood`, `perspective`, `file-storage`) stand for the addresses of the system languages.

**Why:** A hash address makes a changed bundle visible: its hash no longer matches the address. No registry decides which code an address means.

**Parent:** [Expressions and addresses](README.md)

<details><summary>How it works</summary>

| Form | Example | Resolves to |
|---|---|---|
| `<hash>://<addr>` | `bafkrei…://abc` | the language with that hash |
| alias `did` | `did:key:z6Mk…` | the agent language; the whole DID is the expression address |
| alias `lang` | `lang://<hash>` | the language language |
| alias `neighbourhood` | `neighbourhood://<addr>` | the neighbourhood language |
| alias `perspective` | `perspective://<addr>` | the perspective language |
| alias `file-storage` | `file-storage://<addr>` | the file storage language (`fileStorageLanguage` of the seed) |
| `literal:` | `literal:string:hello` | no language: see [Literal expressions](literals.md) |

1. `load_core_system_languages` registers the five aliases after it loads the system languages.
2. Controller entry points (`execute_on_language`, `get_expression`, `unload_language`, `language_by_ref`, …) resolve an alias to the hash first.
3. `expression_create` maps a hash back to its alias, so it returns `neighbourhood://…` rather than `<hash>://…`.
4. A `did:` URL has no `://`. Both URL parsers, `parse_expr_url` and `ExpressionRef::try_from`, treat it as a special case.
5. `verify_content_address` picks the hash by the address's prefix (`Qmz` legacy, `bafk` CIDv1); install paths refuse a bundle whose content hashes to a different address.
6. The language language reads both prefixes: its `get` and `getSource` refuse an address that starts with neither `Qm` nor `bafk`. Nodes run the copy compiled into the seed (`languageLanguageBundle` in `seeds/<network>.json`, one per universe), so a source change takes effect only after the bundle is rebuilt and put back into the seeds. A seed whose language language reads only `Qm` publishes `bafk` languages that it cannot read back.
7. The seed's own system languages keep their `Qmz` addresses until the Bootstrap seed workflow publishes them again. A publish with a CIDv1 executor gives them `bafk` addresses, and nodes on the earlier seed keep reading the old ones.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/content_hash.rs](../../../rust-executor/src/content_hash.rs): `content_hash` (CIDv1), `legacy_content_hash` (`ad4m-legacy-hash-v0`), `verify_content_address`.
- [rust-executor/src/languages/mod.rs](../../../rust-executor/src/languages/mod.rs): `language_aliases`, `load_core_system_languages` (registers the aliases), `load_language` (dir name is the address), `save_language_bundle`, `parse_expr_url`.
- [bootstrap-languages/language-language/index.ts](../../../bootstrap-languages/language-language/index.ts): the prefix gate in `get` / `getSource`; `rust-executor/src/languages/seed_language_language_tests.rs` runs the embedded copy.
- [rust-executor/src/js_core/utils_extension.rs](../../../rust-executor/src/js_core/utils_extension.rs): op `hash`, the same function for language code (`hash` in `ad4m:host`).
- [rust-executor/src/types/core.rs](../../../rust-executor/src/types/core.rs): `ExpressionRef::try_from` (regexes for `<lang>://…`, `did:…`, `literal:`).
- [rust-executor/src/utils.rs](../../../rust-executor/src/utils.rs): `languages_directory`, `language_storage_directory`.

</details>
