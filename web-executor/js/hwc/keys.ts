// Per-language Holochain agent keys for the web executor.
//
// Native derives a distinct Ed25519 agent key per language+nick
// (`language_agent_key:<lang>` in Ad4mDb) so two languages' cells do not
// collide on one agent. The web executor keeps no second keystore: the
// language's agent key is DERIVED from a wallet signature over a fixed
// message — Ed25519 signing is deterministic, so the same wallet always
// derives the same keypair, and the private key never has to be stored
// anywhere (it is recomputed on demand inside this module and dropped).
//
//   seed = blake2b-256( sign_<wallet>("ad4m-holochain-agent:<langAddr>:<nick>") )
//   keypair = ed25519 seed expansion (libsodium)
//   agentPubKey = HoloHash(prefix uhCAk, pubkey32)

import sodium from 'libsodium-wrappers'
import { hashFrom32AndType, HoloHashType, type AgentPubKey } from '@holochain/client'
import { blake2b256 } from '../vendor/hwc/core/src/hash/index.ts'

const hexToBytes = (hex: string): Uint8Array => {
    const out = new Uint8Array(hex.length / 2)
    for (let i = 0; i < out.length; i++) {
        out[i] = parseInt(hex.slice(i * 2, i * 2 + 2), 16)
    }
    return out
}

export interface LanguageAgentKey {
    /** 39-byte HoloHash AgentPubKey (provenance for zome calls). */
    agentPubKey: AgentPubKey
    sign(data: Uint8Array): Uint8Array
}

// Signature bytes the derivation message produces are only ever inside
// this process; they do not reach the wire. Cache per (langAddr, nick)
// — derivation costs one wallet signature per first use.
const cache = new Map<string, Promise<LanguageAgentKey>>()

export function languageAgentKey(
    signStringHex: (payload: string) => string,
    languageAddress: string,
    nick: string,
): Promise<LanguageAgentKey> {
    const key = `${languageAddress}\0${nick}`
    let existing = cache.get(key)
    if (!existing) {
        existing = derive(signStringHex, languageAddress, nick)
        cache.set(key, existing)
        // A failed derivation must not poison the cache.
        existing.catch(() => cache.delete(key))
    }
    return existing
}

async function derive(
    signStringHex: (payload: string) => string,
    languageAddress: string,
    nick: string,
): Promise<LanguageAgentKey> {
    await sodium.ready
    const message = `ad4m-holochain-agent:${languageAddress}:${nick}`
    const signatureHex = signStringHex(message)
    const seed = blake2b256(hexToBytes(signatureHex))
    const keypair = sodium.crypto_sign_seed_keypair(seed)
    const agentPubKey = hashFrom32AndType(keypair.publicKey, HoloHashType.Agent) as AgentPubKey
    return {
        agentPubKey,
        sign(data: Uint8Array): Uint8Array {
            return sodium.crypto_sign_detached(data, keypair.privateKey)
        },
    }
}

/** 32-byte core of a HoloHash (what `signByPubKey` receives). */
export const coreOf = (hash: Uint8Array): Uint8Array =>
    hash.length === 39 ? hash.slice(3, 35) : hash
