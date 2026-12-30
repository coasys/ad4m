// The content addresses of AD4M (`rust-executor/src/content_hash.rs`, vectors in `ad4m-ldk/js/test/hash-vectors.json`):
//   current: `bafk...`, the SHA-256 multihash in a CIDv1 with the raw codec, base32-lower multibase;
//   legacy:  `Qmz...`, `Qm` and the base58btc multibase of a CIDv1 with codec 0 over the same multihash.
// A key that is one of these must be the address of the value stored under it.
const BASE32 = 'abcdefghijklmnopqrstuvwxyz234567';
const BASE58 = '123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz';

async function multihash(value) {
  const digest = new Uint8Array(await crypto.subtle.digest('SHA-256', new TextEncoder().encode(value)));
  return Uint8Array.from([0x12, 0x20, ...digest]);
}

function base32(bytes) {
  let out = '';
  let bits = 0;
  let acc = 0;
  for (const byte of bytes) {
    acc = (acc << 8) | byte;
    bits += 8;
    while (bits >= 5) {
      out += BASE32[(acc >>> (bits - 5)) & 31];
      bits -= 5;
    }
    acc &= (1 << bits) - 1;
  }
  return bits > 0 ? out + BASE32[(acc << (5 - bits)) & 31] : out;
}

function base58(bytes) {
  const digits = [0];
  for (const byte of bytes) {
    let carry = byte;
    for (let i = 0; i < digits.length; i++) {
      carry += digits[i] << 8;
      digits[i] = carry % 58;
      carry = Math.floor(carry / 58);
    }
    while (carry > 0) {
      digits.push(carry % 58);
      carry = Math.floor(carry / 58);
    }
  }
  let zeros = 0;
  while (zeros < bytes.length && bytes[zeros] === 0) zeros++;
  return BASE58[0].repeat(zeros) + digits.reverse().map((d) => BASE58[d]).join('');
}

/** The current address of `value`: `bafkrei...`. */
export async function contentHash(value) {
  return 'b' + base32(Uint8Array.from([0x01, 0x55, ...(await multihash(value))]));
}

/** The legacy address of `value`: `Qmz...`. */
export async function legacyContentHash(value) {
  return 'Qmz' + base58(Uint8Array.from([0x01, 0x00, ...(await multihash(value))]));
}

/** Whether `key` has the shape of a content address (it must then be the address of a value). */
export const isContentAddress = (key) => key.startsWith('bafk') || key.startsWith('Qmz');

/** Whether `address` is the content address of `value`, in the format its prefix selects. */
export async function addresses(address, value) {
  if (address.startsWith('bafk')) return address === (await contentHash(value));
  if (address.startsWith('Qmz')) return address === (await legacyContentHash(value));
  return false;
}
