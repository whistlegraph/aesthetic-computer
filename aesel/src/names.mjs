// names.mjs — pronounceable random piece names.
//
// A session's blank piece needs a name before anyone has decided what the
// piece is. These are the same shape as Slab's prompt-rock pet names:
// alternating consonant and vowel syllables, easy to say out loud and short
// enough to keep the QR code small.
import { randomBytes } from "node:crypto";

const CONSONANTS = "bdfgklmnprstvz";
const VOWELS = "aeiou";

// Slab's SigilRenderer.name(forSessionId:) uses FNV-1a and SplitMix64.
export function proxEggName(sessionId) {
  const u64 = value => BigInt.asUintN(64, value);
  let hash = 0xcbf29ce484222325n;
  for (const byte of Buffer.from(sessionId.trim().toLowerCase())) {
    hash = u64((hash ^ BigInt(byte)) * 0x100000001b3n);
  }
  let seed = (hash || 0x9e3779b97f4a7c15n) ^ 0x5e5a11ed000bb1e5n;
  function draw(count) {
    seed = u64(seed + 0x9e3779b97f4a7c15n);
    let z = u64((seed ^ (seed >> 30n)) * 0xbf58476d1ce4e5b9n);
    z = u64((z ^ (z >> 27n)) * 0x94d049bb133111ebn);
    return Number((z ^ (z >> 31n)) % BigInt(count));
  }
  const length = 3 + draw(4);
  let name = "";
  for (let i = 0; i < length; i++) {
    const letters = i % 2 ? VOWELS : CONSONANTS;
    name += letters[draw(letters.length)];
  }
  return name;
}

function pick(alphabet, byte) {
  return alphabet[byte % alphabet.length];
}

// Two or three syllables: movika, tesu, blorenda-free and always typeable.
export function randomSlug({ syllables = 0, bytes = randomBytes(8) } = {}) {
  const count = syllables || 2 + (bytes[0] % 2);
  let name = "";
  for (let index = 0; index < count; index += 1) {
    name += pick(CONSONANTS, bytes[(index * 2 + 1) % bytes.length]);
    name += pick(VOWELS, bytes[(index * 2 + 2) % bytes.length]);
  }
  return name;
}

// The code channel is a shared secret: anyone who knows it can push source to
// whatever is watching. It is never shown as a name, so make it unguessable.
// Eight base64url characters is 48 bits of entropy, and keeps the scan URL
// under the 53 bytes that fit a version-3 QR code — the largest code that
// still fits a terminal corner.
export function randomChannel(bytes = randomBytes(8)) {
  return Buffer.from(bytes).toString("base64url").slice(0, 8);
}
