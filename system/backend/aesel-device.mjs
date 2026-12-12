// Aesel device keys and passkeys.
//
// A bearer token says who is signed in. It does not say which machine is
// asking, and a copied token works anywhere. Releasing Aesel reaches every
// install, so that power needs a second thing an attacker with the token does
// not have: a signing key that was made on one machine and never leaves it.
//
//   device key  Ed25519, made by Aesel on the machine (aesel/src/device-key.mjs).
//               Every release request travels in an envelope it signs.
//   passkey     WebAuthn (a phone, Touch ID, Windows Hello, a YubiKey). It
//               approves a new device key at aesthetic.computer/aesel/key.html.
//
// A device is enrolled by a passkey, by a device that is already enrolled, or
// from lith itself (lith/aesel-device.mjs, the root every deploy already rests
// on). This file is the arithmetic only: no database, no HTTP.
import { createHash, createPublicKey, randomBytes, timingSafeEqual, verify } from "node:crypto";

export const RP_ID = "aesthetic.computer";
export const ORIGINS = ["https://aesthetic.computer"];
export const SKEW_MS = 120_000;
export const PENDING_MS = 10 * 60_000;

const b64u = (bytes) => Buffer.from(bytes).toString("base64url");
const from64u = (text) => Buffer.from(String(text), "base64url");
const sha256 = (bytes) => createHash("sha256").update(bytes).digest();
const isB64u = (text, min, max) => typeof text === "string" && text.length >= min && text.length <= max && /^[A-Za-z0-9_-]+$/.test(text);

export function refuse(status, message) {
  return Object.assign(new Error(message), { status });
}

export const randomCode = (bytes = 16) => b64u(randomBytes(bytes));
export const hashTicket = (ticket) => sha256(Buffer.from(String(ticket))).toString("hex");

// ── device keys ─────────────────────────────────────────────────────────────

// The raw 32-byte Ed25519 public key, base64url. Its hash is the device's id.
export function deviceId(publicKey) {
  if (!isB64u(publicKey, 43, 43)) throw refuse(400, "Expected an Ed25519 public key.");
  const raw = from64u(publicKey);
  if (raw.length !== 32) throw refuse(400, "Expected an Ed25519 public key.");
  return sha256(raw).toString("hex");
}

const ED25519_SPKI = Buffer.from("302a300506032b6570032100", "hex");
const deviceKey = (publicKey) => createPublicKey({ key: Buffer.concat([ED25519_SPKI, from64u(publicKey)]), format: "der", type: "spki" });

// What a device signs. The purpose pins the envelope to one endpoint, so a
// signature made for one call cannot be replayed at another.
export function signedText({ purpose, time, nonce, payload }) {
  return `aesel-device-v1\n${purpose}\n${time}\n${nonce}\n${sha256(Buffer.from(payload)).toString("hex")}`;
}

// The shape every signed request has: { payload: "<json>", device: { id, time, nonce, signature } }.
export function readEnvelope(body) {
  const device = body?.device;
  if (typeof body?.payload !== "string" || body.payload.length > 6 * 1024 * 1024 || !device || typeof device !== "object") throw refuse(401, "This request needs an enrolled device. Run: aesel device");
  if (!/^[a-f0-9]{64}$/.test(device.id || "") || !Number.isSafeInteger(device.time) || !isB64u(device.nonce, 16, 64) || !isB64u(device.signature, 86, 86)) throw refuse(401, "Malformed device signature.");
  return { payload: body.payload, device };
}

// `record` is the stored device. `seen(key)` must store the nonce and answer
// false when it was already there (a unique insert does both at once).
export async function verifyEnvelope({ body, purpose, sub, record, seen, now = Date.now() }) {
  const { payload, device } = readEnvelope(body);
  if (!record || record._id !== device.id || record.owner !== sub || record.state !== "enrolled") throw refuse(403, "This device is not enrolled for releases. Run: aesel device");
  if (Math.abs(now - device.time) > SKEW_MS) throw refuse(401, "Device signature is out of date. Check this machine's clock.");
  const text = Buffer.from(signedText({ purpose, time: device.time, nonce: device.nonce, payload }));
  let good = false;
  try { good = verify(null, text, deviceKey(record.publicKey), from64u(device.signature)); } catch {}
  if (!good) throw refuse(403, "Device signature does not verify.");
  if (!(await seen(`${device.id}:${device.nonce}`))) throw refuse(409, "This signed request was already used.");
  let parsed;
  try { parsed = JSON.parse(payload); } catch { throw refuse(400, "Invalid JSON payload."); }
  if (!parsed || typeof parsed !== "object" || Array.isArray(parsed)) throw refuse(400, "Invalid payload.");
  return parsed;
}

// ── passkeys (WebAuthn) ─────────────────────────────────────────────────────

const ALGORITHMS = new Set([-7, -8, -257]); // ES256, EdDSA, RS256

function clientData(encoded, type, challenge) {
  let data;
  try { data = JSON.parse(from64u(encoded).toString("utf8")); } catch { throw refuse(400, "Unreadable passkey response."); }
  if (data.type !== type) throw refuse(400, "Wrong passkey ceremony.");
  const got = Buffer.from(String(data.challenge || "")), want = Buffer.from(challenge);
  if (got.length !== want.length || !timingSafeEqual(got, want)) throw refuse(403, "Passkey answered a different challenge.");
  if (!ORIGINS.includes(data.origin) || data.crossOrigin === true) throw refuse(403, "Passkey was used on another site.");
}

// Present and verified: a touch alone is not enough, the key must have checked
// its owner (biometric or PIN). YubiKeys do this with their FIDO2 PIN.
function authenticatorData(encoded) {
  const data = from64u(encoded);
  if (data.length < 37 || !data.subarray(0, 32).equals(sha256(Buffer.from(RP_ID)))) throw refuse(403, "Passkey belongs to another site.");
  const flags = data[32];
  if (!(flags & 0x01) || !(flags & 0x04)) throw refuse(403, "Passkey did not verify its owner.");
  return { data, flags, counter: data.readUInt32BE(33) };
}

// Registration. The browser hands over the key already parsed
// (getPublicKey / getPublicKeyAlgorithm), so no CBOR is read here; the
// credential id inside the authenticator data must still match.
export function readRegistration({ credential, challenge }) {
  const { id, clientDataJSON, authenticatorData: authData, publicKey, algorithm } = credential || {};
  if (!isB64u(id, 16, 1400) || !isB64u(clientDataJSON, 20, 4000) || !isB64u(authData, 50, 4000) || !isB64u(publicKey, 40, 1200) || !ALGORITHMS.has(algorithm)) throw refuse(400, "Incomplete passkey registration.");
  clientData(clientDataJSON, "webauthn.create", challenge);
  const { data, flags } = authenticatorData(authData);
  if (!(flags & 0x40) || data.length < 55) throw refuse(400, "Passkey registration carries no credential.");
  const length = data.readUInt16BE(53);
  if (!data.subarray(55, 55 + length).equals(from64u(id))) throw refuse(400, "Passkey credential id does not match.");
  try { createPublicKey({ key: from64u(publicKey), format: "der", type: "spki" }); } catch { throw refuse(400, "Unreadable passkey public key."); }
  return { _id: id, publicKey, algorithm, counter: data.readUInt32BE(33) };
}

// Assertion. Returns the new signature counter.
export function verifyAssertion({ assertion, challenge, passkey }) {
  const { id, clientDataJSON, authenticatorData: authData, signature } = assertion || {};
  if (!passkey || id !== passkey._id || !isB64u(clientDataJSON, 20, 4000) || !isB64u(authData, 49, 4000) || !isB64u(signature, 40, 1400)) throw refuse(403, "Unknown passkey.");
  clientData(clientDataJSON, "webauthn.get", challenge);
  const { data, counter } = authenticatorData(authData);
  const signed = Buffer.concat([data, sha256(from64u(clientDataJSON))]);
  let good = false;
  try {
    const key = createPublicKey({ key: from64u(passkey.publicKey), format: "der", type: "spki" });
    good = verify(passkey.algorithm === -8 ? null : "sha256", signed, key, from64u(signature));
  } catch {}
  if (!good) throw refuse(403, "Passkey signature does not verify.");
  // A counter that goes backwards means a cloned authenticator. Synced passkeys report 0 always.
  if ((counter || passkey.counter) && counter <= (passkey.counter || 0)) throw refuse(403, "Passkey counter went backwards.");
  return counter;
}
