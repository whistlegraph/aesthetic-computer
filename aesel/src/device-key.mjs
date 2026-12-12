// This machine's release key.
//
// Being signed in says who you are; it does not say which machine is asking,
// and a copied ~/.ac-token works anywhere. Releasing Aesel reaches every
// install, so the server also wants a signature from a key that was made here
// and never leaves: Ed25519, kept beside Aesel's other private files.
//
//   aesel device                 make the key if there is none, ask to enroll it,
//                                show the link a passkey approves, wait
//   aesel device approve CODE    from an enrolled machine, approve another
//   aesel device passkey         a one-time link that adds a passkey (or YubiKey)
//   aesel device list            enrolled machines and passkeys
//   aesel device revoke ID       take one away
//   aesel device forget          delete this machine's key
//
// The first machine has nobody to approve it but lith: `ac-deploy device CODE`.
import { createHash, createPrivateKey, generateKeyPairSync, randomBytes, sign } from "node:crypto";
import { chmodSync, mkdirSync, readFileSync, renameSync, rmSync, writeFileSync } from "node:fs";
import { hostname } from "node:os";
import { join } from "node:path";
import { dataDir } from "./paths.mjs";

const API = "https://aesthetic.computer/api/aesel-devices";
const keyFile = (options) => join(dataDir(options), "device-key.json");
const sha256 = (bytes) => createHash("sha256").update(bytes).digest("hex");

export function loadDevice(options = {}) {
  try {
    const saved = JSON.parse(readFileSync(keyFile(options), "utf8"));
    if (typeof saved.publicKey === "string" && typeof saved.privateKey === "string") return saved;
  } catch {}
  return null;
}

export function ensureDevice(options = {}) {
  const saved = loadDevice(options);
  if (saved) return saved;
  const { publicKey, privateKey } = generateKeyPairSync("ed25519");
  const raw = publicKey.export({ format: "der", type: "spki" }).subarray(-32);
  const device = {
    id: sha256(raw),
    publicKey: raw.toString("base64url"),
    privateKey: privateKey.export({ format: "pem", type: "pkcs8" }),
    label: options.label || hostname().replace(/\.local$/, "") || "machine",
    createdAt: new Date().toISOString(),
  };
  const file = keyFile(options), temp = `${file}.${process.pid}`;
  mkdirSync(dataDir(options), { recursive: true, mode: 0o700 });
  writeFileSync(temp, JSON.stringify(device, null, 2) + "\n", { mode: 0o600 });
  try { chmodSync(temp, 0o600); } catch {}
  renameSync(temp, file);
  return device;
}

export function forgetDevice(options = {}) {
  rmSync(keyFile(options), { force: true });
}

// { payload, device } — the only shape the release endpoints accept. The
// purpose names the endpoint, so a signature for one is useless at another.
export function envelope(purpose, payload, { device = loadDevice(), now = Date.now() } = {}) {
  if (!device) throw new Error("This machine has no release key. Run: aesel device");
  const text = JSON.stringify(payload), nonce = randomBytes(16).toString("base64url");
  const signed = `aesel-device-v1\n${purpose}\n${now}\n${nonce}\n${sha256(Buffer.from(text))}`;
  const signature = sign(null, Buffer.from(signed), createPrivateKey(device.privateKey)).toString("base64url");
  return { payload: text, device: { id: device.id, time: now, nonce, signature } };
}

export function deviceClient({ session, fetch = globalThis.fetch, options = {} } = {}) {
  async function call(method, body) {
    const response = await fetch(API, { method, redirect: "error", signal: AbortSignal.timeout(20000),
      headers: { Authorization: "Bearer " + (await session.token()), ...(body ? { "Content-Type": "application/json" } : {}) },
      ...(body ? { body: JSON.stringify(body) } : {}) });
    const result = await response.json().catch(() => ({}));
    if (!response.ok) throw Object.assign(new Error(result.error || "Device service returned " + response.status), { status: response.status });
    return result;
  }
  return {
    // Ask to enroll. Answers { state: "enrolled" } or { state: "pending", code, url }.
    request() {
      const device = ensureDevice(options);
      return call("POST", { action: "request", publicKey: device.publicKey, label: device.label });
    },
    status: () => call("POST", { action: "status", id: (loadDevice(options) || {}).id }),
    approve: (code) => call("POST", { action: "approve-by-device", ...envelope("aesel-devices", { action: "approve", code }, { device: loadDevice(options) }) }),
    passkey: () => call("POST", { action: "ticket", ...envelope("aesel-devices", { action: "ticket" }, { device: loadDevice(options) }) }),
    list: () => call("GET"),
    revoke: (id) => call("POST", { action: "revoke", id }),
  };
}

// The code out of a pasted approval link, or the code itself.
export const codeFrom = (text) => /(?:#approve=)?([A-Za-z0-9_-]{22,64})$/.exec(String(text).trim())?.[1] || "";
