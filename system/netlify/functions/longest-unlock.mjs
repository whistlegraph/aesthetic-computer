// Longest Unlock, 2026.12.03
// Token-gated download for "The Longest Whistlegraph Ever (so far)" media
// archive. The tokens promised it at long.whistlegraph.com/unlock; that domain
// was lost, so the gate lives at whistlegraph.org/longest/unlock now.
//
// A holder signs a dated message in their wallet. We recover the signer,
// ask the chain who owns tokens 0–4, and hand a holder a link to the private
// archive that expires in an hour. Nothing is stored.

import { GetObjectCommand, S3Client } from "@aws-sdk/client-s3";
import { getSignedUrl } from "@aws-sdk/s3-request-presigner";

const CONTRACT = "0x449dc394c46eb8c15e6af7fefb0b14b95e9c1894";
const TOKENS = [0, 1, 2, 3, 4];
const BUCKET = "private-aesthetic-computer";
const KEY = "whistlegraph/longest/The Longest Whistlegraph Ever (so far) - Media Archive.zip";
const FILENAME = "The Longest Whistlegraph Ever (so far) - Media Archive.zip";
const LINK_SECONDS = 60 * 60;
const SIGNATURE_MAX_AGE_MS = 10 * 60 * 1000;
const RPCS = [
  "https://ethereum-rpc.publicnode.com",
  "https://eth.llamarpc.com",
  "https://cloudflare-eth.com",
];
const ORIGINS = new Set([
  "https://whistlegraph.org",
  "https://www.whistlegraph.org",
  "https://aesthetic.computer",
  "http://localhost:8888",
]);

// The message the page asks the wallet to sign. Keep the two in step.
export function unlockMessage(address, issued) {
  return [
    "Unlock The Longest Whistlegraph Ever (so far) media archive.",
    `Address: ${address.toLowerCase()}`,
    `Issued: ${issued}`,
  ].join("\n");
}

function reply(statusCode, body, origin) {
  const headers = {
    "Content-Type": "application/json",
    "Cache-Control": "private, no-store",
  };
  if (ORIGINS.has(origin)) {
    headers["Access-Control-Allow-Origin"] = origin;
    headers["Access-Control-Allow-Methods"] = "POST, OPTIONS";
    headers["Access-Control-Allow-Headers"] = "Content-Type";
    headers["Vary"] = "Origin";
  }
  return { statusCode, headers, body: body === null ? "" : JSON.stringify(body) };
}

function hexToBytes(hex) {
  const clean = hex.replace(/^0x/, "");
  if (clean.length % 2 || /[^0-9a-f]/i.test(clean)) throw new Error("bad hex");
  const out = new Uint8Array(clean.length / 2);
  for (let i = 0; i < out.length; i++) out[i] = parseInt(clean.slice(i * 2, i * 2 + 2), 16);
  return out;
}

function bytesToHex(bytes) {
  return Array.from(bytes, (b) => b.toString(16).padStart(2, "0")).join("");
}

// personal_sign → the address that signed `message`.
async function recoverSigner(message, signature) {
  const [{ secp256k1 }, { keccak_256 }] = await Promise.all([
    import("@noble/curves/secp256k1.js").catch(() => import("@noble/curves/secp256k1")),
    import("@noble/hashes/sha3.js").catch(() => import("@noble/hashes/sha3")),
  ]);
  const text = new TextEncoder().encode(message);
  const prefix = new TextEncoder().encode(`\x19Ethereum Signed Message:\n${text.length}`);
  const hash = keccak_256(new Uint8Array([...prefix, ...text]));
  const sig = hexToBytes(signature);
  if (sig.length !== 65) throw new Error("bad signature length");
  let v = sig[64];
  if (v >= 27) v -= 27;
  if (v !== 0 && v !== 1) throw new Error("bad recovery id");
  const point = secp256k1.Signature.fromCompact(sig.slice(0, 64))
    .addRecoveryBit(v)
    .recoverPublicKey(hash);
  const pub = point.toRawBytes ? point.toRawBytes(false) : point.toBytes(false);
  return "0x" + bytesToHex(keccak_256(pub.slice(1)).slice(-20));
}

async function rpc(method, params) {
  let lastError;
  for (const url of RPCS) {
    try {
      const response = await fetch(url, {
        method: "POST",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify({ jsonrpc: "2.0", id: 1, method, params }),
        signal: AbortSignal.timeout(8000),
      });
      const json = await response.json();
      if (json.error) throw new Error(json.error.message || "rpc error");
      return json.result;
    } catch (error) {
      lastError = error;
    }
  }
  throw lastError || new Error("no rpc reachable");
}

// ERC-721 ownerOf(uint256) for each token; returns the ids `address` holds.
async function heldTokens(address) {
  const owners = await Promise.all(TOKENS.map(async (id) => {
    const data = "0x6352211e" + id.toString(16).padStart(64, "0");
    const result = await rpc("eth_call", [{ to: CONTRACT, data }, "latest"]);
    return "0x" + String(result).slice(-40).toLowerCase();
  }));
  return TOKENS.filter((_, i) => owners[i] === address.toLowerCase());
}

let s3;
function storage() {
  if (s3) return s3;
  const accessKeyId = process.env.ART_KEY || process.env.SPACES_KEY || process.env.DO_SPACES_KEY;
  const secretAccessKey = process.env.ART_SECRET || process.env.SPACES_SECRET || process.env.DO_SPACES_SECRET;
  if (!accessKeyId || !secretAccessKey) throw new Error("storage credentials unavailable");
  s3 = new S3Client({
    endpoint: "https://sfo3.digitaloceanspaces.com",
    region: "us-east-1",
    credentials: { accessKeyId, secretAccessKey },
    requestChecksumCalculation: "WHEN_REQUIRED",
    responseChecksumValidation: "WHEN_REQUIRED",
  });
  return s3;
}

export async function handler(event) {
  const origin = event.headers?.origin || event.headers?.Origin || "";
  if (event.httpMethod === "OPTIONS") return reply(204, null, origin);
  if (event.httpMethod !== "POST") return reply(405, { error: "POST only" }, origin);
  if (typeof event.body !== "string" || event.body.length > 2048) {
    return reply(400, { error: "Bad request" }, origin);
  }

  let message, signature;
  try {
    ({ message, signature } = JSON.parse(event.body));
  } catch {
    return reply(400, { error: "Bad request" }, origin);
  }
  if (typeof message !== "string" || typeof signature !== "string") {
    return reply(400, { error: "Bad request" }, origin);
  }

  // The message must be exactly the one we ask for, and fresh.
  const address = message.match(/^Address: (0x[0-9a-f]{40})$/m)?.[1];
  const issued = message.match(/^Issued: (.+)$/m)?.[1];
  if (!address || !issued || message !== unlockMessage(address, issued)) {
    return reply(400, { error: "Unexpected message" }, origin);
  }
  const age = Date.now() - Date.parse(issued);
  if (!(age >= -60_000 && age <= SIGNATURE_MAX_AGE_MS)) {
    return reply(400, { error: "Signature expired. Sign again." }, origin);
  }

  let signer;
  try {
    signer = await recoverSigner(message, signature);
  } catch {
    return reply(400, { error: "Could not read the signature" }, origin);
  }
  if (signer !== address) return reply(401, { error: "Signature does not match the address" }, origin);

  let tokens;
  try {
    tokens = await heldTokens(address);
  } catch {
    return reply(503, { error: "Could not reach Ethereum. Try again in a minute." }, origin);
  }
  if (tokens.length === 0) {
    return reply(403, { error: "This wallet holds none of the five tokens.", address }, origin);
  }

  try {
    const url = await getSignedUrl(storage(), new GetObjectCommand({
      Bucket: BUCKET,
      Key: KEY,
      ResponseContentDisposition: `attachment; filename="${FILENAME}"`,
    }), { expiresIn: LINK_SECONDS });
    return reply(200, { address, tokens, url, expiresIn: LINK_SECONDS, filename: FILENAME }, origin);
  } catch {
    return reply(503, { error: "The archive is unavailable right now." }, origin);
  }
}
