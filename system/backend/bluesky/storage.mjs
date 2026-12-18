import {
  createCipheriv, createDecipheriv, createHash, createHmac, randomBytes, timingSafeEqual,
} from "node:crypto";

export const random = () => randomBytes(32).toString("base64url");
export const sha = value => createHash("sha256").update(value).digest("base64url");
export function equal(a, b) {
  if (typeof a !== "string" || typeof b !== "string" || !a || !b) return false;
  const left = Buffer.from(a), right = Buffer.from(b);
  return left.length === right.length && timingSafeEqual(left, right);
}

// Distinct from the signup Form secret and the AC-managed publishing PDS.
function derive(root, purpose) {
  if (!root) throw Error("Missing login secret");
  return createHmac("sha256", root).update("ac:bluesky:v1:" + purpose).digest();
}
export const clientSecret = root => derive(root, "auth0").toString("base64url");
export const actionSecret = root => derive(root, "action").toString("base64url");
export const FLOW_MS = 10 * 60_000;
export const PROOF_MS = 5 * 60_000;

// Mongo TTL is cleanup only. Check expiration on the read and consume the
// precise version we inspected, once, even across concurrent Lith processes.
export async function storage(db, root, now = Date.now) {
  const temporary = db.collection("bluesky-login-state");
  const links = db.collection("bluesky-logins");
  await Promise.all([
    temporary.createIndex({ expiresAt: 1 }, { expireAfterSeconds: 0 }),
    links.createIndex({ did: 1 }, { unique: true }),
    links.createIndex({ sub: 1 }, { unique: true }),
  ]);
  const key = derive(root, "encryption");
  const id = (type, token) => sha(type + ":" + token);
  async function save(type, token, payload, until, sub) {
    const _id = id(type, token);
    const iv = randomBytes(12);
    const cipher = createCipheriv("aes-256-gcm", key, iv);
    cipher.setAAD(Buffer.from(_id + ":" + until));
    const data = Buffer.concat([cipher.update(JSON.stringify(payload)), cipher.final(), cipher.getAuthTag()]);
    await temporary.insertOne({ _id, iv: iv.toString("hex"), data: data.toString("base64"),
      ...(sub && { sub }), expiresAt: new Date(until) });
  }
  async function read(type, token, consume = false) {
    if (!/^[A-Za-z0-9_-]{43}$/.test(token || "")) return null;
    const query = { _id: id(type, token), expiresAt: { $gt: new Date(now()) } };
    const row = consume
      ? await temporary.findOneAndDelete(query, { includeResultMetadata: false })
      : await temporary.findOne(query);
    if (!row) return null;
    const data = Buffer.from(row.data, "base64");
    const cipher = createDecipheriv("aes-256-gcm", key, Buffer.from(row.iv, "hex"), { authTagLength: 16 });
    cipher.setAAD(Buffer.from(row._id + ":" + row.expiresAt.getTime()));
    cipher.setAuthTag(data.subarray(-16));
    return JSON.parse(Buffer.concat([cipher.update(data.subarray(0, -16)), cipher.final()]).toString());
  }
  return {
    save, read, links,
    async locked(sub) {
      return Boolean(await db.collection("account-deletions").findOne({ _id: sub }, { projection: { _id: 1 } }));
    },
  };
}
