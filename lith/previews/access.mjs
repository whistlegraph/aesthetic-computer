import { randomBytes, createHash } from "node:crypto";
import { DatabaseSync } from "node:sqlite";
import { displayHost } from "./bar.mjs";

export const inviteSeconds = 24 * 3600;
export const sessionSeconds = 7 * 24 * 3600;
const random = () => randomBytes(32).toString("base64url");
const digest = (kind, value) =>
  createHash("sha256")
    .update(kind + ":" + value)
    .digest("hex");
const valid = (value) => typeof value === "string" && /^[a-zA-Z0-9_-]{43}$/.test(value);

export class Access {
  constructor(file, host, clock = () => Math.floor(Date.now() / 1000)) {
    this.origin = "https://" + displayHost(host);
    this.now = clock;
    this.db = new DatabaseSync(file, { timeout: 3000 });
    this.db.exec(`
      PRAGMA secure_delete=ON;
      CREATE TABLE IF NOT EXISTS passes (
        id TEXT PRIMARY KEY,
        origin TEXT NOT NULL,
        claim TEXT UNIQUE,
        session TEXT UNIQUE,
        expires INTEGER NOT NULL,
        destination TEXT NOT NULL
      ) STRICT;
      CREATE INDEX IF NOT EXISTS purge ON passes(expires);
    `);
    this.purge();
  }
  close() {
    this.db.close();
  }
  purge() {
    this.db.prepare("DELETE FROM passes WHERE expires <= ?").run(this.now());
  }
  issue(destination = "/") {
    // No redirects to other origins, credentials, query strings or control routes.
    if (
      typeof destination !== "string" ||
      !/^\/(?!\/)[a-zA-Z0-9_./~-]*(?:#[a-zA-Z0-9_./~-]+)?$/.test(destination) ||
      destination.length > 512 ||
      destination.split("/").some((x) => x === "." || x === "..") ||
      new URL(destination, this.origin).pathname.startsWith("/_preview")
    )
      throw Error("Invalid preview path");
    const token = random();
    const id = randomBytes(12).toString("hex");
    const expires = this.now() + inviteSeconds;
    this.purge();
    this.db
      .prepare("INSERT INTO passes(id,origin,claim,expires,destination) VALUES(?,?,?,?,?)")
      .run(id, this.origin, digest("claim", token), expires, destination);
    return { id, expires, link: this.origin + "/_preview/open#" + token };
  }
  claim(token) {
    if (!valid(token)) return null;
    const now = this.now();
    const secret = random();
    // Exactly one worker can exchange this invitation, even on simultaneous opens.
    const used = this.db
      .prepare(
        `UPDATE passes SET session=?, claim=NULL, expires=?
       WHERE origin=? AND claim=? AND expires>? RETURNING destination`,
      )
      .get(digest("session", secret), now + sessionSeconds, this.origin, digest("claim", token), now);
    return used ? { secret, destination: used.destination } : null;
  }
  session(secret) {
    if (!valid(secret)) return null;
    return (
      this.db
        .prepare("SELECT destination FROM passes WHERE origin=? AND session=? AND expires>?")
        .get(this.origin, digest("session", secret), this.now())?.destination ?? null
    );
  }
  logout(secret) {
    if (valid(secret))
      this.db
        .prepare("DELETE FROM passes WHERE origin=? AND session=?")
        .run(this.origin, digest("session", secret));
  }
  revoke(id) {
    if (typeof id !== "string" || !/^[a-f0-9]{24}$/.test(id)) throw Error("Expected an invitation ID");
    return this.db.prepare("DELETE FROM passes WHERE origin=? AND id=?").run(this.origin, id).changes === 1;
  }
  status() {
    this.purge();
    return this.db
      .prepare(
        `SELECT id,CASE WHEN session IS NULL THEN 'unused' ELSE 'active' END AS status,
      expires,destination FROM passes WHERE origin=? ORDER BY expires`,
      )
      .all(this.origin);
  }
}
