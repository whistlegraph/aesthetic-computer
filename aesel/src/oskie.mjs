// oskie.mjs — Aesel's side of `.oskie`, Aesthetic Computer's portable game format.
//
// A `.oskie` is a bundle: JSON with a manifest and the game's files, checked by
// system/public/oskie/format.mjs and served as application/vnd.aesthetic.oskie+json.
// JavaScript written inside JSON strings is where an agent's edits go wrong, so
// the session's piece is the game's one module as a plain file,
// `<slug>.oskie.mjs`, and Aesel packs it into a bundle whenever it leaves this
// computer:
//
// - every save is pushed, packed, onto the session's code channel, and the
//   player at aesthetic.computer/oskie/?live=<channel> plays each one;
// - `/publish` sends it to the oskie service through the connector
//   (system/netlify/functions/ac-connector.mjs), which takes the same AC
//   sign-in Aesel already holds, then publishes that revision.
//
// A save is only a preview. The service keeps 200 revisions per account, so a
// revision is made by `/publish` alone and never by auto-publish.
import { readFileSync, writeFileSync, mkdirSync } from "node:fs";
import { basename, join, resolve } from "node:path";
import { SITE, USER_AGENT } from "./ac-session.mjs";
import { dataDir } from "./paths.mjs";
import { validatePieceSource } from "./revisions.mjs";
import { EXTENSION, MAX_BYTES, looksLikeOskie, oskieSlug, packOskie } from "./oskie-bundle.mjs";

export * from "./oskie-bundle.mjs";
const CONNECTOR = "/mcp/aesthetic.computer";

// Which hosted game each of this computer's oskie pieces publishes to, so a
// second /publish adds a revision to the same game instead of starting another.
const ledgerFile = () => join(dataDir(), "oskie-games.json");
export function gameLedger(file = ledgerFile()) {
  let games = {};
  try { games = JSON.parse(readFileSync(file, "utf8")) || {}; } catch {}
  return {
    get: (key) => (typeof games[key] === "string" ? games[key] : null),
    set(key, id) {
      games[key] = id;
      try {
        mkdirSync(join(file, ".."), { recursive: true });
        writeFileSync(file, `${JSON.stringify(games, null, 2)}\n`, { mode: 0o600 });
      } catch {}
    },
  };
}

// One call to a connector tool, answered with its parsed value.
export async function connectorCall({ fetch = globalThis.fetch, site = SITE, token }, name, args = {}) {
  const response = await fetch(`${site}${CONNECTOR}`, {
    method: "POST",
    headers: {
      Authorization: `Bearer ${token}`,
      "Content-Type": "application/json",
      Accept: "application/json",
      "User-Agent": USER_AGENT,
    },
    body: JSON.stringify({ jsonrpc: "2.0", id: 1, method: "tools/call", params: { name, arguments: args } }),
  });
  const body = await response.json().catch(() => ({}));
  if (!response.ok) throw new Error(body.error || `the oskie service answered HTTP ${response.status}`);
  if (body.error) throw new Error(body.error.message || "the oskie service refused the call");
  const text = body.result?.content?.find((part) => part.type === "text")?.text || "";
  if (body.result?.isError) throw new Error(text || "the oskie service refused the call");
  try { return JSON.parse(text); } catch { return text; }
}

// Save the game as a revision of its hosted project, then publish that
// revision. Returns the same shape publishPiece does, for the same callers.
export async function publishOskie({
  file,
  slug: explicit = "",
  session,
  fetch = globalThis.fetch,
  cwd = process.cwd(),
  site = SITE,
  onStep = () => {},
  source: snapshot,
  ledger = gameLedger(),
}) {
  const handle = session.handle;
  if (!handle) {
    throw new Error(
      session.signedIn
        ? "this account has no @handle yet — claim one at aesthetic.computer/handle"
        : "not signed in — run /login first",
    );
  }
  const path = resolve(cwd, file);
  const source = snapshot ?? readFileSync(path, "utf8");
  if (!looksLikeOskie(source)) throw new Error("this file does not export an oskie game (boot, sim or paint)");
  await validatePieceSource(source, path);
  const slug = oskieSlug(explicit || basename(path, EXTENSION));
  const bundle = packOskie(source, { slug });
  const bytes = Buffer.byteLength(JSON.stringify(bundle));
  if (bytes > MAX_BYTES) throw new Error(`the game is ${bytes} bytes packed; hosted .oskie games fit in 2 MB`);
  const token = await session.token();
  const call = (name, args) => connectorCall({ fetch, site, token }, name, args);
  const key = `${handle}/${slug}`;

  // Save onto the game this piece published before, if it is still there.
  // Unchanged bytes keep the current revision rather than spend another.
  const save = async (id) => {
    const current = await call("read_game", { id });
    if (current?.bundle?.manifest?.slug !== slug) return null;
    if (JSON.stringify(current.bundle.files) === JSON.stringify(bundle.files) && current.bundle.manifest.title === bundle.manifest.title) {
      return { id, revision: current.revision };
    }
    return call("update_game", { id, expected_revision: current.revision, bundle });
  };

  onStep("saving a revision");
  let saved = null;
  const known = ledger.get(key);
  if (known) saved = await save(known).catch((error) => (/not found/i.test(error.message) ? null : Promise.reject(error)));
  if (!saved) {
    // Published from another computer: the same title, then the same slug.
    const games = await call("list_games", {});
    for (const game of Array.isArray(games) ? games : []) {
      if (game.id === known || game.title !== bundle.manifest.title) continue;
      saved = await save(game.id);
      if (saved) break;
    }
  }
  if (!saved) {
    const created = await call("create_game", { slug, title: bundle.manifest.title, bundle });
    saved = { id: created.id, revision: created.revision };
  }
  ledger.set(key, saved.id);

  onStep("publishing");
  const published = await call("publish_game", { id: saved.id, expected_revision: saved.revision });
  return {
    path,
    slug,
    handle,
    route: published.url,
    download: published.download,
    id: saved.id,
    revision: published.revision,
    verified: Boolean(published.url),
    registration: null,
    bytes,
  };
}

