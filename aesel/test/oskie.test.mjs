// The oskie runtime: a game module packed into a .oskie bundle, played live
// from the session's channel and published through the oskie connector.
import test from "node:test";
import assert from "node:assert/strict";
import { mkdtemp, readFile, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { validateGame } from "../../system/public/oskie/format.mjs";
import { gameLedger, looksLikeOskie, oskieBlank, oskieSlug, oskieTitle, packOskie, publishOskie } from "../src/oskie.mjs";
import { publishPiece } from "../src/publish.mjs";
import { LivePiece } from "../src/live.mjs";
import { runtimeFor, runtimeForFile } from "../src/runtimes.mjs";

const example = new URL("../media/oskie/bell-garden.oskie.mjs", import.meta.url);

test("the blank and the example pack into bundles the player accepts", async () => {
  for (const [source, slug] of [[oskieBlank("movika", "26.12.09"), "movika"], [await readFile(example, "utf8"), "bell-garden"]]) {
    assert.ok(looksLikeOskie(source));
    const game = validateGame(packOskie(source, { slug }));
    assert.equal(game.manifest.runtime, "oskiewar-1");
    assert.equal(game.manifest.entry, "game.mjs");
    assert.equal(game.files["game.mjs"].text, source);
  }
  const shipped = JSON.parse(await readFile(new URL("../../system/public/oskie/examples/bell-garden.oskie", import.meta.url), "utf8"));
  assert.equal(shipped.files["game.mjs"].text, await readFile(example, "utf8"), "the shipped example is packed from the current source");
});

test("names follow the service's rules", () => {
  assert.equal(oskieSlug("murafi"), "murafi");
  assert.equal(oskieSlug("My_Game"), "my-game");
  assert.equal(oskieSlug("9lives"), "lives");
  assert.equal(oskieSlug("x"), "game-x");
  assert.match(oskieSlug("a".repeat(50)), /^[a-z][a-z0-9-]{1,31}$/);
  assert.equal(oskieTitle('export const title = "Bell garden";\n', "bell-garden"), "Bell garden");
  assert.equal(oskieTitle("export function paint(a) {}", "bell-garden"), "bell garden");
  assert.equal(looksLikeOskie("function paint(a) {}"), false, "a module that exports nothing draws nothing");
});

test("an oskie file is found by its whole extension", () => {
  assert.equal(runtimeForFile("ring.oskie.mjs").id, "oskie");
  assert.equal(runtimeForFile("/a/b/ring.OSKIE.MJS").id, "oskie");
  assert.equal(runtimeForFile("ring.mjs").id, "mjs");
  assert.notEqual(runtimeForFile("/a/.oskie.mjs")?.id, "oskie", "an oskie game needs a name");
  assert.equal(runtimeFor("oskiewar").id, "oskie");
  assert.equal(runtimeFor("oskie").routable, false);
});

test("a save is pushed packed, and watched on the oskie player", async () => {
  const root = await mkdtemp(join(tmpdir(), "aesel-oskie-"));
  const calls = [];
  const live = new LivePiece({
    cwd: root, directory: root, slug: "murafi", runtime: "oskie", handle: "jeffrey",
    fetch: async (url, options) => { calls.push({ url, body: JSON.parse(options.body) }); return { ok: true }; },
    token: async () => "tok",
  });
  assert.equal(live.file, join(root, "murafi.oskie.mjs"));
  assert.equal(live.scanUrl, "aesthetic.computer/oskie/?live=jeffrey/murafi");
  live.handle = "";
  assert.match(live.scanUrl, /^aesthetic\.computer\/oskie\/\?live=[\w-]{8}$/, "signed out, the opaque channel");
  live.handle = "jeffrey";
  live.create();
  await live.push();
  assert.equal(calls.length, 1);
  assert.equal(calls[0].url, "https://aesthetic.computer/run");
  assert.equal(calls[0].body.codeChannel, "jeffrey/murafi");
  const game = validateGame(JSON.parse(calls[0].body.source));
  assert.equal(game.manifest.slug, "murafi");
  assert.equal(game.files["game.mjs"].text, live.source());

  await writeFile(live.file, "export function paint(a) { a.wipe(1, 2, \n");
  await assert.rejects(live.push(), /Incomplete or invalid JavaScript/);
  assert.equal(calls.length, 1, "a broken save is not sent");
});

// A stand-in for the connector: the store's rules, kept in memory.
function connector() {
  const games = new Map(), log = [];
  let next = 0;
  const fetch = async (url, options) => {
    assert.equal(url, "https://aesthetic.computer/mcp/aesthetic.computer");
    assert.equal(options.headers.Authorization, "Bearer tok");
    const { params: { name, arguments: a } } = JSON.parse(options.body);
    log.push(name);
    const answer = (value) => ({ ok: true, json: async () => ({ jsonrpc: "2.0", id: 1, result: { content: [{ type: "text", text: JSON.stringify(value) }] } }) });
    const refuse = (text) => ({ ok: true, json: async () => ({ jsonrpc: "2.0", id: 1, result: { isError: true, content: [{ type: "text", text }] } }) });
    const game = games.get(a.id);
    switch (name) {
      case "list_games": return answer([...games.values()].map(({ id, bundle, revision }) => ({ id, title: bundle.manifest.title, revision })));
      case "create_game": {
        const id = `g${++next}`.padEnd(32, "0");
        games.set(id, { id, bundle: validateGame(a.bundle), revision: `r${++next}` });
        return answer({ id, revision: games.get(id).revision });
      }
      case "read_game": return game ? answer({ id: a.id, revision: game.revision, bundle: game.bundle }) : refuse("Game not found.");
      case "update_game":
        if (game.revision !== a.expected_revision) return refuse("Revision changed.");
        Object.assign(game, { bundle: validateGame(a.bundle), revision: `r${++next}` });
        return answer({ id: a.id, revision: game.revision });
      case "publish_game":
        if (game.revision !== a.expected_revision) return refuse("Revision changed.");
        game.published = game.revision;
        return answer({ id: a.id, revision: game.revision, url: `https://aesthetic.computer/oskie/${a.id}`, download: `https://aesthetic.computer/api/oskie/${a.id}/download` });
    }
    throw new Error(`unexpected ${name}`);
  };
  return { fetch, games, log };
}

test("/publish saves a revision onto the same game and publishes it", async () => {
  const root = await mkdtemp(join(tmpdir(), "aesel-oskie-publish-"));
  const file = join(root, "bell-garden.oskie.mjs");
  await writeFile(file, await readFile(example, "utf8"));
  const service = connector();
  const session = { handle: "jeffrey", signedIn: true, token: async () => "tok" };
  const ledger = gameLedger(join(root, "games.json"));

  const first = await publishOskie({ file, session, fetch: service.fetch, ledger });
  assert.deepEqual(service.log, ["list_games", "create_game", "publish_game"]);
  assert.equal(first.route, `https://aesthetic.computer/oskie/${first.id}`);
  assert.equal(first.verified, true);
  assert.equal(ledger.get("jeffrey/bell-garden"), first.id);

  service.log.length = 0;
  const again = await publishOskie({ file, session, fetch: service.fetch, ledger });
  assert.deepEqual(service.log, ["read_game", "publish_game"], "unchanged bytes spend no revision");
  assert.equal(again.revision, first.revision);

  service.log.length = 0;
  await writeFile(file, (await readFile(file, "utf8")).replace("Bell garden", "Bell garden at dusk"));
  const changed = await publishOskie({ file, session, fetch: service.fetch, ledger });
  assert.equal(changed.id, first.id, "a new title is still the same game");
  assert.notEqual(changed.revision, first.revision);
  assert.deepEqual(service.log, ["read_game", "update_game", "publish_game"]);
  assert.equal(service.games.size, 1);

  // Another computer, with no ledger: found by its title, then its slug.
  service.log.length = 0;
  const elsewhere = await publishOskie({ file, session, fetch: service.fetch, ledger: gameLedger(join(root, "other.json")) });
  assert.equal(elsewhere.id, first.id);
  assert.deepEqual(service.log, ["list_games", "read_game", "publish_game"]);
});

test("publishPiece hands an oskie file to the oskie service", async () => {
  const root = await mkdtemp(join(tmpdir(), "aesel-oskie-piece-"));
  const file = join(root, "movika.oskie.mjs");
  await writeFile(file, oskieBlank("movika", "26.12.09"));
  const service = connector();
  const home = process.env.HOME;
  process.env.HOME = root; // The ledger lands in this folder, not the real one.
  let result;
  try { result = await publishPiece({ file, session: { handle: "jeffrey", signedIn: true, token: async () => "tok" }, fetch: service.fetch, cwd: root }); }
  finally { process.env.HOME = home; }
  assert.match(result.route, /^https:\/\/aesthetic\.computer\/oskie\/g1/);
  assert.equal(service.log.at(-1), "publish_game");
  await assert.rejects(
    publishPiece({ file, session: { handle: "", signedIn: false }, fetch: service.fetch, cwd: root }),
    /not signed in/,
  );
});
