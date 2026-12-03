// Fold the anonymous twin of a word drawn at the prompt into its maker's copy.
// Before the maker's auth rode along to /api/aesel-sketch, a fresh word was
// stored anonymously and then again under the maker's handle, seconds apart.
// For each word whose cached $code is anonymous and has a handled copy of the
// same source made within a minute of it: point the word at the handled copy,
// give that copy the word, and delete the anonymous row.
// Kept, minted, parented or parent rows are left alone. Under KIDLISP_DATOMIC
// the sidecar removes the anonymous piece (POST /kidlisp/orphans/erase, which
// refuses anything owned or depended on) before its Mongo projection goes.
// A second run also removes twins an earlier run only repointed.
// Run on lith (dry run unless --apply):
//   ssh lith 'cd /opt/ac/system && node --env-file=.env --input-type=module - [--apply]' < dedupe-sketch-twins.mjs
import { MongoClient } from "mongodb";

const apply = process.argv.includes("--apply");
const WINDOW_MS = 60_000;
const client = new MongoClient(process.env.MONGODB_CONNECTION_STRING);
await client.connect();
const db = client.db(process.env.MONGODB_NAME);
const kidlisp = db.collection("kidlisp"), sketches = db.collection("sketches");

const datomic = process.env.KIDLISP_DATOMIC === "on";
console.log(`store: ${datomic ? "datomic" : "mongo"}`);
const { sidecar } = datomic ? await import(`${process.cwd()}/backend/kidlisp-sidecar.mjs`) : {};
const near = (a, b) => Math.abs(new Date(a.when) - new Date(b.when));
const rows = [];
for await (const sketch of sketches.find({ code: { $type: "string" } })) {
  const cached = await kidlisp.findOne({ code: sketch.code });
  if (!cached) continue;
  // Datomic-mirrored rows carry no contentHash, so match the source itself.
  const window = { $gte: new Date(+new Date(cached.when) - WINDOW_MS), $lte: new Date(+new Date(cached.when) + WINDOW_MS) };
  let anon, twin;
  if (!cached.user) {
    anon = cached;
    twin = (await kidlisp.find({ source: anon.source, user: { $type: "string" }, code: { $ne: anon.code }, when: window }).toArray())
      .sort((a, b) => near(a, anon) - near(b, anon))[0];
  } else {
    // Already repointed: the leftover anonymous twin, if one is still here.
    twin = cached;
    anon = (await kidlisp.find({ source: twin.source, user: { $in: [null, undefined] }, when: window }).toArray())
      .sort((a, b) => near(a, twin) - near(b, twin))[0];
  }
  if (!anon || !twin) continue;
  const children = await kidlisp.countDocuments({ parent: anon.code });
  const blocked = anon.kept || anon.tezos || anon.parent || children ? "kept/minted/parented" : null;
  const r = { word: sketch.word, anon: anon.code, owned: twin.code, user: twin.user, blocked };
  rows.push(r);
  if (!apply || blocked) continue;
  await kidlisp.updateOne({ code: twin.code }, { $set: { sketch: sketch.word } });
  await sketches.updateOne({ word: sketch.word, code: anon.code }, { $set: { code: twin.code } });
  await kidlisp.updateOne({ code: anon.code }, { $unset: { sketch: "" } });
  if (datomic) {
    const { erased = [], skipped = {} } = await sidecar.eraseOrphans([anon.code]);
    if (!erased.includes(anon.code) && skipped[anon.code] !== "not found") {
      r.blocked = `sidecar kept it: ${skipped[anon.code]}`;
      continue;
    }
  }
  await kidlisp.deleteOne({ code: anon.code, user: { $in: [null, undefined] } });
}

for (const r of rows) console.log(`${r.blocked ? "skip" : apply ? "fold" : "would fold"} ${r.word}: $${r.anon} → $${r.owned}${r.blocked ? ` (${r.blocked})` : ""}`);
console.log(`${rows.filter((r) => !r.blocked).length} ${apply ? "folded" : "to fold"}, ${rows.filter((r) => r.blocked).length} skipped`);
await client.close();
