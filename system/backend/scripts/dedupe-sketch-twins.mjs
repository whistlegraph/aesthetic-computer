// Fold the anonymous twin of a word drawn at the prompt into its maker's copy.
// Before the maker's auth rode along to /api/aesel-sketch, a fresh word was
// stored anonymously and then again under the maker's handle, seconds apart.
// For each word whose cached $code is anonymous and has a handled copy of the
// same source made within a minute of it: point the word at the handled copy,
// give that copy the word, and delete the anonymous row.
// Kept, minted, parented or parent rows are left alone.
// Run on lith (dry run unless --apply):
//   ssh lith 'cd /opt/ac/system && node --env-file=.env --input-type=module - [--apply]' < dedupe-sketch-twins.mjs
import { MongoClient } from "mongodb";

const apply = process.argv.includes("--apply");
const WINDOW_MS = 60_000;
const client = new MongoClient(process.env.MONGODB_CONNECTION_STRING);
await client.connect();
const db = client.db(process.env.MONGODB_NAME);
const kidlisp = db.collection("kidlisp"), sketches = db.collection("sketches");

const rows = [];
for await (const sketch of sketches.find({ code: { $type: "string" } })) {
  const anon = await kidlisp.findOne({ code: sketch.code });
  if (!anon || anon.user || !anon.hash) continue;
  const when = new Date(anon.when).getTime();
  const twins = await kidlisp
    .find({ contentHash: anon.hash, user: { $exists: true }, code: { $ne: anon.code } })
    .toArray();
  const twin = twins
    .filter((t) => Math.abs(new Date(t.when).getTime() - when) <= WINDOW_MS)
    .sort((a, b) => Math.abs(new Date(a.when) - when) - Math.abs(new Date(b.when) - when))[0];
  if (!twin) continue;
  const children = await kidlisp.countDocuments({ parent: anon.code });
  const blocked = anon.kept || anon.tezos || anon.parent || children ? "kept/minted/parented" : null;
  rows.push({ word: sketch.word, anon: anon.code, owned: twin.code, user: twin.user, blocked });
  if (!apply || blocked) continue;
  await kidlisp.updateOne({ code: twin.code }, { $set: { sketch: sketch.word } });
  await sketches.updateOne({ word: sketch.word, code: anon.code }, { $set: { code: twin.code } });
  await kidlisp.deleteOne({ code: anon.code, user: { $exists: false } });
}

for (const r of rows) console.log(`${r.blocked ? "skip" : apply ? "fold" : "would fold"} ${r.word}: $${r.anon} → $${r.owned}${r.blocked ? ` (${r.blocked})` : ""}`);
console.log(`${rows.filter((r) => !r.blocked).length} ${apply ? "folded" : "to fold"}, ${rows.filter((r) => r.blocked).length} skipped`);
await client.close();
