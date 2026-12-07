// Run on the AC production database host. stdout is one complete snapshot.
import { MongoClient } from "mongodb";

const client = new MongoClient(process.env.MONGODB_CONNECTION_STRING, { serverSelectionTimeoutMS: 10000 });
try {
  await client.connect();
  const db = client.db(process.env.MONGODB_NAME);
  const published = {
    code: { $type: "string", $ne: "" }, nuked: { $ne: true }, private: { $ne: true },
    hidden: { $ne: true }, unlisted: { $ne: true }, deleted: { $ne: true },
    status: { $nin: ["draft", "wip", "deleted", "private"] },
    visibility: { $nin: ["private", "unlisted", "hidden"] },
  };
  const projection = { _id: 0, code: 1, when: 1, user: 1 };
  const sketchCodes = await db.collection("sketches").distinct("code", { skip: { $ne: true }, code: { $type: "string" } });
  const generated = { $or: [{ sketch: { $type: "string" } }, { code: { $in: sketchCodes } }] };
  const [tapes, pieces] = await Promise.all([
    db.collection("tapes").find(published, { projection }).toArray(),
    db.collection("kidlisp").find({ ...published, ...generated }, { projection }).toArray(),
  ]);
  const creators = [...new Set([...tapes, ...pieces].map(row => row.user).filter(Boolean))];
  const handles = await db.collection("@handles").find({ _id: { $in: creators } }, { projection: { handle: 1 } }).toArray();
  const byId = new Map(handles.map(row => [row._id, row.handle]));
  const entries = [];
  for (const [kind, rows] of [["tape", tapes], ["kidlisp", pieces]]) {
    for (const { code, when, user } of rows) {
      if (!/^[a-zA-Z0-9_-]{1,128}$/.test(code) || !when) throw Error("Invalid published code or date");
      const creatorHandle = byId.get(user);
      entries.push({ kind, code, createdAt: new Date(when).toISOString(), ...(creatorHandle ? { creatorHandle } : {}) });
    }
  }
  console.log(JSON.stringify({ format: 1, entries }));
} finally {
  await client.close();
}
