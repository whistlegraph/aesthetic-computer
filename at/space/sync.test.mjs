import assert from "node:assert/strict";
import test from "node:test";
import { applyBatch, changes, desiredRecords } from "./sync.mjs";

const work = { kind: "kidlisp", code: "abc", createdAt: "2026-12-02T12:00:00.000Z" };
const catalog = entries => desiredRecords({ format: 1, entries });

test("a retry keeps the original work link and does not duplicate it", () => {
  const desired = catalog([work]);
  const [first] = changes(desired, new Map());
  assert.equal(first.value.url, "https://aesthetic.computer/$abc");
  assert.deepEqual(changes(desired, new Map([[first.rkey, first.value]])), []);
});

test("handle edits update one entry and takedowns remove only managed entries", () => {
  const old = catalog([{ ...work, creatorHandle: "old" }, { ...work, kind: "tape" }]);
  old.set("editorial", { title: "Manually curated" });
  const updates = changes(catalog([{ ...work, creatorHandle: "new" }]), old);
  assert.deepEqual(updates.map(x => [x.$type.split("#")[1], x.rkey]), [["update", "kidlisp-abc"], ["delete", "tape-abc"]]);
});

test("an incomplete or ambiguous snapshot cannot be written", () => {
  assert.throws(() => catalog([]));
  assert.throws(() => catalog([work, work]));
  assert.throws(() => catalog([{ ...work, code: "../bad" }]));
});

test("a PDS record-key rejection holds only that create and lets its neighbors sync", async () => {
  const writes = ["one", "held", "two"].map(rkey => ({ rkey, $type: "com.atproto.space.applyWrites#create" }));
  const saved = [], held = [];
  await applyBatch(writes, async batch => {
    if (batch.some(x => x.rkey === "held")) throw Object.assign(Error(), { keyRejected: true });
    saved.push(...batch.map(x => x.rkey));
  }, async key => held.push(key));
  assert.deepEqual(saved, ["one", "two"]);
  assert.deepEqual(held, ["held"]);
  await assert.rejects(applyBatch(writes, async () => { throw Error("Offline"); }, assert.fail), /Offline/);
});
