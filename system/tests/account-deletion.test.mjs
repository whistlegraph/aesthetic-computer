// node --experimental-vm-modules --test system/tests/account-deletion.test.mjs
// The deletion job (backend/account-deletion.mjs) against in-memory fakes of
// Mongo, Redis, Spaces, Auth0 and mail; and the endpoint's safety rules.
import test from "node:test";
import assert from "node:assert/strict";
import vm from "node:vm";
import { readFile } from "node:fs/promises";
import {
  exportAccount,
  previewDeletion,
  requestDeletion,
  restoreDeletion,
  runDueDeletions,
  handleQuarantined,
  hash,
  GRACE_MS,
  HANDLE_QUARANTINE_MS,
  LEDGER,
  TOMBSTONES,
} from "../backend/account-deletion.mjs";
import { DAY, T0, later, fakeDb, fakeDeps, SUB, OTHER, user, world } from "./account-deletion-fakes.mjs";

function purchaseWorld() {
  const receipt = (who, transactionId) => ({
    _id: `apple:whistlegraph:Production:${transactionId}`,
    user: who,
    appAccountToken: who === SUB ? "4adcdf8d-d1cb-4e68-a965-c6c4f0a57375" : "dd9d7e65-ef88-4c93-b279-5d072a5ad1f6",
    transactionId, productId: "computer.aesthetic.walkieware.braincells.1m",
    credits: 1_000_000, environment: "Production", createdAt: T0, deliveredAt: T0,
  });
  const purchases = [receipt(SUB, "1001"), receipt(OTHER, "1002")];
  return {
    ...world(),
    "whistlegraph-iap-accounts": purchases.map(p => ({ _id: p.user, appAccountToken: p.appAccountToken, createdAt: T0 })),
    "whistlegraph-iap-purchases": purchases,
    "whistlegraph-iap-notifications": purchases.map(p => ({
      _id: `Production:${p.transactionId}`, purchaseId: p._id, user: p.user,
      type: "REFUND_REVERSED", signedPayload: `private-jws-${p.transactionId}`,
      receivedAt: T0, status: "pending",
    })),
  };
}

test("asking locks the account, schedules the purge after the grace period and mails a restore link", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  const first = await requestDeletion(deps, { user, now: T0 });
  assert.equal(first.state, "scheduled");
  assert.equal(first.purgeAfter.getTime(), T0.getTime() + GRACE_MS);
  assert.deepEqual(deps.calls.map((c) => c[0]), ["lock", "mail:scheduled"]);
  const [job] = db.all(LEDGER);
  assert.equal(job.restoreTokenHash, hash(deps.calls[1][2]));
  assert.ok(!JSON.stringify(job).includes(deps.calls[1][2]), "the ledger never stores the token itself");

  const again = await requestDeletion(deps, { user, now: later(DAY) });
  assert.equal(again.purgeAfter.getTime(), first.purgeAfter.getTime());
  assert.deepEqual(deps.calls.map((c) => c[0]), ["lock", "mail:scheduled", "lock"], "asking twice re-locks, never re-mails");
});

test("the emailed token keeps the account until the purge begins, once", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  const token = deps.calls[1][2];

  assert.equal((await restoreDeletion(deps, { token: "x".repeat(43), now: later(DAY) })).restored, false);
  const kept = await restoreDeletion(deps, { token, now: later(DAY) });
  assert.deepEqual(kept, { restored: true, handle: "me" });
  assert.deepEqual(deps.calls.at(-1), ["unlock", SUB, false]);
  assert.equal(db.all(LEDGER).length, 0);
  assert.equal((await restoreDeletion(deps, { token, now: later(DAY) })).restored, false);
  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS + DAY) }), []);
});

test("a restore link cannot stop a purge that is due", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  const token = deps.calls[1][2];
  assert.equal((await restoreDeletion(deps, { token, now: later(GRACE_MS + 1) })).restored, false);
});

test("nothing is purged during the grace period", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS - 1) }), []);
  assert.equal(db.all("paintings").length, 2);
});

test("the purge removes the account everywhere and keeps only what it must, without the person", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  deps.kvStore.set(
    "userCache",
    new Map([
      ["email:me@example.com:aesthetic:true:false", "{}"],
      ["email:@me:aesthetic:true:true", "{}"],
      ["code:ac12345:aesthetic:false:false", "{}"],
      ["email:@them:aesthetic:true:true", "{}"],
    ]),
  );
  await requestDeletion(deps, { user, now: T0 });
  const results = await runDueDeletions(deps, { now: later(GRACE_MS) });
  assert.deepEqual(results, [{ state: "completed" }]);

  for (const name of ["paintings", "moods", "tapes", "chat-system", "chat-clock", "logs", "users", "@handles", "walkieware-threads", "whistlegraph-roblox-rooms", "braincell-entries"]) {
    assert.ok(!JSON.stringify(db.all(name)).includes(SUB), `${name} still names the account`);
  }
  assert.equal(db.all("paintings").length, 1, "other people's work stays");
  assert.equal(db.all("chat-system").length, 1);
  assert.equal(db.all("walkieware-threads").length, 1, "other people's Whistlegraph drafts stay");
  assert.deepEqual(db.all("whistlegraph-roblox-rooms"), [{ _id: OTHER, revision: 3, room: { name: "their room" } }]);
  assert.deepEqual(db.all("account-activity"), [{ user: OTHER, tenant: "aesthetic", action: "piece_opened" }, { user: SUB, tenant: "sotce", action: "piece_opened" }]);
  assert.equal(db.all("device-creds").length, 0, "saved device secrets are deleted");

  const kidlisp = Object.fromEntries(db.all("kidlisp").map((k) => [k.code, k]));
  assert.equal(kidlisp.gone, undefined, "unshared, unminted KidLisp is deleted");
  assert.equal(kidlisp.minted.user, undefined);
  assert.equal(kidlisp.minted.kept.keptBy, undefined);
  assert.equal(kidlisp.shared.user, undefined, "KidLisp another piece uses stays without its author");
  assert.equal(kidlisp.theirs.user, OTHER);

  assert.equal(db.all("ac-credit-wallets")[0].balance, 5, "the purchase ledger is kept for the books");
  assert.equal(db.all("braincell-entries")[0].amount, 5, "the Braincell book is kept, under the stand-in");
  assert.ok(!JSON.stringify(db.all("ac-credit-wallets")).includes(SUB));
  assert.deepEqual(db.all("boots")[0], { meta: {}, server: { country: "US" } });

  assert.deepEqual([...deps.kvStore.get("userCache").keys()], ["email:@them:aesthetic:true:true"]);
  assert.ok(deps.calls.some((c) => c[0] === "deletePrefix" && c[2] === `${SUB}/`));
  assert.ok(deps.calls.some((c) => c[0] === "deleteKeys" && c.includes("tapes/t1.mp4")));
  assert.ok(deps.calls.some((c) => c[0] === "deleteKeys" && c.includes("og/news/n1.png")));
  assert.ok(deps.calls.some((c) => c[0] === "bluesky" && c[1] === "rk1"));
  assert.ok(deps.calls.some((c) => c[0] === "stripe" && c[1] === "me@example.com"));
  assert.ok(deps.calls.some((c) => c[0] === "chat" && c[1] === SUB));

  const order = deps.calls.map((c) => c[0]);
  assert.ok(order.indexOf("identity") > order.indexOf("atproto"), "the sign-in identity goes last");
  assert.deepEqual(deps.calls.slice(-2), [["mail:completed", "me@example.com"], ["unlock", SUB, true]]);

  assert.deepEqual(db.all(LEDGER), [], "the ledger is gone");
  assert.deepEqual(db.all(TOMBSTONES).map((t) => t._id), [hash(SUB)], "only a hash remains");
  assert.equal(await handleQuarantined(db, "@ME", later(GRACE_MS + DAY)), true);
  assert.equal(await handleQuarantined(db, "me", later(GRACE_MS + HANDLE_QUARANTINE_MS + DAY)), false);
  assert.equal(await handleQuarantined(db, "them", later(GRACE_MS)), false);
});

test("Apple account links and signed notifications are deleted but transaction anti-replay claims remain", async () => {
  const seed = purchaseWorld();
  const db = fakeDb(seed), deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS - 1) }), []);
  assert.deepEqual(db.all("whistlegraph-iap-accounts"), seed["whistlegraph-iap-accounts"], "the grace period preserves restorable purchases");
  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS) }), [{ state: "completed" }]);

  assert.deepEqual(db.all("whistlegraph-iap-accounts"), [seed["whistlegraph-iap-accounts"][1]]);
  assert.deepEqual(db.all("whistlegraph-iap-notifications"), [seed["whistlegraph-iap-notifications"][1]]);
  const [deleted, other] = db.all("whistlegraph-iap-purchases");
  const { user: removedUser, appAccountToken, ...receipt } = seed["whistlegraph-iap-purchases"][0];
  assert.deepEqual(deleted, { ...receipt, deletedAt: later(GRACE_MS), userHash: hash(SUB) });
  assert.deepEqual(other, seed["whistlegraph-iap-purchases"][1]);
  assert.equal(await db.collection("ac-credit-wallets").findOne({ _id: SUB }), null);
  // The tombstone keeps the sweep's tally: counts only, no names.
  assert.deepEqual(db.all(TOMBSTONES), [{ _id: hash(SUB), completedAt: later(GRACE_MS), sweep: { remnants: 0, unchecked: 0 } }]);
});

test("a purchase cleanup failure keeps the deletion retryable before removing the wallet", async () => {
  const db = fakeDb(purchaseWorld()), deps = fakeDeps(db);
  const collection = db.collection;
  let unavailable = true;
  db.collection = name => {
    const result = collection(name);
    if (name === "whistlegraph-iap-purchases") {
      const update = result.updateMany;
      result.updateMany = async (...args) => {
        if (unavailable) throw new Error("purchase ledger unavailable");
        return update(...args);
      };
    }
    return result;
  };
  await requestDeletion(deps, { user, now: T0 });
  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS) }), [{ state: "failed", step: "whistlegraph-purchases" }]);
  assert.equal(await db.collection("whistlegraph-iap-accounts").findOne({ _id: SUB }), null);
  assert.equal((await db.collection("ac-credit-wallets").findOne({ _id: SUB })).balance, 5);
  assert.ok(!deps.calls.some(call => call[0] === "identity"));
  unavailable = false;
  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS + DAY) }), [{ state: "completed" }]);
  assert.equal(db.all("whistlegraph-iap-purchases")[0].userHash, hash(SUB));
  assert.ok(!db.all("whistlegraph-iap-notifications").some(row => row.user === SUB));
});

test("Whistlegraph mint drafts export without capabilities and retire without personal data", async () => {
  const seed = world();
  seed["whistlegraph-mints"] = [
    { _id: "draft-capability-hash", user: SUB, handle: "me", source: "(wipe red)", cover: "private-png", nonce: "secret-nonce", status: "packing", title: "my draft" },
    { _id: "minted-capability-hash", user: SUB, handle: "me", sender: "tz1MyWallet", status: "minted", artifactUri: "ipfs://QmMinted", operationHash: "ooMinted", tokenId: "77", title: "my artwork" },
    { _id: "their-capability-hash", user: OTHER, handle: "them", source: "(wipe blue)", status: "packing" },
  ];
  const db = fakeDb(seed), deps = fakeDeps(db);
  const copy = await exportAccount(deps, { user, now: T0 });
  assert.deepEqual(copy.records["whistlegraph-mints"], [
    { source: "(wipe red)", status: "packing", title: "my draft" },
    { sender: "tz1MyWallet", status: "minted", artifactUri: "ipfs://QmMinted", operationHash: "ooMinted", tokenId: "77", title: "my artwork" },
  ]);
  assert.ok(!JSON.stringify(copy).includes("capability-hash"));
  assert.ok(!JSON.stringify(copy).includes("secret-nonce"));
  await requestDeletion(deps, { user, now: T0 });
  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS) }), [{ state: "completed" }]);
  assert.deepEqual(db.all("whistlegraph-mints"), [
    { _id: "draft-capability-hash", status: "deleted", deletedAt: later(GRACE_MS) },
    { _id: "minted-capability-hash", status: "deleted", deletedAt: later(GRACE_MS), operationHash: "ooMinted", tokenId: "77" },
    seed["whistlegraph-mints"][2],
  ]);
  assert.ok(!deps.calls.some(call => call[0] === "unpin" && call[1] === "QmMinted"), "on-chain artwork is left intact");
});

test("a failed step stops before the identity and resumes there after a backoff", async () => {
  const db = fakeDb(world());
  let pdsUp = false;
  const deps = fakeDeps(db, {
    atproto: () => (pdsUp ? { deleted: true } : { deleted: false, reason: "request-failed" }),
  });
  await requestDeletion(deps, { user, now: T0 });

  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS) }), [{ state: "failed", step: "atproto" }]);
  assert.ok(!deps.calls.some((c) => c[0] === "identity"));
  assert.equal(db.all("@handles").length, 2, "the handle is held until the job finishes");
  const [job] = db.all(LEDGER);
  assert.equal(job.state, "failed");
  assert.equal(job.steps.records.status, "done");

  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS + 60_000) }), [], "backoff");
  pdsUp = true;
  const storageCalls = deps.calls.filter((c) => c[0] === "deletePrefix").length;
  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS + DAY) }), [{ state: "completed" }]);
  assert.equal(
    deps.calls.filter((c) => c[0] === "deletePrefix").length,
    storageCalls,
    "finished steps are not repeated",
  );
  assert.ok(deps.calls.some((c) => c[0] === "identity"));
});

test("an account without a handle or email deletes cleanly and never turns an email into a handle", async () => {
  const seed = world();
  seed["@handles"] = [{ _id: OTHER, handle: "them" }];
  const db = fakeDb(seed);
  const deps = fakeDeps(db, { sotce: "sotce-id" });
  await requestDeletion(deps, { user: { sub: SUB }, now: T0 });
  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS) }), [{ state: "completed" }]);
  assert.deepEqual(db.all("@handles"), [{ _id: OTHER, handle: "them" }]);
  assert.ok(!deps.calls.some((c) => c[0] === "stripe"), "no email, no payment lookup");
});

test("a Sotce Net account with the same verified email keeps the handle, unquarantined", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db, { sotce: "abc" });
  await requestDeletion(deps, { user, now: T0 });
  await runDueDeletions(deps, { now: later(GRACE_MS) });
  assert.deepEqual(db.all("@handles").find((h) => h.handle === "me"), { _id: "sotce-abc", handle: "me" });
  assert.equal(await handleQuarantined(db, "me", later(GRACE_MS)), false);
});

test("an unverified email is never used to find payments or a sister account", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db, { sotce: "abc" });
  await requestDeletion(deps, { user: { ...user, email_verified: false }, now: T0 });
  await runDueDeletions(deps, { now: later(GRACE_MS) });
  assert.ok(!deps.calls.some((c) => c[0] === "stripe"));
  assert.equal(db.all("@handles").some((h) => h._id === "sotce-abc"), false);
});

// ── The endpoint ──
async function endpoint({ authorized = true } = {}) {
  const calls = [];
  const context = vm.createContext({
    process: { env: {} },
    console: { log() {}, error() {} },
    URLSearchParams,
  });
  const mocks = {
    "../../backend/authorization.mjs": { authorize: async () => (authorized ? user : undefined) },
    "../../backend/database.mjs": {
      connect: async () => ({ db: {}, disconnect: async () => calls.push("disconnect") }),
    },
    "../../backend/http.mjs": { respond: (statusCode, body, headers = {}) => ({ statusCode, body, headers }) },
    "../../backend/account-deletion.mjs": {
      previewDeletion: async () => (calls.push("preview"), { braincells: 5 }),
      exportAccount: async () => (calls.push("export"), { records: {} }),
      requestDeletion: async () => (calls.push("request"), { state: "scheduled", purgeAfter: later(GRACE_MS) }),
      restoreDeletion: async (_, { token }) => (calls.push(["restore", token]), { restored: token === "good" }),
    },
    "../../backend/account-deletion-deps.mjs": { productionDeps: async () => ({}) },
  };
  const source = await readFile(
    new URL("../netlify/functions/delete-erase-and-forget-me.mjs", import.meta.url),
    "utf8",
  );
  const module = new vm.SourceTextModule(source, { context });
  await module.link(
    (name) =>
      new vm.SyntheticModule(
        Object.keys(mocks[name]),
        function () {
          for (const [key, value] of Object.entries(mocks[name])) this.setExport(key, value);
        },
        { context },
      ),
  );
  await module.evaluate();
  return { calls, handler: module.namespace.handler };
}

test("opening the emailed link changes nothing; its button does", async () => {
  const e = await endpoint();
  const page = await e.handler({ httpMethod: "GET", queryStringParameters: { restore: "good" }, headers: {} });
  assert.equal(page.statusCode, 200);
  assert.match(page.body, /name="restore" value="good"/);
  assert.deepEqual(e.calls, []);
  const kept = await e.handler({ httpMethod: "POST", body: "restore=good", headers: {} });
  assert.match(kept.body, /kept/);
  assert.deepEqual(e.calls, [["restore", "good"], "disconnect"]);
});

test("the restore page escapes the token", async () => {
  const e = await endpoint();
  const page = await e.handler({
    httpMethod: "GET",
    queryStringParameters: { restore: '"><script>' },
    headers: {},
  });
  assert.ok(!page.body.includes("<script>"));
});

test("asking needs a signed-in account and answers old clients the way they expect", async () => {
  const anonymous = await endpoint({ authorized: false });
  assert.equal((await anonymous.handler({ httpMethod: "POST", headers: {} })).statusCode, 401);
  assert.deepEqual(anonymous.calls, []);

  const e = await endpoint();
  const response = await e.handler({ httpMethod: "POST", headers: {} });
  assert.equal(response.statusCode, 200);
  assert.equal(response.body.result, "Deleted!");
  assert.equal(response.body.state, "scheduled");
  assert.deepEqual(e.calls, ["request", "disconnect"]);
});

// ── Regressions from review ──

test("a request that failed to lock is repaired by asking again", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  deps.lockFails = true;
  await assert.rejects(requestDeletion(deps, { user, now: T0 }));
  deps.lockFails = false;
  const schedule = await requestDeletion(deps, { user, now: later(60_000) });
  assert.equal(schedule.mailed, true);
  assert.equal(schedule.purgeAfter.getTime(), T0.getTime() + GRACE_MS, "the original schedule holds");
  assert.deepEqual(deps.calls.map((c) => c[0]), ["lock", "mail:scheduled"]);
});

test("without an email the schedule says no link was sent", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  const schedule = await requestDeletion(deps, { user: { sub: SUB }, now: T0 });
  assert.equal(schedule.mailed, false);
});

test("a restore whose unlock fails stays retryable with the same link", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  const token = deps.calls[1][2];
  deps.unlockFails = true;
  await assert.rejects(restoreDeletion(deps, { token, now: later(DAY) }));
  assert.equal(db.all(LEDGER)[0].state, "scheduled");
  deps.unlockFails = false;
  assert.equal((await restoreDeletion(deps, { token, now: later(DAY) })).restored, true);
});

test("a restore interrupted between its unlocks is finished by the runner, never purged", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  await db.collection(LEDGER).updateOne({ _id: SUB }, { $set: { state: "restoring", restoringSince: later(DAY) } });
  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS + DAY) }), [{ state: "restored" }]);
  assert.equal(db.all(LEDGER).length, 0);
  assert.equal(db.all("paintings").length, 2);
});

test("the sotce hand-off respects the unique handle index and survives a retry", async () => {
  const db = fakeDb(world());
  const seed = world();
  seed["@handles"][0].handle = "MeMe";
  const db2 = fakeDb(seed);
  for (const database of [db, db2]) {
    const deps = fakeDeps(database, { sotce: "abc" });
    await requestDeletion(deps, { user, now: T0 });
    assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS) }), [{ state: "completed" }]);
  }
  assert.deepEqual(db2.all("@handles").find((h) => h._id === "sotce-abc"), { _id: "sotce-abc", handle: "MeMe" });
});

test("a keep in any state, and everything a kept piece uses, is never deleted", async () => {
  const seed = world();
  seed.kidlisp = [
    { user: SUB, code: "pending", source: "(uses $b)", pendingKeep: { txHash: "x" } },
    { user: SUB, code: "b", source: "(uses $c)" },
    { user: SUB, code: "c", source: "(dot)" },
    { user: SUB, code: "legacy", source: "(x)", tezos: { tokenId: 3 } },
    { user: SUB, code: "lonely", source: "(y)" },
  ];
  const db = fakeDb(seed);
  const deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  await runDueDeletions(deps, { now: later(GRACE_MS) });
  assert.deepEqual(db.all("kidlisp").map((k) => k.code).sort(), ["b", "c", "legacy", "pending"]);
  assert.ok(db.all("kidlisp").every((k) => k.user === undefined));
});

test("caches are cleared after the records that could refill them", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  const order = [];
  const del = deps.kv.del;
  deps.kv.del = async (...args) => (order.push(["kv", db.all("users").length, db.all("@handles").length]), del(...args));
  await requestDeletion(deps, { user, now: T0 });
  await runDueDeletions(deps, { now: later(GRACE_MS) });
  assert.ok(order.length && order.every(([, users, handles]) => users === 1 && handles === 1));
});

test("a worker that lost its lease stops instead of overwriting the new owner", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  const bluesky = deps.bluesky.deletePost;
  deps.bluesky.deletePost = async (rkey) => {
    await db.collection(LEDGER).updateOne({ _id: SUB }, { $set: { leaseOwner: "someone-else" } });
    return bluesky(rkey);
  };
  const [result] = await runDueDeletions(deps, { now: later(GRACE_MS) });
  assert.equal(result.state, "handed-off");
  assert.ok(!deps.calls.some((c) => c[0] === "identity"));
});

test("the preview names what goes, what stays and the braincells lost, and changes nothing", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  const preview = await previewDeletion(deps, { user, now: T0 });
  assert.deepEqual(preview, {
    handle: "me",
    email: "me@example.com",
    graceDays: 14,
    handleHoldDays: 90,
    handleGoesToSotce: false,
    braincells: 5,
    counts: { paintings: 1, pieces: 0, whistlegraphs: 1, moods: 1, tapes: 1, news: 1, chat: 2, kidlispDeleted: 1, kidlispKept: 2, devices: 0, transcripts: 0 },
  });
  assert.deepEqual(deps.calls, []);
  assert.deepEqual(db.all(LEDGER), []);
});

test("the preview needs a signed-in account", async () => {
  const anonymous = await endpoint({ authorized: false });
  assert.equal((await anonymous.handler({ httpMethod: "GET", queryStringParameters: { preview: "" }, headers: {} })).statusCode, 401);
  const e = await endpoint();
  const response = await e.handler({ httpMethod: "GET", queryStringParameters: { preview: "" }, headers: {} });
  assert.equal(response.statusCode, 200);
  assert.deepEqual(e.calls, ["preview", "disconnect"]);
});

test("bundles pinned for deleted, unminted KidLisp are unpinned; kept pieces keep theirs", async () => {
  const seed = world();
  seed.kidlisp = [
    { user: SUB, code: "draft", source: "(x)", ipfsMedia: { artifactUri: "ipfs://QmDraft", thumbnailUri: "ipfs://QmShared" } },
    { user: SUB, code: "minted", source: "(y)", kept: { tokenId: 1, artifactUri: "ipfs://QmMinted", thumbnailUri: "ipfs://QmShared" } },
  ];
  const db = fakeDb(seed);
  const deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  await runDueDeletions(deps, { now: later(GRACE_MS) });
  assert.deepEqual(deps.calls.filter((c) => c[0] === "unpin"), [["unpin", "QmDraft"]]);
});

test("the export holds what the account made and nobody else's, and changes nothing", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  const copy = await exportAccount(deps, { user, now: T0 });
  assert.equal(copy.account.handle, "me");
  assert.deepEqual(copy.records.paintings.map((p) => p.code), ["p1"]);
  assert.deepEqual(copy.records["chat-system"].map((m) => m.text), ["hello"]);
  assert.deepEqual(copy.records["walkieware-threads"].map(row => row.code), ["wgMine"]);
  assert.equal(copy.records["walkieware-threads"][0].ledger.versions[0].request, "red please");
  assert.deepEqual(copy.records["whistlegraph-roblox-rooms"], [{ _id: SUB, revision: 1, room: { name: "my room" } }]);
  assert.ok(!JSON.stringify(copy).includes(OTHER), "no one else's records");
  assert.equal(copy.files[0].key, `${SUB}/painting/p1.png`);
  assert.deepEqual(deps.calls, []);
});

test("billing exports include only the account's receipts and status, without replayable tokens", async () => {
  const seed = purchaseWorld();
  seed["whistlegraph-iap-purchases"][0].futureProviderCredential = "secret-future-field";
  seed["whistlegraph-iap-purchases"][0].state = { signedDate: +T0, refundedCredits: 250_000, type: "REFUND", futureProviderCredential: "secret-nested-field" };
  Object.assign(seed["whistlegraph-iap-notifications"][0], { signedDate: +T0, refundedCredits: 0 });
  const db = fakeDb(seed), deps = fakeDeps(db);
  const copy = await exportAccount(deps, { user, now: T0 });
  assert.deepEqual(copy.records["whistlegraph-iap-accounts"], [{ createdAt: T0 }]);
  assert.deepEqual(copy.records["ac-credit-wallets"], [{ balance: 5 }]);
  const [purchase] = copy.records["whistlegraph-iap-purchases"];
  assert.equal(purchase.transactionId, "1001");
  assert.equal(purchase.credits, 1_000_000);
  assert.deepEqual(purchase.state, { signedDate: +T0, refundedCredits: 250_000, type: "REFUND" });
  assert.deepEqual(copy.records["whistlegraph-iap-notifications"], [{
    _id: "Production:1001", type: "REFUND_REVERSED", purchaseId: purchase._id,
    signedDate: +T0, refundedCredits: 0, receivedAt: T0, status: "pending",
  }]);
  const serialized = JSON.stringify(copy);
  for (const secret of [OTHER, "private-jws-", "secret-future-field", "secret-nested-field", seed["whistlegraph-iap-accounts"][0].appAccountToken]) {
    assert.ok(!serialized.includes(secret), `${secret} should not be exported`);
  }
  assert.deepEqual(db.all("whistlegraph-iap-purchases"), seed["whistlegraph-iap-purchases"], "export does not mutate billing records");
});

test("the export is a signed-in download", async () => {
  const anonymous = await endpoint({ authorized: false });
  assert.equal((await anonymous.handler({ httpMethod: "GET", queryStringParameters: { export: "" }, headers: {} })).statusCode, 401);
  const e = await endpoint();
  const response = await e.handler({ httpMethod: "GET", queryStringParameters: { export: "" }, headers: {} });
  assert.equal(response.statusCode, 200);
  assert.match(response.headers["Content-Disposition"], /attachment/);
  assert.deepEqual(e.calls, ["export", "disconnect"]);
});


test("speech billing receipts export without audio digests and disappear with the account", async () => {
  const seed = world();
  seed["whistlegraph-speech-requests"] = [
    {_id:"speech-mine",user:SUB,braincells:320,charged:320,status:"complete",hash:"private-audio-digest",startedAt:T0},
    {_id:"speech-other",user:OTHER,braincells:40,status:"complete"},
  ];
  const db=fakeDb(seed),deps=fakeDeps(db);
  const copy=await exportAccount(deps,{user,now:T0});
  assert.deepEqual(copy.records["whistlegraph-speech-requests"],[{_id:"speech-mine",braincells:320,charged:320,status:"complete",startedAt:T0}]);
  assert.ok(!JSON.stringify(copy).includes("private-audio-digest"));
  await requestDeletion(deps,{user,now:T0});
  await runDueDeletions(deps,{now:later(GRACE_MS)});
  assert.deepEqual(db.all("whistlegraph-speech-requests"),[seed["whistlegraph-speech-requests"][1]]);
});

test("No Paint billing exports exclude image digests and deletion preserves other accounts", async () => {
  const seed = world();
  seed["nopaint-move-requests"] = [
    {_id:"move-mine",user:SUB,model:"test-model",braincells:4000,charged:4000,status:"complete",hash:"private-painting-digest",startedAt:T0},
    {_id:"move-other",user:OTHER,braincells:4000,status:"complete"},
  ];
  const db=fakeDb(seed),deps=fakeDeps(db);
  const copy=await exportAccount(deps,{user,now:T0});
  assert.deepEqual(copy.records["nopaint-move-requests"],[{_id:"move-mine",model:"test-model",braincells:4000,charged:4000,status:"complete",startedAt:T0}]);
  assert.ok(!JSON.stringify(copy).includes("private-painting-digest"));
  await requestDeletion(deps,{user,now:T0});
  await runDueDeletions(deps,{now:later(GRACE_MS)});
  assert.deepEqual(db.all("nopaint-move-requests"),[seed["nopaint-move-requests"][1]]);
});


test("oskie games export with owner isolation and deletion removes revisions and preview grants", async () => {
  const seed = world();
  for (const name of ["oskie-games", "oskie-revisions", "oskie-previews"])
    seed[name] = [{ _id: name + "-mine", owner: SUB }, { _id: name + "-other", owner: OTHER }];
  const db = fakeDb(seed), deps = fakeDeps(db);
  const copy = await exportAccount(deps, { user, now: T0 });
  assert.deepEqual(copy.records["oskie-games"], [seed["oskie-games"][0]]);
  assert.deepEqual(copy.records["oskie-revisions"], [seed["oskie-revisions"][0]]);
  assert.equal(copy.records["oskie-previews"], undefined);
  await requestDeletion(deps, { user, now: T0 });
  await runDueDeletions(deps, { now: later(GRACE_MS) });
  for (const name of ["oskie-games", "oskie-revisions", "oskie-previews"])
    assert.deepEqual(db.all(name), [seed[name][1]]);
});

// ── The sweep and the admins' notices ──

const ID = hash(SUB).slice(0, 16);
// Nothing an admin reads may say who the account was, or what it made.
function namesNoOne(message) {
  for (const secret of [SUB, "me@example.com", "@me ", "@me,", "@me\n"]) {
    assert.ok(!`${message.subject}\n${message.text}`.includes(secret), `${secret} in "${message.subject}"`);
  }
}

test("asking tells the admins once: the @handle and the purge date, never the email", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  await requestDeletion(deps, { user, now: later(DAY) });
  assert.equal(deps.admin.length, 1);
  const [notice] = deps.admin;
  assert.equal(notice.subject, "Deletion requested: @me, purge on 2026-10-10");
  assert.match(notice.text, /link that keeps the account went to its email/);
  assert.ok(notice.text.includes(`Deletion ${ID}`));
  assert.ok(!notice.text.includes("me@example.com") && !notice.text.includes(SUB));
});

test("a notice that could not be sent goes out when the person asks again", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  deps.mail.admin = async () => false;
  await requestDeletion(deps, { user: { sub: SUB }, now: T0 });
  deps.mail.admin = async (m) => (deps.admin.push(m), true);
  await requestDeletion(deps, { user: { sub: SUB }, now: later(DAY) });
  assert.equal(deps.admin.length, 1);
  assert.match(deps.admin[0].text, /No link to keep the account went out/);
});

test("a clean purge sweeps every collection and storage place, and reports by deletion id alone", async () => {
  const seed = world();
  seed["account-activity"] = seed["account-activity"].filter((row) => row.tenant === "aesthetic");
  const db = fakeDb(seed);
  const deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS) }), [{ state: "completed" }]);
  const report = deps.admin.at(-1);
  assert.equal(report.subject, `Deletion ${ID} purged, nothing left`);
  assert.match(report.text, /Swept \d+ collections/);
  assert.match(report.text, /records: .*paintings 1/);
  namesNoOne(report);
  assert.deepEqual(db.all(TOMBSTONES)[0].sweep, { remnants: 0, unchecked: 0 });
  assert.deepEqual(db.all(LEDGER), [], "the sweep's findings go with the ledger");
});

test("whatever the purge missed is a remnant, named by collection and field, loudly", async () => {
  const seed = world();
  seed["account-activity"] = seed["account-activity"].filter((row) => row.tenant === "aesthetic");
  // Collections the deletion map has never heard of.
  seed["mystery-notes"] = [
    { _id: "n1", author: SUB, text: "my secret note" },
    { _id: "n2", author: OTHER, text: "theirs" },
  ];
  seed["mystery-contacts"] = [{ _id: "c1", contact: { addresses: ["ME@Example.com"] } }];
  seed["mystery-names"] = [{ _id: SUB, name: "@me" }, { _id: "x", handle: "me" }, { _id: "y", text: "hi @me" }];
  const db = fakeDb(seed);
  const deps = fakeDeps(db);
  // A storage delete that quietly leaves a file behind.
  deps.storage.deletePrefix = async () => 0;
  await requestDeletion(deps, { user, now: T0 });
  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS) }), [{ state: "completed" }]);

  const report = deps.admin.at(-1);
  assert.equal(report.subject, `⚠️ REMNANTS: deletion ${ID} left 6 behind in 6 places`);
  for (const line of [
    "mystery-notes · author · 1 record (_id n1)",
    "mystery-contacts · contact.addresses[] · 1 record (_id c1)",
    "mystery-names · _id · 1 record (_id (names the account))",
    "mystery-names · name · 1 record",
    "mystery-names · handle · 1 record (_id x)",
    "user bucket · the account's folder · 1 object",
  ]) assert.ok(report.text.includes(line), line);
  assert.ok(!report.text.includes("_id y"), "someone else saying hi is not the account's record");
  assert.ok(!report.text.includes("my secret note"), "never the content");
  namesNoOne(report);
  assert.deepEqual(db.all(TOMBSTONES)[0].sweep, { remnants: 6, unchecked: 0 });
});

test("above the size limit the sweep searches by field, and a collection it cannot read is unchecked, not clean", async () => {
  const seed = world();
  seed["account-activity"] = seed["account-activity"].filter((row) => row.tenant === "aesthetic");
  seed["big-log"] = [{ _id: "b1", user: SUB }, { _id: "b2", deep: { inside: SUB } }];
  seed.broken = [{ _id: "z" }];
  const db = fakeDb(seed);
  const collection = db.collection;
  db.collection = (name) => {
    const result = collection(name);
    if (name === "broken") result.estimatedDocumentCount = async () => { throw new Error("timed out"); };
    return result;
  };
  const deps = fakeDeps(db);
  deps.sweepDeepLimit = 0;
  await requestDeletion(deps, { user, now: T0 });
  await runDueDeletions(deps, { now: later(GRACE_MS) });
  const report = deps.admin.at(-1);
  assert.ok(report.text.includes("big-log · user · 1 record (_id b1)"));
  assert.ok(!report.text.includes("b2"), "a field the search does not name is out of its sight");
  assert.ok(report.text.includes("Not checked:\n  broken · timed out"));
  assert.match(report.text, /read whole up to 0 records and by field above that/);
});

test("with a Sotce Net sister the handle and email stay there, so the sweep looks only for the sub", async () => {
  const seed = world();
  seed["account-activity"] = seed["account-activity"].filter((row) => row.tenant === "aesthetic");
  seed["sotce-pages"] = [{ _id: "p", user: "sotce-abc", handle: "me", email: "me@example.com" }];
  const db = fakeDb(seed);
  const deps = fakeDeps(db, { sotce: "abc" });
  await requestDeletion(deps, { user, now: T0 });
  await runDueDeletions(deps, { now: later(GRACE_MS) });
  assert.equal(deps.admin.at(-1).subject, `Deletion ${ID} purged, nothing left`);
});

test("a purge stuck at its longest backoff tells the admins once, without naming the account", async () => {
  const db = fakeDb(world());
  const deps = fakeDeps(db);
  deps.auth0.remove = async (sub) => { throw new Error(`Auth0 refused ${sub} (me@example.com)`); };
  await requestDeletion(deps, { user, now: T0 });
  let when = GRACE_MS;
  for (let run = 0; run < 6; run += 1) {
    await runDueDeletions(deps, { now: later(when) });
    when += DAY;
  }
  const stuck = deps.admin.filter((m) => m.subject.includes("stuck"));
  assert.equal(stuck.length, 1);
  assert.equal(stuck[0].subject, `⚠️ Deletion ${ID} is stuck at identity`);
  assert.ok(stuck[0].text.includes("Auth0 refused (account) ((account))"));
  namesNoOne(stuck[0]);
});

// ── Gaps the coverage audit found (2026.12.09) ──

test("sacks, takes, smiles, connector tokens, curations, refusals, a ban on the handle and saved painting states go with the account", async () => {
  const seed = world();
  seed["account-activity"] = seed["account-activity"].filter((row) => row.tenant === "aesthetic");
  Object.assign(seed, {
    sacks: [{ _id: "s1", user: SUB, name: "mine" }, { _id: "s2", user: OTHER }],
    "menuband-takes": [{ _id: "t1", user: SUB }, { _id: "t2", user: OTHER }],
    "mime-faces": [{ _id: "f1", user: SUB }, { _id: "f2", user: OTHER }],
    "aesel-curations": [{ _id: SUB, models: ["a"] }, { _id: OTHER, models: ["b"] }],
    "oauth-codes": [{ _id: "c1", sub: SUB, handle: "@me" }],
    "oauth-tokens": [{ _id: "k1", sub: SUB, handle: "@me" }, { _id: "k2", sub: OTHER, handle: "@them" }],
    "auth-refusals": [{ _id: `aesthetic:${SUB}:2026-09-27`, sub: SUB, email: "me@example.com", count: 3 }],
    "mime-removed": [{ _id: "@me", kind: "author" }, { _id: "card1", kind: "card" }, { _id: "@them", kind: "author" }],
    "painting-states.files": [{ _id: "state1" }, { _id: "state2" }],
    "painting-states.chunks": [{ _id: "x1", files_id: "state1" }, { _id: "x2", files_id: "state2" }],
  });
  seed.paintings.push({ user: SUB, code: "w1", wip: { id: "w", snapshot: "state1" } }, { user: OTHER, code: "w2", wip: { id: "v", snapshot: "state2" } });
  const db = fakeDb(seed);
  const deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS) }), [{ state: "completed" }]);
  for (const name of ["sacks", "menuband-takes", "mime-faces", "oauth-tokens"]) {
    assert.deepEqual(db.all(name).map((row) => row._id), [`${name === "sacks" ? "s" : name === "menuband-takes" ? "t" : name === "mime-faces" ? "f" : "k"}2`], name);
  }
  assert.deepEqual(db.all("aesel-curations"), [{ _id: OTHER, models: ["b"] }]);
  assert.deepEqual(db.all("oauth-codes"), []);
  assert.deepEqual(db.all("auth-refusals"), []);
  assert.deepEqual(db.all("mime-removed").map((row) => row._id), ["card1", "@them"]);
  assert.deepEqual(db.all("painting-states.files"), [{ _id: "state2" }]);
  assert.deepEqual(db.all("painting-states.chunks").map((c) => c.files_id), ["state2"]);
  assert.equal(deps.admin.at(-1).subject, `Deletion ${ID} purged, nothing left`);
});

test("charges, Tezos payments, voice caches and moderation reports stay, without the person", async () => {
  const seed = world();
  seed["account-activity"] = seed["account-activity"].filter((row) => row.tenant === "aesthetic");
  Object.assign(seed, {
    "braincell-spends": [{ _id: "b1", user: SUB, handle: "me", braincells: 10 }],
    "ac-tezos-checkouts": [{ _id: "q1", user: SUB, handle: "me", sender: "tz1Payer", amount: 5 }],
    "ac-tezos-payments": [{ _id: "tezos:mainnet:op1", user: SUB }],
    screams: [{ _id: "s1", user: SUB, by: "@me", text: "AAAA", uses: 2 }],
    sayings: [{ _id: "y1", requester: "@me", text: "hi" }, { _id: "y2", requester: "@them", text: "yo" }],
    "mime-reports": [
      { _id: "r1", reporter: SUB, handle: "@me", post: { name: "@them", text: "their card" } },
      { _id: "r2", reporter: OTHER, handle: "@them", post: { name: "@me", text: "my card", file: "https://x/f.png", when: "then" } },
    ],
  });
  const db = fakeDb(seed);
  const deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  await runDueDeletions(deps, { now: later(GRACE_MS) });
  const gone = `deleted:${ID}`;
  assert.deepEqual(db.all("braincell-spends"), [{ _id: "b1", user: gone, braincells: 10 }]);
  assert.deepEqual(db.all("ac-tezos-checkouts"), [{ _id: "q1", user: gone, sender: "tz1Payer", amount: 5 }]);
  assert.deepEqual(db.all("ac-tezos-payments"), [{ _id: "tezos:mainnet:op1", user: gone }], "the payment's id still blocks a second claim");
  assert.deepEqual(db.all("screams"), [{ _id: "s1", text: "AAAA", uses: 2 }]);
  assert.deepEqual(db.all("sayings"), [{ _id: "y1", text: "hi" }, { _id: "y2", requester: "@them", text: "yo" }]);
  assert.deepEqual(db.all("mime-reports"), [
    { _id: "r1", reporter: gone, post: { name: "@them", text: "their card" } },
    { _id: "r2", reporter: OTHER, handle: "@them", post: { when: "then" } },
  ]);
  assert.equal(deps.admin.at(-1).subject, `Deletion ${ID} purged, nothing left`);
});

test("Whistlegraph chat and turns, Oskie War looks, No Paint settings, choir bugs and trail go with the account", async () => {
  const db = fakeDb({
    ...world(),
    "whistlegraph-chat": [{ _id: "c1", author: SUB, handle: "me", text: "hi" }, { _id: "c2", author: OTHER, handle: "them", text: "yo" }],
    "whistlegraph-chat-app-subscribers": [{ _id: SUB }, { _id: OTHER }],
    "whistlegraph-chat-mutes": [{ _id: SUB, until: T0 }],
    "walkieware-turns": [{ _id: "t1", owner: SUB, request: { text: "draw a cat" } }, { _id: "t2", owner: OTHER }],
    "walkieware-screens": [{ _id: "s1", owner: SUB, name: "TV" }],
    "whistlegraph-stills": [{ _id: "p1", owner: SUB, png: "…" }],
    "oskiewar-characters": [{ _id: SUB, appearance: {} }, { _id: OTHER, appearance: {} }],
    "nopaint-preferences": [{ _id: SUB, defaultBrain: "x" }],
    "choir-bugs": [{ _id: "b1", member: SUB, handle: "@me", text: "it broke" }, { _id: "b2", member: OTHER, signedInAs: SUB }, { _id: "b3", member: OTHER }],
    "choir-events": [{ _id: "e1", props: { handle: "@me" } }, { _id: "e2", props: { by: "@me", handle: "@them" } }, { _id: "e3", props: { handle: "@them" } }],
    "kidlisp-codes": [{ _id: "k1", user: SUB, code: "old" }],
    "app-devices": [{ _id: "app:d1", user: SUB, handle: "me" }],
    "easel-transcripts-private": [
      { _id: "x1", owner: SUB, sessionId: "a" }, { _id: "x2", owner: SUB, sessionId: "a" }, { _id: "x3", owner: SUB, sessionId: "b" },
    ],
  });
  const deps = fakeDeps(db);
  const preview = await previewDeletion(deps, { user });
  assert.equal(preview.counts.devices, 1);
  assert.equal(preview.counts.transcripts, 2, "two sessions, not three records");
  await requestDeletion(deps, { user, now: T0 });
  await runDueDeletions(deps, { now: later(GRACE_MS) });
  assert.deepEqual(db.all("whistlegraph-chat").map((r) => r._id), ["c2"]);
  assert.deepEqual(db.all("whistlegraph-chat-app-subscribers"), [{ _id: OTHER }]);
  assert.deepEqual(db.all("whistlegraph-chat-mutes"), []);
  assert.deepEqual(db.all("walkieware-turns").map((r) => r._id), ["t2"]);
  assert.deepEqual(db.all("walkieware-screens"), []);
  assert.deepEqual(db.all("whistlegraph-stills"), []);
  assert.deepEqual(db.all("oskiewar-characters").map((r) => r._id), [OTHER]);
  assert.deepEqual(db.all("nopaint-preferences"), []);
  assert.deepEqual(db.all("choir-bugs").map((r) => r._id), ["b3"]);
  assert.deepEqual(db.all("choir-events").map((r) => r._id), ["e3"]);
  assert.deepEqual(db.all("kidlisp-codes"), []);
  assert.deepEqual(db.all("easel-transcripts-private"), []);
  assert.equal(deps.admin.at(-1).subject, `Deletion ${ID} purged, nothing left`);
});

test("an Oskie War opponent keeps the match and the round, and the person's name leaves both", async () => {
  const db = fakeDb({
    ...world(),
    "oskiewar-verified-matches": [{
      _id: "v1", winner: 1,
      players: [{ subject: SUB, handle: "me", seat: 0, won: 0 }, { subject: OTHER, handle: "them", seat: 1, won: 1 }],
    }],
    "oskiewar-replays": [
      { _id: "r1", fighters: ["@ME", "@THEM"], winner: "@ME", roomName: "dojo" },
      { _id: "r2", fighters: ["@THEM", ""], winner: null },
      { _id: "r3", fighters: ["@MEOW", "@THEM"], winner: "@MEOW" },
    ],
  });
  const deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  await runDueDeletions(deps, { now: later(GRACE_MS) });
  assert.deepEqual(db.all("oskiewar-verified-matches")[0].players, [
    { subject: `deleted:${ID}`, seat: 0, won: 0 },
    { subject: OTHER, handle: "them", seat: 1, won: 1 },
  ]);
  assert.deepEqual(db.all("oskiewar-replays"), [
    { _id: "r1", fighters: ["", "@THEM"], winner: "", roomName: "dojo" },
    { _id: "r2", fighters: ["@THEM", ""], winner: null },
    { _id: "r3", fighters: ["@MEOW", "@THEM"], winner: "@MEOW" },
  ]);
  assert.equal(deps.admin.at(-1).subject, `Deletion ${ID} purged, nothing left`);
});

test("the sweep shows rows of the Sotce Net account and kept receipts as kept, not as remnants", async () => {
  const db = fakeDb({
    ...world(),
    "sotce-asks": [{ _id: "q1", user: SUB, question: "why" }],
    tickets: [{ _id: "t1", email: "me@example.com", pid: "pi_1" }],
  });
  const deps = fakeDeps(db);
  await requestDeletion(deps, { user, now: T0 });
  await runDueDeletions(deps, { now: later(GRACE_MS) });
  const report = deps.admin.at(-1);
  assert.equal(report.subject, `Deletion ${ID} purged, nothing left`);
  assert.match(report.text, /Kept on purpose:\n(.*\n)*  sotce-asks · \(Sotce Net account\) · 1 record/);
  assert.match(report.text, /  tickets · email · 1 record/);
  assert.match(report.text, /  account-activity · \(Sotce Net account\) · 1 record/);
  namesNoOne(report.text);
});

test("a ban on the handle stays when the handle stays with the same person's Sotce Net account", async () => {
  const db = fakeDb({ ...world(), "mime-removed": [{ _id: "@me", kind: "author" }] });
  const deps = fakeDeps(db, { sotce: "abc" });
  await requestDeletion(deps, { user, now: T0 });
  await runDueDeletions(deps, { now: later(GRACE_MS) });
  assert.deepEqual(db.all("mime-removed"), [{ _id: "@me", kind: "author" }]);
});

test("the export adds chat, posts, maps, takes, ledgers, devices, turns and shared transcripts, without tokens", async () => {
  const db = fakeDb({
    ...world(),
    "whistlegraph-chat": [{ _id: "c1", author: SUB, text: "hi" }, { _id: "c2", author: OTHER, text: "yo" }],
    "choir-posts": [{ _id: "p1", owner: SUB, text: "a post" }],
    "oskiewar-maps": [{ _id: "m1", owner: SUB, name: "dojo" }],
    "menuband-takes": [{ _id: "t1", user: SUB, code: "take" }],
    "braincell-spends": [{ _id: "b1", user: SUB, model: "m", braincells: 10, responseId: "resp_secret", costUSD: 0.1 }],
    "ac-tezos-checkouts": [{ _id: "hash-of-secret", user: SUB, nonce: "n-secret", status: "credited", credits: 5, sender: "tz1Mine" }],
    "app-devices": [{ _id: "app:d1", user: SUB, deviceId: "d1-secret", label: "phone", push: { token: "push-secret" } }],
    "walkieware-turns": [{ _id: "w1", owner: SUB, request: { text: "draw" }, checkpoint: "cp-secret", claimedBy: "worker-secret" }],
    "easel-transcripts-private": [{ _id: "x1", owner: SUB, sessionId: "s", record: { role: "user", text: "hello" }, hash: "h-secret" }],
  });
  const copy = await exportAccount(fakeDeps(db), { user, now: T0 });
  assert.deepEqual(copy.records["whistlegraph-chat"].map((r) => r._id), ["c1"]);
  assert.equal(copy.records["choir-posts"][0].text, "a post");
  assert.equal(copy.records["oskiewar-maps"][0].name, "dojo");
  assert.equal(copy.records["menuband-takes"][0].code, "take");
  assert.deepEqual(copy.records["braincell-spends"], [{ model: "m", braincells: 10 }]);
  assert.deepEqual(copy.records["ac-tezos-checkouts"], [{ status: "credited", credits: 5, sender: "tz1Mine" }]);
  assert.deepEqual(copy.records["app-devices"], [{ label: "phone" }]);
  assert.deepEqual(copy.records["walkieware-turns"], [{ request: { text: "draw" } }]);
  assert.deepEqual(copy.records["easel-transcripts-private"], [{ sessionId: "s", record: { role: "user", text: "hello" } }]);
  const serialized = JSON.stringify(copy);
  for (const secret of ["resp_secret", "hash-of-secret", "n-secret", "d1-secret", "push-secret", "cp-secret", "worker-secret", "h-secret", OTHER]) {
    assert.ok(!serialized.includes(secret), `${secret} should not be exported`);
  }
});


test("deleting a Bluesky-only account clears its binding, pending sign-in and cache without sending mail", async () => {
  const sub = "oauth2|bluesky|" + "b".repeat(32);
  const db = fakeDb({
    "bluesky-logins": [{ sub, did: "did:plc:fixture" }, { sub: OTHER, did: "did:plc:other" }],
    "bluesky-login-state": [{ sub, data: "temporary" }],
  });
  const deps = fakeDeps(db);
  deps.kvStore.set("userCache", new Map([[`email:${sub}:aesthetic:true:false`, "{}"]]));
  await requestDeletion(deps, { user: { sub }, now: T0 });
  assert.deepEqual(await runDueDeletions(deps, { now: later(GRACE_MS) }), [{ state: "completed" }]);
  assert.deepEqual(db.all("bluesky-logins"), [{ sub: OTHER, did: "did:plc:other" }]);
  assert.equal(db.all("bluesky-login-state").length, 0);
  assert.equal(deps.kvStore.get("userCache").size, 0);
  assert.ok(!deps.calls.some(([call]) => call.startsWith("mail:") || call === "stripe"));
});
