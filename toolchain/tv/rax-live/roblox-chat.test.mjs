import test from "node:test";
import assert from "node:assert/strict";
import { bridge, commentWords, countWords } from "./roblox-chat.mjs";
import { liveLine } from "../../../roblox/titles/viewers.mjs";

test("TikTok's count is said as the room reads it", () => {
  assert.equal(countWords({ session: "s", viewers: 12 }), "tiktok 12");
  assert.equal(countWords({ session: "s", viewers: 0 }), "tiktok 0");
  assert.equal(countWords({ session: "s", viewers: undefined }), "tiktok ?");
  assert.equal(countWords({ session: "s", viewers: -1 }), "tiktok ?");
  assert.equal(countWords({ session: "s", viewers: "12" }), "tiktok ?");
  assert.equal(countWords(null), null);
  for (const room of [{ viewers: 12 }, { viewers: undefined }]) assert.ok(liveLine(countWords(room)), "and viewers.mjs takes it");
});

test("a comment is passed on, an arrival is not", () => {
  assert.deepEqual(commentWords({ user: "viewer", text: "hello" }), { text: "hello", who: "viewer" });
  assert.deepEqual(commentWords({ user: "whistlegraph", text: "hi", hostId: "1", commentId: "2" }), { text: "hi", who: "whistlegraph" });
  assert.equal(commentWords({ user: "viewer", text: "+1 👋", join: true }), null);
  assert.equal(commentWords({ user: "viewer" }), null);
  assert.equal(commentWords(null), null);
});

test("the count is said each round while the show is live, and the comments go to the feed", async () => {
  const stop = new AbortController(), told = [], said = [], logs = [];
  let round = 0, closed = false, hear;
  const rooms = [{ viewers: 3 }, null, null, { viewers: undefined }, { viewers: 5 }];
  await bridge({
    signal: stop.signal,
    audience: async () => { if (round === 1) throw Error("offline"); return rooms[round]; },
    viewers: async (slug, words) => { told.push(slug + " " + words); },
    listen: (onComment) => { hear = onComment; return { close: async () => { closed = true; } }; },
    say: (text, who) => { said.push([text, who]); return text === "hello" ? { id: "a" } : null; },
    wait: async () => {
      if (round === 0) { hear({ user: "v", text: "hello" }); hear({ user: "v", text: "+1 👋", join: true }); hear({ user: "w", text: "join my discord" }); }
      if (++round === 5) stop.abort();
    },
    log: line => logs.push(line),
  });
  // Round 1 threw, round 2 was not live: neither said anything.
  assert.deepEqual(told, ["rax tiktok 3", "rax tiktok ?", "rax tiktok 5"]);
  assert.deepEqual(said, [["hello", "v"], ["join my discord", "w"]]);
  assert.ok(closed);
  assert.deepEqual(logs, ["Roblox chat: 1 comments sent, 1 not sent"], "what was said is not logged");
});

test("with no reader, the count alone", async () => {
  const stop = new AbortController(), told = [];
  await bridge({ signal: stop.signal, chat: false, audience: async () => ({ viewers: 1 }),
    viewers: async (slug, words) => { told.push(words); stop.abort(); }, wait: async () => {}, log: () => {} });
  assert.deepEqual(told, ["tiktok 1"]);
});
