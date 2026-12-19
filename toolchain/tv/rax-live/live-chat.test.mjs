import test from "node:test";
import assert from "node:assert/strict";
import { roomBridge } from "./live-chat.mjs";
import { setImmediate } from "node:timers/promises";

test("only host public chat goes out and no voice is decoded a second time", async () => {
  const out = [],
    voices = [];
  const bridge = roomBridge({
    post: (text) => out.push(text),
    decode: async (url) => url,
    voice: (v) => voices.push(v),
  });
  for (const msg of [
    { type: "said", seat: -1, name: "TikTok @viewer", text: "comment" },
    { type: "said", seat: 1, handle: "viewer", text: "other" },
    { type: "say", seat: 0, handle: "jeffrey", text: "draft" },
    { type: "said", seat: 0, handle: "jeffrey", source: "tiktok-host", text: "already posted" },
    { type: "said", seat: 0, handle: "jeffrey", text: " /TikTok off" },
    { type: "said", seat: 0, handle: "jeffrey", source: "external", text: "loop" },
    { type: "voiced", seat: 1, text: "other", audio: "ignore" },
    { type: "said", seat: 0, handle: "jeffrey", text: "hello" },
    { type: "voiced", seat: 0, text: "hello", audio: "voice" },
  ])
    bridge(msg, 0);
  await setImmediate();
  assert.deepEqual(out, ["hello"]);
  assert.deepEqual(voices, []);
});
