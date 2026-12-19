import assert from "node:assert/strict";
import test from "node:test";
import { post, publicNote } from "./live-note.mjs";

const text = publicNote("From &vek: Test note");
const you = { handle: "jeffrey", signedIn: true, seated: true };
const state = { room: "origin", connected: true, you };

test("public notes stay within one room chat line including the prefix", () => {
  assert.equal(publicNote(" A   note "), "Rax dev: A note");
  assert.equal(publicNote("a".repeat(131)).length, 140);
  for (const bad of ["", " ", "two\nlines", "a".repeat(132), "🎮"])
    assert.throws(() => publicNote(bad));
});

test("only the signed-in host seated in Origin can post", async () => {
  for (const change of [{ room: "lobby" }, { connected: false },
    { you: { ...you, handle: "other" } }, { you: { ...you, signedIn: false } },
    { you: { ...you, seated: false } }]) {
    const link = { call(verb) {
      assert.equal(verb, "state");
      return { ...state, ...change };
    } };
    await assert.rejects(post(link, new EventTarget(), text, AbortSignal.timeout(100)), /seated/);
  }
});

test("a matching room echo confirms a single send even if it arrives before the tab answers", async () => {
  for (const change of [{}, { handle: "other" }, { text: "unrelated" }]) {
    const viewer = new EventTarget();
    const stop = new AbortController();
    let sent = 0;
    const link = { call(verb, line) {
      if (verb === "state") return state;
      assert.equal(verb, "say");
      assert.equal(line, text);
      sent++;
      const data = JSON.stringify({ type: "said", handle: "jeffrey", text, ...change });
      viewer.dispatchEvent(new MessageEvent("message", { data }));
      stop.abort();
      return { ok: true };
    } };
    const delivery = post(link, viewer, text, stop.signal);
    if (Object.keys(change).length) await assert.rejects(delivery, /unconfirmed/);
    else await delivery;
    assert.equal(sent, 1);
  }
});
