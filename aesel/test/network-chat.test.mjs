import test from "node:test";
import assert from "node:assert/strict";
import { NetworkChat } from "../src/network-chat.mjs";
import { cleanText, headerAction, renderFrame, textWidth } from "../src/render.mjs";

function fixture(t) {
  const sockets = [];
  const session = { token: async () => "test-token", read: () => ({ access_token: "test-token", user: { sub: "test-user" } }) };
  const chat = new NetworkChat({ session, redraw() {}, connect(url) {
    const socket = { url, sent: [], close() {}, send(frame) { this.sent.push(JSON.parse(frame)); },
      frame(type, content) { this.onmessage({ data: JSON.stringify({ type, content: JSON.stringify(content) }) }); },
      join(messages = []) { this.frame("connected", { messages, capabilities: { maxChars: 12 } }); } };
    sockets.push(socket);
    return socket;
  } });
  t.after(() => chat.close());
  return { chat, sockets, session };
}

test("room switches isolate history, drafts, and in-flight credentials", async t => {
  const { chat, sockets, session } = fixture(t);
  chat.show();
  assert.equal(sockets[0].url, "wss://chat-clock.aesthetic.computer");
  sockets[0].join();
  chat.edit("hej");
  let resolveToken;
  session.token = () => new Promise(resolve => { resolveToken = resolve; });
  const sending = chat.send();
  chat.show("system");
  resolveToken("test-token");
  await sending;
  assert.equal(sockets[0].sent.length, 0);
  assert.equal(sockets[1].url, "wss://chat-system.aesthetic.computer");
  sockets[0].frame("message", { text: "stale room" });
  assert.equal(chat.messages.length, 0);
  assert.equal(chat.draft, "");
  chat.show("clock");
  assert.equal(chat.draft, "hej");
});

test("public send uses the current account, preserves rejected drafts and waits for the matching receipt", async t => {
  const { chat, sockets } = fixture(t);
  chat.show();
  const socket = sockets[0];
  socket.join();
  chat.edit("👋".repeat(7));
  await chat.send();
  assert.match(chat.notice, /14\/12/);
  assert.equal(socket.sent.length, 0);
  chat.cursor = 0;
  chat.edit("hej", 7);
  await chat.send();
  assert.deepEqual(socket.sent, [{ type: "chat:message", content: { text: "hej", sub: "test-user", token: "test-token" } }]);
  socket.frame("muted", { message: "Muted." });
  assert.equal(chat.draft, "hej");
  await chat.send();
  socket.frame("message", { id: "1", sub: "test-user", text: "elsewhere" });
  assert.equal(chat.draft, "hej");
  socket.frame("message", { id: "2", sub: "test-user", text: "hej" });
  assert.equal(chat.draft, "");
  chat.edit("hej");
  await chat.send();
  socket.frame("message:update", { index: 1, count: 1 });
  assert.equal(chat.draft, "");
  socket.frame("message:edit", { id: "2", text: "hello" });
  assert.equal(chat.messages[1].text, "hello");
  socket.frame("message:delete", { id: "2" });
  assert.equal(chat.messages[1].text, "[deleted]");
});

test("bubble and room hit targets follow the frame at wide and narrow terminal sizes", t => {
  const { chat, sockets } = fixture(t);
  const state = { chat, eggName: "finch", entries: [], input: "studio draft", account: "@me" };
  for (const width of [32, 80]) {
    for (const profile of ["pro", "studio"]) {
      state.profile = { name: profile };
      const closed = renderFrame(state, width, 16, false).split("\n");
      assert.match(closed[0], /🥚 finch/);
      assert.match(closed[1], /💬 Messages $/);
      assert.equal(headerAction(state, width, 16, width - 2, 2), "messages");
      chat.show("clock");
      sockets.at(-1).join([{ from: "@tester", text: "消息\x1b[2J\nhej" }]);
      const frame = renderFrame(state, width, 16, false);
      assert.equal(frame.split("\n").length, 16);
      assert.ok(frame.split("\n").every(row => textWidth(row) === width));
      assert.match(frame, /\[Laer Klokken\] Aesthetic Network/);
      assert.equal(headerAction(state, width, 16, 17, 3), "room:system");
      assert.equal(cleanText(frame), frame);
      assert.match(frame, /消息 hej/);
      assert.doesNotMatch(frame, /studio draft/);
      chat.close();
      assert.match(renderFrame(state, width, 16, false), /studio draft/);
    }
  }
});
