import test from "node:test";
import assert from "node:assert/strict";
import { NetworkChat } from "../src/network-chat.mjs";
import { cleanText, headerAction, renderFrame, textWidth } from "../src/render.mjs";

function fixture(t, media = null, colors = null) {
  const sockets = [];
  const session = { token: async () => "test-token", read: () => ({ access_token: "test-token", user: { sub: "test-user" } }) };
  const chat = new NetworkChat({ session, redraw() {}, media, colors, connect(url) {
    const socket = { url, sent: [], close() {}, send(frame) { this.sent.push(JSON.parse(frame)); },
      frame(type, content) { this.onmessage({ data: JSON.stringify({ type, content: JSON.stringify(content) }) }); },
      join(messages = []) { this.frame("connected", { messages, capabilities: { maxChars: 12 } }); } };
    sockets.push(socket);
    return socket;
  } });
  t.after(() => chat.close());
  return { chat, sockets, session };
}

test("a handle in a room wears the colours its owner chose; the palette until they are known", t => {
  const asked = [];
  const saved = { tester: [{ r: 1, g: 2, b: 3 }, { r: 4, g: 5, b: 6 }, { r: 7, g: 8, b: 9 }, { r: 10, g: 11, b: 12 }, { r: 13, g: 14, b: 15 }, { r: 16, g: 17, b: 18 }, { r: 19, g: 20, b: 21 }] };
  const colors = { saved(handle) { asked.push(handle); return saved[handle.replace(/^@/, "").toLowerCase()] ?? null; } };
  const { chat, sockets } = fixture(t, null, colors);
  const state = { chat, eggName: "finch", entries: [], input: "", account: "@me", profile: { name: "pro" } };
  chat.show("clock");
  sockets[0].join([{ from: "@tester", text: "hello @jeffrey" }]);
  const frame = renderFrame(state, 60, 16, true);
  assert.deepEqual(asked.filter(h => h === "@tester").length, 1, "the sender is looked up once per frame");
  assert.ok(asked.includes("@jeffrey"), "a handle named in the message is looked up too");
  assert.match(frame, /38;2;1;2;3m@\x1b\[38;2;4;5;6mt\x1b\[38;2;7;8;9me/, "the sender wears their own colours, @ included");
  assert.doesNotMatch(frame, /38;2;1;2;3m@\x1b\[38;2;4;5;6mj/, "a handle without colours takes the palette");
  assert.match(cleanText(frame), /@tester  hello @jeffrey/);
});

test("hotlinks in a room are places to click: the sender, a handle, a painting and an address, each opening its page", t => {
  const asked = [];
  const media = { rows(url, cells, rows) { asked.push([url, cells, rows]); return url.endsWith("k3d.png") ? ["\x1b[38;2;1;2;3m\x1b[48;2;4;5;6m▀▀▀▀\x1b[0m", "\x1b[38;2;1;2;3m\x1b[48;2;4;5;6m▀▀▀▀\x1b[0m"] : null; } };
  const { chat, sockets } = fixture(t, media);
  const state = { chat, eggName: "finch", entries: [], input: "", account: "@me", profile: { name: "pro" }, workspace: "/home/me/studio", modelLabel: "Claude Fable 5.1", providerSettings: { backend: "claude", model: "claude-fable-5-1" }, media: { glyph: "🖼", name: "banana.png" } };
  chat.show("clock");
  sockets[0].join([{ from: "@tester", text: "see #k3d by @jeffrey at https://example.com/x" }, { from: "anon", text: "nothing here" }]);
  const plain = renderFrame(state, 60, 16, false).split("\n");
  // Nothing at the bottom moves for a room: the status bar is the session's own,
  // word for word, on the last row, and the typing line stays above it and
  // says what the keys do until something is typed.
  const outside = renderFrame({ ...state, chat: { open: false } }, 60, 16, false).split("\n");
  assert.equal(plain[15], outside[15], "the status bar is the session's own, unchanged by the room");
  assert.match(plain[15], /^ @me.*📬  💬 $/);
  assert.equal(plain[14].trim(), "");
  assert.match(cleanText(plain[13]), /^ Message Laer Klokken · Tab room · Esc back\s*$/, "sixty columns take the shorter hint");
  assert.match(cleanText(renderFrame(state, 80, 16, false).split("\n")[13]), /^ Message Laer Klokken · Enter send · Tab room · ↑↓ scroll · Esc back\s*$/);
  assert.deepEqual(state.cursorCell, { row: 14, col: 1 });
  assert.equal(headerAction(state, 60, 16, 3, 16), "profile", "the handle on the status bar still opens the profile");
  assert.equal(headerAction(state, 60, 16, 58, 16), "messages", "the room name on the status bar leaves the room");
  assert.equal(headerAction(state, 60, 16, 30, 14), "");
  chat.edit("hej ");
  const typed = renderFrame(state, 60, 16, false).split("\n");
  assert.match(cleanText(typed[13]), /^hej \s*$/);
  assert.deepEqual(state.cursorCell, { row: 14, col: 5 });
  chat.notice = "Sending…";
  assert.match(renderFrame(state, 60, 16, false).split("\n")[15], /Sending….*📬.*💬( Laer(-Klokken)?)? $/);
  chat.notice = "";
  chat.cursor = 0; chat.edit("", 4);
  const row = plain.findIndex(line => line.includes("#k3d")) + 1;
  assert.ok(row > 3, "the message is in the feed");
  const at = (needle) => plain[row - 1].indexOf(needle) + 1;
  assert.equal(headerAction(state, 60, 16, at("@tester"), row), "open:https://aesthetic.computer/@tester", "the sender opens their profile");
  assert.equal(headerAction(state, 60, 16, at("#k3d") + 3, row), "open:https://aesthetic.computer/painting#k3d");
  assert.equal(headerAction(state, 60, 16, at("@jeffrey"), row), "open:https://aesthetic.computer/@jeffrey");
  assert.equal(headerAction(state, 60, 16, at("https://example.com/x") + 20, row), "open:https://example.com/x");
  assert.equal(headerAction(state, 60, 16, at("see"), row), "", "a plain word is nothing");
  assert.equal(headerAction(state, 60, 16, 2, row + 1), "", "anon is no handle");
  assert.deepEqual(asked, [], "without colour no picture is asked for");
  state.hover = "open:https://example.com/x";
  assert.match(renderFrame(state, 60, 16, false), /Open https:\/\/example.com\/x · click/);
  state.hover = "";
  const colored = renderFrame(state, 60, 16, true);
  assert.deepEqual(asked, [["https://aesthetic.computer/media/paintings/k3d.png", 32, 6]]);
  assert.match(colored, /\x1b\]8;;https:\/\/aesthetic.computer\/painting#k3d\x07\x1b\[4m/, "a hotlink is an OSC 8 hyperlink");
  assert.match(colored, /\x1b\]8;;https:\/\/example.com\/x\x07/);
  const rows = cleanText(colored).split("\n");
  assert.equal(rows.length, 16);
  assert.ok(rows.every(line => textWidth(line) === 60), "half blocks and hyperlinks keep every row to the width");
  const pictureRow = rows.findIndex(line => line.includes("▀▀▀▀")) + 1;
  assert.equal(pictureRow, rows.findIndex(line => line.includes("#k3d")) + 2, "the picture sits under its message");
  assert.equal(headerAction(state, 60, 16, 4, pictureRow), "open:https://aesthetic.computer/painting#k3d", "the picture opens the painting");
  assert.equal(headerAction(state, 60, 16, 4, pictureRow + 1), "open:https://aesthetic.computer/painting#k3d");
  assert.equal(headerAction(state, 60, 16, 9, pictureRow), "", "beside the picture is nothing");
  // A televised message carries its broadcast's address.
  sockets[0].frame("message", { from: "📺 Guest", via: "youtube", text: "hello", link: "https://www.youtube.com/watch?v=dQw4w9WgXcQ" });
  const tv = cleanText(renderFrame(state, 80, 16, false));
  assert.match(tv, /Guest  hello https:\/\/www.youtube.com\/watch\?v=dQw4w9WgXcQ/);
  const tvRow = tv.split("\n").findIndex(line => line.includes("Guest")) + 1;
  assert.equal(headerAction(state, 80, 16, 20, tvRow), "open:https://www.youtube.com/watch?v=dQw4w9WgXcQ");
});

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
      const row = profile === "pro" ? 16 : 2;
      const mailX = 1 + textWidth(closed[row - 1].split("📬")[0]);
      assert.equal(headerAction(state, width, 16, mailX, row), "amail");
      assert.equal(headerAction(state, width, 16, mailX + textWidth("📬 Mail"), row), "");
      // Pro keeps the way in on its status bar; studio, with none, under the egg.
      if (profile === "pro") {
        assert.match(closed[15], /^ @me · ♪\s+📬 Mail  💬 Laer(-Klokken)? $/);
        assert.doesNotMatch(closed[1], /💬/);
        assert.equal(headerAction(state, width, 16, width - 4, 16), "messages");
        assert.equal(headerAction(state, width, 16, 3, 16), "profile");
        // The way in holds the right of the bar, past the model.
        assert.match(renderFrame({ ...state, model: "glm" }, 80, 16, false).split("\n")[15], /^ @me · glm · ♪\s+📬 Mail  💬 Laer-Klokken $/);
        assert.notEqual(headerAction(state, width, 16, width - 2, 2), "messages");
      } else {
        assert.match(closed[1], /💬 Laer-Klokken $/);
        assert.equal(headerAction(state, width, 16, width - 2, 2), "messages");
      }
      chat.show("clock");
      sockets.at(-1).join([{ from: "@tester", text: "消息\x1b[2J\nhej" }]);
      const frame = renderFrame(state, width, 16, false);
      assert.equal(frame.split("\n").length, 16);
      assert.ok(frame.split("\n").every(row => textWidth(row) === width));
      assert.match(frame, /\[Laer Klokken\] Aesthetic Network/);
      // In the room the name moves to the status bar, and pressing it leaves.
      assert.match(frame.split("\n")[15], /💬 Laer(-Klokken)? $/);
      assert.match(frame.split("\n")[1], /^\[Laer Klokken\]/);
      assert.doesNotMatch(frame, /💬 Messages/);
      assert.equal(headerAction(state, width, 16, width - 4, 16), "messages");
      assert.notEqual(headerAction(state, width, 16, width - 2, 2), "messages");
      assert.equal(headerAction(state, width, 16, 17, 2), "room:system");
      assert.equal(cleanText(frame), frame.replace("\x1b[7m \x1b[27m", " "));
      assert.match(frame, /消息 hej/);
      assert.doesNotMatch(frame, /studio draft/);
      chat.close();
      assert.match(renderFrame(state, width, 16, false), /studio draft/);
    }
  }
});
