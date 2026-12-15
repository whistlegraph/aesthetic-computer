import "./own-ink.mjs";
import test from "node:test";
import assert from "node:assert/strict";
import { Amail } from "../src/amail.mjs";
import { cleanText, renderFrame, textWidth } from "../src/render.mjs";

const id = "1234567890abcdef12345678";
function fixture(inbox = [], sent = []) {
  const calls = [];
  const account = { access_token: "test", user: { sub: "reader" } };
  const session = {
    site: "https://example.invalid", read: () => account, token: async () => account.access_token,
    async fetch(url, options) {
      const body = options.body && JSON.parse(options.body);
      calls.push({ url, ...options, body });
      if (body?.action === "read") return Response.json({ read: 1 });
      if (body?.to) { sent.unshift(body); return Response.json({ status: "mailed" }); }
      return Response.json({ inbox, sent, unread: inbox.filter(row => !row.read).length });
    },
  };
  const mail = new Amail(session, () => {}, () => mail.dispose());
  const state = { amail: mail, entries: [{ kind: "user", text: "agent prompt" }], input: "draft" };
  const frame = (width = 64, height = 14, color = false) => {
    const screen = renderFrame(state, width, height, color);
    const rows = cleanText(screen).split("\n");
    assert.equal(rows.length, height);
    for (const row of rows) assert.equal(textWidth(row), width);
    assert.doesNotMatch(screen, /agent prompt/);
    return screen;
  };
  return { session, account, calls, mail, state, frame };
}

test("Amail fetches on demand and only opening an unread letter marks its id", async () => {
  const { mail, frame, calls } = fixture([{ id, from: "@test", text: "One" }, { from: "@two", text: "Two" }], [{ to: "@out", text: "Three" }]);
  assert.equal(calls.length, 0);
  await mail.refresh();
  assert.equal(calls[0].url, "https://example.invalid/api/mail");
  assert.equal(calls[0].headers.Authorization, "Bearer test");
  assert.match(frame(), /2 unread/);
  mail.key("\t");
  assert.match(frame(), /@out.*Three/);
  await mail.key("\r");
  mail.key("\x1b");
  mail.key("\t");
  mail.key("\x1b[B");
  await mail.key("\r");
  assert.equal(calls.length, 1, "sent and missing ids never mark the mailbox");
  mail.key("\x1b");
  mail.key("\x1b[A");
  await mail.key("\r");
  assert.deepEqual(calls[1].body, { action: "read", id });
  assert.match(frame(), /1 unread/);
  mail.key("\x1b");
  await mail.key("\r");
  assert.equal(calls.length, 2);
});

test("external reply uses the address, requires review and sends once", async () => {
  const { mail, calls, frame } = fixture([{
    id, from: "@lookalike", fromEmail: "sender@example.org", subject: "Question",
    text: "Hello\x1b[2J\x07\u009b\u202e", attachments: [{ name: "a.pdf" }], read: true,
  }]);
  await mail.refresh();
  await mail.key("\r");
  const letter = frame();
  assert.match(letter, /Unverified email/);
  assert.match(letter, /a.pdf/);
  assert.doesNotMatch(letter, /[\x1b\x07\u009b\u202e]/);
  mail.key("r");
  mail.edit("Reply\nsecond line");
  mail.key("\r");
  assert.match(frame(), /Review/);
  mail.key("\r");
  mail.edit("y");
  assert.equal(calls.length, 1);
  const sending = mail.key("y");
  mail.key("y");
  await sending;
  assert.deepEqual(calls[1].body, { to: "sender@example.org", subject: "Re: Question", text: "Reply\nsecond line" });
  assert.deepEqual(calls.map(call => call.method), ["GET", "POST", "GET"]);
  assert.equal(mail.draft, null);
  assert.match(frame(), /Sent.*unread/);
});

test("a long draft stays editable at phone width and survives a failed send", async () => {
  const { mail, state, frame, session } = fixture();
  mail.key("c");
  mail.edit("@reader");
  mail.key("\r");
  mail.edit("a".repeat(81));
  assert.equal(mail.draft.subject, "");
  mail.key("\r");
  mail.edit("🐈".repeat(250));
  mail.key("a");
  assert.match(frame(32, 10), /Limit 500/);
  assert.ok(state.cursorCell.row <= 8 && state.cursorCell.col <= 32);
  mail.key("\x7f");
  mail.key("!");
  mail.key("\r");
  mail.key("\x1b");
  assert.match(frame(100, 24, true), /\x1b\[7m \x1b\[27m/);
  mail.key("\r");
  session.fetch = async () => { throw Error("private transport details"); };
  await mail.key("y");
  assert.match(frame(), /Delivery uncertain/);
  assert.equal(mail.draft.text, "🐈".repeat(249) + "!");
  assert.equal(mail.mode, "write");
  mail.key("\x1b");
  assert.equal(mail.draft, null);
});

test("account switches prevent sending and closing ignores a late mailbox response", async () => {
  const { mail, account, calls, session } = fixture();
  mail.key("c");
  mail.edit("@reader");
  mail.key("\r");
  mail.key("\r");
  mail.edit("unsent");
  mail.key("\r");
  account.user.sub = "other";
  await mail.key("y");
  assert.equal(calls.length, 0);
  assert.match(mail.notice, /Account changed/);
  account.user.sub = "reader";
  mail.key("\x1b");
  const response = Promise.withResolvers();
  session.fetch = () => response.promise;
  const loading = mail.refresh();
  await Promise.resolve();
  mail.key("\x1b");
  response.resolve(Response.json({ inbox: [{ text: "private" }], sent: [] }));
  await loading;
  assert.deepEqual(mail.inbox, []);
});
