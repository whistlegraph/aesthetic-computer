// node --test ants/mail-mcp/amail.test.mjs
import assert from "node:assert/strict";
import { test } from "node:test";
import { amailId, amailRow, describeLetter, matchAmail, mergeRows } from "./amail.mjs";

const letter = { id: "6b2e33f5ed75026f1ae6ca94", from: "@friend", subject: "bonus track", text: "sure, i will try", when: "2026-12-25T09:14:29.706Z", read: false };
const row = amailRow(letter);

test("a letter reads as one of mu's rows, in date order", () => {
  assert.deepEqual(row[":flags"], ["unread"]);
  assert.equal(amailId(row[":message-id"]), letter.id);
  assert.equal(amailId("<x@y.z>"), null);
  const older = { ":date": [27430, 0, 0] }, newer = { ":date": [27440, 0, 0] };
  assert.deepEqual(mergeRows([newer, older], [row]), [newer, row, older]);
  assert.equal(mergeRows([newer, older], [row], 2).length, 2);
});

test("searches match words and people, and leave mu's own fields to mu", () => {
  for (const q of ["bonus", "from:@friend", "from:friend AND subject:\"bonus track\"", "try"]) assert.equal(matchAmail(q, [row]).length, 1, q);
  for (const q of ["", "from:other", "bonus date:1d..now", "maildir:/ac-mail/INBOX", "(bonus OR x)", "not bonus"]) assert.equal(matchAmail(q, [row]).length, 0, q);
});

test("a letter is shown whole", () => {
  assert.match(describeLetter(letter), /From: @friend[\s\S]*bonus track[\s\S]*sure, i will try$/);
});
