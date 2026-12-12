import test from "node:test";
import assert from "node:assert/strict";
import { bareCommand } from "../src/bare-command.mjs";

test("a bare restart or reload is the slash command", () => {
  assert.equal(bareCommand("restart"), "/restart");
  assert.equal(bareCommand("  Reload  now! "), "/restart");
  assert.equal(bareCommand("reify"), "/reify");
});

test("a sentence that mentions restarting still goes to the model", () => {
  assert.equal(bareCommand("why did the restart fail?"), "");
  assert.equal(bareCommand("restart the server"), "");
  assert.equal(bareCommand(""), "");
});
